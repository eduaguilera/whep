#' Diagnose structural zeros and undocumented zero-fills in panel tables
#'
#' @description
#' Audits a panel table against curated structural-zero rules (defaulting to
#' `inst/extdata/structural_zeros.csv` via [read_structural_zeros()]) and
#' observation flags (aligned with [read_flag_reliability()]) to separate
#' genuine structural zeros from explicit official zeros, MNAR small-value
#' suppressions, undocumented zero-fills, and explicit `NA` missingness
#' (decision `J12` in `#1773`).
#'
#' Every row receives an unambiguous `zero_class` label:
#' - `"positive"` or `"negative"`: finite non-zero observations. If a positive
#'   cell matches a curated structural-zero rule, `rule_conflict` is set to
#'   `TRUE` so seed rules can be audited against empirical observations.
#' - `"structural_zero_rule"`: zero or `NA` cell backed by a matching rule in
#'   `rules` (`decision` `"structural_zero"` or `"not_applicable"`).
#' - `"explicit_observed_zero"`: unruled zero carrying an official or observed
#'   flag from `flag_col` (`tier %in% c("official", "unofficial")` in
#'   [read_flag_reliability()], namely `"A"`, `"Official"`, `""`, `"X"`, `"*"`).
#' - `"mnar_below_threshold"`: unruled zero without an official flag when
#'   `threshold` is supplied, the series has positive values, and every nearest
#'   bracketing positive neighbor is at most `2 * threshold` (explicit
#'   censoring-proximity band; not an official source threshold).
#' - `"undocumented_zero_fill"`: unruled zero without an official flag (and not
#'   near `threshold` when supplied), including interior zero runs sandwiched
#'   between positive values.
#' - `"missing_na"`: unruled `NA` observation.
#'
#' Contiguous interior zero runs (one or more consecutive zeros strictly
#' bracketed by positive observations within the same `group_cols` series) are
#' detected and reported separately alongside per-group exposure counts,
#' affected series shares, and exact rule coverage.
#'
#' @param panel_tbl A data frame, tibble, or `data.table` containing panel
#'   observations.
#' @param value_col Numeric value column to audit (unquoted symbol or string).
#'   Default: `value`.
#' @param flag_col Optional observation-flag column (unquoted symbol, string, or
#'   `NULL`). When `NULL` (default), no zero cell is treated as officially
#'   flagged.
#' @param group_cols Character vector of series-identifying columns (or `NULL`
#'   for a single ungrouped time series). Must not include `year_col`. Default:
#'   `c("polity_code", "item_code")`.
#' @param year_col Integer-valued time-index column (unquoted symbol or string).
#'   Default: `"year"`.
#' @param rules Optional data frame overriding [read_structural_zeros()]. Must
#'   contain at least `polity_code` and `item_code`; optional columns
#'   (`rule_id`, `domain`, `item_code_type`, `element`, `start_year`,
#'   `end_year`, `decision`, `rule_type`, `verification_status`) receive
#'   sensible wildcard defaults when omitted. When `NULL` (default), loads
#'   `inst/extdata/structural_zeros.csv`.
#' @param threshold Optional positive finite numeric scalar giving a source
#'   reporting or rounding threshold for MNAR screening. When supplied, unruled
#'   unflagged zeros whose nearest bracketing positive neighbor(s) are at most
#'   `2 * threshold` are classified as `"mnar_below_threshold"`. Default:
#'   `NULL`.
#'
#' @return A named list of S3 class `c("whep_zero_audit", "list")` containing
#'   five tibbles:
#'   - `cells`: Input rows sorted by `c(group_cols, year_col)` with diagnostic
#'     columns `zero_class`, `zero_position`, `is_interior_zero`,
#'     `zero_run_id`, `zero_run_length`, `prev_pos_year`, `prev_pos_value`,
#'     `next_pos_year`, `next_pos_value`, `is_official_flag`, `rule_matched`,
#'     `rule_id`, `rule_decision`, and `rule_conflict`.
#'   - `by_group`: One row per `group_cols` series with cell-class counts,
#'     interior zero-run counts and maximum run length, rule conflicts,
#'     `has_undocumented_zero_fill`, `has_interior_zero_run`, `zero_share`, and
#'     `undocumented_zero_share`.
#'   - `interior_zero_runs`: One row per contiguous interior zero run bracketed
#'     by positive values, with `start_year`, `end_year`, `run_length`,
#'     `run_span_years`, bracketing positive years and values, and class counts.
#'   - `rule_coverage`: One row per rule in `rules` with `n_matched_cells`,
#'     `n_zero_cells`, `n_na_cells`, `n_conflict_positive_cells`, and
#'     `covered_in_panel`.
#'   - `summary`: One-row audit summary with global counts, affected series
#'     shares, `rule_coverage_share`, `zero_rule_coverage_share`,
#'     `n_rule_conflicts`, and `threshold`.
#'
#' @export
#'
#' @examples
#' panel <- tibble::tribble(
#'   ~polity_code,    ~item_code, ~year, ~value, ~fao_flag,
#'   "ISL-1800-2025", "254",      2018L, 0,      NA_character_,
#'   "ISL-1800-2025", "254",      2019L, 0,      NA_character_,
#'   "ESP-1800-2025", "15",       2017L, 100,    "A",
#'   "ESP-1800-2025", "15",       2018L, 0,      NA_character_,
#'   "ESP-1800-2025", "15",       2019L, 120,    "A",
#'   "FRA-1919-2025", "15",       2018L, 0,      "A",
#'   "FRA-1919-2025", "15",       2019L, NA,     "M"
#' )
#' res <- diagnose_zero_fills(panel, value_col = value, flag_col = "fao_flag")
#' res$summary
#' res$interior_zero_runs
diagnose_zero_fills <- function(
  panel_tbl,
  value_col = value,
  flag_col = NULL,
  group_cols = c("polity_code", "item_code"),
  year_col = "year",
  rules = NULL,
  threshold = NULL
) {
  if (!is.data.frame(panel_tbl)) {
    cli::cli_abort(
      "{.arg panel_tbl} must be a data frame or tibble.",
      class = c("whep_zero_audit_input_error", "whep_zero_audit_error")
    )
  }

  df <- .iza_as_tibble(panel_tbl)
  df_names <- names(df)
  val_nm <- .iza_resolve_col(rlang::enquo(value_col), "value_col", df_names)
  flag_nm <- .iza_resolve_col(
    rlang::enquo(flag_col),
    "flag_col",
    df_names,
    allow_null = TRUE
  )
  yr_nm <- .iza_resolve_col(rlang::enquo(year_col), "year_col", df_names)
  grp_cols <- .iza_validate_group_cols(group_cols, yr_nm, val_nm)
  thr <- .iza_validate_threshold(threshold)
  rules_tbl <- .iza_prepare_rules(rules)

  .iza_validate_inputs(df, val_nm, flag_nm, grp_cols, yr_nm)

  if (nrow(df) == 0L) {
    empty_res <- .iza_empty_result(df, grp_cols, rules_tbl, thr)
    return(structure(
      lapply(empty_res, whep_carry_access, panel_tbl, rules),
      class = c("whep_zero_audit", "list")
    ))
  }

  sort_cols <- c(grp_cols, yr_nm)
  ord <- do.call(
    order,
    c(unname(as.list(df)[sort_cols]), list(na.last = TRUE, method = "radix"))
  )
  sorted <- tibble::new_tibble(
    lapply(as.list(df), `[`, ord),
    nrow = nrow(df)
  )

  n <- nrow(sorted)
  yr_vec <- as.integer(sorted[[yr_nm]])
  val_vec <- as.numeric(sorted[[val_nm]])
  grp_id <- if (length(grp_cols) == 0L) {
    rep(1L, n)
  } else {
    data.table::rleidv(sorted, cols = grp_cols)
  }

  if (n > 1L && any(grp_id[-1L] == grp_id[-n] & yr_vec[-1L] == yr_vec[-n])) {
    cli::cli_abort(
      c(
        "Duplicate {.field {sort_cols}} keys found in {.arg panel_tbl}.",
        "i" = "Add distinguishing columns (such as {.field element} or
          {.field unit}) to {.arg group_cols}."
      ),
      class = c("whep_zero_audit_duplicate_error", "whep_zero_audit_error")
    )
  }

  geom <- .iza_series_geometry(grp_id, yr_vec, val_vec)
  rule_res <- .iza_match_rules(sorted, rules_tbl, val_nm, yr_vec, val_vec)
  is_off <- .iza_official_mask(sorted, flag_nm)

  cls <- .iza_classify_cells(
    val_vec = val_vec,
    geom = geom,
    rule_matched = rule_res$rule_matched,
    is_official = is_off,
    threshold = thr
  )

  cells <- .iza_attach_cell_cols(
    sorted = sorted,
    geom = geom,
    rule_res = rule_res,
    is_official = is_off,
    cls = cls
  )

  int_runs <- .iza_build_interior_runs(
    sorted = sorted,
    grp_cols = grp_cols,
    yr_vec = yr_vec,
    geom = geom,
    rule_matched = rule_res$rule_matched,
    is_official = is_off,
    zero_class = cls$zero_class
  )

  by_group <- .iza_build_by_group(
    sorted = sorted,
    grp_cols = grp_cols,
    grp_id = grp_id,
    geom = geom,
    zero_class = cls$zero_class,
    rule_conflict = cls$rule_conflict,
    int_runs = int_runs
  )

  summary_tbl <- .iza_build_summary(
    geom = geom,
    zero_class = cls$zero_class,
    rule_conflict = cls$rule_conflict,
    by_group = by_group,
    int_runs = int_runs,
    rule_cov = rule_res$rule_coverage,
    threshold = thr
  )

  structure(
    list(
      cells = whep_carry_access(cells, panel_tbl, rules),
      by_group = whep_carry_access(by_group, panel_tbl, rules),
      interior_zero_runs = whep_carry_access(int_runs$table, panel_tbl, rules),
      rule_coverage = whep_carry_access(
        rule_res$rule_coverage,
        panel_tbl,
        rules
      ),
      summary = whep_carry_access(summary_tbl, panel_tbl, rules)
    ),
    class = c("whep_zero_audit", "list")
  )
}

# Private helpers (.iza_*) -----------------------------------------------------

.iza_as_tibble <- function(x) {
  if (data.table::is.data.table(x)) {
    out <- tibble::new_tibble(as.list(data.table::copy(x)), nrow = nrow(x))
    return(whep_carry_access(out, x))
  }
  whep_carry_access(tibble::as_tibble(x), x)
}

.iza_abort_input <- function(
  msg,
  sub_class = "whep_zero_audit_input_error",
  .envir = rlang::caller_env(),
  call = rlang::caller_env()
) {
  cli::cli_abort(
    msg,
    class = c(sub_class, "whep_zero_audit_error"),
    .envir = .envir,
    call = call
  )
}

.iza_resolve_col <- function(quo, arg_name, df_names, allow_null = FALSE) {
  if (rlang::quo_is_missing(quo)) {
    .iza_abort_input(paste0("{.arg ", arg_name, "} must be a column name."))
  }
  if (rlang::quo_is_null(quo)) {
    if (allow_null) {
      return(NULL)
    }
    .iza_abort_input(
      paste0("{.arg ", arg_name, "} must be a single non-empty column name.")
    )
  }
  expr <- rlang::quo_get_expr(quo)
  if (rlang::is_string(expr)) {
    if (!nzchar(expr)) {
      .iza_abort_input(
        paste0("{.arg ", arg_name, "} must be a single non-empty column name.")
      )
    }
    return(expr)
  }
  if (rlang::is_symbol(expr)) {
    return(.iza_resolve_sym_col(quo, expr, arg_name, df_names, allow_null))
  }
  err_tok <- new.env(parent = emptyenv())
  val <- tryCatch(rlang::eval_tidy(quo), error = function(e) err_tok)
  if (identical(val, err_tok)) {
    .iza_abort_input(
      paste0("{.arg ", arg_name, "} must be a single non-empty column name.")
    )
  }
  if (is.null(val) && allow_null) {
    return(NULL)
  }
  if (rlang::is_string(val) && nzchar(val)) {
    return(val)
  }
  .iza_abort_input(
    paste0("{.arg ", arg_name, "} must be a single non-empty column name.")
  )
}

.iza_resolve_sym_col <- function(quo, expr, arg_name, df_names, allow_null) {
  sym_nm <- rlang::as_string(expr)
  if (sym_nm %in% df_names) {
    return(sym_nm)
  }
  err_tok <- new.env(parent = emptyenv())
  val <- tryCatch(rlang::eval_tidy(quo), error = function(e) err_tok)
  if (identical(val, err_tok)) {
    return(sym_nm)
  }
  if (is.null(val)) {
    if (allow_null) {
      return(NULL)
    }
    .iza_abort_input(
      paste0("{.arg ", arg_name, "} must be a single non-empty column name.")
    )
  }
  if (rlang::is_string(val) && nzchar(val)) {
    return(val)
  }
  .iza_abort_input(
    paste0("{.arg ", arg_name, "} must be a single non-empty column name.")
  )
}

.iza_validate_group_cols <- function(group_cols, yr_nm, val_nm) {
  if (is.null(group_cols)) {
    return(character(0))
  }
  if (
    !rlang::is_character(group_cols) ||
      length(group_cols) == 0L ||
      any(is.na(group_cols) | !nzchar(group_cols))
  ) {
    .iza_abort_input(
      "{.arg group_cols} must be `NULL` or a non-empty character vector."
    )
  }
  grp <- unique(group_cols)
  if (yr_nm %in% grp) {
    .iza_abort_input(
      "{.arg group_cols} must not include {.arg year_col} ({.field {yr_nm}})."
    )
  }
  if (val_nm %in% grp) {
    .iza_abort_input(
      "{.arg group_cols} must not include {.arg value_col} ({.field {val_nm}})."
    )
  }
  grp
}

.iza_validate_threshold <- function(threshold) {
  if (is.null(threshold)) {
    return(NULL)
  }
  if (
    !is.numeric(threshold) ||
      length(threshold) != 1L ||
      !is.finite(threshold) ||
      threshold <= 0
  ) {
    .iza_abort_input(
      "{.arg threshold} must be `NULL` or a single positive finite number.",
      sub_class = "whep_zero_audit_threshold_error"
    )
  }
  as.numeric(threshold)
}

.iza_validate_inputs <- function(df, val_nm, flag_nm, grp_cols, yr_nm) {
  req <- unique(c(val_nm, yr_nm, grp_cols, flag_nm))
  miss <- setdiff(req, names(df))
  if (length(miss) > 0L) {
    .iza_abort_input(
      "Column{?s} {.field {miss}} not found in {.arg panel_tbl}."
    )
  }

  if (length(grp_cols) > 0L) {
    is_lst <- vapply(df[grp_cols], is.list, logical(1))
    if (any(is_lst)) {
      bad_gc <- grp_cols[is_lst]
      .iza_abort_input(
        "Grouping column{?s} {.field {bad_gc}} must be atomic vectors."
      )
    }
  }

  if (!is.null(flag_nm)) {
    fl <- df[[flag_nm]]
    if (!is.character(fl) && !is.factor(fl) && !all(is.na(fl))) {
      .iza_abort_input(
        "Flag column {.field {flag_nm}} must be character or factor."
      )
    }
  }

  if (nrow(df) == 0L) {
    return(invisible(TRUE))
  }

  val_vec <- df[[val_nm]]
  if (!is.numeric(val_vec) && !all(is.na(val_vec))) {
    .iza_abort_input("Column {.field {val_nm}} must be numeric.")
  }
  if (is.numeric(val_vec) && any(is.infinite(val_vec) | is.nan(val_vec))) {
    .iza_abort_input(
      "Column {.field {val_nm}} must not contain `Inf`, `-Inf`, or `NaN`."
    )
  }

  yr_vec <- df[[yr_nm]]
  if (
    !is.numeric(yr_vec) ||
      any(!is.finite(yr_vec)) ||
      any(yr_vec != floor(yr_vec)) ||
      any(abs(yr_vec) > .Machine$integer.max)
  ) {
    .iza_abort_input(
      "Column {.field {yr_nm}} must be finite integer-valued numeric within
       32-bit integer range."
    )
  }
  invisible(TRUE)
}

.iza_prepare_rules <- function(rules) {
  if (is.null(rules)) {
    return(read_structural_zeros())
  }
  if (!is.data.frame(rules)) {
    .iza_abort_input(
      "{.arg rules} must be `NULL` or a data frame.",
      sub_class = "whep_zero_audit_rules_error"
    )
  }
  rt <- .iza_as_tibble(rules)
  req <- c("polity_code", "item_code")
  miss <- setdiff(req, names(rt))
  if (length(miss) > 0L) {
    .iza_abort_input(
      "{.arg rules} is missing required column{?s}: {.field {miss}}.",
      sub_class = "whep_zero_audit_rules_error"
    )
  }

  n_r <- nrow(rt)
  out <- tibble::tibble(
    rule_id = .iza_rule_chr_col(
      rt,
      "rule_id",
      sprintf("CUSTOM_%03d", seq_len(n_r))
    ),
    domain = .iza_rule_chr_col(rt, "domain", rep("*", n_r)),
    polity_code = as.character(rt[["polity_code"]]),
    item_code_type = .iza_rule_chr_col(
      rt,
      "item_code_type",
      rep("item_code", n_r)
    ),
    item_code = as.character(rt[["item_code"]]),
    element = .iza_rule_chr_col(rt, "element", rep("*", n_r)),
    start_year = .iza_rule_year_col(rt, "start_year", -999999L),
    end_year = .iza_rule_year_col(rt, "end_year", 999999L),
    decision = .iza_rule_chr_col(rt, "decision", rep("structural_zero", n_r)),
    rule_type = .iza_rule_chr_col(rt, "rule_type", rep("custom_rule", n_r)),
    verification_status = .iza_rule_chr_col(
      rt,
      "verification_status",
      rep("custom", n_r)
    )
  )

  .iza_validate_rules_values(out)
  out
}

.iza_rule_chr_col <- function(rt, col_nm, default_vec) {
  if (!rlang::has_name(rt, col_nm)) {
    return(as.character(default_vec))
  }
  vals <- as.character(rt[[col_nm]])
  bad <- is.na(vals) | !nzchar(trimws(vals))
  if (any(bad)) {
    vals[bad] <- as.character(default_vec)[bad]
  }
  vals
}

.iza_rule_year_col <- function(rt, col_nm, default_val) {
  n_r <- nrow(rt)
  if (!rlang::has_name(rt, col_nm)) {
    return(rep(as.integer(default_val), n_r))
  }
  raw <- rt[[col_nm]]
  if (n_r == 0L) {
    return(integer(0))
  }
  if (
    !is.numeric(raw) ||
      any(!is.finite(raw)) ||
      any(raw != floor(raw)) ||
      any(abs(raw) > .Machine$integer.max)
  ) {
    .iza_abort_input(
      "Rule column {.field {col_nm}} must be finite integer-valued numeric
       within 32-bit integer range.",
      sub_class = "whep_zero_audit_rules_error"
    )
  }
  as.integer(raw)
}

.iza_validate_rules_values <- function(rt) {
  if (nrow(rt) == 0L) {
    return(invisible(TRUE))
  }
  if (any(is.na(rt$polity_code) | !nzchar(trimws(rt$polity_code)))) {
    .iza_abort_input(
      "Rule column {.field polity_code} must not contain missing or empty values.",
      sub_class = "whep_zero_audit_rules_error"
    )
  }
  if (any(is.na(rt$item_code) | !nzchar(trimws(rt$item_code)))) {
    .iza_abort_input(
      "Rule column {.field item_code} must not contain missing or empty values.",
      sub_class = "whep_zero_audit_rules_error"
    )
  }
  if (any(rt$start_year > rt$end_year)) {
    .iza_abort_input(
      "Rule {.field start_year} must be <= {.field end_year}.",
      sub_class = "whep_zero_audit_rules_error"
    )
  }
  valid_dec <- c("structural_zero", "not_applicable")
  bad_dec <- setdiff(unique(rt$decision), valid_dec)
  if (length(bad_dec) > 0L) {
    .iza_abort_input(
      "Invalid rule {.field decision} value{?s}: {.val {bad_dec}}.",
      sub_class = "whep_zero_audit_rules_error"
    )
  }
  invisible(TRUE)
}

.iza_official_flags <- function() {
  rel <- read_flag_reliability()
  rel$flag[rel$tier %in% c("official", "unofficial")]
}

.iza_official_mask <- function(df, flag_nm) {
  n <- nrow(df)
  if (is.null(flag_nm)) {
    return(rep(FALSE, n))
  }
  flags <- as.character(df[[flag_nm]])
  valid <- .iza_official_flags()
  !is.na(flags) & (flags %in% valid)
}

.iza_series_geometry <- function(grp_id, yr_vec, val_vec) {
  n <- length(val_vec)
  is_na <- is.na(val_vec)
  is_pos <- !is_na & val_vec > 0
  is_neg <- !is_na & val_vec < 0
  is_zero <- !is_na & val_vec == 0

  pos_idx <- data.table::fifelse(is_pos, seq_len(n), NA_integer_)
  last_pos <- data.table::nafill(pos_idx, type = "locf")
  next_pos <- data.table::nafill(pos_idx, type = "nocb")

  same_prev <- !is.na(last_pos) & (grp_id[last_pos] == grp_id)
  same_next <- !is.na(next_pos) & (grp_id[next_pos] == grp_id)

  prev_idx <- data.table::fifelse(!is_pos & same_prev, last_pos, NA_integer_)
  next_idx <- data.table::fifelse(!is_pos & same_next, next_pos, NA_integer_)

  prev_yr <- yr_vec[prev_idx]
  prev_val <- val_vec[prev_idx]
  next_yr <- yr_vec[next_idx]
  next_val <- val_vec[next_idx]

  has_prev <- !is.na(prev_yr)
  has_next <- !is.na(next_yr)

  zero_pos <- rep(NA_character_, n)
  z_idx <- which(is_zero)
  if (length(z_idx) > 0L) {
    hp <- has_prev[z_idx]
    hn <- has_next[z_idx]
    zp <- rep("all_zero", length(z_idx))
    zp[hp & hn] <- "interior"
    zp[!hp & hn] <- "leading"
    zp[hp & !hn] <- "trailing"
    zero_pos[z_idx] <- zp
  }

  is_int_zero <- is_zero & has_prev & has_next

  run_key <- data.table::rleid(grp_id, is_zero)
  run_lens <- tabulate(run_key)[run_key]
  zero_run_len <- data.table::fifelse(is_zero, run_lens, NA_integer_)

  run_start <- is_zero & c(TRUE, run_key[-1L] != run_key[-n])
  g_run_tot <- cumsum(run_start)
  first_g <- if (n == 1L) 1L else c(1L, which(grp_id[-1L] != grp_id[-n]) + 1L)
  g_offset <- c(0L, g_run_tot[first_g[-1L] - 1L])
  zero_run_id <- data.table::fifelse(
    is_zero,
    g_run_tot - g_offset[grp_id],
    NA_integer_
  )

  list(
    is_na = is_na,
    is_pos = is_pos,
    is_neg = is_neg,
    is_zero = is_zero,
    prev_pos_year = prev_yr,
    prev_pos_value = prev_val,
    next_pos_year = next_yr,
    next_pos_value = next_val,
    zero_position = zero_pos,
    is_interior_zero = is_int_zero,
    run_key = run_key,
    zero_run_id = zero_run_id,
    zero_run_length = zero_run_len
  )
}

.iza_rule_item_col <- function(ic_type, df_names) {
  if (ic_type %in% df_names) {
    return(ic_type)
  }
  if (identical(ic_type, "item_code")) {
    cands <- intersect(
      c("item_code", "item_prod_code", "item_cbs_code"),
      df_names
    )
    return(if (length(cands) > 0L) cands[[1L]] else NULL)
  }
  has_typed <- any(c("item_prod_code", "item_cbs_code") %in% df_names)
  if (!has_typed && ("item_code" %in% df_names)) {
    return("item_code")
  }
  NULL
}

.iza_index_item_col <- function(col_nm, df, rule_items) {
  v <- as.character(df[[col_nm]])
  keep <- !is.na(v) & (data.table::chmatch(v, rule_items, nomatch = 0L) > 0L)
  if (!any(keep)) {
    return(list())
  }
  rows <- which(keep)
  split(rows, v[rows])
}

.iza_build_match_ctx <- function(df, rules, val_nm, yr_vec) {
  df_names <- names(df)
  pol_col <- if ("polity_code" %in% df_names) {
    "polity_code"
  } else if ("reporting_polity_code" %in% df_names) {
    "reporting_polity_code"
  } else {
    NULL
  }
  pol_vec <- if (is.null(pol_col)) NULL else as.character(df[[pol_col]])

  has_elem <- "element" %in% df_names
  elem_vec <- if (has_elem) {
    tolower(trimws(as.character(df[["element"]])))
  } else {
    NULL
  }

  has_dom <- "domain" %in% df_names
  dom_vec <- if (has_dom) {
    tolower(trimws(as.character(df[["domain"]])))
  } else {
    NULL
  }

  rule_ic_cols <- unique(vapply(
    unique(rules$item_code_type),
    function(tp) .iza_rule_item_col(tp, df_names) %||% "",
    character(1)
  ))
  rule_ic_cols <- rule_ic_cols[nzchar(rule_ic_cols)]
  rule_items <- unique(rules$item_code)
  ic_idx <- stats::setNames(
    lapply(
      rule_ic_cols,
      .iza_index_item_col,
      df = df,
      rule_items = rule_items
    ),
    rule_ic_cols
  )

  list(
    df_names = df_names,
    val_nm_low = tolower(val_nm),
    yr_vec = yr_vec,
    min_yr = min(yr_vec),
    max_yr = max(yr_vec),
    pol_vec = pol_vec,
    pol_uniques = if (is.null(pol_vec)) {
      character(0)
    } else {
      unique(pol_vec[!is.na(pol_vec)])
    },
    has_elem = has_elem,
    elem_vec = elem_vec,
    elem_uniques = if (has_elem) {
      unique(elem_vec[!is.na(elem_vec)])
    } else {
      character(0)
    },
    has_dom = has_dom,
    dom_vec = dom_vec,
    dom_uniques = if (has_dom) {
      unique(dom_vec[!is.na(dom_vec)])
    } else {
      character(0)
    },
    ic_idx = ic_idx
  )
}

.iza_eval_one_rule <- function(r, rules, ctx) {
  ic_col <- .iza_rule_item_col(rules$item_code_type[[r]], ctx$df_names)
  if (is.null(ic_col)) {
    return(integer(0))
  }
  cand <- ctx$ic_idx[[ic_col]][[rules$item_code[[r]]]]
  if (is.null(cand) || length(cand) == 0L) {
    return(integer(0))
  }

  y0 <- rules$start_year[[r]]
  y1 <- rules$end_year[[r]]
  if (ctx$max_yr < y0 || ctx$min_yr > y1) {
    return(integer(0))
  }

  pol_rule <- rules$polity_code[[r]]
  pol_wild <- identical(pol_rule, "*")
  if (!pol_wild && !(pol_rule %in% ctx$pol_uniques)) {
    return(integer(0))
  }

  dom_rule <- tolower(trimws(rules$domain[[r]]))
  dom_wild <- identical(dom_rule, "*")
  if (ctx$has_dom && !dom_wild && !(dom_rule %in% ctx$dom_uniques)) {
    return(integer(0))
  }

  elem_rule <- tolower(trimws(rules$element[[r]]))
  elem_wild <- identical(elem_rule, "*")
  dec <- rules$decision[[r]]
  if (!.iza_element_compatible(ctx, elem_rule, elem_wild, dec)) {
    return(integer(0))
  }

  yr_c <- ctx$yr_vec[cand]
  hit <- yr_c >= y0 & yr_c <= y1
  if (!pol_wild) {
    p_c <- ctx$pol_vec[cand]
    hit <- hit & !is.na(p_c) & p_c == pol_rule
  }
  if (ctx$has_dom && !dom_wild) {
    d_c <- ctx$dom_vec[cand]
    hit <- hit & !is.na(d_c) & d_c == dom_rule
  }
  if (ctx$has_elem && !elem_wild) {
    e_c <- ctx$elem_vec[cand]
    hit <- hit & !is.na(e_c) & e_c == elem_rule
  }
  cand[hit]
}

.iza_element_compatible <- function(ctx, elem_rule, elem_wild, dec) {
  if (elem_wild) {
    return(TRUE)
  }
  if (ctx$has_elem) {
    return(elem_rule %in% ctx$elem_uniques)
  }
  if (identical(ctx$val_nm_low, elem_rule)) {
    return(TRUE)
  }
  identical(ctx$val_nm_low, "value") &&
    identical(elem_rule, "production") &&
    identical(dec, "structural_zero")
}

.iza_match_rules <- function(df, rules, val_nm, yr_vec, val_vec) {
  n <- nrow(df)
  n_r <- nrow(rules)
  if (n_r == 0L) {
    return(list(
      rule_matched = rep(FALSE, n),
      rule_id = rep(NA_character_, n),
      rule_decision = rep(NA_character_, n),
      rule_coverage = .iza_empty_rule_coverage(rules)
    ))
  }

  ctx <- .iza_build_match_ctx(df, rules, val_nm, yr_vec)
  hits_list <- lapply(
    seq_len(n_r),
    .iza_eval_one_rule,
    rules = rules,
    ctx = ctx
  )

  is_na <- is.na(val_vec)
  is_zero <- !is_na & val_vec == 0
  is_pos <- !is_na & val_vec > 0

  n_match <- lengths(hits_list)
  n_zero_r <- vapply(
    hits_list,
    function(idx) sum(is_zero[idx]),
    integer(1)
  )
  n_na_r <- vapply(
    hits_list,
    function(idx) sum(is_na[idx]),
    integer(1)
  )
  n_conf_r <- vapply(
    hits_list,
    function(idx) sum(is_pos[idx]),
    integer(1)
  )

  # Apply specific-polity rules ahead of wildcard rules for cell attribution.
  prio_ord <- order(rules$polity_code == "*", seq_len(n_r))
  rule_matched <- rep(FALSE, n)
  rule_id_vec <- rep(NA_character_, n)
  rule_dec_vec <- rep(NA_character_, n)

  non_empty <- prio_ord[n_match[prio_ord] > 0L]
  if (length(non_empty) > 0L) {
    row_hits <- unlist(hits_list[non_empty], use.names = FALSE)
    rule_rep <- rep(non_empty, times = n_match[non_empty])
    keep <- !duplicated(row_hits)
    win_rows <- row_hits[keep]
    win_rules <- rule_rep[keep]
    rule_matched[win_rows] <- TRUE
    rule_id_vec[win_rows] <- rules$rule_id[win_rules]
    rule_dec_vec[win_rows] <- rules$decision[win_rules]
  }

  rule_cov <- tibble::tibble(
    rule_id = rules$rule_id,
    domain = rules$domain,
    polity_code = rules$polity_code,
    item_code_type = rules$item_code_type,
    item_code = rules$item_code,
    element = rules$element,
    start_year = rules$start_year,
    end_year = rules$end_year,
    decision = rules$decision,
    rule_type = rules$rule_type,
    verification_status = rules$verification_status,
    n_matched_cells = as.integer(n_match),
    n_zero_cells = as.integer(n_zero_r),
    n_na_cells = as.integer(n_na_r),
    n_conflict_positive_cells = as.integer(n_conf_r),
    covered_in_panel = n_match > 0L
  )

  list(
    rule_matched = rule_matched,
    rule_id = rule_id_vec,
    rule_decision = rule_dec_vec,
    rule_coverage = rule_cov
  )
}

.iza_empty_rule_coverage <- function(rules) {
  n_r <- nrow(rules)
  tibble::tibble(
    rule_id = rules$rule_id,
    domain = rules$domain,
    polity_code = rules$polity_code,
    item_code_type = rules$item_code_type,
    item_code = rules$item_code,
    element = rules$element,
    start_year = rules$start_year,
    end_year = rules$end_year,
    decision = rules$decision,
    rule_type = rules$rule_type,
    verification_status = rules$verification_status,
    n_matched_cells = integer(n_r),
    n_zero_cells = integer(n_r),
    n_na_cells = integer(n_r),
    n_conflict_positive_cells = integer(n_r),
    covered_in_panel = rep(FALSE, n_r)
  )
}

.iza_classify_cells <- function(
  val_vec,
  geom,
  rule_matched,
  is_official,
  threshold
) {
  n <- length(val_vec)
  z_cls <- rep("missing_na", n)
  z_cls[geom$is_pos] <- "positive"
  z_cls[geom$is_neg] <- "negative"

  is_zero <- geom$is_zero
  is_na <- geom$is_na

  # Explicit censoring-proximity band: nearest bracketing positive neighbor(s)
  # are within 2 * threshold (no positive neighbors -> not MNAR).
  near_thr <- rep(FALSE, n)
  if (!is.null(threshold)) {
    z_idx <- which(is_zero)
    if (length(z_idx) > 0L) {
      pv <- geom$prev_pos_value[z_idx]
      nv <- geom$next_pos_value[z_idx]
      has_nbr <- !is.na(pv) | !is.na(nv)
      max_nbr <- pmax(
        data.table::fcoalesce(pv, -Inf),
        data.table::fcoalesce(nv, -Inf)
      )
      near_thr[z_idx] <- has_nbr & (max_nbr <= 2 * threshold)
    }
  }

  z_cls[is_zero] <- "undocumented_zero_fill"
  z_cls[is_zero & near_thr] <- "mnar_below_threshold"
  z_cls[is_zero & is_official] <- "explicit_observed_zero"
  z_cls[(is_zero | is_na) & rule_matched] <- "structural_zero_rule"

  rule_conflict <- rule_matched & geom$is_pos
  list(zero_class = z_cls, rule_conflict = rule_conflict)
}

.iza_attach_cell_cols <- function(sorted, geom, rule_res, is_official, cls) {
  out <- as.list(sorted)
  out[["zero_class"]] <- cls$zero_class
  out[["zero_position"]] <- geom$zero_position
  out[["is_interior_zero"]] <- geom$is_interior_zero
  out[["zero_run_id"]] <- geom$zero_run_id
  out[["zero_run_length"]] <- geom$zero_run_length
  out[["prev_pos_year"]] <- geom$prev_pos_year
  out[["prev_pos_value"]] <- geom$prev_pos_value
  out[["next_pos_year"]] <- geom$next_pos_year
  out[["next_pos_value"]] <- geom$next_pos_value
  out[["is_official_flag"]] <- is_official
  out[["rule_matched"]] <- rule_res$rule_matched
  out[["rule_id"]] <- rule_res$rule_id
  out[["rule_decision"]] <- rule_res$rule_decision
  out[["rule_conflict"]] <- cls$rule_conflict
  tibble::new_tibble(out, nrow = nrow(sorted))
}

.iza_build_interior_runs <- function(
  sorted,
  grp_cols,
  yr_vec,
  geom,
  rule_matched,
  is_official,
  zero_class
) {
  int_idx <- which(geom$is_interior_zero)
  if (length(int_idx) == 0L) {
    base_keys <- sorted[0L, grp_cols, drop = FALSE]
    tbl <- tibble::as_tibble(base_keys)
    tbl[["zero_run_id"]] <- integer(0)
    tbl[["start_year"]] <- integer(0)
    tbl[["end_year"]] <- integer(0)
    tbl[["run_length"]] <- integer(0)
    tbl[["run_span_years"]] <- integer(0)
    tbl[["prev_pos_year"]] <- integer(0)
    tbl[["prev_pos_value"]] <- numeric(0)
    tbl[["next_pos_year"]] <- integer(0)
    tbl[["next_pos_value"]] <- numeric(0)
    tbl[["any_rule_backed"]] <- logical(0)
    tbl[["any_official_flag"]] <- logical(0)
    tbl[["n_undocumented_zero_fill"]] <- integer(0)
    tbl[["n_mnar_below_threshold"]] <- integer(0)
    return(list(table = tbl, first_idx = integer(0), run_len = integer(0)))
  }

  rk_id <- data.table::rleid(geom$run_key[int_idx])
  n_runs <- rk_id[[length(rk_id)]]
  first_in <- int_idx[!duplicated(rk_id)]
  last_in <- int_idx[!duplicated(rk_id, fromLast = TRUE)]
  run_len <- tabulate(rk_id, nbins = n_runs)

  any_rule <- tabulate(rk_id[rule_matched[int_idx]], nbins = n_runs) > 0L
  any_off <- tabulate(rk_id[is_official[int_idx]], nbins = n_runs) > 0L
  n_undoc <- tabulate(
    rk_id[zero_class[int_idx] == "undocumented_zero_fill"],
    nbins = n_runs
  )
  n_mnar <- tabulate(
    rk_id[zero_class[int_idx] == "mnar_below_threshold"],
    nbins = n_runs
  )

  start_yr <- yr_vec[first_in]
  end_yr <- yr_vec[last_in]

  tbl <- tibble::as_tibble(sorted[first_in, grp_cols, drop = FALSE])
  tbl[["zero_run_id"]] <- geom$zero_run_id[first_in]
  tbl[["start_year"]] <- start_yr
  tbl[["end_year"]] <- end_yr
  tbl[["run_length"]] <- as.integer(run_len)
  tbl[["run_span_years"]] <- as.integer(end_yr - start_yr + 1L)
  tbl[["prev_pos_year"]] <- geom$prev_pos_year[first_in]
  tbl[["prev_pos_value"]] <- geom$prev_pos_value[first_in]
  tbl[["next_pos_year"]] <- geom$next_pos_year[first_in]
  tbl[["next_pos_value"]] <- geom$next_pos_value[first_in]
  tbl[["any_rule_backed"]] <- any_rule
  tbl[["any_official_flag"]] <- any_off
  tbl[["n_undocumented_zero_fill"]] <- as.integer(n_undoc)
  tbl[["n_mnar_below_threshold"]] <- as.integer(n_mnar)

  list(table = tbl, first_idx = first_in, run_len = as.integer(run_len))
}

.iza_build_by_group <- function(
  sorted,
  grp_cols,
  grp_id,
  geom,
  zero_class,
  rule_conflict,
  int_runs
) {
  first_g <- which(!duplicated(grp_id))
  n_g <- length(first_g)

  n_rows <- tabulate(grp_id, nbins = n_g)
  n_pos <- tabulate(grp_id[zero_class == "positive"], nbins = n_g)
  n_neg <- tabulate(grp_id[zero_class == "negative"], nbins = n_g)
  n_zero <- tabulate(grp_id[geom$is_zero], nbins = n_g)
  n_miss <- tabulate(grp_id[zero_class == "missing_na"], nbins = n_g)
  n_sz <- tabulate(grp_id[zero_class == "structural_zero_rule"], nbins = n_g)
  n_obs0 <- tabulate(
    grp_id[zero_class == "explicit_observed_zero"],
    nbins = n_g
  )
  n_undoc <- tabulate(
    grp_id[zero_class == "undocumented_zero_fill"],
    nbins = n_g
  )
  n_mnar <- tabulate(grp_id[zero_class == "mnar_below_threshold"], nbins = n_g)
  n_int_c <- tabulate(grp_id[geom$is_interior_zero], nbins = n_g)
  n_int_r <- tabulate(grp_id[int_runs$first_idx], nbins = n_g)
  n_conf <- tabulate(grp_id[rule_conflict], nbins = n_g)

  max_run <- integer(n_g)
  if (length(int_runs$first_idx) > 0L) {
    r_grp <- grp_id[int_runs$first_idx]
    ord_r <- order(r_grp, -int_runs$run_len)
    top_r <- ord_r[!duplicated(r_grp[ord_r])]
    max_run[r_grp[top_r]] <- int_runs$run_len[top_r]
  }

  out <- tibble::as_tibble(sorted[first_g, grp_cols, drop = FALSE])
  out[["n_rows"]] <- as.integer(n_rows)
  out[["n_positive"]] <- as.integer(n_pos)
  out[["n_negative"]] <- as.integer(n_neg)
  out[["n_zero"]] <- as.integer(n_zero)
  out[["n_missing_na"]] <- as.integer(n_miss)
  out[["n_structural_zero_rule"]] <- as.integer(n_sz)
  out[["n_explicit_observed_zero"]] <- as.integer(n_obs0)
  out[["n_undocumented_zero_fill"]] <- as.integer(n_undoc)
  out[["n_mnar_below_threshold"]] <- as.integer(n_mnar)
  out[["n_interior_zero_cells"]] <- as.integer(n_int_c)
  out[["n_interior_zero_runs"]] <- as.integer(n_int_r)
  out[["max_interior_zero_run"]] <- as.integer(max_run)
  out[["n_rule_conflicts"]] <- as.integer(n_conf)
  out[["has_undocumented_zero_fill"]] <- n_undoc > 0L
  out[["has_interior_zero_run"]] <- n_int_r > 0L
  out[["zero_share"]] <- n_zero / n_rows
  out[["undocumented_zero_share"]] <- data.table::fifelse(
    n_zero > 0L,
    n_undoc / n_zero,
    NA_real_
  )
  out
}

.iza_build_summary <- function(
  geom,
  zero_class,
  rule_conflict,
  by_group,
  int_runs,
  rule_cov,
  threshold
) {
  n_rows <- length(zero_class)
  n_ser <- nrow(by_group)
  n_zero <- sum(geom$is_zero)
  n_sz_z <- sum(geom$is_zero & zero_class == "structural_zero_rule")

  n_ser_z <- sum(by_group$n_zero > 0L)
  n_ser_u <- sum(by_group$has_undocumented_zero_fill)
  n_ser_i <- sum(by_group$has_interior_zero_run)

  n_rules <- nrow(rule_cov)
  n_rmatch <- sum(rule_cov$covered_in_panel)

  tibble::tibble(
    n_rows = as.integer(n_rows),
    n_series = as.integer(n_ser),
    n_positive = as.integer(sum(zero_class == "positive")),
    n_negative = as.integer(sum(zero_class == "negative")),
    n_zero = as.integer(n_zero),
    n_missing_na = as.integer(sum(zero_class == "missing_na")),
    n_structural_zero_rule = as.integer(
      sum(zero_class == "structural_zero_rule")
    ),
    n_explicit_observed_zero = as.integer(
      sum(zero_class == "explicit_observed_zero")
    ),
    n_undocumented_zero_fill = as.integer(
      sum(zero_class == "undocumented_zero_fill")
    ),
    n_mnar_below_threshold = as.integer(
      sum(zero_class == "mnar_below_threshold")
    ),
    n_interior_zero_cells = as.integer(sum(geom$is_interior_zero)),
    n_interior_zero_runs = as.integer(nrow(int_runs$table)),
    n_series_with_zeros = as.integer(n_ser_z),
    n_series_undocumented_zero = as.integer(n_ser_u),
    n_series_interior_zero_run = as.integer(n_ser_i),
    share_series_with_zeros = if (n_ser > 0L) n_ser_z / n_ser else NA_real_,
    share_series_undocumented_zero = if (n_ser > 0L) {
      n_ser_u / n_ser
    } else {
      NA_real_
    },
    share_series_interior_zero_run = if (n_ser > 0L) {
      n_ser_i / n_ser
    } else {
      NA_real_
    },
    n_rules_total = as.integer(n_rules),
    n_rules_matched = as.integer(n_rmatch),
    rule_coverage_share = if (n_rules > 0L) n_rmatch / n_rules else NA_real_,
    zero_rule_coverage_share = if (n_zero > 0L) n_sz_z / n_zero else NA_real_,
    n_rule_conflicts = as.integer(sum(rule_conflict)),
    threshold = if (is.null(threshold)) NA_real_ else threshold
  )
}

.iza_empty_result <- function(df, grp_cols, rules_tbl, threshold) {
  cells <- tibble::as_tibble(df)
  cells[["zero_class"]] <- character(0)
  cells[["zero_position"]] <- character(0)
  cells[["is_interior_zero"]] <- logical(0)
  cells[["zero_run_id"]] <- integer(0)
  cells[["zero_run_length"]] <- integer(0)
  cells[["prev_pos_year"]] <- integer(0)
  cells[["prev_pos_value"]] <- numeric(0)
  cells[["next_pos_year"]] <- integer(0)
  cells[["next_pos_value"]] <- numeric(0)
  cells[["is_official_flag"]] <- logical(0)
  cells[["rule_matched"]] <- logical(0)
  cells[["rule_id"]] <- character(0)
  cells[["rule_decision"]] <- character(0)
  cells[["rule_conflict"]] <- logical(0)

  by_group <- tibble::as_tibble(df[0L, grp_cols, drop = FALSE])
  by_group[["n_rows"]] <- integer(0)
  by_group[["n_positive"]] <- integer(0)
  by_group[["n_negative"]] <- integer(0)
  by_group[["n_zero"]] <- integer(0)
  by_group[["n_missing_na"]] <- integer(0)
  by_group[["n_structural_zero_rule"]] <- integer(0)
  by_group[["n_explicit_observed_zero"]] <- integer(0)
  by_group[["n_undocumented_zero_fill"]] <- integer(0)
  by_group[["n_mnar_below_threshold"]] <- integer(0)
  by_group[["n_interior_zero_cells"]] <- integer(0)
  by_group[["n_interior_zero_runs"]] <- integer(0)
  by_group[["max_interior_zero_run"]] <- integer(0)
  by_group[["n_rule_conflicts"]] <- integer(0)
  by_group[["has_undocumented_zero_fill"]] <- logical(0)
  by_group[["has_interior_zero_run"]] <- logical(0)
  by_group[["zero_share"]] <- numeric(0)
  by_group[["undocumented_zero_share"]] <- numeric(0)

  int_runs <- tibble::as_tibble(df[0L, grp_cols, drop = FALSE])
  int_runs[["zero_run_id"]] <- integer(0)
  int_runs[["start_year"]] <- integer(0)
  int_runs[["end_year"]] <- integer(0)
  int_runs[["run_length"]] <- integer(0)
  int_runs[["run_span_years"]] <- integer(0)
  int_runs[["prev_pos_year"]] <- integer(0)
  int_runs[["prev_pos_value"]] <- numeric(0)
  int_runs[["next_pos_year"]] <- integer(0)
  int_runs[["next_pos_value"]] <- numeric(0)
  int_runs[["any_rule_backed"]] <- logical(0)
  int_runs[["any_official_flag"]] <- logical(0)
  int_runs[["n_undocumented_zero_fill"]] <- integer(0)
  int_runs[["n_mnar_below_threshold"]] <- integer(0)

  rule_cov <- .iza_empty_rule_coverage(rules_tbl)
  n_rules <- nrow(rule_cov)

  summary_tbl <- tibble::tibble(
    n_rows = 0L,
    n_series = 0L,
    n_positive = 0L,
    n_negative = 0L,
    n_zero = 0L,
    n_missing_na = 0L,
    n_structural_zero_rule = 0L,
    n_explicit_observed_zero = 0L,
    n_undocumented_zero_fill = 0L,
    n_mnar_below_threshold = 0L,
    n_interior_zero_cells = 0L,
    n_interior_zero_runs = 0L,
    n_series_with_zeros = 0L,
    n_series_undocumented_zero = 0L,
    n_series_interior_zero_run = 0L,
    share_series_with_zeros = NA_real_,
    share_series_undocumented_zero = NA_real_,
    share_series_interior_zero_run = NA_real_,
    n_rules_total = as.integer(n_rules),
    n_rules_matched = 0L,
    rule_coverage_share = if (n_rules > 0L) 0 else NA_real_,
    zero_rule_coverage_share = NA_real_,
    n_rule_conflicts = 0L,
    threshold = if (is.null(threshold)) NA_real_ else threshold
  )

  structure(
    list(
      cells = cells,
      by_group = by_group,
      interior_zero_runs = int_runs,
      rule_coverage = rule_cov,
      summary = summary_tbl
    ),
    class = c("whep_zero_audit", "list")
  )
}
