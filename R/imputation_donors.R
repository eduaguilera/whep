#' Impute missing panel cells from hierarchical L1-L5 donor pools
#'
#' @description
#' Fills missing values in a `polity_code`-keyed panel using a five-level donor
#' hierarchy (L1 same-polity item group, L2 UN sub-region `region_un_sub`, L3
#' WHEP region `region`, L4 `continent`, L5 global), resolving geographic
#' attributes directly from [polity_regions] via `match()` with zero legacy
#' `area_code` or `regions_full` lookups. Supports cross-sectional share/rate
#' transfer (`mode = "share"`) and anchored growth-rate transfer
#' (`mode = "growth"`), configurable minimum donor counts (`min_donors`),
#' three pooling methods (`"ratio_of_sums"`, `"median"`, `"inverse_variance"`),
#' largest-donor dominance tracking (`donor_max_share`, `donor_dominant`),
#' provenance logging (`donor_level`, `n_donors`), and opt-in log-scale
#' uncertainty (`include_uncertainty = FALSE` by default).
#'
#' @param data A data frame or tibble containing one row per
#'   `(polity_col, item_col, .by, time_col)` cell.
#' @param value_col Numeric value column to impute (unquoted or string).
#' @param polity_col Character polity key column (unquoted or string).
#'   Default: `polity_code`.
#' @param time_col Integer-valued time index column (unquoted or string).
#'   Default: `year`.
#' @param method Character scalar specifying donor pooling weights. One of
#'   `"ratio_of_sums"` (default), `"median"`, or `"inverse_variance"`.
#' @param include_uncertainty Logical scalar; if `FALSE` (default), returns
#'   only core provenance columns. If `TRUE`, appends `imputation_status`,
#'   `value_sd_log`, `value_lower`, and `value_upper`.
#' @param options Named list of donor-imputation options. Recognised entries:
#'   - `mode`: Transfer mode, `"share"` (default, cross-sectional level/ratio
#'     pooling in the same year) or `"growth"` (year-to-year donor growth
#'     chained from observed target anchors and bridged across interior gaps).
#'   - `item_col`: Optional character column name identifying the commodity or
#'     item. Default: `NULL`.
#'   - `item_group_col`: Optional character column name supplying item groups
#'     for `L1_item_group`. When `NULL` and `item_col` is `"item_prod_code"` or
#'     `"item_cbs_code"`, groups are resolved from [items_prod_full]
#'     (`Cat_FAO1`) or [items_full] (`comm_group`). Default: `NULL`.
#'   - `.by`: Optional character vector of extra stratification columns (such
#'     as `"element"`) that donors must match. Default: `NULL`.
#'   - `weight_col`: Optional numeric column name of positive donor weights
#'     used by `"ratio_of_sums"`. Default: `NULL`.
#'   - `denominator_col`: Optional numeric column name of positive activity
#'     denominators for `mode = "share"` (pools `value / denominator` and
#'     multiplies by the target denominator). Default: `NULL`.
#'   - `sd_col`: Optional numeric column name of per-row log-scale observation
#'     SDs. Default: `NULL`.
#'   - `flag_col`: Optional character column name of observation flags mapped
#'     via `reliability` when `sd_col` is `NULL`. Default: `NULL`.
#'   - `reliability`: Optional flag-to-SD lookup tibble with columns `flag` and
#'     `obs_sd_log` (defaults to [default_flag_reliability()]). Default: `NULL`.
#'   - `default_sd`: Positive fallback observation SD for `"inverse_variance"`
#'     when `sd_col` and `flag_col` are absent or unmapped. Default: `0.20`.
#'   - `weak_obs_col`: Optional logical column name; rows with `TRUE` are
#'     excluded from donor pools while keeping their own observed values.
#'     Default: `NULL`.
#'   - `status_col`: Optional character column name (for example from
#'     [classify_panel_cells()]); `"not_applicable"`, `"structural_zero"`, and
#'     `"published_zero"` rows are preserved untouched, and `"not_applicable"`
#'     and `"structural_zero"` are excluded from donor pools. Default: `NULL`.
#'   - `levels`: Character vector ordering donor levels to try; non-empty
#'     subset of `c("L1_item_group", "L2_region_un_sub", "L3_region",
#'     "L4_continent", "L5_global")`. Default: all five in order.
#'   - `min_donors`: Positive integer scalar (default `3L`) or named positive
#'     integer vector giving the minimum donors required per level.
#'   - `max_donor_share`: Numeric scalar in `(0, 1]` threshold flagging
#'     single-donor dominance in `donor_dominant`. Default: `0.5`.
#'   - `on_dominance`: Action when `donor_max_share > max_donor_share`. One of
#'     `"flag"` (default, keep level and set `donor_dominant = TRUE`) or
#'     `"escalate"` (skip dominated level and try the next coarser level).
#'   - `polity_regions`: Optional override lookup table containing
#'     `polity_code`, `region_un_sub`, `region`, and `continent`. Defaults to
#'     [polity_regions].
#'   - `level`: Nominal coverage in `(0, 1)` for `value_lower` and
#'     `value_upper` when `include_uncertainty = TRUE`. Default: `0.90`.
#'
#' @return An ungrouped tibble sorted by
#'   `c(polity_col, item_col, .by, time_col)` preserving all input columns
#'   (with observed values in `value_col` unmodified), plus `donor_level`,
#'   `n_donors`, `donor_max_share`, `donor_dominant`, and `method_donor`. When
#'   `include_uncertainty = TRUE`, also appends `imputation_status`,
#'   `value_sd_log`, `value_lower`, and `value_upper`.
#'
#' @export
#'
#' @examples
#' panel <- tibble::tibble(
#'   polity_code = c(
#'     "ESP-1800-2025",
#'     "PRT-1800-2025",
#'     "ITA-1947-2025",
#'     "GRC-1947-2025"
#'   ),
#'   year = rep(2020L, 4L),
#'   yield = c(NA_real_, 3.2, 3.8, 3.5),
#'   area = c(100, 80, 120, 100)
#' )
#' fill_donor_share(
#'   panel,
#'   yield,
#'   method = "ratio_of_sums",
#'   options = list(weight_col = "area", min_donors = 3L)
#' )
fill_donor_share <- function(
  data,
  value_col,
  polity_col = polity_code,
  time_col = year,
  method = c("ratio_of_sums", "median", "inverse_variance"),
  include_uncertainty = FALSE,
  options = list()
) {
  method <- rlang::arg_match(method)
  val_nm <- .panel_resolve_col(rlang::enquo(value_col), "value_col")
  pol_nm <- .panel_resolve_col(rlang::enquo(polity_col), "polity_col")
  time_nm <- .panel_resolve_col(rlang::enquo(time_col), "time_col")
  .dnr_check_bool(include_uncertainty, "include_uncertainty")

  opt <- .dnr_parse_options(options, data, method)
  .dnr_validate_data(data, val_nm, pol_nm, time_nm, opt)

  if (nrow(data) == 0L) {
    return(whep_carry_access(
      .dnr_empty_output(data, include_uncertainty),
      data
    ))
  }

  work <- .dnr_prepare_work(data, val_nm, pol_nm, time_nm, opt, method)
  filled <- if (identical(opt$mode, "share")) {
    .dnr_run_share(work, method, opt)
  } else {
    .dnr_run_growth(work, method, opt)
  }

  out <- .dnr_finalize_output(
    work,
    filled,
    val_nm,
    method,
    include_uncertainty,
    opt
  )
  whep_carry_access(out, data)
}

#' Splice historical and modern panel data sources across an overlap window
#'
#' @description
#' Combines an older source (`old_data`) and a newer source (`new_data`) keyed
#' on `c(.by, time_col)` across a multi-year overlap window using `"ratio"`,
#' `"interp"`, or `"difference"` splicing. Enforces overlap count and stability
#' tolerances (`min_overlap`, `max_ratio_cv`, `max_ratio_spread`,
#' `max_diff_rel_sd`), records explicit seam metadata (`seam_year`,
#' `seam_jump_log`, `splice_status`, `splice_spread`), keeps anchor-source
#' observations untouched, and optionally propagates log-scale splice
#' uncertainty (`include_uncertainty = FALSE` by default).
#'
#' @param old_data A data frame or tibble containing the historical source.
#' @param new_data A data frame or tibble containing the newer source.
#' @param value_col Numeric value column present in both `old_data` and
#'   `new_data` (unquoted or string).
#' @param time_col Integer-valued time index column (unquoted or string).
#'   Default: `year`.
#' @param .by Optional character vector of grouping columns identifying series
#'   in both inputs. Default: `"polity_code"`.
#' @param method Character scalar naming the splicing rule. One of `"ratio"`
#'   (default), `"interp"`, or `"difference"`.
#' @param include_uncertainty Logical scalar; if `FALSE` (default), omits
#'   uncertainty columns. If `TRUE`, appends `imputation_status`,
#'   `value_sd_log`, `value_lower`, and `value_upper`.
#' @param options Named list of splicing options. Recognised entries:
#'   - `min_overlap`: Positive integer minimum overlapping years required to
#'     link a seam. Default: `3L`.
#'   - `overlap_years`: Optional integer vector restricting which overlap years
#'     calibrate the splice factor. Default: `NULL` (all overlap years).
#'   - `max_ratio_cv`: Positive numeric maximum allowed coefficient of
#'     variation (`sd / mean`) of overlap ratios for `"ratio"` and `"interp"`.
#'     Default: `0.25`.
#'   - `max_ratio_spread`: Numeric scalar `>= 1` capping `max(ratio) /
#'     min(ratio)` across overlap ratios. Default: `Inf`.
#'   - `max_diff_rel_sd`: Positive numeric maximum allowed relative SD of
#'     overlap differences (`sd(diff) / mean(|anchor|)`) for `"difference"`.
#'     Default: `0.25`.
#'   - `ratio_estimator`: Estimator for the pooled overlap ratio. One of
#'     `"geometric"` (default), `"median"`, or `"ratio_of_sums"`.
#'   - `diff_estimator`: Estimator for the pooled overlap difference. One of
#'     `"mean"` (default) or `"median"`.
#'   - `ratio_bounds`: Length-2 numeric vector `c(min, max)` clamping the
#'     pooled overlap ratio (`0 <= min < max`). Default: `c(0, Inf)`.
#'   - `anchor`: Reference source whose observed level is kept untouched. One
#'     of `"new"` (default) or `"old"`.
#'   - `benchmark_year`: Optional integer benchmark year held fixed under
#'     `method = "interp"`. Default: `NULL` (earliest pre-overlap year when
#'     `anchor = "new"`, latest post-overlap year when `anchor = "old"`).
#'   - `sd_col`: Optional numeric column name of log-scale observation SDs in
#'     `old_data` and/or `new_data` for uncertainty propagation. Default:
#'     `NULL`.
#'   - `flag_col`: Optional character column name of observation flags mapped
#'     via `reliability` when `sd_col` is `NULL`. Default: `NULL`.
#'   - `reliability`: Optional flag-to-SD lookup tibble (defaults to
#'     [default_flag_reliability()]). Default: `NULL`.
#'   - `level`: Nominal interval coverage in `(0, 1)` when
#'     `include_uncertainty = TRUE`. Default: `0.90`.
#'
#' @return An ungrouped tibble sorted by `c(.by, time_col)` containing the
#'   grouping keys, `time_col`, spliced `value_col`, `value_old`, `value_new`,
#'   `source_splice`, `splice_status`, `method_splice`, `seam_year`,
#'   `seam_jump_log`, `n_overlap`, `overlap_ratio`, `overlap_ratio_cv`,
#'   `overlap_diff`, `overlap_diff_sd`, and `splice_spread`. When
#'   `include_uncertainty = TRUE`, also appends `imputation_status`,
#'   `value_sd_log`, `value_lower`, and `value_upper`.
#'
#' @export
#'
#' @examples
#' old_df <- tibble::tibble(
#'   polity_code = "ESP-1800-2025",
#'   year = 1958:1963,
#'   value = c(80, 85, 90, 100, 110, 120)
#' )
#' new_df <- tibble::tibble(
#'   polity_code = "ESP-1800-2025",
#'   year = 1961:1965,
#'   value = c(120, 132, 144, 156, 168)
#' )
#' splice_panel_sources(old_df, new_df, value, method = "ratio")
splice_panel_sources <- function(
  old_data,
  new_data,
  value_col,
  time_col = year,
  .by = "polity_code",
  method = c("ratio", "interp", "difference"),
  include_uncertainty = FALSE,
  options = list()
) {
  method <- rlang::arg_match(method)
  val_nm <- .panel_resolve_col(rlang::enquo(value_col), "value_col")
  time_nm <- .panel_resolve_col(rlang::enquo(time_col), "time_col")
  by_cols <- if (is.null(.by)) character(0) else .by
  .dnr_check_bool(include_uncertainty, "include_uncertainty")

  opt <- .spl_parse_options(options)
  .spl_validate_inputs(old_data, new_data, val_nm, time_nm, by_cols, opt)

  if (nrow(old_data) == 0L && nrow(new_data) == 0L) {
    return(whep_carry_access(
      .spl_empty_output(
        old_data,
        val_nm,
        time_nm,
        by_cols,
        include_uncertainty
      ),
      old_data,
      new_data
    ))
  }

  merged <- .spl_merge_sources(
    old_data,
    new_data,
    val_nm,
    time_nm,
    by_cols,
    opt
  )

  out <- .irp_spl_run(
    merged = merged,
    val_nm = val_nm,
    time_nm = time_nm,
    by_cols = by_cols,
    method = method,
    include_uncertainty = include_uncertainty,
    opt = opt
  )
  whep_carry_access(out, old_data, new_data)
}

# Shared helpers ---------------------------------------------------------------

.dnr_valid_levels <- function() {
  c(
    "L1_item_group",
    "L2_region_un_sub",
    "L3_region",
    "L4_continent",
    "L5_global"
  )
}

.dnr_check_bool <- function(x, arg_name) {
  if (!rlang::is_bool(x)) {
    cli::cli_abort("{.arg {arg_name}} must be a single `TRUE` or `FALSE`.")
  }
  invisible(TRUE)
}

.dnr_resolve_obs_sd <- function(data, sd_col, flag_col, rel, default_sd) {
  n <- nrow(data)
  if (!is.null(sd_col) && rlang::has_name(data, sd_col)) {
    s <- as.numeric(data[[sd_col]])
    bad <- is.nan(s) | (!is.na(s) & (!is.finite(s) | s <= 0))
    if (any(bad)) {
      cli::cli_abort(
        "Non-missing values in {.field {sd_col}} must be positive."
      )
    }
    s[is.na(s)] <- default_sd
    return(s)
  }
  if (!is.null(flag_col) && rlang::has_name(data, flag_col)) {
    tbl <- if (is.null(rel)) default_flag_reliability() else rel
    flags <- as.character(data[[flag_col]])
    hit <- match(flags, as.character(tbl$flag))
    s <- as.numeric(tbl$obs_sd_log[hit])
    s[!is.finite(s) | s <= 0] <- default_sd
    return(s)
  }
  rep(default_sd, n)
}

# Donor imputation option parsing & validation ---------------------------------

.dnr_parse_options <- function(options, data, method) {
  defaults <- list(
    mode = "share",
    item_col = NULL,
    item_group_col = NULL,
    .by = NULL,
    weight_col = NULL,
    denominator_col = NULL,
    sd_col = NULL,
    flag_col = NULL,
    reliability = NULL,
    default_sd = 0.20,
    weak_obs_col = NULL,
    status_col = NULL,
    levels = .dnr_valid_levels(),
    min_donors = 3L,
    max_donor_share = 0.5,
    on_dominance = "flag",
    polity_regions = NULL,
    level = 0.90
  )
  defaults <- .panel_merge_options(options, defaults)

  defaults$mode <- rlang::arg_match0(
    defaults$mode,
    c("share", "growth"),
    arg_nm = "options$mode"
  )
  defaults$on_dominance <- rlang::arg_match0(
    defaults$on_dominance,
    c("flag", "escalate"),
    arg_nm = "options$on_dominance"
  )
  defaults$levels <- .dnr_parse_levels(defaults$levels)
  defaults$min_donors <- .dnr_parse_min_donors(defaults$min_donors)
  .dnr_validate_opt_scalars(defaults)
  .dnr_validate_opt_cols(defaults, data, method)
  defaults
}

.dnr_parse_levels <- function(levels) {
  valid <- .dnr_valid_levels()
  if (
    !rlang::is_character(levels) ||
      length(levels) == 0L ||
      any(is.na(levels)) ||
      anyDuplicated(levels) > 0L
  ) {
    cli::cli_abort(
      "{.arg options$levels} must be a unique non-empty character vector."
    )
  }
  bad <- setdiff(levels, valid)
  if (length(bad) > 0L) {
    cli::cli_abort(
      "Unknown donor level{?s} in {.arg options$levels}: {.val {bad}}."
    )
  }
  levels
}

.dnr_parse_min_donors <- function(min_donors) {
  valid <- .dnr_valid_levels()
  if (
    !is.numeric(min_donors) ||
      length(min_donors) == 0L ||
      any(!is.finite(min_donors)) ||
      any(min_donors < 1) ||
      any(min_donors != floor(min_donors))
  ) {
    cli::cli_abort(
      "{.arg options$min_donors} must contain positive integers >= 1."
    )
  }
  if (length(min_donors) == 1L && is.null(names(min_donors))) {
    return(stats::setNames(rep(as.integer(min_donors), length(valid)), valid))
  }
  nms <- names(min_donors)
  if (is.null(nms) || any(!nzchar(nms)) || anyDuplicated(nms) > 0L) {
    cli::cli_abort(
      "Per-level {.arg options$min_donors} must be uniquely named by level."
    )
  }
  bad <- setdiff(nms, valid)
  if (length(bad) > 0L) {
    cli::cli_abort(
      "Unknown level{?s} in {.arg options$min_donors}: {.val {bad}}."
    )
  }
  out <- stats::setNames(rep(3L, length(valid)), valid)
  out[nms] <- as.integer(min_donors)
  out
}

.dnr_validate_opt_scalars <- function(opt) {
  mds <- opt$max_donor_share
  if (
    !is.numeric(mds) ||
      length(mds) != 1L ||
      !is.finite(mds) ||
      mds <= 0 ||
      mds > 1
  ) {
    cli::cli_abort(
      "{.arg options$max_donor_share} must be a finite number in (0, 1]."
    )
  }
  .panel_check_scalar_num(
    opt$default_sd,
    "options$default_sd",
    low = 0,
    open = TRUE
  )
  .panel_check_scalar_num(
    opt$level,
    "options$level",
    low = 0,
    high = 1,
    open = TRUE
  )
  .panel_check_reliability(opt$reliability)
  if (!is.null(opt$polity_regions)) {
    req <- c("polity_code", "region_un_sub", "region", "continent")
    if (
      !is.data.frame(opt$polity_regions) ||
        !all(req %in% names(opt$polity_regions))
    ) {
      cli::cli_abort(
        "{.arg options$polity_regions} must contain {.field {req}}."
      )
    }
  }
  invisible(TRUE)
}

.dnr_validate_opt_cols <- function(opt, data, method) {
  if (!is.data.frame(data)) {
    cli::cli_abort("{.arg data} must be a data frame or tibble.")
  }
  .panel_check_opt_col(opt$item_col, data, "item_col")
  .panel_check_opt_col(opt$item_group_col, data, "item_group_col")
  .panel_check_opt_col(opt$weight_col, data, "weight_col", numeric_only = TRUE)
  .panel_check_opt_col(
    opt$denominator_col,
    data,
    "denominator_col",
    numeric_only = TRUE
  )
  .panel_check_opt_col(opt$sd_col, data, "sd_col", numeric_only = TRUE)
  .panel_check_opt_col(opt$flag_col, data, "flag_col")
  .panel_check_opt_col(opt$weak_obs_col, data, "weak_obs_col")
  .panel_check_opt_col(opt$status_col, data, "status_col")
  if (!is.null(opt$.by)) {
    if (
      !rlang::is_character(opt$.by) || any(is.na(opt$.by) | !nzchar(opt$.by))
    ) {
      cli::cli_abort("{.arg options$.by} must be `NULL` or a character vector.")
    }
    miss <- setdiff(opt$.by, names(data))
    if (length(miss) > 0L) {
      cli::cli_abort("Column{?s} {.field {miss}} not found in {.arg data}.")
    }
  }
  if (!is.null(opt$denominator_col) && identical(opt$mode, "growth")) {
    cli::cli_abort(
      "{.arg options$denominator_col} is only supported with `mode = \"share\"`."
    )
  }
  if (!is.null(opt$weight_col) && nrow(data) > 0L) {
    w <- as.numeric(data[[opt$weight_col]])
    if (any(is.finite(w) & w < 0) || any(is.infinite(w) | is.nan(w))) {
      cli::cli_abort(
        "Column {.field {opt$weight_col}} must be finite and non-negative."
      )
    }
  }
  if (!is.null(opt$denominator_col) && nrow(data) > 0L) {
    d <- as.numeric(data[[opt$denominator_col]])
    if (any(is.finite(d) & d < 0) || any(is.infinite(d) | is.nan(d))) {
      cli::cli_abort(
        "Column {.field {opt$denominator_col}} must be finite and non-negative."
      )
    }
  }
  invisible(method)
}

.dnr_validate_data <- function(data, val_nm, pol_nm, time_nm, opt) {
  req <- unique(c(val_nm, pol_nm, time_nm))
  miss <- setdiff(req, names(data))
  if (length(miss) > 0L) {
    cli::cli_abort("Column{?s} {.field {miss}} not found in {.arg data}.")
  }
  if (nrow(data) == 0L) {
    return(invisible(TRUE))
  }
  v <- data[[val_nm]]
  if (!is.numeric(v) && !all(is.na(v))) {
    cli::cli_abort("Column {.field {val_nm}} must be numeric.")
  }
  if (any(is.infinite(v) | is.nan(v))) {
    cli::cli_abort("Column {.field {val_nm}} must not contain Inf or NaN.")
  }
  if (identical(opt$mode, "growth") && any(is.finite(v) & v < 0)) {
    cli::cli_abort(
      "Negative values in {.field {val_nm}} are invalid for `mode = \"growth\"`."
    )
  }
  t_vec <- data[[time_nm]]
  if (
    !is.numeric(t_vec) || any(!is.finite(t_vec)) || any(t_vec != floor(t_vec))
  ) {
    cli::cli_abort(
      "Column {.field {time_nm}} must be finite integer-valued numeric."
    )
  }
  p_vec <- data[[pol_nm]]
  if (!is.character(p_vec)) {
    cli::cli_abort("Column {.field {pol_nm}} must be character.")
  }
  key_cols <- unique(c(pol_nm, opt$item_col, opt$.by, time_nm))
  if (.irp_has_dup_keys(data, key_cols)) {
    cli::cli_abort("Duplicate {.field {key_cols}} keys found in {.arg data}.")
  }
  invisible(TRUE)
}

# Donor imputation data preparation --------------------------------------------

.dnr_prepare_work <- function(data, val_nm, pol_nm, time_nm, opt, method) {
  ser_cols <- unique(c(pol_nm, opt$item_col, opt$.by))
  sort_cols <- unique(c(ser_cols, time_nm))
  data_tbl <- .panel_as_tibble(data)
  ord <- .irp_radix_order(data_tbl, sort_cols)
  sorted <- data_tbl[ord, , drop = FALSE]
  n <- nrow(sorted)

  pol_vec <- as.character(sorted[[pol_nm]])
  reg_info <- .dnr_attach_regions(sorted, pol_vec, opt$polity_regions)
  item_vec <- if (is.null(opt$item_col)) {
    rep("..all_items..", n)
  } else {
    as.character(sorted[[opt$item_col]])
  }
  grp_vec <- .dnr_resolve_item_groups(sorted, item_vec, opt)
  by_vec <- .dnr_make_by_key(sorted, opt$.by)

  val_vec <- as.numeric(sorted[[val_nm]])
  w_vec <- if (is.null(opt$weight_col)) {
    rep(1, n)
  } else {
    as.numeric(sorted[[opt$weight_col]])
  }
  d_vec <- if (is.null(opt$denominator_col)) {
    rep(NA_real_, n)
  } else {
    as.numeric(sorted[[opt$denominator_col]])
  }

  has_sd_input <- !is.null(opt$sd_col) || !is.null(opt$flag_col)
  sd_fallback <- if (identical(method, "inverse_variance") || has_sd_input) {
    opt$default_sd
  } else {
    0
  }
  obs_sd <- .dnr_resolve_obs_sd(
    sorted,
    opt$sd_col,
    opt$flag_col,
    opt$reliability,
    sd_fallback
  )

  flags <- .dnr_row_eligibility(sorted, val_vec, opt)

  list(
    sorted = sorted,
    ser_cols = ser_cols,
    n = n,
    pol = pol_vec,
    time = as.integer(sorted[[time_nm]]),
    item = item_vec,
    item_grp = grp_vec,
    by_key = by_vec,
    reg_sub = reg_info$region_un_sub,
    reg = reg_info$region,
    cont = reg_info$continent,
    val = val_vec,
    weight = w_vec,
    denom = d_vec,
    obs_sd = obs_sd,
    has_sd_input = has_sd_input || identical(method, "inverse_variance"),
    is_obs = flags$is_obs,
    is_protected = flags$is_protected,
    can_donate = flags$can_donate,
    status_in = flags$status_in
  )
}

.dnr_make_by_key <- function(sorted, cols) {
  n <- nrow(sorted)
  if (is.null(cols) || length(cols) == 0L) {
    return(rep("..all..", n))
  }
  if (length(cols) == 1L) {
    return(as.character(sorted[[cols]]))
  }
  parts <- lapply(cols, .panel_col_as_char, df = sorted)
  has_na <- Reduce(`|`, lapply(parts, is.na))
  key <- do.call(paste, c(parts, list(sep = "\x1f")))
  key[has_na] <- NA_character_
  key
}

.dnr_attach_regions <- function(sorted, pol_vec, custom_pr) {
  pr <- if (is.null(custom_pr)) whep::polity_regions else custom_pr
  idx <- match(pol_vec, as.character(pr$polity_code))
  cols <- c("region_un_sub", "region", "continent")
  out <- purrr::map(
    rlang::set_names(cols),
    function(col) {
      from_pr <- as.character(pr[[col]][idx])
      if (rlang::has_name(sorted, col)) {
        dplyr::coalesce(as.character(sorted[[col]]), from_pr)
      } else {
        from_pr
      }
    }
  )
  out
}

.dnr_resolve_item_groups <- function(sorted, item_vec, opt) {
  if (!is.null(opt$item_group_col)) {
    return(as.character(sorted[[opt$item_group_col]]))
  }
  if (identical(opt$item_col, "item_prod_code")) {
    tbl <- whep::items_prod_full
    hit <- match(item_vec, as.character(tbl$item_prod_code))
    return(as.character(tbl$Cat_FAO1[hit]))
  }
  if (identical(opt$item_col, "item_cbs_code")) {
    tbl <- whep::items_full
    hit <- match(item_vec, as.character(tbl$item_cbs_code))
    return(as.character(tbl$comm_group[hit]))
  }
  rep(NA_character_, nrow(sorted))
}

.dnr_row_eligibility <- function(sorted, val_vec, opt) {
  n <- nrow(sorted)
  status_in <- if (is.null(opt$status_col)) {
    rep(NA_character_, n)
  } else {
    as.character(sorted[[opt$status_col]])
  }
  is_weak <- if (is.null(opt$weak_obs_col)) {
    rep(FALSE, n)
  } else {
    w <- as.logical(sorted[[opt$weak_obs_col]])
    !is.na(w) & w
  }
  prot_states <- c("not_applicable", "structural_zero", "published_zero")
  excl_states <- c("not_applicable", "structural_zero")
  is_protected <- !is.na(status_in) & status_in %in% prot_states
  is_excluded <- !is.na(status_in) & status_in %in% excl_states

  is_obs <- is.finite(val_vec) & !is_protected
  can_donate <- is.finite(val_vec) & !is_excluded & !is_weak
  list(
    is_obs = is_obs,
    is_protected = is_protected,
    can_donate = can_donate,
    status_in = status_in
  )
}

# Share / rate cross-sectional donor imputation --------------------------------

.dnr_run_share <- function(work, method, opt) {
  n <- work$n
  val_out <- work$val
  donor_lvl <- rep(NA_character_, n)
  n_donors <- rep(NA_integer_, n)
  max_share <- rep(NA_real_, n)
  sd_log <- ifelse(work$is_obs, work$obs_sd, NA_real_)
  status_out <- .dnr_init_status(work)

  miss_idx <- which(!work$is_obs & !work$is_protected)
  if (length(miss_idx) == 0L) {
    return(list(
      val = val_out,
      donor_level = donor_lvl,
      n_donors = n_donors,
      donor_max_share = max_share,
      sd_log = sd_log,
      status = status_out
    ))
  }

  has_denom <- !is.null(opt$denominator_col)
  rem <- miss_idx
  if (has_denom) {
    bad_d <- !is.finite(work$denom[rem]) | work$denom[rem] < 0
    if (any(bad_d)) {
      n_donors[rem[bad_d]] <- 0L
      status_out[rem[bad_d]] <- "unfilled"
      rem <- rem[!bad_d]
    }
  }
  if (length(rem) == 0L) {
    return(list(
      val = val_out,
      donor_level = donor_lvl,
      n_donors = n_donors,
      donor_max_share = max_share,
      sd_log = sd_log,
      status = status_out
    ))
  }

  eligible <- work$can_donate
  if (has_denom) {
    eligible <- eligible & is.finite(work$denom) & work$denom > 0
  } else if (!is.null(opt$weight_col)) {
    eligible <- eligible & is.finite(work$weight) & work$weight > 0
  }
  elig_idx <- which(eligible)

  if (length(elig_idx) > 0L) {
    escalate <- identical(opt$on_dominance, "escalate")
    for (lvl in opt$levels) {
      if (length(rem) == 0L) {
        break
      }
      if (identical(lvl, "L1_item_group") && is.null(opt$item_col)) {
        next
      }
      step <- .irp_dnr_share_level(
        rem = rem,
        elig_idx = elig_idx,
        work = work,
        lvl = lvl,
        method = method,
        opt = opt,
        has_denom = has_denom,
        escalate = escalate
      )
      if (length(step$filled_idx) > 0L) {
        fi <- step$filled_idx
        est <- if (has_denom) step$est * work$denom[fi] else step$est
        val_out[fi] <- est
        donor_lvl[fi] <- lvl
        n_donors[fi] <- step$n_donors
        max_share[fi] <- step$max_share
        sd_log[fi] <- ifelse(is.finite(est) & est > 0, step$sd_log, NA_real_)
        status_out[fi] <- "imputed"
        rem <- step$rem_idx
      }
    }
  }

  if (length(rem) > 0L) {
    n_donors[rem] <- 0L
    status_out[rem] <- "unfilled"
  }

  list(
    val = val_out,
    donor_level = donor_lvl,
    n_donors = n_donors,
    donor_max_share = max_share,
    sd_log = sd_log,
    status = status_out
  )
}

.irp_dnr_share_level <- function(
  rem,
  elig_idx,
  work,
  lvl,
  method,
  opt,
  has_denom,
  escalate
) {
  if (identical(lvl, "L1_item_group")) {
    r_ok <- !is.na(work$by_key[rem]) &
      !is.na(work$pol[rem]) &
      !is.na(work$item_grp[rem])
    if (!any(r_ok)) {
      return(list(filled_idx = integer(0), rem_idx = rem))
    }
    e_ok <- !is.na(work$by_key[elig_idx]) &
      !is.na(work$pol[elig_idx]) &
      !is.na(work$item_grp[elig_idx])
    if (!any(e_ok)) {
      return(list(filled_idx = integer(0), rem_idx = rem))
    }
    r_sub <- rem[r_ok]
    e_sub <- elig_idx[e_ok]
    req_k <- paste(
      work$by_key[r_sub],
      work$time[r_sub],
      work$pol[r_sub],
      work$item_grp[r_sub],
      sep = "\r"
    )
    el_k <- paste(
      work$by_key[e_sub],
      work$time[e_sub],
      work$pol[e_sub],
      work$item_grp[e_sub],
      sep = "\r"
    )
  } else if (identical(lvl, "L5_global")) {
    r_ok <- !is.na(work$by_key[rem]) & !is.na(work$item[rem])
    if (!any(r_ok)) {
      return(list(filled_idx = integer(0), rem_idx = rem))
    }
    e_ok <- !is.na(work$by_key[elig_idx]) & !is.na(work$item[elig_idx])
    if (!any(e_ok)) {
      return(list(filled_idx = integer(0), rem_idx = rem))
    }
    r_sub <- rem[r_ok]
    e_sub <- elig_idx[e_ok]
    req_k <- paste(
      work$by_key[r_sub],
      work$time[r_sub],
      work$item[r_sub],
      sep = "\r"
    )
    el_k <- paste(
      work$by_key[e_sub],
      work$time[e_sub],
      work$item[e_sub],
      sep = "\r"
    )
  } else {
    reg_vec <- switch(
      lvl,
      L2_region_un_sub = work$reg_sub,
      L3_region = work$reg,
      L4_continent = work$cont
    )
    r_ok <- !is.na(work$by_key[rem]) &
      !is.na(work$item[rem]) &
      !is.na(reg_vec[rem])
    if (!any(r_ok)) {
      return(list(filled_idx = integer(0), rem_idx = rem))
    }
    e_ok <- !is.na(work$by_key[elig_idx]) &
      !is.na(work$item[elig_idx]) &
      !is.na(reg_vec[elig_idx])
    if (!any(e_ok)) {
      return(list(filled_idx = integer(0), rem_idx = rem))
    }
    r_sub <- rem[r_ok]
    e_sub <- elig_idx[e_ok]
    req_k <- paste(
      work$by_key[r_sub],
      work$time[r_sub],
      work$item[r_sub],
      reg_vec[r_sub],
      sep = "\r"
    )
    el_k <- paste(
      work$by_key[e_sub],
      work$time[e_sub],
      work$item[e_sub],
      reg_vec[e_sub],
      sep = "\r"
    )
  }

  u_req <- unique(req_k)
  n_u <- length(u_req)
  m_el <- match(el_k, u_req)
  keep_el <- !is.na(m_el)
  if (!any(keep_el)) {
    return(list(filled_idx = integer(0), rem_idx = rem))
  }

  el_hit <- e_sub[keep_el]
  g_el <- m_el[keep_el]
  min_d <- opt$min_donors[[lvl]]
  counts <- tabulate(g_el, nbins = n_u)
  act_g <- which(counts >= min_d)
  if (length(act_g) == 0L) {
    return(list(filled_idx = integer(0), rem_idx = rem))
  }

  in_act <- counts[g_el] >= min_d
  donors_by_g <- split(el_hit[in_act], g_el[in_act])

  g_est <- rep(NA_real_, n_u)
  g_nd <- rep(NA_integer_, n_u)
  g_ms <- rep(NA_real_, n_u)
  g_sd <- rep(NA_real_, n_u)
  g_ok <- rep(FALSE, n_u)

  g_ids <- as.integer(names(donors_by_g))
  for (j in seq_along(donors_by_g)) {
    pooled <- .dnr_pool_share(
      donors_by_g[[j]],
      work,
      method,
      has_denom,
      opt$weight_col
    )
    if (!is.finite(pooled$estimate)) {
      next
    }
    if (escalate && pooled$max_share > opt$max_donor_share) {
      next
    }
    gi <- g_ids[[j]]
    g_est[[gi]] <- pooled$estimate
    g_nd[[gi]] <- pooled$n_donors
    g_ms[[gi]] <- pooled$max_share
    g_sd[[gi]] <- pooled$sd_log
    g_ok[[gi]] <- TRUE
  }

  if (!any(g_ok)) {
    return(list(filled_idx = integer(0), rem_idx = rem))
  }

  g_rem <- match(req_k, u_req)
  hit_r <- g_ok[g_rem]
  if (!any(hit_r)) {
    return(list(filled_idx = integer(0), rem_idx = rem))
  }

  filled_idx <- r_sub[hit_r]
  g_hit <- g_rem[hit_r]
  filled_mask <- rep(FALSE, length(rem))
  filled_mask[which(r_ok)[hit_r]] <- TRUE
  list(
    filled_idx = filled_idx,
    est = g_est[g_hit],
    n_donors = g_nd[g_hit],
    max_share = g_ms[g_hit],
    sd_log = g_sd[g_hit],
    rem_idx = rem[!filled_mask]
  )
}

.dnr_pool_share <- function(donors, work, method, has_denom, weight_col) {
  v <- work$val[donors]
  d <- work$denom[donors]
  w <- work$weight[donors]
  s <- work$obs_sd[donors]
  r <- if (has_denom) v / d else v
  n_d <- as.integer(length(donors))

  if (identical(method, "median")) {
    est <- stats::median(r)
    w_norm <- rep(1 / n_d, n_d)
    max_sh <- 1 / n_d
  } else if (identical(method, "inverse_variance")) {
    prec <- 1 / (s^2)
    w_norm <- prec / sum(prec)
    est <- sum(w_norm * r)
    max_sh <- max(w_norm)
  } else {
    if (has_denom) {
      w_norm <- d / sum(d)
      est <- sum(v) / sum(d)
      max_sh <- max(w_norm)
    } else if (!is.null(weight_col)) {
      w_norm <- w / sum(w)
      est <- sum(w * v) / sum(w)
      max_sh <- max(w_norm)
    } else {
      w_norm <- rep(1 / n_d, n_d)
      est <- mean(v)
      abs_sum <- sum(abs(v))
      max_sh <- if (abs_sum > 0) max(abs(v)) / abs_sum else 1 / n_d
    }
  }

  sd_pred <- .dnr_predictive_log_sd(r, w_norm, s, work$has_sd_input)
  list(
    estimate = est,
    n_donors = n_d,
    max_share = max_sh,
    sd_log = sd_pred
  )
}

.dnr_predictive_log_sd <- function(vals, w_norm, obs_sd, include_obs_sd) {
  obs_var <- if (include_obs_sd) sum((w_norm^2) * (obs_sd^2)) else 0
  pos <- is.finite(vals) & vals > 0
  if (sum(pos) < 2L) {
    return(sqrt(obs_var))
  }
  y <- log(vals[pos])
  w <- w_norm[pos]
  w <- w / sum(w)
  mu <- sum(w * y)
  denom_eff <- 1 - sum(w^2)
  between_var <- if (denom_eff > 1e-12) {
    sum(w * ((y - mu)^2)) / denom_eff
  } else {
    0
  }
  hhi <- sum(w^2)
  sqrt(between_var * (1 + hhi) + obs_var)
}

# Growth-rate donor imputation -------------------------------------------------

.dnr_run_growth <- function(work, method, opt) {
  n <- work$n
  val_out <- work$val
  donor_lvl <- rep(NA_character_, n)
  n_donors <- rep(NA_integer_, n)
  max_share <- rep(NA_real_, n)
  sd_log <- ifelse(work$is_obs, work$obs_sd, NA_real_)
  status_out <- .dnr_init_status(work)

  if (n == 0L) {
    return(list(
      val = val_out,
      donor_level = donor_lvl,
      n_donors = n_donors,
      donor_max_share = max_share,
      sd_log = sd_log,
      status = status_out
    ))
  }

  ser_id <- data.table::rleidv(work$sorted, cols = work$ser_cols)
  s_starts <- which(c(TRUE, ser_id[-1L] != ser_id[-n]))
  s_ends <- c(s_starts[-1L] - 1L, n)

  donor_pos <- work$can_donate & work$val > 0
  if (!is.null(opt$weight_col)) {
    donor_pos <- donor_pos & is.finite(work$weight) & work$weight > 0
  }
  dp_idx <- which(donor_pos)

  use_l1 <- "L1_item_group" %in% opt$levels && !is.null(opt$item_col)
  by_l1_env <- new.env(hash = TRUE, parent = emptyenv())
  if (use_l1 && length(dp_idx) > 0L) {
    ok_g <- !is.na(work$by_key[dp_idx]) &
      !is.na(work$pol[dp_idx]) &
      !is.na(work$item_grp[dp_idx]) &
      !is.na(work$item[dp_idx])
    dp_l1 <- dp_idx[ok_g]
    if (length(dp_l1) > 0L) {
      k_l1 <- paste(
        work$by_key[dp_l1],
        work$pol[dp_l1],
        work$item_grp[dp_l1],
        work$time[dp_l1],
        sep = "\r"
      )
      by_l1_env <- list2env(
        split(dp_l1, k_l1),
        hash = TRUE,
        parent = emptyenv()
      )
    }
  }

  use_other <- any(opt$levels != "L1_item_group")
  by_it_env <- new.env(hash = TRUE, parent = emptyenv())
  if (use_other && length(dp_idx) > 0L) {
    ok_it <- !is.na(work$by_key[dp_idx]) &
      !is.na(work$item[dp_idx]) &
      !is.na(work$pol[dp_idx])
    dp_it <- dp_idx[ok_it]
    if (length(dp_it) > 0L) {
      k_it <- paste(
        work$by_key[dp_it],
        work$item[dp_it],
        work$time[dp_it],
        sep = "\r"
      )
      by_it_env <- list2env(
        split(dp_it, k_it),
        hash = TRUE,
        parent = emptyenv()
      )
    }
  }

  g_ctx <- list(
    donor_pos = donor_pos,
    by_l1_env = by_l1_env,
    by_it_env = by_it_env,
    pair_cache = new.env(hash = TRUE, parent = emptyenv()),
    step_cache = new.env(hash = TRUE, parent = emptyenv()),
    lvl_ranks = stats::setNames(seq_along(opt$levels), opt$levels),
    escalate = identical(opt$on_dominance, "escalate")
  )

  n_ser <- length(s_starts)
  for (s in seq_len(n_ser)) {
    idx <- seq.int(s_starts[[s]], s_ends[[s]])
    if (!any(!work$is_obs[idx] & !work$is_protected[idx])) {
      next
    }
    res <- .irp_dnr_fill_growth(idx, work, g_ctx, method, opt)
    val_out[idx] <- res$val
    donor_lvl[idx] <- res$donor_level
    n_donors[idx] <- res$n_donors
    max_share[idx] <- res$donor_max_share
    sd_log[idx] <- res$sd_log
    status_out[idx] <- res$status
  }

  list(
    val = val_out,
    donor_level = donor_lvl,
    n_donors = n_donors,
    donor_max_share = max_share,
    sd_log = sd_log,
    status = status_out
  )
}

.irp_dnr_fill_growth <- function(idx, work, g_ctx, method, opt) {
  m <- length(idx)
  val <- work$val[idx]
  is_obs <- work$is_obs[idx]
  is_prot <- work$is_protected[idx]
  donor_lvl <- rep(NA_character_, m)
  n_don <- rep(NA_integer_, m)
  max_sh <- rep(NA_real_, m)
  sd_l <- ifelse(is_obs, work$obs_sd[idx], NA_real_)
  st <- .dnr_init_status_slice(work, idx)

  is_anc <- is_obs & val > 0
  anchors <- which(is_anc)
  if (length(anchors) == 0L) {
    miss <- which(!is_obs & !is_prot)
    n_don[miss] <- 0L
    st[miss] <- "unfilled"
    return(list(
      val = val,
      donor_level = donor_lvl,
      n_donors = n_don,
      donor_max_share = max_sh,
      sd_log = sd_l,
      status = st
    ))
  }

  steps <- if (m < 2L) {
    list()
  } else {
    st_list <- vector("list", m - 1L)
    for (k in seq_len(m - 1L)) {
      if (is_anc[[k]] && is_anc[[k + 1L]]) {
        next
      }
      step_k <- .irp_dnr_step_growth(
        idx[[k]],
        idx[[k + 1L]],
        work,
        g_ctx,
        method,
        opt
      )
      if (!is.null(step_k)) {
        st_list[[k]] <- step_k
      }
    }
    st_list
  }

  chains <- .dnr_chain_from_anchors(idx, anchors, steps, work)
  .dnr_combine_growth_chains(
    idx,
    anchors,
    chains,
    work,
    opt$levels,
    val,
    donor_lvl,
    n_don,
    max_sh,
    sd_l,
    st
  )
}

.irp_dnr_get_pair <- function(by_k, it_k, t0, t1, work, g_ctx) {
  if (is.na(by_k) || is.na(it_k)) {
    return(NULL)
  }
  pk <- paste(by_k, it_k, t0, t1, sep = "\r")
  if (exists(pk, envir = g_ctx$pair_cache, inherits = FALSE)) {
    return(get(pk, envir = g_ctx$pair_cache, inherits = FALSE))
  }
  p0 <- get0(
    paste(by_k, it_k, t0, sep = "\r"),
    envir = g_ctx$by_it_env,
    inherits = FALSE
  )
  p1 <- get0(
    paste(by_k, it_k, t1, sep = "\r"),
    envir = g_ctx$by_it_env,
    inherits = FALSE
  )
  if (length(p0) == 0L || length(p1) == 0L) {
    assign(pk, NULL, envir = g_ctx$pair_cache)
    return(NULL)
  }
  hit <- match(work$pol[p0], work$pol[p1])
  ok <- !is.na(hit)
  if (!any(ok)) {
    assign(pk, NULL, envir = g_ctx$pair_cache)
    return(NULL)
  }
  d0 <- p0[ok]
  d1 <- p1[hit[ok]]
  pair <- list(
    d0 = d0,
    d1 = d1,
    pol = work$pol[d0],
    reg_sub0 = work$reg_sub[d0],
    reg_sub1 = work$reg_sub[d1],
    reg0 = work$reg[d0],
    reg1 = work$reg[d1],
    cont0 = work$cont[d0],
    cont1 = work$cont[d1]
  )
  assign(pk, pair, envir = g_ctx$pair_cache)
  pair
}

.irp_dnr_step_growth <- function(i_from, i_to, work, g_ctx, method, opt) {
  by_k <- work$by_key[[i_from]]
  if (is.na(by_k)) {
    return(NULL)
  }
  it_k <- work$item[[i_from]]
  t0 <- work$time[[i_from]]
  t1 <- work$time[[i_to]]
  pol_t <- work$pol[[i_from]]
  self_pair <- g_ctx$donor_pos[[i_from]] && g_ctx$donor_pos[[i_to]]
  pair_loaded <- FALSE
  pair <- NULL

  for (lvl in opt$levels) {
    min_d <- opt$min_donors[[lvl]]
    if (identical(lvl, "L1_item_group")) {
      g0 <- work$item_grp[[i_from]]
      g1 <- work$item_grp[[i_to]]
      if (is.null(opt$item_col) || is.na(pol_t) || is.na(g0) || is.na(g1)) {
        next
      }
      d0 <- get0(
        paste(by_k, pol_t, g0, t0, sep = "\r"),
        envir = g_ctx$by_l1_env,
        inherits = FALSE
      )
      d1 <- get0(
        paste(by_k, pol_t, g1, t1, sep = "\r"),
        envir = g_ctx$by_l1_env,
        inherits = FALSE
      )
      if (length(d0) == 0L || length(d1) == 0L) {
        next
      }
      if (self_pair) {
        d0 <- d0[d0 != i_from]
        d1 <- d1[d1 != i_to]
      }
      if (length(d0) < min_d || length(d1) < min_d) {
        next
      }
      hit <- match(work$item[d0], work$item[d1])
      ok <- !is.na(hit)
      if (sum(ok) < min_d) {
        next
      }
      res <- .dnr_pool_growth(d0[ok], d1[hit[ok]], work, method, opt$weight_col)
      if (!is.finite(res$log_g)) {
        next
      }
      if (g_ctx$escalate && res$max_share > opt$max_donor_share) {
        next
      }
      res$level <- lvl
      res$level_rank <- g_ctx$lvl_ranks[[lvl]]
      return(res)
    }

    if (is.na(it_k)) {
      next
    }
    if (!pair_loaded) {
      pair <- .irp_dnr_get_pair(by_k, it_k, t0, t1, work, g_ctx)
      pair_loaded <- TRUE
    }
    if (is.null(pair)) {
      next
    }

    if (identical(lvl, "L5_global")) {
      reg_key <- "..all.."
      same_reg <- TRUE
    } else {
      reg_vec <- switch(
        lvl,
        L2_region_un_sub = work$reg_sub,
        L3_region = work$reg,
        L4_continent = work$cont
      )
      r0 <- reg_vec[[i_from]]
      r1 <- reg_vec[[i_to]]
      if (is.na(r0) || is.na(r1)) {
        next
      }
      same_reg <- identical(r0, r1)
      reg_key <- if (same_reg) r0 else paste(r0, r1, sep = "\x1e")
    }

    use_cache <- !self_pair
    if (use_cache) {
      sk <- paste(lvl, by_k, it_k, reg_key, t0, t1, sep = "\r")
      if (exists(sk, envir = g_ctx$step_cache, inherits = FALSE)) {
        cached <- get(sk, envir = g_ctx$step_cache, inherits = FALSE)
        if (is.list(cached)) {
          return(cached)
        }
        next
      }
    }

    if (identical(lvl, "L5_global")) {
      keep <- if (self_pair && !is.na(pol_t)) {
        pair$pol != pol_t
      } else {
        rep(TRUE, length(pair$d0))
      }
    } else {
      p_r0 <- switch(
        lvl,
        L2_region_un_sub = pair$reg_sub0,
        L3_region = pair$reg0,
        L4_continent = pair$cont0
      )
      p_r1 <- switch(
        lvl,
        L2_region_un_sub = pair$reg_sub1,
        L3_region = pair$reg1,
        L4_continent = pair$cont1
      )
      keep <- !is.na(p_r0) & p_r0 == r0 & !is.na(p_r1) & p_r1 == r1
      if (self_pair && !is.na(pol_t)) {
        keep <- keep & pair$pol != pol_t
      }
    }

    if (sum(keep) < min_d) {
      if (use_cache) {
        assign(sk, FALSE, envir = g_ctx$step_cache)
      }
      next
    }
    res <- .dnr_pool_growth(
      pair$d0[keep],
      pair$d1[keep],
      work,
      method,
      opt$weight_col
    )
    if (
      !is.finite(res$log_g) ||
        (g_ctx$escalate && res$max_share > opt$max_donor_share)
    ) {
      if (use_cache) {
        assign(sk, FALSE, envir = g_ctx$step_cache)
      }
      next
    }
    res$level <- lvl
    res$level_rank <- g_ctx$lvl_ranks[[lvl]]
    if (use_cache) {
      assign(sk, res, envir = g_ctx$step_cache)
    }
    return(res)
  }
  NULL
}

.dnr_pool_growth <- function(i_from, i_to, work, method, weight_col) {
  v0 <- work$val[i_from]
  v1 <- work$val[i_to]
  ratios <- v1 / v0
  n_d <- as.integer(length(ratios))
  s_step <- sqrt(work$obs_sd[i_from]^2 + work$obs_sd[i_to]^2)

  if (identical(method, "median")) {
    log_g <- stats::median(log(ratios))
    w_norm <- rep(1 / n_d, n_d)
    max_sh <- 1 / n_d
  } else if (identical(method, "inverse_variance")) {
    prec <- 1 / (s_step^2)
    w_norm <- prec / sum(prec)
    log_g <- sum(w_norm * log(ratios))
    max_sh <- max(w_norm)
  } else {
    base_w <- if (is.null(weight_col)) v0 else work$weight[i_from]
    w_norm <- base_w / sum(base_w)
    log_g <- log(sum(w_norm * ratios))
    max_sh <- max(w_norm)
  }

  sd_step <- .dnr_predictive_log_sd(ratios, w_norm, s_step, work$has_sd_input)
  list(
    log_g = log_g,
    n_donors = n_d,
    max_share = max_sh,
    var_step = sd_step^2
  )
}

.dnr_chain_from_anchors <- function(idx, anchors, steps, work) {
  m <- length(idx)
  fwd_log <- rep(NA_real_, m)
  fwd_var <- rep(NA_real_, m)
  fwd_rank <- rep(NA_integer_, m)
  fwd_min_n <- rep(NA_integer_, m)
  fwd_max_sh <- rep(NA_real_, m)
  fwd_anc <- rep(NA_integer_, m)

  for (k in seq_len(m)) {
    if (k %in% anchors) {
      fwd_log[k] <- log(work$val[idx[k]])
      fwd_var[k] <- work$obs_sd[idx[k]]^2
      fwd_rank[k] <- 0L
      fwd_min_n[k] <- NA_integer_
      fwd_max_sh[k] <- 0
      fwd_anc[k] <- k
    } else if (
      k > 1L && is.finite(fwd_log[k - 1L]) && !is.null(steps[[k - 1L]])
    ) {
      st <- steps[[k - 1L]]
      fwd_log[k] <- fwd_log[k - 1L] + st$log_g
      fwd_var[k] <- fwd_var[k - 1L] + st$var_step
      fwd_rank[k] <- max(fwd_rank[k - 1L], st$level_rank)
      fwd_min_n[k] <- if (is.na(fwd_min_n[k - 1L])) {
        st$n_donors
      } else {
        min(fwd_min_n[k - 1L], st$n_donors)
      }
      fwd_max_sh[k] <- max(fwd_max_sh[k - 1L], st$max_share)
      fwd_anc[k] <- fwd_anc[k - 1L]
    }
  }

  bwd_log <- rep(NA_real_, m)
  bwd_var <- rep(NA_real_, m)
  bwd_rank <- rep(NA_integer_, m)
  bwd_min_n <- rep(NA_integer_, m)
  bwd_max_sh <- rep(NA_real_, m)
  bwd_anc <- rep(NA_integer_, m)

  for (k in rev(seq_len(m))) {
    if (k %in% anchors) {
      bwd_log[k] <- log(work$val[idx[k]])
      bwd_var[k] <- work$obs_sd[idx[k]]^2
      bwd_rank[k] <- 0L
      bwd_min_n[k] <- NA_integer_
      bwd_max_sh[k] <- 0
      bwd_anc[k] <- k
    } else if (k < m && is.finite(bwd_log[k + 1L]) && !is.null(steps[[k]])) {
      st <- steps[[k]]
      bwd_log[k] <- bwd_log[k + 1L] - st$log_g
      bwd_var[k] <- bwd_var[k + 1L] + st$var_step
      bwd_rank[k] <- max(bwd_rank[k + 1L], st$level_rank)
      bwd_min_n[k] <- if (is.na(bwd_min_n[k + 1L])) {
        st$n_donors
      } else {
        min(bwd_min_n[k + 1L], st$n_donors)
      }
      bwd_max_sh[k] <- max(bwd_max_sh[k + 1L], st$max_share)
      bwd_anc[k] <- bwd_anc[k + 1L]
    }
  }

  list(
    fwd_log = fwd_log,
    fwd_var = fwd_var,
    fwd_rank = fwd_rank,
    fwd_min_n = fwd_min_n,
    fwd_max_sh = fwd_max_sh,
    fwd_anc = fwd_anc,
    bwd_log = bwd_log,
    bwd_var = bwd_var,
    bwd_rank = bwd_rank,
    bwd_min_n = bwd_min_n,
    bwd_max_sh = bwd_max_sh,
    bwd_anc = bwd_anc
  )
}

.dnr_combine_growth_chains <- function(
  idx,
  anchors,
  ch,
  work,
  levels,
  val,
  donor_lvl,
  n_don,
  max_sh,
  sd_l,
  st
) {
  yrs <- work$time[idx]
  is_obs <- work$is_obs[idx]
  is_prot <- work$is_protected[idx]
  miss <- which(!is_obs & !is_prot)

  for (k in miss) {
    has_f <- is.finite(ch$fwd_log[k])
    has_b <- is.finite(ch$bwd_log[k])
    if (has_f && has_b) {
      t_l <- yrs[ch$fwd_anc[k]]
      t_r <- yrs[ch$bwd_anc[k]]
      alpha <- (yrs[k] - t_l) / max(1, t_r - t_l)
      val[k] <- exp((1 - alpha) * ch$fwd_log[k] + alpha * ch$bwd_log[k])
      sd_l[k] <- sqrt(
        ((1 - alpha)^2) * ch$fwd_var[k] + (alpha^2) * ch$bwd_var[k]
      )
      rank_k <- max(ch$fwd_rank[k], ch$bwd_rank[k])
      donor_lvl[k] <- levels[rank_k]
      n_don[k] <- as.integer(min(ch$fwd_min_n[k], ch$bwd_min_n[k]))
      max_sh[k] <- max(ch$fwd_max_sh[k], ch$bwd_max_sh[k])
      st[k] <- "imputed"
    } else if (has_f) {
      val[k] <- exp(ch$fwd_log[k])
      sd_l[k] <- sqrt(ch$fwd_var[k])
      donor_lvl[k] <- levels[ch$fwd_rank[k]]
      n_don[k] <- as.integer(ch$fwd_min_n[k])
      max_sh[k] <- ch$fwd_max_sh[k]
      st[k] <- "imputed"
    } else if (has_b) {
      val[k] <- exp(ch$bwd_log[k])
      sd_l[k] <- sqrt(ch$bwd_var[k])
      donor_lvl[k] <- levels[ch$bwd_rank[k]]
      n_don[k] <- as.integer(ch$bwd_min_n[k])
      max_sh[k] <- ch$bwd_max_sh[k]
      st[k] <- "imputed"
    } else {
      n_don[k] <- 0L
      st[k] <- "unfilled"
    }
  }

  list(
    val = val,
    donor_level = donor_lvl,
    n_donors = n_don,
    donor_max_share = max_sh,
    sd_log = sd_l,
    status = st
  )
}

# Donor imputation output assembly ---------------------------------------------

.dnr_init_status <- function(work) {
  .dnr_init_status_slice(work, seq_len(work$n))
}

.dnr_init_status_slice <- function(work, idx) {
  st <- rep("unfilled", length(idx))
  st[work$is_obs[idx]] <- "observed"
  prot <- work$is_protected[idx]
  st[prot] <- work$status_in[idx[prot]]
  st
}

.dnr_finalize_output <- function(
  work,
  filled,
  val_nm,
  method,
  include_uncertainty,
  opt
) {
  out <- work$sorted
  out[[val_nm]] <- filled$val
  out[["donor_level"]] <- filled$donor_level
  out[["n_donors"]] <- as.integer(filled$n_donors)
  out[["donor_max_share"]] <- filled$donor_max_share
  out[["donor_dominant"]] <- ifelse(
    is.na(filled$donor_max_share),
    NA,
    filled$donor_max_share > opt$max_donor_share
  )
  out[["method_donor"]] <- rep(method, work$n)

  if (include_uncertainty) {
    z <- stats::qnorm(0.5 + opt$level / 2)
    ok_ci <- is.finite(filled$val) &
      filled$val > 0 &
      is.finite(filled$sd_log)
    out[["imputation_status"]] <- filled$status
    out[["value_sd_log"]] <- filled$sd_log
    out[["value_lower"]] <- ifelse(
      ok_ci,
      filled$val * exp(-z * filled$sd_log),
      NA_real_
    )
    out[["value_upper"]] <- ifelse(
      ok_ci,
      filled$val * exp(z * filled$sd_log),
      NA_real_
    )
  }

  tibble::as_tibble(out)
}

.dnr_empty_output <- function(data, include_uncertainty) {
  out <- .panel_as_tibble(data)
  out[["donor_level"]] <- character(0)
  out[["n_donors"]] <- integer(0)
  out[["donor_max_share"]] <- numeric(0)
  out[["donor_dominant"]] <- logical(0)
  out[["method_donor"]] <- character(0)
  if (include_uncertainty) {
    out[["imputation_status"]] <- character(0)
    out[["value_sd_log"]] <- numeric(0)
    out[["value_lower"]] <- numeric(0)
    out[["value_upper"]] <- numeric(0)
  }
  out
}

# Multi-source overlap splicing helpers ----------------------------------------

.spl_parse_options <- function(options) {
  defaults <- list(
    min_overlap = 3L,
    overlap_years = NULL,
    max_ratio_cv = 0.25,
    max_ratio_spread = Inf,
    max_diff_rel_sd = 0.25,
    ratio_estimator = "geometric",
    diff_estimator = "mean",
    ratio_bounds = c(0, Inf),
    anchor = "new",
    benchmark_year = NULL,
    sd_col = NULL,
    flag_col = NULL,
    reliability = NULL,
    level = 0.90
  )
  defaults <- .panel_merge_options(options, defaults)

  defaults$ratio_estimator <- rlang::arg_match0(
    defaults$ratio_estimator,
    c("geometric", "median", "ratio_of_sums"),
    arg_nm = "options$ratio_estimator"
  )
  defaults$diff_estimator <- rlang::arg_match0(
    defaults$diff_estimator,
    c("mean", "median"),
    arg_nm = "options$diff_estimator"
  )
  defaults$anchor <- rlang::arg_match0(
    defaults$anchor,
    c("new", "old"),
    arg_nm = "options$anchor"
  )
  .spl_validate_opt_scalars(defaults)
  defaults$min_overlap <- as.integer(defaults$min_overlap)
  if (!is.null(defaults$overlap_years)) {
    defaults$overlap_years <- as.integer(defaults$overlap_years)
  }
  if (!is.null(defaults$benchmark_year)) {
    defaults$benchmark_year <- as.integer(defaults$benchmark_year)
  }
  defaults
}

.spl_validate_opt_scalars <- function(opt) {
  mo <- opt$min_overlap
  if (
    !is.numeric(mo) ||
      length(mo) != 1L ||
      !is.finite(mo) ||
      mo < 1 ||
      mo != floor(mo)
  ) {
    cli::cli_abort("{.arg options$min_overlap} must be an integer >= 1.")
  }
  if (!is.null(opt$overlap_years)) {
    oy <- opt$overlap_years
    if (
      !is.numeric(oy) ||
        length(oy) == 0L ||
        any(!is.finite(oy)) ||
        any(oy != floor(oy))
    ) {
      cli::cli_abort(
        "{.arg options$overlap_years} must be a non-empty integer vector."
      )
    }
  }
  if (!is.null(opt$benchmark_year)) {
    byr <- opt$benchmark_year
    if (
      !is.numeric(byr) ||
        length(byr) != 1L ||
        !is.finite(byr) ||
        byr != floor(byr)
    ) {
      cli::cli_abort(
        "{.arg options$benchmark_year} must be a single integer year."
      )
    }
  }
  .panel_check_scalar_num(
    opt$max_ratio_cv,
    "options$max_ratio_cv",
    low = 0,
    open = TRUE
  )
  .panel_check_scalar_num(
    opt$max_diff_rel_sd,
    "options$max_diff_rel_sd",
    low = 0,
    open = TRUE
  )
  mrs <- opt$max_ratio_spread
  if (!is.numeric(mrs) || length(mrs) != 1L || is.na(mrs) || mrs < 1) {
    cli::cli_abort("{.arg options$max_ratio_spread} must be a number >= 1.")
  }
  rb <- opt$ratio_bounds
  if (
    !is.numeric(rb) ||
      length(rb) != 2L ||
      any(is.na(rb)) ||
      rb[1L] < 0 ||
      rb[1L] >= rb[2L]
  ) {
    cli::cli_abort(
      "{.arg options$ratio_bounds} must be `c(min, max)` with `0 <= min < max`."
    )
  }
  .panel_check_scalar_num(
    opt$level,
    "options$level",
    low = 0,
    high = 1,
    open = TRUE
  )
  .panel_check_reliability(opt$reliability)
  invisible(TRUE)
}

.spl_validate_inputs <- function(
  old_data,
  new_data,
  val_nm,
  time_nm,
  by_cols,
  opt
) {
  .spl_validate_one_table(old_data, val_nm, time_nm, by_cols, "old_data", opt)
  .spl_validate_one_table(new_data, val_nm, time_nm, by_cols, "new_data", opt)
  if (
    !is.null(opt$sd_col) &&
      !rlang::has_name(old_data, opt$sd_col) &&
      !rlang::has_name(new_data, opt$sd_col)
  ) {
    cli::cli_abort(
      "Column {.field {opt$sd_col}} from {.arg options$sd_col} not found in {.arg old_data} or {.arg new_data}."
    )
  }
  if (
    !is.null(opt$flag_col) &&
      !rlang::has_name(old_data, opt$flag_col) &&
      !rlang::has_name(new_data, opt$flag_col)
  ) {
    cli::cli_abort(
      "Column {.field {opt$flag_col}} from {.arg options$flag_col} not found in {.arg old_data} or {.arg new_data}."
    )
  }
  invisible(TRUE)
}

.spl_validate_one_table <- function(df, val_nm, time_nm, by_cols, arg_nm, opt) {
  .irp_validate_panel_keys(df, val_nm, time_nm, by_cols, arg_name = arg_nm)
  if (!is.null(opt$sd_col) && !rlang::is_string(opt$sd_col)) {
    cli::cli_abort("{.arg options$sd_col} must be a single column name.")
  }
  if (
    !is.null(opt$sd_col) &&
      rlang::has_name(df, opt$sd_col) &&
      nrow(df) > 0L &&
      !is.numeric(df[[opt$sd_col]]) &&
      !all(is.na(df[[opt$sd_col]]))
  ) {
    cli::cli_abort(
      "Column {.field {opt$sd_col}} in {.arg {arg_nm}} must be numeric."
    )
  }
  if (!is.null(opt$flag_col) && !rlang::is_string(opt$flag_col)) {
    cli::cli_abort("{.arg options$flag_col} must be a single column name.")
  }
  invisible(TRUE)
}

.spl_merge_sources <- function(
  old_data,
  new_data,
  val_nm,
  time_nm,
  by_cols,
  opt
) {
  keys <- c(by_cols, time_nm)
  old_tbl <- .panel_as_tibble(old_data)
  new_tbl <- .panel_as_tibble(new_data)
  old_sd <- .dnr_resolve_obs_sd(
    old_tbl,
    opt$sd_col,
    opt$flag_col,
    opt$reliability,
    0
  )
  new_sd <- .dnr_resolve_obs_sd(
    new_tbl,
    opt$sd_col,
    opt$flag_col,
    opt$reliability,
    0
  )

  old_dt <- data.table::as.data.table(as.list(old_tbl)[keys])
  data.table::set(old_dt, j = time_nm, value = as.integer(old_dt[[time_nm]]))
  data.table::set(
    old_dt,
    j = "..val_old",
    value = as.numeric(old_tbl[[val_nm]])
  )
  data.table::set(old_dt, j = "..sd_old", value = old_sd)

  new_dt <- data.table::as.data.table(as.list(new_tbl)[keys])
  data.table::set(new_dt, j = time_nm, value = as.integer(new_dt[[time_nm]]))
  data.table::set(
    new_dt,
    j = "..val_new",
    value = as.numeric(new_tbl[[val_nm]])
  )
  data.table::set(new_dt, j = "..sd_new", value = new_sd)

  merged <- merge(old_dt, new_dt, by = keys, all = TRUE, sort = TRUE)
  data.table::setorderv(merged, keys)
  merged
}

.spl_measure_overlap <- function(
  yrs,
  v_old,
  v_new,
  sd_old,
  sd_new,
  method,
  opt
) {
  has_old <- is.finite(v_old)
  has_new <- is.finite(v_new)
  single_src <- !any(has_old) || !any(has_new)

  in_win <- if (is.null(opt$overlap_years)) {
    rep(TRUE, length(yrs))
  } else {
    yrs %in% opt$overlap_years
  }
  ov_idx <- which(has_old & has_new & in_win)
  ov_pos <- which(has_old & has_new & in_win & v_old > 0 & v_new > 0)

  v_anc <- if (identical(opt$anchor, "new")) v_new else v_old
  v_oth <- if (identical(opt$anchor, "new")) v_old else v_new
  sd_anc <- if (identical(opt$anchor, "new")) sd_new else sd_old
  sd_oth <- if (identical(opt$anchor, "new")) sd_old else sd_new

  n_ov <- as.integer(length(ov_idx))
  diff_stats <- .spl_diff_stats(v_anc, v_oth, sd_anc, sd_oth, ov_idx, opt)
  rat_stats <- .spl_ratio_stats(v_anc, v_oth, sd_anc, sd_oth, ov_pos, opt)

  seam <- .spl_seam_metadata(
    yrs,
    v_old,
    v_new,
    has_old,
    has_new,
    ov_idx,
    rat_stats,
    opt
  )
  status <- .spl_classify_seam(
    single_src,
    n_ov,
    length(ov_pos),
    rat_stats,
    diff_stats,
    method,
    opt
  )

  list(
    single_src = single_src,
    status = status,
    n_ov = n_ov,
    ov_idx = ov_idx,
    ov_pos = ov_pos,
    seam_year = seam$seam_year,
    seam_jump_log = seam$seam_jump_log,
    ratio = rat_stats$ratio,
    ratio_cv = rat_stats$cv,
    ratio_spread = rat_stats$spread,
    ratio_log_se = rat_stats$log_se,
    diff = diff_stats$diff,
    diff_sd = diff_stats$sd,
    diff_se = diff_stats$se,
    diff_rel_sd = diff_stats$rel_sd
  )
}

.spl_diff_stats <- function(v_anc, v_oth, sd_anc, sd_oth, ov_idx, opt) {
  m <- length(ov_idx)
  if (m == 0L) {
    return(list(
      diff = NA_real_,
      sd = NA_real_,
      se = NA_real_,
      rel_sd = NA_real_
    ))
  }
  diffs <- v_anc[ov_idx] - v_oth[ov_idx]
  d_mean <- sum(diffs) / m
  d_est <- if (identical(opt$diff_estimator, "median")) {
    stats::median(diffs)
  } else {
    d_mean
  }
  d_sd <- if (m >= 2L) sqrt(sum((diffs - d_mean)^2) / (m - 1)) else 0
  anc_scale <- sum(abs(v_anc[ov_idx])) / m
  rel_sd <- if (anc_scale > 1e-12) {
    d_sd / anc_scale
  } else if (d_sd == 0) {
    0
  } else {
    Inf
  }
  obs_var <- sum(
    (abs(v_anc[ov_idx]) * sd_anc[ov_idx])^2 +
      (abs(v_oth[ov_idx]) * sd_oth[ov_idx])^2
  ) /
    (m^2)
  d_se <- sqrt((d_sd^2) / m + obs_var)
  list(diff = d_est, sd = d_sd, se = d_se, rel_sd = rel_sd)
}

.spl_ratio_stats <- function(v_anc, v_oth, sd_anc, sd_oth, ov_pos, opt) {
  m <- length(ov_pos)
  if (m == 0L) {
    return(list(
      ratio = NA_real_,
      cv = NA_real_,
      spread = NA_real_,
      log_se = NA_real_
    ))
  }
  ratios <- v_anc[ov_pos] / v_oth[ov_pos]
  log_ratios <- log(ratios)
  raw_r <- if (identical(opt$ratio_estimator, "median")) {
    stats::median(ratios)
  } else if (identical(opt$ratio_estimator, "ratio_of_sums")) {
    sum(v_anc[ov_pos]) / sum(v_oth[ov_pos])
  } else {
    exp(sum(log_ratios) / m)
  }
  r_est <- min(opt$ratio_bounds[2L], max(opt$ratio_bounds[1L], raw_r))
  r_mean <- sum(ratios) / m
  r_cv <- if (m >= 2L) {
    sqrt(sum((ratios - r_mean)^2) / (m - 1)) / r_mean
  } else {
    0
  }
  r_spr <- max(ratios) / min(ratios)
  log_mean <- sum(log_ratios) / m
  log_sd <- if (m >= 2L) {
    sqrt(sum((log_ratios - log_mean)^2) / (m - 1))
  } else {
    0
  }
  obs_log_var <- sum(sd_anc[ov_pos]^2 + sd_oth[ov_pos]^2) / (m^2)
  log_se <- sqrt((log_sd^2) / m + obs_log_var)
  list(ratio = r_est, cv = r_cv, spread = r_spr, log_se = log_se)
}

.spl_seam_metadata <- function(
  yrs,
  v_old,
  v_new,
  has_old,
  has_new,
  ov_idx,
  rat_stats,
  opt
) {
  if (!any(has_old) || !any(has_new)) {
    return(list(seam_year = NA_integer_, seam_jump_log = NA_real_))
  }
  anchor_new <- identical(opt$anchor, "new")
  if (length(ov_idx) > 0L) {
    seam_yr <- if (anchor_new) min(yrs[ov_idx]) else max(yrs[ov_idx])
    jump <- if (is.finite(rat_stats$ratio) && rat_stats$ratio > 0) {
      log(rat_stats$ratio)
    } else {
      NA_real_
    }
    return(list(seam_year = as.integer(seam_yr), seam_jump_log = jump))
  }

  first_new_i <- which(has_new)[1L]
  last_old_i <- utils::tail(which(has_old), 1L)
  seam_yr <- if (anchor_new) yrs[first_new_i] else yrs[last_old_i]
  v1 <- v_new[first_new_i]
  v0 <- v_old[last_old_i]
  jump <- if (is.finite(v1) && is.finite(v0) && v1 > 0 && v0 > 0) {
    if (anchor_new) log(v1 / v0) else log(v0 / v1)
  } else {
    NA_real_
  }
  list(seam_year = as.integer(seam_yr), seam_jump_log = jump)
}

.spl_classify_seam <- function(
  single_src,
  n_ov,
  n_ov_pos,
  rat,
  dif,
  method,
  opt
) {
  if (single_src) {
    return("single_source")
  }
  if (n_ov < opt$min_overlap) {
    return("seam_unlinked")
  }
  if (method %in% c("ratio", "interp")) {
    bad_ratio <- n_ov_pos < opt$min_overlap ||
      !is.finite(rat$ratio) ||
      rat$ratio <= 0 ||
      rat$cv > opt$max_ratio_cv ||
      rat$spread > opt$max_ratio_spread
    return(if (bad_ratio) "seam_unlinked" else "linked")
  }
  bad_diff <- !is.finite(dif$diff) || dif$rel_sd > opt$max_diff_rel_sd
  if (bad_diff) "seam_unlinked" else "linked"
}

.spl_apply_method <- function(
  yrs,
  v_old,
  v_new,
  sd_old,
  sd_new,
  ov,
  method,
  opt
) {
  n <- length(yrs)
  anchor_new <- identical(opt$anchor, "new")
  v_anc <- if (anchor_new) v_new else v_old
  v_oth <- if (anchor_new) v_old else v_new
  sd_anc <- if (anchor_new) sd_new else sd_old
  sd_oth <- if (anchor_new) sd_old else sd_new

  has_anc <- is.finite(v_anc)
  has_oth <- is.finite(v_oth)
  oth_only <- !has_anc & has_oth

  t_edge <- if (any(has_anc)) {
    if (anchor_new) min(yrs[has_anc]) else max(yrs[has_anc])
  } else {
    if (anchor_new) Inf else -Inf
  }
  is_wedge <- if (anchor_new) {
    oth_only & yrs < t_edge
  } else {
    oth_only & yrs > t_edge
  }

  w_vec <- .spl_interp_weights(yrs, is_wedge, ov$seam_year, anchor_new, opt)
  val_ratio <- rep(NA_real_, n)
  val_interp <- rep(NA_real_, n)
  spread <- rep(NA_real_, n)
  spread[has_anc] <- 0

  if (any(oth_only) && is.finite(ov$ratio) && ov$ratio > 0) {
    val_ratio[oth_only] <- v_oth[oth_only] * ov$ratio
    val_interp[oth_only] <- v_oth[oth_only] * (ov$ratio^w_vec[oth_only])
    spread[oth_only] <- abs(val_ratio[oth_only] - val_interp[oth_only])
  }

  val_out <- rep(NA_real_, n)
  src <- rep("missing", n)
  imp_st <- rep("unfilled", n)
  sd_out <- rep(NA_real_, n)

  val_out[has_anc] <- v_anc[has_anc]
  src[has_anc] <- if (anchor_new) "new" else "old"
  imp_st[has_anc] <- "observed"
  sd_out[has_anc] <- sd_anc[has_anc]

  if (any(oth_only)) {
    if (identical(ov$status, "linked")) {
      val_out[oth_only] <- .spl_linked_values(
        v_oth,
        val_ratio,
        val_interp,
        oth_only,
        ov$diff,
        method
      )
      src[oth_only] <- if (anchor_new) "old_spliced" else "new_spliced"
      imp_st[oth_only] <- "spliced"
      sd_out[oth_only] <- .spl_linked_sd(
        val_out[oth_only],
        sd_oth[oth_only],
        w_vec[oth_only],
        ov,
        method
      )
    } else {
      val_out[oth_only] <- v_oth[oth_only]
      src[oth_only] <- if (identical(ov$status, "single_source")) {
        if (anchor_new) "old" else "new"
      } else if (anchor_new) {
        "old_unadjusted"
      } else {
        "new_unadjusted"
      }
      imp_st[oth_only] <- if (identical(ov$status, "single_source")) {
        "observed"
      } else {
        "seam_unlinked"
      }
      jump_sd <- if (
        identical(ov$status, "seam_unlinked") && is.finite(ov$seam_jump_log)
      ) {
        abs(ov$seam_jump_log)
      } else {
        0
      }
      sd_out[oth_only] <- sqrt(sd_oth[oth_only]^2 + jump_sd^2)
    }
  }

  list(
    val = val_out,
    source = src,
    spread = spread,
    imp_status = imp_st,
    sd_log = sd_out
  )
}

.spl_interp_weights <- function(yrs, is_wedge, seam_year, anchor_new, opt) {
  w <- rep(1, length(yrs))
  if (!any(is_wedge) || is.na(seam_year)) {
    return(w)
  }
  t_bench <- if (!is.null(opt$benchmark_year)) {
    opt$benchmark_year
  } else if (anchor_new) {
    min(yrs[is_wedge])
  } else {
    max(yrs[is_wedge])
  }
  if (anchor_new) {
    span <- max(1, seam_year - t_bench)
    w[is_wedge] <- pmin(1, pmax(0, (yrs[is_wedge] - t_bench) / span))
  } else {
    span <- max(1, t_bench - seam_year)
    w[is_wedge] <- pmin(1, pmax(0, (t_bench - yrs[is_wedge]) / span))
  }
  w
}

.spl_linked_values <- function(
  v_oth,
  val_ratio,
  val_interp,
  oth_only,
  ov_diff,
  method
) {
  if (identical(method, "ratio")) {
    return(val_ratio[oth_only])
  }
  if (identical(method, "interp")) {
    return(val_interp[oth_only])
  }
  v_oth[oth_only] + ov_diff
}

.spl_linked_sd <- function(v_spliced, sd_oth, w_sub, ov, method) {
  if (identical(method, "ratio")) {
    return(sqrt(sd_oth^2 + ov$ratio_log_se^2))
  }
  if (identical(method, "interp")) {
    return(sqrt(sd_oth^2 + (w_sub * ov$ratio_log_se)^2))
  }
  rel_diff <- ifelse(
    is.finite(v_spliced) & v_spliced > 0,
    ov$diff_se / v_spliced,
    NA_real_
  )
  sqrt(sd_oth^2 + rel_diff^2)
}

.spl_empty_output <- function(
  proto,
  val_nm,
  time_nm,
  by_cols,
  include_uncertainty
) {
  keys <- c(by_cols, time_nm)
  out <- .panel_as_tibble(proto)[0L, keys, drop = FALSE]
  out[[val_nm]] <- numeric(0)
  out[["value_old"]] <- numeric(0)
  out[["value_new"]] <- numeric(0)
  out[["source_splice"]] <- character(0)
  out[["splice_status"]] <- character(0)
  out[["method_splice"]] <- character(0)
  out[["seam_year"]] <- integer(0)
  out[["seam_jump_log"]] <- numeric(0)
  out[["n_overlap"]] <- integer(0)
  out[["overlap_ratio"]] <- numeric(0)
  out[["overlap_ratio_cv"]] <- numeric(0)
  out[["overlap_diff"]] <- numeric(0)
  out[["overlap_diff_sd"]] <- numeric(0)
  out[["splice_spread"]] <- numeric(0)
  if (include_uncertainty) {
    out[["imputation_status"]] <- character(0)
    out[["value_sd_log"]] <- numeric(0)
    out[["value_lower"]] <- numeric(0)
    out[["value_upper"]] <- numeric(0)
  }
  out
}

.irp_spl_run <- function(
  merged,
  val_nm,
  time_nm,
  by_cols,
  method,
  include_uncertainty,
  opt
) {
  n <- nrow(merged)
  yrs_all <- merged[[time_nm]]
  v_old_all <- merged[["..val_old"]]
  v_new_all <- merged[["..val_new"]]
  sd_old_all <- merged[["..sd_old"]]
  sd_old_all[is.na(sd_old_all)] <- 0
  sd_new_all <- merged[["..sd_new"]]
  sd_new_all[is.na(sd_new_all)] <- 0

  if (length(by_cols) == 0L) {
    g_starts <- 1L
    g_ends <- n
  } else {
    grp_id <- data.table::rleidv(merged, cols = by_cols)
    g_starts <- which(c(TRUE, grp_id[-1L] != grp_id[-n]))
    g_ends <- c(g_starts[-1L] - 1L, n)
  }

  val_out <- rep(NA_real_, n)
  src_out <- rep("missing", n)
  status_out <- rep(NA_character_, n)
  seam_year_out <- rep(NA_integer_, n)
  seam_jump_out <- rep(NA_real_, n)
  n_ov_out <- rep(NA_integer_, n)
  ratio_out <- rep(NA_real_, n)
  ratio_cv_out <- rep(NA_real_, n)
  diff_out <- rep(NA_real_, n)
  diff_sd_out <- rep(NA_real_, n)
  spread_out <- rep(NA_real_, n)
  if (include_uncertainty) {
    imp_st_out <- rep("unfilled", n)
    sd_log_out <- rep(NA_real_, n)
  }

  n_grp <- length(g_starts)
  for (g in seq_len(n_grp)) {
    idx <- seq.int(g_starts[[g]], g_ends[[g]])
    yrs <- yrs_all[idx]
    v_old <- v_old_all[idx]
    v_new <- v_new_all[idx]
    sd_old <- sd_old_all[idx]
    sd_new <- sd_new_all[idx]

    ov <- .spl_measure_overlap(yrs, v_old, v_new, sd_old, sd_new, method, opt)
    spliced <- .spl_apply_method(
      yrs,
      v_old,
      v_new,
      sd_old,
      sd_new,
      ov,
      method,
      opt
    )

    val_out[idx] <- spliced$val
    src_out[idx] <- spliced$source
    status_out[idx] <- ov$status
    seam_year_out[idx] <- ov$seam_year
    seam_jump_out[idx] <- ov$seam_jump_log
    n_ov_out[idx] <- ov$n_ov
    ratio_out[idx] <- ov$ratio
    ratio_cv_out[idx] <- ov$ratio_cv
    diff_out[idx] <- ov$diff
    diff_sd_out[idx] <- ov$diff_sd
    spread_out[idx] <- spliced$spread
    if (include_uncertainty) {
      imp_st_out[idx] <- spliced$imp_status
      sd_log_out[idx] <- spliced$sd_log
    }
  }

  keep <- setdiff(
    names(merged),
    c("..val_old", "..val_new", "..sd_old", "..sd_new")
  )
  res <- as.list(merged)[keep]
  res[[val_nm]] <- val_out
  res[["value_old"]] <- v_old_all
  res[["value_new"]] <- v_new_all
  res[["source_splice"]] <- src_out
  res[["splice_status"]] <- status_out
  res[["method_splice"]] <- rep(method, n)
  res[["seam_year"]] <- seam_year_out
  res[["seam_jump_log"]] <- seam_jump_out
  res[["n_overlap"]] <- n_ov_out
  res[["overlap_ratio"]] <- ratio_out
  res[["overlap_ratio_cv"]] <- ratio_cv_out
  res[["overlap_diff"]] <- diff_out
  res[["overlap_diff_sd"]] <- diff_sd_out
  res[["splice_spread"]] <- spread_out

  if (include_uncertainty) {
    z <- stats::qnorm(0.5 + opt$level / 2)
    ok_ci <- is.finite(val_out) & val_out > 0 & is.finite(sd_log_out)
    res[["imputation_status"]] <- imp_st_out
    res[["value_sd_log"]] <- sd_log_out
    res[["value_lower"]] <- ifelse(
      ok_ci,
      val_out * exp(-z * sd_log_out),
      NA_real_
    )
    res[["value_upper"]] <- ifelse(
      ok_ci,
      val_out * exp(z * sd_log_out),
      NA_real_
    )
  }
  tibble::new_tibble(res, nrow = n)
}
