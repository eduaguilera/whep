#' Compute aggregate quality flags for grouped WHEP totals
#'
#' @description
#' Propagates observation-status quality flags from component rows to grouped
#' aggregates under the three selectable J13 rules (see `eduaguilera/whep#1773`):
#' - `"estimated_share"` (default): reports the exact share of gross aggregate
#'   magnitude (`abs(value)`) originating from non-official (estimated, imputed,
#'   weak, or unknown) components. Assigns `"A"` when `estimated_share == 0`,
#'   `"E(<0.1%)"` for positive shares below `0.05%`, and
#'   `sprintf("E(%.1f%%)", 100 * estimated_share)` otherwise.
#' - `"weakest_flag"`: assigns the lowest-reliability flag among all non-zero
#'   finite components, ranked by `obs_sd_log` (larger standard deviation =
#'   weaker reliability) from `inst/extdata/flag_reliability.csv`
#'   ([read_flag_reliability()]). Ties in reliability are broken
#'   deterministically by tier severity, larger component magnitude share,
#'   registry order, and label order so results are strictly row-order
#'   invariant.
#' - `"fao_two_thirds"`: applies FAO's standard 2/3 official-share aggregation
#'   threshold, assigning `"A"` when `official_share >= threshold` (default
#'   `2 / 3`, within `1e-12` floating-point tolerance) and `"E"` otherwise.
#'
#' Zero-value (`value == 0`) and missing (`is.na(value)`) components contribute
#' zero magnitude to the aggregate and are excluded from `n_components`, share
#' weights, and weakest-flag propagation so zero-mass rows never poison an
#' aggregate flag. Unmapped or `NA` flags on active non-zero rows trigger a
#' `"whep_unknown_flag_warning"` and are treated conservatively as non-official
#' (and weakest under `"weakest_flag"`).
#'
#' @param tbl A data frame or tibble of component rows.
#' @param group_cols Non-empty character vector of column names in `tbl`
#'   defining each aggregate group (for example `c("region", "year")`).
#' @param value_col Numeric value column (unquoted or string). Default: `value`.
#' @param flag_col Character or factor flag column (unquoted or string).
#'   Default: `flag`.
#' @param rule Character scalar selecting the aggregate flag propagation rule.
#'   One of `"estimated_share"` (default), `"weakest_flag"`, or
#'   `"fao_two_thirds"`.
#' @param official_flags Optional non-empty character vector of flags counted as
#'   official / semi-official in `official_share`, `estimated_share`, and
#'   `"fao_two_thirds"`. When `NULL` (default), selects all flags with
#'   `tier %in% c("official", "unofficial")` in `reliability` (`"A"`,
#'   `"Official"`, `""`, `"X"`, `"*"` for the bundled registry).
#' @param threshold Numeric scalar in `(0, 1]` giving the minimum
#'   `official_share` required for an official `"A"` aggregate flag under
#'   `rule = "fao_two_thirds"`. Default: `2 / 3`.
#' @param reliability Optional flag-reliability lookup data frame with columns
#'   `flag`, `obs_sd_log`, and (when `official_flags = NULL`) `tier`. When
#'   `NULL` (default), reads `inst/extdata/flag_reliability.csv` via
#'   [read_flag_reliability()].
#'
#' @return An ungrouped tibble sorted by `group_cols` with one row per group
#'   and columns `group_cols`, `aggregate_value`, `aggregate_flag`,
#'   `official_share`, `estimated_share`, `n_components`, and `flag_rule`.
#'   Groups with zero non-zero finite components receive `n_components = 0L`
#'   and `NA` for `aggregate_flag`, `official_share`, and `estimated_share`.
#'
#' @export
#'
#' @examples
#' tbl <- tibble::tribble(
#'   ~region, ~year, ~value, ~flag,
#'   "EU",    2020L, 200,    "A",
#'   "EU",    2020L, 100,    "E",
#'   "EU",    2020L, 0,      "I",
#'   "EU",    2021L, 100,    "A",
#'   "EU",    2021L, 200,    "I"
#' )
#' compute_aggregate_flags(tbl, c("region", "year"), rule = "estimated_share")
#' compute_aggregate_flags(tbl, c("region", "year"), rule = "weakest_flag")
#' compute_aggregate_flags(tbl, c("region", "year"), rule = "fao_two_thirds")
compute_aggregate_flags <- function(
  tbl,
  group_cols,
  value_col = value,
  flag_col = flag,
  rule = c("estimated_share", "weakest_flag", "fao_two_thirds"),
  official_flags = NULL,
  threshold = 2 / 3,
  reliability = NULL
) {
  rule <- rlang::arg_match(rule)
  val_nm <- .imp_resolve_col(rlang::enquo(value_col), "value_col")
  flag_nm <- .imp_resolve_col(rlang::enquo(flag_col), "flag_col")

  rel <- .imp_resolve_reliability(reliability, official_flags)
  off_flags <- .imp_resolve_official_flags(official_flags, rel)
  .imp_validate_agg_inputs(
    tbl = tbl,
    group_cols = group_cols,
    val_nm = val_nm,
    flag_nm = flag_nm,
    threshold = threshold
  )

  if (nrow(tbl) == 0L) {
    return(whep_carry_access(
      .imp_empty_agg_output(.imp_as_tibble(tbl), group_cols),
      tbl,
      reliability,
      rel
    ))
  }

  val_vec <- as.numeric(tbl[[val_nm]])
  flag_vec <- as.character(tbl[[flag_nm]])

  .imp_warn_unknown_flags(
    val_vec = val_vec,
    flag_vec = flag_vec,
    rel = rel,
    off_flags = off_flags,
    rule = rule,
    user_official = !is.null(official_flags)
  )

  work_list <- as.list(tbl)[group_cols]
  work_list[[".whep_val"]] <- val_vec
  work_list[[".whep_flg"]] <- flag_vec
  work_dt <- data.table::as.data.table(work_list)
  data.table::setorderv(work_dt, group_cols, na.last = TRUE)

  n_work <- nrow(work_dt)
  grp_id <- data.table::rleidv(work_dt, cols = group_cols)
  n_grp <- grp_id[[n_work]]
  first_pos <- if (n_work == 1L) {
    1L
  } else {
    c(1L, which(grp_id[-1L] != grp_id[-n_work]) + 1L)
  }
  keys_list <- lapply(as.list(work_dt)[group_cols], `[`, first_pos)

  rank_tbl <- if (identical(rule, "weakest_flag")) {
    .imp_rank_reliability(rel)
  } else {
    NULL
  }
  agg <- .imp_agg_groups_vec(
    grp_id = grp_id,
    val_vec = work_dt[[".whep_val"]],
    flag_vec = work_dt[[".whep_flg"]],
    n_grp = n_grp,
    rule = rule,
    off_flags = off_flags,
    threshold = threshold,
    rank_tbl = rank_tbl
  )

  out_list <- keys_list
  out_list[["aggregate_value"]] <- agg$aggregate_value
  out_list[["aggregate_flag"]] <- agg$aggregate_flag
  out_list[["official_share"]] <- agg$official_share
  out_list[["estimated_share"]] <- agg$estimated_share
  out_list[["n_components"]] <- agg$n_components
  out_list[["flag_rule"]] <- rep(rule, n_grp)
  out <- tibble::new_tibble(out_list, nrow = n_grp)
  whep_carry_access(out, tbl, reliability, rel)
}

#' Diagnose headline selection and beyond-cap policies side by side
#'
#' @description
#' Runs [select_headline()] across combinations of headline selection strategy
#' (`"tree"` vs `"stacking"`) and beyond-cap handling (`"flag"` vs
#' `"leave_open"`) on a multi-candidate panel returned by [impute_series()]
#' (decision `J13`, `eduaguilera/whep#1773`). Quantifies missingness (`na_rate`,
#' `overall_na_rate`), relative point divergence vs the baseline policy
#' (`med_rel_divergence`, `max_rel_divergence`), uncertainty interval width
#' (`mean_interval_width`, `mean_width_log`, `mean_sd_log`), and quality status
#' shifts (`flag_shift_rate`) across all evaluated policies. When ground-truth
#' values are supplied via `truth`, also computes masked-cell `med_ale`
#' (median absolute log error), linear `rmse`, `rms_log_err`, and empirical
#' interval `coverage` (at `options$level`, default `0.90`).
#'
#' For meaningful interval widths and empirical coverage across both `"tree"`
#' and `"stacking"`, build `candidates` with
#' `impute_series(..., include_uncertainty = TRUE)`. Existing defaults in
#' [select_headline()] and [impute_whep_panel()] are left unchanged.
#'
#' @param candidates A long candidate data frame (typically returned by
#'   [impute_series()]) containing cell keys, `value_col`, `candidate`,
#'   `cell_status`, `gap_position`, `distance`, and `gap_length`.
#' @param value_col Numeric value column (unquoted or string). Default: `value`.
#' @param polity_col Character polity key column (unquoted or string).
#'   Default: `polity_code`.
#' @param time_col Integer-valued time index column (unquoted or string).
#'   Default: `year`.
#' @param options Named list of diagnostic and [select_headline()] options.
#'   Recognised entries (which may also be supplied directly via `...`):
#'   - `.by`: Optional character vector of extra cell-identifying columns
#'     beyond `polity_col`. Inherits `attr(candidates, "whep_series_by")` when
#'     `NULL`.
#'   - `strategies`: Non-empty subset of `c("tree", "stacking")`. Default:
#'     `c("tree", "stacking")`.
#'   - `beyond_cap`: Non-empty subset of `c("flag", "leave_open")`. Default:
#'     `c("flag", "leave_open")`.
#'   - `max_horizon`: Non-negative extrapolation horizon cap in years (or
#'     `Inf`). Default: `Inf`.
#'   - `max_interior_gap`: Non-negative interior gap-length cap in years (or
#'     `Inf`). Default: `Inf`.
#'   - `short_gap_max`: Positive integer forwarded to [select_headline()].
#'     Default: `5L`.
#'   - `rules`: Optional decision-tree rules forwarded to [select_headline()].
#'   - `scores`: Optional performance table or `"whep_panel_benchmark"` object
#'     forwarded to [select_headline()].
#'   - `score_metric`: Metric selector forwarded to [select_headline()].
#'     Default: `"auto"`.
#'   - `stacking_scale`: Combination scale forwarded to [select_headline()].
#'     Default: `"log"`.
#'   - `exclude_candidates`: Candidate vector excluded from numeric stacking.
#'     Default: `"leave_open"`.
#'   - `level`: Nominal interval coverage level in `(0, 1)`. Default: `0.90`.
#'   - `truth_col`: Optional character column name in `truth` holding ground
#'     truth values. When `NULL`, uses `"truth"` if present, else `value_col`.
#'   - `baseline_policy`: Optional policy identifier (`"<strategy>__<beyond>"`)
#'     used as reference for divergence and status shifts in `summary`.
#'     Defaults to the first policy in the evaluated grid (`"tree__flag"`).
#' @param ... Optional named overrides merged into `options` (for example
#'   `max_horizon = 5L` or `scores = bench`). Unnamed or unknown arguments
#'   abort loudly.
#' @param truth Optional data frame of ground-truth values keyed on
#'   `c(polity_col, .by, time_col)` (no duplicate keys). When supplied, appends
#'   `n_truth_eval`, `med_ale`, `rmse`, `rms_log_err`, and `coverage` to
#'   `summary` (evaluated strictly on `cell_status == "missing"` cells).
#'   Default: `NULL`.
#'
#' @return A list of class `"whep_headline_policy_diag"` with four elements:
#'   - `summary`: Tibble with one row per `(strategy, beyond_cap)` policy and
#'     coverage, divergence, interval-width, flag-shift, and optional truth
#'     accuracy columns.
#'   - `pairwise`: Tibble comparing every unordered pair of policies
#'     (`policy_a`, `policy_b`) on overlap count, unilateral NA counts,
#'     median/max relative divergence, median absolute log difference, and
#'     imputation-status shifts.
#'   - `flag_shifts`: Tibble counting `(imputation_status, method_imputed)`
#'     distributions per policy.
#'   - `headlines`: Named list of per-policy headline tibbles returned by
#'     [select_headline()] with `include_uncertainty = TRUE`.
#'
#' @export
#'
#' @examples
#' yrs <- 2010L:2020L
#' panel_true <- tibble::tibble(
#'   polity_code = rep("ESP-1800-2025", length(yrs)),
#'   year = yrs,
#'   value = 100 * exp(0.05 * (seq_along(yrs) - 1L))
#' )
#' panel_miss <- panel_true
#' panel_miss$value[c(1L, 2L, 3L, 6L, 7L)] <- NA_real_
#' cands <- impute_series(
#'   panel_miss,
#'   value,
#'   methods = c("ssm_local", "kalman_llt", "linear", "leave_open"),
#'   include_uncertainty = TRUE
#' )
#' diag <- diagnose_headline_policy(
#'   cands,
#'   value,
#'   max_horizon = 1L,
#'   truth = panel_true
#' )
#' diag$summary
diagnose_headline_policy <- function(
  candidates,
  value_col = value,
  polity_col = polity_code,
  time_col = year,
  options = list(),
  ...,
  truth = NULL
) {
  val_nm <- .imp_resolve_col(rlang::enquo(value_col), "value_col")
  pol_nm <- .imp_resolve_col(rlang::enquo(polity_col), "polity_col")
  time_nm <- .imp_resolve_col(rlang::enquo(time_col), "time_col")

  opt <- .imp_parse_diag_opts(options, list(...), candidates)
  series_by <- unique(c(pol_nm, opt$.by))
  cell_keys <- c(series_by, time_nm)

  .imp_validate_diag_inputs(
    candidates = candidates,
    val_nm = val_nm,
    pol_nm = pol_nm,
    time_nm = time_nm,
    series_by = series_by
  )

  truth_info <- .imp_resolve_truth(truth, cell_keys, val_nm, opt$truth_col)

  grid <- expand.grid(
    beyond_cap = opt$beyond_cap,
    strategy = opt$strategies,
    stringsAsFactors = FALSE
  )
  grid <- tibble::tibble(
    policy = paste0(grid$strategy, "__", grid$beyond_cap),
    strategy = grid$strategy,
    beyond_cap = grid$beyond_cap
  )

  base_pol <- if (is.null(opt$baseline_policy)) {
    grid$policy[[1L]]
  } else {
    opt$baseline_policy
  }
  if (!(base_pol %in% grid$policy)) {
    cli::cli_abort(
      paste0(
        "{.arg options$baseline_policy} ({.val {base_pol}}) must be one of ",
        "the evaluated policies: {.val {grid$policy}}."
      )
    )
  }

  cands_tbl <- .imp_as_tibble(candidates)
  up_beyond <- .imp_upstream_beyond_keys(cands_tbl, cell_keys)

  runs <- purrr::pmap(
    list(
      strategy = grid$strategy,
      beyond_cap = grid$beyond_cap,
      policy = grid$policy
    ),
    .imp_run_policy_one,
    candidates = cands_tbl,
    val_nm = val_nm,
    pol_nm = pol_nm,
    time_nm = time_nm,
    cell_keys = cell_keys,
    up_beyond = up_beyond,
    opt = opt
  )
  names(runs) <- grid$policy

  base_run <- runs[[base_pol]]
  summary_rows <- purrr::map(
    runs,
    .imp_summarise_policy,
    base_run = base_run,
    val_nm = val_nm,
    cell_keys = cell_keys,
    truth_info = truth_info
  )
  summary_tbl <- dplyr::bind_rows(summary_rows) |>
    tibble::as_tibble() |>
    whep_carry_access(candidates, truth, opt$scores)
  pairwise_tbl <- .imp_build_pairwise(runs, val_nm) |>
    whep_carry_access(candidates, truth, opt$scores)
  shift_tbl <- .imp_build_flag_shifts(runs) |>
    whep_carry_access(candidates, truth, opt$scores)
  headlines <- purrr::map(
    runs,
    function(r) whep_carry_access(r$headline, candidates, truth, opt$scores)
  )

  structure(
    list(
      summary = summary_tbl,
      pairwise = pairwise_tbl,
      flag_shifts = shift_tbl,
      headlines = headlines
    ),
    class = "whep_headline_policy_diag"
  )
}

# Shared private helpers -------------------------------------------------------

.imp_resolve_col <- function(quo, arg_name) {
  if (rlang::quo_is_missing(quo) || rlang::quo_is_null(quo)) {
    cli::cli_abort("{.arg {arg_name}} must be a column name.")
  }
  rlang::as_name(quo)
}

.imp_as_tibble <- function(x) {
  if (data.table::is.data.table(x)) {
    out <- tibble::new_tibble(as.list(data.table::copy(x)), nrow = nrow(x))
    return(whep_carry_access(out, x))
  }
  whep_carry_access(tibble::as_tibble(x), x)
}

.imp_col_as_char <- function(col_nm, df) {
  x <- as.character(df[[col_nm]])
  if (length(x) == 0L) {
    return(character(0))
  }
  out <- paste0(nchar(x, type = "bytes", allowNA = TRUE), ":", x)
  out[is.na(x)] <- "N"
  out
}

.imp_composite_key <- function(df, cols) {
  if (nrow(df) == 0L) {
    return(character(0))
  }
  if (length(cols) == 0L) {
    return(rep("__all__", nrow(df)))
  }
  if (length(cols) == 1L) {
    return(.imp_col_as_char(cols, df))
  }
  parts <- lapply(cols, .imp_col_as_char, df = df)
  do.call(paste, c(parts, list(sep = "\x1f")))
}

.imp_safe_mean <- function(x) {
  x <- x[is.finite(x)]
  if (length(x) == 0L) {
    return(NA_real_)
  }
  mean(x)
}

.imp_safe_median <- function(x) {
  x <- x[is.finite(x)]
  if (length(x) == 0L) {
    return(NA_real_)
  }
  stats::median(x)
}

.imp_safe_max <- function(x) {
  x <- x[is.finite(x)]
  if (length(x) == 0L) {
    return(NA_real_)
  }
  max(x)
}

.imp_safe_rmse <- function(err) {
  err <- err[is.finite(err)]
  if (length(err) == 0L) {
    return(NA_real_)
  }
  sqrt(mean(err^2))
}

.imp_safe_lgl_mean <- function(x) {
  x <- x[!is.na(x)]
  if (length(x) == 0L) {
    return(NA_real_)
  }
  mean(x)
}

# compute_aggregate_flags() helpers --------------------------------------------

.imp_resolve_reliability <- function(reliability, official_flags) {
  if (is.null(reliability)) {
    return(read_flag_reliability())
  }
  if (!is.data.frame(reliability)) {
    cli::cli_abort("{.arg reliability} must be `NULL` or a data frame.")
  }
  req <- c("flag", "obs_sd_log")
  if (is.null(official_flags)) {
    req <- c(req, "tier")
  }
  miss <- setdiff(req, names(reliability))
  if (length(miss) > 0L) {
    cli::cli_abort(
      "Column{?s} {.field {miss}} not found in {.arg reliability}."
    )
  }
  rel <- .imp_as_tibble(reliability)
  if (anyNA(rel$flag) || anyDuplicated(as.character(rel$flag)) > 0L) {
    cli::cli_abort(
      "{.arg reliability} must have unique non-missing {.field flag} entries."
    )
  }
  sd_raw <- rel$obs_sd_log
  if (!is.numeric(sd_raw) && !(is.logical(sd_raw) && all(is.na(sd_raw)))) {
    cli::cli_abort(
      "Column {.field obs_sd_log} in {.arg reliability} must be numeric."
    )
  }
  sd_val <- as.numeric(sd_raw)
  if (any(is.nan(sd_val))) {
    cli::cli_abort(
      "Column {.field obs_sd_log} in {.arg reliability} must not contain NaN."
    )
  }
  bad_sd <- !is.na(sd_val) & (!is.finite(sd_val) | sd_val <= 0)
  if (any(bad_sd)) {
    cli::cli_abort(
      "Non-missing {.field obs_sd_log} values in {.arg reliability} must be > 0."
    )
  }
  rel[["flag"]] <- as.character(rel$flag)
  rel[["obs_sd_log"]] <- sd_val
  if (!rlang::has_name(rel, "tier")) {
    rel[["tier"]] <- rep(NA_character_, nrow(rel))
  } else {
    rel[["tier"]] <- as.character(rel$tier)
  }
  rel
}

.imp_resolve_official_flags <- function(official_flags, rel) {
  if (is.null(official_flags)) {
    off <- rel$flag[
      !is.na(rel$tier) & rel$tier %in% c("official", "unofficial")
    ]
    if (length(off) == 0L) {
      cli::cli_abort(
        paste0(
          "No {.val official} or {.val unofficial} flags found in ",
          "{.arg reliability}; supply {.arg official_flags} explicitly."
        )
      )
    }
    return(unique(as.character(off)))
  }
  if (
    !rlang::is_character(official_flags) ||
      length(official_flags) == 0L ||
      anyNA(official_flags)
  ) {
    cli::cli_abort(
      "{.arg official_flags} must be `NULL` or a non-empty character vector."
    )
  }
  unique(official_flags)
}

.imp_validate_agg_inputs <- function(
  tbl,
  group_cols,
  val_nm,
  flag_nm,
  threshold
) {
  if (!is.data.frame(tbl)) {
    cli::cli_abort("{.arg tbl} must be a data frame or tibble.")
  }
  if (
    !rlang::is_character(group_cols) ||
      length(group_cols) == 0L ||
      any(is.na(group_cols) | !nzchar(group_cols))
  ) {
    cli::cli_abort(
      "{.arg group_cols} must be a non-empty character vector of column names."
    )
  }
  if (anyDuplicated(group_cols) > 0L) {
    cli::cli_abort("{.arg group_cols} must not contain duplicate names.")
  }
  if (val_nm %in% group_cols || flag_nm %in% group_cols) {
    cli::cli_abort(
      "{.arg group_cols} must not include {.arg value_col} or {.arg flag_col}."
    )
  }
  req <- unique(c(group_cols, val_nm, flag_nm))
  miss <- setdiff(req, names(tbl))
  if (length(miss) > 0L) {
    cli::cli_abort("Column{?s} {.field {miss}} not found in {.arg tbl}.")
  }
  if (
    !is.numeric(threshold) ||
      length(threshold) != 1L ||
      !is.finite(threshold) ||
      threshold <= 0 ||
      threshold > 1
  ) {
    cli::cli_abort(
      "{.arg threshold} must be a finite numeric scalar in (0, 1]."
    )
  }
  if (nrow(tbl) == 0L) {
    return(invisible(TRUE))
  }

  val_vec <- tbl[[val_nm]]
  if (!is.numeric(val_vec) && !all(is.na(val_vec))) {
    cli::cli_abort("Column {.field {val_nm}} in {.arg tbl} must be numeric.")
  }
  if (any(is.infinite(val_vec) | is.nan(val_vec))) {
    cli::cli_abort(
      "Column {.field {val_nm}} in {.arg tbl} must not contain Inf or NaN."
    )
  }
  flag_vec <- tbl[[flag_nm]]
  if (
    !is.character(flag_vec) &&
      !is.factor(flag_vec) &&
      !all(is.na(flag_vec))
  ) {
    cli::cli_abort(
      "Column {.field {flag_nm}} in {.arg tbl} must be character or factor."
    )
  }
  invisible(TRUE)
}

.imp_empty_agg_output <- function(df, group_cols) {
  out <- df[0L, group_cols, drop = FALSE]
  out[["aggregate_value"]] <- numeric(0)
  out[["aggregate_flag"]] <- character(0)
  out[["official_share"]] <- numeric(0)
  out[["estimated_share"]] <- numeric(0)
  out[["n_components"]] <- integer(0)
  out[["flag_rule"]] <- character(0)
  tibble::as_tibble(out)
}

.imp_warn_unknown_flags <- function(
  val_vec,
  flag_vec,
  rel,
  off_flags,
  rule,
  user_official
) {
  active <- is.finite(val_vec) & val_vec != 0
  if (!any(active)) {
    return(invisible(FALSE))
  }
  act_flags <- flag_vec[active]
  known <- rel$flag
  if (user_official && !identical(rule, "weakest_flag")) {
    known <- unique(c(known, off_flags))
  }
  has_na <- anyNA(act_flags)
  unmapped <- sort(unique(setdiff(act_flags[!is.na(act_flags)], known)))
  if (!has_na && length(unmapped) == 0L) {
    return(invisible(FALSE))
  }
  labels <- c(unmapped, if (has_na) "<NA>" else character(0))
  cli::cli_warn(
    c(
      paste0(
        "Unrecognised flag{?s} encountered on active non-zero component{?s}: ",
        "{.val {labels}}."
      ),
      "i" = paste0(
        "Treated conservatively as non-official (and weakest under ",
        "{.val weakest_flag})."
      )
    ),
    class = "whep_unknown_flag_warning"
  )
  invisible(TRUE)
}

.imp_rank_reliability <- function(rel) {
  tier_map <- c(
    official = 1L,
    unofficial = 2L,
    estimated = 3L,
    imputed = 4L,
    qc_weak = 5L,
    missing = 6L
  )
  t_rank <- unname(tier_map[rel$tier])
  t_rank[is.na(t_rank)] <- 7L
  sd_rank <- ifelse(is.finite(rel$obs_sd_log), rel$obs_sd_log, Inf)
  tibble::tibble(
    flag = rel$flag,
    sd_rank = sd_rank,
    tier_rank = as.integer(t_rank),
    table_pos = seq_len(nrow(rel))
  )
}

.imp_agg_groups_vec <- function(
  grp_id,
  val_vec,
  flag_vec,
  n_grp,
  rule,
  off_flags,
  threshold,
  rank_tbl
) {
  agg_val <- rep(NA_real_, n_grp)
  agg_flag <- rep(NA_character_, n_grp)
  off_share <- rep(NA_real_, n_grp)
  est_share <- rep(NA_real_, n_grp)
  n_comp <- integer(n_grp)

  fin <- is.finite(val_vec)
  if (any(fin)) {
    dt_fin <- data.table::data.table(.g = grp_id[fin], .v = val_vec[fin])
    sum_fin <- dt_fin[, lapply(.SD, sum), by = ".g", .SDcols = ".v"]
    agg_val[sum_fin[[".g"]]] <- sum_fin[[".v"]]
  }

  active <- fin & (val_vec != 0)
  if (!any(active)) {
    return(list(
      aggregate_value = agg_val,
      aggregate_flag = agg_flag,
      official_share = off_share,
      estimated_share = est_share,
      n_components = n_comp
    ))
  }

  g_act <- grp_id[active]
  w_act <- abs(val_vec[active])
  f_act <- flag_vec[active]
  n_comp <- as.integer(tabulate(g_act, nbins = n_grp))

  is_off <- !is.na(f_act) &
    (data.table::chmatch(f_act, off_flags, nomatch = 0L) > 0L)
  dt_act <- data.table::data.table(
    .g = g_act,
    .w = w_act,
    .woff = data.table::fifelse(is_off, w_act, 0),
    .west = data.table::fifelse(is_off, 0, w_act)
  )
  s_act <- dt_act[,
    lapply(.SD, sum),
    by = ".g",
    .SDcols = c(".w", ".woff", ".west")
  ]
  g_a <- s_act[[".g"]]
  tot_w <- s_act[[".w"]]
  off_s <- pmin(1, pmax(0, s_act[[".woff"]] / tot_w))
  est_s <- pmin(1, pmax(0, s_act[[".west"]] / tot_w))
  off_share[g_a] <- off_s
  est_share[g_a] <- est_s

  if (identical(rule, "estimated_share")) {
    agg_flag[g_a] <- .imp_format_est_flags_vec(est_s)
  } else if (identical(rule, "fao_two_thirds")) {
    agg_flag[g_a] <- data.table::fifelse(
      off_s + 1e-12 >= threshold,
      "A",
      "E"
    )
  } else {
    agg_flag <- .imp_pick_weakest_vec(
      g_act = g_act,
      f_act = f_act,
      w_act = w_act,
      rank_tbl = rank_tbl,
      n_grp = n_grp
    )
  }

  list(
    aggregate_value = agg_val,
    aggregate_flag = agg_flag,
    official_share = off_share,
    estimated_share = est_share,
    n_components = n_comp
  )
}

.imp_format_est_flags_vec <- function(est_share) {
  lbl <- rep("A", length(est_share))
  mid <- est_share > 1e-12 & est_share < 0.0005
  hi <- est_share >= 0.0005
  if (any(mid)) {
    lbl[mid] <- "E(<0.1%)"
  }
  if (any(hi)) {
    fmt <- sprintf("E(%.1f%%)", 100 * est_share[hi])
    fmt[fmt == "E(0.0%)"] <- "E(0.1%)"
    lbl[hi] <- fmt
  }
  lbl
}

.imp_pick_weakest_vec <- function(g_act, f_act, w_act, rank_tbl, n_grp) {
  na_tok <- "\x1d__NA_FLAG__"
  tok <- data.table::fifelse(is.na(f_act), na_tok, f_act)
  u_tok <- unique(tok)
  fid <- data.table::chmatch(tok, u_tok)

  hit <- match(u_tok, rank_tbl$flag)
  is_na_tok <- u_tok == na_tok
  u_sd_r <- ifelse(is.na(hit), Inf, rank_tbl$sd_rank[hit])
  u_tier_r <- ifelse(
    is_na_tok,
    8L,
    ifelse(is.na(hit), 7L, rank_tbl$tier_rank[hit])
  )
  u_pos_r <- ifelse(is.na(hit), nrow(rank_tbl) + 1L, rank_tbl$table_pos[hit])
  u_lbl <- ifelse(is_na_tok, "unknown", u_tok)
  u_tie <- integer(length(u_tok))
  u_tie[order(u_pos_r, u_lbl)] <- seq_along(u_tok)

  dt_f <- data.table::data.table(.g = g_act, .fid = fid, .w = w_act)
  mass_dt <- dt_f[, lapply(.SD, sum), by = c(".g", ".fid"), .SDcols = ".w"]

  mfid <- mass_dt[[".fid"]]
  data.table::set(mass_dt, j = ".sd", value = u_sd_r[mfid])
  data.table::set(mass_dt, j = ".tier", value = u_tier_r[mfid])
  data.table::set(mass_dt, j = ".tie", value = u_tie[mfid])
  data.table::setorderv(
    mass_dt,
    cols = c(".g", ".sd", ".tier", ".w", ".tie"),
    order = c(1L, -1L, -1L, -1L, 1L)
  )

  mg <- mass_dt[[".g"]]
  m <- length(mg)
  first_m <- if (m == 1L) 1L else c(1L, which(mg[-1L] != mg[-m]) + 1L)
  out <- rep(NA_character_, n_grp)
  out[mg[first_m]] <- u_lbl[mass_dt[[".fid"]][first_m]]
  out
}

# diagnose_headline_policy() helpers -------------------------------------------

.imp_parse_diag_opts <- function(options, dots, candidates) {
  if (!is.list(options)) {
    cli::cli_abort("{.arg options} must be a named list.")
  }
  if (length(options) > 0L) {
    opt_nms <- names(options)
    if (is.null(opt_nms) || any(!nzchar(opt_nms))) {
      cli::cli_abort("All entries in {.arg options} must be named.")
    }
  }
  if (length(dots) > 0L) {
    dot_nms <- names(dots)
    if (is.null(dot_nms) || any(!nzchar(dot_nms))) {
      cli::cli_abort("All arguments passed via {.arg ...} must be named.")
    }
  }

  inherited_by <- attr(candidates, "whep_series_by")
  defaults <- list(
    .by = inherited_by,
    strategies = c("tree", "stacking"),
    beyond_cap = c("flag", "leave_open"),
    max_horizon = Inf,
    max_interior_gap = Inf,
    short_gap_max = 5L,
    rules = NULL,
    scores = NULL,
    score_metric = "auto",
    stacking_scale = "log",
    exclude_candidates = "leave_open",
    level = 0.90,
    truth_col = NULL,
    baseline_policy = NULL
  )

  unknown_opt <- setdiff(names(options), names(defaults))
  if (length(unknown_opt) > 0L) {
    cli::cli_abort(
      "Unknown {.arg options} entr{?y/ies}: {.field {unknown_opt}}."
    )
  }
  unknown_dot <- setdiff(names(dots), names(defaults))
  if (length(unknown_dot) > 0L) {
    cli::cli_abort(
      "Unknown {.arg ...} argument{?s}: {.field {unknown_dot}}."
    )
  }

  if (length(options) > 0L) {
    defaults <- utils::modifyList(defaults, options, keep.null = TRUE)
  }
  if (length(dots) > 0L) {
    defaults <- utils::modifyList(defaults, dots, keep.null = TRUE)
  }

  if (
    !rlang::is_character(defaults$strategies) ||
      length(defaults$strategies) == 0L ||
      anyNA(defaults$strategies)
  ) {
    cli::cli_abort(
      "{.arg options$strategies} must be a non-empty character vector."
    )
  }
  strategies <- defaults$strategies
  defaults$strategies <- unique(rlang::arg_match(
    strategies,
    c("tree", "stacking"),
    multiple = TRUE
  ))

  if (
    !rlang::is_character(defaults$beyond_cap) ||
      length(defaults$beyond_cap) == 0L ||
      anyNA(defaults$beyond_cap)
  ) {
    cli::cli_abort(
      "{.arg options$beyond_cap} must be a non-empty character vector."
    )
  }
  beyond_cap <- defaults$beyond_cap
  defaults$beyond_cap <- unique(rlang::arg_match(
    beyond_cap,
    c("flag", "leave_open"),
    multiple = TRUE
  ))

  mh <- defaults$max_horizon
  if (!is.numeric(mh) || length(mh) != 1L || is.na(mh) || mh < 0) {
    cli::cli_abort(
      "{.arg options$max_horizon} must be a non-negative number (or `Inf`)."
    )
  }
  mig <- defaults$max_interior_gap
  if (!is.numeric(mig) || length(mig) != 1L || is.na(mig) || mig < 0) {
    cli::cli_abort(
      paste0(
        "{.arg options$max_interior_gap} must be a non-negative number ",
        "(or `Inf`)."
      )
    )
  }
  if (
    !is.null(defaults$truth_col) &&
      (!rlang::is_string(defaults$truth_col) || !nzchar(defaults$truth_col))
  ) {
    cli::cli_abort(
      "{.arg options$truth_col} must be `NULL` or a non-empty string."
    )
  }
  if (
    !is.null(defaults$baseline_policy) &&
      (!rlang::is_string(defaults$baseline_policy) ||
        !nzchar(defaults$baseline_policy))
  ) {
    cli::cli_abort(
      "{.arg options$baseline_policy} must be `NULL` or a non-empty string."
    )
  }
  defaults
}

.imp_validate_diag_inputs <- function(
  candidates,
  val_nm,
  pol_nm,
  time_nm,
  series_by
) {
  if (!is.data.frame(candidates)) {
    cli::cli_abort("{.arg candidates} must be a data frame or tibble.")
  }
  req <- unique(c(
    val_nm,
    pol_nm,
    time_nm,
    series_by,
    "candidate",
    "cell_status",
    "gap_position",
    "distance",
    "gap_length"
  ))
  miss <- setdiff(req, names(candidates))
  if (length(miss) > 0L) {
    cli::cli_abort(
      "Column{?s} {.field {miss}} not found in {.arg candidates}."
    )
  }
  invisible(TRUE)
}

.imp_resolve_truth <- function(truth, cell_keys, val_nm, truth_col) {
  if (is.null(truth)) {
    return(NULL)
  }
  if (!is.data.frame(truth)) {
    cli::cli_abort("{.arg truth} must be `NULL` or a data frame.")
  }
  miss_keys <- setdiff(cell_keys, names(truth))
  if (length(miss_keys) > 0L) {
    cli::cli_abort(
      "Key column{?s} {.field {miss_keys}} not found in {.arg truth}."
    )
  }
  t_col <- if (!is.null(truth_col)) {
    truth_col
  } else if (rlang::has_name(truth, "truth")) {
    "truth"
  } else {
    val_nm
  }
  if (!rlang::has_name(truth, t_col)) {
    cli::cli_abort(
      "Truth value column {.field {t_col}} not found in {.arg truth}."
    )
  }
  df <- .imp_as_tibble(truth)
  t_vals <- df[[t_col]]
  if (!is.numeric(t_vals) && !all(is.na(t_vals))) {
    cli::cli_abort("Column {.field {t_col}} in {.arg truth} must be numeric.")
  }
  if (any(is.infinite(t_vals) | is.nan(t_vals))) {
    cli::cli_abort(
      "Column {.field {t_col}} in {.arg truth} must not contain Inf or NaN."
    )
  }
  keys <- .imp_composite_key(df, cell_keys)
  if (anyDuplicated(keys) > 0L) {
    cli::cli_abort(
      "Duplicate {.field {cell_keys}} keys found in {.arg truth}."
    )
  }
  list(keys = keys, values = as.numeric(t_vals))
}

.imp_upstream_beyond_keys <- function(candidates, cell_keys) {
  if (
    nrow(candidates) == 0L ||
      !rlang::has_name(candidates, "imputation_status")
  ) {
    return(character(0))
  }
  hit <- candidates$cell_status == "missing" &
    candidates$candidate != "leave_open" &
    !is.na(candidates$imputation_status) &
    candidates$imputation_status == "beyond_cap"
  if (!any(hit)) {
    return(character(0))
  }
  unique(.imp_composite_key(candidates[hit, , drop = FALSE], cell_keys))
}

.imp_ensure_leave_open <- function(candidates, val_nm, cell_keys) {
  if (nrow(candidates) == 0L || "leave_open" %in% candidates$candidate) {
    return(candidates)
  }
  keys <- .imp_composite_key(candidates, cell_keys)
  lo <- candidates[!duplicated(keys), , drop = FALSE]
  lo[["candidate"]] <- rep("leave_open", nrow(lo))
  is_miss <- lo$cell_status == "missing"
  if (any(is_miss)) {
    lo[[val_nm]][is_miss] <- NA_real_
    if (rlang::has_name(lo, "method_imputed")) {
      lo[["method_imputed"]][is_miss] <- "leave_open"
    }
    if (rlang::has_name(lo, "imputation_status")) {
      lo[["imputation_status"]][is_miss] <- "left_open"
    }
    ci_cols <- intersect(
      c("value_sd_log", "value_lower", "value_upper"),
      names(lo)
    )
    if (length(ci_cols) > 0L) {
      lo[is_miss, ci_cols] <- NA_real_
    }
  }
  dplyr::bind_rows(candidates, lo)
}

.imp_run_policy_one <- function(
  strategy,
  beyond_cap,
  policy,
  candidates,
  val_nm,
  pol_nm,
  time_nm,
  cell_keys,
  up_beyond,
  opt
) {
  cands_use <- if (identical(beyond_cap, "leave_open")) {
    .imp_ensure_leave_open(candidates, val_nm, cell_keys)
  } else {
    candidates
  }

  hl_opts <- list(
    .by = opt$.by,
    rules = opt$rules,
    scores = opt$scores,
    score_metric = opt$score_metric,
    stacking_scale = opt$stacking_scale,
    short_gap_max = opt$short_gap_max,
    max_horizon = if (identical(beyond_cap, "leave_open")) {
      opt$max_horizon
    } else {
      Inf
    },
    exclude_candidates = opt$exclude_candidates,
    level = opt$level
  )

  hl <- select_headline(
    candidates = cands_use,
    value_col = !!rlang::sym(val_nm),
    polity_col = !!rlang::sym(pol_nm),
    time_col = !!rlang::sym(time_nm),
    strategy = strategy,
    include_uncertainty = TRUE,
    options = hl_opts
  )

  applied <- .imp_apply_beyond_policy(
    hl = hl,
    val_nm = val_nm,
    cell_keys = cell_keys,
    up_beyond = up_beyond,
    beyond_cap = beyond_cap,
    max_horizon = opt$max_horizon,
    max_interior_gap = opt$max_interior_gap
  )

  list(
    policy = policy,
    strategy = strategy,
    beyond_cap = beyond_cap,
    headline = applied$headline,
    is_beyond = applied$is_beyond
  )
}

.imp_apply_beyond_policy <- function(
  hl,
  val_nm,
  cell_keys,
  up_beyond,
  beyond_cap,
  max_horizon,
  max_interior_gap
) {
  n <- nrow(hl)
  if (n == 0L) {
    return(list(headline = hl, is_beyond = logical(0)))
  }

  is_miss <- hl$cell_status == "missing"
  over_edge <- hl$gap_position %in%
    c("backward", "forward") &
    is.finite(hl$distance) &
    hl$distance > max_horizon
  over_int <- hl$gap_position == "interior" &
    is.finite(hl$gap_length) &
    hl$gap_length > max_interior_gap
  was_up <- if (length(up_beyond) > 0L) {
    .imp_composite_key(hl, cell_keys) %in% up_beyond
  } else {
    rep(FALSE, n)
  }
  was_beyond <- was_up |
    (!is.na(hl$imputation_status) & hl$imputation_status == "beyond_cap")
  is_beyond <- is_miss & (over_edge | over_int | was_beyond)

  if (any(is_beyond)) {
    if (identical(beyond_cap, "flag")) {
      hit <- is_beyond & is.finite(hl[[val_nm]])
      hl[["imputation_status"]][hit] <- "beyond_cap"
      hl[["headline_node"]][hit] <- "beyond_horizon"
    } else {
      hl[[val_nm]][is_beyond] <- NA_real_
      hl[["value_sd_log"]][is_beyond] <- NA_real_
      hl[["value_lower"]][is_beyond] <- NA_real_
      hl[["value_upper"]][is_beyond] <- NA_real_
      hl[["method_imputed"]][is_beyond] <- "leave_open"
      hl[["selected_candidate"]][is_beyond] <- "leave_open"
      hl[["headline_node"]][is_beyond] <- "beyond_horizon"
      hl[["imputation_status"]][is_beyond] <- "left_open"
    }
  }

  list(headline = tibble::as_tibble(hl), is_beyond = is_beyond)
}

.imp_rel_divergence <- function(est, ref) {
  ok <- is.finite(est) & is.finite(ref)
  if (!any(ok)) {
    return(numeric(0))
  }
  e <- est[ok]
  r <- ref[ok]
  out <- rep(NA_real_, length(e))
  zero_both <- (r == 0) & (e == 0)
  out[zero_both] <- 0
  nz <- abs(r) > 0
  out[nz] <- abs(e[nz] - r[nz]) / abs(r[nz])
  out[is.finite(out)]
}

.imp_status_changed <- function(st_a, st_b) {
  both_na <- is.na(st_a) & is.na(st_b)
  same <- both_na | (!is.na(st_a) & !is.na(st_b) & st_a == st_b)
  !same
}

.imp_summarise_policy <- function(
  run,
  base_run,
  val_nm,
  cell_keys,
  truth_info
) {
  hl <- run$headline
  base_hl <- base_run$headline
  n_cells <- as.integer(nrow(hl))

  is_miss <- if (n_cells > 0L) hl$cell_status == "missing" else logical(0)
  n_miss <- as.integer(sum(is_miss))

  vals <- if (n_cells > 0L) as.numeric(hl[[val_nm]]) else numeric(0)
  base_vals <- if (n_cells > 0L) as.numeric(base_hl[[val_nm]]) else numeric(0)
  sd_vec <- if (n_cells > 0L) as.numeric(hl$value_sd_log) else numeric(0)
  lo_vec <- if (n_cells > 0L) as.numeric(hl$value_lower) else numeric(0)
  hi_vec <- if (n_cells > 0L) as.numeric(hl$value_upper) else numeric(0)

  n_imp <- as.integer(sum(is_miss & is.finite(vals)))
  n_na <- as.integer(sum(is_miss & is.na(vals)))
  n_beyond <- as.integer(sum(run$is_beyond))
  na_rate <- if (n_miss > 0L) n_na / n_miss else NA_real_
  overall_na <- if (n_cells > 0L) mean(is.na(vals)) else NA_real_

  rel_div <- .imp_rel_divergence(vals[is_miss], base_vals[is_miss])
  med_div <- .imp_safe_median(rel_div)
  max_div <- .imp_safe_max(rel_div)

  ci_ok <- is_miss & is.finite(lo_vec) & is.finite(hi_vec)
  width_lin <- hi_vec[ci_ok] - lo_vec[ci_ok]
  ci_pos <- ci_ok & lo_vec > 0 & hi_vec > 0
  width_log <- log(hi_vec[ci_pos] / lo_vec[ci_pos])

  shift_rate <- if (n_miss > 0L) {
    mean(.imp_status_changed(
      hl$imputation_status[is_miss],
      base_hl$imputation_status[is_miss]
    ))
  } else {
    NA_real_
  }

  row <- tibble::tibble(
    policy = run$policy,
    strategy = run$strategy,
    beyond_cap = run$beyond_cap,
    n_cells = n_cells,
    n_missing_cells = n_miss,
    n_imputed = n_imp,
    n_beyond_cap = n_beyond,
    n_na = n_na,
    na_rate = na_rate,
    overall_na_rate = overall_na,
    med_rel_divergence = med_div,
    max_rel_divergence = max_div,
    mean_interval_width = .imp_safe_mean(width_lin),
    mean_width_log = .imp_safe_mean(width_log),
    mean_sd_log = .imp_safe_mean(sd_vec[is_miss]),
    flag_shift_rate = shift_rate
  )

  if (!is.null(truth_info)) {
    tr_metrics <- .imp_eval_truth(
      hl = hl,
      vals = vals,
      lo_vec = lo_vec,
      hi_vec = hi_vec,
      is_miss = is_miss,
      cell_keys = cell_keys,
      truth_info = truth_info
    )
    row <- dplyr::bind_cols(row, tr_metrics)
  }
  row
}

.imp_eval_truth <- function(
  hl,
  vals,
  lo_vec,
  hi_vec,
  is_miss,
  cell_keys,
  truth_info
) {
  if (nrow(hl) == 0L || !any(is_miss)) {
    return(tibble::tibble(
      n_truth_eval = 0L,
      med_ale = NA_real_,
      rmse = NA_real_,
      rms_log_err = NA_real_,
      coverage = NA_real_
    ))
  }
  hl_keys <- .imp_composite_key(hl, cell_keys)
  hit <- match(hl_keys, truth_info$keys)
  tr_vals <- truth_info$values[hit]

  eval_ok <- is_miss & is.finite(tr_vals) & is.finite(vals)
  n_eval <- as.integer(sum(eval_ok))
  pos_ok <- eval_ok & tr_vals > 0 & vals > 0
  log_err <- log(vals[pos_ok] / tr_vals[pos_ok])

  ci_ok <- eval_ok & is.finite(lo_vec) & is.finite(hi_vec)
  covered <- tr_vals[ci_ok] >= lo_vec[ci_ok] & tr_vals[ci_ok] <= hi_vec[ci_ok]

  tibble::tibble(
    n_truth_eval = n_eval,
    med_ale = .imp_safe_median(abs(log_err)),
    rmse = .imp_safe_rmse(vals[eval_ok] - tr_vals[eval_ok]),
    rms_log_err = .imp_safe_rmse(log_err),
    coverage = .imp_safe_lgl_mean(covered)
  )
}

.imp_build_pairwise <- function(runs, val_nm) {
  pols <- names(runs)
  k <- length(pols)
  if (k < 2L) {
    return(tibble::tibble(
      policy_a = character(0),
      policy_b = character(0),
      n_overlap = integer(0),
      n_only_a_na = integer(0),
      n_only_b_na = integer(0),
      med_rel_divergence = numeric(0),
      max_rel_divergence = numeric(0),
      med_abs_log_diff = numeric(0),
      n_status_shifts = integer(0),
      status_shift_rate = numeric(0)
    ))
  }

  idx_mat <- utils::combn(seq_len(k), 2L)
  pairs <- purrr::map2(
    idx_mat[1L, ],
    idx_mat[2L, ],
    .imp_compare_pair_idx,
    runs = runs,
    val_nm = val_nm
  )
  dplyr::bind_rows(pairs) |> tibble::as_tibble()
}

.imp_compare_pair_idx <- function(idx_a, idx_b, runs, val_nm) {
  .imp_compare_pair(runs[[idx_a]], runs[[idx_b]], val_nm = val_nm)
}

.imp_compare_pair <- function(run_a, run_b, val_nm) {
  ha <- run_a$headline
  hb <- run_b$headline
  is_miss <- if (nrow(ha) > 0L) ha$cell_status == "missing" else logical(0)
  n_miss <- sum(is_miss)

  va <- if (n_miss > 0L) as.numeric(ha[[val_nm]][is_miss]) else numeric(0)
  vb <- if (n_miss > 0L) as.numeric(hb[[val_nm]][is_miss]) else numeric(0)

  both_ok <- is.finite(va) & is.finite(vb)
  rel_div <- .imp_rel_divergence(vb, va)
  pos_ok <- both_ok & va > 0 & vb > 0
  abs_log <- abs(log(vb[pos_ok] / va[pos_ok]))

  shifted <- if (n_miss > 0L) {
    .imp_status_changed(
      ha$imputation_status[is_miss],
      hb$imputation_status[is_miss]
    )
  } else {
    logical(0)
  }

  tibble::tibble(
    policy_a = run_a$policy,
    policy_b = run_b$policy,
    n_overlap = as.integer(sum(both_ok)),
    n_only_a_na = as.integer(sum(is.na(va) & is.finite(vb))),
    n_only_b_na = as.integer(sum(is.finite(va) & is.na(vb))),
    med_rel_divergence = .imp_safe_median(rel_div),
    max_rel_divergence = .imp_safe_max(rel_div),
    med_abs_log_diff = .imp_safe_median(abs_log),
    n_status_shifts = as.integer(sum(shifted)),
    status_shift_rate = if (n_miss > 0L) mean(shifted) else NA_real_
  )
}

.imp_build_flag_shifts <- function(runs) {
  rows <- purrr::map(runs, .imp_policy_shift_counts)
  dplyr::bind_rows(rows) |> tibble::as_tibble()
}

.imp_policy_shift_counts <- function(run) {
  hl <- run$headline
  n <- nrow(hl)
  if (n == 0L) {
    return(tibble::tibble(
      policy = character(0),
      strategy = character(0),
      beyond_cap = character(0),
      imputation_status = character(0),
      method_imputed = character(0),
      n_cells = integer(0),
      share = numeric(0)
    ))
  }
  work <- tibble::tibble(
    imputation_status = as.character(hl$imputation_status),
    method_imputed = as.character(hl$method_imputed)
  ) |>
    dplyr::arrange(.data$imputation_status, .data$method_imputed)
  grp_id <- data.table::rleidv(
    work,
    cols = c("imputation_status", "method_imputed")
  )
  first_rows <- !duplicated(grp_id)
  counts <- as.integer(tabulate(grp_id))

  tibble::tibble(
    policy = rep(run$policy, sum(first_rows)),
    strategy = rep(run$strategy, sum(first_rows)),
    beyond_cap = rep(run$beyond_cap, sum(first_rows)),
    imputation_status = work$imputation_status[first_rows],
    method_imputed = work$method_imputed[first_rows],
    n_cells = counts,
    share = counts / n
  )
}
