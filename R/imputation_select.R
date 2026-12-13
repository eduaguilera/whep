#' Dispatch multiple imputation candidates across a WHEP panel
#'
#' @description
#' Runs Step 0 cell classification ([classify_panel_cells()]) on a native
#' `(polity_code, year)` panel and dispatches one or more registered imputation
#' methods across every series segment without crossing polity or structural
#' break boundaries. Supports [impute_whep_panel()] methods (`"ssm_proxy"`,
#' `"ssm_peer"`, `"ssm_local"`, `"interp_log"`, `"interp_linear"`,
#' `"carry_last"`), [fill_donor_share()] (`"donor_share"`), [fill_linear()]
#' (`"linear"`), [fill_proxy_growth()] (`"proxy_growth"`), base-R
#' `"monotone_cubic"` (Hyman monotone cubic spline) and `"kalman_llt"` (local
#' linear trend Kalman smoother on logs), and the explicit `"leave_open"`
#' non-imputation baseline.
#'
#' Observed values, published zeros, structural zeros (`0`), and not-applicable
#' cells (`NA`) are never modified by any candidate (Policy 8). Uncertainty
#' columns (`imputation_status`, `value_sd_log`, `value_lower`, `value_upper`)
#' are omitted by default (`include_uncertainty = FALSE`).
#'
#' @param data A data frame or tibble containing one row per
#'   `(polity_col, .by, time_col)` cell.
#' @param value_col Numeric value column to impute (unquoted or string).
#' @param polity_col Character polity key column (unquoted or string).
#'   Default: `polity_code`.
#' @param time_col Integer-valued time index column (unquoted or string).
#'   Default: `year`.
#' @param methods Non-empty character vector of candidate methods to run. Each
#'   entry must be one of `"ssm_proxy"`, `"ssm_peer"`, `"ssm_local"`,
#'   `"kalman_llt"`, `"proxy_growth"`, `"donor_share"`, `"monotone_cubic"`,
#'   `"interp_log"`, `"linear"`, `"interp_linear"`, `"carry_last"`,
#'   `"leave_open"`, or `"temporal_disagg"` (requires optional package
#'   `tempdisagg`). Default: `c("ssm_local", "linear", "leave_open")`.
#' @param include_uncertainty Logical scalar; if `FALSE` (default), returns
#'   lean provenance columns without uncertainty metadata. If `TRUE`, appends
#'   `imputation_status`, `value_sd_log`, `value_lower`, and `value_upper`.
#' @param options Named list of dispatcher options. Recognised entries:
#'   - `.by`: Optional character vector of extra series-identifying columns
#'     beyond `polity_col` (for example `c("item_prod_code", "element")`).
#'   - `item_col`: Optional character column name identifying the commodity or
#'     item (also forwarded to [fill_donor_share()] and added to the series
#'     key).
#'   - `flag_col`: Optional character column name of observation flags.
#'   - `obs_sd_col`: Optional numeric column name of explicit log-scale
#'     observation SDs.
#'   - `reliability`: Optional flag-reliability table with columns `flag` and
#'     `obs_sd_log` (defaults to [read_flag_reliability()]).
#'   - `structural_zeros`: Optional key data frame for
#'     [classify_panel_cells()], or a registry tibble returned by
#'     [read_structural_zeros()] (automatically matched on `polity_code`,
#'     `item_code_type`/`item_code`, `element`, and `[start_year, end_year]`).
#'   - `not_applicable`: Optional key data frame forwarded to
#'     [classify_panel_cells()].
#'   - `breaks`: Optional key data frame of structural break years forwarded to
#'     [classify_panel_cells()].
#'   - `carry_forward_min`: Integer >= 2 forwarded to [classify_panel_cells()].
#'     Default: `3L`.
#'   - `proxy_col`: Character column name of a proxy series (required for
#'     `"ssm_proxy"` and `"proxy_growth"`).
#'   - `peer_by`: Character vector of peer grouping columns (required for
#'     `"ssm_peer"`, optional fallback for `"ssm_proxy"`).
#'   - `donor_method`: Pooling rule for `"donor_share"`: `"ratio_of_sums"`
#'     (default), `"median"`, or `"inverse_variance"`.
#'   - `donor_options`: Named list of extra options forwarded to
#'     [fill_donor_share()].
#'   - `panel_options`: Named list of extra options forwarded to
#'     [impute_whep_panel()].
#'   - `linear_options`: Named list of extra options forwarded to
#'     [fill_linear()] (`interpolate`, `log_space`, `fill_forward`,
#'     `fill_backward`, `value_smooth_window`).
#'   - `proxy_options`: Named list of extra options forwarded to
#'     [fill_proxy_growth()] (`max_gap`, `max_gap_linear`,
#'     `value_smooth_window`, `proxy_smooth_window`).
#'   - `level`: Nominal coverage in `(0, 1)` when `include_uncertainty = TRUE`.
#'     Default: `0.90`.
#'
#' @return A tidy long tibble sorted by `c("candidate", polity_col, .by,
#'   time_col)` with one row per `(cell, candidate)`, preserving all input
#'   columns (with `value_col` updated on missing/structural-zero cells), plus
#'   `candidate`, `method_imputed`, `cell_status`, `gap_position`, `distance`,
#'   `gap_length`, `segment_id`, and `weak_obs`. When
#'   `include_uncertainty = TRUE`, also appends `imputation_status`,
#'   `value_sd_log`, `value_lower`, and `value_upper`.
#'
#' @export
#'
#' @examples
#' panel <- tibble::tibble(
#'   polity_code = rep("ESP-1800-2025", 7L),
#'   year = 2014:2020,
#'   value = c(100, 110, NA_real_, NA_real_, 146, 161, NA_real_)
#' )
#' impute_series(
#'   panel,
#'   value,
#'   methods = c("ssm_local", "linear", "leave_open")
#' )
impute_series <- function(
  data,
  value_col,
  polity_col = polity_code,
  time_col = year,
  methods = c("ssm_local", "linear", "leave_open"),
  include_uncertainty = FALSE,
  options = list()
) {
  val_nm <- .sel_resolve_col(rlang::enquo(value_col), "value_col")
  pol_nm <- .sel_resolve_col(rlang::enquo(polity_col), "polity_col")
  time_nm <- .sel_resolve_col(rlang::enquo(time_col), "time_col")
  .sel_check_bool(include_uncertainty, "include_uncertainty")

  methods <- .sel_validate_imp_methods(methods)
  opt <- .sel_parse_imp_opts(options, data, methods)
  series_by <- unique(c(pol_nm, opt$item_col, opt$.by))

  .sel_validate_imp_data(data, val_nm, pol_nm, time_nm, series_by, opt)

  if (nrow(data) == 0L) {
    return(.sel_empty_imp_output(data, include_uncertainty, series_by))
  }

  step0 <- .sel_run_step0(data, val_nm, pol_nm, time_nm, series_by, opt)
  runs <- purrr::map(
    methods,
    .sel_dispatch_one,
    step0 = step0,
    val_nm = val_nm,
    pol_nm = pol_nm,
    time_nm = time_nm,
    series_by = series_by,
    include_uncertainty = include_uncertainty,
    opt = opt
  )

  out <- dplyr::bind_rows(runs) |>
    dplyr::arrange(dplyr::across(dplyr::all_of(c(
      "candidate",
      series_by,
      time_nm
    )))) |>
    tibble::as_tibble()
  attr(out, "whep_series_by") <- setdiff(series_by, pol_nm)
  out
}

#' Select a per-cell headline series from multi-candidate imputations
#'
#' @description
#' Reduces the long candidate output of [impute_series()] to one headline row
#' per `(polity_col, .by, time_col)` cell using either a hard decision tree
#' (`strategy = "tree"`, default) or opt-in weighted model stacking
#' (`strategy = "stacking"` via inverse-MSE weights, Akaike weights from AIC,
#' explicit weights, or inverse-variance weights). Observed values, published
#' zeros, structural zeros (`0`), and not-applicable cells (`NA`) are always
#' preserved unmodified and never blended. Records `method_imputed`,
#' `selected_candidate`, `selection_strategy`, and `headline_node` provenance
#' on every row, keeping uncertainty columns opt-in
#' (`include_uncertainty = FALSE` by default).
#'
#' @param candidates A long candidate data frame (typically returned by
#'   [impute_series()]) containing cell keys, `value_col`, `candidate`,
#'   `cell_status`, `gap_position`, `distance`, and `gap_length`.
#' @param value_col Numeric value column (unquoted or string).
#' @param polity_col Character polity key column (unquoted or string).
#'   Default: `polity_code`.
#' @param time_col Integer-valued time index column (unquoted or string).
#'   Default: `year`.
#' @param strategy Character scalar selecting the combination rule. One of
#'   `"tree"` (default, auditable hard decision tree) or `"stacking"` (opt-in
#'   inverse-MSE / AIC / inverse-variance weighted combination).
#' @param include_uncertainty Logical scalar; if `FALSE` (default), omits
#'   uncertainty metadata columns. If `TRUE`, appends `imputation_status`,
#'   `value_sd_log`, `value_lower`, and `value_upper` (under `"stacking"`,
#'   total log-scale SD combines within-method variance and between-candidate
#'   structural spread).
#' @param options Named list of selection options. Recognised entries:
#'   - `.by`: Optional character vector of extra cell-identifying columns
#'     beyond `polity_col`. When `NULL`, inherits `attr(candidates,
#'     "whep_series_by")` if present.
#'   - `rules`: Optional decision-tree rule data frame overriding the default
#'     tree for `strategy = "tree"`, with columns `node_id`, `gap_position`,
#'     `max_gap_length`, `min_distance`, `max_distance`, and `priority_methods`
#'     (semicolon-separated ordered candidate IDs).
#'   - `scores`: Optional performance table for `strategy = "stacking"` (with
#'     column `candidate`, optional `gap_position`, and one or more of `weight`,
#'     `mse`, or `aic`), or a `"whep_panel_benchmark"` object returned by
#'     [benchmark_panel_model()].
#'   - `score_metric`: Metric selector when `scores` provides multiple columns:
#'     `"auto"` (default: `weight`, then `mse`, then `aic`), `"mse"`, `"aic"`,
#'     or `"weight"`.
#'   - `stacking_scale`: Combination scale for `strategy = "stacking"`:
#'     `"log"` (default for strictly positive estimates) or `"linear"`.
#'   - `short_gap_max`: Positive integer separating short and long interior
#'     gaps in the default decision tree. Default: `5L`.
#'   - `max_horizon`: Non-negative numeric extrapolation horizon cap in years
#'     beyond which `"leave_open"` is preferred when present. Default: `Inf`.
#'   - `exclude_candidates`: Character vector of candidates excluded from
#'     numeric stacking. Default: `"leave_open"`.
#'   - `level`: Nominal coverage in `(0, 1)` when `include_uncertainty = TRUE`.
#'     Default: `0.90`.
#'
#' @return An ungrouped tibble sorted by `c(polity_col, .by, time_col)` with
#'   one row per cell, `value_col` holding the headline estimate, and
#'   provenance columns `method_imputed`, `selected_candidate`,
#'   `selection_strategy`, `headline_node`, `cell_status`, `gap_position`,
#'   `distance`, and `gap_length`. When `include_uncertainty = TRUE`, also
#'   appends `imputation_status`, `value_sd_log`, `value_lower`, and
#'   `value_upper`.
#'
#' @export
#'
#' @examples
#' panel <- tibble::tibble(
#'   polity_code = rep("ESP-1800-2025", 7L),
#'   year = 2014:2020,
#'   value = c(100, 110, NA_real_, NA_real_, 146, 161, NA_real_)
#' )
#' cands <- impute_series(
#'   panel,
#'   value,
#'   methods = c("ssm_local", "linear", "leave_open")
#' )
#' select_headline(cands, value, strategy = "tree")
select_headline <- function(
  candidates,
  value_col,
  polity_col = polity_code,
  time_col = year,
  strategy = c("tree", "stacking"),
  include_uncertainty = FALSE,
  options = list()
) {
  strategy <- rlang::arg_match(strategy)
  val_nm <- .sel_resolve_col(rlang::enquo(value_col), "value_col")
  pol_nm <- .sel_resolve_col(rlang::enquo(polity_col), "polity_col")
  time_nm <- .sel_resolve_col(rlang::enquo(time_col), "time_col")
  .sel_check_bool(include_uncertainty, "include_uncertainty")

  opt <- .sel_parse_hl_opts(options, candidates)
  series_by <- unique(c(pol_nm, opt$.by))
  cell_keys <- c(series_by, time_nm)

  .sel_validate_hl_input(candidates, val_nm, pol_nm, time_nm, series_by)

  if (nrow(candidates) == 0L) {
    return(.sel_empty_hl_output(candidates, include_uncertainty))
  }

  work <- dplyr::arrange(
    .sel_as_tibble(candidates),
    dplyr::across(dplyr::all_of(c(cell_keys, "candidate")))
  )
  grp_id <- data.table::rleidv(work, cols = cell_keys)
  first_rows <- !duplicated(grp_id)
  idx_list <- unname(split(seq_len(nrow(work)), grp_id))

  rules <- if (is.null(opt$rules)) {
    .sel_default_tree_rules(opt$short_gap_max, opt$max_horizon)
  } else {
    opt$rules
  }
  scores_tbl <- .sel_normalize_scores(opt$scores, opt$score_metric)

  has_sd <- rlang::has_name(work, "value_sd_log")
  has_imp_st <- rlang::has_name(work, "imputation_status")
  has_meth <- rlang::has_name(work, "method_imputed")

  val_vec <- as.numeric(work[[val_nm]])
  cand_vec <- as.character(work$candidate)
  st_vec <- as.character(work$cell_status)
  gp_vec <- as.character(work$gap_position)
  dist_vec <- as.integer(work$distance)
  glen_vec <- as.integer(work$gap_length)
  sd_vec <- if (has_sd) {
    as.numeric(work$value_sd_log)
  } else {
    rep(NA_real_, nrow(work))
  }
  ist_vec <- if (has_imp_st) {
    as.character(work$imputation_status)
  } else {
    rep(NA_character_, nrow(work))
  }
  meth_vec <- if (has_meth) {
    as.character(work$method_imputed)
  } else {
    cand_vec
  }

  picked <- purrr::map(
    idx_list,
    function(idx) {
      if (identical(strategy, "tree")) {
        .sel_pick_cell_tree(
          idx = idx,
          val_vec = val_vec,
          cand_vec = cand_vec,
          st_vec = st_vec,
          gp_vec = gp_vec,
          dist_vec = dist_vec,
          glen_vec = glen_vec,
          sd_vec = sd_vec,
          ist_vec = ist_vec,
          meth_vec = meth_vec,
          rules = rules
        )
      } else {
        .sel_pick_cell_stack(
          idx = idx,
          val_vec = val_vec,
          cand_vec = cand_vec,
          st_vec = st_vec,
          gp_vec = gp_vec,
          dist_vec = dist_vec,
          sd_vec = sd_vec,
          ist_vec = ist_vec,
          scores_tbl = scores_tbl,
          opt = opt
        )
      }
    }
  )

  drop_cols <- intersect(
    c(
      "candidate",
      "method_imputed",
      "imputation_status",
      "value_sd_log",
      "value_lower",
      "value_upper"
    ),
    names(work)
  )
  keep_cols <- setdiff(names(work), drop_cols)
  out <- work[first_rows, keep_cols, drop = FALSE]

  val_out <- purrr::map_dbl(picked, "value")
  sd_out <- purrr::map_dbl(picked, "sd_log")
  ist_out <- purrr::map_chr(picked, "imputation_status")

  out[[val_nm]] <- val_out
  out[["method_imputed"]] <- purrr::map_chr(picked, "method_imputed")
  out[["selected_candidate"]] <- purrr::map_chr(picked, "selected_candidate")
  out[["selection_strategy"]] <- rep(strategy, nrow(out))
  out[["headline_node"]] <- purrr::map_chr(picked, "headline_node")

  if (include_uncertainty) {
    out <- .sel_attach_ci(out, val_out, sd_out, ist_out, opt$level)
  }

  tibble::as_tibble(out)
}

# Shared input helpers ---------------------------------------------------------

.sel_valid_methods <- function() {
  c(
    "ssm_proxy",
    "ssm_peer",
    "ssm_local",
    "kalman_llt",
    "proxy_growth",
    "donor_share",
    "monotone_cubic",
    "interp_log",
    "linear",
    "interp_linear",
    "carry_last",
    "leave_open",
    "temporal_disagg"
  )
}

.sel_resolve_col <- function(quo, arg_name) {
  if (rlang::quo_is_missing(quo) || rlang::quo_is_null(quo)) {
    cli::cli_abort("{.arg {arg_name}} must be a column name.")
  }
  rlang::as_name(quo)
}

.sel_as_tibble <- function(x) {
  if (data.table::is.data.table(x)) {
    return(tibble::as_tibble(as.data.frame(x)))
  }
  tibble::as_tibble(x)
}

.sel_check_bool <- function(x, arg_name) {
  if (!rlang::is_bool(x)) {
    cli::cli_abort("{.arg {arg_name}} must be a single `TRUE` or `FALSE`.")
  }
  invisible(TRUE)
}

.sel_check_prob <- function(x, arg_name) {
  if (!is.numeric(x) || length(x) != 1L || !is.finite(x) || x <= 0 || x >= 1) {
    cli::cli_abort("{.arg {arg_name}} must be a finite scalar in (0, 1).")
  }
  invisible(TRUE)
}

.sel_check_named_list <- function(options, valid_names, arg_label = "options") {
  if (!is.list(options)) {
    cli::cli_abort("{.arg {arg_label}} must be a named list.")
  }
  if (length(options) == 0L) {
    return(invisible(TRUE))
  }
  nms <- names(options)
  if (is.null(nms) || any(!nzchar(nms))) {
    cli::cli_abort("All entries in {.arg {arg_label}} must be named.")
  }
  unknown <- setdiff(nms, valid_names)
  if (length(unknown) > 0L) {
    cli::cli_abort(
      "Unknown {.arg {arg_label}} entr{?y/ies}: {.field {unknown}}."
    )
  }
  invisible(TRUE)
}

.sel_composite_key <- function(df, cols) {
  if (length(cols) == 0L) {
    return(rep("__all__", nrow(df)))
  }
  if (length(cols) == 1L) {
    return(as.character(df[[cols]]))
  }
  parts <- purrr::map(cols, function(nm) as.character(df[[nm]]))
  do.call(paste, c(parts, list(sep = "\x1f")))
}

# impute_series() option parsing & validation ----------------------------------

.sel_validate_imp_methods <- function(methods) {
  if (
    !rlang::is_character(methods) || length(methods) == 0L || anyNA(methods)
  ) {
    cli::cli_abort("{.arg methods} must be a non-empty character vector.")
  }
  matched <- unique(rlang::arg_match(
    methods,
    .sel_valid_methods(),
    multiple = TRUE
  ))
  if (
    "temporal_disagg" %in%
      matched &&
      !requireNamespace("tempdisagg", quietly = TRUE)
  ) {
    cli::cli_abort(
      c(
        paste0(
          "Method {.val temporal_disagg} requires the optional ",
          "package {.pkg tempdisagg}."
        ),
        "i" = paste0(
          "Install {.pkg tempdisagg} or remove {.val temporal_disagg} ",
          "from {.arg methods}."
        )
      ),
      class = "whep_missing_optional_pkg"
    )
  }
  matched
}

.sel_parse_imp_opts <- function(options, data, methods) {
  defaults <- list(
    .by = NULL,
    item_col = NULL,
    flag_col = NULL,
    obs_sd_col = NULL,
    reliability = NULL,
    structural_zeros = NULL,
    not_applicable = NULL,
    breaks = NULL,
    carry_forward_min = 3L,
    proxy_col = NULL,
    peer_by = NULL,
    donor_method = "ratio_of_sums",
    donor_options = list(),
    panel_options = list(),
    linear_options = list(),
    proxy_options = list(),
    level = 0.90
  )
  .sel_check_named_list(options, names(defaults))
  if (length(options) > 0L) {
    defaults <- utils::modifyList(defaults, options, keep.null = TRUE)
  }

  defaults$donor_method <- rlang::arg_match0(
    defaults$donor_method,
    c("ratio_of_sums", "median", "inverse_variance"),
    arg_nm = "options$donor_method"
  )
  .sel_check_prob(defaults$level, "options$level")
  cf_min <- defaults$carry_forward_min
  if (
    !is.numeric(cf_min) ||
      length(cf_min) != 1L ||
      !is.finite(cf_min) ||
      cf_min < 2 ||
      cf_min != floor(cf_min)
  ) {
    cli::cli_abort(
      "{.arg options$carry_forward_min} must be a single integer >= 2."
    )
  }
  defaults$carry_forward_min <- as.integer(cf_min)

  if (!is.list(defaults$donor_options)) {
    cli::cli_abort("{.arg options$donor_options} must be a named list.")
  }
  if (!is.list(defaults$panel_options)) {
    cli::cli_abort("{.arg options$panel_options} must be a named list.")
  }
  if (!is.list(defaults$linear_options)) {
    cli::cli_abort("{.arg options$linear_options} must be a named list.")
  }
  if (!is.list(defaults$proxy_options)) {
    cli::cli_abort("{.arg options$proxy_options} must be a named list.")
  }

  if (any(methods %in% c("ssm_proxy", "proxy_growth"))) {
    if (is.null(defaults$proxy_col) || !rlang::is_string(defaults$proxy_col)) {
      cli::cli_abort(
        paste0(
          "{.arg options$proxy_col} is required for ",
          "{.val ssm_proxy} and {.val proxy_growth}."
        )
      )
    }
  }
  if ("ssm_peer" %in% methods) {
    if (
      is.null(defaults$peer_by) ||
        !rlang::is_character(defaults$peer_by) ||
        length(defaults$peer_by) == 0L ||
        anyNA(defaults$peer_by)
    ) {
      cli::cli_abort(
        "{.arg options$peer_by} is required for {.val ssm_peer}."
      )
    }
  }
  defaults
}

.sel_validate_imp_data <- function(
  data,
  val_nm,
  pol_nm,
  time_nm,
  series_by,
  opt
) {
  if (!is.data.frame(data)) {
    cli::cli_abort("{.arg data} must be a data frame or tibble.")
  }
  if (!is.null(opt$.by)) {
    if (
      !rlang::is_character(opt$.by) || any(is.na(opt$.by) | !nzchar(opt$.by))
    ) {
      cli::cli_abort("{.arg options$.by} must be `NULL` or a character vector.")
    }
  }
  req <- unique(c(
    val_nm,
    pol_nm,
    time_nm,
    series_by,
    opt$flag_col,
    opt$obs_sd_col,
    opt$proxy_col,
    opt$peer_by
  ))
  miss <- setdiff(req, names(data))
  if (length(miss) > 0L) {
    cli::cli_abort("Column{?s} {.field {miss}} not found in {.arg data}.")
  }
  if (nrow(data) == 0L) {
    return(invisible(TRUE))
  }

  val_vec <- data[[val_nm]]
  if (!is.numeric(val_vec) && !all(is.na(val_vec))) {
    cli::cli_abort("Column {.field {val_nm}} must be numeric.")
  }
  if (any(is.infinite(val_vec) | is.nan(val_vec))) {
    cli::cli_abort("Column {.field {val_nm}} must not contain Inf or NaN.")
  }
  pol_vec <- data[[pol_nm]]
  if (!is.character(pol_vec)) {
    cli::cli_abort("Column {.field {pol_nm}} must be character.")
  }
  t_vec <- data[[time_nm]]
  if (
    !is.numeric(t_vec) || any(!is.finite(t_vec)) || any(t_vec != floor(t_vec))
  ) {
    cli::cli_abort(
      "Column {.field {time_nm}} must be finite integer-valued numeric."
    )
  }

  key_cols <- c(series_by, time_nm)
  if (anyDuplicated(.sel_composite_key(data, key_cols)) > 0L) {
    cli::cli_abort("Duplicate {.field {key_cols}} keys found in {.arg data}.")
  }
  invisible(TRUE)
}

.sel_empty_imp_output <- function(data, include_uncertainty, series_by) {
  out <- .sel_as_tibble(data)
  out[["candidate"]] <- character(0)
  out[["method_imputed"]] <- character(0)
  out[["cell_status"]] <- character(0)
  out[["gap_position"]] <- character(0)
  out[["distance"]] <- integer(0)
  out[["gap_length"]] <- integer(0)
  out[["segment_id"]] <- integer(0)
  out[["weak_obs"]] <- logical(0)
  if (include_uncertainty) {
    out[["imputation_status"]] <- character(0)
    out[["value_sd_log"]] <- numeric(0)
    out[["value_lower"]] <- numeric(0)
    out[["value_upper"]] <- numeric(0)
  }
  attr(out, "whep_series_by") <- series_by[-1L]
  out
}

# Step 0 classification & structural-zero registry matching --------------------

.sel_is_sz_registry <- function(tbl) {
  is.data.frame(tbl) &&
    all(
      c(
        "polity_code",
        "item_code_type",
        "item_code",
        "start_year",
        "end_year",
        "decision"
      ) %in%
        names(tbl)
    )
}

.sel_expand_sz_rules <- function(
  df,
  val_nm,
  pol_nm,
  time_nm,
  series_by,
  sz_reg
) {
  n <- nrow(df)
  is_sz <- rep(FALSE, n)
  is_na <- rep(FALSE, n)

  pol_vec <- as.character(df[[pol_nm]])
  yr_vec <- as.integer(df[[time_nm]])
  has_elem <- rlang::has_name(df, "element")
  elem_vec <- if (has_elem) as.character(df[["element"]]) else rep(val_nm, n)

  for (r in seq_len(nrow(sz_reg))) {
    ic_type <- as.character(sz_reg$item_code_type[[r]])
    if (!rlang::has_name(df, ic_type)) {
      next
    }
    ic_val <- as.character(sz_reg$item_code[[r]])
    pol_rule <- as.character(sz_reg$polity_code[[r]])
    elem_rule <- if (rlang::has_name(sz_reg, "element")) {
      as.character(sz_reg$element[[r]])
    } else {
      "*"
    }
    y0 <- as.integer(sz_reg$start_year[[r]])
    y1 <- as.integer(sz_reg$end_year[[r]])

    hit <- as.character(df[[ic_type]]) == ic_val &
      yr_vec >= y0 &
      yr_vec <= y1
    if (!identical(pol_rule, "*")) {
      hit <- hit & (pol_vec == pol_rule)
    }
    if (!is.na(elem_rule) && !identical(elem_rule, "*")) {
      hit <- hit & (elem_vec == elem_rule)
    }
    hit[is.na(hit)] <- FALSE
    if (!any(hit)) {
      next
    }
    dec <- as.character(sz_reg$decision[[r]])
    if (identical(dec, "not_applicable")) {
      is_na <- is_na | hit
    } else if (identical(dec, "structural_zero")) {
      is_sz <- is_sz | hit
    }
  }

  key_cols <- c(series_by, time_nm)
  sz_keys <- if (any(is_sz)) df[is_sz, key_cols, drop = FALSE] else NULL
  na_keys <- if (any(is_na)) df[is_na, key_cols, drop = FALSE] else NULL
  list(structural_zeros = sz_keys, not_applicable = na_keys)
}

.sel_merge_key_tbls <- function(tbl_a, tbl_b, df, key_cols) {
  if (is.null(tbl_a)) {
    return(tbl_b)
  }
  if (is.null(tbl_b)) {
    return(tbl_a)
  }
  hit_a <- .sel_match_key_rows(df, tbl_a)
  hit_b <- .sel_match_key_rows(df, tbl_b)
  hit <- hit_a | hit_b
  if (!any(hit)) {
    return(NULL)
  }
  df[hit, key_cols, drop = FALSE]
}

.sel_match_key_rows <- function(df, key_tbl) {
  if (is.null(key_tbl) || nrow(key_tbl) == 0L || nrow(df) == 0L) {
    return(rep(FALSE, nrow(df)))
  }
  cols <- names(key_tbl)
  miss <- setdiff(cols, names(df))
  if (length(miss) > 0L) {
    cli::cli_abort("Key column{?s} {.field {miss}} not found in {.arg data}.")
  }
  k_df <- .sel_composite_key(df, cols)
  k_tbl <- unique(.sel_composite_key(key_tbl, cols))
  k_df %in% k_tbl
}

.sel_run_step0 <- function(data, val_nm, pol_nm, time_nm, series_by, opt) {
  sort_cols <- c(series_by, time_nm)
  df <- dplyr::arrange(
    .sel_as_tibble(data),
    dplyr::across(dplyr::all_of(sort_cols))
  )
  orig_cols <- names(df)
  raw_val <- as.numeric(df[[val_nm]])

  sz_keys <- opt$structural_zeros
  na_keys <- opt$not_applicable
  if (.sel_is_sz_registry(sz_keys)) {
    expanded <- .sel_expand_sz_rules(
      df,
      val_nm,
      pol_nm,
      time_nm,
      series_by,
      sz_keys
    )
    sz_keys <- expanded$structural_zeros
    na_keys <- .sel_merge_key_tbls(
      na_keys,
      expanded$not_applicable,
      df,
      sort_cols
    )
  }

  cls_opts <- list(
    flag_col = opt$flag_col,
    structural_zeros = sz_keys,
    not_applicable = na_keys,
    breaks = opt$breaks,
    carry_forward_min = opt$carry_forward_min
  )
  classified <- classify_panel_cells(
    data = df,
    value_col = !!rlang::sym(val_nm),
    time_col = !!rlang::sym(time_nm),
    .by = series_by,
    options = cls_opts
  )

  list(
    base = df,
    orig_cols = orig_cols,
    raw_val = raw_val,
    val_step0 = as.numeric(classified[[val_nm]]),
    cell_status = as.character(classified$status),
    weak_obs = as.logical(classified$weak_obs),
    segment_id = as.integer(classified$segment_id),
    gap_position = as.character(classified$gap_position),
    distance = as.integer(classified$distance),
    gap_length = as.integer(classified$gap_length),
    n = nrow(df)
  )
}

# Candidate method dispatchers -------------------------------------------------

.sel_dispatch_one <- function(
  method,
  step0,
  val_nm,
  pol_nm,
  time_nm,
  series_by,
  include_uncertainty,
  opt
) {
  panel_methods <- c(
    "ssm_proxy",
    "ssm_peer",
    "ssm_local",
    "interp_log",
    "interp_linear",
    "carry_last"
  )
  res <- if (method %in% panel_methods) {
    .sel_run_panel_method(method, step0, val_nm, time_nm, series_by, opt)
  } else if (identical(method, "donor_share")) {
    .sel_run_donor_method(step0, val_nm, pol_nm, time_nm, opt)
  } else if (identical(method, "linear")) {
    .sel_run_linear_method(step0, val_nm, time_nm, series_by, opt)
  } else if (identical(method, "proxy_growth")) {
    .sel_run_proxy_method(step0, val_nm, time_nm, series_by, opt)
  } else if (identical(method, "monotone_cubic")) {
    .sel_run_cubic_method(step0, time_nm, series_by)
  } else if (identical(method, "kalman_llt")) {
    .sel_run_kalman_method(step0, time_nm, series_by)
  } else {
    .sel_run_leave_open(step0)
  }

  .sel_finalize_candidate(
    step0 = step0,
    val_nm = val_nm,
    method = method,
    cand_res = res,
    include_uncertainty = include_uncertainty,
    level = opt$level
  )
}

.sel_run_panel_method <- function(
  method,
  step0,
  val_nm,
  time_nm,
  series_by,
  opt
) {
  work <- step0$base
  work[[val_nm]] <- step0$val_step0
  work[[".whep_row_id"]] <- seq_len(step0$n)
  work[[".whep_seg_id"]] <- step0$segment_id
  work[[".whep_weak_obs"]] <- step0$weak_obs
  work[[".whep_cell_st"]] <- step0$cell_status

  rel <- if (is.null(opt$reliability)) {
    read_flag_reliability()
  } else {
    opt$reliability
  }
  pm_opts <- list(
    flag_col = opt$flag_col,
    obs_sd_col = opt$obs_sd_col,
    reliability = rel,
    segment_col = ".whep_seg_id",
    weak_obs_col = ".whep_weak_obs",
    status_col = ".whep_cell_st",
    denoise_observed = FALSE,
    level = opt$level
  )
  if (identical(method, "ssm_peer")) {
    pm_opts$peer_by <- opt$peer_by
  }
  if (identical(method, "ssm_proxy")) {
    pm_opts$proxy_col <- opt$proxy_col
    if (!is.null(opt$peer_by)) {
      pm_opts$peer_by <- opt$peer_by
    }
  }
  if (length(opt$panel_options) > 0L) {
    pm_opts <- utils::modifyList(pm_opts, opt$panel_options, keep.null = TRUE)
  }

  filled <- impute_whep_panel(
    data = work,
    value_col = !!rlang::sym(val_nm),
    time_col = !!rlang::sym(time_nm),
    .by = series_by,
    method = method,
    options = pm_opts
  )
  idx <- match(seq_len(step0$n), filled[[".whep_row_id"]])
  list(
    value = as.numeric(filled[[val_nm]][idx]),
    sd_log = as.numeric(filled[["sd_log"]][idx]),
    status_hint = as.character(filled[["status"]][idx])
  )
}

.sel_run_donor_method <- function(step0, val_nm, pol_nm, time_nm, opt) {
  work <- step0$base
  work[[val_nm]] <- step0$val_step0
  work[[".whep_row_id"]] <- seq_len(step0$n)
  work[[".whep_weak_obs"]] <- step0$weak_obs
  work[[".whep_cell_st"]] <- step0$cell_status

  rel <- if (is.null(opt$reliability)) {
    read_flag_reliability()
  } else {
    opt$reliability
  }
  extra_by <- setdiff(opt$.by, opt$item_col)
  dnr_opts <- list(
    item_col = opt$item_col,
    .by = if (length(extra_by) == 0L) NULL else extra_by,
    sd_col = opt$obs_sd_col,
    flag_col = opt$flag_col,
    reliability = rel,
    weak_obs_col = ".whep_weak_obs",
    status_col = ".whep_cell_st",
    level = opt$level
  )
  if (length(opt$donor_options) > 0L) {
    dnr_opts <- utils::modifyList(dnr_opts, opt$donor_options, keep.null = TRUE)
  }

  filled <- fill_donor_share(
    data = work,
    value_col = !!rlang::sym(val_nm),
    polity_col = !!rlang::sym(pol_nm),
    time_col = !!rlang::sym(time_nm),
    method = opt$donor_method,
    include_uncertainty = TRUE,
    options = dnr_opts
  )
  idx <- match(seq_len(step0$n), filled[[".whep_row_id"]])
  list(
    value = as.numeric(filled[[val_nm]][idx]),
    sd_log = as.numeric(filled[["value_sd_log"]][idx]),
    status_hint = as.character(filled[["imputation_status"]][idx])
  )
}

.sel_run_linear_method <- function(step0, val_nm, time_nm, series_by, opt) {
  work <- step0$base
  masked <- step0$val_step0
  masked[step0$cell_status %in% c("structural_zero", "not_applicable")] <-
    NA_real_
  work[[val_nm]] <- masked
  work[[".whep_row_id"]] <- seq_len(step0$n)
  work[[".whep_seg_id"]] <- step0$segment_id

  lin_def <- list(
    interpolate = TRUE,
    log_space = FALSE,
    fill_forward = TRUE,
    fill_backward = TRUE,
    value_smooth_window = NULL
  )
  .sel_check_named_list(
    opt$linear_options,
    names(lin_def),
    "options$linear_options"
  )
  if (length(opt$linear_options) > 0L) {
    lin_def <- utils::modifyList(lin_def, opt$linear_options, keep.null = TRUE)
  }

  filled <- fill_linear(
    data = work,
    value_col = !!rlang::sym(val_nm),
    time_col = !!rlang::sym(time_nm),
    interpolate = lin_def$interpolate,
    log_space = lin_def$log_space,
    fill_forward = lin_def$fill_forward,
    fill_backward = lin_def$fill_backward,
    value_smooth_window = lin_def$value_smooth_window,
    .by = c(series_by, ".whep_seg_id")
  )
  idx <- match(seq_len(step0$n), filled[[".whep_row_id"]])
  list(
    value = as.numeric(filled[[val_nm]][idx]),
    sd_log = rep(NA_real_, step0$n),
    status_hint = rep(NA_character_, step0$n)
  )
}

.sel_run_proxy_method <- function(step0, val_nm, time_nm, series_by, opt) {
  masked <- step0$val_step0
  masked[step0$cell_status %in% c("structural_zero", "not_applicable")] <-
    NA_real_
  if (!any(is.finite(masked))) {
    return(list(
      value = rep(NA_real_, step0$n),
      sd_log = rep(NA_real_, step0$n),
      status_hint = rep(NA_character_, step0$n)
    ))
  }

  work <- step0$base
  work[[val_nm]] <- masked
  work[[".whep_row_id"]] <- seq_len(step0$n)
  work[[".whep_seg_id"]] <- step0$segment_id

  prx_def <- list(
    max_gap = Inf,
    max_gap_linear = 3,
    value_smooth_window = NULL,
    proxy_smooth_window = 1
  )
  .sel_check_named_list(
    opt$proxy_options,
    names(prx_def),
    "options$proxy_options"
  )
  if (length(opt$proxy_options) > 0L) {
    prx_def <- utils::modifyList(prx_def, opt$proxy_options, keep.null = TRUE)
  }

  filled <- fill_proxy_growth(
    data = work,
    value_col = !!rlang::sym(val_nm),
    proxy_col = opt$proxy_col,
    time_col = !!rlang::sym(time_nm),
    .by = c(series_by, ".whep_seg_id"),
    max_gap = prx_def$max_gap,
    max_gap_linear = prx_def$max_gap_linear,
    value_smooth_window = prx_def$value_smooth_window,
    proxy_smooth_window = prx_def$proxy_smooth_window,
    verbose = FALSE
  )
  idx <- match(seq_len(step0$n), filled[[".whep_row_id"]])
  list(
    value = as.numeric(filled[[val_nm]][idx]),
    sd_log = rep(NA_real_, step0$n),
    status_hint = rep(NA_character_, step0$n)
  )
}

.sel_run_cubic_method <- function(step0, time_nm, series_by) {
  n <- step0$n
  val_out <- rep(NA_real_, n)
  t_vec <- as.numeric(step0$base[[time_nm]])
  seg_key <- paste(
    .sel_composite_key(step0$base, series_by),
    step0$segment_id,
    sep = "\x1e"
  )
  slices <- split(seq_len(n), seg_key)

  for (idx in slices) {
    st <- step0$cell_status[idx]
    v <- step0$val_step0[idx]
    tt <- t_vec[idx]
    anc <- st %in% c("observed", "published_zero") & is.finite(v)
    if (sum(anc) < 2L) {
      next
    }
    t_anc <- tt[anc]
    v_anc <- v[anc]
    t_min <- min(t_anc)
    t_max <- max(t_anc)
    miss_int <- which(st == "missing" & tt > t_min & tt < t_max)
    if (length(miss_int) == 0L) {
      next
    }
    fn <- stats::splinefun(t_anc, v_anc, method = "hyman")
    val_out[idx[miss_int]] <- fn(tt[miss_int])
  }

  list(
    value = val_out,
    sd_log = rep(NA_real_, n),
    status_hint = rep(NA_character_, n)
  )
}

.sel_run_kalman_method <- function(step0, time_nm, series_by) {
  n <- step0$n
  is_neg <- step0$cell_status == "observed" &
    is.finite(step0$val_step0) &
    step0$val_step0 < 0
  if (any(is_neg)) {
    cli::cli_abort(
      "Negative observed values are invalid for log-scale {.val kalman_llt}."
    )
  }

  val_out <- rep(NA_real_, n)
  sd_out <- rep(NA_real_, n)
  t_vec <- as.integer(step0$base[[time_nm]])
  seg_key <- paste(
    .sel_composite_key(step0$base, series_by),
    step0$segment_id,
    sep = "\x1e"
  )
  slices <- split(seq_len(n), seg_key)

  for (idx in slices) {
    seg_res <- .sel_kalman_one_seg(
      yrs = t_vec[idx],
      vals = step0$val_step0[idx],
      status = step0$cell_status[idx]
    )
    val_out[idx] <- seg_res$value
    sd_out[idx] <- seg_res$sd_log
  }

  list(
    value = val_out,
    sd_log = sd_out,
    status_hint = rep(NA_character_, n)
  )
}

.sel_kalman_one_seg <- function(yrs, vals, status) {
  m <- length(yrs)
  val_out <- rep(NA_real_, m)
  sd_out <- rep(NA_real_, m)

  anc <- which(status == "observed" & is.finite(vals) & vals > 0)
  miss <- which(status == "missing")
  if (length(anc) < 3L || length(miss) == 0L) {
    return(list(value = val_out, sd_log = sd_out))
  }

  log_anc <- log(vals[anc])
  if (stats::sd(log_anc) < 1e-12) {
    val_out[miss] <- vals[anc[[1L]]]
    sd_out[miss] <- 0
    return(list(value = val_out, sd_log = sd_out))
  }

  t0 <- min(yrs[anc])
  t1 <- max(yrs[anc])
  grid_fit <- seq.int(t0, t1)
  y_fit <- rep(NA_real_, length(grid_fit))
  y_fit[match(yrs[anc], grid_fit)] <- log_anc

  fit <- tryCatch(
    suppressWarnings(stats::StructTS(y_fit, type = "trend")),
    error = function(e) NULL
  )
  if (is.null(fit)) {
    return(list(value = val_out, sd_log = sd_out))
  }

  grid_all <- seq.int(min(yrs), max(yrs))
  y_all <- rep(NA_real_, length(grid_all))
  y_all[match(yrs[anc], grid_all)] <- log_anc

  sm <- tryCatch(
    stats::KalmanSmooth(y_all, fit$model0, nit = -1),
    error = function(e) NULL
  )
  if (is.null(sm)) {
    return(list(value = val_out, sd_log = sd_out))
  }

  pos <- match(yrs[miss], grid_all)
  mu <- as.numeric(sm$smooth[pos, 1L])
  eps <- max(as.numeric(fit$coef[["epsilon"]]), 0, na.rm = TRUE)
  var_lvl <- pmax(as.numeric(sm$var[pos, 1L, 1L]), 0)
  ok <- is.finite(mu)
  val_out[miss[ok]] <- exp(mu[ok])
  sd_out[miss[ok]] <- sqrt(var_lvl[ok] + eps)
  list(value = val_out, sd_log = sd_out)
}

.sel_run_leave_open <- function(step0) {
  list(
    value = rep(NA_real_, step0$n),
    sd_log = rep(NA_real_, step0$n),
    status_hint = rep("left_open", step0$n)
  )
}

.sel_finalize_candidate <- function(
  step0,
  val_nm,
  method,
  cand_res,
  include_uncertainty,
  level
) {
  n <- step0$n
  st <- step0$cell_status
  val_out <- step0$val_step0
  sd_out <- rep(NA_real_, n)
  meth_out <- st
  ist_out <- st

  is_obs <- st == "observed"
  is_pz <- st == "published_zero"
  is_sz <- st == "structural_zero"
  is_na <- st == "not_applicable"
  is_miss <- st == "missing"

  # Strictly enforce Policy 8: protected cells never change
  val_out[is_obs] <- step0$raw_val[is_obs]
  val_out[is_pz] <- 0
  val_out[is_sz] <- 0
  val_out[is_na] <- NA_real_

  if (any(is_miss)) {
    cand_v <- cand_res$value[is_miss]
    cand_sd <- cand_res$sd_log[is_miss]
    hint <- cand_res$status_hint[is_miss]

    if (identical(method, "leave_open")) {
      val_out[is_miss] <- NA_real_
      meth_out[is_miss] <- "leave_open"
      ist_out[is_miss] <- "left_open"
    } else {
      val_out[is_miss] <- cand_v
      sd_out[is_miss] <- cand_sd
      filled_ok <- is.finite(cand_v)
      beyond <- !is.na(hint) & hint == "beyond_cap"
      meth_miss <- rep(NA_character_, length(cand_v))
      meth_miss[filled_ok] <- method
      ist_miss <- rep("unfilled", length(cand_v))
      ist_miss[filled_ok] <- "imputed"
      ist_miss[beyond] <- "beyond_cap"
      meth_out[is_miss] <- meth_miss
      ist_out[is_miss] <- ist_miss
    }
  }

  out <- step0$base
  out[[val_nm]] <- val_out
  out[["candidate"]] <- rep(method, n)
  out[["method_imputed"]] <- meth_out
  out[["cell_status"]] <- st
  out[["gap_position"]] <- step0$gap_position
  out[["distance"]] <- step0$distance
  out[["gap_length"]] <- step0$gap_length
  out[["segment_id"]] <- step0$segment_id
  out[["weak_obs"]] <- step0$weak_obs

  if (include_uncertainty) {
    out <- .sel_attach_ci(out, val_out, sd_out, ist_out, level)
  }

  tibble::as_tibble(out)
}

# select_headline() option parsing & validation --------------------------------

.sel_parse_hl_opts <- function(options, candidates) {
  inherited_by <- attr(candidates, "whep_series_by")
  defaults <- list(
    .by = inherited_by,
    rules = NULL,
    scores = NULL,
    score_metric = "auto",
    stacking_scale = "log",
    short_gap_max = 5L,
    max_horizon = Inf,
    exclude_candidates = "leave_open",
    level = 0.90
  )
  .sel_check_named_list(options, names(defaults))
  if (length(options) > 0L) {
    defaults <- utils::modifyList(defaults, options, keep.null = TRUE)
  }

  defaults$score_metric <- rlang::arg_match0(
    defaults$score_metric,
    c("auto", "mse", "aic", "weight"),
    arg_nm = "options$score_metric"
  )
  defaults$stacking_scale <- rlang::arg_match0(
    defaults$stacking_scale,
    c("log", "linear"),
    arg_nm = "options$stacking_scale"
  )
  .sel_check_prob(defaults$level, "options$level")

  sgm <- defaults$short_gap_max
  if (
    !is.numeric(sgm) ||
      length(sgm) != 1L ||
      !is.finite(sgm) ||
      sgm < 1 ||
      sgm != floor(sgm)
  ) {
    cli::cli_abort("{.arg options$short_gap_max} must be an integer >= 1.")
  }
  defaults$short_gap_max <- as.integer(sgm)

  mh <- defaults$max_horizon
  if (!is.numeric(mh) || length(mh) != 1L || is.na(mh) || mh < 0) {
    cli::cli_abort(
      "{.arg options$max_horizon} must be a non-negative number (or `Inf`)."
    )
  }

  if (!is.null(defaults$exclude_candidates)) {
    if (!rlang::is_character(defaults$exclude_candidates)) {
      cli::cli_abort(
        "{.arg options$exclude_candidates} must be `NULL` or character."
      )
    }
  }
  if (!is.null(defaults$rules)) {
    defaults$rules <- .sel_validate_rules(defaults$rules)
  }
  defaults
}

.sel_validate_rules <- function(rules) {
  req <- c(
    "node_id",
    "gap_position",
    "max_gap_length",
    "min_distance",
    "max_distance",
    "priority_methods"
  )
  if (!is.data.frame(rules) || !all(req %in% names(rules))) {
    cli::cli_abort(
      "{.arg options$rules} must be a data frame with columns {.field {req}}."
    )
  }
  if (nrow(rules) == 0L) {
    cli::cli_abort("{.arg options$rules} must contain at least one rule row.")
  }
  tibble::as_tibble(rules)
}

.sel_normalize_scores <- function(scores, score_metric) {
  if (is.null(scores)) {
    return(NULL)
  }
  if (inherits(scores, "whep_panel_benchmark")) {
    ce <- scores$cell_errors
    if (!is.data.frame(ce) || nrow(ce) == 0L) {
      return(NULL)
    }
    grp_key <- paste(ce$method, ce$gap_position, sep = "\x1f")
    slices <- split(seq_len(nrow(ce)), grp_key)
    rows <- purrr::map(
      slices,
      function(idx) {
        err <- as.numeric(ce$abs_log_err[idx])
        err <- err[is.finite(err)]
        mse_val <- if (length(err) == 0L) NA_real_ else mean(err^2)
        tibble::tibble(
          candidate = as.character(ce$method[idx[[1L]]]),
          gap_position = as.character(ce$gap_position[idx[[1L]]]),
          mse = pmax(mse_val, 1e-12)
        )
      }
    )
    tbl <- dplyr::bind_rows(rows)
    return(list(tbl = tbl, metric = "mse", has_gp = TRUE))
  }

  if (!is.data.frame(scores) || !rlang::has_name(scores, "candidate")) {
    cli::cli_abort(
      paste0(
        "{.arg options$scores} must be a data frame with ",
        "{.field candidate} or a {.cls whep_panel_benchmark}."
      )
    )
  }

  avail <- intersect(c("weight", "mse", "aic"), names(scores))
  if (length(avail) == 0L) {
    cli::cli_abort(
      paste0(
        "{.arg options$scores} must contain at least one of ",
        "{.field weight}, {.field mse}, or {.field aic}."
      )
    )
  }
  metric <- if (identical(score_metric, "auto")) {
    avail[[1L]]
  } else if (score_metric %in% avail) {
    score_metric
  } else {
    cli::cli_abort(
      "Metric {.val {score_metric}} not found in {.arg options$scores}."
    )
  }

  vals <- as.numeric(scores[[metric]])
  if (metric %in% c("weight", "mse") && any(is.finite(vals) & vals <= 0)) {
    cli::cli_abort(
      "Finite values in {.field {metric}} of {.arg options$scores} must be > 0."
    )
  }
  has_gp <- rlang::has_name(scores, "gap_position")
  list(tbl = tibble::as_tibble(scores), metric = metric, has_gp = has_gp)
}

.sel_validate_hl_input <- function(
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
  if (nrow(candidates) > 0L) {
    dup_cols <- c(series_by, time_nm, "candidate")
    if (anyDuplicated(.sel_composite_key(candidates, dup_cols)) > 0L) {
      cli::cli_abort(
        "Duplicate {.field {dup_cols}} rows found in {.arg candidates}."
      )
    }
  }
  invisible(TRUE)
}

.sel_empty_hl_output <- function(candidates, include_uncertainty) {
  drop_cols <- intersect(
    c(
      "candidate",
      "method_imputed",
      "imputation_status",
      "value_sd_log",
      "value_lower",
      "value_upper"
    ),
    names(candidates)
  )
  out <- .sel_as_tibble(candidates)[
    0L,
    setdiff(names(candidates), drop_cols),
    drop = FALSE
  ]
  out[["method_imputed"]] <- character(0)
  out[["selected_candidate"]] <- character(0)
  out[["selection_strategy"]] <- character(0)
  out[["headline_node"]] <- character(0)
  if (include_uncertainty) {
    out[["imputation_status"]] <- character(0)
    out[["value_sd_log"]] <- numeric(0)
    out[["value_lower"]] <- numeric(0)
    out[["value_upper"]] <- numeric(0)
  }
  out
}

# Decision tree & stacking cell selectors --------------------------------------

.sel_default_tree_rules <- function(short_gap_max, max_horizon) {
  beyond_prio <- paste(
    c(
      "leave_open",
      "ssm_proxy",
      "proxy_growth",
      "ssm_peer",
      "donor_share",
      "ssm_local",
      "kalman_llt",
      "carry_last",
      "linear"
    ),
    collapse = ";"
  )
  short_prio <- paste(
    c(
      "ssm_proxy",
      "ssm_peer",
      "ssm_local",
      "kalman_llt",
      "monotone_cubic",
      "interp_log",
      "linear",
      "interp_linear",
      "proxy_growth",
      "donor_share",
      "carry_last",
      "leave_open"
    ),
    collapse = ";"
  )
  long_prio <- paste(
    c(
      "ssm_proxy",
      "proxy_growth",
      "ssm_peer",
      "donor_share",
      "ssm_local",
      "kalman_llt",
      "monotone_cubic",
      "interp_log",
      "linear",
      "interp_linear",
      "carry_last",
      "leave_open"
    ),
    collapse = ";"
  )
  extrap_prio <- paste(
    c(
      "ssm_proxy",
      "proxy_growth",
      "ssm_peer",
      "donor_share",
      "ssm_local",
      "kalman_llt",
      "carry_last",
      "linear",
      "leave_open"
    ),
    collapse = ";"
  )
  unanc_prio <- paste(
    c(
      "donor_share",
      "leave_open",
      "ssm_peer",
      "ssm_proxy",
      "proxy_growth",
      "ssm_local",
      "linear"
    ),
    collapse = ";"
  )

  base_rules <- tibble::tibble(
    node_id = c(
      "interior_short",
      "interior_long",
      "extrap_backward",
      "extrap_forward",
      "unanchored"
    ),
    gap_position = c(
      "interior",
      "interior",
      "backward",
      "forward",
      "unanchored"
    ),
    max_gap_length = c(short_gap_max, Inf, Inf, Inf, Inf),
    min_distance = c(0, 0, 0, 0, 0),
    max_distance = c(Inf, Inf, max_horizon, max_horizon, Inf),
    priority_methods = c(
      short_prio,
      long_prio,
      extrap_prio,
      extrap_prio,
      unanc_prio
    )
  )

  if (!is.finite(max_horizon)) {
    return(base_rules)
  }

  beyond_rules <- tibble::tibble(
    node_id = c("beyond_horizon", "beyond_horizon"),
    gap_position = c("backward", "forward"),
    max_gap_length = c(Inf, Inf),
    min_distance = c(max_horizon + 1e-9, max_horizon + 1e-9),
    max_distance = c(Inf, Inf),
    priority_methods = c(beyond_prio, beyond_prio)
  )
  dplyr::bind_rows(beyond_rules, base_rules)
}

.sel_match_tree_rule <- function(gp, glen, dist, rules) {
  for (r in seq_len(nrow(rules))) {
    r_gp <- as.character(rules$gap_position[[r]])
    if (!identical(r_gp, "*") && !identical(r_gp, gp)) {
      next
    }
    max_gl <- as.numeric(rules$max_gap_length[[r]])
    if (is.finite(max_gl)) {
      if (is.na(glen) || glen > max_gl) {
        next
      }
    }
    min_d <- as.numeric(rules$min_distance[[r]])
    if (!is.na(min_d) && min_d > 0) {
      if (is.na(dist) || dist < min_d) {
        next
      }
    }
    max_d <- as.numeric(rules$max_distance[[r]])
    if (is.finite(max_d)) {
      if (is.na(dist) || dist > max_d) {
        next
      }
    }
    prio <- strsplit(
      as.character(rules$priority_methods[[r]]),
      ";",
      fixed = TRUE
    )[[1L]]
    prio <- trimws(prio[nzchar(trimws(prio))])
    return(list(node_id = as.character(rules$node_id[[r]]), priority = prio))
  }
  list(node_id = "fallback", priority = character(0))
}

.sel_pick_cell_tree <- function(
  idx,
  val_vec,
  cand_vec,
  st_vec,
  gp_vec,
  dist_vec,
  glen_vec,
  sd_vec,
  ist_vec,
  meth_vec,
  rules
) {
  st <- st_vec[[idx[[1L]]]]
  if (!identical(st, "missing")) {
    v0 <- if (st %in% c("published_zero", "structural_zero")) {
      0
    } else if (identical(st, "not_applicable")) {
      NA_real_
    } else {
      val_vec[[idx[[1L]]]]
    }
    return(list(
      value = v0,
      sd_log = NA_real_,
      method_imputed = st,
      selected_candidate = NA_character_,
      headline_node = st,
      imputation_status = st
    ))
  }

  gp <- gp_vec[[idx[[1L]]]]
  dist <- dist_vec[[idx[[1L]]]]
  glen <- glen_vec[[idx[[1L]]]]
  matched <- .sel_match_tree_rule(gp, glen, dist, rules)

  cands <- cand_vec[idx]
  vals <- val_vec[idx]
  sds <- sd_vec[idx]
  ists <- ist_vec[idx]
  meths <- meth_vec[idx]

  for (m_id in matched$priority) {
    hit <- match(m_id, cands)
    if (is.na(hit)) {
      next
    }
    if (identical(m_id, "leave_open")) {
      return(list(
        value = NA_real_,
        sd_log = NA_real_,
        method_imputed = "leave_open",
        selected_candidate = "leave_open",
        headline_node = matched$node_id,
        imputation_status = "left_open"
      ))
    }
    if (is.finite(vals[[hit]])) {
      ist_pick <- if (!is.na(ists[[hit]])) ists[[hit]] else "imputed"
      m_pick <- if (!is.na(meths[[hit]])) meths[[hit]] else m_id
      return(list(
        value = vals[[hit]],
        sd_log = sds[[hit]],
        method_imputed = m_pick,
        selected_candidate = m_id,
        headline_node = matched$node_id,
        imputation_status = ist_pick
      ))
    }
  }

  # Any remaining finite candidate not named in rule priority
  fin_pos <- which(is.finite(vals) & cands != "leave_open")
  if (length(fin_pos) > 0L) {
    k <- fin_pos[[1L]]
    ist_pick <- if (!is.na(ists[[k]])) ists[[k]] else "imputed"
    return(list(
      value = vals[[k]],
      sd_log = sds[[k]],
      method_imputed = cands[[k]],
      selected_candidate = cands[[k]],
      headline_node = paste0(matched$node_id, "_other"),
      imputation_status = ist_pick
    ))
  }

  if ("leave_open" %in% cands) {
    return(list(
      value = NA_real_,
      sd_log = NA_real_,
      method_imputed = "leave_open",
      selected_candidate = "leave_open",
      headline_node = paste0(matched$node_id, "_open"),
      imputation_status = "left_open"
    ))
  }

  list(
    value = NA_real_,
    sd_log = NA_real_,
    method_imputed = NA_character_,
    selected_candidate = NA_character_,
    headline_node = paste0(matched$node_id, "_unfilled"),
    imputation_status = "unfilled"
  )
}

.sel_pick_cell_stack <- function(
  idx,
  val_vec,
  cand_vec,
  st_vec,
  gp_vec,
  dist_vec,
  sd_vec,
  ist_vec,
  scores_tbl,
  opt
) {
  st <- st_vec[[idx[[1L]]]]
  if (!identical(st, "missing")) {
    v0 <- if (st %in% c("published_zero", "structural_zero")) {
      0
    } else if (identical(st, "not_applicable")) {
      NA_real_
    } else {
      val_vec[[idx[[1L]]]]
    }
    return(list(
      value = v0,
      sd_log = NA_real_,
      method_imputed = st,
      selected_candidate = NA_character_,
      headline_node = st,
      imputation_status = st
    ))
  }

  cands <- cand_vec[idx]
  vals <- val_vec[idx]
  sds <- sd_vec[idx]
  ists <- ist_vec[idx]
  gp <- gp_vec[[idx[[1L]]]]
  dist <- dist_vec[[idx[[1L]]]]

  beyond <- gp %in%
    c("backward", "forward") &&
    is.finite(dist) &&
    dist > opt$max_horizon
  if (beyond && "leave_open" %in% cands) {
    return(list(
      value = NA_real_,
      sd_log = NA_real_,
      method_imputed = "leave_open",
      selected_candidate = "leave_open",
      headline_node = "beyond_horizon",
      imputation_status = "left_open"
    ))
  }

  excl <- if (is.null(opt$exclude_candidates)) {
    character(0)
  } else {
    opt$exclude_candidates
  }
  keep <- is.finite(vals) & !(cands %in% excl)
  if (!any(keep)) {
    has_open <- "leave_open" %in% cands
    return(list(
      value = NA_real_,
      sd_log = NA_real_,
      method_imputed = if (has_open) "leave_open" else NA_character_,
      selected_candidate = if (has_open) "leave_open" else NA_character_,
      headline_node = if (has_open) "stacking_open" else "stacking_unfilled",
      imputation_status = if (has_open) "left_open" else "unfilled"
    ))
  }

  c_use <- cands[keep]
  v_use <- vals[keep]
  s_use <- sds[keep]
  i_use <- ists[keep]

  if (length(c_use) == 1L) {
    return(list(
      value = v_use[[1L]],
      sd_log = s_use[[1L]],
      method_imputed = c_use[[1L]],
      selected_candidate = c_use[[1L]],
      headline_node = "stacking_single",
      imputation_status = if (!is.na(i_use[[1L]])) i_use[[1L]] else "imputed"
    ))
  }

  wt_info <- .sel_stack_weights(c_use, s_use, gp, scores_tbl)
  .sel_combine_stacked(
    c_use = c_use,
    v_use = v_use,
    s_use = s_use,
    w = wt_info$weights,
    basis = wt_info$basis,
    scale = opt$stacking_scale
  )
}

.sel_stack_weights <- function(c_use, s_use, gp, scores_tbl) {
  k <- length(c_use)
  if (!is.null(scores_tbl)) {
    tbl <- scores_tbl$tbl
    metric <- scores_tbl$metric
    if (scores_tbl$has_gp) {
      sub <- tbl[tbl$gap_position == gp, , drop = FALSE]
      if (nrow(sub) == 0L) {
        sub <- tbl[tbl$gap_position == "*", , drop = FALSE]
      }
      if (nrow(sub) > 0L) {
        tbl <- sub
      } else {
        c_ids <- unique(as.character(tbl$candidate))
        agg_vals <- purrr::map_dbl(
          c_ids,
          function(cid) {
            vals <- as.numeric(tbl[[metric]][tbl$candidate == cid])
            vals <- vals[is.finite(vals)]
            if (length(vals) == 0L) NA_real_ else mean(vals)
          }
        )
        tbl <- tibble::tibble(candidate = c_ids)
        tbl[[metric]] <- agg_vals
      }
    }
    hit <- match(c_use, as.character(tbl$candidate))
    sc <- as.numeric(tbl[[metric]][hit])
    if (all(is.finite(sc))) {
      if (identical(metric, "weight") && all(sc > 0)) {
        return(list(weights = sc / sum(sc), basis = "weights"))
      }
      if (identical(metric, "mse") && all(sc > 0)) {
        raw <- 1 / sc
        return(list(weights = raw / sum(raw), basis = "inv_mse"))
      }
      if (identical(metric, "aic")) {
        delta <- sc - min(sc)
        raw <- exp(-0.5 * delta)
        return(list(weights = raw / sum(raw), basis = "aic"))
      }
    }
  }

  if (all(is.finite(s_use) & s_use > 0)) {
    raw <- 1 / (s_use^2)
    return(list(weights = raw / sum(raw), basis = "inv_var"))
  }

  list(weights = rep(1 / k, k), basis = "equal")
}

.sel_combine_stacked <- function(c_use, v_use, s_use, w, basis, scale) {
  ord <- order(w, decreasing = TRUE)
  cand_label <- paste(c_use[ord], collapse = "+")

  if (identical(scale, "log") && all(v_use > 0)) {
    y <- log(v_use)
    mu <- sum(w * y)
    between_var <- sum(w * ((y - mu)^2))
    within_var <- if (all(is.finite(s_use) & s_use >= 0)) {
      sum(w * (s_use^2))
    } else {
      0
    }
    tot_var <- within_var + between_var
    sd_out <- if (all(is.finite(s_use)) || between_var > 0) {
      sqrt(tot_var)
    } else {
      NA_real_
    }
    return(list(
      value = exp(mu),
      sd_log = sd_out,
      method_imputed = "stacked",
      selected_candidate = cand_label,
      headline_node = paste0("stacking_", basis),
      imputation_status = "imputed"
    ))
  }

  mu_lin <- sum(w * v_use)
  between_lin <- sum(w * ((v_use - mu_lin)^2))
  sd_out <- if (is.finite(mu_lin) && abs(mu_lin) > 1e-12 && between_lin > 0) {
    sqrt(between_lin) / abs(mu_lin)
  } else {
    NA_real_
  }
  list(
    value = mu_lin,
    sd_log = sd_out,
    method_imputed = "stacked",
    selected_candidate = cand_label,
    headline_node = paste0("stacking_", basis),
    imputation_status = "imputed"
  )
}

.sel_attach_ci <- function(df, val_out, sd_out, ist_out, level) {
  z <- stats::qnorm(0.5 + level / 2)
  ok_ci <- is.finite(val_out) & val_out > 0 & is.finite(sd_out) & sd_out >= 0
  df[["imputation_status"]] <- ist_out
  df[["value_sd_log"]] <- sd_out
  df[["value_lower"]] <- ifelse(ok_ci, val_out * exp(-z * sd_out), NA_real_)
  df[["value_upper"]] <- ifelse(ok_ci, val_out * exp(z * sd_out), NA_real_)
  df
}
