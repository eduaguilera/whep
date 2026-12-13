#' Return default log-scale observation reliability by data flag
#'
#' @description
#' Returns the default mapping from FAOSTAT and WHEP observation flags to
#' log-scale relative observation standard deviations (`obs_sd_log`).
#' Defaults are grounded in empirical vintage-disagreement audits comparing
#' `faostat-production` against `faostat-production-old` (392k matched cells)
#' and `faostat-fbs-new` against `faostat-fbs-old` (238k matched cells),
#' complemented by WHEP quality-control weak-observation flags.
#'
#' @return A tibble with columns `flag` (character), `obs_sd_log` (numeric),
#'   `tier` (character), and `basis` (character).
#'
#' @export
#'
#' @examples
#' default_flag_reliability()
default_flag_reliability <- function() {
  tibble::tribble(
    ~flag,           ~obs_sd_log, ~tier,        ~basis,
    "A",             0.03,        "official",   "FAOSTAT official (audit)",
    "Official",      0.03,        "official",   "WHEP/FAOSTAT official",
    "",              0.03,        "official",   "Blank FAOSTAT official",
    "X",             0.08,        "unofficial", "FAOSTAT unofficial / intl",
    "*",             0.08,        "unofficial", "Legacy FAOSTAT unofficial",
    "E",             0.15,        "estimated",  "FAOSTAT estimated (audit)",
    "F",             0.15,        "estimated",  "Legacy FAOSTAT estimate",
    "S",             0.15,        "estimated",  "Standardized / derived",
    "SD",            0.15,        "estimated",  "Derived balance estimate",
    "I",             0.25,        "imputed",    "FAOSTAT imputed (audit)",
    "Im",            0.25,        "imputed",    "Legacy FAOSTAT imputed",
    "Fc",            0.25,        "imputed",    "FAOSTAT calculated / fcst",
    "P",             0.25,        "imputed",    "Provisional figure",
    "carry_forward", 0.35,        "qc_weak",    "WHEP QC flat carry-forward",
    "spike",         0.35,        "qc_weak",    "WHEP QC isolated spike",
    "M",             NA_real_,    "missing",    "FAOSTAT data unavailable"
  )
}

#' Estimate empirical log-scale reliability between two sources or vintages
#'
#' @description
#' Matches two data frames on key columns `by` and quantifies their empirical
#' log-scale disagreement on finite positive pairs (`> min_value`). The implied
#' single-source log standard deviation `mad_sd` equals
#' `stats::mad(log(a / b)) / sqrt(2)` under equal independent log-scale errors.
#'
#' @param data_a A data frame for the first source or vintage.
#' @param data_b A data frame for the second source or vintage.
#' @param value_col Numeric value column to compare (unquoted or string).
#' @param by Non-empty character vector of join key column names present in
#'   both `data_a` and `data_b`.
#' @param stratum Optional character vector of stratification column names
#'   present in `data_a`. When `NULL` (default), computes overall statistics.
#' @param min_value Non-negative numeric threshold; only matched rows with both
#'   values strictly greater than `min_value` are compared. Default: `0`.
#' @param cap_log_diff Positive numeric cap applied to `|log(a / b)|` when
#'   computing `rms_log_diff` so isolated unit errors do not dominate the RMS.
#'   Default: `2`.
#'
#' @return A tibble with `stratum` columns (if supplied) plus `n` (integer),
#'   `pct_changed` (numeric percentage with `|log(a / b)| > 1e-4`),
#'   `med_log_diff`, `p75_log_diff`, `p90_log_diff`, `mad_sd`, and
#'   `rms_log_diff`.
#'
#' @export
#'
#' @examples
#' vintage_a <- tibble::tibble(
#'   polity = c("ESP", "ESP", "FRA", "FRA"),
#'   year = c(2019, 2020, 2019, 2020),
#'   value = c(100, 110, 200, 210)
#' )
#' vintage_b <- tibble::tibble(
#'   polity = c("ESP", "ESP", "FRA", "FRA"),
#'   year = c(2019, 2020, 2019, 2020),
#'   value = c(100, 115, 195, 220)
#' )
#' estimate_source_reliability(
#'   vintage_a,
#'   vintage_b,
#'   value,
#'   by = c("polity", "year")
#' )
estimate_source_reliability <- function(
  data_a,
  data_b,
  value_col,
  by,
  stratum = NULL,
  min_value = 0,
  cap_log_diff = 2
) {
  val_name <- .rel_resolve_col(rlang::enquo(value_col), "value_col")
  .rel_validate_inputs(
    data_a = data_a,
    data_b = data_b,
    val_name = val_name,
    by = by,
    stratum = stratum,
    min_value = min_value,
    cap_log_diff = cap_log_diff
  )

  left_cols <- unique(c(by, stratum, val_name))
  left <- dplyr::select(.panel_as_tibble(data_a), dplyr::all_of(left_cols))
  names(left)[names(left) == val_name] <- ".whep_val_a"

  right_cols <- unique(c(by, val_name))
  right <- dplyr::select(.panel_as_tibble(data_b), dplyr::all_of(right_cols))
  names(right)[names(right) == val_name] <- ".whep_val_b"

  matched <- dplyr::inner_join(left, right, by = by, multiple = "all")
  val_a <- as.numeric(matched$.whep_val_a)
  val_b <- as.numeric(matched$.whep_val_b)
  keep <- is.finite(val_a) &
    is.finite(val_b) &
    val_a > min_value &
    val_b > min_value

  if (!any(keep)) {
    return(.rel_empty_summary(data_a, stratum))
  }

  valid <- matched[keep, , drop = FALSE]
  valid$.whep_log_diff <- log(val_a[keep] / val_b[keep])

  if (is.null(stratum)) {
    return(.rel_summarise_diff(valid$.whep_log_diff, cap_log_diff))
  }

  valid |>
    dplyr::reframe(
      .rel_summarise_diff(.data$.whep_log_diff, cap_log_diff),
      .by = dplyr::all_of(stratum)
    ) |>
    dplyr::arrange(dplyr::across(dplyr::all_of(stratum))) |>
    tibble::as_tibble()
}

#' Pool multiple data sources using inverse-variance precision weights
#'
#' @description
#' Combines multiple source reports for the same `(.by, time_col)` cell using
#' inverse-variance weights \eqn{w_i = 1 / \sigma_i^2} on either the log scale
#' (default, for positive quantities) or the linear scale. Flags inter-source
#' conflicts whenever the maximum standardized pairwise discrepancy exceeds
#' `options$conflict_z`.
#'
#' @param data A data frame containing multi-source observations.
#' @param value_col Numeric value column to pool (unquoted or string).
#' @param source_col Column identifying the data source (unquoted or string).
#' @param time_col Time index column (unquoted or string). Default: `year`.
#' @param .by Optional character vector of cell grouping columns.
#' @param options Named list of optional pooling settings:
#'   - `sd_col`: Optional column name of per-row observation SDs.
#'   - `flag_col`: Optional column name of observation flags mapped via
#'     `reliability`.
#'   - `reliability`: Flag-to-SD lookup tibble (default
#'     [default_flag_reliability()]).
#'   - `scale`: Pooling scale, `"log"` (default) or `"linear"`.
#'   - `conflict_z`: Positive z-score threshold flagging conflict (default `3`).
#'   - `default_sd`: Fallback observation SD for unmapped rows (default `0.20`).
#'
#' @return An ungrouped tibble with one row per `(.by, time_col)` cell sorted
#'   by `c(.by, time_col)`, containing the cell keys, the pooled value column
#'   named `value_col`, `sd_log` (when `scale == "log"`) or `sd` (when
#'   `scale == "linear"`), `n_sources`, `sources`, `conflict`, and `max_z`.
#'
#' @export
#'
#' @examples
#' multi <- tibble::tibble(
#'   polity = c("ESP", "ESP", "ESP", "ESP"),
#'   year = c(2020, 2020, 2021, 2021),
#'   source = c("official", "estimate", "official", "estimate"),
#'   flag = c("A", "E", "A", "E"),
#'   value = c(100, 105, 110, 200)
#' )
#' pool_sources_precision(
#'   multi,
#'   value,
#'   source,
#'   .by = "polity",
#'   options = list(flag_col = "flag")
#' )
pool_sources_precision <- function(
  data,
  value_col,
  source_col,
  time_col = year,
  .by = NULL,
  options = list()
) {
  val_name <- .rel_resolve_col(rlang::enquo(value_col), "value_col")
  src_name <- .rel_resolve_col(rlang::enquo(source_col), "source_col")
  time_name <- .rel_resolve_col(rlang::enquo(time_col), "time_col")
  opts <- .pool_parse_options(options)
  by_cols <- if (is.null(.by)) character(0) else .by

  .pool_validate_inputs(
    data = data,
    val_name = val_name,
    src_name = src_name,
    time_name = time_name,
    by_cols = by_cols,
    opts = opts
  )

  cell_keys <- c(by_cols, time_name)
  sd_out_name <- if (opts$scale == "log") "sd_log" else "sd"

  if (nrow(data) == 0L) {
    return(.pool_empty_output(data, cell_keys, val_name, sd_out_name))
  }

  obs_sd <- .pool_resolve_sd(data, opts)
  val_num <- as.numeric(data[[val_name]])
  if (opts$scale == "log" && any(is.finite(val_num) & val_num < 0)) {
    cli::cli_abort(
      "Negative values in {.field {val_name}} are invalid on `scale = \"log\"`."
    )
  }

  work <- .panel_as_tibble(data)[, cell_keys, drop = FALSE]
  work[[".whep_val"]] <- val_num
  work[[".whep_src"]] <- as.character(data[[src_name]])
  work[[".whep_sd"]] <- obs_sd
  work <- dplyr::arrange(work, dplyr::across(dplyr::all_of(cell_keys)))

  grp_id <- data.table::rleidv(work, cols = cell_keys)
  first_rows <- !duplicated(grp_id)
  keys_out <- work[first_rows, cell_keys, drop = FALSE]

  idx_list <- unname(split(seq_len(nrow(work)), grp_id))
  val_vec <- work[[".whep_val"]]
  src_vec <- work[[".whep_src"]]
  sd_vec <- work[[".whep_sd"]]

  pooled <- purrr::map(
    idx_list,
    .pool_cell_slice,
    val_vec = val_vec,
    src_vec = src_vec,
    sd_vec = sd_vec,
    opts = opts
  )

  res <- keys_out
  res[[val_name]] <- purrr::map_dbl(pooled, "value")
  res[[sd_out_name]] <- purrr::map_dbl(pooled, "sd_out")
  res[["n_sources"]] <- purrr::map_int(pooled, "n_sources")
  res[["sources"]] <- purrr::map_chr(pooled, "sources")
  res[["conflict"]] <- purrr::map_lgl(pooled, "conflict")
  res[["max_z"]] <- purrr::map_dbl(pooled, "max_z")
  tibble::as_tibble(res)
}

.panel_as_tibble <- function(x) {
  if (data.table::is.data.table(x)) {
    return(tibble::as_tibble(as.data.frame(x)))
  }
  tibble::as_tibble(x)
}

.rel_resolve_col <- function(quo, arg_name) {
  if (rlang::quo_is_missing(quo) || rlang::quo_is_null(quo)) {
    cli::cli_abort("{.arg {arg_name}} must be a column name.")
  }
  rlang::as_name(quo)
}

.rel_validate_inputs <- function(
  data_a,
  data_b,
  val_name,
  by,
  stratum,
  min_value,
  cap_log_diff
) {
  if (!is.data.frame(data_a)) {
    cli::cli_abort("{.arg data_a} must be a data frame.")
  }
  if (!is.data.frame(data_b)) {
    cli::cli_abort("{.arg data_b} must be a data frame.")
  }
  if (!rlang::has_name(data_a, val_name)) {
    cli::cli_abort(
      "Column {.field {val_name}} not found in {.arg data_a}."
    )
  }
  if (!rlang::has_name(data_b, val_name)) {
    cli::cli_abort(
      "Column {.field {val_name}} not found in {.arg data_b}."
    )
  }
  if (
    !rlang::is_character(by) ||
      length(by) == 0L ||
      any(is.na(by) | !nzchar(by))
  ) {
    cli::cli_abort("{.arg by} must be a non-empty character vector.")
  }
  miss_a <- setdiff(by, names(data_a))
  if (length(miss_a) > 0L) {
    cli::cli_abort(
      "Join key{?s} {.field {miss_a}} not found in {.arg data_a}."
    )
  }
  miss_b <- setdiff(by, names(data_b))
  if (length(miss_b) > 0L) {
    cli::cli_abort(
      "Join key{?s} {.field {miss_b}} not found in {.arg data_b}."
    )
  }
  if (!is.null(stratum)) {
    if (
      !rlang::is_character(stratum) ||
        length(stratum) == 0L ||
        any(is.na(stratum) | !nzchar(stratum))
    ) {
      cli::cli_abort(
        "{.arg stratum} must be `NULL` or a non-empty character vector."
      )
    }
    miss_s <- setdiff(stratum, names(data_a))
    if (length(miss_s) > 0L) {
      cli::cli_abort(
        "Stratum column{?s} {.field {miss_s}} not found in {.arg data_a}."
      )
    }
  }
  if (
    !is.numeric(min_value) ||
      length(min_value) != 1L ||
      !is.finite(min_value) ||
      min_value < 0
  ) {
    cli::cli_abort(
      "{.arg min_value} must be a single non-negative finite number."
    )
  }
  if (
    !is.numeric(cap_log_diff) ||
      length(cap_log_diff) != 1L ||
      !is.finite(cap_log_diff) ||
      cap_log_diff <= 0
  ) {
    cli::cli_abort(
      "{.arg cap_log_diff} must be a single positive finite number."
    )
  }
  invisible(TRUE)
}

.rel_summarise_diff <- function(log_diff, cap_log_diff) {
  n <- as.integer(length(log_diff))
  if (n == 0L) {
    return(tibble::tibble(
      n = 0L,
      pct_changed = NA_real_,
      med_log_diff = NA_real_,
      p75_log_diff = NA_real_,
      p90_log_diff = NA_real_,
      mad_sd = NA_real_,
      rms_log_diff = NA_real_
    ))
  }
  abs_diff <- abs(log_diff)
  capped <- pmin(abs_diff, cap_log_diff)
  tibble::tibble(
    n = n,
    pct_changed = 100 * mean(abs_diff > 1e-4),
    med_log_diff = stats::median(abs_diff),
    p75_log_diff = unname(stats::quantile(abs_diff, 0.75, names = FALSE)),
    p90_log_diff = unname(stats::quantile(abs_diff, 0.90, names = FALSE)),
    mad_sd = stats::mad(log_diff) / sqrt(2),
    rms_log_diff = sqrt(mean(capped^2))
  )
}

.rel_empty_summary <- function(data_a, stratum) {
  if (is.null(stratum)) {
    return(.rel_summarise_diff(numeric(0), 1))
  }
  proto <- .panel_as_tibble(data_a)[0L, stratum, drop = FALSE]
  metrics <- tibble::tibble(
    n = integer(0),
    pct_changed = numeric(0),
    med_log_diff = numeric(0),
    p75_log_diff = numeric(0),
    p90_log_diff = numeric(0),
    mad_sd = numeric(0),
    rms_log_diff = numeric(0)
  )
  dplyr::bind_cols(proto, metrics)
}

.pool_parse_options <- function(options) {
  defaults <- list(
    sd_col = NULL,
    flag_col = NULL,
    reliability = NULL,
    scale = "log",
    conflict_z = 3,
    default_sd = 0.20
  )
  if (!is.list(options)) {
    cli::cli_abort("{.arg options} must be a named list.")
  }
  if (length(options) > 0L) {
    opt_names <- names(options)
    if (is.null(opt_names) || any(!nzchar(opt_names))) {
      cli::cli_abort("All entries in {.arg options} must be named.")
    }
    unknown <- setdiff(opt_names, names(defaults))
    if (length(unknown) > 0L) {
      cli::cli_abort(
        "Unknown {.arg options} entr{?y/ies}: {.field {unknown}}."
      )
    }
    defaults <- utils::modifyList(defaults, options, keep.null = TRUE)
  }
  scale <- defaults$scale
  defaults$scale <- rlang::arg_match(scale, c("log", "linear"))
  if (
    !is.numeric(defaults$conflict_z) ||
      length(defaults$conflict_z) != 1L ||
      !is.finite(defaults$conflict_z) ||
      defaults$conflict_z <= 0
  ) {
    cli::cli_abort(
      "{.arg options$conflict_z} must be a single positive finite number."
    )
  }
  if (
    !is.numeric(defaults$default_sd) ||
      length(defaults$default_sd) != 1L ||
      !is.finite(defaults$default_sd) ||
      defaults$default_sd <= 0
  ) {
    cli::cli_abort(
      "{.arg options$default_sd} must be a single positive finite number."
    )
  }
  if (!is.null(defaults$reliability)) {
    if (
      !is.data.frame(defaults$reliability) ||
        !all(c("flag", "obs_sd_log") %in% names(defaults$reliability))
    ) {
      cli::cli_abort(
        paste0(
          "{.arg options$reliability} must be a data frame with ",
          "{.field flag} and {.field obs_sd_log}."
        )
      )
    }
  }
  defaults
}

.pool_validate_inputs <- function(
  data,
  val_name,
  src_name,
  time_name,
  by_cols,
  opts
) {
  if (!is.data.frame(data)) {
    cli::cli_abort("{.arg data} must be a data frame.")
  }
  if (length(by_cols) > 0L) {
    if (
      !rlang::is_character(by_cols) ||
        any(is.na(by_cols) | !nzchar(by_cols))
    ) {
      cli::cli_abort("{.arg .by} must be `NULL` or a character vector.")
    }
  }
  required <- unique(c(val_name, src_name, time_name, by_cols))
  missing_cols <- setdiff(required, names(data))
  if (length(missing_cols) > 0L) {
    cli::cli_abort(
      "Column{?s} {.field {missing_cols}} not found in {.arg data}."
    )
  }
  if (!is.null(opts$sd_col)) {
    if (!rlang::is_string(opts$sd_col) || !rlang::has_name(data, opts$sd_col)) {
      cli::cli_abort(
        "{.arg options$sd_col} must name a column in {.arg data}."
      )
    }
  }
  if (!is.null(opts$flag_col)) {
    if (
      !rlang::is_string(opts$flag_col) || !rlang::has_name(data, opts$flag_col)
    ) {
      cli::cli_abort(
        "{.arg options$flag_col} must name a column in {.arg data}."
      )
    }
  }
  invisible(TRUE)
}

.pool_resolve_sd <- function(data, opts) {
  n <- nrow(data)
  if (!is.null(opts$sd_col)) {
    sd_vals <- as.numeric(data[[opts$sd_col]])
    bad <- !is.na(sd_vals) & (!is.finite(sd_vals) | sd_vals <= 0)
    if (any(bad)) {
      cli::cli_abort(
        "Non-missing values in {.field {opts$sd_col}} must be positive."
      )
    }
    sd_vals[is.na(sd_vals)] <- opts$default_sd
    return(sd_vals)
  }

  if (!is.null(opts$flag_col)) {
    rel <- if (is.null(opts$reliability)) {
      default_flag_reliability()
    } else {
      opts$reliability
    }
    flags <- as.character(data[[opts$flag_col]])
    hit <- match(flags, as.character(rel$flag))
    sd_vals <- as.numeric(rel$obs_sd_log[hit])
    sd_vals[!is.finite(sd_vals) | sd_vals <= 0] <- opts$default_sd
    return(sd_vals)
  }

  rep(opts$default_sd, n)
}

.pool_empty_output <- function(data, cell_keys, val_name, sd_out_name) {
  out <- .panel_as_tibble(data)[0L, cell_keys, drop = FALSE]
  out[[val_name]] <- numeric(0)
  out[[sd_out_name]] <- numeric(0)
  out[["n_sources"]] <- integer(0)
  out[["sources"]] <- character(0)
  out[["conflict"]] <- logical(0)
  out[["max_z"]] <- numeric(0)
  out
}

.pool_cell_slice <- function(idx, val_vec, src_vec, sd_vec, opts) {
  v <- val_vec[idx]
  s <- sd_vec[idx]
  src <- src_vec[idx]
  keep <- is.finite(v)

  if (!any(keep)) {
    return(list(
      value = NA_real_,
      sd_out = NA_real_,
      n_sources = 0L,
      sources = NA_character_,
      conflict = FALSE,
      max_z = NA_real_
    ))
  }

  v <- v[keep]
  s <- s[keep]
  src <- src[keep]
  uniq_src <- sort(unique(src[!is.na(src)]))
  src_label <- if (length(uniq_src) == 0L) {
    NA_character_
  } else {
    paste(uniq_src, collapse = ",")
  }
  n_src <- as.integer(length(v))

  combined <- if (opts$scale == "log") {
    .pool_combine_log(v, s, opts$conflict_z)
  } else {
    .pool_combine_linear(v, s, opts$conflict_z)
  }

  list(
    value = combined$value,
    sd_out = combined$sd_out,
    n_sources = n_src,
    sources = src_label,
    conflict = combined$conflict,
    max_z = combined$max_z
  )
}

.pool_combine_log <- function(v, s, conflict_z) {
  if (all(v == 0)) {
    return(list(
      value = 0,
      sd_out = 0,
      conflict = FALSE,
      max_z = 0
    ))
  }

  if (all(v > 0)) {
    y <- log(v)
    w <- 1 / (s^2)
    w_sum <- sum(w)
    mu <- sum(w * y) / w_sum
    sd_pool <- 1 / sqrt(w_sum)
    max_z <- .pool_max_pairwise_z(y, s)
    return(list(
      value = exp(mu),
      sd_out = sd_pool,
      conflict = !is.na(max_z) && max_z > conflict_z,
      max_z = max_z
    ))
  }

  pos_scale <- max(abs(v[v > 0]))
  sd_lin <- pmax(pmax(abs(v), pos_scale) * s, 1e-6)
  lin <- .pool_combine_linear(v, sd_lin, conflict_z)
  list(
    value = lin$value,
    sd_out = lin$sd_out / pmax(abs(lin$value), 1e-6),
    conflict = lin$conflict,
    max_z = lin$max_z
  )
}

.pool_combine_linear <- function(v, s, conflict_z) {
  w <- 1 / (s^2)
  w_sum <- sum(w)
  mu <- sum(w * v) / w_sum
  sd_pool <- 1 / sqrt(w_sum)
  max_z <- .pool_max_pairwise_z(v, s)
  list(
    value = mu,
    sd_out = sd_pool,
    conflict = !is.na(max_z) && max_z > conflict_z,
    max_z = max_z
  )
}

.pool_max_pairwise_z <- function(y, s) {
  if (length(y) < 2L) {
    return(NA_real_)
  }
  dy <- abs(outer(y, y, "-"))
  denom <- sqrt(outer(s^2, s^2, "+"))
  z_mat <- dy / denom
  max(z_mat[upper.tri(z_mat)])
}
