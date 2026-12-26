#' Harmonize rows labeled "simple" by summing values
#'
#' @description Sum `value` for rows where `type == "simple"`.
#'   This covers both 1:1 and N:1 item mappings, since in both
#'   cases the values are simply summed. The results are grouped
#'   by `item_code_harm`, `year` and any additional grouping
#'   columns supplied via `...`.
#' @param data A data frame containing at least columns:
#'   - `item_code_harm`: Numeric, code for harmonized item.
#'   - `year`: Numeric, year of observation.
#'   - `value`: Numeric, value of observation.
#'   - `type`: String, harmonization type. Only `"simple"` rows
#'     are used.
#' @param ... Additional grouping columns supplied as bare names.
#' @return A tibble with columns:
#'   - `item_code_harm`: Numeric, code for harmonized item.
#'   - `year`: Numeric, year of observation.
#'   - `value`: Numeric, summed value of observation.
#'   - and any additional grouping columns.
#' @export
#' @examples
#' # 1:1 mapping: one original item -> one harmonized code
#' df_one_to_one <- tibble::tribble(
#'   ~item_code_harm, ~year, ~value, ~type,
#'   1, 2000, 10, "simple",
#'   2, 2000, 3, "simple",
#'   1, 2001, 12, "simple",
#'   2, 2001, 5, "simple"
#' )
#' harmonize_simple(df_one_to_one)
#'
#' # N:1 mapping: multiple items map to the same code
#' df_many_to_one <- tibble::tribble(
#'   ~item_code_harm, ~year, ~value, ~type,
#'   1, 2000, 4, "simple",
#'   1, 2000, 6, "simple",
#'   2, 2000, 3, "simple"
#' )
#' harmonize_simple(df_many_to_one)
#'
#' # With an extra grouping column (e.g. country)
#' df_grouped <- tibble::tribble(
#'   ~item_code_harm, ~year, ~value, ~type, ~country,
#'   1, 2000, 4, "simple", "usa",
#'   1, 2000, 6, "simple", "usa",
#'   1, 2000, 9, "simple", "germany",
#'   2, 2000, 3, "simple", "usa"
#' )
#' harmonize_simple(df_grouped, country)
#'
#' # Rows with type != "simple" are ignored
#' df_mixed <- tibble::tribble(
#'   ~item_code_harm, ~year, ~value, ~type,
#'   1, 2000, 10, "simple",
#'   1, 2000, 99, "1:n",
#'   2, 2000, 3, "simple"
#' )
#' harmonize_simple(df_mixed)
harmonize_simple <- function(data, ...) {
  .harmonize_validate_input(
    data,
    required = c("item_code_harm", "year", "value", "type")
  )
  grouping_cols <- rlang::enquos(...)
  extra_names <- .harmonize_extra_names(data, grouping_cols) |>
    .harmonize_validate_extra(forbidden = "value")
  .harmonize_simple_core(data, extra_names)
}

#' Harmonize advanced cases with interpolation for 1:N groups
#'
#' @description Harmonize data containing `"simple"` and `"1:n"`
#'   mappings. `"simple"` covers both 1:1 and N:1 relationships
#'   (values are summed). For `"1:n"` groups (one original item
#'   splits into several harmonized items) this function computes
#'   value shares across the full year range, interpolates missing
#'   shares, and applies them to split values.
#'
#'   **Important for 1:n mappings**: For each original item that
#'   splits into multiple harmonized items (e.g., "wheatrice" into
#'   "wheat" and "rice"), provide **one row per target
#'   `item_code_harm`**. Each row should have the same `item`,
#'   `year`, and `value`, differing only in `item_code_harm`. For
#'   example, to disaggregate "wheatrice":
#'   - Row 1: `item` = "wheatrice", `item_code_harm` = 1
#'   - Row 2: `item` = "wheatrice", `item_code_harm` = 2
#'
#'   Do not provide a single row; the function will not create
#'   duplicates automatically.
#'
#'   A 1:n contribution can turn out to be unevaluable, because its
#'   `value` is missing or because its share could neither be computed
#'   nor interpolated (e.g. every year of the group has a zero total).
#'   Such contributions are dropped with a warning rather than summed,
#'   so that one missing value cannot turn the observed `"simple"`
#'   values of the same `(item_code, year)` cell into `NA`.
#' @param data A data frame containing at least columns:
#'   - `item`: String, original item name.
#'   - `item_code_harm`: Numeric, code for harmonized item.
#'   - `year`: Numeric, year of observation.
#'   - `value`: Numeric, value of observation.
#'   - `type`: String, `"simple"` or `"1:n"`.
#' @param ... Additional grouping columns provided as bare names.
#' @return A tibble with columns:
#'   - `item_code`: Numeric, code for harmonized item.
#'   - `year`: Numeric, year of observation.
#'   - `value`: Numeric, summed value of observation.
#'   - and any additional grouping columns.
#' @export
#' @examples
#' # Simple-only data (no 1:n rows)
#' df_simple <- tibble::tribble(
#'   ~item, ~item_code_harm, ~year, ~value, ~type,
#'   "wheat", 1, 2000, 5, "simple",
#'   "barley", 2, 2000, 3, "simple",
#'   "oats", 2, 2000, 2, "simple"
#' )
#' harmonize_interpolate(df_simple)
#'
#' # Mixed simple + 1:n data
#' df_mixed <- tibble::tribble(
#'   ~item, ~item_code_harm, ~year, ~value, ~type,
#'   "wheatrice", 1, 2000, 20, "1:n",
#'   "wheatrice", 2, 2000, 20, "1:n",
#'   "wheat", 1, 2000, 8, "simple",
#'   "rice", 2, 2000, 12, "simple"
#' )
#' harmonize_interpolate(df_mixed)
#'
#' # Multiple years with share interpolation
#' # Shares are known in 2000 and 2002; 2001 is interpolated.
#' df_years <- tibble::tribble(
#'   ~item, ~item_code_harm, ~year, ~value, ~type,
#'   "wheat", 1, 2000, 6, "simple",
#'   "rice", 2, 2000, 4, "simple",
#'   "wheatrice", 1, 2001, 10, "1:n",
#'   "wheatrice", 2, 2001, 10, "1:n",
#'   "wheat", 1, 2002, 8, "simple",
#'   "rice", 2, 2002, 2, "simple"
#' )
#' harmonize_interpolate(df_years)
#'
#' # With extra grouping columns
#' df_grouped <- tibble::tribble(
#'   ~item, ~item_code_harm, ~year, ~value, ~type, ~country,
#'   "wheat", 1, 2000, 6, "simple", "usa",
#'   "rice", 2, 2000, 4, "simple", "usa",
#'   "wheatrice", 1, 2001, 10, "1:n", "usa",
#'   "wheatrice", 2, 2001, 10, "1:n", "usa",
#'   "wheat", 1, 2002, 8, "simple", "usa",
#'   "rice", 2, 2002, 2, "simple", "usa",
#'   "wheat", 1, 2002, 8, "simple", "germany"
#' )
#' harmonize_interpolate(df_grouped, country)
harmonize_interpolate <- function(data, ...) {
  .harmonize_validate_input(
    data,
    required = c("item", "item_code_harm", "year", "value", "type"),
    require_num_year = TRUE
  )
  grouping_cols <- rlang::enquos(...)
  extra_names <- .harmonize_extra_names(data, grouping_cols) |>
    .harmonize_validate_extra(forbidden = c("value", "item_code"))
  df_simple <- .harmonize_simple_core(data, extra_names)
  idx_1n <- which(data[["type"]] == "1:n")

  if (length(idx_1n) == 0L) {
    cli::cli_inform(c(
      "i" = "Only simple harmonization detected,
        returning simple harmonizations only."
    ))
    nms <- names(df_simple)
    nms[nms == "item_code_harm"] <- "item_code"
    names(df_simple) <- nms
    return(df_simple)
  }

  cols_1n <- unique(c("item", "item_code_harm", "year", "value", extra_names))
  dt_1n <- data.table::setDT(
    lapply(stats::setNames(cols_1n, cols_1n), function(nm) data[[nm]][idx_1n])
  )
  grp_item_cols <- unique(c("item", extra_names))
  dg_cols <- unique(c("item", "item_code_harm", extra_names))
  dt_groups <- unique(dt_1n[, dg_cols, with = FALSE])

  taken <- unique(c("item", "item_code_harm", "year", extra_names))
  tmp <- list(
    start = .harmonize_tmp_name("..whep_start_yr", taken),
    end = .harmonize_tmp_name("..whep_end_yr", taken),
    share = .harmonize_share_col(taken)
  )

  gyp <- .find_group_year_presence_dt(
    df_simple,
    dt_groups,
    grp_item_cols,
    extra_names
  )
  year_bounds <- .find_year_bounds_dt(
    gyp,
    dt_1n,
    grp_item_cols,
    extra_names,
    tmp
  )
  complex_shares <- .calc_complex_shares_dt(
    dt_groups,
    df_simple,
    year_bounds,
    extra_names,
    tmp
  )

  .calc_return_harm_int_dt(
    dt_1n,
    complex_shares,
    df_simple,
    extra_names,
    tmp[["share"]]
  ) |>
    whep_carry_access(data)
}

.harmonize_simple_core <- function(data, extra_names) {
  by_cols <- c("item_code_harm", "year", extra_names)
  keep <- which(data[["type"]] == "simple")
  if (length(keep) == 0L) {
    empty_cols <- lapply(
      stats::setNames(by_cols, by_cols),
      function(nm) data[[nm]][0L]
    )
    empty_cols[["value"]] <- sum(data[["value"]][0L], na.rm = TRUE)[0L]
    out <- tibble::new_tibble(empty_cols, nrow = 0L)
    return(whep_carry_access(out, data))
  }
  val_keep <- data[["value"]][keep]
  int_ov_risk <- is.integer(val_keep) &&
    sum(abs(as.double(val_keep)), na.rm = TRUE) > .Machine$integer.max
  cols <- c(by_cols, "value")
  dt_list <- lapply(stats::setNames(cols, cols), function(nm) {
    if (nm == "value" && int_ov_risk) {
      as.double(val_keep)
    } else {
      data[[nm]][keep]
    }
  })
  dt <- data.table::setDT(dt_list)
  agg <- dt[, lapply(.SD, sum, na.rm = TRUE), by = by_cols, .SDcols = "value"]
  if (int_ov_risk) {
    vals <- agg[["value"]]
    if (all(is.na(vals) | abs(vals) <= .Machine$integer.max)) {
      data.table::set(agg, j = "value", value = as.integer(vals))
    }
  }
  .harmonize_dt_to_tibble(agg) |>
    whep_carry_access(data)
}

.harmonize_validate_input <- function(
  data,
  required,
  require_num_year = FALSE,
  call = rlang::caller_env()
) {
  if (!is.data.frame(data)) {
    cli::cli_abort(
      "{.arg data} must be a data frame.",
      class = "whep_harmonize_invalid_input",
      call = call
    )
  }
  nms <- names(data)
  if (is.null(nms) || anyDuplicated(nms) > 0L) {
    cli::cli_abort(
      "{.arg data} must have unique column names.",
      class = "whep_harmonize_invalid_input",
      call = call
    )
  }
  missing_cols <- setdiff(required, nms)
  if (length(missing_cols) > 0L) {
    cli::cli_abort(
      "Missing required column{?s} in {.arg data}: {.val {missing_cols}}.",
      class = "whep_harmonize_invalid_input",
      call = call
    )
  }
  val <- data[["value"]]
  if (!(is.numeric(val) || (is.logical(val) && all(is.na(val))))) {
    cli::cli_abort(
      "Column {.val value} in {.arg data} must be numeric.",
      class = "whep_harmonize_invalid_input",
      call = call
    )
  }
  if (require_num_year) {
    yr <- data[["year"]]
    if (!(is.numeric(yr) || (is.logical(yr) && all(is.na(yr))))) {
      cli::cli_abort(
        "Column {.val year} in {.arg data} must be numeric.",
        class = "whep_harmonize_invalid_input",
        call = call
      )
    }
  }
  invisible(NULL)
}

.harmonize_extra_names <- function(
  data,
  grouping_cols,
  call = rlang::caller_env()
) {
  if (length(grouping_cols) == 0L) {
    return(character(0L))
  }
  dot_nms <- names(grouping_cols)
  if (!is.null(dot_nms) && any(nzchar(dot_nms))) {
    cli::cli_abort(
      "Cannot rename grouping columns in {.arg ...}.",
      class = "whep_harmonize_invalid_input",
      call = call
    )
  }
  simple_quo <- vapply(
    grouping_cols,
    function(q) {
      rlang::quo_is_symbol(q) || rlang::is_string(rlang::quo_get_expr(q))
    },
    logical(1L)
  )
  if (all(simple_quo)) {
    nms <- vapply(grouping_cols, rlang::as_name, character(1L))
    missing_cols <- setdiff(nms, names(data))
    if (length(missing_cols) > 0L) {
      cli::cli_abort(
        "Grouping column{?s} not found in {.arg data}: {.val {missing_cols}}.",
        class = "whep_harmonize_invalid_input",
        call = call
      )
    }
    return(unique(nms))
  }
  idx_tbl <- tibble::new_tibble(
    as.list(stats::setNames(seq_along(data), names(data))),
    nrow = 1L
  )
  selected <- rlang::try_fetch(
    dplyr::select(idx_tbl, !!!grouping_cols),
    error = function(cnd) {
      cli::cli_abort(
        "Invalid grouping column selection in {.arg ...}.",
        class = "whep_harmonize_invalid_input",
        parent = cnd,
        call = call
      )
    }
  )
  col_idx <- as.integer(unlist(selected, use.names = FALSE))
  orig_nms <- names(data)[col_idx]
  if (!identical(names(selected), orig_nms)) {
    cli::cli_abort(
      "Cannot rename grouping columns in {.arg ...}.",
      class = "whep_harmonize_invalid_input",
      call = call
    )
  }
  unique(orig_nms)
}

.harmonize_validate_extra <- function(
  extra_names,
  forbidden,
  call = rlang::caller_env()
) {
  bad <- intersect(extra_names, forbidden)
  if (length(bad) > 0L) {
    cli::cli_abort(
      "Cannot use reserved column{?s} {.val {bad}} in {.arg ...}.",
      class = "whep_harmonize_invalid_input",
      call = call
    )
  }
  setdiff(extra_names, c("item_code_harm", "year"))
}

.harmonize_dt_to_tibble <- function(dt) {
  tibble::new_tibble(.subset(dt, seq_along(dt)), nrow = nrow(dt))
}

.harmonize_tmp_name <- function(base, taken) {
  nm <- base
  while (nm %in% taken) {
    nm <- paste0(".", nm)
  }
  nm
}

.harmonize_share_col <- function(taken) {
  nm <- "..whep_val_share"
  while (nm %in% taken || paste0("source_", nm) %in% taken) {
    nm <- paste0(".", nm)
  }
  nm
}

.harmonize_has_na_row <- function(tbl, cols) {
  if (nrow(tbl) == 0L || length(cols) == 0L) {
    return(logical(nrow(tbl)))
  }
  Reduce(
    `|`,
    lapply(cols, function(nm) is.na(tbl[[nm]])),
    init = logical(nrow(tbl))
  )
}

.harmonize_match_no_na <- function(x_tbl, y_tbl) {
  cols <- names(x_tbl)
  x_na <- .harmonize_has_na_row(x_tbl, cols)
  y_na <- .harmonize_has_na_row(y_tbl, cols)
  if (!any(x_na) && !any(y_na)) {
    return(vctrs::vec_match(x_tbl, y_tbl))
  }
  out <- rep.int(NA_integer_, nrow(x_tbl))
  x_ok <- which(!x_na)
  y_ok <- which(!y_na)
  if (length(x_ok) == 0L || length(y_ok) == 0L) {
    return(out)
  }
  m <- vctrs::vec_match(
    vctrs::vec_slice(x_tbl, x_ok),
    vctrs::vec_slice(y_tbl, y_ok)
  )
  hit <- which(!is.na(m))
  if (length(hit) > 0L) {
    out[x_ok[hit]] <- y_ok[m[hit]]
  }
  out
}

# Identify 1:n groups with full year presence and abort on incomplete ones.
# Since `df_simple` is unique on `(item_code_harm, year, extra_names)` and
# `dt_groups` is unique on `(item, item_code_harm, extra_names)`, every matched
# row in their join is a distinct member of `item`'s target set, so full
# presence is equivalent to `obs_n == expected_n`.
.find_group_year_presence_dt <- function(
  df_simple,
  dt_groups,
  grp_item_cols,
  extra_names
) {
  taken <- unique(c("item", "item_code_harm", "year", extra_names))
  exp_col <- .harmonize_tmp_name("..whep_exp_n", taken)
  obs_col <- .harmonize_tmp_name("..whep_obs_n", taken)
  expected <- dt_groups[,
    stats::setNames(list(.N), exp_col),
    by = grp_item_cols
  ]
  iy_cols <- unique(c("item", "year", extra_names))
  join_cols <- unique(c("item_code_harm", extra_names))

  if (nrow(df_simple) == 0L) {
    .abort_incomplete_harm_groups(expected[["item"]])
  }
  simp_cols <- unique(c("item_code_harm", "year", extra_names))
  simp_ok <- is.finite(df_simple[["year"]]) &
    !.harmonize_has_na_row(df_simple, join_cols)
  if (!any(simp_ok)) {
    .abort_incomplete_harm_groups(expected[["item"]])
  }
  simp_idx <- which(simp_ok)
  simp_keys <- data.table::setDT(
    lapply(
      stats::setNames(simp_cols, simp_cols),
      function(nm) df_simple[[nm]][simp_idx]
    )
  )
  grp_ok <- !.harmonize_has_na_row(dt_groups, unique(c("item", join_cols)))
  if (!any(grp_ok)) {
    .abort_incomplete_harm_groups(expected[["item"]])
  }
  dt_groups_ok <- dt_groups[which(grp_ok)]
  joined <- merge(
    simp_keys,
    dt_groups_ok,
    by = join_cols,
    allow.cartesian = TRUE,
    sort = FALSE
  )
  if (nrow(joined) == 0L) {
    .abort_incomplete_harm_groups(expected[["item"]])
  }
  obs <- joined[, stats::setNames(list(.N), obs_col), by = iy_cols]
  exp_idx <- .harmonize_match_no_na(
    .harmonize_dt_to_tibble(obs[, grp_item_cols, with = FALSE]),
    .harmonize_dt_to_tibble(expected[, grp_item_cols, with = FALSE])
  )
  keep <- which(
    !is.na(exp_idx) & obs[[obs_col]] == expected[[exp_col]][exp_idx]
  )
  gyp <- obs[keep, iy_cols, with = FALSE]
  present_grps <- unique(gyp[, grp_item_cols, with = FALSE])
  missing_mask <- is.na(.harmonize_match_no_na(
    .harmonize_dt_to_tibble(expected[, grp_item_cols, with = FALSE]),
    .harmonize_dt_to_tibble(present_grps)
  ))
  if (any(missing_mask)) {
    .abort_incomplete_harm_groups(expected[["item"]][missing_mask])
  }
  gyp
}

.abort_incomplete_harm_groups <- function(items) {
  formatted_rows <- paste0(items)
  safe_rows <- gsub(
    "}",
    "}}",
    gsub("{", "{{", formatted_rows, fixed = TRUE),
    fixed = TRUE
  )
  msg <- c(
    "x" = "ERROR: Incomplete 1:n groups detected",
    "i" = "Revise following groups to ensure items have data for all years:"
  )
  cli::cli_abort(
    c(msg, stats::setNames(safe_rows, rep("*", length(safe_rows)))),
    class = "whep_harmonize_incomplete_group"
  )
}

# Compute start and end year bounds for each items group.
.find_year_bounds_dt <- function(gyp, dt_1n, grp_item_cols, extra_names, tmp) {
  iy_cols <- unique(c("item", "year", extra_names))
  dt_1n_fin <- dt_1n[is.finite(dt_1n[["year"]]), iy_cols, with = FALSE]
  yr_all <- data.table::rbindlist(
    list(gyp, dt_1n_fin),
    use.names = TRUE
  )
  y_min <- yr_all[,
    lapply(.SD, min, na.rm = TRUE),
    by = grp_item_cols,
    .SDcols = "year"
  ]
  y_max <- yr_all[,
    lapply(.SD, max, na.rm = TRUE),
    by = grp_item_cols,
    .SDcols = "year"
  ]
  data.table::setnames(y_min, "year", tmp[["start"]])
  data.table::set(y_min, j = tmp[["end"]], value = y_max[["year"]])
  y_min
}

.harmonize_expand_years <- function(dt_groups, sy, ey) {
  span <- as.double(ey) - as.double(sy)
  if (
    any(!is.finite(span)) ||
      any(span < 0) ||
      any(span >= .Machine$integer.max) ||
      sum(floor(span) + 1) > .Machine$integer.max
  ) {
    cli::cli_abort(
      "Year range for 1:n harmonization exceeds supported integer span.",
      class = "whep_harmonize_year_span"
    )
  }
  if (all(sy == floor(sy)) && all(ey == floor(ey))) {
    n_yrs <- as.integer(span) + 1L
    rep_idx <- rep.int(seq_len(nrow(dt_groups)), n_yrs)
    yr_vec <- rep.int(as.double(sy), n_yrs) + sequence(n_yrs, from = 0L)
  } else {
    yr_list <- Map(seq, sy, ey)
    n_yrs <- lengths(yr_list)
    rep_idx <- rep.int(seq_len(nrow(dt_groups)), n_yrs)
    yr_vec <- as.numeric(unlist(yr_list, use.names = FALSE))
  }
  dt <- dt_groups[rep_idx]
  data.table::set(dt, j = "year", value = yr_vec)
  dt
}

# Calculate value shares for complex 1:n harmonizations.
.calc_complex_shares_dt <- function(
  dt_groups,
  df_simple,
  year_bounds,
  extra_names,
  tmp
) {
  grp_item_cols <- unique(c("item", extra_names))
  share_col <- tmp[["share"]]
  b_idx <- .harmonize_match_no_na(
    .harmonize_dt_to_tibble(dt_groups[, grp_item_cols, with = FALSE]),
    .harmonize_dt_to_tibble(year_bounds[, grp_item_cols, with = FALSE])
  )
  sy <- year_bounds[[tmp[["start"]]]][b_idx]
  ey <- year_bounds[[tmp[["end"]]]][b_idx]
  dt <- .harmonize_expand_years(dt_groups, sy, ey)

  join_cols <- unique(c("year", "item_code_harm", extra_names))
  s_idx <- .harmonize_match_no_na(
    .harmonize_dt_to_tibble(dt[, join_cols, with = FALSE]),
    tibble::new_tibble(
      unclass(df_simple)[join_cols],
      nrow = nrow(df_simple)
    )
  )
  val_vec <- as.double(df_simple[["value"]][s_idx])

  iy_cols <- unique(c("item", "year", extra_names))
  iy_grp <- vctrs::vec_group_id(
    .harmonize_dt_to_tibble(dt[, iy_cols, with = FALSE])
  )
  tot_val <- unname(
    rowsum(val_vec, iy_grp, reorder = FALSE, na.rm = TRUE)[, 1L][iy_grp]
  )
  bad_obs <- is.infinite(val_vec) | is.nan(val_vec)
  if (any(bad_obs)) {
    bad_grp <- unname(
      rowsum(as.integer(bad_obs), iy_grp, reorder = FALSE)[, 1L][iy_grp]
    ) >
      0L
  } else {
    bad_grp <- logical(length(val_vec))
  }
  undef_share <- bad_grp | !is.finite(tot_val) | tot_val == 0
  val_share <- val_vec / tot_val
  if (any(undef_share)) {
    val_share[undef_share] <- NA_real_
  }
  data.table::set(dt, j = share_col, value = val_share)

  filled <- fill_linear(
    dt,
    !!rlang::sym(share_col),
    year,
    .by = unique(c("item", "item_code_harm", extra_names)),
    .copy = FALSE
  )
  vs <- filled[[share_col]]
  vs[!is.finite(vs)] <- NA_real_
  iy_grp2 <- vctrs::vec_group_id(
    tibble::new_tibble(unclass(filled)[iy_cols], nrow = nrow(filled))
  )
  sh_sum <- unname(
    rowsum(vs, iy_grp2, reorder = FALSE, na.rm = TRUE)[, 1L][iy_grp2]
  )
  pos <- which(is.finite(sh_sum) & sh_sum > 0)
  if (length(pos) > 0L) {
    vs[pos] <- vs[pos] / sh_sum[pos]
  }
  filled[[share_col]] <- vs
  out_cols <- unique(c(
    "item",
    "item_code_harm",
    "year",
    share_col,
    extra_names
  ))
  filled[, out_cols, drop = FALSE]
}

# Apply computed shares and return harmonized series.
.calc_return_harm_int_dt <- function(
  dt_1n,
  complex_shares,
  df_simple,
  extra_names,
  share_col
) {
  join_cols <- unique(c("item", "item_code_harm", "year", extra_names))
  yr_1n <- as.numeric(dt_1n[["year"]])
  left_k <- lapply(
    stats::setNames(join_cols, join_cols),
    function(nm) if (nm == "year") yr_1n else dt_1n[[nm]]
  )
  sh_idx <- .harmonize_match_no_na(
    tibble::new_tibble(left_k, nrow = nrow(dt_1n)),
    tibble::new_tibble(
      unclass(complex_shares)[join_cols],
      nrow = nrow(complex_shares)
    )
  )
  split_val <- dt_1n[["value"]] * complex_shares[[share_col]][sh_idx]

  bad <- which(!is.finite(split_val))
  if (length(bad) > 0L) {
    unusable_cols <- unique(c("item_code_harm", "year", extra_names))
    unusable <- tibble::new_tibble(
      lapply(
        stats::setNames(unusable_cols, unusable_cols),
        function(nm) if (nm == "year") yr_1n[bad] else dt_1n[[nm]][bad]
      ),
      nrow = length(bad)
    )
    .warn_unusable_splits(unusable, extra_names)
    good <- which(is.finite(split_val))
  } else {
    good <- seq_len(nrow(dt_1n))
  }

  out_key_cols <- unique(c("item_code", "year", extra_names))
  split_list <- lapply(
    stats::setNames(out_key_cols, out_key_cols),
    function(nm) {
      if (nm == "item_code") {
        dt_1n[["item_code_harm"]][good]
      } else if (nm == "year") {
        yr_1n[good]
      } else {
        dt_1n[[nm]][good]
      }
    }
  )
  split_list[["value"]] <- as.double(split_val[good])
  split_dt <- data.table::setDT(split_list)

  simp_list <- lapply(
    stats::setNames(out_key_cols, out_key_cols),
    function(nm) {
      if (nm == "item_code") {
        df_simple[["item_code_harm"]]
      } else if (nm == "year") {
        as.numeric(df_simple[["year"]])
      } else {
        df_simple[[nm]]
      }
    }
  )
  simp_list[["value"]] <- as.double(df_simple[["value"]])
  simp_dt <- data.table::setDT(simp_list)

  combined <- data.table::rbindlist(list(split_dt, simp_dt), use.names = TRUE)
  agg <- combined[,
    lapply(.SD, sum),
    by = out_key_cols,
    .SDcols = "value"
  ]
  .harmonize_dt_to_tibble(agg)
}

.warn_unusable_splits <- function(unusable, grouping_names) {
  affected <- cli::cli_vec(
    .format_unusable_cells(unusable, grouping_names),
    style = list("vec-trunc" = 5)
  )
  cli::cli_warn(
    c(
      "!" = "Dropping {nrow(unusable)} 1:n contribution{?s} with no
        usable value.",
      "i" = "Either the value or its value share is missing, so the
        split cannot be computed. Observed {.val simple} values in the
        affected cells are kept.",
      "*" = "Affected: {affected}."
    ),
    class = "whep_harmonize_unusable_split"
  )
}

# Label the harmonized cells of unvaluable 1:n contributions
#
# Build one `"<item_code_harm> (<year>)"` label per affected cell,
# extended with the values of any additional grouping columns.
.format_unusable_cells <- function(unusable, grouping_names) {
  cells <- unusable |>
    dplyr::distinct(dplyr::pick(
      "item_code_harm",
      "year",
      dplyr::all_of(grouping_names)
    ))
  extra <- cells |>
    dplyr::select(dplyr::all_of(grouping_names)) |>
    purrr::imap(function(val, nm) paste0(", ", nm, " ", val)) |>
    purrr::reduce(paste0, .init = "")

  paste0(cells$item_code_harm, " (", cells$year, extra, ")")
}
