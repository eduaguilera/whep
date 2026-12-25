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
  grouping_cols <- rlang::enquos(...)
  extra_names <- .harmonize_extra_names(data, grouping_cols)
  by_cols <- unique(c("item_code_harm", "year", extra_names))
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
  cols <- c(by_cols, "value")
  dt <- data.table::setDT(
    lapply(stats::setNames(cols, cols), function(nm) data[[nm]][keep])
  )
  agg <- dt[, lapply(.SD, sum, na.rm = TRUE), by = by_cols, .SDcols = "value"]
  out <- tibble::new_tibble(as.list(agg), nrow = nrow(agg))
  whep_carry_access(out, data)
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
  grouping_cols <- rlang::enquos(...)
  extra_names <- .harmonize_extra_names(data, grouping_cols)
  df_simple <- harmonize_simple(data, ...)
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

  gyp <- .find_group_year_presence_dt(
    df_simple,
    dt_groups,
    grp_item_cols,
    extra_names
  )
  year_bounds <- .find_year_bounds_dt(gyp, dt_1n, grp_item_cols, extra_names)
  complex_shares <- .calc_complex_shares_dt(
    dt_groups,
    df_simple,
    year_bounds,
    grp_item_cols,
    extra_names
  )

  .calc_return_harm_int_dt(
    dt_1n,
    complex_shares,
    df_simple,
    extra_names,
    data
  )
}

.harmonize_extra_names <- function(data, grouping_cols) {
  if (length(grouping_cols) == 0L) {
    return(character(0L))
  }
  simple_quo <- vapply(
    grouping_cols,
    function(q) {
      rlang::quo_is_symbol(q) || rlang::is_string(rlang::quo_get_expr(q))
    },
    logical(1L)
  )
  if (all(simple_quo)) {
    return(vapply(grouping_cols, rlang::as_name, character(1L)))
  }
  names(dplyr::select(data[0L, , drop = FALSE], !!!grouping_cols))
}

# Identify 1:n groups with full year presence and abort on incomplete ones.
# Since `df_simple` is unique on `(item_code_harm, year, extra_names)` and
# `dt_groups` is unique on `(item, item_code_harm, extra_names)`, every matched
# row in their join is a distinct member of `item`'s target set, so full
# presence is equivalent to `.obs_n == .expected_n`.
.find_group_year_presence_dt <- function(
  df_simple,
  dt_groups,
  grp_item_cols,
  extra_names
) {
  expected <- dt_groups[, list(.expected_n = .N), by = grp_item_cols]
  iy_cols <- unique(c("item", "year", extra_names))
  join_cols <- unique(c("item_code_harm", extra_names))

  if (nrow(df_simple) == 0L) {
    .abort_incomplete_harm_groups(expected[["item"]])
  }
  simp_keys <- data.table::setDT(
    lapply(
      stats::setNames(
        unique(c("item_code_harm", "year", extra_names)),
        unique(c("item_code_harm", "year", extra_names))
      ),
      function(nm) df_simple[[nm]]
    )
  )
  joined <- merge(
    simp_keys,
    dt_groups,
    by = join_cols,
    allow.cartesian = TRUE,
    sort = FALSE
  )
  if (nrow(joined) == 0L) {
    .abort_incomplete_harm_groups(expected[["item"]])
  }
  obs <- joined[, list(.obs_n = .N), by = iy_cols]
  exp_idx <- vctrs::vec_match(
    tibble::new_tibble(
      as.list(obs[, grp_item_cols, with = FALSE]),
      nrow = nrow(obs)
    ),
    tibble::new_tibble(
      as.list(expected[, grp_item_cols, with = FALSE]),
      nrow = nrow(expected)
    )
  )
  keep <- which(obs[[".obs_n"]] == expected[[".expected_n"]][exp_idx])
  gyp <- obs[keep, iy_cols, with = FALSE]
  present_grps <- unique(gyp[, grp_item_cols, with = FALSE])
  missing_mask <- !vctrs::vec_in(
    tibble::new_tibble(
      as.list(expected[, grp_item_cols, with = FALSE]),
      nrow = nrow(expected)
    ),
    tibble::new_tibble(
      as.list(present_grps),
      nrow = nrow(present_grps)
    )
  )
  if (any(missing_mask)) {
    .abort_incomplete_harm_groups(expected[["item"]][missing_mask])
  }
  gyp
}

.abort_incomplete_harm_groups <- function(items) {
  formatted_rows <- paste0(items)
  msg <- c(
    "x" = "ERROR: Incomplete 1:n groups detected",
    "i" = "Revise following groups to ensure items have data for all years:"
  )
  cli::cli_abort(c(
    msg,
    stats::setNames(formatted_rows, rep("*", length(formatted_rows)))
  ))
}

# Compute start and end year bounds for each items group.
.find_year_bounds_dt <- function(gyp, dt_1n, grp_item_cols, extra_names) {
  iy_cols <- unique(c("item", "year", extra_names))
  yr_all <- data.table::rbindlist(
    list(gyp, dt_1n[, iy_cols, with = FALSE]),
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
  data.table::setnames(y_min, "year", "start_year")
  data.table::set(y_min, j = "end_year", value = y_max[["year"]])
  y_min
}

# Calculate value shares for complex 1:n harmonizations.
.calc_complex_shares_dt <- function(
  dt_groups,
  df_simple,
  year_bounds,
  grp_item_cols,
  extra_names
) {
  b_idx <- vctrs::vec_match(
    tibble::new_tibble(
      as.list(dt_groups[, grp_item_cols, with = FALSE]),
      nrow = nrow(dt_groups)
    ),
    tibble::new_tibble(
      as.list(year_bounds[, grp_item_cols, with = FALSE]),
      nrow = nrow(year_bounds)
    )
  )
  sy <- year_bounds[["start_year"]][b_idx]
  ey <- year_bounds[["end_year"]][b_idx]
  if (all(sy == floor(sy)) && all(ey == floor(ey))) {
    n_yrs <- as.integer(ey - sy) + 1L
    rep_idx <- rep.int(seq_len(nrow(dt_groups)), n_yrs)
    yr_vec <- as.numeric(sequence(n_yrs, from = as.integer(sy)))
  } else {
    yr_list <- Map(seq, sy, ey)
    n_yrs <- lengths(yr_list)
    rep_idx <- rep.int(seq_len(nrow(dt_groups)), n_yrs)
    yr_vec <- as.numeric(unlist(yr_list, use.names = FALSE))
  }
  dt <- dt_groups[rep_idx]
  data.table::set(dt, j = "year", value = yr_vec)

  join_cols <- unique(c("year", "item_code_harm", extra_names))
  s_idx <- vctrs::vec_match(
    tibble::new_tibble(
      as.list(dt[, join_cols, with = FALSE]),
      nrow = nrow(dt)
    ),
    tibble::new_tibble(
      unclass(df_simple)[join_cols],
      nrow = nrow(df_simple)
    )
  )
  val_vec <- as.double(df_simple[["value"]][s_idx])

  iy_cols <- unique(c("item", "year", extra_names))
  iy_grp <- vctrs::vec_group_id(
    tibble::new_tibble(
      as.list(dt[, iy_cols, with = FALSE]),
      nrow = nrow(dt)
    )
  )
  tot_val <- unname(
    rowsum(val_vec, iy_grp, reorder = FALSE, na.rm = TRUE)[, 1L][iy_grp]
  )
  data.table::set(dt, j = "value_share", value = val_vec / tot_val)

  filled <- fill_linear(
    dt,
    value_share,
    year,
    .by = unique(c("item", "item_code_harm", extra_names)),
    .copy = FALSE
  )
  vs <- filled[["value_share"]]
  iy_grp2 <- vctrs::vec_group_id(
    tibble::new_tibble(unclass(filled)[iy_cols], nrow = nrow(filled))
  )
  sh_sum <- unname(
    rowsum(vs, iy_grp2, reorder = FALSE, na.rm = TRUE)[, 1L][iy_grp2]
  )
  pos <- which(sh_sum > 0)
  if (length(pos) > 0L) {
    vs[pos] <- vs[pos] / sh_sum[pos]
  }
  filled[["value_share"]] <- vs
  out_cols <- unique(c(
    "item",
    "item_code_harm",
    "year",
    "value_share",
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
  data
) {
  join_cols <- unique(c("item", "item_code_harm", "year", extra_names))
  yr_1n <- as.numeric(dt_1n[["year"]])
  left_k <- lapply(
    stats::setNames(join_cols, join_cols),
    function(nm) if (nm == "year") yr_1n else dt_1n[[nm]]
  )
  sh_idx <- vctrs::vec_match(
    tibble::new_tibble(left_k, nrow = nrow(dt_1n)),
    tibble::new_tibble(
      unclass(complex_shares)[join_cols],
      nrow = nrow(complex_shares)
    )
  )
  split_val <- dt_1n[["value"]] * complex_shares[["value_share"]][sh_idx]

  bad <- which(is.na(split_val))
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
    good <- which(!is.na(split_val))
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
  split_list[["value"]] <- split_val[good]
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
  out <- tibble::new_tibble(as.list(agg), nrow = nrow(agg))
  whep_carry_access(out, data)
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
    purrr::imap(~ paste0(", ", .y, " ", .x)) |>
    purrr::reduce(paste0, .init = "")

  paste0(cells$item_code_harm, " (", cells$year, extra, ")")
}

# Convert quosures to character column names
#
# Convert a list of quosures (from
# `rlang::enquos()`) to a character vector of column names.
.group_names <- function(grouping_cols) {
  purrr::map_chr(grouping_cols, rlang::as_name)
}

# Build character vector for joins and .by helpers
#
# Create a character vector combining provided prefixes
# and the names from quosures for use in joins, `.by`, `select` or
# complete.
.group_by_chars <- function(..., grouping_cols) {
  c(..., .group_names(grouping_cols))
}
