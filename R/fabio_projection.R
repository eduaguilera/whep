# Boundary-2 FABIO region projection (whep#1674, whep#680).
#
# Projects a polity-keyed table onto FABIO's `polity_area_code` export buckets
# strictly at the export boundary:
#   - 999 (Rest of World) for FABIO's RoW member polities,
#   - 206 (Sudan former) for `SUD-1956-2011`, `SDN-2011-2025`, `SSD-2011-2025`,
#     and `F206-2011-2025`,
#   - 238 (Ethiopia) for `ETH-1952-1993` and `ETH-1993-2025`,
#   - each polity's own `area_code` otherwise.
#
# Reads `fabio_code` from `whep::polity_area_crosswalk` directly; internal
# computation runs at full native `polity_code` resolution (Policies 2 & 3).

.project_to_fabio_regions <- function(
  df,
  value_cols = NULL,
  polity_col = "polity_code",
  year_col = "year"
) {
  active_year <- .validate_fabio_proj_args(df, value_cols, polity_col, year_col)
  lookup <- .fabio_region_lookup()
  out <- .fabio_as_tibble(df)
  idx <- match(as.character(out[[polity_col]]), lookup$polity_code)
  out[["polity_area_code"]] <- lookup$polity_area_code[idx]

  if (is.null(value_cols)) {
    return(whep_carry_access(out, df))
  }

  other_cols <- setdiff(
    names(out),
    c("polity_area_code", active_year, polity_col, value_cols)
  )
  group_cols <- c("polity_area_code", active_year, other_cols)
  out |>
    dplyr::summarise(
      dplyr::across(dplyr::all_of(value_cols), .sum_conserving_na),
      .by = dplyr::all_of(group_cols)
    ) |>
    whep_carry_access(df)
}

.fabio_as_tibble <- function(x) {
  out <- tibble::new_tibble(.subset(x, seq_along(x)), nrow = nrow(x))
  whep_carry_access(out, x)
}

.validate_fabio_proj_args <- function(df, value_cols, polity_col, year_col) {
  if (!is.data.frame(df)) {
    cli::cli_abort("{.arg df} must be a data frame.")
  }
  dups <- unique(names(df)[duplicated(names(df))])
  if (length(dups) > 0L) {
    cli::cli_abort(
      "{.arg df} contains duplicate column{?s}: {.field {dups}}."
    )
  }
  if (!rlang::is_string(polity_col) || !rlang::has_name(df, polity_col)) {
    cli::cli_abort(
      "Column {.field {polity_col}} is required for FABIO projection.",
      class = "whep_missing_polity_key"
    )
  }
  if (!is.atomic(df[[polity_col]])) {
    cli::cli_abort("Column {.field {polity_col}} must be an atomic vector.")
  }
  active_year <- NULL
  if (!is.null(year_col)) {
    if (!rlang::is_string(year_col)) {
      cli::cli_abort("{.arg year_col} must be a single column name or NULL.")
    }
    if (rlang::has_name(df, year_col)) {
      active_year <- year_col
    } else if (!identical(year_col, "year")) {
      cli::cli_abort(
        "Column {.field {year_col}} is not present in {.arg df}."
      )
    }
  }
  if (!is.null(active_year) && identical(polity_col, active_year)) {
    cli::cli_abort(
      "{.arg polity_col} and {.arg year_col} must name distinct columns."
    )
  }
  if (!is.null(value_cols)) {
    if (
      !is.character(value_cols) ||
        length(value_cols) == 0L ||
        anyNA(value_cols) ||
        any(!nzchar(value_cols))
    ) {
      cli::cli_abort(
        "{.arg value_cols} must be a non-empty character vector or NULL."
      )
    }
    dup_vals <- unique(value_cols[duplicated(value_cols)])
    if (length(dup_vals) > 0L) {
      cli::cli_abort(
        "{.arg value_cols} contains duplicate column{?s}: {.field {dup_vals}}."
      )
    }
    key_overlap <- intersect(
      value_cols,
      c(polity_col, active_year, "polity_area_code")
    )
    if (length(key_overlap) > 0L) {
      cli::cli_abort(
        "{.arg value_cols} cannot overlap key column{?s}:
         {.field {key_overlap}}."
      )
    }
    missing_vals <- value_cols[!rlang::has_name(df, value_cols)]
    if (length(missing_vals) > 0L) {
      cli::cli_abort(
        "Value column{?s} {.field {missing_vals}} {?is/are} missing from
         {.arg df}."
      )
    }
    non_num <- value_cols[
      !vapply(.subset(df, value_cols), is.numeric, logical(1L))
    ]
    if (length(non_num) > 0L) {
      cli::cli_abort(
        "Value column{?s} {.field {non_num}} must be numeric."
      )
    }
  }
  active_year
}

.fabio_region_lookup <- function(crosswalk = whep::polity_area_crosswalk) {
  if (!is.data.frame(crosswalk)) {
    cli::cli_abort("{.arg crosswalk} must be a data frame.")
  }
  cw <- .fabio_as_tibble(crosswalk)
  if (!rlang::has_name(cw, "polity_code")) {
    cli::cli_abort(
      "{.arg crosswalk} must contain column {.field polity_code}."
    )
  }
  has_fabio <- rlang::has_name(cw, "fabio_code") &&
    rlang::has_name(cw, "area_code")
  if (!has_fabio && !rlang::has_name(cw, "polity_area_code")) {
    cli::cli_abort(
      "{.arg crosswalk} must contain {.field fabio_code} and {.field area_code},
       or {.field polity_area_code}."
    )
  }
  target <- if (has_fabio) {
    dplyr::coalesce(as.integer(cw$fabio_code), as.integer(cw$area_code))
  } else {
    as.integer(cw$polity_area_code)
  }
  keep <- !is.na(cw$polity_code) & !is.na(target)
  pairs <- tibble::tibble(
    polity_code = as.character(cw$polity_code[keep]),
    polity_area_code = target[keep]
  )
  # Retain the combined-Sudan aggregate projection when the shipped crosswalk
  # carries Sudan's FABIO bucket 206 (`F206-2011-2025` is retired from the
  # unfolded crosswalk itself, Policy 2).
  if (
    has_fabio &&
      "SUD-1956-2011" %in% pairs$polity_code &&
      !"F206-2011-2025" %in% pairs$polity_code
  ) {
    pairs <- dplyr::bind_rows(
      pairs,
      tibble::tibble(polity_code = "F206-2011-2025", polity_area_code = 206L)
    )
  }
  pairs <- pairs[!duplicated(pairs), , drop = FALSE]
  dup <- unique(pairs$polity_code[duplicated(pairs$polity_code)])
  if (length(dup) > 0L) {
    cli::cli_abort(c(
      "{.field polity_area_crosswalk} maps {length(dup)}
       polit{?y/ies} to more than one FABIO {.field polity_area_code}.",
      "x" = "Ambiguous: {.val {dup}}."
    ))
  }
  whep_carry_access(pairs, crosswalk)
}

.sum_conserving_na <- function(x) {
  if (all(is.na(x))) {
    if (is.double(x) && any(is.nan(x))) {
      return(NaN)
    }
    return(x[1L])
  }
  sum(x, na.rm = TRUE)
}
