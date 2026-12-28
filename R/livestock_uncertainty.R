#' Calculate uncertainty bounds for livestock emissions.
#'
#' @description
#' Applies IPCC uncertainty ranges to emission estimates.
#' Multipliers sourced from `uncertainty_ranges` table
#' (no hardcoded values).
#'
#' @param data Dataframe with emission columns from
#'   `calculate_livestock_emissions()`.
#'
#' @return Dataframe with added `_lower` and `_upper` columns
#'   for each emission estimate.
#' @export
#'
#' @examples
#' tibble::tibble(
#'   species = "Dairy Cattle",
#'   cohort = "Adult Female",
#'   heads = 1000,
#'   weight = 600,
#'   diet_quality = "High",
#'   milk_yield_kg_day = 20
#' ) |>
#'   calculate_livestock_emissions() |>
#'   calculate_uncertainty_bounds() |>
#'   dplyr::select(species, cohort, heads,
#'     enteric_ch4_tier2, enteric_ch4_tier2_lower,
#'     enteric_ch4_tier2_upper, manure_ch4_tier2,
#'     manure_ch4_tier2_lower, manure_ch4_tier2_upper)
calculate_uncertainty_bounds <- function(data) {
  if (!is.data.frame(data)) {
    cli::cli_abort(
      "{.arg data} must be a data frame, not {.obj_type_friendly {data}}."
    )
  }
  orig_data <- data
  data <- .unc_as_clean_tibble(data)
  unc <- uncertainty_ranges

  emis_cols <- .get_emission_columns(data)

  if (length(emis_cols) == 0L) {
    cli::cli_warn(
      "No emission columns found. \\
       Run {.fun calculate_livestock_emissions} first."
    )
    return(whep_carry_access(data, orig_data))
  }

  .validate_emission_cols(data, emis_cols)

  out <- purrr::reduce(
    emis_cols,
    \(tbl, col_info) {
      bounds <- .get_uncertainty_bounds(unc, col_info$param)
      vals <- tbl[[col_info$col]]
      tbl[[paste0(col_info$col, "_lower")]] <- vals * bounds$lower
      tbl[[paste0(col_info$col, "_upper")]] <- vals * bounds$upper
      tbl
    },
    .init = data
  )
  whep_carry_access(out, orig_data)
}

# Private helpers ----

#' Convert non-tibble frames to clean tibbles without selfref leaks.
#' @noRd
.unc_as_clean_tibble <- function(data) {
  orig <- data
  if (data.table::is.data.table(data)) {
    data <- data.table::copy(data)
    out <- tibble::new_tibble(
      .subset(data, seq_along(data)),
      nrow = nrow(data)
    )
    return(whep_carry_access(out, orig))
  }
  if (!tibble::is_tibble(data)) {
    out <- tibble::new_tibble(
      .subset(data, seq_along(data)),
      nrow = nrow(data)
    )
    return(whep_carry_access(out, orig))
  }
  if (!is.null(attr(data, ".internal.selfref"))) {
    attr(data, ".internal.selfref") <- NULL
  }
  data
}

#' Check that matched emission columns are numeric (or all-NA placeholders).
#' @noRd
.validate_emission_cols <- function(data, emis_cols) {
  for (col_info in emis_cols) {
    col <- col_info$col
    vals <- data[[col]]
    is_na_lgl <- is.logical(vals) && all(is.na(vals))
    if (!is.numeric(vals) && !is_na_lgl) {
      cli::cli_abort(
        "Emission column {.field {col}} must be numeric, not
         {.obj_type_friendly {vals}}."
      )
    }
  }
  invisible(TRUE)
}

#' Map emission columns to uncertainty parameters.
#' @noRd
.get_emission_columns <- function(data) {
  if (!is.data.frame(data)) {
    cli::cli_abort(
      "{.arg data} must be a data frame, not {.obj_type_friendly {data}}."
    )
  }
  col_map <- list(
    list(col = "enteric_ch4_tier1", param = "Ym"),
    list(col = "enteric_ch4_tier2", param = "Ym"),
    list(col = "manure_ch4_tier1", param = "MCF"),
    list(col = "manure_ch4_tier2", param = "MCF"),
    list(col = "manure_n2o_direct", param = "EF_N2O"),
    list(col = "manure_n2o_indirect", param = "EF_N2O"),
    list(col = "manure_n2o_direct_pasture", param = "EF_N2O"),
    list(col = "manure_n2o_indirect_pasture", param = "EF_N2O"),
    list(col = "manure_n2o_total", param = "EF_N2O")
  )

  purrr::keep(col_map, \(x) x$col %in% names(data))
}

#' Get lower/upper multipliers from uncertainty table.
#' @noRd
.get_uncertainty_bounds <- function(unc, param) {
  req <- c("parameter", "lower_mult", "upper_mult")
  if (!is.data.frame(unc)) {
    cli::cli_abort(
      "{.arg unc} must be a data frame, not {.obj_type_friendly {unc}}."
    )
  }
  missing_cols <- req[!rlang::has_name(unc, req)]
  if (length(missing_cols) > 0L) {
    cli::cli_abort(
      "{.arg unc} is missing required column{?s}: {.field {missing_cols}}."
    )
  }
  if (!rlang::is_string(param) || !nzchar(param)) {
    cli::cli_abort(
      "{.arg param} must be a single non-empty character string."
    )
  }

  params <- unc[["parameter"]]
  idx <- which(!is.na(params) & params == param)
  if (length(idx) == 0L) {
    cli::cli_abort(
      "No uncertainty bounds found for parameter {.val {param}}.",
      class = "whep_uncertainty_param_missing"
    )
  }
  if (length(idx) > 1L) {
    cli::cli_abort(
      "Duplicate uncertainty entries found for parameter {.val {param}}."
    )
  }

  lower <- unc[["lower_mult"]][idx]
  upper <- unc[["upper_mult"]][idx]
  if (
    !is.numeric(lower) ||
      !is.numeric(upper) ||
      !is.finite(lower) ||
      !is.finite(upper) ||
      lower < 0 ||
      lower > upper
  ) {
    cli::cli_abort(
      "Uncertainty multipliers for {.val {param}} must be finite non-negative
       numbers with {.field lower_mult} <= {.field upper_mult}."
    )
  }

  list(lower = lower, upper = upper)
}
