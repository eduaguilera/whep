# Global FBS/CBS trade-imbalance diagnostic (whep#1550, whep#1583).
#
# Non-mutating mechanical diagnostic that flags CBS commodities whose global
# imports and exports diverge beyond a ratio band or an absolute excess
# threshold, compares overlap-year seams against an earlier FBS vintage, and
# summarises per-element balance absorption for a target commodity (e.g. milk
# 2848). Alters no live build output.

.diagnose_fbs_trade_imbalance <- function(
  fbs_new,
  fbs_old = NULL,
  ratio_bounds = c(0.85, 1.15),
  excess_threshold = 1e6,
  overlap_years = .fbs_overlap_years()
) {
  .cbs_diag_validate_frame(fbs_new, "fbs_new")
  .cbs_diag_validate_bounds(ratio_bounds, excess_threshold)
  if (!is.null(fbs_old)) {
    .cbs_diag_validate_frame(fbs_old, "fbs_old")
    .cbs_diag_check_unit_match(fbs_new, fbs_old)
  }

  annual <- .cbs_diag_trade_annual(fbs_new, ratio_bounds, excess_threshold)
  if (nrow(annual) == 0L) {
    return(list(
      annual = .cbs_diag_empty_annual(!is.null(fbs_old)),
      items = .cbs_diag_empty_items(!is.null(fbs_old))
    ))
  }

  labels <- .cbs_diag_item_labels(fbs_new)
  items <- .cbs_diag_trade_items(annual, ratio_bounds, excess_threshold)

  if (!is.null(fbs_old)) {
    seams <- .cbs_diag_attach_seam(annual, items, fbs_old, overlap_years)
    annual <- seams$annual
    items <- seams$items
  }

  if (!is.null(labels)) {
    annual <- dplyr::left_join(annual, labels, by = "item_cbs_code") |>
      dplyr::relocate("item_cbs", .after = "item_cbs_code")
    items <- dplyr::left_join(items, labels, by = "item_cbs_code") |>
      dplyr::relocate("item_cbs", .after = "item_cbs_code")
  }

  list(
    annual = dplyr::arrange(annual, .data$item_cbs_code, .data$year),
    items = dplyr::arrange(items, dplyr::desc(abs(.data$mean_excess)))
  )
}

.diagnose_fbs_item_elements <- function(
  fbs_new,
  item_cbs_code,
  fbs_old = NULL,
  overlap_years = .fbs_overlap_years()
) {
  .cbs_diag_validate_frame(fbs_new, "fbs_new")
  if (
    !is.numeric(item_cbs_code) ||
      length(item_cbs_code) != 1L ||
      !is.finite(item_cbs_code)
  ) {
    cli::cli_abort(
      "{.arg item_cbs_code} must be a single finite integer code.",
      class = "whep_cbs_trade_diag_invalid_arg"
    )
  }
  code <- as.integer(item_cbs_code)
  if (!is.null(fbs_old)) {
    .cbs_diag_validate_frame(fbs_old, "fbs_old")
    .cbs_diag_check_unit_match(fbs_new, fbs_old)
  }

  new_long <- .cbs_diag_item_long(fbs_new, code)
  annual <- .cbs_diag_elements_wide(new_long)
  overlap_delta <- if (is.null(fbs_old)) {
    NULL
  } else {
    old_long <- .cbs_diag_item_long(fbs_old, code)
    .cbs_diag_element_deltas(new_long, old_long, overlap_years)
  }

  list(annual = annual, overlap_delta = overlap_delta)
}

.cbs_diag_validate_frame <- function(df, arg_name) {
  req <- c("year", "item_cbs_code", "element", "value")
  if (!is.data.frame(df)) {
    cli::cli_abort(
      "{.arg {arg_name}} must be a data frame or tibble.",
      class = "whep_cbs_trade_diag_invalid_arg"
    )
  }
  missing <- req[!rlang::has_name(df, req)]
  if (length(missing) > 0L) {
    cli::cli_abort(
      c(
        "Missing required column{?s} in {.arg {arg_name}}.",
        "x" = "Not found: {.field {missing}}."
      ),
      class = "whep_cbs_trade_diag_missing_cols"
    )
  }
  if (rlang::has_name(df, "unit")) {
    .abort_if_units_mixed(df, arg_name)
  }
  invisible(df)
}

.cbs_diag_validate_bounds <- function(ratio_bounds, excess_threshold) {
  bad_ratio <- !is.numeric(ratio_bounds) ||
    length(ratio_bounds) != 2L ||
    any(!is.finite(ratio_bounds)) ||
    ratio_bounds[1L] <= 0 ||
    ratio_bounds[1L] >= ratio_bounds[2L]
  if (bad_ratio) {
    cli::cli_abort(
      "{.arg ratio_bounds} must be two finite positive numbers with lower < upper.",
      class = "whep_cbs_trade_diag_invalid_arg"
    )
  }
  bad_excess <- !is.numeric(excess_threshold) ||
    length(excess_threshold) != 1L ||
    !is.finite(excess_threshold) ||
    excess_threshold < 0
  if (bad_excess) {
    cli::cli_abort(
      "{.arg excess_threshold} must be a single finite non-negative number.",
      class = "whep_cbs_trade_diag_invalid_arg"
    )
  }
  invisible(NULL)
}

.cbs_diag_check_unit_match <- function(fbs_new, fbs_old) {
  if (!rlang::has_name(fbs_new, "unit") || !rlang::has_name(fbs_old, "unit")) {
    return(invisible(NULL))
  }
  u_new <- .distinct_units(fbs_new)
  u_old <- .distinct_units(fbs_old)
  if (length(u_new) == 1L && length(u_old) == 1L && !identical(u_new, u_old)) {
    cli::cli_abort(
      c(
        "Unit mismatch between {.arg fbs_new} ({.val {u_new}}) and {.arg fbs_old} ({.val {u_old}}).",
        "i" = "Normalise both frames to one unit before comparing seams."
      ),
      class = "whep_cbs_trade_diag_unit_mismatch"
    )
  }
  invisible(NULL)
}

.cbs_diag_trade_annual <- function(df, ratio_bounds, excess_threshold) {
  trade <- tibble::as_tibble(df) |>
    dplyr::filter(
      .data$element %in% c("import", "export"),
      !is.na(.data$value)
    )
  if (nrow(trade) == 0L) {
    return(.cbs_diag_empty_annual(with_old = FALSE))
  }
  trade |>
    dplyr::mutate(
      item_cbs_code = as.integer(.data$item_cbs_code),
      year = as.integer(.data$year)
    ) |>
    dplyr::summarise(
      value = sum(.data$value, na.rm = TRUE),
      .by = c("item_cbs_code", "year", "element")
    ) |>
    tidyr::pivot_wider(
      names_from = "element",
      values_from = "value",
      values_fill = 0
    ) |>
    ensure_columns(tibble::tibble(import = double(), export = double())) |>
    dplyr::mutate(
      import = dplyr::coalesce(.data$import, 0),
      export = dplyr::coalesce(.data$export, 0),
      excess = .data$import - .data$export,
      abs_excess = abs(.data$excess),
      import_export_ratio = .cbs_diag_safe_ratio(.data$import, .data$export),
      flag_ratio = !is.na(.data$import_export_ratio) &
        (.data$import_export_ratio < .env$ratio_bounds[1L] |
          .data$import_export_ratio > .env$ratio_bounds[2L]),
      flag_excess = .data$abs_excess > .env$excess_threshold,
      flagged = .data$flag_ratio | .data$flag_excess
    )
}

.cbs_diag_trade_items <- function(annual, ratio_bounds, excess_threshold) {
  annual |>
    dplyr::summarise(
      n_years = dplyr::n(),
      mean_import = mean(.data$import),
      mean_export = mean(.data$export),
      mean_excess = mean(.data$excess),
      cum_excess = sum(.data$excess),
      pooled_ratio = .cbs_diag_safe_ratio(
        sum(.data$import),
        sum(.data$export)
      ),
      min_ratio = .cbs_diag_safe_min(.data$import_export_ratio),
      max_ratio = .cbs_diag_safe_max(.data$import_export_ratio),
      n_years_ratio_flag = sum(.data$flag_ratio),
      n_years_excess_flag = sum(.data$flag_excess),
      .by = "item_cbs_code"
    ) |>
    dplyr::mutate(
      flagged_ratio = !is.na(.data$pooled_ratio) &
        (.data$pooled_ratio < .env$ratio_bounds[1L] |
          .data$pooled_ratio > .env$ratio_bounds[2L]),
      flagged_excess = abs(.data$mean_excess) > .env$excess_threshold,
      flagged = .data$flagged_ratio | .data$flagged_excess,
      flagged_any_year = .data$n_years_ratio_flag > 0L |
        .data$n_years_excess_flag > 0L
    )
}

.cbs_diag_attach_seam <- function(annual, items, fbs_old, overlap_years) {
  ov_yrs <- as.integer(overlap_years)
  old_ann <- .cbs_diag_trade_annual(
    fbs_old,
    ratio_bounds = c(0.5, 2),
    excess_threshold = 0
  ) |>
    dplyr::filter(.data$year %in% .env$ov_yrs) |>
    dplyr::transmute(
      item_cbs_code = .data$item_cbs_code,
      year = .data$year,
      old_import = .data$import,
      old_export = .data$export,
      old_ratio = .data$import_export_ratio
    )

  annual_out <- annual |>
    dplyr::left_join(old_ann, by = c("item_cbs_code", "year")) |>
    dplyr::mutate(
      seam_import_ratio = .cbs_diag_safe_ratio(.data$import, .data$old_import),
      seam_export_ratio = .cbs_diag_safe_ratio(.data$export, .data$old_export),
      seam_import_jump = .data$import - .data$old_import,
      seam_export_jump = .data$export - .data$old_export
    )

  seam_items <- annual_out |>
    dplyr::filter(
      .data$year %in% .env$ov_yrs,
      !is.na(.data$old_import) | !is.na(.data$old_export)
    ) |>
    dplyr::summarise(
      n_overlap_years = dplyr::n(),
      old_pooled_ratio = .cbs_diag_safe_ratio(
        sum(.data$old_import, na.rm = TRUE),
        sum(.data$old_export, na.rm = TRUE)
      ),
      seam_import_ratio = .cbs_diag_safe_ratio(
        sum(.data$import, na.rm = TRUE),
        sum(.data$old_import, na.rm = TRUE)
      ),
      seam_export_ratio = .cbs_diag_safe_ratio(
        sum(.data$export, na.rm = TRUE),
        sum(.data$old_export, na.rm = TRUE)
      ),
      seam_import_jump = mean(.data$seam_import_jump, na.rm = TRUE),
      seam_export_jump = mean(.data$seam_export_jump, na.rm = TRUE),
      .by = "item_cbs_code"
    )

  items_out <- dplyr::left_join(items, seam_items, by = "item_cbs_code") |>
    dplyr::mutate(n_overlap_years = dplyr::coalesce(.data$n_overlap_years, 0L))

  list(annual = annual_out, items = items_out)
}

.cbs_diag_item_long <- function(df, code) {
  tibble::as_tibble(df) |>
    dplyr::filter(
      as.integer(.data$item_cbs_code) == .env$code,
      !is.na(.data$value)
    ) |>
    dplyr::mutate(year = as.integer(.data$year)) |>
    dplyr::summarise(
      value = sum(.data$value, na.rm = TRUE),
      .by = c("year", "element")
    )
}

.cbs_diag_elements_wide <- function(long_df) {
  if (nrow(long_df) == 0L) {
    return(tibble::tibble(
      year = integer(),
      import = double(),
      export = double(),
      excess = double(),
      import_export_ratio = double()
    ))
  }
  long_df |>
    tidyr::pivot_wider(
      names_from = "element",
      values_from = "value",
      values_fill = 0
    ) |>
    ensure_columns(tibble::tibble(import = double(), export = double())) |>
    dplyr::mutate(
      import = dplyr::coalesce(.data$import, 0),
      export = dplyr::coalesce(.data$export, 0),
      excess = .data$import - .data$export,
      import_export_ratio = .cbs_diag_safe_ratio(.data$import, .data$export)
    ) |>
    dplyr::relocate("year", .before = 1L) |>
    dplyr::arrange(.data$year)
}

.cbs_diag_element_deltas <- function(new_long, old_long, overlap_years) {
  ov_yrs <- as.integer(overlap_years)
  new_ov <- dplyr::filter(new_long, .data$year %in% .env$ov_yrs)
  old_ov <- dplyr::filter(old_long, .data$year %in% .env$ov_yrs)
  n_new_yrs <- length(unique(new_ov$year))
  n_old_yrs <- length(unique(old_ov$year))
  if (n_new_yrs == 0L && n_old_yrs == 0L) {
    return(tibble::tibble(
      element = character(),
      new_mean = double(),
      old_mean = double(),
      delta = double(),
      new_over_old = double()
    ))
  }
  n_new <- if (n_new_yrs > 0L) {
    dplyr::summarise(
      new_ov,
      new_mean = sum(.data$value) / .env$n_new_yrs,
      .by = "element"
    )
  } else {
    tibble::tibble(element = character(), new_mean = double())
  }
  n_old <- if (n_old_yrs > 0L) {
    dplyr::summarise(
      old_ov,
      old_mean = sum(.data$value) / .env$n_old_yrs,
      .by = "element"
    )
  } else {
    tibble::tibble(element = character(), old_mean = double())
  }
  dplyr::full_join(n_new, n_old, by = "element") |>
    dplyr::mutate(
      delta = dplyr::coalesce(.data$new_mean, 0) -
        dplyr::coalesce(.data$old_mean, 0),
      new_over_old = .cbs_diag_safe_ratio(.data$new_mean, .data$old_mean)
    ) |>
    dplyr::arrange(dplyr::desc(abs(.data$delta)))
}

.cbs_diag_item_labels <- function(df) {
  if (!rlang::has_name(df, "item_cbs")) {
    return(NULL)
  }
  tibble::as_tibble(df) |>
    dplyr::mutate(item_cbs_code = as.integer(.data$item_cbs_code)) |>
    dplyr::filter(!is.na(.data$item_cbs_code), !is.na(.data$item_cbs)) |>
    dplyr::distinct(.data$item_cbs_code, .keep_all = TRUE) |>
    dplyr::select("item_cbs_code", "item_cbs")
}

.cbs_diag_safe_ratio <- function(num, den) {
  dplyr::case_when(
    is.na(num) | is.na(den) ~ NA_real_,
    den != 0 ~ num / den,
    num > 0 ~ Inf,
    num < 0 ~ -Inf,
    .default = NA_real_
  )
}

.cbs_diag_safe_min <- function(x) {
  ok <- x[!is.na(x)]
  if (length(ok) == 0L) NA_real_ else min(ok)
}

.cbs_diag_safe_max <- function(x) {
  ok <- x[!is.na(x)]
  if (length(ok) == 0L) NA_real_ else max(ok)
}

.cbs_diag_empty_annual <- function(with_old) {
  base <- tibble::tibble(
    item_cbs_code = integer(),
    year = integer(),
    import = double(),
    export = double(),
    excess = double(),
    abs_excess = double(),
    import_export_ratio = double(),
    flag_ratio = logical(),
    flag_excess = logical(),
    flagged = logical()
  )
  if (!with_old) {
    return(base)
  }
  dplyr::mutate(
    base,
    old_import = double(),
    old_export = double(),
    old_ratio = double(),
    seam_import_ratio = double(),
    seam_export_ratio = double(),
    seam_import_jump = double(),
    seam_export_jump = double()
  )
}

.cbs_diag_empty_items <- function(with_old) {
  base <- tibble::tibble(
    item_cbs_code = integer(),
    n_years = integer(),
    mean_import = double(),
    mean_export = double(),
    mean_excess = double(),
    cum_excess = double(),
    pooled_ratio = double(),
    min_ratio = double(),
    max_ratio = double(),
    n_years_ratio_flag = integer(),
    n_years_excess_flag = integer(),
    flagged_ratio = logical(),
    flagged_excess = logical(),
    flagged = logical(),
    flagged_any_year = logical()
  )
  if (!with_old) {
    return(base)
  }
  dplyr::mutate(
    base,
    n_overlap_years = integer(),
    old_pooled_ratio = double(),
    seam_import_ratio = double(),
    seam_export_ratio = double(),
    seam_import_jump = double(),
    seam_export_jump = double()
  )
}
