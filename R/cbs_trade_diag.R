# Global FBS/CBS trade-imbalance and mechanism diagnostics (whep#1550,
# whep#1583, whep#1584).
#
# Non-mutating diagnostics that flag CBS commodities whose global imports and
# exports diverge beyond a ratio band or an absolute excess threshold, compare
# overlap-year seams against an earlier FBS vintage, track per-element balance
# absorption, and decompose item-level trade imbalances by constituent trade
# form class, year-aware `polity_code`, and destination element. Alters no
# live build output.

#' Diagnose mechanisms behind FBS global trade imbalances
#'
#' @description
#' Decomposes global import/export imbalances in a Food Balance Sheet table
#' (`fbs_new`) across constituent product-level trade classes (fresh versus
#' processed, starch, or derived forms), year-aware reporting polities
#' (`polity_code`), and balance-sheet destination elements (`food`, `feed`,
#' `processing`, and `other_uses`). Optionally compares overlap-year seams and
#' missing-polity dropouts against an earlier vintage (`fbs_old`) and fits
#' level and within-polity first-difference pass-through factors against
#' product-level trade (`trade_totals`). Non-mutating diagnostic; alters no
#' published balance-sheet value.
#'
#' @param fbs_new Data frame or tibble of new-vintage FBS rows with columns
#'   `year`, `item_cbs_code`, `element`, `value`, and `polity_code` (or
#'   `reporting_polity_code`). Optional `item_cbs` and `unit` columns are
#'   carried and checked.
#' @param fbs_old Optional earlier-vintage FBS table with the same required
#'   columns as `fbs_new`. Used to measure overlap-year seam jumps and
#'   missing-polity dropouts.
#' @param trade_totals Optional product-level trade table with columns `year`,
#'   `item_trade_code`, `element` (`"import"` or `"export"`), `value`, and
#'   `polity_code` (or `reporting_polity_code`).
#' @param trade_map Optional crosswalk mapping `item_trade_code` to
#'   `item_cbs_code` and `trade_class` (for example `"fresh"`, `"processed"`,
#'   or `"starch_derived"`). Defaults to a table derived from
#'   [cbs_trade_codes] and [items_full] when `trade_totals` is supplied.
#' @param options Optional named list of diagnostic thresholds and filters:
#'   `items` (integer vector of `item_cbs_code`, default `NULL` for all),
#'   `overlap_years` (integer vector, default `2010:2013`), `ratio_bounds`
#'   (numeric length-2 band, default `c(0.85, 1.15)`), `excess_threshold`
#'   (non-negative scalar in table units, default `1e6`), `spike_share`
#'   (single-polity share threshold in `(0, 1]`, default `0.50`),
#'   `non_food_share` (non-food destination share threshold in `(0, 1]`,
#'   default `0.50`), and `factor_ratio` (import/export factor asymmetry
#'   threshold `> 1`, default `1.35`).
#'
#' @return Named list of four tibbles:
#'   - `summary`: one row per `item_cbs_code` with global trade imbalance,
#'     seam comparisons, raw trade closure, trade-class conversion factors,
#'     polity concentration, missing-polity gaps, destination shares, and a
#'     `mechanism` label (`"balanced"`, `"export_excess"`,
#'     `"single_country_spike"`, `"import_excess_non_food"`,
#'     `"import_excess_fresh_asymmetry"`, `"processed_import_inflation"`, or
#'     `"import_excess_unclassified"`).
#'   - `polities`: one row per `(item_cbs_code, year, polity_code)` carrying
#'     new/old/raw trade, destination elements, `non_food_share`, and
#'     `in_fbs_new`.
#'   - `trade_classes`: one row per `(item_cbs_code, trade_class)` with raw
#'     closure and level / first-difference pass-through factors.
#'   - `destinies`: one row per `(item_cbs_code, element)` across `food`,
#'     `feed`, `processing`, and `other_uses` with global and
#'     importer-weighted shares.
#'
#' @export
#'
#' @examples
#' fbs <- tibble::tribble(
#'   ~year, ~polity_code,    ~item_cbs_code, ~element,     ~value,
#'   2010L, "AAA-1900-2025", 2532L,          "import",     5e6,
#'   2010L, "AAA-1900-2025", 2532L,          "other_uses", 5e6,
#'   2010L, "BBB-1900-2025", 2532L,          "export",     2e6,
#'   2010L, "BBB-1900-2025", 2532L,          "food",       2e6,
#'   2010L, "AAA-1900-2025", 2518L,          "import",     1e6,
#'   2010L, "BBB-1900-2025", 2518L,          "export",     3e6
#' )
#' res <- diagnose_fbs_trade_mechanisms(fbs)
#' res$summary[, c("item_cbs_code", "pooled_ratio", "mechanism")]
diagnose_fbs_trade_mechanisms <- function(
  fbs_new,
  fbs_old = NULL,
  trade_totals = NULL,
  trade_map = NULL,
  options = list()
) {
  opts <- .cbs_mech_options(options)
  new_df <- .cbs_mech_prep_fbs(fbs_new, "fbs_new", opts$items)
  old_df <- if (is.null(fbs_old)) {
    NULL
  } else {
    .cbs_diag_check_unit_match(fbs_new, fbs_old)
    .cbs_mech_prep_fbs(fbs_old, "fbs_old", opts$items)
  }
  trade_df <- if (is.null(trade_totals)) {
    NULL
  } else {
    .cbs_mech_prep_trade(trade_totals, fbs_new)
  }
  map_df <- if (is.null(trade_df)) {
    NULL
  } else {
    .cbs_mech_prep_map(trade_map, opts$items)
  }

  base <- .diagnose_fbs_trade_imbalance(
    fbs_new = new_df,
    fbs_old = old_df,
    ratio_bounds = opts$ratio_bounds,
    excess_threshold = opts$excess_threshold,
    overlap_years = opts$overlap_years
  )
  if (nrow(base$items) == 0L) {
    return(.cbs_mech_empty_result(!is.null(old_df), !is.null(trade_df)))
  }

  trade_mapped <- if (is.null(trade_df)) {
    NULL
  } else {
    .cbs_mech_join_trade(trade_df, map_df, unique(base$items$item_cbs_code))
  }

  polities <- .cbs_mech_polities(new_df, old_df, trade_mapped)
  pol_stats <- .cbs_mech_polity_stats(
    polities,
    has_old = !is.null(old_df),
    has_trade = !is.null(trade_df),
    overlap_years = opts$overlap_years
  )
  dest <- .cbs_mech_destinies(
    polities,
    old_df = old_df,
    overlap_years = opts$overlap_years
  )
  classes <- if (is.null(trade_mapped)) {
    .cbs_mech_empty_classes()
  } else {
    .cbs_mech_trade_classes(new_df, trade_mapped)
  }

  summary_tbl <- .cbs_mech_build_summary(
    base_items = base$items,
    pol_stats = pol_stats,
    dest_item = dest$item,
    classes = classes,
    trade_mapped = trade_mapped,
    opts = opts
  )

  list(
    summary = summary_tbl,
    polities = polities,
    trade_classes = classes,
    destinies = dest$long
  )
}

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

# -- Mechanism diagnostic helpers (whep#1584) ----------------------------------

.cbs_mech_options <- function(options) {
  if (!is.list(options)) {
    cli::cli_abort(
      "{.arg options} must be a named list.",
      class = "whep_cbs_trade_diag_invalid_arg"
    )
  }
  defaults <- list(
    items = NULL,
    overlap_years = .fbs_overlap_years(),
    ratio_bounds = c(0.85, 1.15),
    excess_threshold = 1e6,
    spike_share = 0.50,
    non_food_share = 0.50,
    factor_ratio = 1.35
  )
  if (length(options) > 0L) {
    nms <- names(options)
    if (is.null(nms) || any(!nzchar(nms))) {
      cli::cli_abort(
        "All entries in {.arg options} must be named.",
        class = "whep_cbs_trade_diag_invalid_arg"
      )
    }
    bad <- setdiff(nms, names(defaults))
    if (length(bad) > 0L) {
      cli::cli_abort(
        "Unknown {.arg options} key{?s}: {.field {bad}}.",
        class = "whep_cbs_trade_diag_invalid_arg"
      )
    }
    for (nm in nms) {
      defaults[[nm]] <- options[[nm]]
    }
  }
  .cbs_diag_validate_bounds(defaults$ratio_bounds, defaults$excess_threshold)
  if (!is.null(defaults$items)) {
    if (
      !is.numeric(defaults$items) ||
        length(defaults$items) == 0L ||
        any(!is.finite(defaults$items))
    ) {
      cli::cli_abort(
        "{.field options$items} must be finite numeric codes or {.code NULL}.",
        class = "whep_cbs_trade_diag_invalid_arg"
      )
    }
    defaults$items <- as.integer(defaults$items)
  }
  .cbs_mech_check_unit_prob(defaults$spike_share, "options$spike_share")
  .cbs_mech_check_unit_prob(defaults$non_food_share, "options$non_food_share")
  bad_fr <- !is.numeric(defaults$factor_ratio) ||
    length(defaults$factor_ratio) != 1L ||
    !is.finite(defaults$factor_ratio) ||
    defaults$factor_ratio <= 1
  if (bad_fr) {
    cli::cli_abort(
      "{.field options$factor_ratio} must be a single finite number > 1.",
      class = "whep_cbs_trade_diag_invalid_arg"
    )
  }
  defaults
}

.cbs_mech_check_unit_prob <- function(val, label) {
  bad <- !is.numeric(val) ||
    length(val) != 1L ||
    !is.finite(val) ||
    val <= 0 ||
    val > 1
  if (bad) {
    cli::cli_abort(
      "{.field {label}} must be a single finite number in (0, 1].",
      class = "whep_cbs_trade_diag_invalid_arg"
    )
  }
  invisible(NULL)
}

.cbs_mech_ensure_polity <- function(df, arg_name) {
  if (rlang::has_name(df, "polity_code")) {
    return(dplyr::mutate(df, polity_code = as.character(.data$polity_code)))
  }
  if (rlang::has_name(df, "reporting_polity_code")) {
    return(dplyr::mutate(
      df,
      polity_code = as.character(.data$reporting_polity_code)
    ))
  }
  cli::cli_abort(
    c(
      "Missing required polity column in {.arg {arg_name}}.",
      "x" = "Expected {.field polity_code} or {.field reporting_polity_code}."
    ),
    class = "whep_cbs_trade_diag_missing_cols"
  )
}

.cbs_mech_prep_fbs <- function(df, arg_name, items) {
  .cbs_diag_validate_frame(df, arg_name)
  out <- tibble::as_tibble(df) |>
    .cbs_mech_ensure_polity(arg_name) |>
    dplyr::mutate(
      year = as.integer(.data$year),
      item_cbs_code = as.integer(.data$item_cbs_code)
    )
  if (!is.null(items)) {
    out <- dplyr::filter(out, .data$item_cbs_code %in% .env$items)
  }
  out
}

.cbs_mech_prep_trade <- function(trade_totals, fbs_new) {
  if (!is.data.frame(trade_totals)) {
    cli::cli_abort(
      "{.arg trade_totals} must be a data frame or tibble.",
      class = "whep_cbs_trade_diag_invalid_arg"
    )
  }
  req <- c("year", "item_trade_code", "element", "value")
  missing <- req[!rlang::has_name(trade_totals, req)]
  if (length(missing) > 0L) {
    cli::cli_abort(
      c(
        "Missing {length(missing)} required column{?s} in {.arg trade_totals}.",
        "x" = "Not found: {.field {missing}}."
      ),
      class = "whep_cbs_trade_diag_missing_cols"
    )
  }
  if (rlang::has_name(trade_totals, "unit")) {
    .abort_if_units_mixed(trade_totals, "trade_totals")
    .cbs_diag_check_unit_match(fbs_new, trade_totals)
  }
  tibble::as_tibble(trade_totals) |>
    .cbs_mech_ensure_polity("trade_totals") |>
    dplyr::filter(
      .data$element %in% c("import", "export"),
      !is.na(.data$value)
    ) |>
    dplyr::mutate(
      year = as.integer(.data$year),
      item_trade_code = as.integer(.data$item_trade_code)
    )
}

.cbs_mech_prep_map <- function(trade_map, items) {
  if (is.null(trade_map)) {
    out <- .cbs_mech_default_map()
  } else {
    if (!is.data.frame(trade_map)) {
      cli::cli_abort(
        "{.arg trade_map} must be a data frame or tibble.",
        class = "whep_cbs_trade_diag_invalid_arg"
      )
    }
    req <- c("item_cbs_code", "item_trade_code", "trade_class")
    missing <- req[!rlang::has_name(trade_map, req)]
    if (length(missing) > 0L) {
      cli::cli_abort(
        c(
          "Missing {length(missing)} required column{?s} in {.arg trade_map}.",
          "x" = "Not found: {.field {missing}}."
        ),
        class = "whep_cbs_trade_diag_missing_cols"
      )
    }
    out <- tibble::as_tibble(trade_map) |>
      dplyr::transmute(
        item_cbs_code = as.integer(.data$item_cbs_code),
        item_trade_code = as.integer(.data$item_trade_code),
        trade_class = as.character(.data$trade_class)
      ) |>
      dplyr::filter(
        !is.na(.data$item_cbs_code),
        !is.na(.data$item_trade_code),
        !is.na(.data$trade_class)
      ) |>
      dplyr::distinct(
        .data$item_cbs_code,
        .data$item_trade_code,
        .keep_all = TRUE
      )
  }
  if (!is.null(items)) {
    out <- dplyr::filter(out, .data$item_cbs_code %in% .env$items)
  }
  out
}

.cbs_mech_default_map <- function() {
  cbs_lut <- whep::items_full |>
    dplyr::distinct(.data$item_cbs, .data$item_cbs_code)
  whep::cbs_trade_codes |>
    dplyr::left_join(cbs_lut, by = "item_cbs") |>
    dplyr::filter(!is.na(.data$item_cbs_code)) |>
    dplyr::transmute(
      item_cbs_code = as.integer(.data$item_cbs_code),
      item_trade_code = as.integer(.data$item_code_trade),
      trade_class = .cbs_mech_trade_class(
        .data$item_trade,
        as.integer(.data$item_code_trade)
      )
    ) |>
    dplyr::distinct(
      .data$item_cbs_code,
      .data$item_trade_code,
      .keep_all = TRUE
    )
}

.cbs_mech_trade_class <- function(label, code) {
  low <- stringr::str_to_lower(dplyr::coalesce(label, ""))
  starch_pat <- paste0(
    "starch|flour|tapioca|cassava dried|cassava, dry|bran|",
    "dehydrat|dried|meal|cake|powder|whey|extract|malt|paste|concentrat"
  )
  proc_pat <- paste0(
    "frozen|canned|preserv|prepar|vinegar|juice|homogen|cheese|",
    "butter|oil|wine|beer|sugar|syrup|jam|pickle|roasted|pulp|",
    "peeled|shelled|substitute"
  )
  dplyr::case_when(
    code %in% c(256L, 403L, 460L) ~ "fresh",
    stringr::str_detect(low, starch_pat) ~ "starch_derived",
    stringr::str_detect(low, proc_pat) ~ "processed",
    .default = "fresh"
  )
}

.cbs_mech_join_trade <- function(trade_df, map_df, item_codes) {
  map_sub <- dplyr::filter(map_df, .data$item_cbs_code %in% .env$item_codes)
  if (nrow(map_sub) == 0L || nrow(trade_df) == 0L) {
    return(tibble::tibble(
      item_cbs_code = integer(),
      year = integer(),
      polity_code = character(),
      trade_class = character(),
      element = character(),
      value = double()
    ))
  }
  dplyr::inner_join(
    trade_df,
    map_sub,
    by = "item_trade_code",
    relationship = "many-to-many"
  ) |>
    dplyr::summarise(
      value = sum(.data$value, na.rm = TRUE),
      .by = c("item_cbs_code", "year", "polity_code", "trade_class", "element")
    )
}

.cbs_mech_polities <- function(new_df, old_df, trade_mapped) {
  keep_el <- c("import", "export", "food", "feed", "processing", "other_uses")
  new_wide <- new_df |>
    dplyr::filter(.data$element %in% .env$keep_el, !is.na(.data$value)) |>
    dplyr::summarise(
      value = sum(.data$value, na.rm = TRUE),
      .by = c("item_cbs_code", "year", "polity_code", "element")
    ) |>
    tidyr::pivot_wider(
      names_from = "element",
      values_from = "value",
      values_fill = 0
    ) |>
    ensure_columns(tibble::tibble(
      import = double(),
      export = double(),
      food = double(),
      feed = double(),
      processing = double(),
      other_uses = double()
    )) |>
    dplyr::mutate(
      dplyr::across(
        dplyr::all_of(keep_el),
        \(x) dplyr::coalesce(x, 0)
      ),
      in_fbs_new = TRUE
    )

  active_yrs <- unique(new_wide$year)
  active_items <- unique(new_wide$item_cbs_code)
  out <- new_wide

  if (!is.null(old_df)) {
    old_wide <- old_df |>
      dplyr::filter(
        .data$item_cbs_code %in% .env$active_items,
        .data$year %in% .env$active_yrs,
        .data$element %in% c("import", "export"),
        !is.na(.data$value)
      ) |>
      dplyr::summarise(
        value = sum(.data$value, na.rm = TRUE),
        .by = c("item_cbs_code", "year", "polity_code", "element")
      ) |>
      tidyr::pivot_wider(
        names_from = "element",
        values_from = "value",
        values_fill = 0,
        names_prefix = "old_"
      ) |>
      ensure_columns(tibble::tibble(
        old_import = double(),
        old_export = double()
      ))
    out <- dplyr::full_join(
      out,
      old_wide,
      by = c("item_cbs_code", "year", "polity_code")
    )
  }

  if (!is.null(trade_mapped) && nrow(trade_mapped) > 0L) {
    tr_wide <- trade_mapped |>
      dplyr::filter(
        .data$item_cbs_code %in% .env$active_items,
        .data$year %in% .env$active_yrs
      ) |>
      dplyr::summarise(
        value = sum(.data$value, na.rm = TRUE),
        .by = c("item_cbs_code", "year", "polity_code", "element")
      ) |>
      tidyr::pivot_wider(
        names_from = "element",
        values_from = "value",
        values_fill = 0,
        names_prefix = "raw_"
      ) |>
      ensure_columns(tibble::tibble(
        raw_import = double(),
        raw_export = double()
      ))
    out <- dplyr::full_join(
      out,
      tr_wide,
      by = c("item_cbs_code", "year", "polity_code")
    )
  } else if (!is.null(trade_mapped)) {
    out <- dplyr::mutate(out, raw_import = NA_real_, raw_export = NA_real_)
  }

  out <- out |>
    dplyr::mutate(
      in_fbs_new = dplyr::coalesce(.data$in_fbs_new, FALSE),
      dplyr::across(
        dplyr::all_of(keep_el),
        \(x) dplyr::coalesce(x, 0)
      ),
      excess = .data$import - .data$export,
      non_food_share = .cbs_diag_safe_ratio(
        .data$feed + .data$processing + .data$other_uses,
        .data$food + .data$feed + .data$processing + .data$other_uses
      )
    )

  if (!is.null(old_df)) {
    out <- dplyr::mutate(
      out,
      import_jump = .data$import - .data$old_import,
      export_jump = .data$export - .data$old_export
    )
  }
  if (!is.null(trade_mapped)) {
    out <- dplyr::mutate(
      out,
      import_over_raw = .cbs_diag_safe_ratio(.data$import, .data$raw_import),
      export_over_raw = .cbs_diag_safe_ratio(.data$export, .data$raw_export)
    )
  }

  dplyr::arrange(
    out,
    .data$item_cbs_code,
    .data$year,
    dplyr::desc(.data$import)
  )
}

.cbs_mech_polity_stats <- function(
  polities,
  has_old,
  has_trade,
  overlap_years
) {
  ov_yrs <- as.integer(overlap_years)
  # Per (item_cbs_code, year) concentration without any year-free polity group
  ann_imp <- polities |>
    dplyr::filter(.data$in_fbs_new) |>
    dplyr::summarise(
      tot_imp = sum(.data$import, na.rm = TRUE),
      max_imp = max(c(0, .data$import), na.rm = TRUE),
      top_pol = .cbs_mech_top_pol(.data$polity_code, .data$import),
      .by = c("item_cbs_code", "year")
    ) |>
    dplyr::mutate(
      imp_share = .cbs_diag_safe_ratio(.data$max_imp, .data$tot_imp)
    )

  imp_summary <- ann_imp |>
    dplyr::summarise(
      top_import_share = .cbs_mech_safe_mean(.data$imp_share),
      top_import_polity = .cbs_mech_top_pol(.data$top_pol, .data$max_imp),
      .by = "item_cbs_code"
    )

  if (has_old) {
    ann_jmp <- polities |>
      dplyr::filter(
        .data$year %in% .env$ov_yrs,
        !is.na(.data$import_jump)
      ) |>
      dplyr::mutate(pos_jump = pmax(.data$import_jump, 0)) |>
      dplyr::summarise(
        tot_jump = sum(.data$pos_jump, na.rm = TRUE),
        max_jump = max(c(0, .data$pos_jump), na.rm = TRUE),
        top_jpol = .cbs_mech_top_pol(.data$polity_code, .data$pos_jump),
        .by = c("item_cbs_code", "year")
      ) |>
      dplyr::mutate(
        jmp_share = .cbs_diag_safe_ratio(.data$max_jump, .data$tot_jump)
      )
    jmp_summary <- ann_jmp |>
      dplyr::summarise(
        top_jump_share = .cbs_mech_safe_mean(.data$jmp_share),
        top_jump_polity = .cbs_mech_top_pol(.data$top_jpol, .data$max_jump),
        .by = "item_cbs_code"
      )
  } else {
    jmp_summary <- tibble::tibble(
      item_cbs_code = integer(),
      top_jump_share = double(),
      top_jump_polity = character()
    )
  }

  gaps <- .cbs_mech_missing_gaps(polities, has_old, has_trade, ov_yrs)

  imp_summary |>
    dplyr::left_join(jmp_summary, by = "item_cbs_code") |>
    dplyr::left_join(gaps, by = "item_cbs_code") |>
    dplyr::mutate(
      top_polity_code = dplyr::coalesce(
        .data$top_jump_polity,
        .data$top_import_polity
      ),
      missing_polity_import_gap = dplyr::coalesce(
        .data$missing_polity_import_gap,
        0
      ),
      missing_polity_export_gap = dplyr::coalesce(
        .data$missing_polity_export_gap,
        0
      )
    )
}

.cbs_mech_missing_gaps <- function(polities, has_old, has_trade, ov_yrs) {
  if (!has_old && !has_trade) {
    return(tibble::tibble(
      item_cbs_code = integer(),
      missing_polity_import_gap = double(),
      missing_polity_export_gap = double(),
      top_missing_polity = character()
    ))
  }
  n_yrs_tbl <- polities |>
    dplyr::filter(.data$in_fbs_new) |>
    dplyr::summarise(
      n_all_yrs = dplyr::n_distinct(.data$year),
      n_ov_yrs = dplyr::n_distinct(.data$year[.data$year %in% .env$ov_yrs]),
      .by = "item_cbs_code"
    )
  absent <- dplyr::filter(polities, !.data$in_fbs_new)
  if (nrow(absent) == 0L) {
    return(tibble::tibble(
      item_cbs_code = n_yrs_tbl$item_cbs_code,
      missing_polity_import_gap = 0,
      missing_polity_export_gap = 0,
      top_missing_polity = NA_character_
    ))
  }
  if (has_trade) {
    gap_raw <- absent |>
      dplyr::mutate(
        m_imp = dplyr::coalesce(
          .data$raw_import,
          if (has_old) .data$old_import else NA_real_,
          0
        ),
        m_exp = dplyr::coalesce(
          .data$raw_export,
          if (has_old) .data$old_export else NA_real_,
          0
        )
      ) |>
      dplyr::summarise(
        sum_imp = sum(.data$m_imp, na.rm = TRUE),
        sum_exp = sum(.data$m_exp, na.rm = TRUE),
        top_missing_polity = .cbs_mech_top_pol(.data$polity_code, .data$m_imp),
        .by = "item_cbs_code"
      )
    return(
      dplyr::left_join(n_yrs_tbl, gap_raw, by = "item_cbs_code") |>
        dplyr::transmute(
          item_cbs_code = .data$item_cbs_code,
          missing_polity_import_gap = dplyr::coalesce(.data$sum_imp, 0) /
            pmax(.data$n_all_yrs, 1L),
          missing_polity_export_gap = dplyr::coalesce(.data$sum_exp, 0) /
            pmax(.data$n_all_yrs, 1L),
          top_missing_polity = .data$top_missing_polity
        )
    )
  }
  gap_old <- absent |>
    dplyr::filter(.data$year %in% .env$ov_yrs) |>
    dplyr::mutate(m_imp = dplyr::coalesce(.data$old_import, 0)) |>
    dplyr::summarise(
      sum_imp = sum(.data$m_imp),
      sum_exp = sum(dplyr::coalesce(.data$old_export, 0)),
      top_missing_polity = .cbs_mech_top_pol(.data$polity_code, .data$m_imp),
      .by = "item_cbs_code"
    )
  dplyr::left_join(n_yrs_tbl, gap_old, by = "item_cbs_code") |>
    dplyr::transmute(
      item_cbs_code = .data$item_cbs_code,
      missing_polity_import_gap = dplyr::coalesce(.data$sum_imp, 0) /
        pmax(.data$n_ov_yrs, 1L),
      missing_polity_export_gap = dplyr::coalesce(.data$sum_exp, 0) /
        pmax(.data$n_ov_yrs, 1L),
      top_missing_polity = .data$top_missing_polity
    )
}

.cbs_mech_destinies <- function(polities, old_df, overlap_years) {
  dest_els <- c("food", "feed", "processing", "other_uses")
  has_old <- !is.null(old_df)
  ov_yrs <- as.integer(overlap_years)

  # Weight each polity-year by positive overlap import jump when available,
  # otherwise positive net imports, falling back to gross imports.
  active <- dplyr::filter(polities, .data$in_fbs_new) |>
    dplyr::mutate(
      w_jump = if (has_old) {
        dplyr::if_else(
          .data$year %in% .env$ov_yrs & !is.na(.data$import_jump),
          pmax(.data$import_jump, 0),
          0
        )
      } else {
        0
      },
      w_net = pmax(.data$import - .data$export, 0),
      w_imp = pmax(.data$import, 0),
      tracked = .data$food + .data$feed + .data$processing + .data$other_uses
    ) |>
    dplyr::mutate(
      use_jump = sum(.data$w_jump, na.rm = TRUE) > 0,
      use_net = sum(.data$w_net, na.rm = TRUE) > 0,
      row_weight = dplyr::case_when(
        .data$use_jump ~ .data$w_jump,
        .data$use_net ~ .data$w_net,
        .default = .data$w_imp
      ),
      .by = "item_cbs_code"
    )

  long_dest <- active |>
    tidyr::pivot_longer(
      cols = dplyr::all_of(dest_els),
      names_to = "element",
      values_to = "dest_val"
    ) |>
    dplyr::mutate(
      row_share = .cbs_diag_safe_ratio(.data$dest_val, .data$tracked),
      wt_val = dplyr::if_else(
        !is.na(.data$row_share),
        .data$row_weight * .data$row_share,
        0
      ),
      wt_den = dplyr::if_else(!is.na(.data$row_share), .data$row_weight, 0)
    ) |>
    dplyr::summarise(
      global_value = sum(.data$dest_val, na.rm = TRUE),
      wt_num = sum(.data$wt_val, na.rm = TRUE),
      wt_den = sum(.data$wt_den, na.rm = TRUE),
      .by = c("item_cbs_code", "element")
    ) |>
    dplyr::mutate(
      global_share = .cbs_diag_safe_ratio(
        .data$global_value,
        sum(.data$global_value, na.rm = TRUE)
      ),
      importer_share = .cbs_diag_safe_ratio(.data$wt_num, .data$wt_den),
      .by = "item_cbs_code"
    ) |>
    dplyr::select(
      "item_cbs_code",
      "element",
      "global_value",
      "global_share",
      "importer_share"
    )

  if (has_old) {
    old_ov <- old_df |>
      dplyr::filter(
        .data$year %in% .env$ov_yrs,
        .data$element %in% .env$dest_els,
        !is.na(.data$value)
      ) |>
      dplyr::summarise(
        old_val = sum(.data$value, na.rm = TRUE),
        n_oy = dplyr::n_distinct(.data$year),
        .by = c("item_cbs_code", "element")
      )
    new_ov <- active |>
      dplyr::filter(.data$year %in% .env$ov_yrs) |>
      tidyr::pivot_longer(
        cols = dplyr::all_of(dest_els),
        names_to = "element",
        values_to = "val"
      ) |>
      dplyr::summarise(
        new_val = sum(.data$val, na.rm = TRUE),
        n_ny = dplyr::n_distinct(.data$year),
        .by = c("item_cbs_code", "element")
      )
    ov_delta <- dplyr::full_join(
      new_ov,
      old_ov,
      by = c("item_cbs_code", "element")
    ) |>
      dplyr::transmute(
        item_cbs_code = .data$item_cbs_code,
        element = .data$element,
        overlap_delta = dplyr::coalesce(.data$new_val, 0) /
          pmax(dplyr::coalesce(.data$n_ny, 1L), 1L) -
          dplyr::coalesce(.data$old_val, 0) /
            pmax(dplyr::coalesce(.data$n_oy, 1L), 1L)
      )
    long_dest <- dplyr::left_join(
      long_dest,
      ov_delta,
      by = c("item_cbs_code", "element")
    )
  }

  eff_shares <- long_dest |>
    dplyr::mutate(
      eff_share = dplyr::coalesce(.data$importer_share, .data$global_share)
    )
  item_wide <- eff_shares |>
    dplyr::select("item_cbs_code", "element", "eff_share") |>
    tidyr::pivot_wider(
      names_from = "element",
      values_from = "eff_share",
      names_glue = "{element}_share"
    ) |>
    ensure_columns(tibble::tibble(
      food_share = double(),
      feed_share = double(),
      processing_share = double(),
      other_uses_share = double()
    )) |>
    dplyr::mutate(
      non_food_share = dplyr::if_else(
        is.na(.data$food_share) &
          is.na(.data$feed_share) &
          is.na(.data$processing_share) &
          is.na(.data$other_uses_share),
        NA_real_,
        dplyr::coalesce(.data$feed_share, 0) +
          dplyr::coalesce(.data$processing_share, 0) +
          dplyr::coalesce(.data$other_uses_share, 0)
      )
    )
  dom_tbl <- eff_shares |>
    dplyr::summarise(
      dominant_destiny = .cbs_mech_top_dest(.data$element, .data$eff_share),
      .by = "item_cbs_code"
    )
  item_dest <- dplyr::left_join(item_wide, dom_tbl, by = "item_cbs_code")

  list(long = long_dest, item = item_dest)
}

.cbs_mech_trade_classes <- function(new_df, trade_mapped) {
  if (nrow(trade_mapped) == 0L) {
    return(.cbs_mech_empty_classes())
  }
  active_yrs <- unique(new_df$year)
  tr_sub <- dplyr::filter(trade_mapped, .data$year %in% .env$active_yrs)
  if (nrow(tr_sub) == 0L) {
    return(.cbs_mech_empty_classes())
  }

  raw_cls <- tr_sub |>
    dplyr::summarise(
      value = sum(.data$value, na.rm = TRUE),
      .by = c("item_cbs_code", "trade_class", "element")
    ) |>
    tidyr::pivot_wider(
      names_from = "element",
      values_from = "value",
      values_fill = 0,
      names_prefix = "raw_"
    ) |>
    ensure_columns(tibble::tibble(
      raw_import = double(),
      raw_export = double()
    )) |>
    dplyr::mutate(
      raw_import = dplyr::coalesce(.data$raw_import, 0),
      raw_export = dplyr::coalesce(.data$raw_export, 0),
      raw_ratio = .cbs_diag_safe_ratio(.data$raw_import, .data$raw_export),
      raw_share = .cbs_diag_safe_ratio(
        .data$raw_import + .data$raw_export,
        sum(.data$raw_import + .data$raw_export, na.rm = TRUE)
      ),
      .by = "item_cbs_code"
    )

  lvl_imp <- .cbs_mech_fit_factors(new_df, tr_sub, "import", diff = FALSE) |>
    dplyr::rename(import_factor = "factor")
  lvl_exp <- .cbs_mech_fit_factors(new_df, tr_sub, "export", diff = FALSE) |>
    dplyr::rename(export_factor = "factor")
  fd_imp <- .cbs_mech_fit_factors(new_df, tr_sub, "import", diff = TRUE) |>
    dplyr::rename(fd_import_factor = "factor")
  fd_exp <- .cbs_mech_fit_factors(new_df, tr_sub, "export", diff = TRUE) |>
    dplyr::rename(fd_export_factor = "factor")

  raw_cls |>
    dplyr::left_join(lvl_imp, by = c("item_cbs_code", "trade_class")) |>
    dplyr::left_join(lvl_exp, by = c("item_cbs_code", "trade_class")) |>
    dplyr::left_join(fd_imp, by = c("item_cbs_code", "trade_class")) |>
    dplyr::left_join(fd_exp, by = c("item_cbs_code", "trade_class")) |>
    dplyr::mutate(
      factor_ratio = .cbs_mech_pos_ratio(
        .data$import_factor,
        .data$export_factor
      ),
      fd_factor_ratio = .cbs_mech_pos_ratio(
        .data$fd_import_factor,
        .data$fd_export_factor
      )
    ) |>
    dplyr::arrange(.data$item_cbs_code, dplyr::desc(.data$raw_share))
}

.cbs_mech_fit_factors <- function(new_df, tr_sub, el, diff = FALSE) {
  y_df <- new_df |>
    dplyr::filter(.data$element == .env$el, !is.na(.data$value)) |>
    dplyr::summarise(
      fbs = sum(.data$value, na.rm = TRUE),
      .by = c("item_cbs_code", "year", "polity_code")
    )
  x_df <- tr_sub |>
    dplyr::filter(.data$element == .env$el) |>
    dplyr::summarise(
      raw = sum(.data$value, na.rm = TRUE),
      .by = c("item_cbs_code", "year", "polity_code", "trade_class")
    )
  items <- intersect(unique(y_df$item_cbs_code), unique(x_df$item_cbs_code))
  if (length(items) == 0L) {
    return(tibble::tibble(
      item_cbs_code = integer(),
      trade_class = character(),
      factor = double()
    ))
  }
  purrr::map(
    items,
    \(cd) {
      .cbs_mech_fit_one(
        y_item = dplyr::filter(y_df, .data$item_cbs_code == .env$cd),
        x_item = dplyr::filter(x_df, .data$item_cbs_code == .env$cd),
        item_code = cd,
        diff = diff
      )
    }
  ) |>
    dplyr::bind_rows()
}

.cbs_mech_fit_one <- function(y_item, x_item, item_code, diff = FALSE) {
  classes <- sort(unique(x_item$trade_class))
  x_wide <- x_item |>
    tidyr::pivot_wider(
      names_from = "trade_class",
      values_from = "raw",
      values_fill = 0
    )
  panel <- dplyr::left_join(
    y_item,
    x_wide,
    by = c("item_cbs_code", "year", "polity_code")
  ) |>
    dplyr::mutate(
      dplyr::across(dplyr::all_of(classes), \(v) dplyr::coalesce(v, 0))
    )

  if (diff) {
    panel <- .cbs_mech_first_diff(panel, classes)
  }

  empty <- tibble::tibble(
    item_cbs_code = rep(as.integer(item_code), length(classes)),
    trade_class = classes,
    factor = rep(NA_real_, length(classes))
  )
  if (nrow(panel) < length(classes)) {
    return(empty)
  }

  x_mat <- as.matrix(panel[, classes, drop = FALSE])
  active <- colSums(abs(x_mat)) > 0
  if (!any(active)) {
    return(empty)
  }
  x_act <- x_mat[, active, drop = FALSE]
  if (nrow(x_act) < ncol(x_act)) {
    return(empty)
  }
  fit <- stats::lm.fit(x_act, panel$fbs)
  coefs <- stats::setNames(rep(NA_real_, length(classes)), classes)
  act_names <- colnames(x_act)
  vals <- as.numeric(fit$coefficients)
  vals[!is.finite(vals)] <- NA_real_
  coefs[act_names] <- vals
  tibble::tibble(
    item_cbs_code = rep(as.integer(item_code), length(classes)),
    trade_class = classes,
    factor = unname(coefs)
  )
}

# Compute strictly consecutive (t - (t-1)) within-polity first differences via
# a year-keyed self-join so no year-free territorial grouping is introduced.
.cbs_mech_first_diff <- function(panel, classes) {
  val_cols <- c("fbs", classes)
  prev <- panel |>
    dplyr::mutate(year = .data$year + 1L) |>
    dplyr::rename_with(\(nm) paste0("prev_", nm), dplyr::all_of(val_cols))
  joined <- dplyr::inner_join(
    panel,
    prev,
    by = c("item_cbs_code", "year", "polity_code")
  )
  if (nrow(joined) == 0L) {
    return(panel[0L, ])
  }
  for (col in val_cols) {
    joined[[col]] <- joined[[col]] - joined[[paste0("prev_", col)]]
  }
  joined[, c("item_cbs_code", "year", "polity_code", val_cols), drop = FALSE]
}

.cbs_mech_build_summary <- function(
  base_items,
  pol_stats,
  dest_item,
  classes,
  trade_mapped,
  opts
) {
  out <- base_items |>
    dplyr::left_join(pol_stats, by = "item_cbs_code") |>
    dplyr::left_join(dest_item, by = "item_cbs_code")

  if (!is.null(trade_mapped) && nrow(classes) > 0L) {
    tr_sum <- .cbs_mech_class_summary(classes, out)
    out <- dplyr::left_join(out, tr_sum, by = "item_cbs_code")
  } else {
    out <- dplyr::mutate(
      out,
      raw_pooled_ratio = NA_real_,
      raw_fresh_share = NA_real_,
      fbs_over_raw_import = NA_real_,
      fbs_over_raw_export = NA_real_,
      fresh_import_factor = NA_real_,
      fresh_export_factor = NA_real_,
      fresh_factor_ratio = NA_real_,
      processed_import_factor = NA_real_,
      processed_export_factor = NA_real_,
      processed_factor_ratio = NA_real_,
      fd_fresh_factor_ratio = NA_real_,
      fd_proc_factor_ratio = NA_real_
    )
  }

  out |>
    dplyr::mutate(
      top_polity_code = dplyr::if_else(
        .data$mean_excess < 0 & !is.na(.data$top_missing_polity),
        .data$top_missing_polity,
        .data$top_polity_code
      ),
      mechanism = .cbs_mech_classify(dplyr::pick(dplyr::everything()), opts)
    ) |>
    dplyr::arrange(dplyr::desc(abs(.data$mean_excess)))
}

.cbs_mech_class_summary <- function(classes, base_items) {
  raw_tot <- classes |>
    dplyr::summarise(
      tot_raw_imp = sum(.data$raw_import, na.rm = TRUE),
      tot_raw_exp = sum(.data$raw_export, na.rm = TRUE),
      fresh_raw = sum(
        dplyr::if_else(
          .data$trade_class == "fresh",
          .data$raw_import + .data$raw_export,
          0
        ),
        na.rm = TRUE
      ),
      .by = "item_cbs_code"
    ) |>
    dplyr::mutate(
      raw_pooled_ratio = .cbs_diag_safe_ratio(
        .data$tot_raw_imp,
        .data$tot_raw_exp
      ),
      raw_fresh_share = .cbs_diag_safe_ratio(
        .data$fresh_raw,
        .data$tot_raw_imp + .data$tot_raw_exp
      )
    )

  fbs_tot <- base_items |>
    dplyr::transmute(
      item_cbs_code = .data$item_cbs_code,
      tot_fbs_imp = .data$mean_import * .data$n_years,
      tot_fbs_exp = .data$mean_export * .data$n_years
    )

  fresh_fac <- classes |>
    dplyr::filter(.data$trade_class == "fresh") |>
    dplyr::transmute(
      item_cbs_code = .data$item_cbs_code,
      fresh_import_factor = .data$import_factor,
      fresh_export_factor = .data$export_factor,
      fresh_factor_ratio = .data$factor_ratio,
      fd_fresh_factor_ratio = .data$fd_factor_ratio
    )

  proc_fac <- classes |>
    dplyr::filter(.data$trade_class != "fresh") |>
    dplyr::summarise(
      processed_import_factor = .cbs_mech_wt_mean(
        .data$import_factor,
        .data$raw_import
      ),
      processed_export_factor = .cbs_mech_wt_mean(
        .data$export_factor,
        .data$raw_export
      ),
      processed_factor_ratio = .cbs_mech_pos_ratio(
        .cbs_mech_wt_mean(.data$import_factor, .data$raw_import),
        .cbs_mech_wt_mean(.data$export_factor, .data$raw_export)
      ),
      fd_proc_factor_ratio = .cbs_mech_pos_ratio(
        .cbs_mech_wt_mean(.data$fd_import_factor, .data$raw_import),
        .cbs_mech_wt_mean(.data$fd_export_factor, .data$raw_export)
      ),
      .by = "item_cbs_code"
    )

  raw_tot |>
    dplyr::left_join(fbs_tot, by = "item_cbs_code") |>
    dplyr::mutate(
      fbs_over_raw_import = .cbs_diag_safe_ratio(
        .data$tot_fbs_imp,
        .data$tot_raw_imp
      ),
      fbs_over_raw_export = .cbs_diag_safe_ratio(
        .data$tot_fbs_exp,
        .data$tot_raw_exp
      )
    ) |>
    dplyr::select(
      "item_cbs_code",
      "raw_pooled_ratio",
      "raw_fresh_share",
      "fbs_over_raw_import",
      "fbs_over_raw_export"
    ) |>
    dplyr::left_join(fresh_fac, by = "item_cbs_code") |>
    dplyr::left_join(proc_fac, by = "item_cbs_code")
}

.cbs_mech_classify <- function(df, opts) {
  spike_thr <- opts$spike_share
  nf_thr <- opts$non_food_share
  fr_thr <- opts$factor_ratio
  hi_ratio <- opts$ratio_bounds[2L]

  same_spike <- is.na(df$top_jump_share) |
    (df$top_jump_share >= spike_thr &
      !is.na(df$top_import_polity) &
      !is.na(df$top_jump_polity) &
      df$top_import_polity == df$top_jump_polity)
  is_spike <- !is.na(df$top_import_share) &
    df$top_import_share >= spike_thr &
    same_spike
  is_non_food <- !is.na(df$non_food_share) & df$non_food_share >= nf_thr

  eff_fresh <- dplyr::coalesce(df$fd_fresh_factor_ratio, df$fresh_factor_ratio)
  eff_proc <- dplyr::coalesce(
    df$fd_proc_factor_ratio,
    df$processed_factor_ratio
  )

  raw_fresh_asym <- !is.na(df$raw_fresh_share) &
    df$raw_fresh_share >= 0.5 &
    !is.na(df$raw_pooled_ratio) &
    df$raw_pooled_ratio > hi_ratio &
    (is.na(df$fbs_over_raw_import) | df$fbs_over_raw_import < fr_thr)
  fresh_fac_asym <- !is.na(eff_fresh) &
    eff_fresh >= fr_thr &
    (is.na(eff_proc) | eff_fresh >= 0.9 * eff_proc)
  proc_infl <- (!is.na(eff_proc) & eff_proc >= fr_thr) |
    (is.na(eff_proc) &
      !is.na(df$raw_fresh_share) &
      df$raw_fresh_share < 0.5 &
      !is.na(df$fbs_over_raw_import) &
      df$fbs_over_raw_import >= fr_thr)

  dplyr::case_when(
    !df$flagged ~ "balanced",
    df$mean_excess < 0 ~ "export_excess",
    is_spike ~ "single_country_spike",
    is_non_food ~ "import_excess_non_food",
    raw_fresh_asym | fresh_fac_asym ~ "import_excess_fresh_asymmetry",
    proc_infl ~ "processed_import_inflation",
    .default = "import_excess_unclassified"
  )
}

.cbs_mech_top_pol <- function(pols, vals) {
  ok <- !is.na(vals) & vals > 0 & !is.na(pols)
  if (!any(ok)) {
    return(NA_character_)
  }
  pols[ok][which.max(vals[ok])]
}

.cbs_mech_top_dest <- function(els, shares) {
  ok <- !is.na(shares) & shares > 0
  if (!any(ok)) {
    return("none")
  }
  els[ok][which.max(shares[ok])]
}

.cbs_mech_safe_mean <- function(x) {
  ok <- x[is.finite(x)]
  if (length(ok) == 0L) NA_real_ else mean(ok)
}

.cbs_mech_wt_mean <- function(val, wt) {
  ok <- is.finite(val) & is.finite(wt) & wt > 0
  if (!any(ok)) {
    return(NA_real_)
  }
  sum(val[ok] * wt[ok]) / sum(wt[ok])
}

.cbs_mech_pos_ratio <- function(num, den) {
  dplyr::if_else(
    is.finite(num) & is.finite(den) & num > 0 & den > 0,
    num / den,
    NA_real_
  )
}

.cbs_mech_empty_result <- function(with_old, with_trade) {
  list(
    summary = .cbs_mech_empty_summary(with_old),
    polities = .cbs_mech_empty_polities(with_old, with_trade),
    trade_classes = .cbs_mech_empty_classes(),
    destinies = .cbs_mech_empty_destinies(with_old)
  )
}

.cbs_mech_empty_summary <- function(with_old) {
  .cbs_diag_empty_items(with_old) |>
    dplyr::mutate(
      top_import_share = double(),
      top_import_polity = character(),
      top_jump_share = double(),
      top_jump_polity = character(),
      missing_polity_import_gap = double(),
      missing_polity_export_gap = double(),
      top_missing_polity = character(),
      top_polity_code = character(),
      food_share = double(),
      feed_share = double(),
      processing_share = double(),
      other_uses_share = double(),
      non_food_share = double(),
      dominant_destiny = character(),
      raw_pooled_ratio = double(),
      raw_fresh_share = double(),
      fbs_over_raw_import = double(),
      fbs_over_raw_export = double(),
      fresh_import_factor = double(),
      fresh_export_factor = double(),
      fresh_factor_ratio = double(),
      processed_import_factor = double(),
      processed_export_factor = double(),
      processed_factor_ratio = double(),
      fd_fresh_factor_ratio = double(),
      fd_proc_factor_ratio = double(),
      mechanism = character()
    )
}

.cbs_mech_empty_polities <- function(with_old, with_trade) {
  out <- tibble::tibble(
    item_cbs_code = integer(),
    year = integer(),
    polity_code = character(),
    import = double(),
    export = double(),
    food = double(),
    feed = double(),
    processing = double(),
    other_uses = double(),
    in_fbs_new = logical(),
    excess = double(),
    non_food_share = double()
  )
  if (with_old) {
    out <- dplyr::mutate(
      out,
      old_import = double(),
      old_export = double(),
      import_jump = double(),
      export_jump = double()
    )
  }
  if (with_trade) {
    out <- dplyr::mutate(
      out,
      raw_import = double(),
      raw_export = double(),
      import_over_raw = double(),
      export_over_raw = double()
    )
  }
  out
}

.cbs_mech_empty_classes <- function() {
  tibble::tibble(
    item_cbs_code = integer(),
    trade_class = character(),
    raw_import = double(),
    raw_export = double(),
    raw_ratio = double(),
    raw_share = double(),
    import_factor = double(),
    export_factor = double(),
    fd_import_factor = double(),
    fd_export_factor = double(),
    factor_ratio = double(),
    fd_factor_ratio = double()
  )
}

.cbs_mech_empty_destinies <- function(with_old) {
  out <- tibble::tibble(
    item_cbs_code = integer(),
    element = character(),
    global_value = double(),
    global_share = double(),
    importer_share = double()
  )
  if (with_old) {
    out <- dplyr::mutate(out, overlap_delta = double())
  }
  out
}
