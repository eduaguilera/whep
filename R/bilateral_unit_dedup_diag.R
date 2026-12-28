# Unit-aware export-preference deduplication diagnostic for whep#2000.
#
# Quantifies cross-unit bilateral trade mirror rows dropped by
# `.clean_bilateral_trade(dedup_unit_policy = "legacy_unitless")` relative to
# `dedup_unit_policy = "by_unit"`, grouped by year, `item_cbs_code`, and `unit`,
# and evaluates downstream `get_bilateral_trade()` IPF partner-share shifts
# without changing any default in `get_bilateral_trade()` (Policy 18).

#' Diagnose cross-unit drops in bilateral trade mirror deduplication
#'
#' @description
#' Audits how export-preference mirror deduplication in
#' `.clean_bilateral_trade()` behaves under `dedup_unit_policy =
#' "legacy_unitless"` (the default under Policy 18) versus
#' `dedup_unit_policy = "by_unit"` (`whep#2000`).
#'
#' Under `"legacy_unitless"`, `.flow_direction_key()` keys mirror pairs on
#' `(from_code, to_code, year, item_cbs_code)` without `unit`. When an exporter
#' reports a directed live-animal flow in `heads` and the importer reports the
#' same directed flow in `tonnes` (or vice versa), the export row suppresses the
#' cross-unit import row. Under `"by_unit"`, `.flow_direction_key()` includes
#' `unit` so cross-unit reports stay distinct while same-unit export and import
#' mirror reports still deduplicate by export preference.
#'
#' When `cbs` is supplied and `compute_ipf = TRUE`, the diagnostic also balances
#' both cleaned tables onto `cbs` under `method_seed_unit` using the same
#' `.nest_by_year_item_code()` and `.process_bilateral_trade()` path as
#' [get_bilateral_trade()], reporting per-matrix L1 differences and
#' export-weighted partner-share total-variation distance (TVD).
#'
#' This function is read-only and leaves all defaults in
#' [get_bilateral_trade()] unchanged.
#'
#' @param btd Data frame or tibble of pre-deduplication bilateral trade rows in
#'   the [build_detailed_trade()] / `bilateral_trade` pin schema (`year`,
#'   `polity_code` or `reporting_polity_code` or `area_code`,
#'   `partner_polity_code` or `area_code_partner`, `element`, `item_cbs_code`,
#'   `unit`, `value`).
#' @param cbs Optional wide CBS tibble with columns `year`, `item_cbs_code`,
#'   `polity_code` (or legacy `area_code`), `unit`, `export`, and `import`.
#'   Required only when `compute_ipf = TRUE`.
#' @param method_seed_unit Seed-unit policy passed to the downstream IPF
#'   comparison when `compute_ipf = TRUE`. One of `"target"` (default),
#'   `"tonnes"`, or `"match_single_unit"`.
#' @param live_animal_codes Optional numeric vector of live-animal
#'   `item_cbs_code` values used to separate live-animal and non-live items in
#'   the rollups. Defaults to `.live_animal_cbs_codes()`.
#' @param compute_ipf Logical scalar. When `TRUE` (default whenever `cbs` is
#'   supplied), runs downstream trade-matrix balancing under both deduplication
#'   policies to measure IPF partner-share shifts.
#'
#' @return Named list of four tibbles:
#'   - `by_year_item_unit`: One row per `(year, item_cbs_code, unit)` in the
#'     `"by_unit"` deduplicated table with `item_cbs_name`,
#'     `in_live_animal_codes`, row counts (`n_rows_legacy`, `n_rows_by_unit`,
#'     `n_rows_dropped`), summed quantities (`value_legacy`, `value_by_unit`,
#'     `value_dropped`), and `share_value_dropped`.
#'   - `by_unit`: Per-`unit` rollup of affected items (total, live-animal, and
#'     non-live), dropped year range, row counts, and dropped quantities.
#'   - `ipf_shifts`: One row per balanced `(year, item_cbs_code)` when
#'     `compute_ipf = TRUE` and `cbs` is supplied (0-row typed tibble
#'     otherwise), with matrix presence, seed units, `n_seed_rows_dropped`,
#'     total balanced flows, `max_abs_cell_diff`, `l1_diff`, `rel_l1_diff`,
#'     `export_weighted_tvd`, and `shares_shifted`.
#'   - `summary`: One-row rollup of input, legacy, by-unit, and dropped row
#'     counts (overall and by `heads`, `tonnes`, and other units), dropped
#'     quantities in `heads` and `tonnes`, affected item counts, dropped year
#'     range, and IPF shift summary.
#'
#' @export
#'
#' @examples
#' btd <- tibble::tribble(
#'   ~year, ~polity_code,    ~partner_polity_code, ~element, ~item_cbs_code, ~unit,    ~value,
#'   2016L, "FRA-1919-2025", "DEU-1990-2025",      "export", 1053L,          "heads",  10000,
#'   2016L, "DEU-1990-2025", "FRA-1919-2025",      "import", 1053L,          "tonnes", 20,
#'   2016L, "FRA-1919-2025", "ESP-1800-2025",      "export", 1053L,          "tonnes", 30,
#'   2016L, "ESP-1800-2025", "FRA-1919-2025",      "import", 1053L,          "heads",  15000,
#'   2016L, "FRA-1919-2025", "NLD-1830-2025",      "export", 1053L,          "heads",  5000,
#'   2016L, "DEU-1990-2025", "ESP-1800-2025",      "export", 1053L,          "heads",  10000,
#'   2016L, "DEU-1990-2025", "NLD-1830-2025",      "export", 1053L,          "heads",  10000
#' )
#' cbs <- tibble::tribble(
#'   ~year, ~item_cbs_code, ~polity_code,    ~unit,   ~export, ~import,
#'   2016L, 1053L,          "FRA-1919-2025", "heads", 30000,   0,
#'   2016L, 1053L,          "DEU-1990-2025", "heads", 20000,   10000,
#'   2016L, 1053L,          "ESP-1800-2025", "heads", 0,       25000,
#'   2016L, 1053L,          "NLD-1830-2025", "heads", 0,       15000
#' )
#' diag <- diagnose_bilateral_unit_dedup(btd, cbs)
#' diag$summary[, c(
#'   "n_rows_dropped",
#'   "value_dropped_heads",
#'   "value_dropped_tonnes",
#'   "n_matrices_shifted"
#' )]
diagnose_bilateral_unit_dedup <- function(
  btd,
  cbs = NULL,
  method_seed_unit = c("target", "tonnes", "match_single_unit"),
  live_animal_codes = NULL,
  compute_ipf = !is.null(cbs)
) {
  seed_method <- rlang::arg_match(method_seed_unit)
  .bud_validate_inputs(btd, cbs, live_animal_codes, compute_ipf)

  live_codes <- if (is.null(live_animal_codes)) {
    as.integer(.live_animal_cbs_codes())
  } else {
    unique(as.integer(live_animal_codes))
  }

  clean_legacy <- .clean_bilateral_trade(
    btd,
    resolve_legacy = TRUE,
    dedup_unit_policy = "legacy_unitless"
  )
  clean_by_unit <- .clean_bilateral_trade(
    btd,
    resolve_legacy = TRUE,
    dedup_unit_policy = "by_unit"
  )

  cbs_prep <- if (is.null(cbs)) NULL else .bud_prepare_cbs(cbs)

  if (nrow(clean_by_unit) == 0L) {
    return(.bud_carry_all(
      .bud_empty_result(
        n_rows_input = nrow(btd),
        has_cbs = !is.null(cbs_prep),
        seed_method = seed_method
      ),
      btd,
      cbs
    ))
  }

  by_yiu <- .bud_build_by_year_item_unit(
    clean_legacy,
    clean_by_unit,
    live_codes
  )
  by_unit <- .bud_build_by_unit(by_yiu)
  ipf_shifts <- if (isTRUE(compute_ipf) && !is.null(cbs_prep)) {
    .bud_eval_ipf(
      clean_legacy,
      clean_by_unit,
      cbs_prep,
      seed_method,
      by_yiu
    )
  } else {
    .bud_empty_ipf_shifts()
  }
  summary_tbl <- .bud_build_summary(
    n_rows_input = nrow(btd),
    by_yiu = by_yiu,
    ipf_shifts = ipf_shifts,
    has_cbs = !is.null(cbs_prep),
    seed_method = seed_method
  )

  .bud_carry_all(
    list(
      by_year_item_unit = by_yiu,
      by_unit = by_unit,
      ipf_shifts = ipf_shifts,
      summary = summary_tbl
    ),
    btd,
    cbs
  )
}

# -- Input validation and preparation -----------------------------------------

.bud_validate_inputs <- function(btd, cbs, live_animal_codes, compute_ipf) {
  if (!is.data.frame(btd)) {
    cli::cli_abort(
      "{.arg btd} must be a data frame or tibble.",
      class = "whep_bud_invalid_arg"
    )
  }
  if (!is.null(cbs) && !is.data.frame(cbs)) {
    cli::cli_abort(
      "{.arg cbs} must be a data frame, tibble, or NULL.",
      class = "whep_bud_invalid_arg"
    )
  }
  if (
    !is.null(live_animal_codes) &&
      (!is.numeric(live_animal_codes) || anyNA(live_animal_codes))
  ) {
    cli::cli_abort(
      "{.arg live_animal_codes} must be a numeric vector with no NA, or NULL.",
      class = "whep_bud_invalid_arg"
    )
  }
  if (
    !is.logical(compute_ipf) ||
      length(compute_ipf) != 1L ||
      is.na(compute_ipf)
  ) {
    cli::cli_abort(
      "{.arg compute_ipf} must be TRUE or FALSE.",
      class = "whep_bud_invalid_arg"
    )
  }
  if (isTRUE(compute_ipf) && is.null(cbs)) {
    cli::cli_abort(
      "{.arg cbs} must be supplied when {.arg compute_ipf} is TRUE.",
      class = "whep_bud_invalid_arg"
    )
  }
  invisible(NULL)
}

.bud_prepare_cbs <- function(cbs) {
  cbs <- .ensure_polity_key(cbs)
  req <- c("year", "item_cbs_code", "polity_code", "unit", "export", "import")
  missing <- setdiff(req, names(cbs))
  if (length(missing) > 0L) {
    cli::cli_abort(
      "Missing required column{?s} in {.arg cbs}: {.field {missing}}.",
      class = "whep_bud_missing_cols"
    )
  }
  cbs |>
    dplyr::select(
      "year",
      "item_cbs_code",
      "polity_code",
      "unit",
      "export",
      "import"
    ) |>
    dplyr::mutate(
      year = as.integer(.data$year),
      item_cbs_code = as.integer(.data$item_cbs_code),
      polity_code = as.character(.data$polity_code)
    )
}

.bud_item_names_lut <- function() {
  whep::items_cbs |>
    dplyr::transmute(
      item_cbs_code = as.integer(.data$item_cbs_code),
      item_cbs_name = as.character(.data$item_cbs_name)
    ) |>
    dplyr::distinct(.data$item_cbs_code, .keep_all = TRUE)
}

# -- Drop tabulation by (year, item, unit) and by unit ------------------------

.bud_agg_dedup <- function(df, n_col, val_col) {
  out <- df |>
    dplyr::summarise(
      n_rows = dplyr::n(),
      val_sum = sum(.data$value, na.rm = TRUE),
      .by = c("year", "item_cbs_code", "unit")
    )
  names(out)[names(out) == "n_rows"] <- n_col
  names(out)[names(out) == "val_sum"] <- val_col
  out
}

.bud_build_by_year_item_unit <- function(
  clean_legacy,
  clean_by_unit,
  live_codes
) {
  agg_by_unit <- .bud_agg_dedup(
    clean_by_unit,
    "n_rows_by_unit",
    "value_by_unit"
  )
  agg_legacy <- .bud_agg_dedup(
    clean_legacy,
    "n_rows_legacy",
    "value_legacy"
  )

  agg_by_unit |>
    dplyr::left_join(agg_legacy, by = c("year", "item_cbs_code", "unit")) |>
    dplyr::mutate(
      n_rows_legacy = as.integer(dplyr::coalesce(.data$n_rows_legacy, 0L)),
      n_rows_by_unit = as.integer(.data$n_rows_by_unit),
      n_rows_dropped = as.integer(.data$n_rows_by_unit - .data$n_rows_legacy),
      value_legacy = dplyr::coalesce(.data$value_legacy, 0),
      value_dropped = dplyr::if_else(
        .data$n_rows_dropped == 0L,
        0,
        .data$value_by_unit - .data$value_legacy
      ),
      share_value_dropped = dplyr::if_else(
        .data$value_by_unit > 0,
        .data$value_dropped / .data$value_by_unit,
        0
      ),
      in_live_animal_codes = .data$item_cbs_code %in% live_codes
    ) |>
    dplyr::left_join(.bud_item_names_lut(), by = "item_cbs_code") |>
    dplyr::select(
      "year",
      "item_cbs_code",
      "item_cbs_name",
      "in_live_animal_codes",
      "unit",
      "n_rows_legacy",
      "n_rows_by_unit",
      "n_rows_dropped",
      "value_legacy",
      "value_by_unit",
      "value_dropped",
      "share_value_dropped"
    ) |>
    dplyr::arrange(.data$year, .data$item_cbs_code, .data$unit)
}

.bud_build_by_unit <- function(by_yiu) {
  by_yiu |>
    dplyr::summarise(
      n_items_affected = length(unique(
        .data$item_cbs_code[.data$n_rows_dropped > 0L]
      )),
      n_live_items_affected = length(unique(
        .data$item_cbs_code[
          .data$n_rows_dropped > 0L & .data$in_live_animal_codes
        ]
      )),
      n_non_live_items_affected = length(unique(
        .data$item_cbs_code[
          .data$n_rows_dropped > 0L & !.data$in_live_animal_codes
        ]
      )),
      year_min_dropped = .bud_safe_year_min(
        .data$year[.data$n_rows_dropped > 0L]
      ),
      year_max_dropped = .bud_safe_year_max(
        .data$year[.data$n_rows_dropped > 0L]
      ),
      n_rows_legacy = sum(.data$n_rows_legacy),
      n_rows_by_unit = sum(.data$n_rows_by_unit),
      n_rows_dropped = sum(.data$n_rows_dropped),
      value_legacy = sum(.data$value_legacy),
      value_by_unit = sum(.data$value_by_unit),
      value_dropped = sum(.data$value_dropped),
      .by = "unit"
    ) |>
    dplyr::mutate(
      share_value_dropped = dplyr::if_else(
        .data$value_by_unit > 0,
        .data$value_dropped / .data$value_by_unit,
        0
      )
    ) |>
    dplyr::arrange(.data$unit)
}

.bud_safe_year_min <- function(yrs) {
  if (length(yrs) == 0L) NA_integer_ else as.integer(min(yrs))
}

.bud_safe_year_max <- function(yrs) {
  if (length(yrs) == 0L) NA_integer_ else as.integer(max(yrs))
}

# -- Downstream IPF comparison ------------------------------------------------

.bud_eval_ipf <- function(
  clean_legacy,
  clean_by_unit,
  cbs_prep,
  seed_method,
  by_yiu
) {
  codes <- .get_all_country_codes(clean_by_unit, cbs_prep)
  bt_legacy <- .bud_balance_trade(clean_legacy, cbs_prep, codes, seed_method)
  bt_by_unit <- .bud_balance_trade(clean_by_unit, cbs_prep, codes, seed_method)

  keys <- dplyr::bind_rows(
    dplyr::select(bt_legacy, "year", "item_cbs_code"),
    dplyr::select(bt_by_unit, "year", "item_cbs_code")
  ) |>
    dplyr::distinct(.data$year, .data$item_cbs_code) |>
    dplyr::arrange(.data$year, .data$item_cbs_code)

  if (nrow(keys) == 0L) {
    return(.bud_empty_ipf_shifts())
  }

  seed_drops <- by_yiu |>
    dplyr::mutate(
      norm_unit = dplyr::if_else(
        !is.na(.data$unit) &
          .data$unit %in% c("Head", "1000 Head", "1000 heads"),
        "heads",
        .data$unit
      )
    ) |>
    dplyr::summarise(
      n_seed_rows_dropped = sum(.data$n_rows_dropped),
      .by = c("year", "item_cbs_code", "norm_unit")
    )

  rows <- purrr::map(
    seq_len(nrow(keys)),
    function(i) {
      .bud_eval_one_ipf(
        yr = keys$year[[i]],
        item = keys$item_cbs_code[[i]],
        bt_legacy = bt_legacy,
        bt_by_unit = bt_by_unit,
        seed_method = seed_method
      )
    }
  )

  dplyr::bind_rows(rows) |>
    dplyr::left_join(
      seed_drops,
      by = c("year", "item_cbs_code", "seed_unit_by_unit" = "norm_unit"),
      na_matches = "never"
    ) |>
    dplyr::mutate(
      n_seed_rows_dropped = as.integer(
        dplyr::coalesce(.data$n_seed_rows_dropped, 0L)
      )
    ) |>
    dplyr::left_join(.bud_item_names_lut(), by = "item_cbs_code") |>
    dplyr::select(
      "year",
      "item_cbs_code",
      "item_cbs_name",
      "margin_unit",
      "method_seed_unit",
      "seed_unit_legacy",
      "seed_unit_by_unit",
      "has_matrix_legacy",
      "has_matrix_by_unit",
      "n_seed_rows_dropped",
      "total_flow_legacy",
      "total_flow_by_unit",
      "max_abs_cell_diff",
      "l1_diff",
      "rel_l1_diff",
      "export_weighted_tvd",
      "shares_shifted"
    ) |>
    dplyr::arrange(.data$year, .data$item_cbs_code)
}

.bud_balance_trade <- function(clean_btd, cbs_prep, codes, seed_method) {
  nested <- suppressWarnings(
    .nest_by_year_item_code(
      clean_btd,
      cbs_prep,
      codes,
      method = "drop",
      seed_method = seed_method
    )
  )
  if (nrow(nested) == 0L) {
    return(nested)
  }
  .process_bilateral_trade(nested, codes)
}

.bud_pick_row <- function(bt, yr, item) {
  if (nrow(bt) == 0L) {
    return(bt)
  }
  dplyr::filter(bt, .data$year == yr, .data$item_cbs_code == item)
}

.bud_eval_one_ipf <- function(yr, item, bt_legacy, bt_by_unit, seed_method) {
  r_leg <- .bud_pick_row(bt_legacy, yr, item)
  r_uni <- .bud_pick_row(bt_by_unit, yr, item)

  has_leg <- nrow(r_leg) == 1L
  has_uni <- nrow(r_uni) == 1L
  m_leg <- if (has_leg) r_leg$bilateral_trade[[1L]] else NULL
  m_uni <- if (has_uni) r_uni$bilateral_trade[[1L]] else NULL

  tot_leg <- if (has_leg) sum(m_leg) else 0
  tot_uni <- if (has_uni) sum(m_uni) else 0
  diff_mat <- if (has_leg && has_uni) {
    abs(m_uni - m_leg)
  } else if (has_uni) {
    abs(m_uni)
  } else {
    abs(m_leg)
  }

  max_diff <- max(diff_mat)
  l1_diff <- sum(diff_mat)
  rel_l1 <- if (tot_uni > 0) {
    l1_diff / tot_uni
  } else if (tot_leg > 0) {
    l1_diff / tot_leg
  } else {
    0
  }
  tvd <- if (has_leg && !has_uni) {
    .bud_partner_tvd(NULL, m_leg)
  } else {
    .bud_partner_tvd(m_leg, m_uni)
  }
  shifted <- xor(has_leg, has_uni) || (!is.na(tvd) && tvd > 1e-12)

  tibble::tibble(
    year = as.integer(yr),
    item_cbs_code = as.integer(item),
    margin_unit = if (has_uni) {
      as.character(r_uni$unit[[1L]])
    } else {
      as.character(r_leg$unit[[1L]])
    },
    method_seed_unit = as.character(seed_method),
    seed_unit_legacy = if (has_leg) {
      as.character(r_leg$seed_unit[[1L]])
    } else {
      NA_character_
    },
    seed_unit_by_unit = if (has_uni) {
      as.character(r_uni$seed_unit[[1L]])
    } else {
      NA_character_
    },
    has_matrix_legacy = has_leg,
    has_matrix_by_unit = has_uni,
    total_flow_legacy = tot_leg,
    total_flow_by_unit = tot_uni,
    max_abs_cell_diff = max_diff,
    l1_diff = l1_diff,
    rel_l1_diff = rel_l1,
    export_weighted_tvd = tvd,
    shares_shifted = shifted
  )
}

# Export-weighted partner-share total-variation distance between `mat`
# (`legacy_unitless`) and `ref` (`by_unit`), weighted by reference row sums.
.bud_partner_tvd <- function(mat, ref) {
  if (is.null(ref)) {
    return(NA_real_)
  }
  rs_ref <- rowSums(ref)
  w_total <- sum(rs_ref)
  if (w_total <= 0) {
    if (is.null(mat) || sum(rowSums(mat)) <= 0) {
      return(0)
    }
    return(1)
  }
  if (is.null(mat)) {
    return(1)
  }
  rs_mat <- rowSums(mat)
  active <- which(rs_ref > 0)
  tvds <- vapply(
    active,
    function(i) {
      if (rs_mat[[i]] <= 0) {
        return(1)
      }
      p_ref <- ref[i, ] / rs_ref[[i]]
      p_mat <- mat[i, ] / rs_mat[[i]]
      0.5 * sum(abs(p_mat - p_ref))
    },
    numeric(1L)
  )
  sum(rs_ref[active] * tvds) / w_total
}

# -- Summary and empty constructors -------------------------------------------

.bud_build_summary <- function(
  n_rows_input,
  by_yiu,
  ipf_shifts,
  has_cbs,
  seed_method
) {
  dropped <- dplyr::filter(by_yiu, .data$n_rows_dropped > 0L)
  is_head <- !is.na(dropped$unit) & dropped$unit == "heads"
  is_tonne <- !is.na(dropped$unit) & dropped$unit == "tonnes"
  n_eval <- nrow(ipf_shifts)
  tvds <- ipf_shifts$export_weighted_tvd
  max_tvd <- if (n_eval > 0L && any(!is.na(tvds))) {
    max(tvds, na.rm = TRUE)
  } else {
    NA_real_
  }

  tibble::tibble(
    n_rows_input = as.integer(n_rows_input),
    n_rows_legacy = as.integer(sum(by_yiu$n_rows_legacy)),
    n_rows_by_unit = as.integer(sum(by_yiu$n_rows_by_unit)),
    n_rows_dropped = as.integer(sum(by_yiu$n_rows_dropped)),
    n_rows_dropped_heads = as.integer(sum(dropped$n_rows_dropped[is_head])),
    n_rows_dropped_tonnes = as.integer(sum(dropped$n_rows_dropped[is_tonne])),
    n_rows_dropped_other = as.integer(
      sum(dropped$n_rows_dropped[!is_head & !is_tonne])
    ),
    value_dropped_heads = sum(dropped$value_dropped[is_head]),
    value_dropped_tonnes = sum(dropped$value_dropped[is_tonne]),
    n_items_affected = as.integer(length(unique(dropped$item_cbs_code))),
    n_live_items_affected = as.integer(length(unique(
      dropped$item_cbs_code[dropped$in_live_animal_codes]
    ))),
    n_non_live_items_affected = as.integer(length(unique(
      dropped$item_cbs_code[!dropped$in_live_animal_codes]
    ))),
    year_min_dropped = .bud_safe_year_min(dropped$year),
    year_max_dropped = .bud_safe_year_max(dropped$year),
    has_cbs = isTRUE(has_cbs),
    method_seed_unit = as.character(seed_method),
    n_matrices_evaluated = as.integer(n_eval),
    n_matrices_shifted = as.integer(sum(ipf_shifts$shares_shifted)),
    max_export_weighted_tvd = max_tvd
  )
}

.bud_empty_ipf_shifts <- function() {
  tibble::tibble(
    year = integer(),
    item_cbs_code = integer(),
    item_cbs_name = character(),
    margin_unit = character(),
    method_seed_unit = character(),
    seed_unit_legacy = character(),
    seed_unit_by_unit = character(),
    has_matrix_legacy = logical(),
    has_matrix_by_unit = logical(),
    n_seed_rows_dropped = integer(),
    total_flow_legacy = numeric(),
    total_flow_by_unit = numeric(),
    max_abs_cell_diff = numeric(),
    l1_diff = numeric(),
    rel_l1_diff = numeric(),
    export_weighted_tvd = numeric(),
    shares_shifted = logical()
  )
}

.bud_empty_result <- function(n_rows_input, has_cbs, seed_method) {
  by_yiu <- tibble::tibble(
    year = integer(),
    item_cbs_code = integer(),
    item_cbs_name = character(),
    in_live_animal_codes = logical(),
    unit = character(),
    n_rows_legacy = integer(),
    n_rows_by_unit = integer(),
    n_rows_dropped = integer(),
    value_legacy = numeric(),
    value_by_unit = numeric(),
    value_dropped = numeric(),
    share_value_dropped = numeric()
  )
  by_unit <- tibble::tibble(
    unit = character(),
    n_items_affected = integer(),
    n_live_items_affected = integer(),
    n_non_live_items_affected = integer(),
    year_min_dropped = integer(),
    year_max_dropped = integer(),
    n_rows_legacy = integer(),
    n_rows_by_unit = integer(),
    n_rows_dropped = integer(),
    value_legacy = numeric(),
    value_by_unit = numeric(),
    value_dropped = numeric(),
    share_value_dropped = numeric()
  )
  ipf_shifts <- .bud_empty_ipf_shifts()
  summary_tbl <- .bud_build_summary(
    n_rows_input = n_rows_input,
    by_yiu = by_yiu,
    ipf_shifts = ipf_shifts,
    has_cbs = has_cbs,
    seed_method = seed_method
  )

  list(
    by_year_item_unit = by_yiu,
    by_unit = by_unit,
    ipf_shifts = ipf_shifts,
    summary = summary_tbl
  )
}

.bud_carry_all <- function(result, btd, cbs) {
  purrr::map(
    result,
    \(tbl) whep_carry_access(tbl, btd, cbs)
  )
}
