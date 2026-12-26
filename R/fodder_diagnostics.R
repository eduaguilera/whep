# Fodder back-cast and arable-land diagnostics (whep#1828) ---------------------
#
# Mechanical, read-only diagnostics that compare primary-production fodder
# harvested area against physical arable land and surface leading flat
# carry-back stretches produced by `.fill_fodder_gaps()`. Nothing here alters
# published production, footprint, or nitrogen outputs.

.check_fodder_vs_arable <- function(
  production,
  arable_land,
  fodder_cbs_codes = .item_cbs_fodder(),
  items_prod_full = whep::items_prod_full,
  min_flat_years = 3L,
  warn = FALSE
) {
  .fodder_diag_validate(
    production = production,
    arable_land = arable_land,
    fodder_cbs_codes = fodder_cbs_codes,
    min_flat_years = min_flat_years,
    warn = warn
  )
  fodder_codes <- unique(as.integer(fodder_cbs_codes))
  min_flat <- as.integer(min_flat_years)

  arable_excess <- .fodder_arable_comparison(
    production = production,
    arable_land = arable_land,
    fodder_codes = fodder_codes,
    items_prod_full = items_prod_full
  )
  flat_backfills <- .fodder_flat_backfills(
    production = production,
    fodder_codes = fodder_codes,
    min_flat_years = min_flat
  )
  summary_tbl <- .fodder_diag_summary(arable_excess, flat_backfills)

  arable_excess <- whep_carry_access(arable_excess, production, arable_land)
  flat_backfills <- whep_carry_access(flat_backfills, production, arable_land)
  summary_tbl <- whep_carry_access(summary_tbl, production, arable_land)

  if (isTRUE(warn)) {
    .warn_fodder_vs_arable(arable_excess, flat_backfills, summary_tbl)
  }

  list(
    arable_excess = arable_excess,
    flat_backfills = flat_backfills,
    summary = summary_tbl
  )
}

.fodder_diag_validate <- function(
  production,
  arable_land,
  fodder_cbs_codes,
  min_flat_years,
  warn
) {
  if (!is.data.frame(production)) {
    cli::cli_abort(
      "{.arg production} must be a data frame.",
      class = "whep_fodder_diag_invalid_arg"
    )
  }
  if (!is.data.frame(arable_land)) {
    cli::cli_abort(
      "{.arg arable_land} must be a data frame.",
      class = "whep_fodder_diag_invalid_arg"
    )
  }
  prod_req <- c(
    "year",
    "polity_code",
    "item_prod_code",
    "item_cbs_code",
    "unit",
    "value"
  )
  miss_prod <- prod_req[!rlang::has_name(production, prod_req)]
  if (length(miss_prod) > 0L) {
    cli::cli_abort(
      "{.arg production} is missing required column{?s}: {.field {miss_prod}}.",
      class = "whep_fodder_diag_missing_cols"
    )
  }
  arable_req <- c("year", "polity_code", "arable_ha")
  miss_arable <- arable_req[!rlang::has_name(arable_land, arable_req)]
  if (length(miss_arable) > 0L) {
    cli::cli_abort(
      "{.arg arable_land} is missing required column{?s}: {.field {miss_arable}}.",
      class = "whep_fodder_diag_missing_cols"
    )
  }
  valid_codes <- is.numeric(fodder_cbs_codes) &&
    length(fodder_cbs_codes) > 0L &&
    all(is.finite(fodder_cbs_codes)) &&
    all(abs(fodder_cbs_codes) <= .Machine$integer.max) &&
    all(fodder_cbs_codes == floor(fodder_cbs_codes))
  if (!valid_codes) {
    cli::cli_abort(
      "{.arg fodder_cbs_codes} must be a non-empty vector of whole numbers in integer range.",
      class = "whep_fodder_diag_invalid_arg"
    )
  }
  valid_min <- (rlang::is_scalar_integer(min_flat_years) ||
    rlang::is_scalar_double(min_flat_years)) &&
    is.finite(min_flat_years) &&
    min_flat_years >= 2 &&
    min_flat_years <= .Machine$integer.max &&
    min_flat_years == floor(min_flat_years)
  if (!valid_min) {
    cli::cli_abort(
      "{.arg min_flat_years} must be a single integer >= 2.",
      class = "whep_fodder_diag_invalid_arg"
    )
  }
  if (!rlang::is_bool(warn)) {
    cli::cli_abort(
      "{.arg warn} must be `TRUE` or `FALSE`.",
      class = "whep_fodder_diag_invalid_arg"
    )
  }
  invisible(NULL)
}

.fodder_grass_cbs_codes <- function() {
  items <- whep::items_full
  unique(as.integer(items$item_cbs_code[items$group == "Grass"]))
}

.fodder_arable_comparison <- function(
  production,
  arable_land,
  fodder_codes,
  items_prod_full
) {
  ha_rows <- tibble::as_tibble(production) |>
    dplyr::filter(
      .data$unit == "ha",
      !is.na(.data$polity_code),
      !is.na(.data$year),
      is.finite(as.numeric(.data$value))
    )
  if (nrow(ha_rows) == 0L) {
    return(whep_carry_access(.empty_arable_excess(), production, arable_land))
  }

  has_source <- rlang::has_name(ha_rows, "source")
  perennial_codes <- .item_cbs_perennial(items_prod_full)
  grass_codes <- setdiff(.fodder_grass_cbs_codes(), fodder_codes)

  ha_classified <- ha_rows |>
    dplyr::mutate(
      year = as.integer(.data$year),
      polity_code = as.character(.data$polity_code),
      item_cbs_int = as.integer(.data$item_cbs_code),
      val_num = as.numeric(.data$value),
      is_fodder = .data$item_cbs_int %in% fodder_codes,
      is_carried_back = if (has_source) {
        !is.na(.data$source) &
          as.character(.data$source) == "DM_yield_estimate_carried_backward"
      } else {
        FALSE
      },
      is_other_arable = !is.na(.data$item_cbs_int) &
        !.data$is_fodder &
        !.data$item_cbs_int %in% perennial_codes &
        !.data$item_cbs_int %in% grass_codes
    )

  by_py <- ha_classified |>
    dplyr::summarise(
      fodder_ha = sum(.data$val_num[.data$is_fodder], na.rm = TRUE),
      fodder_carried_back_ha = sum(
        .data$val_num[.data$is_fodder & .data$is_carried_back],
        na.rm = TRUE
      ),
      non_fodder_arable_ha = sum(
        .data$val_num[.data$is_other_arable],
        na.rm = TRUE
      ),
      .by = c("year", "polity_code")
    ) |>
    dplyr::filter(.data$fodder_ha > 0 | .data$non_fodder_arable_ha > 0)

  if (nrow(by_py) == 0L) {
    return(whep_carry_access(.empty_arable_excess(), production, arable_land))
  }

  arable_clean <- tibble::as_tibble(arable_land) |>
    dplyr::filter(!is.na(.data$polity_code), !is.na(.data$year)) |>
    dplyr::mutate(
      year = as.integer(.data$year),
      polity_code = as.character(.data$polity_code),
      arable_ha = as.numeric(.data$arable_ha)
    ) |>
    dplyr::summarise(
      arable_ha = if (all(is.na(.data$arable_ha))) {
        NA_real_
      } else {
        sum(.data$arable_ha, na.rm = TRUE)
      },
      .by = c("year", "polity_code")
    )

  by_py |>
    dplyr::left_join(arable_clean, by = c("year", "polity_code")) |>
    dplyr::mutate(
      total_arable_crop_ha = .data$fodder_ha + .data$non_fodder_arable_ha,
      has_arable = !is.na(.data$arable_ha) & .data$arable_ha > 0,
      fodder_arable_ratio = dplyr::if_else(
        .data$has_arable,
        .data$fodder_ha / .data$arable_ha,
        NA_real_
      ),
      fodder_excess_ha = dplyr::if_else(
        .data$has_arable,
        pmax(0, .data$fodder_ha - .data$arable_ha),
        NA_real_
      ),
      total_excess_ha = dplyr::if_else(
        .data$has_arable,
        pmax(0, .data$total_arable_crop_ha - .data$arable_ha),
        NA_real_
      ),
      carried_back_share = dplyr::if_else(
        .data$fodder_ha > 0,
        .data$fodder_carried_back_ha / .data$fodder_ha,
        0
      ),
      exceeds_arable = .data$has_arable & .data$fodder_ha > .data$arable_ha,
      total_exceeds_arable = .data$has_arable &
        .data$total_arable_crop_ha > .data$arable_ha,
      triggered_by_fodder = .data$has_arable &
        .data$non_fodder_arable_ha <= .data$arable_ha &
        .data$total_arable_crop_ha > .data$arable_ha
    ) |>
    dplyr::select(
      "year",
      "polity_code",
      "fodder_ha",
      "fodder_carried_back_ha",
      "non_fodder_arable_ha",
      "total_arable_crop_ha",
      "arable_ha",
      "fodder_arable_ratio",
      "fodder_excess_ha",
      "total_excess_ha",
      "carried_back_share",
      "exceeds_arable",
      "total_exceeds_arable",
      "triggered_by_fodder"
    ) |>
    dplyr::arrange(
      dplyr::desc(.data$fodder_excess_ha),
      .data$polity_code,
      .data$year
    ) |>
    whep_carry_access(production, arable_land)
}

.fodder_flat_backfills <- function(production, fodder_codes, min_flat_years) {
  fod_rows <- tibble::as_tibble(production) |>
    dplyr::filter(
      .data$unit == "ha",
      as.integer(.data$item_cbs_code) %in% fodder_codes,
      !is.na(.data$polity_code),
      !is.na(.data$item_prod_code),
      !is.na(.data$year),
      is.finite(as.numeric(.data$value)),
      as.numeric(.data$value) > 0
    )
  if (nrow(fod_rows) == 0L) {
    return(whep_carry_access(.empty_flat_backfills(), production))
  }

  has_source <- rlang::has_name(fod_rows, "source")
  panel <- fod_rows |>
    dplyr::mutate(
      year = as.integer(.data$year),
      polity_code = as.character(.data$polity_code),
      item_prod_code = as.character(.data$item_prod_code),
      item_cbs_code = as.integer(.data$item_cbs_code),
      val_num = as.numeric(.data$value),
      is_carried = if (has_source) {
        !is.na(.data$source) &
          as.character(.data$source) == "DM_yield_estimate_carried_backward"
      } else {
        FALSE
      },
      is_carried_fwd = if (has_source) {
        !is.na(.data$source) &
          as.character(.data$source) == "DM_yield_estimate_carried_forward"
      } else {
        FALSE
      }
    ) |>
    dplyr::summarise(
      item_cbs_code = .data$item_cbs_code[[1L]],
      ha = sum(.data$val_num, na.rm = TRUE),
      carried_ha = sum(.data$val_num[.data$is_carried], na.rm = TRUE),
      is_carried = any(.data$is_carried),
      is_carried_fwd = any(.data$is_carried_fwd),
      .by = c("year", "polity_code", "item_prod_code")
    ) |>
    dplyr::arrange(.data$polity_code, .data$item_prod_code, .data$year)

  series_key <- paste(panel$polity_code, panel$item_prod_code, sep = "\r")
  pieces <- split(panel, series_key)
  hits <- lapply(
    pieces,
    .fodder_series_backfill,
    min_flat_years = min_flat_years
  )
  hits <- hits[!vapply(hits, is.null, logical(1))]
  if (length(hits) == 0L) {
    return(whep_carry_access(.empty_flat_backfills(), production))
  }

  dplyr::bind_rows(hits) |>
    dplyr::arrange(
      dplyr::desc(.data$backfilled_ha_yr),
      .data$polity_code,
      .data$item_prod_code
    ) |>
    whep_carry_access(production)
}

.fodder_series_backfill <- function(sub, min_flat_years, rel_tol = 1e-9) {
  yrs <- sub$year
  vals <- sub$ha
  carried_vals <- if (rlang::has_name(sub, "carried_ha")) {
    sub$carried_ha
  } else {
    vals
  }
  tagged <- sub$is_carried

  if (any(tagged)) {
    carried_idx <- which(tagged)
    last_carried <- max(carried_idx)
    obs_after <- which(!tagged & seq_along(yrs) > last_carried)
    anchor_yr <- if (length(obs_after) > 0L) {
      yrs[[obs_after[[1L]]]]
    } else {
      NA_integer_
    }
    anchor_ha <- if (length(obs_after) > 0L) {
      vals[[obs_after[[1L]]]]
    } else {
      carried_vals[[carried_idx[[1L]]]]
    }
    is_flat <- all(
      abs(carried_vals[carried_idx] - anchor_ha) <=
        rel_tol * pmax(1, abs(anchor_ha))
    )
    n_bf <- length(carried_idx)
    method <- if (is_flat && n_bf >= min_flat_years) "both" else "source_tag"
    return(tibble::tibble(
      polity_code = sub$polity_code[[1L]],
      item_prod_code = sub$item_prod_code[[1L]],
      item_cbs_code = sub$item_cbs_code[[1L]],
      first_year = yrs[[carried_idx[[1L]]]],
      last_carried_year = yrs[[last_carried]],
      anchor_year = anchor_yr,
      n_backfill_years = as.integer(n_bf),
      anchor_ha = as.numeric(anchor_ha),
      backfilled_ha_yr = sum(carried_vals[carried_idx], na.rm = TRUE),
      detected_by = method
    ))
  }

  n_pts <- length(vals)
  if (n_pts < min_flat_years + 1L) {
    return(NULL)
  }
  first_val <- vals[[1L]]
  same_as_first <- abs(vals - first_val) <= rel_tol * pmax(1, abs(first_val))
  diff_idx <- which(!same_as_first)
  run_len <- if (length(diff_idx) == 0L) n_pts else diff_idx[[1L]] - 1L
  n_bf <- run_len - 1L
  if (n_bf < min_flat_years) {
    return(NULL)
  }
  if (any(sub$is_carried_fwd[seq_len(run_len)])) {
    return(NULL)
  }

  anchor_yr <- if (length(diff_idx) > 0L) yrs[[run_len]] else NA_integer_
  tibble::tibble(
    polity_code = sub$polity_code[[1L]],
    item_prod_code = sub$item_prod_code[[1L]],
    item_cbs_code = sub$item_cbs_code[[1L]],
    first_year = yrs[[1L]],
    last_carried_year = yrs[[n_bf]],
    anchor_year = anchor_yr,
    n_backfill_years = as.integer(n_bf),
    anchor_ha = as.numeric(first_val),
    backfilled_ha_yr = sum(vals[seq_len(n_bf)], na.rm = TRUE),
    detected_by = "flat_run"
  )
}

.fodder_diag_summary <- function(arable_excess, flat_backfills) {
  exc <- arable_excess[arable_excess$exceeds_arable, , drop = FALSE]
  exc_bf <- exc[exc$fodder_carried_back_ha > 0, , drop = FALSE]
  tibble::tibble(
    n_polity_years_checked = sum(
      !is.na(arable_excess$arable_ha) & arable_excess$arable_ha > 0
    ),
    n_exceeds_arable = as.integer(nrow(exc)),
    n_polities_exceeds_arable = length(unique(exc$polity_code)),
    total_fodder_excess_ha = sum(exc$fodder_excess_ha, na.rm = TRUE),
    n_exceeds_with_backfill = as.integer(nrow(exc_bf)),
    backfill_driven_excess_ha = sum(exc_bf$fodder_excess_ha, na.rm = TRUE),
    backfill_attrib_excess_ha = sum(
      pmin(exc_bf$fodder_excess_ha, exc_bf$fodder_carried_back_ha),
      na.rm = TRUE
    ),
    n_total_exceeds_arable = sum(arable_excess$total_exceeds_arable),
    n_triggered_by_fodder = sum(arable_excess$triggered_by_fodder),
    n_flat_backfill_series = as.integer(nrow(flat_backfills)),
    total_backfilled_ha_yr = sum(flat_backfills$backfilled_ha_yr, na.rm = TRUE)
  )
}

.warn_fodder_vs_arable <- function(arable_excess, flat_backfills, summary_tbl) {
  n_exc <- summary_tbl$n_exceeds_arable
  n_pol <- summary_tbl$n_polities_exceeds_arable
  n_ser <- summary_tbl$n_flat_backfill_series
  if (n_exc == 0L && n_ser == 0L) {
    return(invisible(NULL))
  }
  top_pol <- character(0)
  if (n_exc > 0L) {
    exc <- arable_excess[arable_excess$exceeds_arable, , drop = FALSE]
    totals <- tapply(exc$fodder_excess_ha, exc$polity_code, sum, na.rm = TRUE)
    totals <- sort(totals, decreasing = TRUE)
    totals <- utils::head(totals, 5L)
    top_pol <- paste0(
      names(totals),
      " (",
      round(as.numeric(totals) / 1e6, 2),
      " Mha-yr)"
    )
  }
  excess_mha <- round(summary_tbl$total_fodder_excess_ha / 1e6, 2)
  bf_mha <- round(summary_tbl$total_backfilled_ha_yr / 1e6, 2)
  msgs <- c(
    "!" = "Fodder area exceeds physical arable land in {n_exc}
      {cli::qty(n_exc)}polity-year{?s} across {n_pol}
      {cli::qty(n_pol)}polit{?y/ies} ({excess_mha} Mha-yr excess) and {n_ser}
      fodder series show leading flat carry-back ({bf_mha} Mha-yr)."
  )
  if (length(top_pol) > 0L) {
    msgs <- c(msgs, "*" = "Largest arable excess: {.val {top_pol}}.")
  }
  msgs <- c(msgs, "i" = "Diagnostic only (whep#1828); no values were modified.")
  cli::cli_warn(msgs, class = "whep_warn_fodder_exceeds_arable")
  invisible(NULL)
}

.empty_arable_excess <- function() {
  tibble::tibble(
    year = integer(0),
    polity_code = character(0),
    fodder_ha = numeric(0),
    fodder_carried_back_ha = numeric(0),
    non_fodder_arable_ha = numeric(0),
    total_arable_crop_ha = numeric(0),
    arable_ha = numeric(0),
    fodder_arable_ratio = numeric(0),
    fodder_excess_ha = numeric(0),
    total_excess_ha = numeric(0),
    carried_back_share = numeric(0),
    exceeds_arable = logical(0),
    total_exceeds_arable = logical(0),
    triggered_by_fodder = logical(0)
  )
}

.empty_flat_backfills <- function() {
  tibble::tibble(
    polity_code = character(0),
    item_prod_code = character(0),
    item_cbs_code = integer(0),
    first_year = integer(0),
    last_carried_year = integer(0),
    anchor_year = integer(0),
    n_backfill_years = integer(0),
    anchor_ha = numeric(0),
    backfilled_ha_yr = numeric(0),
    detected_by = character(0)
  )
}
