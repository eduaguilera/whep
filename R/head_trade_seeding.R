# Opt-in single-unit head-denominated trade seeding and real-data diagnostic
# for whep#1031.
#
# Provides the `"match_single_unit"` seed-unit policy helpers called by
# `.seed_bilateral_trade()` / `.nest_by_year_item_code()` in
# `R/bilateral_trade.R`, plus the exported `diagnose_head_trade_seeding()`
# audit comparing `"tonnes"`, `"match_single_unit"`, and `"target"` seeding
# without altering any default in `get_bilateral_trade()` or `build_io_model()`.

#' Diagnose head-denominated bilateral trade seeding
#'
#' @description
#' Audits how bilateral trade `(year, item_cbs_code)` groups behave under the
#' three seed-unit policies of [get_bilateral_trade()] (`"tonnes"`,
#' `"match_single_unit"`, and `"target"`), quantifying live-animal group drops,
#' single-unit head recoveries, dual-unit seed-to-margin mismatches, zero
#' mixed-unit contamination, export-weighted partner-share total-variation
#' distance (TVD), and exact column-share scale invariance under
#' `.col_normalize()` and `.item_trade_shares()` (`whep#1031`).
#'
#' In the multi-regional input-output model ([build_io_model()]), every
#' commodity trade matrix is converted to dimensionless column shares by
#' `.item_trade_shares()` via `.col_normalize()` after placing domestic own-use
#' on the diagonal. Any positive constant live weight `w` applied uniformly to
#' a head-denominated matrix and its head-denominated domestic own-use cancels
#' algebraically out of `.col_normalize()`, so a homogeneous head-count seed
#' balanced onto head-count margins requires no live-weight conversion factor.
#' Conversely, when a head-only group loses every seed cell under `"tonnes"`,
#' `.item_trade_shares()` falls back to the identity matrix and attributes
#' 100 percent of domestic supply to domestic production.
#'
#' This diagnostic is non-mutating and leaves every default in
#' [get_bilateral_trade()] and [build_io_model()] unchanged.
#'
#' @param btd Data frame or tibble of bilateral trade flows, in either the
#'   [build_detailed_trade()] / `bilateral_trade` pin schema (`year`,
#'   `polity_code` or `reporting_polity_code` or `area_code`,
#'   `partner_polity_code` or `area_code_partner`, `element`, `item_cbs_code`,
#'   `unit`, `value`) or the cleaned 6-column schema (`year`, `from_code`,
#'   `to_code`, `item_cbs_code`, `unit`, `value`). Unit labels `"Head"` and
#'   `"1000 Head"` are normalized to `"heads"` (multiplying `"1000 Head"`
#'   values by 1,000); monetary value rows (`"1000 USD"`, `"1000 US$"`) are
#'   dropped before classification.
#' @param cbs Optional wide CBS tibble with columns `year`, `item_cbs_code`,
#'   `polity_code`, `unit`, `export`, and `import` (and optionally `production`
#'   and `stock_withdrawal` for domestic own-use and IO import-share checks).
#'   Validated with `.abort_if_units_mixed()`.
#' @param live_animal_codes Optional integer vector of live-animal
#'   `item_cbs_code` values used to report live-animal-scoped totals alongside
#'   whole-table totals. Defaults to `.live_animal_cbs_codes()`.
#' @param scale_factor Positive finite numeric scalar (default `0.45`,
#'   representing a constant live weight in tonnes per head) used to verify
#'   exact column-share invariance under `.col_normalize()` and
#'   `.item_trade_shares()`.
#' @param compute_matrices Logical scalar. When `TRUE` (default whenever `cbs`
#'   is supplied), balances the CBS-anchored groups under all three seed
#'   policies to compute partner-share TVD, IO identity-fallback exposure, and
#'   `scale_invariance_max_diff`. Set `FALSE` for a lightweight census on large
#'   tables without running IPF.
#'
#' @return Named list of four tibbles:
#'   - `groups`: One row per `(year, item_cbs_code)` with unit regime,
#'     live-animal and CBS anchoring flags, observed cell counts and totals in
#'     tonnes and heads, seeding status and `seed_unit` under `"tonnes"`,
#'     `"match_single_unit"`, and `"target"`, recovery and mismatch flags, and
#'     `mixed_unit_contamination`.
#'   - `by_item`: Per-`item_cbs_code` rollup of group regimes, year ranges,
#'     recovered groups, observed bilateral cells and head counts recovered,
#'     and dual-unit mismatches.
#'   - `matrix_checks`: One row per evaluated `(year, item_cbs_code)` when
#'     `compute_matrices = TRUE` (0-row typed tibble otherwise), with matrix
#'     presence and `seed_unit` across policies, IO identity-fallback flags and
#'     lost import shares, export-weighted partner-share TVDs,
#'     `scale_invariance_max_diff`, and `mixed_unit_contamination`.
#'   - `summary`: One-row overall summary of group counts, recovered cells and
#'     head counts (whole table and live-animal-scoped), seed-to-margin
#'     mismatches, `n_mixed_unit_contaminations`, IO identity fallbacks, and
#'     `max_scale_invariance_diff`.
#'
#' @export
#'
#' @examples
#' btd <- tibble::tribble(
#'   ~year, ~item_cbs_code, ~from_code,      ~to_code,        ~unit,    ~value,
#'   2010L, 2511L,          "DEU-1990-2025", "ESP-1800-2025", "tonnes", 100,
#'   2010L, 1049L,          "DEU-1990-2025", "ESP-1800-2025", "heads",  50000
#' )
#' cbs <- tibble::tribble(
#'   ~year, ~item_cbs_code, ~polity_code,    ~unit,    ~production, ~export, ~import,
#'   2010L, 2511L,          "DEU-1990-2025", "tonnes", 500,         100,     0,
#'   2010L, 2511L,          "ESP-1800-2025", "tonnes", 400,         0,       100,
#'   2010L, 1049L,          "DEU-1990-2025", "heads",  200000,      50000,   0,
#'   2010L, 1049L,          "ESP-1800-2025", "heads",  150000,      0,       50000
#' )
#' diag <- diagnose_head_trade_seeding(btd, cbs)
#' diag$summary[, c(
#'   "n_groups_dropped_tonnes",
#'   "n_groups_recovered_single_unit",
#'   "n_mixed_unit_contaminations",
#'   "max_scale_invariance_diff"
#' )]
diagnose_head_trade_seeding <- function(
  btd,
  cbs = NULL,
  live_animal_codes = NULL,
  scale_factor = 0.45,
  compute_matrices = !is.null(cbs)
) {
  .hts_validate_inputs(
    btd,
    cbs,
    live_animal_codes,
    scale_factor,
    compute_matrices
  )
  live_codes <- if (is.null(live_animal_codes)) {
    as.integer(.live_animal_cbs_codes())
  } else {
    unique(as.integer(live_animal_codes))
  }

  clean_btd <- .hts_prepare_btd(btd)
  cbs_prep <- if (is.null(cbs)) NULL else .hts_prepare_cbs(cbs)
  margin_units <- if (is.null(cbs_prep)) NULL else .cbs_margin_units(cbs_prep)

  if (nrow(clean_btd) == 0L) {
    return(.hts_empty_result(scale_factor))
  }

  groups <- .hts_classify_groups(clean_btd, margin_units, live_codes)
  by_item <- .hts_build_by_item(groups)
  matrix_checks <- if (isTRUE(compute_matrices) && !is.null(cbs_prep)) {
    .hts_eval_matrices(clean_btd, cbs_prep, groups, scale_factor)
  } else {
    .hts_empty_matrix_checks()
  }
  summary_tbl <- .hts_build_summary(
    groups,
    matrix_checks,
    has_cbs = !is.null(cbs_prep),
    scale_factor = scale_factor
  )

  list(
    groups = groups,
    by_item = by_item,
    matrix_checks = matrix_checks,
    summary = summary_tbl
  )
}

# -- Seed-unit policy helpers for get_bilateral_trade() ------------------------

# Per-(year, item_cbs_code) seed-unit map for `method_seed_unit =
# "match_single_unit"`:
# - When a group has any `"tonnes"` row, `seed_unit = "tonnes"` (non-tonnes
#   rows in that group are dropped, never mixed).
# - When a group has zero `"tonnes"` rows and all non-NA rows share a single
#   physical unit (e.g. `"heads"`), `seed_unit` is that unit.
# - When a group has zero `"tonnes"` rows and two or more distinct non-NA
#   units, `seed_unit = NA_character_` so mixing is refused.
.hts_single_unit_map <- function(btd) {
  if (nrow(btd) == 0L) {
    return(tibble::tibble(
      year = integer(),
      item_cbs_code = integer(),
      seed_unit = character(),
      n_units = integer(),
      has_tonnes = logical()
    ))
  }

  btd |>
    dplyr::summarise(
      has_tonnes = any(!is.na(.data$unit) & .data$unit == "tonnes"),
      n_units = length(unique(.data$unit[!is.na(.data$unit)])),
      only_unit = .hts_sole_unit(.data$unit),
      .by = c("year", "item_cbs_code")
    ) |>
    dplyr::mutate(
      seed_unit = dplyr::case_when(
        .data$has_tonnes ~ "tonnes",
        .data$n_units == 1L ~ .data$only_unit,
        TRUE ~ NA_character_
      )
    ) |>
    dplyr::select(
      "year",
      "item_cbs_code",
      "seed_unit",
      "n_units",
      "has_tonnes"
    )
}

.hts_sole_unit <- function(u) {
  vals <- unique(u[!is.na(u)])
  if (length(vals) == 1L) as.character(vals[[1L]]) else NA_character_
}

# Filter `btd` rows under `method_seed_unit = "match_single_unit"` and drop
# `unit` to match `.seed_bilateral_trade()`'s contract.
.hts_seed_single_unit <- function(btd, unit_map = .hts_single_unit_map(btd)) {
  if (nrow(btd) == 0L) {
    out <- btd
    out$unit <- NULL
    return(out)
  }

  joined <- btd |>
    dplyr::left_join(unit_map, by = c("year", "item_cbs_code"))

  dual_drop <- joined |>
    dplyr::filter(
      .data$has_tonnes,
      is.na(.data$unit) | .data$unit != "tonnes"
    )
  .hts_warn_single_unit_drop(dual_drop)

  mixed_drop <- joined |>
    dplyr::filter(!.data$has_tonnes, .data$n_units > 1L)
  .hts_warn_mixed_non_mass(mixed_drop)

  keep <- !is.na(joined$seed_unit) &
    !is.na(joined$unit) &
    joined$unit == joined$seed_unit

  out <- .slice_btd_rows(btd, keep)
  out$unit <- NULL
  out
}

.hts_warn_single_unit_drop <- function(dropped) {
  if (nrow(dropped) == 0L) {
    return(invisible(NULL))
  }
  units <- sort(unique(dropped$unit[!is.na(dropped$unit)]))
  items <- length(unique(dropped$item_cbs_code))
  cli::cli_warn(
    c(
      "Dropped {nrow(dropped)} non-mass bilateral trade row{?s} from \\
       dual-unit group{?s} under {.arg method_seed_unit} = \\
       {.val match_single_unit}.",
      "i" = "Dropped unit{cli::qty(length(units))}{?s}: {.val {units}}.",
      "i" = "{items} CBS item{cli::qty(items)}{?s} affected; groups carrying \\
             {.val tonnes} keep tonnes rows only so units are never mixed."
    ),
    class = "whep_btd_single_unit_drop"
  )
}

.hts_warn_mixed_non_mass <- function(dropped) {
  if (nrow(dropped) == 0L) {
    return(invisible(NULL))
  }
  groups <- dplyr::distinct(dropped, .data$year, .data$item_cbs_code)
  units <- sort(unique(dropped$unit[!is.na(dropped$unit)]))
  cli::cli_warn(
    c(
      "Refused to mix units in {nrow(groups)} non-mass bilateral trade \\
       group{?s} carrying multiple physical units.",
      "i" = "Units present: {.val {units}} across {nrow(dropped)} row{?s}.",
      "i" = "{.arg method_seed_unit} = {.val match_single_unit} retains a \\
             non-mass group only when all observed rows share one unit."
    ),
    class = "whep_btd_mixed_non_mass_seed"
  )
}

# -- Diagnostic input validation and preparation -------------------------------

.hts_validate_inputs <- function(
  btd,
  cbs,
  live_animal_codes,
  scale_factor,
  compute_matrices
) {
  if (!is.data.frame(btd)) {
    cli::cli_abort(
      "{.arg btd} must be a data frame or tibble.",
      class = "whep_hts_invalid_arg"
    )
  }
  if (!is.null(cbs) && !is.data.frame(cbs)) {
    cli::cli_abort(
      "{.arg cbs} must be a data frame, tibble, or NULL.",
      class = "whep_hts_invalid_arg"
    )
  }
  if (
    !is.null(live_animal_codes) &&
      (!is.numeric(live_animal_codes) || anyNA(live_animal_codes))
  ) {
    cli::cli_abort(
      "{.arg live_animal_codes} must be a numeric vector with no NA, or NULL.",
      class = "whep_hts_invalid_arg"
    )
  }
  if (
    !is.numeric(scale_factor) ||
      length(scale_factor) != 1L ||
      !is.finite(scale_factor) ||
      scale_factor <= 0
  ) {
    cli::cli_abort(
      "{.arg scale_factor} must be a single positive finite number.",
      class = "whep_hts_invalid_arg"
    )
  }
  if (
    !is.logical(compute_matrices) ||
      length(compute_matrices) != 1L ||
      is.na(compute_matrices)
  ) {
    cli::cli_abort(
      "{.arg compute_matrices} must be TRUE or FALSE.",
      class = "whep_hts_invalid_arg"
    )
  }
  invisible(NULL)
}

.hts_prepare_btd <- function(btd) {
  has_raw <- rlang::has_name(btd, "element")
  cleaned <- if (has_raw) {
    .clean_bilateral_trade(btd, resolve_legacy = TRUE)
  } else {
    req <- c("year", "from_code", "to_code", "item_cbs_code", "unit", "value")
    missing <- setdiff(req, names(btd))
    if (length(missing) > 0L) {
      cli::cli_abort(
        c(
          "Missing required column{?s} in {.arg btd}: {.field {missing}}.",
          "i" = "Supply either {.fun build_detailed_trade} output or the \\
                 6-column cleaned schema ({.field {req}})."
        ),
        class = "whep_hts_missing_cols"
      )
    }
    tibble::tibble(
      year = as.integer(btd[["year"]]),
      from_code = as.character(btd[["from_code"]]),
      to_code = as.character(btd[["to_code"]]),
      item_cbs_code = as.integer(btd[["item_cbs_code"]]),
      unit = as.character(btd[["unit"]]),
      value = as.numeric(btd[["value"]])
    )
  }
  .hts_normalize_units(cleaned)
}

# Normalize FAOSTAT head synonyms (`Head`, `1000 Head`, `1000 heads`) to
# `"heads"` and remove monetary value rows, while keeping any other physical
# unit labels intact so mixed non-mass groups are detected rather than hidden.
.hts_normalize_units <- function(btd) {
  if (nrow(btd) == 0L) {
    return(btd)
  }
  u <- as.character(btd[["unit"]])
  keep <- !(u %in% .trade_value_units())
  btd <- .slice_btd_rows(btd, keep)
  u <- as.character(btd[["unit"]])
  val <- as.numeric(btd[["value"]])

  is_khead <- !is.na(u) & u %in% c("1000 Head", "1000 heads")
  if (any(is_khead)) {
    val[is_khead] <- val[is_khead] * 1000
    u[is_khead] <- "heads"
  }
  u[!is.na(u) & u == "Head"] <- "heads"

  btd[["unit"]] <- u
  btd[["value"]] <- val
  btd
}

.hts_prepare_cbs <- function(cbs) {
  cbs <- .ensure_polity_key(cbs)
  req <- c("year", "item_cbs_code", "polity_code", "export", "import")
  missing <- setdiff(req, names(cbs))
  if (length(missing) > 0L) {
    cli::cli_abort(
      "Missing required column{?s} in {.arg cbs}: {.field {missing}}.",
      class = "whep_hts_missing_cols"
    )
  }
  cbs |>
    dplyr::select(
      "year",
      "item_cbs_code",
      "polity_code",
      dplyr::any_of(c("unit", "production", "stock_withdrawal")),
      "export",
      "import"
    ) |>
    dplyr::mutate(
      year = as.integer(.data$year),
      item_cbs_code = as.integer(.data$item_cbs_code),
      polity_code = as.character(.data$polity_code)
    )
}

# -- Group classification and item rollup --------------------------------------

.hts_classify_groups <- function(clean_btd, margin_units, live_codes) {
  grp <- clean_btd |>
    dplyr::summarise(
      n_rows_tonnes = sum(!is.na(.data$unit) & .data$unit == "tonnes"),
      n_rows_heads = sum(!is.na(.data$unit) & .data$unit == "heads"),
      n_rows_other = sum(
        !is.na(.data$unit) & !(.data$unit %in% c("tonnes", "heads"))
      ),
      n_distinct_units = length(unique(.data$unit[!is.na(.data$unit)])),
      only_unit = .hts_sole_unit(.data$unit),
      total_tonnes = sum(
        .data$value[!is.na(.data$unit) & .data$unit == "tonnes"],
        na.rm = TRUE
      ),
      total_heads = sum(
        .data$value[!is.na(.data$unit) & .data$unit == "heads"],
        na.rm = TRUE
      ),
      .by = c("year", "item_cbs_code")
    ) |>
    dplyr::mutate(
      in_live_animal_codes = .data$item_cbs_code %in% live_codes,
      unit_regime = .hts_unit_regime(
        .data$n_rows_tonnes,
        .data$n_rows_heads,
        .data$n_rows_other,
        .data$n_distinct_units
      ),
      status_tonnes = dplyr::if_else(
        .data$n_rows_tonnes > 0L,
        "seeded_tonnes",
        "dropped_seedless"
      ),
      seed_unit_tonnes = dplyr::if_else(
        .data$n_rows_tonnes > 0L,
        "tonnes",
        NA_character_
      ),
      status_match_single_unit = dplyr::case_when(
        .data$n_rows_tonnes > 0L ~ "seeded_tonnes",
        .data$n_distinct_units == 1L ~ "recovered_single_unit",
        TRUE ~ "dropped_mixed_units"
      ),
      seed_unit_match_single_unit = dplyr::case_when(
        .data$n_rows_tonnes > 0L ~ "tonnes",
        .data$n_distinct_units == 1L ~ .data$only_unit,
        TRUE ~ NA_character_
      ),
      recovered_by_match_single_unit = .data$status_tonnes ==
        "dropped_seedless" &
        .data$status_match_single_unit == "recovered_single_unit"
    )

  grp <- .hts_attach_target_status(grp, clean_btd, margin_units)

  grp |>
    dplyr::mutate(
      mixed_unit_contamination = .hts_group_mixed_check(
        .data$n_distinct_units,
        .data$n_rows_tonnes,
        .data$seed_unit_tonnes,
        .data$seed_unit_match_single_unit,
        .data$seed_unit_target
      )
    ) |>
    dplyr::select(
      "year",
      "item_cbs_code",
      "in_live_animal_codes",
      "in_cbs",
      "margin_unit",
      "unit_regime",
      "n_distinct_units",
      "n_rows_tonnes",
      "n_rows_heads",
      "n_rows_other",
      "total_tonnes",
      "total_heads",
      "status_tonnes",
      "seed_unit_tonnes",
      "status_match_single_unit",
      "seed_unit_match_single_unit",
      "status_target",
      "seed_unit_target",
      "recovered_by_match_single_unit",
      "recovered_by_target",
      "seed_margin_mismatch_tonnes",
      "seed_margin_mismatch_single",
      "mixed_unit_contamination"
    ) |>
    dplyr::arrange(.data$year, .data$item_cbs_code)
}

.hts_unit_regime <- function(n_tonnes, n_heads, n_other, n_distinct) {
  dplyr::case_when(
    n_tonnes > 0L & n_heads == 0L & n_other == 0L ~ "tonnes_only",
    n_tonnes == 0L & n_heads > 0L & n_other == 0L ~ "heads_only",
    n_tonnes == 0L & n_heads == 0L & n_distinct == 1L ~ "single_other_unit",
    n_tonnes > 0L & n_heads > 0L & n_other == 0L ~ "dual_tonnes_and_heads",
    TRUE ~ "mixed_units"
  )
}

# Verify no policy ever selects a mixed-unit seed: every non-NA seed_unit
# must be a single concrete physical unit, and a zero-tonnes multi-unit group
# must never receive a non-NA seed_unit under `"match_single_unit"`.
.hts_group_mixed_check <- function(
  n_distinct,
  n_tonnes,
  su_tonnes,
  su_single,
  su_target
) {
  bad_tonnes <- !is.na(su_tonnes) & su_tonnes != "tonnes"
  bad_single <- !is.na(su_single) & n_tonnes == 0L & n_distinct > 1L
  bad_target <- !is.na(su_target) & !nzchar(su_target)
  bad_tonnes | bad_single | bad_target
}

.hts_attach_target_status <- function(grp, clean_btd, margin_units) {
  if (is.null(margin_units)) {
    return(
      grp |>
        dplyr::mutate(
          in_cbs = NA,
          margin_unit = NA_character_,
          status_target = NA_character_,
          seed_unit_target = NA_character_,
          recovered_by_target = NA,
          seed_margin_mismatch_tonnes = NA,
          seed_margin_mismatch_single = NA
        )
    )
  }

  mu <- margin_units |>
    dplyr::mutate(
      year = as.integer(.data$year),
      item_cbs_code = as.integer(.data$item_cbs_code),
      in_cbs = TRUE
    )
  present_units <- clean_btd |>
    dplyr::filter(!is.na(.data$unit)) |>
    dplyr::distinct(.data$year, .data$item_cbs_code, .data$unit) |>
    dplyr::mutate(has_margin_unit_rows = TRUE)

  grp |>
    dplyr::left_join(mu, by = c("year", "item_cbs_code")) |>
    dplyr::mutate(
      in_cbs = dplyr::coalesce(.data$in_cbs, FALSE),
      eff_target = dplyr::coalesce(.data$margin_unit, "tonnes")
    ) |>
    dplyr::left_join(
      present_units,
      by = c("year", "item_cbs_code", "eff_target" = "unit")
    ) |>
    dplyr::mutate(
      has_margin_unit_rows = dplyr::coalesce(.data$has_margin_unit_rows, FALSE),
      status_target = dplyr::if_else(
        .data$has_margin_unit_rows,
        "seeded_target",
        "dropped_seedless"
      ),
      seed_unit_target = dplyr::if_else(
        .data$has_margin_unit_rows,
        .data$eff_target,
        NA_character_
      ),
      recovered_by_target = .data$status_tonnes == "dropped_seedless" &
        .data$status_target == "seeded_target",
      seed_margin_mismatch_tonnes = dplyr::if_else(
        .data$in_cbs & !is.na(.data$seed_unit_tonnes),
        .data$seed_unit_tonnes != .data$margin_unit,
        FALSE
      ),
      seed_margin_mismatch_single = dplyr::if_else(
        .data$in_cbs & !is.na(.data$seed_unit_match_single_unit),
        .data$seed_unit_match_single_unit != .data$margin_unit,
        FALSE
      )
    )
}

.hts_build_by_item <- function(groups) {
  names_lut <- whep::items_cbs |>
    dplyr::transmute(
      item_cbs_code = as.integer(.data$item_cbs_code),
      item_cbs_name = as.character(.data$item_cbs_name)
    ) |>
    dplyr::distinct(.data$item_cbs_code, .keep_all = TRUE)

  groups |>
    dplyr::summarise(
      in_live_animal_codes = any(.data$in_live_animal_codes),
      n_groups = dplyr::n(),
      year_min = min(.data$year),
      year_max = max(.data$year),
      n_heads_only = sum(.data$unit_regime == "heads_only"),
      n_dual_unit = sum(.data$unit_regime == "dual_tonnes_and_heads"),
      n_mixed_units = sum(.data$unit_regime == "mixed_units"),
      n_dropped_tonnes = sum(.data$status_tonnes == "dropped_seedless"),
      n_recovered_single_unit = sum(.data$recovered_by_match_single_unit),
      n_recovered_target = if (all(is.na(.data$recovered_by_target))) {
        NA_integer_
      } else {
        sum(.data$recovered_by_target, na.rm = TRUE)
      },
      n_rows_recovered_single = sum(
        (.data$n_rows_heads + .data$n_rows_other)[
          .data$recovered_by_match_single_unit
        ]
      ),
      n_heads_recovered_single = sum(
        .data$total_heads[.data$recovered_by_match_single_unit]
      ),
      n_mismatch_tonnes = if (all(is.na(.data$seed_margin_mismatch_tonnes))) {
        NA_integer_
      } else {
        sum(.data$seed_margin_mismatch_tonnes, na.rm = TRUE)
      },
      .by = "item_cbs_code"
    ) |>
    dplyr::left_join(names_lut, by = "item_cbs_code") |>
    dplyr::relocate("item_cbs_name", .after = "item_cbs_code") |>
    dplyr::arrange(.data$item_cbs_code)
}

# -- Balanced matrix, partner-share TVD, and scale-invariance audit ------------

.hts_eval_matrices <- function(clean_btd, cbs_prep, groups, scale_factor) {
  anchored <- groups |>
    dplyr::filter(.data$in_cbs)
  if (nrow(anchored) == 0L) {
    return(.hts_empty_matrix_checks())
  }

  known_units <- c("tonnes", "heads")
  btd_std <- clean_btd |>
    dplyr::filter(!is.na(.data$unit) & .data$unit %in% known_units)
  mixed_keys <- groups |>
    dplyr::filter(.data$status_match_single_unit == "dropped_mixed_units") |>
    dplyr::select("year", "item_cbs_code")
  btd_single <- if (nrow(mixed_keys) > 0L) {
    dplyr::anti_join(btd_std, mixed_keys, by = c("year", "item_cbs_code"))
  } else {
    btd_std
  }

  codes <- .get_all_country_codes(btd_std, cbs_prep)
  cbs_bal <- cbs_prep |>
    dplyr::select(
      "year",
      "item_cbs_code",
      "polity_code",
      "unit",
      "export",
      "import"
    )

  run_policy <- function(df, policy) {
    nested <- suppressWarnings(
      .nest_by_year_item_code(df, cbs_bal, codes, "drop", policy)
    )
    if (nrow(nested) == 0L) {
      return(nested)
    }
    .process_bilateral_trade(nested, codes)
  }

  bt_tonnes <- run_policy(btd_std, "tonnes")
  bt_single <- run_policy(btd_single, "match_single_unit")
  bt_target <- run_policy(btd_std, "target")

  areas <- levels(codes)
  rows <- purrr::map(
    seq_len(nrow(anchored)),
    function(i) {
      .hts_eval_one_group(
        yr = anchored$year[[i]],
        item = anchored$item_cbs_code[[i]],
        margin_unit = anchored$margin_unit[[i]],
        btd_std = btd_std,
        cbs_prep = cbs_prep,
        bt_tonnes = bt_tonnes,
        bt_single = bt_single,
        bt_target = bt_target,
        areas = areas,
        scale_factor = scale_factor
      )
    }
  )

  dplyr::bind_rows(rows) |>
    dplyr::arrange(.data$year, .data$item_cbs_code)
}

.hts_eval_one_group <- function(
  yr,
  item,
  margin_unit,
  btd_std,
  cbs_prep,
  bt_tonnes,
  bt_single,
  bt_target,
  areas,
  scale_factor
) {
  r_ton <- .hts_pick_row(bt_tonnes, yr, item)
  r_sgl <- .hts_pick_row(bt_single, yr, item)
  r_tgt <- .hts_pick_row(bt_target, yr, item)

  m_ton <- if (nrow(r_ton) == 1L) r_ton$bilateral_trade[[1L]] else NULL
  m_sgl <- if (nrow(r_sgl) == 1L) r_sgl$bilateral_trade[[1L]] else NULL
  m_tgt <- if (nrow(r_tgt) == 1L) r_tgt$bilateral_trade[[1L]] else NULL

  obs_heads <- .hts_obs_matrix(btd_std, yr, item, "heads", areas)
  cbs_yi <- cbs_prep |>
    dplyr::filter(.data$year == yr, .data$item_cbs_code == item)

  ref_row <- if (nrow(r_tgt) == 1L) {
    r_tgt
  } else if (nrow(r_sgl) == 1L) {
    r_sgl
  } else {
    r_ton
  }

  tibble::tibble(
    year = as.integer(yr),
    item_cbs_code = as.integer(item),
    margin_unit = as.character(margin_unit),
    has_matrix_tonnes = !is.null(m_ton),
    has_matrix_match_single_unit = !is.null(m_sgl),
    has_matrix_target = !is.null(m_tgt),
    seed_unit_tonnes = if (nrow(r_ton) == 1L) {
      as.character(r_ton$seed_unit[[1L]])
    } else {
      NA_character_
    },
    seed_unit_match_single_unit = if (nrow(r_sgl) == 1L) {
      as.character(r_sgl$seed_unit[[1L]])
    } else {
      NA_character_
    },
    seed_unit_target = if (nrow(r_tgt) == 1L) {
      as.character(r_tgt$seed_unit[[1L]])
    } else {
      NA_character_
    },
    io_identity_fallback_tonnes = is.null(m_ton),
    io_import_share_lost = .hts_import_share_lost(cbs_yi, is.null(m_ton)),
    tvd_tonnes_vs_target = .hts_partner_tvd(m_ton, m_tgt),
    tvd_single_vs_target = .hts_partner_tvd(m_sgl, m_tgt),
    tvd_target_vs_obs_heads = .hts_partner_tvd(m_tgt, obs_heads),
    tvd_tonnes_vs_obs_heads = .hts_partner_tvd(m_ton, obs_heads),
    scale_invariance_max_diff = .hts_scale_invariance(
      ref_row,
      cbs_yi,
      item,
      areas,
      scale_factor
    ),
    mixed_unit_contamination = .hts_matrix_mixed_check(
      btd_std,
      yr,
      item,
      r_ton,
      r_sgl,
      r_tgt
    )
  )
}

.hts_matrix_mixed_check <- function(btd_std, yr, item, r_ton, r_sgl, r_tgt) {
  sub <- dplyr::filter(
    btd_std,
    .data$year == yr,
    .data$item_cbs_code == item,
    !is.na(.data$unit)
  )
  check_one <- function(row) {
    if (nrow(row) != 1L) {
      return(FALSE)
    }
    su <- row$seed_unit[[1L]]
    if (is.na(su) || !nzchar(su)) {
      return(TRUE)
    }
    kept_units <- unique(sub$unit[sub$unit == su])
    length(kept_units) != 1L
  }
  check_one(r_ton) || check_one(r_sgl) || check_one(r_tgt)
}

.hts_pick_row <- function(bt, yr, item) {
  if (nrow(bt) == 0L) {
    return(bt)
  }
  dplyr::filter(bt, .data$year == yr, .data$item_cbs_code == item)
}

.hts_obs_matrix <- function(btd_std, yr, item, target_unit, areas) {
  sub <- btd_std |>
    dplyr::filter(
      .data$year == yr,
      .data$item_cbs_code == item,
      .data$unit == target_unit
    )
  if (nrow(sub) == 0L) {
    return(NULL)
  }
  mat <- .build_trade_matrix(sub, length(areas), areas)
  mat[is.na(mat)] <- 0
  mat
}

# Export-weighted total-variation distance between two N x N trade matrices
# (rows = exporters, columns = importers), weighted by reference row sums `ref`.
.hts_partner_tvd <- function(mat, ref) {
  if (is.null(mat) || is.null(ref)) {
    return(NA_real_)
  }
  rs_ref <- rowSums(ref)
  w_total <- sum(rs_ref)
  if (w_total <= 0) {
    return(NA_real_)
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

.hts_import_share_lost <- function(cbs_yi, is_dropped) {
  if (!rlang::has_name(cbs_yi, "production")) {
    return(NA_real_)
  }
  if (!isTRUE(is_dropped)) {
    return(0)
  }
  imp <- sum(cbs_yi$import, na.rm = TRUE)
  sw <- if (rlang::has_name(cbs_yi, "stock_withdrawal")) {
    dplyr::coalesce(cbs_yi$stock_withdrawal, 0)
  } else {
    rep(0, nrow(cbs_yi))
  }
  own <- sum(pmax(cbs_yi$production + sw - cbs_yi$export, 0), na.rm = TRUE)
  denom <- own + imp
  if (denom <= 0) 0 else imp / denom
}

# Confirm exact column-share scale invariance under `.item_trade_shares()`
# (when `production` is present) or `.col_normalize()` when multiplying by a
# constant live weight `scale_factor`.
.hts_scale_invariance <- function(btd_row, cbs_yi, item, areas, scale_factor) {
  if (nrow(btd_row) == 0L) {
    return(NA_real_)
  }
  mat <- btd_row$bilateral_trade[[1L]]
  if (rlang::has_name(cbs_yi, "production")) {
    if (!rlang::has_name(cbs_yi, "stock_withdrawal")) {
      cbs_yi$stock_withdrawal <- 0
    }
    s_orig <- .item_trade_shares(btd_row, cbs_yi, item, areas)
    btd_scaled <- btd_row
    btd_scaled$bilateral_trade <- list(mat * scale_factor)
    cbs_scaled <- cbs_yi |>
      dplyr::mutate(
        production = .data$production * scale_factor,
        export = .data$export * scale_factor,
        import = .data$import * scale_factor,
        stock_withdrawal = .data$stock_withdrawal * scale_factor
      )
    s_scaled <- .item_trade_shares(btd_scaled, cbs_scaled, item, areas)
  } else {
    s_orig <- .col_normalize(mat)
    s_scaled <- .col_normalize(mat * scale_factor)
  }
  max(abs(as.matrix(s_orig) - as.matrix(s_scaled)))
}

# -- Summary and empty constructors --------------------------------------------

.hts_build_summary <- function(groups, matrix_checks, has_cbs, scale_factor) {
  rec_sgl <- groups$recovered_by_match_single_unit
  rec_live <- rec_sgl & groups$in_live_animal_codes
  has_mc <- nrow(matrix_checks) > 0L
  diffs <- matrix_checks$scale_invariance_max_diff
  max_diff <- if (has_mc && any(!is.na(diffs))) {
    max(diffs, na.rm = TRUE)
  } else {
    NA_real_
  }

  tibble::tibble(
    n_groups_total = nrow(groups),
    n_groups_heads_only = sum(groups$unit_regime == "heads_only"),
    n_groups_dual_unit = sum(groups$unit_regime == "dual_tonnes_and_heads"),
    n_groups_mixed_non_mass = sum(
      groups$status_match_single_unit == "dropped_mixed_units"
    ),
    n_groups_dropped_tonnes = sum(groups$status_tonnes == "dropped_seedless"),
    n_groups_recovered_single_unit = sum(rec_sgl),
    n_groups_recovered_single_live = sum(rec_live),
    n_groups_recovered_target = if (has_cbs) {
      sum(groups$recovered_by_target, na.rm = TRUE)
    } else {
      NA_integer_
    },
    n_rows_recovered_single_unit = sum(
      (groups$n_rows_heads + groups$n_rows_other)[rec_sgl]
    ),
    n_heads_recovered_single_unit = sum(groups$total_heads[rec_sgl]),
    n_rows_recovered_single_live = sum(
      (groups$n_rows_heads + groups$n_rows_other)[rec_live]
    ),
    n_heads_recovered_single_live = sum(groups$total_heads[rec_live]),
    n_groups_mismatch_tonnes = if (has_cbs) {
      sum(groups$seed_margin_mismatch_tonnes, na.rm = TRUE)
    } else {
      NA_integer_
    },
    n_groups_mismatch_single = if (has_cbs) {
      sum(groups$seed_margin_mismatch_single, na.rm = TRUE)
    } else {
      NA_integer_
    },
    n_mixed_unit_contaminations = sum(groups$mixed_unit_contamination) +
      sum(matrix_checks$mixed_unit_contamination),
    n_io_identity_fallbacks_tonnes = if (has_mc) {
      sum(matrix_checks$io_identity_fallback_tonnes)
    } else {
      NA_integer_
    },
    max_scale_invariance_diff = max_diff,
    scale_factor = as.numeric(scale_factor)
  )
}

.hts_empty_matrix_checks <- function() {
  tibble::tibble(
    year = integer(),
    item_cbs_code = integer(),
    margin_unit = character(),
    has_matrix_tonnes = logical(),
    has_matrix_match_single_unit = logical(),
    has_matrix_target = logical(),
    seed_unit_tonnes = character(),
    seed_unit_match_single_unit = character(),
    seed_unit_target = character(),
    io_identity_fallback_tonnes = logical(),
    io_import_share_lost = numeric(),
    tvd_tonnes_vs_target = numeric(),
    tvd_single_vs_target = numeric(),
    tvd_target_vs_obs_heads = numeric(),
    tvd_tonnes_vs_obs_heads = numeric(),
    scale_invariance_max_diff = numeric(),
    mixed_unit_contamination = logical()
  )
}

.hts_empty_result <- function(scale_factor) {
  groups <- tibble::tibble(
    year = integer(),
    item_cbs_code = integer(),
    in_live_animal_codes = logical(),
    in_cbs = logical(),
    margin_unit = character(),
    unit_regime = character(),
    n_distinct_units = integer(),
    n_rows_tonnes = integer(),
    n_rows_heads = integer(),
    n_rows_other = integer(),
    total_tonnes = numeric(),
    total_heads = numeric(),
    status_tonnes = character(),
    seed_unit_tonnes = character(),
    status_match_single_unit = character(),
    seed_unit_match_single_unit = character(),
    status_target = character(),
    seed_unit_target = character(),
    recovered_by_match_single_unit = logical(),
    recovered_by_target = logical(),
    seed_margin_mismatch_tonnes = logical(),
    seed_margin_mismatch_single = logical(),
    mixed_unit_contamination = logical()
  )
  by_item <- tibble::tibble(
    item_cbs_code = integer(),
    item_cbs_name = character(),
    in_live_animal_codes = logical(),
    n_groups = integer(),
    year_min = integer(),
    year_max = integer(),
    n_heads_only = integer(),
    n_dual_unit = integer(),
    n_mixed_units = integer(),
    n_dropped_tonnes = integer(),
    n_recovered_single_unit = integer(),
    n_recovered_target = integer(),
    n_rows_recovered_single = integer(),
    n_heads_recovered_single = numeric(),
    n_mismatch_tonnes = integer()
  )
  matrix_checks <- .hts_empty_matrix_checks()
  summary_tbl <- tibble::tibble(
    n_groups_total = 0L,
    n_groups_heads_only = 0L,
    n_groups_dual_unit = 0L,
    n_groups_mixed_non_mass = 0L,
    n_groups_dropped_tonnes = 0L,
    n_groups_recovered_single_unit = 0L,
    n_groups_recovered_single_live = 0L,
    n_groups_recovered_target = NA_integer_,
    n_rows_recovered_single_unit = 0L,
    n_heads_recovered_single_unit = 0,
    n_rows_recovered_single_live = 0L,
    n_heads_recovered_single_live = 0,
    n_groups_mismatch_tonnes = NA_integer_,
    n_groups_mismatch_single = NA_integer_,
    n_mixed_unit_contaminations = 0L,
    n_io_identity_fallbacks_tonnes = NA_integer_,
    max_scale_invariance_diff = NA_real_,
    scale_factor = as.numeric(scale_factor)
  )
  list(
    groups = groups,
    by_item = by_item,
    matrix_checks = matrix_checks,
    summary = summary_tbl
  )
}
