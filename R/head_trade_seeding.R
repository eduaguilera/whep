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
    empty <- .hts_empty_result(scale_factor)
    return(list(
      groups = .carry_access_from(empty$groups, btd, cbs),
      by_item = .carry_access_from(empty$by_item, btd, cbs),
      matrix_checks = .carry_access_from(empty$matrix_checks, btd, cbs),
      summary = .carry_access_from(empty$summary, btd, cbs)
    ))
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
    groups = .carry_access_from(groups, btd, cbs),
    by_item = .carry_access_from(by_item, btd, cbs),
    matrix_checks = .carry_access_from(matrix_checks, btd, cbs),
    summary = .carry_access_from(summary_tbl, btd, cbs)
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
    return(whep_carry_access(
      tibble::tibble(
        year = integer(),
        item_cbs_code = integer(),
        seed_unit = character(),
        n_units = integer(),
        has_tonnes = logical()
      ),
      btd
    ))
  }

  yr <- btd$year
  it <- btd$item_cbs_code
  u_chr <- as.character(btd$unit)
  u_vals <- unique(u_chr[!is.na(u_chr)])
  u_id <- data.table::chmatch(u_chr, u_vals)

  dt_keys <- unique(data.table::setDT(list(year = yr, item_cbs_code = it)))
  n_grp <- nrow(dt_keys)
  n_units <- integer(n_grp)
  has_tonnes <- logical(n_grp)
  only_unit <- rep.int(NA_character_, n_grp)

  non_na <- which(!is.na(u_id))
  if (length(non_na) > 0L) {
    ton_id <- match("tonnes", u_vals)
    u_sub <- u_id[non_na]
    dt_u <- unique(data.table::setDT(list(
      year = yr[non_na],
      item_cbs_code = it[non_na],
      u_id = u_sub
    )))
    is_ton <- if (is.na(ton_id)) {
      integer(nrow(dt_u))
    } else {
      as.integer(dt_u$u_id == ton_id)
    }
    dt_u[, ("is_ton") := is_ton]
    agg <- dt_u[,
      list(
        n_units = .N,
        first_id = u_id[[1L]],
        n_ton = sum(is_ton)
      ),
      by = c("year", "item_cbs_code")
    ]
    hit <- .match_year_item(
      agg$year,
      agg$item_cbs_code,
      dt_keys$year,
      dt_keys$item_cbs_code
    )
    n_units[hit] <- agg$n_units
    has_tonnes[hit] <- agg$n_ton > 0L
    is_sole <- agg$n_units == 1L
    if (any(is_sole)) {
      only_unit[hit[is_sole]] <- u_vals[agg$first_id[is_sole]]
    }
  }

  seed_unit <- ifelse(
    has_tonnes,
    "tonnes",
    ifelse(n_units == 1L, only_unit, NA_character_)
  )
  out <- .fast_tbl(
    list(
      year = dt_keys$year,
      item_cbs_code = dt_keys$item_cbs_code,
      seed_unit = seed_unit,
      n_units = n_units,
      has_tonnes = has_tonnes
    ),
    n_grp
  )
  .carry_access_from(out, btd)
}

# Filter `btd` rows under `method_seed_unit = "match_single_unit"` and drop
# `unit` to match `.seed_bilateral_trade()`'s contract.
.hts_seed_single_unit <- function(btd, unit_map = .hts_single_unit_map(btd)) {
  if (nrow(btd) == 0L) {
    out <- btd
    out$unit <- NULL
    return(whep_carry_access(out, btd))
  }

  hit <- .match_year_item(
    btd$year,
    btd$item_cbs_code,
    unit_map$year,
    unit_map$item_cbs_code
  )
  has_ton <- unit_map$has_tonnes[hit]
  n_u <- unit_map$n_units[hit]
  su <- unit_map$seed_unit[hit]
  u <- btd$unit

  is_dual_drop <- !is.na(has_ton) & has_ton & (is.na(u) | u != "tonnes")
  if (any(is_dual_drop)) {
    .hts_warn_single_unit_drop(.slice_btd_rows(btd, is_dual_drop))
  }

  is_mixed_drop <- !is.na(has_ton) & !has_ton & !is.na(n_u) & n_u > 1L
  if (any(is_mixed_drop)) {
    .hts_warn_mixed_non_mass(.slice_btd_rows(btd, is_mixed_drop))
  }

  keep <- !is.na(su) & !is.na(u) & u == su
  out <- .slice_btd_rows(btd, keep)
  out$unit <- NULL
  .carry_access_from(out, btd)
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
  yr <- clean_btd$year
  it <- clean_btd$item_cbs_code
  u <- clean_btd$unit
  val <- as.numeric(clean_btd$value)

  is_non_na <- !is.na(u)
  is_ton <- is_non_na & u == "tonnes"
  is_head <- is_non_na & u == "heads"
  is_other <- is_non_na & !is_ton & !is_head
  val_clean <- ifelse(is.na(val), 0, val)
  val_ton <- ifelse(is_ton, val_clean, 0)
  val_head <- ifelse(is_head, val_clean, 0)

  dt <- data.table::setDT(list(
    year = yr,
    item_cbs_code = it,
    is_ton = as.integer(is_ton),
    is_head = as.integer(is_head),
    is_other = as.integer(is_other),
    val_ton = val_ton,
    val_head = val_head
  ))
  agg <- dt[,
    list(
      n_rows_tonnes = sum(is_ton),
      n_rows_heads = sum(is_head),
      n_rows_other = sum(is_other),
      total_tonnes = sum(val_ton),
      total_heads = sum(val_head)
    ),
    by = c("year", "item_cbs_code")
  ]
  data.table::setorderv(agg, c("year", "item_cbs_code"), na.last = TRUE)

  n_grp <- nrow(agg)
  n_distinct_units <- integer(n_grp)
  only_unit <- rep.int(NA_character_, n_grp)

  present_u <- NULL
  non_na_idx <- which(is_non_na)
  if (length(non_na_idx) > 0L) {
    present_u <- unique(data.table::setDT(list(
      year = yr[non_na_idx],
      item_cbs_code = it[non_na_idx],
      unit = u[non_na_idx]
    )))
    u_cnt <- present_u[,
      list(n_u = .N, first_u = unit[[1L]]),
      by = c("year", "item_cbs_code")
    ]
    hit <- .match_year_item(
      u_cnt$year,
      u_cnt$item_cbs_code,
      agg$year,
      agg$item_cbs_code
    )
    n_distinct_units[hit] <- u_cnt$n_u
    is_sole <- u_cnt$n_u == 1L
    if (any(is_sole)) {
      only_unit[hit[is_sole]] <- u_cnt$first_u[is_sole]
    }
  }

  n_ton <- agg$n_rows_tonnes
  n_head <- agg$n_rows_heads
  n_oth <- agg$n_rows_other
  status_tonnes <- ifelse(n_ton > 0L, "seeded_tonnes", "dropped_seedless")
  seed_unit_tonnes <- ifelse(n_ton > 0L, "tonnes", NA_character_)
  status_sgl <- ifelse(
    n_ton > 0L,
    "seeded_tonnes",
    ifelse(
      n_distinct_units == 1L,
      "recovered_single_unit",
      "dropped_mixed_units"
    )
  )
  seed_unit_sgl <- ifelse(
    n_ton > 0L,
    "tonnes",
    ifelse(n_distinct_units == 1L, only_unit, NA_character_)
  )
  rec_sgl <- status_tonnes == "dropped_seedless" &
    status_sgl == "recovered_single_unit"

  grp <- tibble::new_tibble(
    list(
      year = agg$year,
      item_cbs_code = agg$item_cbs_code,
      in_live_animal_codes = agg$item_cbs_code %in% live_codes,
      unit_regime = .hts_unit_regime(n_ton, n_head, n_oth, n_distinct_units),
      n_distinct_units = n_distinct_units,
      n_rows_tonnes = n_ton,
      n_rows_heads = n_head,
      n_rows_other = n_oth,
      total_tonnes = agg$total_tonnes,
      total_heads = agg$total_heads,
      status_tonnes = status_tonnes,
      seed_unit_tonnes = seed_unit_tonnes,
      status_match_single_unit = status_sgl,
      seed_unit_match_single_unit = seed_unit_sgl,
      recovered_by_match_single_unit = rec_sgl
    ),
    nrow = n_grp
  )

  tgt <- .hts_attach_target_status(
    grp,
    clean_btd,
    margin_units,
    present_u = present_u
  )
  mixed_chk <- .hts_group_mixed_check(
    tgt$n_distinct_units,
    tgt$n_rows_tonnes,
    tgt$seed_unit_tonnes,
    tgt$seed_unit_match_single_unit,
    tgt$seed_unit_target
  )

  out <- .fast_tbl(
    list(
      year = tgt$year,
      item_cbs_code = tgt$item_cbs_code,
      in_live_animal_codes = tgt$in_live_animal_codes,
      in_cbs = tgt$in_cbs,
      margin_unit = tgt$margin_unit,
      unit_regime = tgt$unit_regime,
      n_distinct_units = tgt$n_distinct_units,
      n_rows_tonnes = tgt$n_rows_tonnes,
      n_rows_heads = tgt$n_rows_heads,
      n_rows_other = tgt$n_rows_other,
      total_tonnes = tgt$total_tonnes,
      total_heads = tgt$total_heads,
      status_tonnes = tgt$status_tonnes,
      seed_unit_tonnes = tgt$seed_unit_tonnes,
      status_match_single_unit = tgt$status_match_single_unit,
      seed_unit_match_single_unit = tgt$seed_unit_match_single_unit,
      status_target = tgt$status_target,
      seed_unit_target = tgt$seed_unit_target,
      recovered_by_match_single_unit = tgt$recovered_by_match_single_unit,
      recovered_by_target = tgt$recovered_by_target,
      seed_margin_mismatch_tonnes = tgt$seed_margin_mismatch_tonnes,
      seed_margin_mismatch_single = tgt$seed_margin_mismatch_single,
      mixed_unit_contamination = mixed_chk
    ),
    n_grp
  )
  .carry_access_from(out, clean_btd, margin_units)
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

.hts_attach_target_status <- function(
  grp,
  clean_btd,
  margin_units,
  present_u = NULL
) {
  n_grp <- nrow(grp)
  if (is.null(margin_units)) {
    grp$in_cbs <- rep(NA, n_grp)
    grp$margin_unit <- rep(NA_character_, n_grp)
    grp$status_target <- rep(NA_character_, n_grp)
    grp$seed_unit_target <- rep(NA_character_, n_grp)
    grp$recovered_by_target <- rep(NA, n_grp)
    grp$seed_margin_mismatch_tonnes <- rep(NA, n_grp)
    grp$seed_margin_mismatch_single <- rep(NA, n_grp)
    return(grp)
  }

  mu_hit <- .match_year_item(
    grp$year,
    grp$item_cbs_code,
    as.integer(margin_units$year),
    as.integer(margin_units$item_cbs_code)
  )
  in_cbs <- !is.na(mu_hit)
  m_unit <- rep(NA_character_, n_grp)
  m_unit[in_cbs] <- as.character(margin_units$margin_unit[mu_hit[in_cbs]])
  eff_target <- ifelse(is.na(m_unit), "tonnes", m_unit)

  if (is.null(present_u)) {
    non_na <- which(!is.na(clean_btd$unit))
    present_u <- unique(data.table::setDT(list(
      year = clean_btd$year[non_na],
      item_cbs_code = clean_btd$item_cbs_code[non_na],
      unit = clean_btd$unit[non_na]
    )))
  }

  has_m_rows <- logical(n_grp)
  if (nrow(present_u) > 0L) {
    u_all <- unique(c(present_u$unit, eff_target))
    p_key <- paste(
      present_u$year,
      present_u$item_cbs_code,
      data.table::chmatch(present_u$unit, u_all),
      sep = "\r"
    )
    g_key <- paste(
      grp$year,
      grp$item_cbs_code,
      data.table::chmatch(eff_target, u_all),
      sep = "\r"
    )
    has_m_rows <- !is.na(data.table::chmatch(g_key, p_key))
  }

  status_target <- ifelse(has_m_rows, "seeded_target", "dropped_seedless")
  seed_unit_target <- ifelse(has_m_rows, eff_target, NA_character_)
  grp$in_cbs <- in_cbs
  grp$margin_unit <- m_unit
  grp$status_target <- status_target
  grp$seed_unit_target <- seed_unit_target
  grp$recovered_by_target <- grp$status_tonnes == "dropped_seedless" &
    status_target == "seeded_target"
  grp$seed_margin_mismatch_tonnes <- ifelse(
    in_cbs & !is.na(grp$seed_unit_tonnes),
    grp$seed_unit_tonnes != m_unit,
    FALSE
  )
  grp$seed_margin_mismatch_single <- ifelse(
    in_cbs & !is.na(grp$seed_unit_match_single_unit),
    grp$seed_unit_match_single_unit != m_unit,
    FALSE
  )
  grp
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
  anchored <- groups[!is.na(groups$in_cbs) & groups$in_cbs, , drop = FALSE]
  n_anc <- nrow(anchored)
  if (n_anc == 0L) {
    return(.hts_empty_matrix_checks())
  }
  ord <- order(anchored$year, anchored$item_cbs_code)
  anchored <- anchored[ord, , drop = FALSE]

  u_clean <- clean_btd$unit
  keep_std <- !is.na(u_clean) &
    !is.na(data.table::chmatch(u_clean, c("tonnes", "heads")))
  btd_std <- .slice_btd_rows(clean_btd, keep_std)

  codes <- .get_all_country_codes(btd_std, cbs_prep)
  areas <- levels(codes)
  n_areas <- length(areas)
  cbs_bal <- cbs_prep[,
    c("year", "item_cbs_code", "polity_code", "unit", "export", "import"),
    drop = FALSE
  ]

  # Every anchored group uses at most two distinct seed units ("tonnes" or
  # "heads") across all three policies; balance each needed (group, seed_unit)
  # once instead of running IPF three times on identical seeds.
  bt_tonnes <- .hts_balance_policy(btd_std, cbs_bal, codes, "tonnes")

  need_head_sgl <- !is.na(anchored$seed_unit_match_single_unit) &
    anchored$seed_unit_match_single_unit == "heads"
  need_head_tgt <- !is.na(anchored$seed_unit_target) &
    anchored$seed_unit_target == "heads"
  need_head <- need_head_sgl | need_head_tgt
  bt_heads <- if (any(need_head)) {
    head_y <- anchored$year[need_head]
    head_i <- anchored$item_cbs_code[need_head]
    b_keep <- btd_std$unit == "heads" &
      !is.na(.match_year_item(
        btd_std$year,
        btd_std$item_cbs_code,
        head_y,
        head_i
      ))
    c_keep <- !is.na(.match_year_item(
      cbs_bal$year,
      cbs_bal$item_cbs_code,
      head_y,
      head_i
    ))
    .hts_balance_policy(
      .slice_btd_rows(btd_std, b_keep),
      cbs_bal[c_keep, , drop = FALSE],
      codes,
      "match_single_unit"
    )
  } else {
    NULL
  }

  idx_ton <- if (nrow(bt_tonnes) > 0L) {
    .match_year_item(
      anchored$year,
      anchored$item_cbs_code,
      bt_tonnes$year,
      bt_tonnes$item_cbs_code
    )
  } else {
    rep.int(NA_integer_, n_anc)
  }
  idx_head <- if (!is.null(bt_heads) && nrow(bt_heads) > 0L) {
    .match_year_item(
      anchored$year,
      anchored$item_cbs_code,
      bt_heads$year,
      bt_heads$item_cbs_code
    )
  } else {
    rep.int(NA_integer_, n_anc)
  }

  # Pre-index CBS rows, observed heads flows, and present units once in O(N).
  cbs_dt <- data.table::setDT(list(
    year = cbs_prep$year,
    item_cbs_code = cbs_prep$item_cbs_code
  ))
  cbs_g <- cbs_dt[, list(.rows = list(.I)), by = c("year", "item_cbs_code")]
  cbs_hit <- .match_year_item(
    anchored$year,
    anchored$item_cbs_code,
    cbs_g$year,
    cbs_g$item_cbs_code
  )
  cbs_rows_list <- cbs_g[[".rows"]]

  head_rows_idx <- which(btd_std$unit == "heads")
  obs_head_hit <- rep.int(NA_integer_, n_anc)
  obs_head_rows <- NULL
  btd_head_from <- NULL
  btd_head_to <- NULL
  btd_head_val <- NULL
  if (length(head_rows_idx) > 0L) {
    h_dt <- data.table::setDT(list(
      year = btd_std$year[head_rows_idx],
      item_cbs_code = btd_std$item_cbs_code[head_rows_idx]
    ))
    h_g <- h_dt[, list(.rows = list(.I)), by = c("year", "item_cbs_code")]
    obs_head_hit <- .match_year_item(
      anchored$year,
      anchored$item_cbs_code,
      h_g$year,
      h_g$item_cbs_code
    )
    obs_head_rows <- h_g[[".rows"]]
    btd_head_from <- data.table::chmatch(
      as.character(btd_std$from_code[head_rows_idx]),
      areas
    )
    btd_head_to <- data.table::chmatch(
      as.character(btd_std$to_code[head_rows_idx]),
      areas
    )
    btd_head_val <- as.numeric(btd_std$value[head_rows_idx])
    btd_head_val[is.na(btd_head_val)] <- 0
  }

  ton_rows_idx <- which(btd_std$unit == "tonnes")
  has_std_ton <- if (length(ton_rows_idx) > 0L) {
    u_ton <- unique(data.table::setDT(list(
      year = btd_std$year[ton_rows_idx],
      item_cbs_code = btd_std$item_cbs_code[ton_rows_idx]
    )))
    !is.na(.match_year_item(
      anchored$year,
      anchored$item_cbs_code,
      u_ton$year,
      u_ton$item_cbs_code
    ))
  } else {
    logical(n_anc)
  }
  has_std_head <- !is.na(obs_head_hit)

  anc_yr <- as.integer(anchored$year)
  anc_item <- as.integer(anchored$item_cbs_code)
  anc_mu <- as.character(anchored$margin_unit)
  sgl_su_want <- anchored$seed_unit_match_single_unit
  tgt_su_want <- anchored$seed_unit_target

  has_m_ton <- logical(n_anc)
  has_m_sgl <- logical(n_anc)
  has_m_tgt <- logical(n_anc)
  su_ton <- rep.int(NA_character_, n_anc)
  su_sgl <- rep.int(NA_character_, n_anc)
  su_tgt <- rep.int(NA_character_, n_anc)
  io_fallback <- logical(n_anc)
  io_lost <- numeric(n_anc)
  tvd_ton_tgt <- rep.int(NA_real_, n_anc)
  tvd_sgl_tgt <- rep.int(NA_real_, n_anc)
  tvd_tgt_obs <- rep.int(NA_real_, n_anc)
  tvd_ton_obs <- rep.int(NA_real_, n_anc)
  scale_diff <- rep.int(NA_real_, n_anc)
  mixed_flag <- logical(n_anc)

  shared_dn <- list(areas, areas)
  ton_mats <- if (nrow(bt_tonnes) > 0L) bt_tonnes$bilateral_trade else NULL
  head_mats <- if (!is.null(bt_heads) && nrow(bt_heads) > 0L) {
    bt_heads$bilateral_trade
  } else {
    NULL
  }

  for (i in seq_len(n_anc)) {
    ti <- idx_ton[[i]]
    hi <- idx_head[[i]]

    m_ton <- if (!is.na(ti)) ton_mats[[ti]] else NULL
    cur_su_ton <- if (!is.na(ti)) "tonnes" else NA_character_

    sw <- sgl_su_want[[i]]
    if (!is.na(sw) && sw == "tonnes" && !is.na(ti)) {
      m_sgl <- m_ton
      cur_su_sgl <- "tonnes"
    } else if (!is.na(sw) && sw == "heads" && !is.na(hi)) {
      m_sgl <- head_mats[[hi]]
      cur_su_sgl <- "heads"
    } else {
      m_sgl <- NULL
      cur_su_sgl <- NA_character_
    }

    tw <- tgt_su_want[[i]]
    if (!is.na(tw) && tw == "tonnes" && !is.na(ti)) {
      m_tgt <- m_ton
      cur_su_tgt <- "tonnes"
    } else if (!is.na(tw) && tw == "heads" && !is.na(hi)) {
      m_tgt <- head_mats[[hi]]
      cur_su_tgt <- "heads"
    } else {
      m_tgt <- NULL
      cur_su_tgt <- NA_character_
    }

    oh_i <- obs_head_hit[[i]]
    obs_heads <- if (!is.na(oh_i)) {
      r_idx <- obs_head_rows[[oh_i]]
      rr <- btd_head_from[r_idx]
      cc <- btd_head_to[r_idx]
      vv <- btd_head_val[r_idx]
      ok <- !is.na(rr) & !is.na(cc)
      mat <- .fill_matrix_indexed(
        n_areas,
        n_areas,
        rr[ok] + (cc[ok] - 1L) * n_areas,
        vv[ok]
      )
      mat[is.na(mat)] <- 0
      dimnames(mat) <- shared_dn
      mat
    } else {
      NULL
    }

    c_i <- cbs_hit[[i]]
    cbs_yi <- if (!is.na(c_i)) {
      cbs_prep[cbs_rows_list[[c_i]], , drop = FALSE]
    } else {
      cbs_prep[0L, , drop = FALSE]
    }

    m_ref <- if (!is.null(m_tgt)) {
      m_tgt
    } else if (!is.null(m_sgl)) {
      m_sgl
    } else {
      m_ton
    }

    has_m_ton[[i]] <- !is.null(m_ton)
    has_m_sgl[[i]] <- !is.null(m_sgl)
    has_m_tgt[[i]] <- !is.null(m_tgt)
    su_ton[[i]] <- cur_su_ton
    su_sgl[[i]] <- cur_su_sgl
    su_tgt[[i]] <- cur_su_tgt
    io_fallback[[i]] <- is.null(m_ton)
    io_lost[[i]] <- .hts_import_share_lost(cbs_yi, is.null(m_ton))
    tvd_ton_tgt[[i]] <- .hts_partner_tvd(m_ton, m_tgt)
    tvd_sgl_tgt[[i]] <- .hts_partner_tvd(m_sgl, m_tgt)
    tvd_tgt_obs[[i]] <- .hts_partner_tvd(m_tgt, obs_heads)
    tvd_ton_obs[[i]] <- .hts_partner_tvd(m_ton, obs_heads)
    scale_diff[[i]] <- .hts_scale_invariance_mat(
      m_ref,
      cbs_yi,
      areas,
      scale_factor
    )
    mixed_flag[[i]] <- .hts_check_su_present(
      cur_su_ton,
      has_std_ton[[i]],
      has_std_head[[i]]
    ) ||
      .hts_check_su_present(
        cur_su_sgl,
        has_std_ton[[i]],
        has_std_head[[i]]
      ) ||
      .hts_check_su_present(
        cur_su_tgt,
        has_std_ton[[i]],
        has_std_head[[i]]
      )
  }

  .fast_tbl(
    list(
      year = anc_yr,
      item_cbs_code = anc_item,
      margin_unit = anc_mu,
      has_matrix_tonnes = has_m_ton,
      has_matrix_match_single_unit = has_m_sgl,
      has_matrix_target = has_m_tgt,
      seed_unit_tonnes = su_ton,
      seed_unit_match_single_unit = su_sgl,
      seed_unit_target = su_tgt,
      io_identity_fallback_tonnes = io_fallback,
      io_import_share_lost = io_lost,
      tvd_tonnes_vs_target = tvd_ton_tgt,
      tvd_single_vs_target = tvd_sgl_tgt,
      tvd_target_vs_obs_heads = tvd_tgt_obs,
      tvd_tonnes_vs_obs_heads = tvd_ton_obs,
      scale_invariance_max_diff = scale_diff,
      mixed_unit_contamination = mixed_flag
    ),
    n_anc
  )
}

.hts_scale_invariance_mat <- function(mat, cbs_yi, areas, scale_factor) {
  if (is.null(mat)) {
    return(NA_real_)
  }
  n <- length(areas)
  each_n <- rep.int(n, n)
  if (rlang::has_name(cbs_yi, "production")) {
    trade_mat <- if (
      is.matrix(mat) &&
        identical(rownames(mat), areas) &&
        identical(colnames(mat), areas)
    ) {
      mat
    } else {
      .extract_trade_matrix(mat, areas)
    }
    own_orig <- numeric(n)
    own_scaled <- numeric(n)
    if (nrow(cbs_yi) > 0L) {
      idx <- data.table::chmatch(cbs_yi$polity_code, areas)
      valid <- !is.na(idx)
      if (any(valid)) {
        prod_v <- as.numeric(cbs_yi$production[valid])
        prod_v[is.na(prod_v)] <- 0
        exp_v <- if (rlang::has_name(cbs_yi, "export")) {
          v <- as.numeric(cbs_yi$export[valid])
          v[is.na(v)] <- 0
          v
        } else {
          numeric(sum(valid))
        }
        sw_v <- if (rlang::has_name(cbs_yi, "stock_withdrawal")) {
          v <- as.numeric(cbs_yi$stock_withdrawal[valid])
          v[is.na(v)] <- 0
          v
        } else {
          numeric(sum(valid))
        }
        own_orig[idx[valid]] <- pmax(prod_v + sw_v - exp_v, 0)
        own_scaled[idx[valid]] <- pmax(
          prod_v * scale_factor + sw_v * scale_factor - exp_v * scale_factor,
          0
        )
      }
    }
    m_orig <- trade_mat
    diag(m_orig) <- own_orig
    m_scaled <- trade_mat * scale_factor
    diag(m_scaled) <- own_scaled
  } else {
    m_orig <- mat
    m_scaled <- mat * scale_factor
    n <- nrow(m_orig)
    each_n <- rep.int(n, ncol(m_orig))
  }
  cs_orig <- .colSums(m_orig, n, ncol(m_orig))
  cs_orig[cs_orig == 0] <- 1
  s_orig <- m_orig * rep.int(1 / cs_orig, each_n)
  cs_scaled <- .colSums(m_scaled, n, ncol(m_scaled))
  cs_scaled[cs_scaled == 0] <- 1
  s_scaled <- m_scaled * rep.int(1 / cs_scaled, each_n)
  max(abs(s_orig - s_scaled))
}

.hts_balance_policy <- function(df, cbs_bal, codes, policy) {
  nested <- suppressWarnings(
    .nest_by_year_item_code(df, cbs_bal, codes, "drop", policy)
  )
  if (nrow(nested) == 0L) {
    return(nested)
  }
  .process_bilateral_trade(nested, codes)
}

.hts_check_su_present <- function(su, has_ton, has_head) {
  if (is.na(su)) {
    return(FALSE)
  }
  if (!nzchar(su)) {
    return(TRUE)
  }
  if (su == "tonnes") {
    return(!has_ton)
  }
  if (su == "heads") {
    return(!has_head)
  }
  TRUE
}

# Export-weighted total-variation distance between two N x N trade matrices
# (rows = exporters, columns = importers), weighted by reference row sums `ref`.
.hts_partner_tvd <- function(mat, ref) {
  if (is.null(mat) || is.null(ref)) {
    return(NA_real_)
  }
  nr <- nrow(ref)
  nc <- ncol(ref)
  rs_ref <- .rowSums(ref, nr, nc)
  w_total <- sum(rs_ref)
  if (w_total <= 0) {
    return(NA_real_)
  }
  if (identical(mat, ref)) {
    return(0)
  }
  rs_mat <- .rowSums(mat, nr, nc)
  active <- which(rs_ref > 0)
  n_act <- length(active)
  rs_r <- rs_ref[active]
  rs_m <- rs_mat[active]
  pos <- rs_m > 0
  tvds <- rep.int(1, n_act)
  if (any(pos)) {
    act_pos <- active[pos]
    p_ref <- ref[act_pos, , drop = FALSE] / rs_r[pos]
    p_mat <- mat[act_pos, , drop = FALSE] / rs_m[pos]
    tvds[pos] <- 0.5 * .rowSums(abs(p_mat - p_ref), length(act_pos), nc)
  }
  sum(rs_r * tvds) / w_total
}

.hts_import_share_lost <- function(cbs_yi, is_dropped) {
  if (!rlang::has_name(cbs_yi, "production")) {
    return(NA_real_)
  }
  if (!isTRUE(is_dropped)) {
    return(0)
  }
  imp <- sum(cbs_yi$import, na.rm = TRUE)
  prod <- as.numeric(cbs_yi$production)
  prod[is.na(prod)] <- 0
  exp_v <- if (rlang::has_name(cbs_yi, "export")) {
    v <- as.numeric(cbs_yi$export)
    v[is.na(v)] <- 0
    v
  } else {
    numeric(nrow(cbs_yi))
  }
  sw <- if (rlang::has_name(cbs_yi, "stock_withdrawal")) {
    v <- as.numeric(cbs_yi$stock_withdrawal)
    v[is.na(v)] <- 0
    v
  } else {
    numeric(nrow(cbs_yi))
  }
  own <- sum(pmax(prod + sw - exp_v, 0), na.rm = TRUE)
  denom <- own + imp
  if (denom <= 0) 0 else imp / denom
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
