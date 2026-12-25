#' Diagnose capacity-overflow cell expansion in gridded landuse spatialization
#'
#' @description
#' Compares [build_gridded_landuse()] under `expansion_mode = "none"` (the
#' legacy default, where crops stay strictly inside their `crop_patterns` cells
#' and overloaded ceilings give way) against
#' `expansion_mode = "expand_after_threshold"` (where remaining capacity
#' overflow after `expansion_threshold` redistribution iterations expands into
#' same-polity cells with remaining cropland capacity headroom).
#'
#' Returns one row per `(year, polity/area, [unit,] item_prod_code)` with
#' baseline and post-expansion capacity overflow, area recovered, cells added,
#' and relocated hectares, plus a global summary in `attr(x, "summary")`.
#'
#' The default `expansion_threshold = 100L` follows LandInG's
#' `redist_exp_thresh = 100` (Ostberg et al. 2023, GMD 16, 3375-3406,
#' doi:10.5194/gmd-16-3375-2023).
#'
#' @inheritParams build_gridded_landuse
#' @param config Named list of optional engine settings forwarded to
#'   [build_gridded_landuse()]. Must not set `cft_mapping`, `expansion_mode`,
#'   or `expansion_threshold` (pass `expansion_threshold` directly).
#' @param expansion_threshold Positive integer iteration count after which
#'   remaining capacity overflow is expanded into same-polity headroom cells
#'   under `expansion_mode = "expand_after_threshold"`. Defaults to `100L`.
#'
#' @return A [tibble::tibble()] with one row per `(year, polity/area, item)`
#'   (plus `level_polity_code` when unit-keyed), containing:
#'   - `year`, `polity_code` or `area_code`, optional `level_polity_code`,
#'     `item_prod_code`: Grouping keys.
#'   - `target_ha`: Total allocated harvested area (rainfed plus irrigated).
#'   - `overflow_none_rf_ha`, `overflow_none_ir_ha`, `overflow_none_ha`:
#'     In-force capacity breach attributed to the crop under `"none"`.
#'   - `overflow_expanded_rf_ha`, `overflow_expanded_ir_ha`,
#'     `overflow_expanded_ha`: Residual capacity breach under
#'     `"expand_after_threshold"`.
#'   - `area_recovered_rf_ha`, `area_recovered_ir_ha`, `area_recovered_ha`:
#'     Capacity breach relieved by expansion (`overflow_none - overflow_expanded`).
#'   - `n_cells_none`, `n_cells_expanded`, `n_cells_added`: Distinct positive
#'     cells before and after expansion, and newly entered cells.
#'   - `area_expanded_cells_ha`: Harvested area placed into newly entered cells.
#'   - `area_relocated_ha`: Half the cell-level L1 shift across all cells and
#'     both water regimes.
#'   - `status`: One of `"no_overflow"`, `"fully_recovered"`,
#'     `"partially_recovered"`, or `"unrecoverable"`.
#'
#'   Carries a named list in `attr(x, "summary")` with global totals, recovery
#'   fraction, distinct expanded cells, and mass-conservation flags.
#'
#' @export
#'
#' @examples
#' country_areas <- tibble::tribble(
#'   ~year, ~polity_code,    ~item_prod_code, ~harvested_area_ha,
#'   2000L, "ARM-1991-2025", 15L,             900
#' )
#' crop_patterns <- tibble::tribble(
#'   ~lon,  ~lat,  ~item_prod_code, ~harvest_fraction,
#'   0.25,  50.25, 15L,             1
#' )
#' gridded_cropland <- tibble::tribble(
#'   ~lon,  ~lat,  ~year, ~cropland_ha,
#'   0.25,  50.25, 2000L, 500,
#'   0.75,  50.25, 2000L, 500
#' )
#' country_grid <- tibble::tribble(
#'   ~lon,  ~lat,  ~polity_code,    ~cell_area_frac,
#'   0.25,  50.25, "ARM-1991-2025", 1,
#'   0.75,  50.25, "ARM-1991-2025", 1
#' )
#' diag <- diagnose_spatialize_expansion(
#'   country_areas, crop_patterns, gridded_cropland, country_grid,
#'   expansion_threshold = 5L
#' )
#' diag[, c("polity_code", "overflow_none_ha", "area_recovered_ha", "status")]
#' attr(diag, "summary")[c("total_overflow_none_ha", "total_area_recovered_ha")]
diagnose_spatialize_expansion <- function(
  country_areas,
  crop_patterns,
  gridded_cropland,
  country_grid,
  config = list(),
  expansion_threshold = 100L
) {
  if (
    !is.list(config) ||
      (length(config) > 0L && is.null(names(config)))
  ) {
    cli::cli_abort(
      "{.arg config} must be a named list.",
      class = "whep_spe_invalid_config"
    )
  }
  expansion_threshold <- .spe_resolve_threshold(
    expansion_threshold,
    arg = "expansion_threshold"
  )
  if (!is.null(config$cft_mapping)) {
    cli::cli_abort(
      paste0(
        "{.fn diagnose_spatialize_expansion} operates at crop grain; ",
        "omit {.field cft_mapping} from {.arg config}."
      ),
      class = "whep_spe_cft_unsupported"
    )
  }
  if (!is.null(config$expansion_mode) || !is.null(config$expansion_threshold)) {
    cli::cli_abort(
      paste0(
        "Do not pass {.field expansion_mode} or {.field expansion_threshold} ",
        "in {.arg config}; pass {.arg expansion_threshold} directly."
      ),
      class = "whep_spe_invalid_config"
    )
  }

  cfg_none <- utils::modifyList(config, list(expansion_mode = "none"))
  cfg_exp <- utils::modifyList(
    config,
    list(
      expansion_mode = "expand_after_threshold",
      expansion_threshold = expansion_threshold
    )
  )

  parts_none <- .spe_run_parts_quiet(
    country_areas,
    crop_patterns,
    gridded_cropland,
    country_grid,
    cfg_none
  )
  alloc_none <- parts_none$allocation
  geo_col <- if (rlang::has_name(alloc_none, "polity_code")) {
    "polity_code"
  } else {
    "area_code"
  }
  has_unit <- rlang::has_name(alloc_none, "level_polity_code") &&
    any(!is.na(alloc_none$level_polity_code))
  group_cols <- c(
    "year",
    geo_col,
    if (has_unit) "level_polity_code",
    "item_prod_code"
  )
  cell_cols <- unique(c(
    .compartment_id_cols(alloc_none),
    "lon",
    "lat"
  ))
  br_none <- .spe_diag_breach_item(parts_none$breach, group_cols, "none")
  rm(parts_none)

  parts_exp <- .spe_run_parts_quiet(
    country_areas,
    crop_patterns,
    gridded_cropland,
    country_grid,
    cfg_exp
  )
  alloc_exp <- parts_exp$allocation
  br_exp <- .spe_diag_breach_item(parts_exp$breach, group_cols, "expanded")
  rm(parts_exp)

  cell_res <- .spe_diag_cell_stats(
    alloc_none,
    alloc_exp,
    group_cols,
    cell_cols
  )
  rm(alloc_none, alloc_exp)

  out <- .spe_diag_combine(cell_res$by_item, br_none, br_exp, group_cols)
  attr(out, "summary") <- .spe_diag_summary(
    out,
    geo_col = geo_col,
    expansion_threshold = expansion_threshold,
    n_expanded_cells = cell_res$n_expanded_cells_distinct,
    max_abs_target_diff = cell_res$max_abs_target_diff
  )
  out
}

# --- Private helpers --------------------------------------------------------

# LandInG's `redist_exp_thresh <- 100` (Ostberg et al. 2023, GMD 16,
# 3375-3406, doi:10.5194/gmd-16-3375-2023).
.spe_default_threshold <- function() {
  100L
}

.spe_resolve_mode <- function(mode, arg = "expansion_mode") {
  if (is.null(mode)) {
    mode <- "none"
  }
  rlang::arg_match0(
    mode,
    c("none", "expand_after_threshold"),
    arg_nm = arg
  )
}

.spe_resolve_threshold <- function(threshold, arg = "expansion_threshold") {
  if (is.null(threshold)) {
    return(.spe_default_threshold())
  }
  ok <- is.numeric(threshold) &&
    length(threshold) == 1L &&
    !is.na(threshold) &&
    is.finite(threshold) &&
    threshold >= 1 &&
    threshold == trunc(threshold)
  if (!ok) {
    cli::cli_abort(
      "{.arg {arg}} must be a single positive whole number.",
      class = "whep_spe_invalid_threshold"
    )
  }
  as.integer(threshold)
}

.spe_run_parts_quiet <- function(
  country_areas,
  crop_patterns,
  gridded_cropland,
  country_grid,
  config
) {
  withCallingHandlers(
    .gridded_landuse_parts(
      country_areas,
      crop_patterns,
      gridded_cropland,
      country_grid,
      config
    ),
    whep_spatialize_capacity_breach = function(w) {
      invokeRestart("muffleWarning")
    }
  )
}

# Expand remaining capacity overflow for one country (and per unit when
# unit-keyed) into same-country cells that hold positive finite headroom.
# Called from `.redistribute_country_dt()` only when
# `expansion_mode == "expand_after_threshold"` and `iter == exp_thresh` with
# `max_excess > tolerance`.
.spe_expand_country <- function(
  work,
  capacity_country,
  opts,
  tolerance = 1e-4
) {
  cell_cols <- .compartment_cell_cols(work)
  unit_keyed <- "level_polity_code" %in% opts$alloc_cols
  if (is.null(capacity_country)) {
    capacity_country <- unique(
      work[, c(cell_cols, "rf_capacity", "ir_capacity"), with = FALSE],
      by = cell_cols
    )
  } else {
    capacity_country <- data.table::as.data.table(capacity_country)
  }

  ir_res <- .spe_expand_regime(
    work,
    capacity_country,
    cell_cols,
    unit_keyed,
    regime = "irrigated",
    tolerance = tolerance
  )
  rf_res <- .spe_expand_regime(
    ir_res$work,
    capacity_country,
    cell_cols,
    unit_keyed,
    regime = "rainfed",
    tolerance = tolerance
  )
  list(work = rf_res$work, moved = isTRUE(ir_res$moved) || isTRUE(rf_res$moved))
}

.spe_regime_cols <- function(regime) {
  if (identical(regime, "irrigated")) {
    list(
      val = "irrigated_ha",
      other = "rainfed_ha",
      cap = "ir_capacity",
      method = "method_weight_irrigated",
      other_method = "method_weight_rainfed"
    )
  } else {
    list(
      val = "rainfed_ha",
      other = "irrigated_ha",
      cap = "rf_capacity",
      method = "method_weight_rainfed",
      other_method = "method_weight_irrigated"
    )
  }
}

.spe_expand_regime <- function(
  work,
  capacity_country,
  cell_cols,
  unit_keyed,
  regime,
  tolerance = 1e-4
) {
  cols <- .spe_regime_cols(regime)
  local_cell_cols <- setdiff(cell_cols, c("polity_code", "area_code"))

  cap_cells <- .spe_build_cap_cells(
    work,
    capacity_country,
    cell_cols,
    local_cell_cols,
    unit_keyed
  )

  work[cap_cells, .spe_cid := i..spe_cid, on = local_cell_cols]
  work[cap_cells, .spe_unit := i..spe_unit, on = ".spe_cid"]

  cell_tot <- work[,
    list(.spe_tot = sum(.SD[[1L]], na.rm = TRUE)),
    by = .spe_cid,
    .SDcols = cols$val
  ]
  cap_cells[, .spe_tot := 0]
  cap_cells[cell_tot, .spe_tot := i..spe_tot, on = ".spe_cid"]

  cap_vals <- as.numeric(cap_cells[[cols$cap]])
  cap_cells[, .spe_cap := cap_vals]
  cap_cells[, .spe_finite := is.finite(.spe_cap)]
  cap_cells[,
    .spe_excess := data.table::fifelse(
      .spe_finite & .spe_tot > .spe_cap + tolerance & .spe_tot > 0,
      .spe_tot - .spe_cap,
      0
    )
  ]
  cap_cells[,
    .spe_headroom := data.table::fifelse(
      .spe_finite & .spe_cap > 0 & .spe_cap - .spe_tot > tolerance,
      .spe_cap - .spe_tot,
      0
    )
  ]

  if (all(cap_cells$.spe_excess <= 0)) {
    return(list(work = .spe_drop_temp_cols(work), moved = FALSE))
  }

  unit_stats <- cap_cells[,
    list(.spe_D = sum(.spe_excess), .spe_H = sum(.spe_headroom)),
    by = .spe_unit
  ]
  unit_stats[,
    .spe_tf := data.table::fifelse(
      .spe_D > tolerance & .spe_H > tolerance,
      pmin(1, .spe_H / .spe_D),
      0
    )
  ]

  if (all(unit_stats$.spe_tf <= 0)) {
    return(list(work = .spe_drop_temp_cols(work), moved = FALSE))
  }

  cap_cells[
    unit_stats,
    `:=`(.spe_D = i..spe_D, .spe_H = i..spe_H, .spe_tf = i..spe_tf),
    on = ".spe_unit"
  ]
  cap_cells[,
    .spe_rel_frac := data.table::fifelse(
      .spe_excess > 0 & .spe_tf > 0 & .spe_tot > 0,
      .spe_tf * (.spe_excess / .spe_tot),
      0
    )
  ]

  work[cap_cells, .spe_rel_frac := i..spe_rel_frac, on = ".spe_cid"]
  val_vec <- as.numeric(work[[cols$val]])
  rel_vec <- data.table::fifelse(
    !is.na(val_vec) & val_vec > 0 & work$.spe_rel_frac > 0,
    val_vec * work$.spe_rel_frac,
    0
  )
  work[, .spe_released := rel_vec]
  if (all(rel_vec <= 0)) {
    return(list(work = .spe_drop_temp_cols(work), moved = FALSE))
  }

  data.table::set(
    work,
    i = which(rel_vec > 0),
    j = cols$val,
    value = val_vec[rel_vec > 0] - rel_vec[rel_vec > 0]
  )

  demands <- work[
    .spe_released > 0,
    list(.spe_demand = sum(.spe_released)),
    by = .(.spe_unit, item_prod_code)
  ]
  recips <- cap_cells[.spe_headroom > 0 & .spe_tf > 0]
  recips[, .spe_h_share := .spe_headroom / .spe_H]

  adds <- recips[
    demands,
    on = ".spe_unit",
    allow.cartesian = TRUE,
    nomatch = 0L
  ]
  adds[, .spe_add := .spe_demand * .spe_h_share]
  adds <- adds[.spe_add > 0]

  work <- .spe_merge_expansion(work, adds, cell_cols, cols)
  list(work = .spe_drop_temp_cols(work), moved = nrow(adds) > 0L)
}

.spe_build_cap_cells <- function(
  work,
  capacity_country,
  cell_cols,
  local_cell_cols,
  unit_keyed
) {
  keep <- c(cell_cols, "rf_capacity", "ir_capacity")
  cap_cells <- unique(
    capacity_country[, keep, with = FALSE],
    by = local_cell_cols
  )

  # Direct unit tests of `.redistribute_country_dt()` may include rows whose
  # cell has NA capacity and is absent from `capacity_country`. Keep them in
  # the cell table with non-finite capacity so `.spe_cid` is never NA.
  work_cells <- unique(work[, keep, with = FALSE], by = local_cell_cols)
  missing_cells <- work_cells[!cap_cells, on = local_cell_cols]
  if (nrow(missing_cells) > 0L) {
    cap_cells <- data.table::rbindlist(
      list(cap_cells, missing_cells),
      use.names = TRUE,
      fill = TRUE
    )
  }

  cap_cells[, .spe_cid := seq_len(.N)]
  if (unit_keyed) {
    cap_cells[, .spe_unit := .GRP, by = level_polity_code]
  } else {
    cap_cells[, .spe_unit := 1L]
  }
  cap_cells
}

.spe_merge_expansion <- function(work, adds, cell_cols, cols) {
  if (nrow(adds) == 0L) {
    return(work)
  }
  existing_keys <- unique(work[, list(.spe_cid, item_prod_code)])
  existing_keys[, .spe_exists := TRUE]
  adds[
    existing_keys,
    .spe_exists := i..spe_exists,
    on = c(".spe_cid", "item_prod_code")
  ]
  adds[is.na(.spe_exists), .spe_exists := FALSE]

  matched <- adds[
    .spe_exists == TRUE,
    list(.spe_cid, item_prod_code, .spe_add)
  ]
  if (nrow(matched) > 0L) {
    work[matched, .spe_add := i..spe_add, on = c(".spe_cid", "item_prod_code")]
    hit <- which(!is.na(work$.spe_add) & work$.spe_add > 0)
    if (length(hit) > 0L) {
      cur <- as.numeric(work[[cols$val]][hit])
      cur[is.na(cur)] <- 0
      data.table::set(
        work,
        i = hit,
        j = cols$val,
        value = cur + work$.spe_add[hit]
      )
      if (rlang::has_name(work, cols$method)) {
        m_cur <- work[[cols$method]][hit]
        data.table::set(
          work,
          i = hit,
          j = cols$method,
          value = data.table::fifelse(
            m_cur == "no_land",
            "capacity_expansion",
            m_cur
          )
        )
      }
    }
    work[, .spe_add := NULL]
  }

  new_adds <- adds[.spe_exists == FALSE]
  if (nrow(new_adds) == 0L) {
    return(work)
  }
  new_rows <- new_adds[,
    c(cell_cols, "item_prod_code", "rf_capacity", "ir_capacity"),
    with = FALSE
  ]
  data.table::set(new_rows, j = cols$val, value = new_adds$.spe_add)
  data.table::set(new_rows, j = cols$other, value = 0)
  if (rlang::has_name(work, cols$method)) {
    data.table::set(new_rows, j = cols$method, value = "capacity_expansion")
  }
  if (rlang::has_name(work, cols$other_method)) {
    data.table::set(new_rows, j = cols$other_method, value = "no_land")
  }
  if (rlang::has_name(work, "method_irrigation")) {
    crop_irr <- work[,
      list(.spe_mi = data.table::first(method_irrigation)),
      by = item_prod_code
    ]
    new_rows[crop_irr, method_irrigation := i..spe_mi, on = "item_prod_code"]
  }
  data.table::rbindlist(list(work, new_rows), use.names = TRUE, fill = TRUE)
}

.spe_drop_temp_cols <- function(work) {
  drop <- intersect(
    c(".spe_cid", ".spe_unit", ".spe_rel_frac", ".spe_released", ".spe_add"),
    names(work)
  )
  if (length(drop) > 0L) {
    work[, (drop) := NULL]
  }
  work
}

# --- Diagnostic aggregation helpers -----------------------------------------

.spe_diag_breach_item <- function(breach, group_cols, suffix) {
  rf_nm <- paste0("overflow_", suffix, "_rf_ha")
  ir_nm <- paste0("overflow_", suffix, "_ir_ha")
  if (
    is.null(breach) ||
      nrow(breach) == 0L ||
      !rlang::has_name(breach, "rf_over")
  ) {
    return(NULL)
  }
  dt <- data.table::as.data.table(breach)
  if (rlang::has_name(dt, "in_force")) {
    dt <- dt[in_force == TRUE]
  }
  if (nrow(dt) == 0L) {
    return(NULL)
  }
  out <- dt[,
    list(
      .spe_br_rf = sum(rf_over, na.rm = TRUE),
      .spe_br_ir = sum(ir_over, na.rm = TRUE)
    ),
    by = group_cols
  ]
  data.table::setnames(out, c(".spe_br_rf", ".spe_br_ir"), c(rf_nm, ir_nm))
  out
}

.spe_diag_cell_stats <- function(alloc_none, alloc_exp, group_cols, cell_cols) {
  row_keys <- unique(c("year", cell_cols, "item_prod_code"))
  dt_none <- data.table::as.data.table(alloc_none)[,
    list(
      .spe_rf_none = sum(rainfed_ha, na.rm = TRUE),
      .spe_ir_none = sum(irrigated_ha, na.rm = TRUE)
    ),
    by = row_keys
  ]
  dt_exp <- data.table::as.data.table(alloc_exp)[,
    list(
      .spe_rf_exp = sum(rainfed_ha, na.rm = TRUE),
      .spe_ir_exp = sum(irrigated_ha, na.rm = TRUE)
    ),
    by = row_keys
  ]
  joined <- merge(dt_none, dt_exp, by = row_keys, all = TRUE)
  joined[is.na(.spe_rf_none), .spe_rf_none := 0]
  joined[is.na(.spe_ir_none), .spe_ir_none := 0]
  joined[is.na(.spe_rf_exp), .spe_rf_exp := 0]
  joined[is.na(.spe_ir_exp), .spe_ir_exp := 0]
  joined[, `:=`(
    .spe_tot_none = .spe_rf_none + .spe_ir_none,
    .spe_tot_exp = .spe_rf_exp + .spe_ir_exp
  )]
  joined[,
    .spe_is_new := .spe_tot_none <= 0 & .spe_tot_exp > 0
  ]

  distinct_new <- joined[
    .spe_is_new == TRUE,
    unique(.SD),
    .SDcols = unique(c("year", cell_cols))
  ]

  by_item <- joined[,
    list(
      target_ha = sum(.spe_tot_none),
      .spe_target_exp = sum(.spe_tot_exp),
      n_cells_none = as.integer(sum(.spe_tot_none > 0)),
      n_cells_expanded = as.integer(sum(.spe_tot_exp > 0)),
      n_cells_added = as.integer(sum(.spe_is_new)),
      area_expanded_cells_ha = sum(.spe_tot_exp[.spe_is_new]),
      area_relocated_ha = 0.5 *
        sum(abs(.spe_rf_exp - .spe_rf_none) + abs(.spe_ir_exp - .spe_ir_none))
    ),
    by = group_cols
  ]
  max_diff <- if (nrow(by_item) == 0L) {
    0
  } else {
    max(abs(by_item$.spe_target_exp - by_item$target_ha), na.rm = TRUE)
  }
  by_item[, .spe_target_exp := NULL]
  list(
    by_item = by_item,
    n_expanded_cells_distinct = nrow(distinct_new),
    max_abs_target_diff = max_diff
  )
}

.spe_diag_combine <- function(by_item, br_none, br_exp, group_cols) {
  out <- data.table::copy(by_item)
  if (!is.null(br_none)) {
    out <- merge(out, br_none, by = group_cols, all.x = TRUE)
  } else {
    out[, `:=`(overflow_none_rf_ha = 0, overflow_none_ir_ha = 0)]
  }
  if (!is.null(br_exp)) {
    out <- merge(out, br_exp, by = group_cols, all.x = TRUE)
  } else {
    out[, `:=`(overflow_expanded_rf_ha = 0, overflow_expanded_ir_ha = 0)]
  }
  for (col in c(
    "overflow_none_rf_ha",
    "overflow_none_ir_ha",
    "overflow_expanded_rf_ha",
    "overflow_expanded_ir_ha"
  )) {
    out[is.na(get(col)), (col) := 0]
  }
  out[, `:=`(
    overflow_none_ha = overflow_none_rf_ha + overflow_none_ir_ha,
    overflow_expanded_ha = overflow_expanded_rf_ha + overflow_expanded_ir_ha
  )]
  out[, `:=`(
    area_recovered_rf_ha = overflow_none_rf_ha - overflow_expanded_rf_ha,
    area_recovered_ir_ha = overflow_none_ir_ha - overflow_expanded_ir_ha
  )]
  out[, area_recovered_ha := area_recovered_rf_ha + area_recovered_ir_ha]
  out[,
    status := .spe_diag_status(
      overflow_none_ha,
      overflow_expanded_ha,
      area_recovered_ha
    )
  ]
  data.table::setorderv(out, group_cols)
  col_order <- c(
    group_cols,
    "target_ha",
    "overflow_none_rf_ha",
    "overflow_none_ir_ha",
    "overflow_none_ha",
    "overflow_expanded_rf_ha",
    "overflow_expanded_ir_ha",
    "overflow_expanded_ha",
    "area_recovered_rf_ha",
    "area_recovered_ir_ha",
    "area_recovered_ha",
    "n_cells_none",
    "n_cells_expanded",
    "n_cells_added",
    "area_expanded_cells_ha",
    "area_relocated_ha",
    "status"
  )
  data.table::setcolorder(out, col_order)
  data.table::setDF(out)
  attr(out, ".internal.selfref") <- NULL
  tibble::as_tibble(out)
}

.spe_diag_status <- function(over_none, over_exp, recovered, tol = 1e-4) {
  dplyr::case_when(
    over_none <= tol ~ "no_overflow",
    over_exp <= tol ~ "fully_recovered",
    recovered > tol ~ "partially_recovered",
    .default = "unrecoverable"
  )
}

.spe_diag_summary <- function(
  tbl,
  geo_col,
  expansion_threshold,
  n_expanded_cells,
  max_abs_target_diff,
  tol = 1e-4
) {
  geo <- tbl[[geo_col]]
  tot_none <- sum(tbl$overflow_none_ha, na.rm = TRUE)
  tot_rec <- sum(tbl$area_recovered_ha, na.rm = TRUE)
  list(
    expansion_threshold = as.integer(expansion_threshold),
    n_polities_total = length(unique(geo)),
    n_polities_overflow_none = length(unique(geo[tbl$overflow_none_ha > tol])),
    n_polities_overflow_expanded = length(
      unique(geo[tbl$overflow_expanded_ha > tol])
    ),
    n_polities_expanded = length(unique(geo[tbl$n_cells_added > 0L])),
    n_pairs_total = nrow(tbl),
    n_pairs_overflow_none = sum(tbl$overflow_none_ha > tol),
    n_pairs_fully_recovered = sum(tbl$status == "fully_recovered"),
    n_pairs_partially_recovered = sum(tbl$status == "partially_recovered"),
    n_pairs_unrecoverable = sum(tbl$status == "unrecoverable"),
    total_harvested_ha = sum(tbl$target_ha, na.rm = TRUE),
    total_overflow_none_ha = tot_none,
    total_overflow_none_rf_ha = sum(tbl$overflow_none_rf_ha, na.rm = TRUE),
    total_overflow_none_ir_ha = sum(tbl$overflow_none_ir_ha, na.rm = TRUE),
    total_overflow_expanded_ha = sum(tbl$overflow_expanded_ha, na.rm = TRUE),
    total_overflow_expanded_rf_ha = sum(
      tbl$overflow_expanded_rf_ha,
      na.rm = TRUE
    ),
    total_overflow_expanded_ir_ha = sum(
      tbl$overflow_expanded_ir_ha,
      na.rm = TRUE
    ),
    total_area_recovered_ha = tot_rec,
    total_area_recovered_rf_ha = sum(tbl$area_recovered_rf_ha, na.rm = TRUE),
    total_area_recovered_ir_ha = sum(tbl$area_recovered_ir_ha, na.rm = TRUE),
    recovery_fraction = if (tot_none > 0) tot_rec / tot_none else NA_real_,
    total_cells_added = sum(tbl$n_cells_added, na.rm = TRUE),
    n_expanded_cells_distinct = as.integer(n_expanded_cells),
    total_area_expanded_cells_ha = sum(
      tbl$area_expanded_cells_ha,
      na.rm = TRUE
    ),
    total_area_relocated_ha = sum(tbl$area_relocated_ha, na.rm = TRUE),
    max_abs_target_diff = max_abs_target_diff,
    mass_conserved = isTRUE(max_abs_target_diff <= 1e-6)
  )
}
