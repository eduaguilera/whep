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
  cfg_names <- names(config)
  if (
    !is.list(config) ||
      is.data.frame(config) ||
      (length(config) > 0L &&
        (is.null(cfg_names) || any(is.na(cfg_names) | !nzchar(cfg_names))))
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
  } else if (rlang::has_name(alloc_none, "area_code")) {
    "area_code"
  } else if (rlang::has_name(country_areas, "polity_code")) {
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

  if (nrow(alloc_none) == 0L && nrow(alloc_exp) == 0L) {
    out <- .spe_empty_diag(geo_col)
    n_exp_cells <- 0L
    max_diff <- 0
  } else {
    cell_res <- .spe_diag_cell_stats(
      alloc_none,
      alloc_exp,
      group_cols,
      cell_cols
    )
    out <- .spe_diag_combine(cell_res$by_item, br_none, br_exp, group_cols)
    n_exp_cells <- cell_res$n_expanded_cells_distinct
    max_diff <- cell_res$max_abs_target_diff
  }
  cfg_dfs <- Filter(is.data.frame, config)
  out <- do.call(
    whep_carry_access,
    unname(c(
      list(
        out,
        country_areas,
        crop_patterns,
        gridded_cropland,
        country_grid,
        alloc_none,
        alloc_exp
      ),
      cfg_dfs
    ))
  )
  rm(alloc_none, alloc_exp)
  attr(out, "summary") <- .spe_diag_summary(
    out,
    geo_col = geo_col,
    expansion_threshold = expansion_threshold,
    n_expanded_cells = n_exp_cells,
    max_abs_target_diff = max_diff
  )
  out
}

# --- Private helpers --------------------------------------------------------

.spe_empty_diag <- function(geo_col) {
  cols <- list(
    year = integer(),
    geo = if (identical(geo_col, "polity_code")) character() else integer(),
    item_prod_code = integer(),
    target_ha = double(),
    overflow_none_rf_ha = double(),
    overflow_none_ir_ha = double(),
    overflow_none_ha = double(),
    overflow_expanded_rf_ha = double(),
    overflow_expanded_ir_ha = double(),
    overflow_expanded_ha = double(),
    area_recovered_rf_ha = double(),
    area_recovered_ir_ha = double(),
    area_recovered_ha = double(),
    n_cells_none = integer(),
    n_cells_expanded = integer(),
    n_cells_added = integer(),
    area_expanded_cells_ha = double(),
    area_relocated_ha = double(),
    status = character()
  )
  names(cols)[[2L]] <- geo_col
  tibble::new_tibble(cols, nrow = 0L)
}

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
    threshold <= .Machine$integer.max &&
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
  work <- data.table::copy(work)
  cell_cols <- .compartment_cell_cols(work)
  unit_keyed <- "level_polity_code" %in% opts$alloc_cols
  local_cell_cols <- setdiff(cell_cols, c("polity_code", "area_code"))

  if (is.null(capacity_country)) {
    capacity_country <- unique(
      work[, c(cell_cols, "rf_capacity", "ir_capacity"), with = FALSE],
      by = local_cell_cols
    )
  } else if (!data.table::is.data.table(capacity_country)) {
    capacity_country <- data.table::as.data.table(capacity_country)
  }

  cap_cells <- .spe_build_cap_cells(
    work,
    capacity_country,
    cell_cols,
    local_cell_cols,
    unit_keyed
  )
  work[cap_cells, .spe_cid := i..spe_cid, on = local_cell_cols]

  ir_res <- .spe_expand_regime(
    work,
    cap_cells,
    cell_cols,
    regime = "irrigated",
    tolerance = tolerance
  )
  rf_res <- .spe_expand_regime(
    ir_res$work,
    cap_cells,
    cell_cols,
    regime = "rainfed",
    tolerance = tolerance
  )
  list(
    work = .spe_drop_temp_cols(rf_res$work),
    moved = isTRUE(ir_res$moved) || isTRUE(rf_res$moved)
  )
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
  cap_cells,
  cell_cols,
  regime,
  tolerance = 1e-4
) {
  cols <- .spe_regime_cols(regime)
  n_cells <- nrow(cap_cells)
  work_cid <- work[[".spe_cid"]]
  val_vec <- as.numeric(work[[cols$val]])

  cell_tot <- data.table::data.table(
    .spe_cid = work_cid,
    .spe_tot = data.table::fcoalesce(val_vec, 0)
  )[,
    lapply(.SD, sum),
    by = ".spe_cid",
    .SDcols = ".spe_tot"
  ]
  tot_vec <- numeric(n_cells)
  tot_vec[cell_tot[[".spe_cid"]]] <- cell_tot[[".spe_tot"]]

  cap_vals <- as.numeric(cap_cells[[cols$cap]])
  is_fin <- is.finite(cap_vals)
  eff_cap <- pmax(cap_vals, 0)
  excess <- data.table::fifelse(
    is_fin & tot_vec > eff_cap + tolerance & tot_vec > 0,
    tot_vec - eff_cap,
    0
  )
  if (!any(excess > 0)) {
    return(list(work = work, moved = FALSE))
  }

  headroom <- data.table::fifelse(
    is_fin & cap_vals > 0 & cap_vals - tot_vec > tolerance,
    cap_vals - tot_vec,
    0
  )
  unit_vec <- cap_cells[[".spe_unit"]]
  n_units <- max(unit_vec)
  if (n_units == 1L) {
    u_d <- sum(excess)
    u_h <- sum(headroom)
    u_tf <- if (u_d > tolerance && u_h > tolerance) min(1, u_h / u_d) else 0
    if (u_tf <= 0) {
      return(list(work = work, moved = FALSE))
    }
    cell_h <- rep.int(u_h, n_cells)
    cell_tf <- rep.int(u_tf, n_cells)
  } else {
    u_dt <- data.table::data.table(
      .spe_unit = unit_vec,
      .spe_D = excess,
      .spe_H = headroom
    )[,
      lapply(.SD, sum),
      by = ".spe_unit",
      .SDcols = c(".spe_D", ".spe_H")
    ]
    u_d_v <- numeric(n_units)
    u_h_v <- numeric(n_units)
    u_d_v[u_dt[[".spe_unit"]]] <- u_dt[[".spe_D"]]
    u_h_v[u_dt[[".spe_unit"]]] <- u_dt[[".spe_H"]]
    u_tf_v <- data.table::fifelse(
      u_d_v > tolerance & u_h_v > tolerance,
      pmin(1, u_h_v / u_d_v),
      0
    )
    if (!any(u_tf_v > 0)) {
      return(list(work = work, moved = FALSE))
    }
    cell_h <- u_h_v[unit_vec]
    cell_tf <- u_tf_v[unit_vec]
  }

  rel_frac_cell <- data.table::fifelse(
    excess > 0 & cell_tf > 0 & tot_vec > 0,
    cell_tf * (excess / tot_vec),
    0
  )
  row_rf <- rel_frac_cell[work_cid]
  rel_pos <- !is.na(val_vec) & val_vec > 0 & row_rf > 0
  if (!any(rel_pos)) {
    return(list(work = work, moved = FALSE))
  }

  rel_idx <- which(rel_pos)
  rel_amt <- val_vec[rel_idx] * row_rf[rel_idx]
  data.table::set(
    work,
    i = rel_idx,
    j = cols$val,
    value = val_vec[rel_idx] - rel_amt
  )

  demands <- data.table::data.table(
    .spe_unit = unit_vec[work_cid[rel_idx]],
    item_prod_code = work[["item_prod_code"]][rel_idx],
    .spe_demand = rel_amt
  )[,
    lapply(.SD, sum),
    by = c(".spe_unit", "item_prod_code"),
    .SDcols = ".spe_demand"
  ]

  rec_idx <- which(headroom > 0 & cell_tf > 0)
  recips <- cap_cells[rec_idx]
  data.table::set(
    recips,
    j = ".spe_h_share",
    value = headroom[rec_idx] / cell_h[rec_idx]
  )

  adds <- recips[
    demands,
    on = ".spe_unit",
    allow.cartesian = TRUE,
    nomatch = 0L
  ]
  add_vals <- adds[[".spe_demand"]] * adds[[".spe_h_share"]]
  keep_add <- add_vals > 0
  if (!any(keep_add)) {
    return(list(work = work, moved = FALSE))
  }
  data.table::set(adds, j = ".spe_add", value = add_vals)
  if (!all(keep_add)) {
    adds <- adds[keep_add]
  }

  work <- .spe_merge_expansion(work, adds, cell_cols, cols)
  list(work = work, moved = TRUE)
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

  data.table::set(cap_cells, j = ".spe_cid", value = seq_len(nrow(cap_cells)))
  if (unit_keyed) {
    u_id <- vctrs::vec_group_id(cap_cells[["level_polity_code"]])
    data.table::set(cap_cells, j = ".spe_unit", value = as.integer(u_id))
  } else {
    data.table::set(
      cap_cells,
      j = ".spe_unit",
      value = rep.int(1L, nrow(cap_cells))
    )
  }
  cap_cells
}

.spe_merge_expansion <- function(work, adds, cell_cols, cols) {
  if (nrow(adds) == 0L) {
    return(work)
  }
  w_keys <- data.table::data.table(
    .spe_cid = work[[".spe_cid"]],
    item_prod_code = work[["item_prod_code"]]
  )
  m_idx <- adds[w_keys, on = c(".spe_cid", "item_prod_code"), which = TRUE]
  hit <- which(!is.na(m_idx))
  matched_add <- logical(nrow(adds))
  if (length(hit) > 0L) {
    add_hit <- m_idx[hit]
    matched_add[add_hit] <- TRUE
    add_v <- adds[[".spe_add"]][add_hit]
    pos_hit <- add_v > 0
    if (any(pos_hit)) {
      h_i <- hit[pos_hit]
      cur <- data.table::fcoalesce(as.numeric(work[[cols$val]][h_i]), 0)
      data.table::set(
        work,
        i = h_i,
        j = cols$val,
        value = cur + add_v[pos_hit]
      )
      if (rlang::has_name(work, cols$method)) {
        m_cur <- work[[cols$method]][h_i]
        data.table::set(
          work,
          i = h_i,
          j = cols$method,
          value = data.table::fifelse(
            m_cur == "no_land",
            "capacity_expansion",
            m_cur
          )
        )
      }
    }
  }

  if (all(matched_add)) {
    return(work)
  }
  new_adds <- adds[!matched_add]
  new_rows <- new_adds[,
    c(cell_cols, "item_prod_code", "rf_capacity", "ir_capacity", ".spe_cid"),
    with = FALSE
  ]
  data.table::set(new_rows, j = cols$val, value = new_adds[[".spe_add"]])
  data.table::set(new_rows, j = cols$other, value = rep(0, nrow(new_adds)))
  if (rlang::has_name(work, cols$method)) {
    data.table::set(
      new_rows,
      j = cols$method,
      value = rep.int("capacity_expansion", nrow(new_adds))
    )
  }
  if (rlang::has_name(work, cols$other_method)) {
    data.table::set(
      new_rows,
      j = cols$other_method,
      value = rep.int("no_land", nrow(new_adds))
    )
  }
  if (rlang::has_name(work, "method_irrigation")) {
    if (
      rlang::has_name(work, "level_polity_code") &&
        rlang::has_name(new_rows, "level_polity_code")
    ) {
      mi_cols <- c("level_polity_code", "item_prod_code")
      w_mi <- unique(
        work[, c(mi_cols, "method_irrigation"), with = FALSE],
        by = mi_cols
      )
      mi_idx <- w_mi[
        new_rows[, mi_cols, with = FALSE],
        on = mi_cols,
        which = TRUE
      ]
      mi_val <- w_mi[["method_irrigation"]][mi_idx]
    } else {
      u_crop <- !duplicated(work[["item_prod_code"]])
      c_codes <- work[["item_prod_code"]][u_crop]
      c_mi <- work[["method_irrigation"]][u_crop]
      mi_val <- c_mi[match(new_rows[["item_prod_code"]], c_codes)]
    }
    data.table::set(new_rows, j = "method_irrigation", value = mi_val)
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
  n_none <- nrow(alloc_none)
  n_exp <- nrow(alloc_exp)

  comb_cols <- lapply(row_keys, function(col) {
    c(alloc_none[[col]], alloc_exp[[col]])
  })
  names(comb_cols) <- row_keys
  comb_cols[[".spe_rf_none"]] <- c(
    data.table::fcoalesce(as.numeric(alloc_none[["rainfed_ha"]]), 0),
    numeric(n_exp)
  )
  comb_cols[[".spe_ir_none"]] <- c(
    data.table::fcoalesce(as.numeric(alloc_none[["irrigated_ha"]]), 0),
    numeric(n_exp)
  )
  comb_cols[[".spe_rf_exp"]] <- c(
    numeric(n_none),
    data.table::fcoalesce(as.numeric(alloc_exp[["rainfed_ha"]]), 0)
  )
  comb_cols[[".spe_ir_exp"]] <- c(
    numeric(n_none),
    data.table::fcoalesce(as.numeric(alloc_exp[["irrigated_ha"]]), 0)
  )

  joined <- data.table::setDT(comb_cols)[,
    lapply(.SD, sum),
    by = row_keys,
    .SDcols = c(".spe_rf_none", ".spe_ir_none", ".spe_rf_exp", ".spe_ir_exp")
  ]
  tot_none <- joined[[".spe_rf_none"]] + joined[[".spe_ir_none"]]
  tot_exp <- joined[[".spe_rf_exp"]] + joined[[".spe_ir_exp"]]
  is_new <- tot_none <= 0 & tot_exp > 0
  data.table::set(joined, j = ".spe_tot_none", value = tot_none)
  data.table::set(joined, j = ".spe_tot_exp", value = tot_exp)
  data.table::set(joined, j = ".spe_is_new", value = is_new)
  data.table::set(
    joined,
    j = ".spe_reloc",
    value = 0.5 *
      (abs(joined[[".spe_rf_exp"]] - joined[[".spe_rf_none"]]) +
        abs(joined[[".spe_ir_exp"]] - joined[[".spe_ir_none"]]))
  )
  data.table::set(
    joined,
    j = ".spe_pos_none",
    value = as.integer(tot_none > 0)
  )
  data.table::set(
    joined,
    j = ".spe_pos_exp",
    value = as.integer(tot_exp > 0)
  )
  data.table::set(joined, j = ".spe_new_i", value = as.integer(is_new))
  data.table::set(
    joined,
    j = ".spe_new_ha",
    value = data.table::fifelse(is_new, tot_exp, 0)
  )

  n_new_distinct <- if (any(is_new)) {
    data.table::uniqueN(
      joined[is_new, unique(c("year", cell_cols)), with = FALSE]
    )
  } else {
    0L
  }

  by_item <- joined[,
    lapply(.SD, sum),
    by = group_cols,
    .SDcols = c(
      ".spe_tot_none",
      ".spe_tot_exp",
      ".spe_pos_none",
      ".spe_pos_exp",
      ".spe_new_i",
      ".spe_new_ha",
      ".spe_reloc"
    )
  ]
  data.table::setnames(
    by_item,
    c(
      ".spe_tot_none",
      ".spe_pos_none",
      ".spe_pos_exp",
      ".spe_new_i",
      ".spe_new_ha",
      ".spe_reloc"
    ),
    c(
      "target_ha",
      "n_cells_none",
      "n_cells_expanded",
      "n_cells_added",
      "area_expanded_cells_ha",
      "area_relocated_ha"
    )
  )
  max_diff <- if (nrow(by_item) == 0L) {
    0
  } else {
    max(abs(by_item[[".spe_tot_exp"]] - by_item[["target_ha"]]), na.rm = TRUE)
  }
  by_item[, .spe_tot_exp := NULL]
  list(
    by_item = by_item,
    n_expanded_cells_distinct = as.integer(n_new_distinct),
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
