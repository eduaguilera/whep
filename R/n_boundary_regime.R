# Rainfed/irrigated comparison units of the critical-N boundary (issue #1345).
#
# build_nitrogen_balance() splits every grid row into a rainfed and an
# irrigated part (#1233). Under `regime_comparison = "netted"` the boundary
# sums the two back before a cell meets its allowance, so an irrigated excess
# is offset by rainfed headroom in the same cell. Under "separate" each regime
# is its own comparison part inside the cell, or inside the managed or
# extensive component under the grassland split (#1285):
#   part allowance = unit allowance * part area / unit area,
# where the unit is the cell or the component, and the part area is the
# summed `area_ha` of its rows. The deposited critical surface is one rate per
# hectare of a cell, with no regime axis, so sharing it by area keeps that
# rate equal on rainfed and irrigated land and keeps every unit allowance
# exactly what the netted comparison uses. Only the netting moves:
#   unit overshoot = sum over parts of max(part actual - part allowance, 0),
# never less than max(unit actual - unit allowance, 0). The unit's actual,
# allowance and signed margin are unchanged.

.nbx_regimes <- function() {
  c("rainfed", "irrigated")
}

.nbx_regime_output_cols <- function() {
  c(
    "rainfed_actual_n_t",
    "rainfed_critical_n_t",
    "rainfed_positive_overshoot_n_t",
    "irrigated_actual_n_t",
    "irrigated_critical_n_t",
    "irrigated_positive_overshoot_n_t"
  )
}

# "separate" needs rows that carry the regime. A balance built with
# `methods$regime = "none"`, or at polity resolution, has nothing to separate:
# that is an input the call did not get, so it aborts rather than quietly
# returning the netted result under the "separate" stamp.
.nbx_check_regime_rows <- function(rows, regime_comparison) {
  if (regime_comparison == "netted") {
    return(invisible(TRUE))
  }
  if (!rlang::has_name(rows, "water_regime")) {
    cli::cli_abort(
      c(
        "{.arg regime_comparison = \"separate\"} needs a {.field water_regime}
         column in {.arg surplus}.",
        i = "Build the balance at grid resolution with the rainfed/irrigated
             split ({.fn build_nitrogen_balance}, {.code methods$regime}), or
             choose {.arg regime_comparison = \"netted\"}."
      ),
      class = "whep_nbx_regime_missing"
    )
  }
  bad <- !rows$water_regime %in% .nbx_regimes()
  if (any(bad)) {
    found <- unique(rows$water_regime[bad])
    cli::cli_abort(
      c(
        "{sum(bad)} actual-pressure row{?s} carr{?ies/y} a
         {.field water_regime} outside {.val {(.nbx_regimes())}}.",
        x = "Found {.val {as.character(found)}}."
      ),
      class = "whep_nbx_regime_bad"
    )
  }
  invisible(TRUE)
}

.nbrp_copy_if_dt <- function(x) {
  if (!data.table::is.data.table(x)) {
    return(x)
  }
  out <- tibble::as_tibble(x)
  attr(out, ".internal.selfref") <- NULL
  whep_carry_access(out, x)
}

# The uncollapsed regime rows, with the grassland-split component of their
# cell-crop row: the component depends on the cell and the crop, never on the
# regime, so both regime rows of a crop fall in the same component.
.nbx_regime_rows <- function(rows, actual) {
  rows <- .nbrp_copy_if_dt(rows)
  if (!rlang::has_name(actual, "boundary_component")) {
    rows$boundary_component <- rep(NA_character_, nrow(rows))
    return(rows)
  }
  key <- c("cell_id", "polity_code", "item_cbs_code", "year")
  comp_dt <- unique(data.table::setDT(as.list(
    unclass(actual)[c(key, "boundary_component")]
  )))
  if (anyDuplicated(comp_dt, by = key) > 0L) {
    return(dplyr::left_join(
      rows,
      tibble::as_tibble(comp_dt),
      by = key,
      relationship = "many-to-one"
    ))
  }
  r_dt <- data.table::setDT(as.list(unclass(rows)[key]))
  idx <- comp_dt[r_dt, on = key, which = TRUE]
  rows$boundary_component <- comp_dt$boundary_component[idx]
  rows
}

# One row per compared unit and regime: the part's actual pressure, area,
# allowance, signed margin and positive overshoot. Rows of a component the
# comparison leaves out (no allowance area, no rate, unrated intensive
# grassland) are excluded here exactly as they are from the netted unit.
.nbx_regime_parts <- function(rows, cells, split) {
  unit_key <- c("cell_id", "year", "boundary_component")
  part_key <- c(unit_key, "water_regime")
  if (nrow(rows) == 0L) {
    return(.nbrp_empty_regime_parts())
  }
  units <- .nbx_regime_units(cells, split)
  if (nrow(units) == 0L) {
    return(.nbrp_empty_regime_parts())
  }
  u_dt <- data.table::setDT(as.list(unclass(units)[unit_key]))
  r_u_dt <- data.table::setDT(list(
    cell_id = rows$cell_id,
    year = rows$year,
    boundary_component = rows$boundary_component
  ))
  r_idx <- u_dt[r_u_dt, on = unit_key, which = TRUE]
  r_keep <- !is.na(r_idx)
  if (!any(r_keep)) {
    return(.nbrp_empty_regime_parts())
  }
  row_areas <- rows$area_ha[r_keep]
  bad_row <- !is.finite(row_areas) | row_areas < 0
  if (any(bad_row)) {
    .nbx_abort_regime_area(unique(rows$cell_id[r_keep][bad_row]))
  }
  act_keep <- rows$actual_n_t[r_keep]
  dt <- data.table::setDT(list(
    cell_id = rows$cell_id[r_keep],
    year = rows$year[r_keep],
    boundary_component = rows$boundary_component[r_keep],
    water_regime = rows$water_regime[r_keep],
    part_actual_n_t = act_keep,
    part_absolute_n_t = abs(act_keep),
    part_area_ha = row_areas
  ))
  parts <- dt[,
    lapply(.SD, sum),
    by = part_key,
    .SDcols = c("part_actual_n_t", "part_absolute_n_t", "part_area_ha")
  ]
  a_dt <- data.table::setDT(as.list(parts[, unit_key, with = FALSE]))
  u_idx <- u_dt[a_dt, on = unit_key, which = TRUE]
  data.table::set(
    parts,
    j = "unit_critical_n_t",
    value = units$unit_critical_n_t[u_idx]
  )
  .nbx_check_part_areas(parts)
  data.table::set(
    parts,
    j = ".is_pres",
    value = as.integer(
      !is.na(parts$part_actual_n_t) & parts$part_actual_n_t != 0
    )
  )
  parts[,
    c("unit_area_ha", "n_pressured") := lapply(.SD, sum),
    by = unit_key,
    .SDcols = c("part_area_ha", ".is_pres")
  ]
  .nbx_check_zero_area_units(parts)
  u_area <- parts$unit_area_ha
  part_share <- parts$part_area_ha / u_area
  zero_idx <- which(u_area == 0)
  if (length(zero_idx) > 0L) {
    part_share[zero_idx] <- .nbrp_zero_area_part_shares(
      parts[zero_idx],
      unit_key
    )
  }
  part_actual <- parts$part_actual_n_t
  part_crit <- parts$unit_critical_n_t * part_share
  part_margin <- part_actual - part_crit
  tibble::tibble(
    cell_id = parts$cell_id,
    year = parts$year,
    boundary_component = parts$boundary_component,
    water_regime = parts$water_regime,
    part_actual_n_t = part_actual,
    part_area_ha = parts$part_area_ha,
    unit_critical_n_t = parts$unit_critical_n_t,
    part_share = part_share,
    part_critical_n_t = part_crit,
    part_signed_margin_n_t = part_margin,
    part_positive_overshoot_n_t = pmax(part_margin, 0),
    part_condition_ratio = .nbx_condition_ratio(
      part_actual,
      parts$part_absolute_n_t
    )
  )
}

.nbrp_empty_regime_parts <- function() {
  tibble::tibble(
    cell_id = integer(),
    year = integer(),
    boundary_component = character(),
    water_regime = character(),
    part_actual_n_t = numeric(),
    part_area_ha = numeric(),
    unit_critical_n_t = numeric(),
    part_share = numeric(),
    part_critical_n_t = numeric(),
    part_signed_margin_n_t = numeric(),
    part_positive_overshoot_n_t = numeric(),
    part_condition_ratio = numeric()
  )
}

# Vectorized zero-area allowance share: a unit with unit_area_ha == 0 and at
# most one pressured part sends its whole allowance to that part (or to the
# rainfed part, or the first part, when none carries pressure). Two pressured
# parts without area are refused by .nbx_check_zero_area_units().
.nbrp_zero_area_part_shares <- function(zdt, unit_key) {
  n_pres <- zdt$n_pressured
  share <- as.numeric(!is.na(zdt$part_actual_n_t) & zdt$part_actual_n_t != 0)
  unpres <- which(n_pres == 0L)
  if (length(unpres) == 0L) {
    return(share)
  }
  sub <- zdt[unpres]
  is_rf <- sub$water_regime == "rainfed"
  data.table::set(sub, j = ".is_rf", value = as.integer(is_rf))
  sub[, (".rf_cnt") := lapply(.SD, sum), by = unit_key, .SDcols = ".is_rf"]
  is_first <- !duplicated(sub, by = unit_key)
  share[unpres] <- as.numeric(data.table::fifelse(
    sub[[".rf_cnt"]] > 0L,
    is_rf,
    is_first
  ))
  share
}

# The allowance of every compared unit: the cell's without the grassland
# split, else each compared component's.
.nbx_regime_units <- function(cells, split) {
  valid_idx <- which(
    !is.na(cells$coverage_state) & cells$coverage_state == "valid"
  )
  if (!split) {
    return(tibble::tibble(
      cell_id = cells$cell_id[valid_idx],
      year = cells$year[valid_idx],
      boundary_component = rep(NA_character_, length(valid_idx)),
      unit_critical_n_t = cells$cell_critical_n_t[valid_idx]
    ))
  }
  compared <- .nbx_compared_states()
  m_idx <- valid_idx[cells$managed_coverage_state[valid_idx] %in% compared]
  e_idx <- valid_idx[cells$extensive_coverage_state[valid_idx] %in% compared]
  tibble::tibble(
    cell_id = c(cells$cell_id[m_idx], cells$cell_id[e_idx]),
    year = c(cells$year[m_idx], cells$year[e_idx]),
    boundary_component = c(
      rep("managed", length(m_idx)),
      rep("extensive", length(e_idx))
    ),
    unit_critical_n_t = c(
      cells$managed_critical_n_t[m_idx],
      cells$extensive_critical_n_t[e_idx]
    )
  )
}

.nbx_abort_regime_area <- function(cells) {
  cli::cli_abort(
    c(
      "{length(cells)} compared cell{?s} carr{?ies/y} a missing or negative
       {.field area_ha}, so the allowance cannot be shared between the
       rainfed and the irrigated part.",
      i = "First {cli::qty(min(length(cells), 5L))}cell{?s}:
           {.val {utils::head(cells, 5L)}}."
    ),
    class = "whep_nbx_regime_area"
  )
}

# A part's area is its share of the allowance, so a missing or negative area
# in a compared unit has no defensible reading.
.nbx_check_part_areas <- function(parts) {
  bad <- !is.finite(parts$part_area_ha) | parts$part_area_ha < 0
  if (any(bad)) {
    .nbx_abort_regime_area(unique(parts$cell_id[bad]))
  }
  parts
}

.nbx_check_zero_area_units <- function(parts) {
  bad <- !is.na(parts$unit_area_ha) &
    !is.na(parts$n_pressured) &
    parts$unit_area_ha == 0 &
    parts$n_pressured > 1L
  if (any(bad)) {
    cells <- unique(parts$cell_id[bad])
    cli::cli_abort(
      c(
        "{length(cells)} compared cell{?s} carr{?ies/y} rainfed and irrigated
         pressure on no harvested area.",
        x = "Without area there is no basis to share the allowance between
             the two parts.",
        i = "First {cli::qty(min(length(cells), 5L))}cell{?s}:
             {.val {utils::head(cells, 5L)}}."
      ),
      class = "whep_nbx_regime_no_area"
    )
  }
  parts
}

# The cell result under "separate": each unit's overshoot is the sum of its
# parts' overshoots, and the cell's is the sum over its compared units. A
# compared component without pressure rows (an allowance with nothing to
# meet it) keeps its own overshoot, as no part exists to separate.
.nbx_regime_cells <- function(cells, parts, split) {
  cells <- .nbrp_copy_if_dt(cells)
  out_cols <- .nbx_regime_output_cols()
  is_valid <- !is.na(cells$coverage_state) & cells$coverage_state == "valid"
  if (nrow(parts) == 0L) {
    if (!split) {
      cells$cell_positive_overshoot_n_t <- data.table::fifelse(
        is_valid,
        NA_real_,
        cells$cell_positive_overshoot_n_t
      )
    } else {
      cells$cell_positive_overshoot_n_t <- data.table::fifelse(
        is_valid,
        .nbx_pick(cells$use_managed, cells$managed_positive_overshoot_n_t) +
          .nbx_pick(
            cells$use_extensive,
            cells$extensive_positive_overshoot_n_t
          ),
        cells$cell_positive_overshoot_n_t
      )
    }
    zero_or_na <- data.table::fifelse(is_valid, 0, NA_real_)
    for (col in out_cols) {
      cells[[col]] <- zero_or_na
    }
    return(cells)
  }
  agg <- .nbrp_regime_cell_agg(parts, split)
  c_dt <- data.table::setDT(list(cell_id = cells$cell_id, year = cells$year))
  a_key <- data.table::setDT(list(cell_id = agg$cell_id, year = agg$year))
  idx <- a_key[c_dt, on = c("cell_id", "year"), which = TRUE]
  if (split) {
    has_m <- !is.na(idx) & agg$managed_n[idx] > 0L
    has_e <- !is.na(idx) & agg$extensive_n[idx] > 0L
    m_os <- data.table::fifelse(
      has_m,
      agg$managed_parts_overshoot[idx],
      cells$managed_positive_overshoot_n_t
    )
    e_os <- data.table::fifelse(
      has_e,
      agg$extensive_parts_overshoot[idx],
      cells$extensive_positive_overshoot_n_t
    )
    cells$managed_positive_overshoot_n_t <- m_os
    cells$extensive_positive_overshoot_n_t <- e_os
    cells$cell_positive_overshoot_n_t <- data.table::fifelse(
      is_valid,
      .nbx_pick(cells$use_managed, m_os) + .nbx_pick(cells$use_extensive, e_os),
      cells$cell_positive_overshoot_n_t
    )
  } else {
    cells$cell_positive_overshoot_n_t <- data.table::fifelse(
      is_valid,
      agg$unit_overshoot[idx],
      cells$cell_positive_overshoot_n_t
    )
  }
  for (col in out_cols) {
    vals <- agg[[col]][idx]
    cells[[col]] <- data.table::fifelse(
      is_valid,
      data.table::fifelse(is.na(vals), 0, vals),
      NA_real_
    )
  }
  cells
}

# Single-pass GForce aggregation of regime parts to (cell_id, year), computing
# both per-regime totals and unit overshoots without pivot_wider().
.nbrp_regime_cell_agg <- function(parts, split) {
  is_rf <- !is.na(parts$water_regime) & parts$water_regime == "rainfed"
  is_ir <- !is.na(parts$water_regime) & parts$water_regime == "irrigated"
  p_act <- parts$part_actual_n_t
  p_crit <- parts$part_critical_n_t
  p_os <- parts$part_positive_overshoot_n_t
  cols_list <- list(
    cell_id = parts$cell_id,
    year = parts$year,
    rainfed_actual_n_t = data.table::fifelse(is_rf, p_act, 0),
    rainfed_critical_n_t = data.table::fifelse(is_rf, p_crit, 0),
    rainfed_positive_overshoot_n_t = data.table::fifelse(is_rf, p_os, 0),
    irrigated_actual_n_t = data.table::fifelse(is_ir, p_act, 0),
    irrigated_critical_n_t = data.table::fifelse(is_ir, p_crit, 0),
    irrigated_positive_overshoot_n_t = data.table::fifelse(is_ir, p_os, 0)
  )
  sum_cols <- .nbx_regime_output_cols()
  if (split) {
    is_m <- !is.na(parts$boundary_component) &
      parts$boundary_component == "managed"
    is_e <- !is.na(parts$boundary_component) &
      parts$boundary_component == "extensive"
    cols_list$managed_parts_overshoot <- data.table::fifelse(is_m, p_os, 0)
    cols_list$extensive_parts_overshoot <- data.table::fifelse(is_e, p_os, 0)
    cols_list$managed_n <- as.integer(is_m)
    cols_list$extensive_n <- as.integer(is_e)
    sum_cols <- c(
      sum_cols,
      "managed_parts_overshoot",
      "extensive_parts_overshoot",
      "managed_n",
      "extensive_n"
    )
  } else {
    cols_list$unit_overshoot <- p_os
    sum_cols <- c(sum_cols, "unit_overshoot")
  }
  dt <- data.table::setDT(cols_list)
  dt[, lapply(.SD, sum), by = c("cell_id", "year"), .SDcols = sum_cols]
}

# Under "netted" the regime columns exist but are empty, so the schema does
# not depend on the method.
.nbx_no_regime_cols <- function(cells) {
  cells <- .nbrp_copy_if_dt(cells)
  na_vec <- rep(NA_real_, nrow(cells))
  for (col in .nbx_regime_output_cols()) {
    cells[[col]] <- na_vec
  }
  cells
}

# The part a crop row shares its allowance with. Without the regime
# separation the part is the unit itself.
.nbx_attribution_parts <- function(x, parts) {
  x <- .nbrp_copy_if_dt(x)
  if (is.null(parts)) {
    x$part_actual_n_t <- x$unit_actual_n_t
    x$part_critical_n_t <- x$unit_critical_n_t
    x$part_signed_margin_n_t <- x$unit_signed_margin_n_t
    x$part_positive_overshoot_n_t <- x$unit_positive_overshoot_n_t
    x$part_condition_ratio <- x$unit_condition_ratio
    return(x)
  }
  key <- c("cell_id", "year", "boundary_component", "water_regime")
  p_dt <- data.table::setDT(as.list(unclass(parts)[key]))
  if (anyDuplicated(p_dt, by = key) > 0L) {
    return(dplyr::left_join(
      x,
      dplyr::select(
        tibble::as_tibble(parts),
        "cell_id",
        "year",
        "boundary_component",
        "water_regime",
        dplyr::starts_with("part_"),
        -"part_area_ha",
        -"part_share"
      ),
      by = key,
      relationship = "many-to-one"
    ))
  }
  x_dt <- data.table::setDT(as.list(unclass(x)[key]))
  idx <- p_dt[x_dt, on = key, which = TRUE]
  x$part_actual_n_t <- parts$part_actual_n_t[idx]
  x$part_critical_n_t <- parts$part_critical_n_t[idx]
  x$part_signed_margin_n_t <- parts$part_signed_margin_n_t[idx]
  x$part_positive_overshoot_n_t <- parts$part_positive_overshoot_n_t[idx]
  x$part_condition_ratio <- parts$part_condition_ratio[idx]
  x
}

# Grid rows name the part they were compared in; empty under "netted".
.nbx_regime_grid_cols <- function(x) {
  x <- .nbrp_copy_if_dt(x)
  separate <- !is.na(x$water_regime)
  x$regime_actual_n_t <- data.table::fifelse(
    separate,
    x$part_actual_n_t,
    NA_real_
  )
  x$regime_critical_n_t <- data.table::fifelse(
    separate,
    x$part_critical_n_t,
    NA_real_
  )
  x$regime_positive_overshoot_n_t <- data.table::fifelse(
    separate,
    x$part_positive_overshoot_n_t,
    NA_real_
  )
  x
}
