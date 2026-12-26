# Gridded critical-nitrogen boundary exceedance, pathway mode (SJOS-N Module 2,
# Task 2.3, Mode B). Instead of comparing a single lumped surplus to a single
# critical surplus (Mode A, R/n_boundary_exceedance.R), the pathway mode routes
# each of WHEP's process-based nitrogen losses to its own medium-specific
# critical load from Schulte-Uebbing et al. (2022) and decomposes each medium
# separately with the shared exceed-share formula (.n_exceed_split()):
# - air: field ammonia emission (nh3_n_t; optionally plus manure housing and
#   storage ammonia) vs the critical ammonia emission (crit_nh3_emission);
# - water: nitrate loss (no3_n_t) vs the tighter of the critical groundwater
#   leaching (crit_leaching_gw) and critical surface-water load (crit_load_sw);
#   the lower of the two binds, recorded in binding_water_medium.
# The comparison is per crop (item_cbs_code): the cell's single critical value
# broadcasts to every crop sharing the cell (locked plan decision 14), a
# documented per-cell environmental-limit simplification. Conservation holds
# per medium (exceedance + within == actual) with the exceedance share in
# [0, 1]. binding_boundary names the medium exceeded most.
#
# Climate / nitrous-oxide is deliberately NOT a pathway here: the
# Schulte-Uebbing archive ships no critical nitrous-oxide (climate) load, so a
# climate-nitrogen pathway is a documented future hook. Nitrous oxide continues
# to be accounted in the balance's total_gwp_co2e_kg, not double-counted here.

#' Build the pathway-mode critical-nitrogen boundary exceedance.
#'
#' @description
#' Compares a [build_nitrogen_balance()] output's process-based nitrogen losses
#' against the medium-specific critical loads of Schulte-Uebbing et al. (2022),
#' per grid cell and per crop (Mode B). The air medium compares field ammonia
#' emission (`nh3_n_t`, converted to a per-hectare rate) to the critical
#' ammonia emission; the water medium compares nitrate loss (`no3_n_t`) to the
#' tighter (lower) of the critical groundwater leaching and critical
#' surface-water load, recording which sub-medium binds. Each medium is split
#' into an `exceedance` part (above the load) and a `within` part with the
#' shared exceed-share formula, as a per-hectare intensity and a mass, so
#' `exceedance + within == actual` per medium. `binding_boundary` names the
#' medium (`"air"`, `"water"`, `"both"` on an exact positive tie, or `"none"`)
#' with the highest exceedance share. `resolution = "grid"` keeps the full
#' per-crop grid key and per-medium columns; `"polity"` and `"country"` sum the
#' mass terms over cells to `area_code`, `item_cbs_code`, `year`. Climate /
#' nitrous oxide is not a pathway (the archive ships no critical climate-N
#' load); it stays in the balance's `total_gwp_co2e_kg`, and a climate-N
#' pathway is a documented future hook.
#'
#' @param balance A [build_nitrogen_balance()] output keyed by `lon`, `lat`,
#'   `area_code`, `item_cbs_code`, `year`, carrying `area_ha`, `nh3_n_t` and
#'   `no3_n_t`.
#' @param critical_loads A named list of [read_critical_n()] outputs (each
#'   `lon`, `lat`, `value` in kg N per hectare) with elements
#'   `crit_nh3_emission`, `crit_leaching_gw` and `crit_load_sw`. Every
#'   positive-area balance cell must have a non-missing value in all three
#'   layers; incomplete coverage aborts instead of silently dropping the cell.
#' @param nh3_source Air-pressure scope: `"soil"` (default, field `nh3_n_t`
#'   only, consistent with the surplus boundary) or `"total_agricultural"`
#'   (also adds manure housing and storage ammonia from
#'   `data$manure_mgmt_nh3_n_t`, keyed to the exact balance grid; if absent,
#'   aborts rather than mislabelling soil-only pressure as total agricultural).
#' @param resolution Output grain: `"grid"` (default, per crop per cell) or
#'   `"polity"` / `"country"` (per crop per country, summing the mass terms).
#' @param data Optional named list of injected inputs. `manure_mgmt_nh3_n_t` (a
#'   tibble keyed to the balance grid with a `manure_mgmt_nh3_n_t` column)
#'   supplies the housing and storage ammonia for
#'   `nh3_source = "total_agricultural"`. Defaults to `list()`.
#' @param example If `TRUE`, return a small fixture instead of computing.
#'   Defaults to `FALSE`.
#' @return For `resolution = "grid"`, a tibble keyed `lon`, `lat`, `area_code`,
#'   `item_cbs_code`, `year` with `area_ha`, the air-medium columns
#'   (`critical_air_kgn_ha`, `actual_air_kgn_ha`, `exceed_share_air`,
#'   `exceedance_air_kgn_ha`, `within_air_kgn_ha`, `exceedance_air_n_t`,
#'   `within_air_n_t`, `actual_air_n_t`), the water-medium columns (the same
#'   set with a `water` suffix, plus `critical_gw_kgn_ha`, `critical_sw_kgn_ha`
#'   and `binding_water_medium`), `binding_boundary`, and the `nh3_source` /
#'   `method_boundary` stamps. For the aggregate resolutions, the grouping key
#'   with the summed per-medium mass terms and the same stamps. Every grain also
#'   carries the polity columns below.
#' @inheritSection whep_polity_columns Polity columns
#' @export
#' @examples
#' build_n_pathway_exceedance(example = TRUE)
build_n_pathway_exceedance <- function(
  balance,
  critical_loads,
  nh3_source = c("soil", "total_agricultural"),
  resolution = c("grid", "polity", "country"),
  data = list(),
  example = FALSE
) {
  if (isTRUE(example)) {
    return(.example_n_pathway_exceedance())
  }
  nh3_source <- rlang::arg_match(nh3_source)
  resolution <- rlang::arg_match(resolution)
  balance_in <- balance
  manure_in <- if (is.list(data)) data$manure_mgmt_nh3_n_t else NULL
  manure_used <- if (nh3_source == "total_agricultural") manure_in else NULL
  entered <- .nbc_enter_input(balance)
  balance <- entered$data
  if (is.data.frame(balance)) {
    balance <- tibble::as_tibble(balance)
  }
  if (is.data.frame(manure_in)) {
    data$manure_mgmt_nh3_n_t <- tibble::as_tibble(
      .nbc_enter_input(manure_in)$data
    )
  }
  .check_columns(balance, .npb_balance_required(), "balance")
  .npb_check_loads(critical_loads)
  out <- balance |>
    .npb_join_critical(critical_loads) |>
    .npb_air(nh3_source, data) |>
    .npb_water() |>
    .npb_binding() |>
    .npb_stamp(nh3_source) |>
    .npb_resolve(resolution) |>
    .nb_exit_polity(entered) |>
    .balance_polity_tail()
  whep_carry_access(out, balance_in, critical_loads, manure_used)
}

# ---- Private helpers -------------------------------------------------------

# Columns the balance input must carry: the full grid key, harvested area and
# the two loss terms compared to the medium-specific critical loads.
.npb_balance_required <- function() {
  c(
    "lon",
    "lat",
    "polity_code",
    "item_cbs_code",
    "year",
    "area_ha",
    "nh3_n_t",
    "no3_n_t"
  )
}

# Validate the injected critical-load list has the three medium layers, each a
# lon/lat/value tibble.
.npb_check_loads <- function(critical_loads) {
  needed <- c("crit_nh3_emission", "crit_leaching_gw", "crit_load_sw")
  missing <- needed[!rlang::has_name(critical_loads, needed)]
  if (length(missing) > 0) {
    cli::cli_abort(c(
      "{.arg critical_loads} must be a named list with the medium layers.",
      "x" = "Missing element{?s}: {.field {missing}}."
    ))
  }
  purrr::walk2(
    critical_loads[needed],
    needed,
    \(layer, nm) {
      .check_columns(
        layer,
        c("lon", "lat", "value", "critical_var"),
        nm
      )
      vars <- unique(layer$critical_var[!is.na(layer$critical_var)])
      if (!identical(vars, nm)) {
        cli::cli_abort(c(
          "Critical-load provenance does not match list element {.field {nm}}.",
          i = "Found {.val {vars}}."
        ))
      }
    }
  )
}

# Broadcast each cell's three critical loads to every crop in the cell,
# renaming value to the medium-specific critical column.
.npb_join_critical <- function(balance, critical_loads) {
  coords <- data.table::setDT(list(lon = balance$lon, lat = balance$lat))
  balance |>
    .nbrp_join_critical_layer(
      coords,
      critical_loads$crit_nh3_emission,
      "critical_air_kgn_ha"
    ) |>
    .nbrp_join_critical_layer(
      coords,
      critical_loads$crit_leaching_gw,
      "critical_gw_kgn_ha"
    ) |>
    .nbrp_join_critical_layer(
      coords,
      critical_loads$crit_load_sw,
      "critical_sw_kgn_ha"
    )
}

# Match one critical layer onto the balance grid without copying the full table.
# Duplicate keys or uncovered positive-area rows delegate to
# .n_join_critical_complete() so abort conditions stay identical.
.nbrp_join_critical_layer <- function(x, coords, layer, name) {
  crit_dt <- data.table::setDT(list(lon = layer$lon, lat = layer$lat))
  if (anyDuplicated(crit_dt, by = c("lon", "lat")) > 0L) {
    return(.npb_join_one(x, layer, name))
  }
  idx <- crit_dt[coords, on = c("lon", "lat"), which = TRUE]
  vals <- layer$value[idx]
  uncovered <- is.finite(x$area_ha) & x$area_ha > 0 & is.na(vals)
  if (any(uncovered)) {
    return(.npb_join_one(x, layer, name))
  }
  x[[name]] <- vals
  x
}

# Left-join one critical layer by cell and explicitly require coverage for
# positive-area rows. The water minimum needs both sub-media, so a missing load
# cannot be treated as a valid boundary estimate.
.npb_join_one <- function(x, layer, name) {
  crit <- dplyr::transmute(
    layer,
    lon = .data$lon,
    lat = .data$lat,
    "{name}" := .data$value
  )
  .n_join_critical_complete(
    x,
    crit,
    value_col = name,
    source = name
  )
}

# Air medium: build the per-hectare ammonia pressure (soil, or soil plus manure
# management), then decompose it against the critical ammonia emission.
.npb_air <- function(x, nh3_source, data) {
  x |>
    .npb_air_pressure(nh3_source, data) |>
    .npb_decompose_medium("air")
}

# The per-hectare ammonia pressure. area_ha == 0 yields NA rather than a
# non-finite rate.
.npb_air_pressure <- function(x, nh3_source, data) {
  x <- .npb_air_nh3(x, nh3_source, data)
  x$actual_air_kgn_ha <- data.table::fifelse(
    is.finite(x$area_ha) & x$area_ha > 0,
    x$nh3_air_n_t * .kg_per_tonne() / x$area_ha,
    NA_real_
  )
  x
}

# The ammonia mass feeding the air pressure: field nh3_n_t for "soil"; field
# plus manure housing/storage ammonia for "total_agricultural". A requested
# total without the manure-management pool aborts; it is never stamped as total
# while containing soil emissions only.
.npb_air_nh3 <- function(x, nh3_source, data) {
  manure <- data$manure_mgmt_nh3_n_t
  if (nh3_source != "total_agricultural") {
    x$nh3_air_n_t <- x$nh3_n_t
    return(x)
  }
  if (is.null(manure)) {
    cli::cli_abort(c(
      "No manure-management ammonia supplied for {.val total_agricultural}.",
      "i" = "Provide {.field data$manure_mgmt_nh3_n_t} keyed to the balance
             grid, or request {.val soil}."
    ))
  }
  key <- c("lon", "lat", "polity_code", "item_cbs_code", "year")
  .check_columns(
    manure,
    c(key, "manure_mgmt_nh3_n_t"),
    "manure_mgmt_nh3_n_t"
  )
  m_dt <- data.table::setDT(as.list(manure)[key])
  if (anyDuplicated(m_dt, by = key) > 0L) {
    x <- dplyr::left_join(
      x,
      dplyr::select(manure, dplyr::all_of(key), "manure_mgmt_nh3_n_t"),
      by = key,
      relationship = "many-to-one"
    )
  } else {
    x_dt <- data.table::setDT(as.list(x)[key])
    idx <- m_dt[x_dt, on = key, which = TRUE]
    x$manure_mgmt_nh3_n_t <- manure$manure_mgmt_nh3_n_t[idx]
  }
  x <- .npb_share_manure_by_regime(x, key)
  mm <- x$manure_mgmt_nh3_n_t
  x$nh3_air_n_t <- x$nh3_n_t + data.table::fifelse(is.na(mm), 0, mm)
  x
}

# A balance split into rainfed and irrigated rows carries two rows per key,
# while the manure-management ammonia is keyed without the regime. Each row
# takes the share of the cell-crop's harvested area it holds, the same basis
# its manure inputs were split on, so the key's total is booked once. A
# cell-crop with no harvested area in the balance follows the rows' share of
# N input (the split applied to its manure), and one with neither books it
# on the rainfed row.
.npb_share_manure_by_regime <- function(x, key) {
  if (!rlang::has_name(x, "water_regime") || nrow(x) == 0L) {
    return(x)
  }
  n <- nrow(x)
  area <- data.table::fifelse(is.na(x$area_ha), 0, as.numeric(x$area_ha))
  input <- if (rlang::has_name(x, "n_input_std_t")) {
    data.table::fifelse(
      is.na(x$n_input_std_t),
      0,
      as.numeric(x$n_input_std_t)
    )
  } else {
    numeric(n)
  }
  dt <- data.table::setDT(c(
    as.list(x)[key],
    list(.area = area, .inp = input)
  ))
  dt[,
    c(".area_tot", ".inp_tot") := lapply(.SD, sum),
    by = key,
    .SDcols = c(".area", ".inp")
  ]
  area_tot <- dt[[".area_tot"]]
  inp_tot <- dt[[".inp_tot"]]
  share <- data.table::fifelse(
    area_tot > 0,
    area / area_tot,
    data.table::fifelse(
      inp_tot > 0,
      input / inp_tot,
      data.table::fifelse(x$water_regime == "rainfed", 1, 0, na = 0)
    )
  )
  x$manure_mgmt_nh3_n_t <- x$manure_mgmt_nh3_n_t * share
  x
}

# Water medium: the per-hectare nitrate pressure, the binding (tighter) water
# critical load and which sub-medium binds, then the decomposition.
.npb_water <- function(x) {
  gw <- x$critical_gw_kgn_ha
  sw <- x$critical_sw_kgn_ha
  x$actual_water_kgn_ha <- data.table::fifelse(
    is.finite(x$area_ha) & x$area_ha > 0,
    x$no3_n_t * .kg_per_tonne() / x$area_ha,
    NA_real_
  )
  x$critical_water_kgn_ha <- pmin(gw, sw)
  x$binding_water_medium <- data.table::fifelse(
    gw <= sw,
    "groundwater",
    "surface_water"
  )
  .npb_decompose_medium(x, "water")
}

# Decompose one medium's per-hectare pressure into the within/exceedance parts
# (intensity and mass) with the shared exceed-share formula, writing
# medium-suffixed columns (e.g. "air" -> exceed_share_air, exceedance_air_n_t).
.npb_decompose_medium <- function(x, medium) {
  actual <- x[[paste0("actual_", medium, "_kgn_ha")]]
  critical <- x[[paste0("critical_", medium, "_kgn_ha")]]
  area <- x$area_ha
  # An emitted or leached N mass per hectare cannot be negative; report any
  # that is rather than let it through unseen (#378). Values are unchanged.
  .warn_out_of_bounds(actual, paste0("actual_", medium, "_kgn_ha"), lower = 0)
  parts <- .npb_split_rates(actual, critical)
  kg_per_t <- .kg_per_tonne()
  x[[paste0("exceed_share_", medium)]] <- parts$share
  x[[paste0("exceedance_", medium, "_kgn_ha")]] <- parts$exc_rate
  x[[paste0("within_", medium, "_kgn_ha")]] <- parts$wit_rate
  x[[paste0("exceedance_", medium, "_n_t")]] <- parts$exc_rate * area / kg_per_t
  x[[paste0("within_", medium, "_n_t")]] <- parts$wit_rate * area / kg_per_t
  x[[paste0("actual_", medium, "_n_t")]] <- actual * area / kg_per_t
  x
}

# Split per-hectare pressure into share, exceedance rate, and within rate.
# Finite rows stay on .n_exceed_split() verbatim; infinite pressures resolve
# analytically so Inf / Inf and Inf * 0 never produce NaN.
.npb_split_rates <- function(actual, critical) {
  share <- .n_exceed_split(actual, critical)
  exc_rate <- actual * share
  wit_rate <- actual * (1 - share)
  inf_idx <- which(is.infinite(actual))
  if (length(inf_idx) > 0L) {
    act_i <- actual[inf_idx]
    crt_i <- critical[inf_idx]
    pos_inf <- act_i > 0
    neg_inf <- act_i < 0
    pos_det <- pos_inf & !is.na(crt_i) & crt_i < Inf
    pos_ind <- pos_inf & (is.na(crt_i) | crt_i == Inf)
    neg_det <- neg_inf & !is.na(crt_i)
    neg_na <- neg_inf & is.na(crt_i)

    share[inf_idx[pos_det]] <- 1
    exc_rate[inf_idx[pos_det]] <- Inf
    wit_rate[inf_idx[pos_det]] <- pmax(0, crt_i[pos_det])

    share[inf_idx[pos_ind]] <- NA_real_
    exc_rate[inf_idx[pos_ind]] <- NA_real_
    wit_rate[inf_idx[pos_ind]] <- NA_real_

    share[inf_idx[neg_det]] <- 0
    exc_rate[inf_idx[neg_det]] <- 0
    wit_rate[inf_idx[neg_det]] <- -Inf

    share[inf_idx[neg_na]] <- NA_real_
    exc_rate[inf_idx[neg_na]] <- NA_real_
    wit_rate[inf_idx[neg_na]] <- NA_real_
  }
  list(share = share, exc_rate = exc_rate, wit_rate = wit_rate)
}

# The medium exceeded most: NA when a share is NA (a per-cell row with no
# agricultural area, e.g. the deposition/human/SOM non-crop rows, cannot have a
# binding medium), "none" when neither medium exceeds, otherwise the medium with
# the strictly greater exceedance share, or "both" on an exact positive tie.
.npb_binding <- function(x) {
  air <- x$exceed_share_air
  water <- x$exceed_share_water
  x$binding_boundary <- data.table::fifelse(
    is.na(air) | is.na(water),
    NA_character_,
    data.table::fifelse(
      air <= 0 & water <= 0,
      "none",
      data.table::fifelse(
        air > water,
        "air",
        data.table::fifelse(water > air, "water", "both")
      )
    )
  )
  x
}

# Stamp the air-pressure scope and the boundary mode.
.npb_stamp <- function(x, nh3_source) {
  n <- nrow(x)
  x$nh3_source <- rep(nh3_source, n)
  x$method_boundary <- rep("pathway", n)
  x
}

# Return the requested resolution: the per-crop grid table or the
# polity/country mass aggregate (same grouping key here).
.npb_resolve <- function(x, resolution) {
  if (resolution == "grid") {
    return(.npb_grid_cols(x))
  }
  .npb_aggregate(x, c("polity_code", "item_cbs_code", "year"))
}

# The per-crop grid table Module 4 consumes.
.npb_grid_cols <- function(x) {
  keep <- c(
    "lon",
    "lat",
    "polity_code",
    "item_cbs_code",
    intersect("water_regime", names(x)),
    "year",
    "area_ha",
    "critical_air_kgn_ha",
    "actual_air_kgn_ha",
    "exceed_share_air",
    "exceedance_air_kgn_ha",
    "within_air_kgn_ha",
    "exceedance_air_n_t",
    "within_air_n_t",
    "actual_air_n_t",
    "critical_gw_kgn_ha",
    "critical_sw_kgn_ha",
    "critical_water_kgn_ha",
    "actual_water_kgn_ha",
    "exceed_share_water",
    "exceedance_water_kgn_ha",
    "within_water_kgn_ha",
    "exceedance_water_n_t",
    "within_water_n_t",
    "actual_water_n_t",
    "binding_water_medium",
    "binding_boundary",
    "nh3_source",
    "method_boundary",
    intersect(c("method_nh3", "method_leaching"), names(x))
  )
  tibble::new_tibble(as.list(x)[keep], nrow = nrow(x))
}

# Sum the per-medium mass terms over cells to the requested key, carrying the
# constant provenance stamps.
.npb_aggregate <- function(x, key) {
  mass_cols <- c(
    "exceedance_air_n_t",
    "within_air_n_t",
    "actual_air_n_t",
    "exceedance_water_n_t",
    "within_water_n_t",
    "actual_water_n_t"
  )
  method_cols <- intersect(c("method_nh3", "method_leaching"), names(x))
  if (nrow(x) == 0L) {
    empty <- c(
      as.list(x)[key],
      rlang::set_names(rep(list(numeric()), length(mass_cols)), mass_cols),
      list(nh3_source = character(), method_boundary = character()),
      rlang::set_names(rep(list(character()), length(method_cols)), method_cols)
    )
    return(whep_carry_access(tibble::as_tibble(empty), x))
  }
  out <- .nbrp_sum_if_any_dt(x, mass_cols, key)
  n_out <- nrow(out)
  data.table::set(out, j = "nh3_source", value = rep(x$nh3_source[[1L]], n_out))
  data.table::set(
    out,
    j = "method_boundary",
    value = rep(x$method_boundary[[1L]], n_out)
  )
  for (mc in method_cols) {
    v <- x[[mc]]
    u <- unique(v)
    if (length(u) == 1L) {
      val <- if (is.na(u)) "" else u
      data.table::set(out, j = mc, value = rep(val, n_out))
    } else {
      mdt <- data.table::setDT(c(as.list(x)[key], list(.m = v)))
      magg <- mdt[,
        list(
          .val = paste(sort(unique(stats::na.omit(.SD[[1L]]))), collapse = "|")
        ),
        by = key,
        .SDcols = ".m"
      ]
      data.table::set(out, j = mc, value = magg[[".val"]])
    }
  }
  whep_carry_access(tibble::new_tibble(as.list(out), nrow = nrow(out)), x)
}

# Grouped sum with .sum_if_any() NA semantics (all-NA group -> NA_real_),
# using base::sum() for 80-bit extended-precision parity with dplyr/base sums.
.nbrp_sum_if_any_dt <- function(x, cols, by) {
  dt <- data.table::setDT(as.list(x)[c(by, cols)])
  has_na <- vapply(cols, \(col) anyNA(dt[[col]]), logical(1L))
  if (!any(has_na)) {
    return(dt[, lapply(.SD, base::sum), by = by, .SDcols = cols])
  }
  res <- dt[, lapply(.SD, base::sum, na.rm = TRUE), by = by, .SDcols = cols]
  na_cols <- cols[has_na]
  nn_list <- lapply(na_cols, \(col) as.integer(!is.na(dt[[col]])))
  names(nn_list) <- na_cols
  nn_dt <- data.table::setDT(c(as.list(x)[by], nn_list))
  cnt <- nn_dt[, lapply(.SD, sum), by = by, .SDcols = na_cols]
  for (col in na_cols) {
    zero <- cnt[[col]] == 0L
    if (any(zero)) {
      vals <- res[[col]]
      vals[zero] <- NA_real_
      data.table::set(res, j = col, value = vals)
    }
  }
  res
}
