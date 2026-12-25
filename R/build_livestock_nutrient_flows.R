#' Build livestock nutrient flows from realised feed intake.
#'
#' @description
#' Top-level driver that traces the nitrogen, carbon and volatile solids in
#' realised feed intake (the [redistribute_feed()] result) through livestock
#' excretion, manure management and application to soil by land use and crop,
#' plus the management-loss side-streams. It chains
#' [estimate_n_excretion()], [split_manure_management()],
#' [apply_management_losses()] and [allocate_manure_to_land()]; at the
#' `"subnational"` resolution it additionally spills each cell's un-placeable
#' surplus to neighbouring cells with [allocate_manure_transport()] before local
#' disposal. Every method choice is recorded in a `method_*` provenance column and
#' the nitrogen balance (excreted = applied + management losses) is conserved.
#'
#' @param intake A tibble of realised feed intake (the [redistribute_feed()]
#'   result); see [estimate_n_excretion()] for the required columns. At
#'   `"subnational"` resolution `sub_territory` is the `"lon_lat"` cell id.
#' @param resolution One of `"global"`, `"national"` (default) or
#'   `"subnational"`. Transport between cells runs only at `"subnational"`.
#' @param methods A named list of per-stage option lists, any of `excretion`,
#'   `split`, `bedding`, `losses`, `allocation` and `transport`, each forwarded
#'   to the matching pipeline function's `options`. `transport` also takes
#'   `land_split`, which decides where manure trucked into a cell lands inside
#'   that cell's remaining room: `"cropland_first"` (default) fills the
#'   remaining cropland room and puts the rest on grassland, the same priority
#'   [allocate_manure_to_land()] gives a cell's own collected manure;
#'   `"room_share"` splits it in proportion to the remaining cropland and
#'   grassland room; `"cropland_only"` books all of it as cropland, the
#'   behaviour before whep#341, which counts grassland room as cropland. The
#'   total delivered to each cell is the same under all three. `allocation`
#'   accepts `disposal_method = "split_fates"` with caller-supplied
#'   `residual_fate_shares` across `"cropland"`, `"grassland"`,
#'   `"forest_natural"`, and `"disposal"`, partitioning post-transport
#'   residual on each source cell without long-distance transport (whep#391).
#' @param bedding An optional bedding supply from
#'   [build_residue_bedding_supply()]. When given, [add_manure_bedding()] places
#'   it on the litter-using housed streams before the management losses, so the
#'   manure reaching the field is bedded farmyard manure rather than excreta
#'   alone. `NULL` (default) leaves every number excreta-only. Build the
#'   supply from [calculate_residue_destinies()], whose default bedding share
#'   is Wirsenius (2000) Table 3.21 (whep#1005); the turnkey soil-carbon
#'   reader of [build_soil_carbon_inputs()] does so.
#' @param gridded The land-surface layer (`crops` and optional `grass` tibbles)
#'   passed to [allocate_manure_to_land()]; required for the default
#'   `"potential_uptake"` cap. `NULL` is treated as an empty list. The `crop`
#'   column of `crops` is a *code*: `as.character(item_prod_code)` from
#'   [items_prod_full]. That is the one contract, honoured by both consumers of
#'   this function's `applied` stream (the carbon balance and the nitrogen
#'   balance); a crop name is still resolved by the nitrogen path but is
#'   deprecated and warns.
#'
#' @return A named list with `applied` (manure applied per
#'   `land_use x crop (x cell)` with `manure_type` (`"Excreta"`/`"Solid"`/
#'   `"Liquid"`) and all `method_*` provenance columns, including
#'   `method_transport_land_use`, the `land_split` used, `NA` unless the
#'   resolution is `"subnational"`; and the grazing-excreta species mix:
#'   `excreta_cpp_share`, the share of a row's N deposited by cattle,
#'   poultry and pigs, the IPCC 2019 EF3PRP,CPP animals (Vol 4, Ch 11,
#'   Table 11.1 (Updated), p. 11.13), with sheep and other animals (SO)
#'   making up the rest, and `method_excreta_species`, which records where
#'   the share came from (`"engine_livestock_category"`) or why an
#'   `"Excreta"` row has none (`"fallback_label_no_species"`, a row the
#'   manure-type split labelled `"Excreta"` for want of a share, which is not
#'   grazing deposition). Both are `NA` on `"Solid"` and `"Liquid"` rows),
#'   `losses`
#'   (management-loss side-streams per polity) and `excretion` (the
#'   per-category excretion totals).
#' @export
#' @examples
#' intake <- tibble::tribble(
#'   ~year, ~territory, ~sub_territory, ~livestock_category,
#'   ~item_cbs_code, ~feed_quality, ~intake_dm_t,
#'   2020L, "203", NA, "Cattle_milk", 2513L, "high_quality", 200,
#'   2020L, "203", NA, "Cattle_milk", NA, "grass", 600
#' )
#' gridded <- list(
#'   crops = tibble::tribble(
#'     ~year, ~territory, ~sub_territory, ~crop, ~manure_n_receptivity, ~crop_n_cap,
#'     2020L, "203", NA, "44", 6, 200,
#'     2020L, "203", NA, "15", 4, 200
#'   )
#' )
#' build_livestock_nutrient_flows(intake, gridded = gridded)
build_livestock_nutrient_flows <- function(
  intake,
  resolution = "national",
  methods = list(),
  gridded = NULL,
  bedding = NULL
) {
  .check_resolution(resolution)
  m <- .manure_methods(methods)
  grid <- gridded %||% list()
  alloc_opt <- .allocate_options(m$allocation)
  land_split <- .land_split_provenance(resolution, m$transport)

  excretion <- estimate_n_excretion(intake, m$excretion)
  split <- split_manure_management(excretion, m$split)
  if (!is.null(bedding)) {
    split <- add_manure_bedding(split, bedding, m$bedding)
  }
  losses <- apply_management_losses(split, m$losses)

  applied <- if (resolution == "subnational") {
    .manure_subnational(losses, grid, m)
  } else {
    allocate_manure_to_land(losses, grid, m$allocation)
  }

  list(
    applied = applied |>
      .attach_excreta_species(losses) |>
      .tag_provenance(excretion, split, losses, resolution, alloc_opt) |>
      dplyr::mutate(method_transport_land_use = land_split),
    losses = .summarise_losses(losses),
    excretion = excretion
  )
}

# Private helpers ----

.check_resolution <- function(resolution) {
  valid <- c("global", "national", "subnational")
  if (!rlang::is_string(resolution) || !resolution %in% valid) {
    cli::cli_abort("{.arg resolution} must be one of {.val {valid}}.")
  }
  invisible(NULL)
}

.manure_methods <- function(methods) {
  stages <- c(
    "excretion",
    "split",
    "bedding",
    "losses",
    "allocation",
    "transport"
  )
  bad <- setdiff(names(methods), stages)
  if (length(bad) > 0) {
    cli::cli_abort(
      "Unknown {.arg methods} stage(s): {.val {bad}}. Use {.val {stages}}."
    )
  }
  stats::setNames(lapply(stages, function(s) methods[[s]] %||% list()), stages)
}

# No na.rm here (whep#226): `losses` is always the internally-computed
# apply_management_losses() result, never caller-supplied, and none of these
# columns can carry an NA on that path -- apply_management_losses() already
# aborts if a loss fraction or EF3 is missing, and every upstream sum feeding
# n_stream (estimate_n_excretion()) already uses na.rm = TRUE, so a sparse
# input becomes 0 there, not NA, before it ever reaches this helper. Measured
# on real 1970 and 2010 national runs: 0 of ~462k rows and 0 of ~29k groups
# carry an NA in any of these 7 columns. na.rm would only matter for a whole-
# NA group, and per whep#972 that would silently fabricate a 0 for a case
# that cannot occur here.
.summarise_losses <- function(losses) {
  cols <- c(
    "n_volatilized",
    "n_leached",
    "n2o_direct_n",
    "n2_n",
    "n2o_indirect_n",
    "c_lost",
    "vs_destroyed"
  )
  dt <- data.table::setDT(as.list(losses))
  out <- dt[,
    lapply(.SD, sum),
    by = c("year", "territory", "sub_territory"),
    .SDcols = cols
  ]
  .ma_dt_to_tibble(out)
}

# Stamp every row with the caller's actual stage choices. The allocation
# provenance is set from the resolved options (not read off the rows) so that
# transported/disposed rows and the internal "retain_unallocated" pass used by
# the subnational composition do not leak NA or the internal label.
.tag_provenance <- function(
  applied,
  excretion,
  split,
  losses,
  resolution,
  alloc_opt
) {
  m_transport <- if (identical(resolution, "subnational")) {
    "room_weighted"
  } else {
    NA_character_
  }
  applied |>
    dplyr::mutate(
      resolution = resolution,
      method_n_excretion = excretion$method_n_excretion[1],
      method_vs = excretion$method_vs[1],
      method_digestibility = excretion$method_digestibility[1],
      method_c_excretion = excretion$method_c_excretion[1],
      method_forage_n = excretion$method_forage_n[1],
      method_mms = split$method_mms[1],
      method_losses = losses$method_losses[1],
      method_bedding_c = losses$method_bedding_c[1],
      method_indirect_n2o = losses$method_indirect_n2o[1],
      method_direct_n2o = losses$method_direct_n2o[1],
      method_bedding_mms = if (rlang::has_name(split, "method_bedding_mms")) {
        split$method_bedding_mms[1]
      } else {
        NA_character_
      },
      method_allocation = alloc_opt$method,
      method_cap = alloc_opt$cap_method,
      disposal_method = alloc_opt$disposal_method,
      method_transport = m_transport
    )
}

# The transport land split is only meaningful where transport runs; a
# national/global run records NA, like method_transport.
.land_split_provenance <- function(resolution, transport_m) {
  if (!identical(resolution, "subnational")) {
    return(NA_character_)
  }
  .transport_land_split(transport_m)
}

# Subnational: allocate per cell while RETAINING the un-placeable surplus, spill
# that surplus to neighbouring cells' remaining room, then dispose what is still
# left per the caller's disposal method. Mass is conserved at each step.
.manure_subnational <- function(losses, gridded, m) {
  local_opt <- utils::modifyList(
    m$allocation,
    list(disposal_method = "retain_unallocated")
  )
  local_opt$residual_fate_shares <- NULL
  local <- suppressWarnings(
    allocate_manure_to_land(losses, gridded, local_opt)
  )
  surplus <- .cell_surplus(local)
  room <- .cell_room(local, gridded, m$allocation)
  tr_opt <- .transport_options(m$transport)
  sources <- .transport_sources(surplus)
  sinks <- .transport_sinks(room)
  pair_flows <- .transport_flows(sources, sinks, tr_opt)
  flows <- .assemble_transport(sources, pair_flows)
  by_type <- .transport_type_from_flows(local, sources, pair_flows)
  landing <- list(
    room = room,
    land_split = .transport_land_split(m$transport),
    cell_area = .cell_cropland_weight(gridded[["crops"]], m$allocation)
  )
  .fold_transport(local, flows, by_type, m$allocation, landing)
}

# Which land use transported manure lands on, inside each sink cell's
# remaining room (whep#341). A modelling choice, so it is selectable through
# `methods$transport$land_split` and recorded in `method_transport_land_use`:
# * "cropland_first" (default): fill the sink's remaining cropland room first,
#   then its grassland room -- the priority allocate_manure_to_land() already
#   applies to a cell's own collected manure (cropland to its cap, the surplus
#   spilled onto grassland), so trucked and local manure follow one rule.
# * "room_share": split in proportion to the sink's remaining cropland and
#   grassland room, the rule proposed in whep#341.
# * "cropland_only": book it all as cropland, the behaviour before whep#341,
#   which labels grassland room as cropland.
# The mass delivered to each sink is identical under all three; only its
# cropland/grassland split moves.
.transport_land_splits <- function() {
  c("cropland_first", "room_share", "cropland_only")
}

.transport_land_split <- function(transport_m) {
  land_split <- transport_m$land_split %||% "cropland_first"
  rlang::arg_match(land_split, .transport_land_splits())
}

# Split each sink's transported total by the manure_type mix sent by its
# contributing source cells, and each source's residual by its own local
# manure_type mix.
.transport_type_from_flows <- function(local, sources, pair_flows) {
  type_mix <- .surplus_type_mix(local)
  list(
    transported = .split_transported(pair_flows, type_mix),
    residual = .split_residual(sources, pair_flows, type_mix)
  )
}

.surplus_type_mix <- function(local) {
  dt <- data.table::setDT(as.list(local))[land_use == "Unallocated"]
  if (nrow(dt) == 0L) {
    return(tibble::tibble(
      year = local$year[0L],
      territory = character(),
      source_cell = character(),
      manure_type = character(),
      share = numeric()
    ))
  }
  dt[,
    cell_total := sum(applied_n),
    by = c("year", "territory", "sub_territory")
  ]
  tibble::tibble(
    year = dt$year,
    territory = dt$territory,
    source_cell = dt$sub_territory,
    manure_type = dt$manure_type,
    share = data.table::fifelse(
      dt$cell_total > 0,
      dt$applied_n / dt$cell_total,
      0
    )
  )
}

.split_transported <- function(pair_flows, type_mix) {
  if (nrow(pair_flows) == 0L) {
    return(tibble::tibble(
      year = pair_flows$year[0L],
      territory = character(),
      sub_territory = character(),
      manure_type = character(),
      applied_n = numeric()
    ))
  }
  pf <- data.table::setDT(as.list(
    pair_flows[c("year", "territory", "source_cell", "sink_cell", "flow_n")]
  ))
  tm <- data.table::setDT(as.list(type_mix))
  j <- tm[
    pf,
    on = c("year", "territory", "source_cell"),
    allow.cartesian = TRUE
  ]
  j[, .part_n := flow_n * share]
  out <- j[,
    .(applied_n = sum(.part_n)),
    by = c("year", "territory", "sink_cell", "manure_type")
  ]
  data.table::setnames(out, "sink_cell", "sub_territory")
  .ma_dt_to_tibble(out)
}

.split_residual <- function(sources, pair_flows, type_mix) {
  if (nrow(sources) == 0L) {
    return(tibble::tibble(
      year = sources$year[0L],
      territory = character(),
      sub_territory = character(),
      manure_type = character(),
      applied_n = numeric()
    ))
  }
  s_dt <- data.table::setDT(as.list(sources))
  if (nrow(pair_flows) > 0L) {
    pf <- data.table::setDT(as.list(pair_flows))
    sent <- pf[,
      .(sent_n = sum(flow_n)),
      by = c("year", "territory", "source_cell")
    ]
    s_dt[sent, sent_n := i.sent_n, on = c("year", "territory", "source_cell")]
    s_dt[, sent_n := data.table::fcoalesce(sent_n, 0)]
  } else {
    s_dt[, sent_n := 0]
  }
  s_dt[, residual_n := surplus_n - sent_n]
  rem <- s_dt[residual_n > 1e-12]
  if (nrow(rem) == 0L) {
    return(tibble::tibble(
      year = sources$year[0L],
      territory = character(),
      sub_territory = character(),
      manure_type = character(),
      applied_n = numeric()
    ))
  }
  tm <- data.table::setDT(as.list(type_mix))
  j <- tm[
    rem,
    on = c("year", "territory", "source_cell"),
    allow.cartesian = TRUE
  ]
  tibble::tibble(
    year = j$year,
    territory = j$territory,
    sub_territory = j$source_cell,
    manure_type = j$manure_type,
    applied_n = j$residual_n * j$share
  )
}

.apply_type_split <- function(pooled, by_type) {
  if (nrow(pooled) == 0L) {
    pooled$manure_type <- character()
    return(pooled)
  }
  bt <- data.table::setDT(as.list(by_type))
  by_cols <- c("year", "territory", "sub_territory")
  if (nrow(bt) > 0L) {
    bt[, cell_total := sum(applied_n), by = by_cols]
    bt[,
      share := data.table::fifelse(cell_total > 0, applied_n / cell_total, 0)
    ]
    sh <- bt[, c(by_cols, "manure_type", "share"), with = FALSE]
  } else {
    sh <- data.table::data.table(
      year = pooled$year[0L],
      territory = character(),
      sub_territory = character(),
      manure_type = character(),
      share = numeric()
    )
  }
  p_dt <- data.table::setDT(as.list(pooled))
  p_dt[, .ts_row_id := .I]
  j <- sh[p_dt, on = by_cols, allow.cartesian = TRUE]
  miss <- is.na(j$manure_type)
  if (any(miss)) {
    j[miss, `:=`(manure_type = "Excreta", share = 1)]
  }
  j[, `:=`(
    applied_n = applied_n * share,
    applied_c = applied_c * share,
    applied_vs = applied_vs * share
  )]
  data.table::setorderv(j, ".ts_row_id")
  j[, c(".ts_row_id", "share") := NULL]
  data.table::setcolorder(j, c(names(pooled), "manure_type"))
  .ma_dt_to_tibble(j)
}

.cell_surplus <- function(local) {
  local |>
    dplyr::filter(.data$land_use == "Unallocated") |>
    dplyr::transmute(
      year = .data$year,
      territory = .data$territory,
      sub_territory = .data$sub_territory,
      surplus_n = .data$applied_n,
      surplus_c = .data$applied_c,
      surplus_vs = .data$applied_vs
    )
}

# Remaining room per cell, per land use: the resolved cropland cap minus the
# collected manure already placed locally on cropland, and likewise for
# grassland (grazing deposition is in situ, not charged to the cap, matching
# allocate_manure_to_land). `room_n` is their sum, the pooled room the
# transport step fills; the two parts decide where it lands (whep#341).
.cell_room <- function(local, gridded, alloc_methods) {
  opt <- .allocate_options(alloc_methods)
  by_cols <- c("year", "territory", "sub_territory")
  cc_dt <- data.table::setDT(as.list(.prepare_crop_layer(
    gridded[["crops"]],
    opt
  )))
  crop_cap <- .ma_dt_to_tibble(cc_dt[, .(cap = sum(cap_n)), by = by_cols])
  grass_cap <- .prepare_grass_cap(gridded[["grass"]], opt)
  l_dt <- data.table::setDT(as.list(local))[source_stream == "collected"]
  l_dt[, `:=`(
    .pc = data.table::fifelse(land_use == "Cropland", applied_n, 0),
    .pg = data.table::fifelse(land_use == "Grassland", applied_n, 0)
  )]
  placed <- l_dt[,
    .(placed_crop = sum(.pc), placed_grass = sum(.pg)),
    by = by_cols
  ]
  base <- .join_cell_grass_cap(crop_cap, grass_cap)
  b_dt <- data.table::setDT(as.list(base))
  b_dt[
    placed,
    `:=`(placed_crop = i.placed_crop, placed_grass = i.placed_grass),
    on = by_cols
  ]
  b_dt[, `:=`(
    crop_room_n = pmax(0, cap - data.table::fcoalesce(placed_crop, 0)),
    grass_room_n = pmax(0, grass_cap_n - data.table::fcoalesce(placed_grass, 0))
  )]
  b_dt[, room_n := crop_room_n + grass_room_n]
  .ma_dt_to_tibble(
    b_dt[, c(by_cols, "room_n", "crop_room_n", "grass_room_n"), with = FALSE]
  )
}

.cell_cropland_weight <- function(crops, alloc_methods) {
  if (is.null(crops) || nrow(crops) == 0L) {
    return(tibble::tibble(
      year = integer(),
      territory = character(),
      sub_territory = character(),
      crop_wt = numeric()
    ))
  }
  opt <- .allocate_options(alloc_methods)
  by_cols <- c("year", "territory", "sub_territory")
  if (
    identical(opt$cap_method, "fixed_ceiling") &&
      rlang::has_name(crops, "crop_area_ha")
  ) {
    dt <- data.table::setDT(as.list(.ma_norm_sub(crops)))
    return(.ma_dt_to_tibble(
      dt[, .(crop_wt = sum(crop_area_ha)), by = by_cols]
    ))
  }
  dt <- data.table::setDT(as.list(.prepare_crop_layer(crops, opt)))
  .ma_dt_to_tibble(dt[, .(crop_wt = sum(cap_n)), by = by_cols])
}

.join_cell_grass_cap <- function(crop_cap, grass_cap) {
  if (is.null(grass_cap)) {
    return(dplyr::mutate(crop_cap, grass_cap_n = 0))
  }
  dplyr::full_join(
    crop_cap,
    dplyr::rename(grass_cap, grass_cap_n = "grass_n_cap"),
    by = c("year", "territory", "sub_territory")
  ) |>
    dplyr::mutate(
      cap = dplyr::coalesce(.data$cap, 0),
      grass_cap_n = dplyr::coalesce(.data$grass_cap_n, 0)
    )
}

# Replace each source cell's retained surplus with the transport outcome:
# manure delivered to neighbours, plus the un-transportable remainder disposed
# locally per the caller's disposal method.
.fold_transport <- function(local, flows, by_type, alloc_methods, landing) {
  opt <- .allocate_options(alloc_methods)
  kept <- dplyr::filter(local, .data$land_use != "Unallocated")
  shares <- flows |>
    dplyr::filter(.data$kind == "transported") |>
    .transport_crop_share(landing$room, landing$land_split)
  transported <- dplyr::bind_rows(
    .scale_landing(shares, .data$crop_share) |>
      .transport_landing("Cropland", FALSE, by_type$transported),
    .scale_landing(shares, 1 - .data$crop_share) |>
      .transport_landing("Grassland", FALSE, by_type$transported)
  )
  res_flows <- dplyr::filter(flows, .data$kind == "residual")
  residual <- if (identical(opt$disposal_method, "polity_room")) {
    .polity_room_landing(res_flows, transported, landing, by_type$residual)
  } else if (identical(opt$disposal_method, "split_fates")) {
    .split_fates_landing(
      res_flows,
      opt$residual_fate_shares,
      by_type$residual
    )
  } else {
    .transport_landing(
      res_flows,
      .disposal_land_use(opt$disposal_method),
      .disposal_over_cap(opt$disposal_method),
      by_type$residual
    )
  }
  dplyr::bind_rows(kept, transported, residual)
}

# Route post-transport residual across the polity's remaining cropland room
# under the cap first, then spread any polity-wide overflow proportionally by
# cell cropland area. Prevents trace-cropland cells from receiving unphysical
# densities while conserving 100% of N, C, VS, and manure_type mass per polity.
.polity_room_landing <- function(res_flows, transported, landing, by_type) {
  if (nrow(res_flows) == 0L) {
    return(.transport_landing(res_flows, "Cropland", FALSE, by_type))
  }
  pol_keys <- c("year", "territory")
  cell_keys <- c("year", "territory", "sub_territory")
  r_dt <- data.table::setDT(as.list(res_flows))
  pol_res <- r_dt[,
    .(
      pol_n = sum(applied_n),
      pol_c = sum(applied_c),
      pol_vs = sum(applied_vs)
    ),
    by = pol_keys
  ][pol_n > 1e-12]
  if (nrow(pol_res) == 0L) {
    return(.transport_landing(res_flows[0L, ], "Cropland", FALSE, by_type))
  }

  pol_type <- .polity_type_shares(by_type)
  cells <- .polity_remaining_cells(landing$room, transported, landing$cell_area)
  cells <- cells[pol_res, on = pol_keys, nomatch = NULL, allow.cartesian = TRUE]

  parts <- list()
  if (nrow(cells) > 0L) {
    cells[,
      `:=`(
        tot_room = sum(rem_room),
        tot_wt = sum(crop_wt)
      ),
      by = pol_keys
    ]
    cells[,
      add1_n := data.table::fifelse(
        tot_room > 0,
        rem_room * pmin(1, pol_n / tot_room),
        0
      )
    ]
    cells[, `:=`(
      add1_c = pol_c * (add1_n / pol_n),
      add1_vs = pol_vs * (add1_n / pol_n)
    )]
    s1 <- cells[add1_n > 1e-12]
    if (nrow(s1) > 0L) {
      parts[[length(parts) + 1L]] <- .polity_split_landing(
        s1[, .(
          year,
          territory,
          sub_territory,
          applied_n = add1_n,
          applied_c = add1_c,
          applied_vs = add1_vs
        )],
        over_cap = FALSE,
        pol_type = pol_type
      )
    }

    cells[,
      `:=`(
        ov_n = pol_n - sum(add1_n),
        ov_c = pol_c - sum(add1_c),
        ov_vs = pol_vs - sum(add1_vs)
      ),
      by = pol_keys
    ]
    cells[,
      wt_sh := data.table::fifelse(
        tot_wt > 0,
        crop_wt / tot_wt,
        data.table::fifelse(tot_room > 0, rem_room / tot_room, 0)
      )
    ]
    s2 <- cells[ov_n > 1e-12 & wt_sh > 0]
    if (nrow(s2) > 0L) {
      parts[[length(parts) + 1L]] <- .polity_split_landing(
        s2[, .(
          year,
          territory,
          sub_territory,
          applied_n = ov_n * wt_sh,
          applied_c = ov_c * wt_sh,
          applied_vs = ov_vs * wt_sh
        )],
        over_cap = TRUE,
        pol_type = pol_type
      )
    }
    placed_pols <- unique(cells[
      tot_room > 0 | tot_wt > 0,
      pol_keys,
      with = FALSE
    ])
  } else {
    placed_pols <- pol_res[0L, pol_keys, with = FALSE]
  }

  unplaced <- r_dt[!placed_pols, on = pol_keys]
  if (nrow(unplaced) > 0L) {
    parts[[length(parts) + 1L]] <- .transport_landing(
      .ma_dt_to_tibble(unplaced),
      "Cropland",
      TRUE,
      by_type
    )
  }
  if (length(parts) == 0L) {
    return(.transport_landing(res_flows[0L, ], "Cropland", FALSE, by_type))
  }
  dplyr::bind_rows(parts)
}

.polity_remaining_cells <- function(room, transported, cell_area) {
  cell_keys <- c("year", "territory", "sub_territory")
  rm_dt <- data.table::setDT(as.list(room[c(cell_keys, "crop_room_n")]))
  if (nrow(transported) > 0L) {
    tr_dt <- data.table::setDT(as.list(transported))[land_use == "Cropland"]
    if (nrow(tr_dt) > 0L) {
      tr_sum <- tr_dt[, .(tr_n = sum(applied_n)), by = cell_keys]
      rm_dt[tr_sum, tr_n := i.tr_n, on = cell_keys]
      rm_dt[, rem_room := pmax(0, crop_room_n - data.table::fcoalesce(tr_n, 0))]
    } else {
      rm_dt[, rem_room := crop_room_n]
    }
  } else {
    rm_dt[, rem_room := crop_room_n]
  }
  rm_dt <- rm_dt[, c(cell_keys, "rem_room"), with = FALSE]
  wt_dt <- data.table::setDT(as.list(cell_area))
  out <- merge(rm_dt, wt_dt, by = cell_keys, all = TRUE, sort = FALSE)
  out[, `:=`(
    rem_room = data.table::fcoalesce(rem_room, 0),
    crop_wt = data.table::fcoalesce(crop_wt, 0)
  )]
  out[rem_room > 0 | crop_wt > 0]
}

.polity_type_shares <- function(by_type) {
  pol_keys <- c("year", "territory")
  bt <- data.table::setDT(as.list(by_type))
  if (nrow(bt) == 0L) {
    return(data.table::data.table(
      year = by_type$year[0L],
      territory = character(),
      manure_type = character(),
      share = numeric()
    ))
  }
  agg <- bt[, .(type_n = sum(applied_n)), by = c(pol_keys, "manure_type")]
  agg[, pol_t := sum(type_n), by = pol_keys]
  agg[, share := data.table::fifelse(pol_t > 0, type_n / pol_t, 0)]
  agg[, c(pol_keys, "manure_type", "share"), with = FALSE]
}

.polity_split_landing <- function(dt, over_cap, pol_type) {
  pol_keys <- c("year", "territory")
  dt[, .pl_row_id := .I]
  j <- pol_type[dt, on = pol_keys, allow.cartesian = TRUE]
  miss <- is.na(j$manure_type)
  if (any(miss)) {
    j[miss, `:=`(manure_type = "Excreta", share = 1)]
  }
  j[, `:=`(
    land_use = "Cropland",
    crop = NA_character_,
    source_stream = "transported",
    applied_n = applied_n * share,
    applied_c = applied_c * share,
    applied_vs = applied_vs * share,
    over_cap = over_cap
  )]
  data.table::setorderv(j, ".pl_row_id")
  .ma_dt_to_tibble(j[, .(
    year,
    territory,
    sub_territory,
    land_use,
    crop,
    source_stream,
    applied_n,
    applied_c,
    applied_vs,
    over_cap,
    manure_type
  )])
}

# Share of each sink's delivered N that lands on cropland under `land_split`
# (see .transport_land_split()). A sink never receives more than its room_n,
# so under "cropland_first" the grassland part stays within its grassland room.
.transport_crop_share <- function(transported, room, land_split) {
  room <- dplyr::select(
    room,
    "year",
    "territory",
    "sub_territory",
    "crop_room_n",
    "grass_room_n"
  )
  transported |>
    dplyr::left_join(room, by = c("year", "territory", "sub_territory")) |>
    dplyr::mutate(
      crop_room_n = dplyr::coalesce(.data$crop_room_n, 0),
      sink_room_n = .data$crop_room_n + dplyr::coalesce(.data$grass_room_n, 0),
      crop_share = dplyr::case_when(
        land_split == "room_share" & .data$sink_room_n > 0 ~
          .data$crop_room_n / .data$sink_room_n,
        land_split == "cropland_first" & .data$applied_n > 0 ~
          pmin(.data$applied_n, .data$crop_room_n) / .data$applied_n,
        .default = 1
      )
    ) |>
    dplyr::select(-"crop_room_n", -"grass_room_n", -"sink_room_n")
}

# Scale a landed tibble's N/C/VS by a per-row share (the bundle C:N and VS:N
# are unchanged) and drop the rows the share empties.
.scale_landing <- function(shares, share) {
  shares |>
    dplyr::mutate(.share = {{ share }}) |>
    dplyr::filter(.data$.share > 0) |>
    dplyr::mutate(
      applied_n = .data$applied_n * .data$.share,
      applied_c = .data$applied_c * .data$.share,
      applied_vs = .data$applied_vs * .data$.share
    ) |>
    dplyr::select(-".share", -"crop_share")
}

.transport_landing <- function(flows, land_use, over_cap, by_type) {
  dplyr::transmute(
    flows,
    year = .data$year,
    territory = .data$territory,
    sub_territory = .data$sub_territory,
    land_use = land_use,
    crop = NA_character_,
    source_stream = "transported",
    applied_n = .data$applied_n,
    applied_c = .data$applied_c,
    applied_vs = .data$applied_vs,
    over_cap = over_cap
  ) |>
    .apply_type_split(by_type)
}

# Split post-transport residual manure locally on each source cell across
# caller-supplied fate shares (cropland, grassland, forest_natural, disposal),
# keeping over_cap = TRUE and conserving N, C, VS, and manure_type mass without
# long-distance movement (whep#391).
.split_fates_landing <- function(res_flows, shares, by_type) {
  if (nrow(res_flows) == 0L) {
    return(.transport_landing(res_flows, "Cropland", TRUE, by_type))
  }
  lu_map <- .residual_fate_land_uses()
  purrr::imap(shares, function(sh, nm) {
    scaled <- dplyr::mutate(
      res_flows,
      applied_n = .data$applied_n * sh,
      applied_c = .data$applied_c * sh,
      applied_vs = .data$applied_vs * sh
    )
    .transport_landing(scaled, lu_map[[nm]], TRUE, by_type)
  }) |>
    dplyr::bind_rows()
}

# Disposal fate mapping, the twin of allocate_manure_to_land()'s `.disposal_rows`.
.disposal_land_use <- function(disposal_method) {
  switch(
    disposal_method,
    over_apply_local = "Cropland",
    polity_room = "Cropland",
    unmanaged_disposal = "Disposal",
    retain_unallocated = "Unallocated"
  )
}

.disposal_over_cap <- function(disposal_method) {
  disposal_method %in% c("over_apply_local", "polity_room")
}
