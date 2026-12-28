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

  applied_out <- applied |>
    .attach_excreta_species(losses) |>
    .tag_provenance(
      excretion,
      split,
      losses,
      resolution,
      alloc_opt,
      land_split
    )

  list(
    applied = whep_carry_access(
      applied_out,
      intake,
      bedding,
      grid[["crops"]],
      grid[["grass"]]
    ),
    losses = whep_carry_access(
      .summarise_losses(losses),
      intake,
      bedding
    ),
    excretion = whep_carry_access(excretion, intake)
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
  if (!is.list(methods) || is.data.frame(methods)) {
    cli::cli_abort(
      "{.arg methods} must be a named list of per-stage option lists.",
      class = "whep_invalid_manure_methods"
    )
  }
  nms <- names(methods)
  if (
    length(methods) > 0L && (is.null(nms) || any(!nzchar(nms) | is.na(nms)))
  ) {
    cli::cli_abort(
      "Every element of {.arg methods} must be named using {.val {stages}}.",
      class = "whep_invalid_manure_methods"
    )
  }
  bad <- setdiff(nms, stages)
  if (length(bad) > 0L) {
    cli::cli_abort(
      "Unknown {.arg methods} stage(s): {.val {bad}}. Use {.val {stages}}.",
      class = "whep_invalid_manure_methods"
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
  sub_t <- losses$sub_territory
  if (nrow(losses) > 0L && all(is.na(sub_t))) {
    dt <- data.table::setDT(as.list(losses[c("year", "territory", cols)]))
    out <- dt[,
      lapply(.SD, sum),
      by = c("year", "territory"),
      .SDcols = cols
    ]
    n_out <- nrow(out)
    out_list <- c(
      list(
        year = out$year,
        territory = out$territory,
        sub_territory = rep(sub_t[1L], n_out)
      ),
      as.list(out)[cols]
    )
    return(tibble::new_tibble(out_list, nrow = n_out))
  }
  by_cols <- c("year", "territory", "sub_territory")
  dt <- data.table::setDT(as.list(losses[c(by_cols, cols)]))
  out <- dt[,
    lapply(.SD, sum),
    by = by_cols,
    .SDcols = cols
  ]
  data.table::setDF(out)
  attr(out, ".internal.selfref") <- NULL
  tibble::new_tibble(out, nrow = nrow(out))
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
  alloc_opt,
  land_split = NA_character_
) {
  m_transport <- if (identical(resolution, "subnational")) {
    "room_weighted"
  } else {
    NA_character_
  }
  m_bedding_mms <- if (rlang::has_name(split, "method_bedding_mms")) {
    split$method_bedding_mms[1L]
  } else {
    NA_character_
  }
  n <- nrow(applied)
  out <- applied
  out$resolution <- rep(resolution, n)
  out$method_n_excretion <- rep(excretion$method_n_excretion[1L], n)
  out$method_vs <- rep(excretion$method_vs[1L], n)
  out$method_digestibility <- rep(excretion$method_digestibility[1L], n)
  out$method_c_excretion <- rep(excretion$method_c_excretion[1L], n)
  out$method_forage_n <- rep(excretion$method_forage_n[1L], n)
  out$method_mms <- rep(split$method_mms[1L], n)
  out$method_losses <- rep(losses$method_losses[1L], n)
  out$method_bedding_c <- rep(losses$method_bedding_c[1L], n)
  out$method_indirect_n2o <- rep(losses$method_indirect_n2o[1L], n)
  out$method_direct_n2o <- rep(losses$method_direct_n2o[1L], n)
  out$method_bedding_mms <- rep(m_bedding_mms, n)
  out$method_allocation <- rep(alloc_opt$method, n)
  out$method_cap <- rep(alloc_opt$cap_method, n)
  out$disposal_method <- rep(alloc_opt$disposal_method, n)
  out$method_transport <- rep(m_transport, n)
  out$method_transport_land_use <- rep(land_split, n)
  out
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
  alloc_opt <- .allocate_options(m$allocation)
  local_opt <- utils::modifyList(
    m$allocation,
    list(disposal_method = "retain_unallocated")
  )
  local_opt$residual_fate_shares <- NULL
  local <- suppressWarnings(
    allocate_manure_to_land(losses, gridded, local_opt)
  )
  surplus <- .cell_surplus(local)
  room_info <- .cell_room_with_cap(local, gridded, m$allocation)
  room <- room_info$room
  tr_opt <- .transport_options(m$transport)
  sources <- .transport_sources(surplus)
  sinks <- .transport_sinks(room)
  pair_flows <- .transport_flows(sources, sinks, tr_opt)
  flows <- .assemble_transport(sources, pair_flows)
  by_type <- .transport_type_from_flows(local, sources, pair_flows)
  cell_area <- if (identical(alloc_opt$disposal_method, "polity_room")) {
    .resolve_cell_area(gridded[["crops"]], alloc_opt, room_info$crop_cap)
  } else {
    NULL
  }
  landing <- list(
    room = room,
    land_split = .transport_land_split(m$transport),
    cell_area = cell_area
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
  idx <- which(!is.na(local$land_use) & local$land_use == "Unallocated")
  if (length(idx) == 0L) {
    return(tibble::new_tibble(
      list(
        year = local$year[0L],
        territory = character(),
        source_cell = character(),
        manure_type = character(),
        share = numeric()
      ),
      nrow = 0L
    ))
  }
  dt <- data.table::setDT(list(
    year = local$year[idx],
    territory = local$territory[idx],
    sub_territory = local$sub_territory[idx],
    manure_type = local$manure_type[idx],
    applied_n = local$applied_n[idx]
  ))
  dt[,
    cell_total := sum(applied_n),
    by = c("year", "territory", "sub_territory")
  ]
  ct <- dt$cell_total
  sh <- numeric(nrow(dt))
  pos <- ct > 0
  if (any(pos)) {
    sh[pos] <- dt$applied_n[pos] / ct[pos]
  }
  tibble::new_tibble(
    list(
      year = dt$year,
      territory = dt$territory,
      source_cell = dt$sub_territory,
      manure_type = dt$manure_type,
      share = sh
    ),
    nrow = nrow(dt)
  )
}

.split_transported <- function(pair_flows, type_mix) {
  if (nrow(pair_flows) == 0L) {
    return(tibble::new_tibble(
      list(
        year = pair_flows$year[0L],
        territory = character(),
        sub_territory = character(),
        manure_type = character(),
        applied_n = numeric()
      ),
      nrow = 0L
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
  data.table::setDF(out)
  attr(out, ".internal.selfref") <- NULL
  tibble::new_tibble(out, nrow = nrow(out))
}

.split_residual <- function(sources, pair_flows, type_mix) {
  if (nrow(sources) == 0L) {
    return(tibble::new_tibble(
      list(
        year = sources$year[0L],
        territory = character(),
        sub_territory = character(),
        manure_type = character(),
        applied_n = numeric()
      ),
      nrow = 0L
    ))
  }
  s_dt <- data.table::setDT(as.list(sources))
  if (nrow(pair_flows) > 0L) {
    pf <- data.table::setDT(as.list(
      pair_flows[c("year", "territory", "source_cell", "flow_n")]
    ))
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
    return(tibble::new_tibble(
      list(
        year = sources$year[0L],
        territory = character(),
        sub_territory = character(),
        manure_type = character(),
        applied_n = numeric()
      ),
      nrow = 0L
    ))
  }
  tm <- data.table::setDT(as.list(type_mix))
  j <- tm[
    rem,
    on = c("year", "territory", "source_cell"),
    allow.cartesian = TRUE
  ]
  tibble::new_tibble(
    list(
      year = j$year,
      territory = j$territory,
      sub_territory = j$source_cell,
      manure_type = j$manure_type,
      applied_n = j$residual_n * j$share
    ),
    nrow = nrow(j)
  )
}

.compute_type_shares_dt <- function(by_type, year_proto) {
  by_cols <- c("year", "territory", "sub_territory")
  if (nrow(by_type) == 0L) {
    return(data.table::data.table(
      year = year_proto,
      territory = character(),
      sub_territory = character(),
      manure_type = character(),
      share = numeric()
    ))
  }
  bt <- data.table::setDT(as.list(by_type[c(
    by_cols,
    "manure_type",
    "applied_n"
  )]))
  bt[, cell_total := sum(applied_n), by = by_cols]
  ct <- bt$cell_total
  sh_val <- numeric(nrow(bt))
  pos <- ct > 0
  if (any(pos)) {
    sh_val[pos] <- bt$applied_n[pos] / ct[pos]
  }
  bt[, share := sh_val]
  bt[, c(by_cols, "manure_type", "share"), with = FALSE]
}

.apply_type_split_dt <- function(pooled, sh) {
  if (nrow(pooled) == 0L) {
    pooled$manure_type <- character()
    return(pooled)
  }
  by_cols <- c("year", "territory", "sub_territory")
  p_cols <- names(pooled)
  p_dt <- data.table::setDT(as.list(pooled))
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
  j[, share := NULL]
  data.table::setcolorder(j, c(p_cols, "manure_type"))
  data.table::setDF(j)
  attr(j, ".internal.selfref") <- NULL
  tibble::new_tibble(j, nrow = nrow(j))
}

.apply_type_split <- function(pooled, by_type) {
  if (nrow(pooled) == 0L) {
    pooled$manure_type <- character()
    return(pooled)
  }
  sh <- .compute_type_shares_dt(by_type, pooled$year[0L])
  .apply_type_split_dt(pooled, sh)
}

.cell_surplus <- function(local) {
  idx <- which(!is.na(local$land_use) & local$land_use == "Unallocated")
  tibble::new_tibble(
    list(
      year = local$year[idx],
      territory = local$territory[idx],
      sub_territory = local$sub_territory[idx],
      surplus_n = local$applied_n[idx],
      surplus_c = local$applied_c[idx],
      surplus_vs = local$applied_vs[idx]
    ),
    nrow = length(idx)
  )
}

# Remaining room per cell, per land use: the resolved cropland cap minus the
# collected manure already placed locally on cropland, and likewise for
# grassland (grazing deposition is in situ, not charged to the cap, matching
# allocate_manure_to_land). `room_n` is their sum, the pooled room the
# transport step fills; the two parts decide where it lands (whep#341).
.cell_room <- function(local, gridded, alloc_methods) {
  .cell_room_with_cap(local, gridded, alloc_methods)$room
}

.cell_room_with_cap <- function(local, gridded, alloc_methods) {
  opt <- .allocate_options(alloc_methods)
  by_cols <- c("year", "territory", "sub_territory")
  crop_layer <- .prepare_crop_layer(gridded[["crops"]], opt)
  cc_dt <- data.table::setDT(as.list(crop_layer[c(by_cols, "cap_n")]))
  crop_cap_dt <- cc_dt[, .(cap = sum(cap_n)), by = by_cols]
  grass_cap <- .prepare_grass_cap(gridded[["grass"]], opt)

  c_idx <- which(
    !is.na(local$source_stream) & local$source_stream == "collected"
  )
  if (length(c_idx) > 0L) {
    lu_c <- local$land_use[c_idx]
    an_c <- local$applied_n[c_idx]
    pc <- numeric(length(c_idx))
    pg <- numeric(length(c_idx))
    is_crop <- !is.na(lu_c) & lu_c == "Cropland"
    is_grass <- !is.na(lu_c) & lu_c == "Grassland"
    if (any(is_crop)) {
      pc[is_crop] <- an_c[is_crop]
    }
    if (any(is_grass)) {
      pg[is_grass] <- an_c[is_grass]
    }
    l_dt <- data.table::setDT(list(
      year = local$year[c_idx],
      territory = local$territory[c_idx],
      sub_territory = local$sub_territory[c_idx],
      .pc = pc,
      .pg = pg
    ))
    placed <- l_dt[,
      .(placed_crop = sum(.pc), placed_grass = sum(.pg)),
      by = by_cols
    ]
  } else {
    placed <- NULL
  }

  if (is.null(grass_cap)) {
    b_dt <- data.table::copy(crop_cap_dt)
    b_dt[, grass_cap_n := 0]
  } else {
    g_dt <- data.table::setDT(list(
      year = grass_cap$year,
      territory = grass_cap$territory,
      sub_territory = grass_cap$sub_territory,
      grass_cap_n = as.numeric(grass_cap$grass_n_cap)
    ))
    g_dt <- g_dt[,
      .(grass_cap_n = sum(grass_cap_n, na.rm = TRUE)),
      by = by_cols
    ]
    b_dt <- merge(crop_cap_dt, g_dt, by = by_cols, all = TRUE, sort = FALSE)
    b_dt[, `:=`(
      cap = data.table::fcoalesce(cap, 0),
      grass_cap_n = data.table::fcoalesce(grass_cap_n, 0)
    )]
  }

  if (!is.null(placed) && nrow(placed) > 0L) {
    b_dt[
      placed,
      `:=`(placed_crop = i.placed_crop, placed_grass = i.placed_grass),
      on = by_cols
    ]
    pc_v <- b_dt$placed_crop
    pg_v <- b_dt$placed_grass
    pc_v[is.na(pc_v)] <- 0
    pg_v[is.na(pg_v)] <- 0
    crop_room <- pmax.int(0, b_dt$cap - pc_v)
    grass_room <- pmax.int(0, b_dt$grass_cap_n - pg_v)
  } else {
    crop_room <- pmax.int(0, b_dt$cap)
    grass_room <- pmax.int(0, b_dt$grass_cap_n)
  }

  room_tbl <- tibble::new_tibble(
    list(
      year = b_dt$year,
      territory = b_dt$territory,
      sub_territory = b_dt$sub_territory,
      room_n = crop_room + grass_room,
      crop_room_n = crop_room,
      grass_room_n = grass_room
    ),
    nrow = nrow(b_dt)
  )
  list(room = room_tbl, crop_cap = crop_cap_dt)
}

.resolve_cell_area <- function(crops, alloc_opt, crop_cap_dt) {
  if (is.null(crops) || nrow(crops) == 0L) {
    return(tibble::new_tibble(
      list(
        year = integer(),
        territory = character(),
        sub_territory = character(),
        crop_wt = numeric()
      ),
      nrow = 0L
    ))
  }
  if (
    identical(alloc_opt$cap_method, "fixed_ceiling") &&
      rlang::has_name(crops, "crop_area_ha")
  ) {
    by_cols <- c("year", "territory", "sub_territory")
    norm_c <- .ma_norm_sub(crops)
    dt <- data.table::setDT(as.list(norm_c[c(by_cols, "crop_area_ha")]))
    agg <- dt[, .(crop_wt = sum(crop_area_ha)), by = by_cols]
    data.table::setDF(agg)
    attr(agg, ".internal.selfref") <- NULL
    return(tibble::new_tibble(agg, nrow = nrow(agg)))
  }
  tibble::new_tibble(
    list(
      year = crop_cap_dt$year,
      territory = crop_cap_dt$territory,
      sub_territory = crop_cap_dt$sub_territory,
      crop_wt = crop_cap_dt$cap
    ),
    nrow = nrow(crop_cap_dt)
  )
}

# Replace each source cell's retained surplus with the transport outcome:
# manure delivered to neighbours, plus the un-transportable remainder disposed
# locally per the caller's disposal method.
.fold_transport <- function(local, flows, by_type, alloc_methods, landing) {
  opt <- .allocate_options(alloc_methods)
  kept_idx <- which(is.na(local$land_use) | local$land_use != "Unallocated")
  kept <- local[kept_idx, , drop = FALSE]

  tr_idx <- which(!is.na(flows$kind) & flows$kind == "transported")
  transported <- .build_transported_landing(
    flows[tr_idx, , drop = FALSE],
    landing$room,
    landing$land_split,
    by_type$transported
  )

  res_idx <- which(!is.na(flows$kind) & flows$kind == "residual")
  res_flows <- flows[res_idx, , drop = FALSE]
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
  out <- data.table::rbindlist(
    list(kept, transported, residual),
    use.names = TRUE,
    fill = TRUE
  )
  data.table::setDF(out)
  attr(out, ".internal.selfref") <- NULL
  tibble::new_tibble(out, nrow = nrow(out))
}

.build_transported_landing <- function(tr_flows, room, land_split, by_type) {
  n_tr <- nrow(tr_flows)
  if (n_tr == 0L) {
    return(tibble::new_tibble(
      list(
        year = tr_flows$year[0L],
        territory = character(),
        sub_territory = character(),
        land_use = character(),
        crop = character(),
        source_stream = character(),
        applied_n = numeric(),
        applied_c = numeric(),
        applied_vs = numeric(),
        over_cap = logical(),
        manure_type = character()
      ),
      nrow = 0L
    ))
  }
  crop_sh <- .transport_crop_share_vec(tr_flows, room, land_split)
  grass_sh <- 1 - crop_sh
  c_pos <- which(crop_sh > 0)
  g_pos <- which(grass_sh > 0)
  nc <- length(c_pos)
  ng <- length(g_pos)
  n_tot <- nc + ng
  if (n_tot == 0L) {
    return(tibble::new_tibble(
      list(
        year = tr_flows$year[0L],
        territory = character(),
        sub_territory = character(),
        land_use = character(),
        crop = character(),
        source_stream = character(),
        applied_n = numeric(),
        applied_c = numeric(),
        applied_vs = numeric(),
        over_cap = logical(),
        manure_type = character()
      ),
      nrow = 0L
    ))
  }
  all_pos <- c(c_pos, g_pos)
  all_sh <- c(crop_sh[c_pos], grass_sh[g_pos])
  pooled <- tibble::new_tibble(
    list(
      year = tr_flows$year[all_pos],
      territory = tr_flows$territory[all_pos],
      sub_territory = tr_flows$sub_territory[all_pos],
      land_use = c(rep("Cropland", nc), rep("Grassland", ng)),
      crop = rep(NA_character_, n_tot),
      source_stream = rep("transported", n_tot),
      applied_n = tr_flows$applied_n[all_pos] * all_sh,
      applied_c = tr_flows$applied_c[all_pos] * all_sh,
      applied_vs = tr_flows$applied_vs[all_pos] * all_sh,
      over_cap = rep(FALSE, n_tot)
    ),
    nrow = n_tot
  )
  sh <- .compute_type_shares_dt(by_type, tr_flows$year[0L])
  .apply_type_split_dt(pooled, sh)
}

.transport_crop_share_vec <- function(transported, room, land_split) {
  n <- nrow(transported)
  if (identical(land_split, "cropland_only")) {
    return(rep(1, n))
  }
  by_cols <- c("year", "territory", "sub_territory")
  rm_dt <- data.table::setDT(as.list(
    room[c(by_cols, "crop_room_n", "grass_room_n")]
  ))
  tr_dt <- data.table::setDT(as.list(transported[by_cols]))
  matched <- rm_dt[tr_dt, on = by_cols]
  cr <- matched$crop_room_n
  gr <- matched$grass_room_n
  cr[is.na(cr)] <- 0
  gr[is.na(gr)] <- 0
  out <- rep(1, n)
  if (identical(land_split, "room_share")) {
    sr <- cr + gr
    pos <- sr > 0
    if (any(pos)) {
      out[pos] <- cr[pos] / sr[pos]
    }
    return(out)
  }
  an <- transported$applied_n
  pos <- !is.na(an) & an > 0
  if (any(pos)) {
    out[pos] <- pmin.int(an[pos], cr[pos]) / an[pos]
  }
  out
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
  r_dt <- data.table::setDT(as.list(
    res_flows[c(
      "year",
      "territory",
      "sub_territory",
      "applied_n",
      "applied_c",
      "applied_vs"
    )]
  ))
  pol_res <- r_dt[,
    .(
      pol_n = sum(applied_n),
      pol_c = sum(applied_c),
      pol_vs = sum(applied_vs)
    ),
    by = pol_keys
  ][pol_n > 1e-12 | pol_c > 1e-12 | pol_vs > 1e-12]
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
    tr_v <- cells$tot_room
    pn_v <- cells$pol_n
    a1_n <- numeric(nrow(cells))
    a1_sh <- numeric(nrow(cells))
    pos_r <- tr_v > 0
    pos_rn <- pos_r & pn_v > 1e-12
    pos_rz <- pos_r & !pos_rn
    if (any(pos_rn)) {
      a1_n[pos_rn] <- cells$rem_room[pos_rn] *
        pmin.int(1, pn_v[pos_rn] / tr_v[pos_rn])
      a1_sh[pos_rn] <- a1_n[pos_rn] / pn_v[pos_rn]
    }
    if (any(pos_rz)) {
      a1_sh[pos_rz] <- cells$rem_room[pos_rz] / tr_v[pos_rz]
      a1_n[pos_rz] <- pn_v[pos_rz] * a1_sh[pos_rz]
    }
    cells[, `:=`(
      add1_n = a1_n,
      add1_c = pol_c * a1_sh,
      add1_vs = pol_vs * a1_sh
    )]
    s1 <- cells[add1_n > 1e-12 | add1_c > 1e-12 | add1_vs > 1e-12]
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
    tw_v <- cells$tot_wt
    wt_sh_v <- numeric(nrow(cells))
    has_w <- tw_v > 0
    if (any(has_w)) {
      wt_sh_v[has_w] <- cells$crop_wt[has_w] / tw_v[has_w]
    }
    fb_r <- !has_w & tr_v > 0
    if (any(fb_r)) {
      wt_sh_v[fb_r] <- cells$rem_room[fb_r] / tr_v[fb_r]
    }
    cells[, wt_sh := wt_sh_v]
    s2 <- cells[
      (ov_n > 1e-12 |
        ov_c > 1e-12 * pmax(1, pol_c) |
        ov_vs > 1e-12 * pmax(1, pol_vs)) &
        wt_sh > 0
    ]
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
    data.table::setDF(unplaced)
    attr(unplaced, ".internal.selfref") <- NULL
    parts[[length(parts) + 1L]] <- .transport_landing(
      tibble::new_tibble(unplaced, nrow = nrow(unplaced)),
      "Cropland",
      TRUE,
      by_type
    )
  }
  if (length(parts) == 0L) {
    return(.transport_landing(res_flows[0L, ], "Cropland", FALSE, by_type))
  }
  if (length(parts) == 1L) {
    return(parts[[1L]])
  }
  out <- data.table::rbindlist(parts, use.names = TRUE)
  data.table::setDF(out)
  attr(out, ".internal.selfref") <- NULL
  tibble::new_tibble(out, nrow = nrow(out))
}

.polity_remaining_cells <- function(room, transported, cell_area) {
  cell_keys <- c("year", "territory", "sub_territory")
  rm_dt <- data.table::setDT(as.list(room[c(cell_keys, "crop_room_n")]))
  if (nrow(transported) > 0L) {
    c_idx <- which(
      !is.na(transported$land_use) & transported$land_use == "Cropland"
    )
    if (length(c_idx) > 0L) {
      tr_dt <- data.table::setDT(list(
        year = transported$year[c_idx],
        territory = transported$territory[c_idx],
        sub_territory = transported$sub_territory[c_idx],
        applied_n = transported$applied_n[c_idx]
      ))
      tr_sum <- tr_dt[, .(tr_n = sum(applied_n)), by = cell_keys]
      rm_dt[tr_sum, tr_n := i.tr_n, on = cell_keys]
      tr_v <- rm_dt$tr_n
      tr_v[is.na(tr_v)] <- 0
      rm_dt[, rem_room := pmax.int(0, crop_room_n - tr_v)]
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
  if (nrow(by_type) == 0L) {
    return(data.table::data.table(
      year = by_type$year[0L],
      territory = character(),
      manure_type = character(),
      share = numeric()
    ))
  }
  bt <- data.table::setDT(as.list(
    by_type[c(pol_keys, "manure_type", "applied_n")]
  ))
  agg <- bt[, .(type_n = sum(applied_n)), by = c(pol_keys, "manure_type")]
  agg[, pol_t := sum(type_n), by = pol_keys]
  pt <- agg$pol_t
  sh <- numeric(nrow(agg))
  pos <- pt > 0
  if (any(pos)) {
    sh[pos] <- agg$type_n[pos] / pt[pos]
  }
  agg[, share := sh]
  agg[pol_t > 0, c(pol_keys, "manure_type", "share"), with = FALSE]
}

.polity_split_landing <- function(dt, over_cap, pol_type) {
  pol_keys <- c("year", "territory")
  j <- pol_type[dt, on = pol_keys, allow.cartesian = TRUE]
  miss <- is.na(j$manure_type)
  if (any(miss)) {
    j[miss, `:=`(manure_type = "Excreta", share = 1)]
  }
  n_j <- nrow(j)
  sh <- j$share
  tibble::new_tibble(
    list(
      year = j$year,
      territory = j$territory,
      sub_territory = j$sub_territory,
      land_use = rep("Cropland", n_j),
      crop = rep(NA_character_, n_j),
      source_stream = rep("transported", n_j),
      applied_n = j$applied_n * sh,
      applied_c = j$applied_c * sh,
      applied_vs = j$applied_vs * sh,
      over_cap = rep(over_cap, n_j),
      manure_type = j$manure_type
    ),
    nrow = n_j
  )
}

.transport_landing <- function(flows, land_use, over_cap, by_type) {
  n <- nrow(flows)
  pooled <- tibble::new_tibble(
    list(
      year = flows$year,
      territory = flows$territory,
      sub_territory = flows$sub_territory,
      land_use = rep(land_use, n),
      crop = rep(NA_character_, n),
      source_stream = rep("transported", n),
      applied_n = flows$applied_n,
      applied_c = flows$applied_c,
      applied_vs = flows$applied_vs,
      over_cap = rep(over_cap, n)
    ),
    nrow = n
  )
  .apply_type_split(pooled, by_type)
}

# Split post-transport residual manure locally on each source cell across
# caller-supplied fate shares (cropland, grassland, forest_natural, disposal),
# keeping over_cap = TRUE and conserving N, C, VS, and manure_type mass without
# long-distance movement (whep#391).
.split_fates_landing <- function(res_flows, shares, by_type) {
  if (nrow(res_flows) == 0L || length(shares) == 0L) {
    return(.transport_landing(res_flows[0L, ], "Cropland", TRUE, by_type))
  }
  base <- .transport_landing(res_flows, "", TRUE, by_type)
  nb <- nrow(base)
  if (nb == 0L) {
    return(base)
  }
  lu_map <- .residual_fate_land_uses()
  fate_names <- names(shares)
  k <- length(fate_names)
  fate_lu <- unname(vapply(
    fate_names,
    function(nm) lu_map[[nm]],
    character(1L)
  ))
  fate_sh <- unname(as.numeric(shares))
  sh_rep <- rep(fate_sh, each = nb)
  n_tot <- nb * k
  tibble::new_tibble(
    list(
      year = rep(base$year, times = k),
      territory = rep(base$territory, times = k),
      sub_territory = rep(base$sub_territory, times = k),
      land_use = rep(fate_lu, each = nb),
      crop = rep(NA_character_, n_tot),
      source_stream = rep("transported", n_tot),
      applied_n = rep(base$applied_n, times = k) * sh_rep,
      applied_c = rep(base$applied_c, times = k) * sh_rep,
      applied_vs = rep(base$applied_vs, times = k) * sh_rep,
      over_cap = rep(TRUE, n_tot),
      manure_type = rep(base$manure_type, times = k)
    ),
    nrow = n_tot
  )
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
