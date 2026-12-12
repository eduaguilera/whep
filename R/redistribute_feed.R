#' Redistribute available feed supply among livestock demand.
#'
#' @description
#' Matches livestock feed demand to available feed items through a
#' hierarchical allocation that follows the remaining-share principle to
#' avoid exceeding availability. The redistribution path adapts to the
#' `fixed_demand` column in the demand table.
#'
#' @param feed_demand A tibble of feed demand with columns `year`,
#'   `territory`, `sub_territory`, `livestock_category`, `item_cbs_code`,
#'   `feed_group`, `feed_quality`, `demand_dm_t`, and a logical
#'   `fixed_demand`.
#' @param feed_avail A tibble of feed availability with columns `year`,
#'   `sub_territory`, `item_cbs_code`, `feed_group`, `feed_quality`,
#'   `avail_dm_t`, and `feed_scale`.
#' @param options A named list of allocation options. See
#'   `.redistribute_feed_options()` for the available entries and their
#'   defaults. Supply `grass_availability` (a tibble with `year`, `territory`
#'   or `area_code`, and `grass_avail_dm_t`) to bound the otherwise-unlimited
#'   pasture grass at that supply per polity-year. The grass deficit then
#'   cascades: pasture grass is capped at the ceiling, the deficit is
#'   redistributed to leftover non-grass availability in the polity (added as
#'   `7_grass_deficit_substitute` intake, limited by that leftover), and the
#'   residual stays as biologically-feasible underfeeding (`scaling_factor < 1`).
#'   Supply `maintenance_share` (a scalar fraction or a tibble with
#'   `livestock_category` and `maintenance_share`) to also diagnose polities
#'   pushed below maintenance; the over-stocked demand rows are attached to the
#'   result as the `grass_deficit_diagnosis` attribute. Set
#'   `distribute_surplus = FALSE` to suppress the surplus-distribution pass that
#'   pushes leftover CBS availability onto variable-demand livestock (correct for
#'   historical analyses where the CBS feed element is the realised consumption;
#'   keep `TRUE`, the default, for unconstrained scenario projections).
#'   Supply `feed_exclusions` (a tibble with `livestock_category` and
#'   `item_cbs_code`) to bar those items from those categories at every
#'   allocation level, including the substitute pool, the surplus pass, the
#'   grass-deficit substitute and the `max_intake_share` reroute. A barred item
#'   is offered first to the categories allowed to eat it, then the
#'   unrestricted items are shared among everyone. Demand that no allowed item
#'   can fill stays unmet (`scaling_factor < 1`) rather than being filled with
#'   a barred item. `feed_eligibility` names the rule the exclusions come from
#'   and is recorded in the `method_feed_eligibility` column (default
#'   `"custom"` when `feed_exclusions` is supplied, `"none"` otherwise).
#'
#' @return A tibble of realised intake per demand row, with a
#'   `method_feed_eligibility` column naming the eligibility rule applied. When
#'   `maintenance_share` is supplied alongside `grass_availability`, a
#'   `grass_deficit_diagnosis` attribute lists demand rows underfed below
#'   maintenance.
#'
#' @export
#'
#' @examples
#' # Two variable-demand categories in one territory competing for a single
#' # feed item. Availability (150) falls short of demand (200), so the
#' # remaining-share principle underfeeds both by the same factor rather than
#' # letting either exceed what is there.
#' feed_demand <- tibble::tribble(
#'   ~year, ~territory, ~sub_territory, ~livestock_category,
#'   ~item_cbs_code, ~feed_group, ~feed_quality, ~demand_dm_t, ~fixed_demand,
#'   2000L, "79", "79", "Cattle_milk",
#'   NA_integer_, NA_character_, "high_quality", 120, FALSE,
#'   2000L, "79", "79", "Pigs",
#'   NA_integer_, NA_character_, "high_quality", 80, FALSE
#' )
#'
#' feed_avail <- tibble::tribble(
#'   ~year, ~territory, ~sub_territory, ~item_cbs_code, ~feed_group,
#'   ~feed_quality, ~avail_dm_t, ~feed_scale,
#'   2000L, "79", "79", 2514L, "cereals", "high_quality", 150, "national"
#' )
#'
#' redistribute_feed(feed_demand, feed_avail)
redistribute_feed <- function(feed_demand, feed_avail, options = list()) {
  options <- .redistribute_feed_options(options)
  .validate_feed_inputs(feed_demand, feed_avail)
  options$feed_exclusions <- .prep_feed_exclusions(options$feed_exclusions)

  demand <- .prep_feed_demand(feed_demand)
  avail <- .prep_feed_avail(feed_avail)
  if (nrow(demand) == 0) {
    return(.empty_redistribute_result())
  }

  has_fixed <- any(demand$fixed_demand)
  has_variable <- any(!demand$fixed_demand)
  mode <- dplyr::case_when(
    has_fixed && has_variable ~ "mixed",
    has_fixed ~ "fixed",
    TRUE ~ "variable"
  )
  parts <- .eligibility_parts(avail, options$feed_exclusions)
  state <- .init_state(demand, avail)
  state <- .apply_zoot_fixed(state, demand, avail, options)
  state <- .run_allocation_levels(state, demand, avail, mode, options, parts)
  caps <- .resolve_max_intake_caps(options$max_intake_share)
  .assemble_result(state, demand, avail, mode, caps, options) |>
    .stamp_feed_eligibility(options)
}

.redistribute_feed_options <- function(options = list()) {
  defaults <- list(
    zoot_fixed_max_multiplier = 3,
    prioritize_monogastric = TRUE,
    territory_col = "territory",
    sub_territory_col = "sub_territory",
    monogastric = NULL,
    max_intake_share = NULL,
    grass_availability = NULL,
    maintenance_share = NULL,
    distribute_surplus = TRUE,
    feed_exclusions = NULL,
    feed_eligibility = NULL,
    verbose = FALSE
  )
  utils::modifyList(defaults, options)
}

.validate_feed_inputs <- function(feed_demand, feed_avail) {
  required_demand <- c(
    "year",
    "territory",
    "sub_territory",
    "livestock_category",
    "item_cbs_code",
    "feed_group",
    "feed_quality",
    "demand_dm_t",
    "fixed_demand"
  )
  required_avail <- c(
    "year",
    "sub_territory",
    "item_cbs_code",
    "feed_group",
    "feed_quality",
    "avail_dm_t",
    "feed_scale"
  )
  .check_required_cols(feed_demand, required_demand, "feed_demand")
  .check_required_cols(feed_avail, required_avail, "feed_avail")
  .check_fixed_demand(feed_demand)
  invisible(NULL)
}

# Column-presence gate shared with `R/crop_land_extension.R` and
# `R/arable_permanent_land.R`. It goes through the seam schema so every
# caller aborts with `whep_error_schema_violation`, the class the other
# pipeline seams raise, rather than a classless error (whep#181).
.check_required_cols <- function(data, required, name) {
  assert_table_schema(data, .seam_schema(data, required), arg = name)
  invisible(NULL)
}

.check_fixed_demand <- function(feed_demand) {
  fixed <- feed_demand[["fixed_demand"]]
  if (!is.logical(fixed)) {
    cli::cli_abort(
      "{.field fixed_demand} must be logical (TRUE/FALSE) for every row."
    )
  }
  if (any(is.na(fixed))) {
    cli::cli_abort("{.field fixed_demand} cannot contain NA values.")
  }
  invisible(NULL)
}

# ---- Preprocessing ----------------------------------------------------------

.prep_feed_demand <- function(feed_demand) {
  tibble::as_tibble(feed_demand) |>
    dplyr::mutate(
      territory = .blank_to_default(territory, "All_territories"),
      sub_territory = .blank_to_na(sub_territory),
      demand_id = dplyr::row_number(),
      requested_item = item_cbs_code,
      source_compartment = sub_territory,
      remaining = demand_dm_t
    )
}

.prep_feed_avail <- function(feed_avail) {
  avail <- tibble::as_tibble(feed_avail)
  if (!rlang::has_name(avail, "territory")) {
    avail <- dplyr::mutate(avail, territory = "All_territories")
  }
  avail |>
    dplyr::mutate(
      territory = .blank_to_default(territory, "All_territories"),
      feed_scale = .normalise_feed_scale(feed_scale, sub_territory),
      sub_territory = dplyr::if_else(
        feed_scale == "national",
        NA_character_,
        .blank_to_na(sub_territory)
      )
    ) |>
    dplyr::summarize(
      .by = c(
        year,
        territory,
        sub_territory,
        feed_scale,
        item_cbs_code,
        feed_group,
        feed_quality
      ),
      avail_dm_t = sum(avail_dm_t, na.rm = TRUE)
    ) |>
    dplyr::mutate(avail_id = dplyr::row_number())
}

.blank_to_default <- function(x, default) {
  x <- as.character(x)
  dplyr::if_else(is.na(x) | x == "" | x == "NA", default, x)
}

.blank_to_na <- function(x) {
  x <- as.character(x)
  dplyr::if_else(is.na(x) | x == "" | x == "NA", NA_character_, x)
}

.normalise_feed_scale <- function(feed_scale, sub_territory) {
  scale <- tolower(as.character(feed_scale))
  dplyr::case_when(
    scale %in% c("national", "nacional", "import") ~ "national",
    scale %in% c("provincial", "province", "local") ~ "provincial",
    is.na(sub_territory) ~ "national",
    TRUE ~ "provincial"
  )
}

# ---- State object -----------------------------------------------------------

.rf_dt_to_tibble <- function(dt) {
  data.table::setDF(dt)
  attr(dt, ".internal.selfref") <- NULL
  tibble::as_tibble(dt)
}

# Pure-integer grouped sum (avoids rowsum()'s integer -> character -> integer
# rownames conversion on multi-million-row allocations).
.rf_sum_by_id <- function(val, id) {
  dt <- data.table::setDT(list(.rf_id = id, .rf_v = as.numeric(val)))
  dt[, .(.rf_s = sum(.rf_v)), by = .rf_id]
}

.init_state <- function(demand, avail) {
  dt <- data.table::setDT(list(
    year = demand$year,
    territory = demand$territory,
    sub_territory = demand$sub_territory,
    livestock_category = demand$livestock_category,
    demand_dm_t = as.numeric(demand$demand_dm_t),
    .rf_is_cap = demand$feed_quality != "zoot_fixed"
  ))
  dt[,
    .rf_grp := .GRP,
    by = c("year", "territory", "sub_territory", "livestock_category")
  ]
  n_grp <- if (nrow(dt) > 0L) max(dt$.rf_grp) else 0L
  if (n_grp == 0L) {
    cap_rem <- numeric()
    cap_pos <- integer(nrow(demand))
  } else {
    agg <- dt[
      .rf_is_cap == TRUE,
      .(total_demand = sum(demand_dm_t, na.rm = TRUE)),
      by = .rf_grp
    ]
    grp_to_pos <- rep(NA_integer_, n_grp)
    if (nrow(agg) > 0L) {
      grp_to_pos[agg$.rf_grp] <- seq_len(nrow(agg))
    }
    cap_rem <- as.numeric(agg$total_demand)
    cap_pos <- grp_to_pos[dt$.rf_grp]
  }
  list(
    # Plain (unnamed) vectors indexed by demand_id / avail_id, which are
    # dplyr::row_number()s and so equal their array position. Integer indexing
    # then costs O(rows-in-call); a named-vector lookup would match() over all
    # names (O(n)) on every call, which is O(n^2) across a run of many years.
    demand_remaining = demand$remaining,
    avail_remaining = avail$avail_dm_t,
    cap_remaining = cap_rem,
    # demand_id -> position in cap_remaining (one cap bucket per demand row), so
    # cap lookups/updates also index by integer position rather than by key.
    cap_pos_by_demand = cap_pos,
    allocations = list()
  )
}

.add_alloc <- function(state, rows, respect_cap = TRUE) {
  rows <- .filter_positive_intake(rows)
  if (nrow(rows) == 0) {
    return(state)
  }
  if (respect_cap) {
    capped <- .apply_cap_ledger(
      state$cap_remaining,
      state$cap_pos_by_demand,
      rows
    )
    state$cap_remaining <- capped$cap_remaining
    rows <- capped$rows
    rows <- .filter_positive_intake(rows)
    if (nrow(rows) == 0) {
      return(state)
    }
  }
  alloc <- .rf_sum_by_id(rows$intake_dm_t, rows$demand_id)
  ids <- alloc$.rf_id
  state$demand_remaining[ids] <- pmax(
    0,
    state$demand_remaining[ids] - alloc$.rf_s
  )
  state$avail_remaining <- .decrement_avail(state$avail_remaining, rows)
  state$allocations[[length(state$allocations) + 1L]] <- rows
  state
}

.filter_positive_intake <- function(rows) {
  if (is.null(rows) || nrow(rows) == 0) {
    return(.empty_alloc())
  }
  keep <- !is.na(rows$intake_dm_t) & rows$intake_dm_t > 1e-9
  if (all(keep)) {
    return(rows)
  }
  rows[keep, , drop = FALSE]
}

.apply_cap_ledger <- function(cap_remaining, cap_pos_by_demand, rows) {
  zoot <- !is.na(rows$feed_quality) & rows$feed_quality == "zoot_fixed"
  has_zoot <- any(zoot)
  capped <- if (has_zoot) rows[!zoot, , drop = FALSE] else rows
  if (nrow(capped) == 0L) {
    return(list(cap_remaining = cap_remaining, rows = rows))
  }
  pos <- cap_pos_by_demand[capped$demand_id]
  need <- .rf_sum_by_id(capped$intake_dm_t, pos)
  u_pos <- need$.rf_id
  known <- !is.na(u_pos)
  if (any(known)) {
    known[known] <- !is.na(cap_remaining[u_pos[known]])
  }
  over_u <- logical(length(u_pos))
  if (any(known)) {
    over_u[known] <- need$.rf_s[known] > cap_remaining[u_pos[known]]
  }
  if (!any(over_u)) {
    # Fast path: every cap bucket fits within its remaining capacity, so no
    # row is clamped and row order does not affect any intake value.
    if (any(known)) {
      k_pos <- u_pos[known]
      cap_remaining[k_pos] <- pmax(0, cap_remaining[k_pos] - need$.rf_s[known])
    }
    return(list(cap_remaining = cap_remaining, rows = rows))
  }
  # Slow path: only sort and cumsum rows whose bucket actually exceeds cap.
  over_pos <- u_pos[over_u]
  is_over <- pos %in% over_pos
  ok_rows <- capped[!is_over, , drop = FALSE]
  over_rows <- capped[is_over, , drop = FALSE]
  over_rows <- .clamp_over_cap_rows(
    over_rows,
    pos[is_over],
    cap_remaining
  )
  # Update cap_remaining for under-cap buckets directly from `need`.
  ok_known <- known & !over_u
  if (any(ok_known)) {
    k_pos <- u_pos[ok_known]
    cap_remaining[k_pos] <- pmax(
      0,
      cap_remaining[k_pos] - need$.rf_s[ok_known]
    )
  }
  cap_remaining <- .update_cap_ledger(
    cap_remaining,
    cap_pos_by_demand,
    over_rows
  )
  parts <- list()
  if (has_zoot) {
    parts[[length(parts) + 1L]] <- rows[zoot, , drop = FALSE]
  }
  if (nrow(ok_rows) > 0L) {
    parts[[length(parts) + 1L]] <- ok_rows
  }
  if (nrow(over_rows) > 0L) {
    parts[[length(parts) + 1L]] <- over_rows
  }
  out_rows <- if (length(parts) == 0L) {
    .empty_alloc()
  } else if (length(parts) == 1L) {
    parts[[1L]]
  } else {
    .rf_dt_to_tibble(data.table::rbindlist(parts, use.names = TRUE))
  }
  list(cap_remaining = cap_remaining, rows = out_rows)
}

# Clamp only the rows belonging to over-cap buckets. Within each `pos` bucket
# (which uniquely identifies year x territory x sub_territory x livestock_category),
# sorting by (pos, rank, -intake_dm_t, demand_id, avail_tie) is pure integer/
# numeric and matches .order_cap_rows()'s within-bucket priority order exactly.
.clamp_over_cap_rows <- function(over_rows, pos, cap_remaining) {
  rank <- .feed_quality_rank(over_rows$feed_quality)
  avail_tie <- if ("avail_id" %in% names(over_rows)) {
    v <- as.numeric(over_rows$avail_id)
    v[is.na(v)] <- Inf
    v
  } else {
    rep(Inf, nrow(over_rows))
  }
  ord <- order(
    pos,
    rank,
    -over_rows$intake_dm_t,
    over_rows$demand_id,
    avail_tie
  )
  over_rows <- over_rows[ord, , drop = FALSE]
  pos <- pos[ord]
  dt <- data.table::setDT(list(.rf_pos = pos, .rf_in = over_rows$intake_dm_t))
  dt[, .rf_prev := cumsum(.rf_in) - .rf_in, by = .rf_pos]
  cap_left <- cap_remaining[pos]
  new_in <- pmax(0, pmin(over_rows$intake_dm_t, cap_left - dt$.rf_prev))
  over_rows$intake_dm_t <- new_in
  over_rows[new_in > 1e-9, , drop = FALSE]
}

.update_cap_ledger <- function(cap_remaining, cap_pos_by_demand, capped) {
  if (nrow(capped) == 0) {
    return(cap_remaining)
  }
  pos <- cap_pos_by_demand[capped$demand_id]
  alloc <- .rf_sum_by_id(capped$intake_dm_t, pos)
  ids <- alloc$.rf_id
  known <- !is.na(ids)
  if (any(known)) {
    k_ids <- ids[known]
    cap_remaining[k_ids] <- pmax(
      0,
      cap_remaining[k_ids] - alloc$.rf_s[known]
    )
  }
  cap_remaining
}

.decrement_avail <- function(avail_remaining, rows) {
  if (!"avail_id" %in% names(rows)) {
    return(avail_remaining)
  }
  keep <- !is.na(rows$avail_id)
  if (!any(keep)) {
    return(avail_remaining)
  }
  alloc <- .rf_sum_by_id(rows$intake_dm_t[keep], rows$avail_id[keep])
  ids <- alloc$.rf_id
  avail_remaining[ids] <- pmax(0, avail_remaining[ids] - alloc$.rf_s)
  avail_remaining
}

.feed_quality_rank <- function(feed_quality) {
  ranks <- c(
    lactation = 1,
    high_quality = 1,
    low_quality = 2,
    residues = 3,
    grass = 4
  )
  out <- unname(ranks[feed_quality])
  dplyr::coalesce(out, 999)
}

# ---- Zoot-fixed processing --------------------------------------------------

# Zoot-fixed items keep their requested intake (intake == demand) instead of
# being reallocated, but each row is capped at
# `zoot_fixed_max_multiplier * availability` to prevent extreme violations.
# When availability is zero or NA, no cap is applied. After allocation the
# zoot demand is fully consumed, so its `remaining` is zeroed in the state.
.apply_zoot_fixed <- function(state, demand, avail, options) {
  zoot <- demand[demand$feed_quality == "zoot_fixed", , drop = FALSE]
  if (nrow(zoot) == 0) {
    return(state)
  }
  zoot <- .zoot_match_avail(zoot, avail)
  rows <- .zoot_intake(zoot, options$zoot_fixed_max_multiplier)
  state <- .add_alloc(state, rows, respect_cap = FALSE)
  state$demand_remaining[zoot$demand_id] <- 0
  state
}

.zoot_match_avail <- function(zoot, avail) {
  prov <- avail[
    avail$feed_quality == "zoot_fixed" & avail$feed_scale == "provincial",
    c(
      "year",
      "territory",
      "sub_territory",
      "item_cbs_code",
      "avail_dm_t",
      "avail_id"
    ),
    drop = FALSE
  ]
  names(prov)[names(prov) %in% c("avail_dm_t", "avail_id")] <-
    c("avail_match", "avail_id")
  zoot |>
    dplyr::left_join(
      prov,
      by = c("year", "territory", "sub_territory", "item_cbs_code")
    )
}

.zoot_intake <- function(zoot, multiplier) {
  cap <- dplyr::if_else(
    is.na(zoot$avail_match) | zoot$avail_match <= 0,
    NA_real_,
    multiplier * zoot$avail_match
  )
  intake <- dplyr::if_else(
    is.na(cap) | zoot$demand_dm_t <= 0,
    zoot$demand_dm_t,
    pmin(zoot$demand_dm_t, cap)
  )
  tibble::tibble(
    demand_id = zoot$demand_id,
    year = zoot$year,
    territory = zoot$territory,
    sub_territory = zoot$sub_territory,
    livestock_category = zoot$livestock_category,
    item_cbs_code = zoot$item_cbs_code,
    feed_group = zoot$feed_group,
    feed_quality = zoot$feed_quality,
    intake_dm_t = intake,
    hierarchy_level = "1_item_exact",
    requested_item = zoot$requested_item,
    source_compartment = zoot$source_compartment,
    avail_id = zoot$avail_id
  )
}

# ---- Cartesian allocator (provincial, proportional share) -------------------

.allocate_cartesian <- function(state, demand, avail, group_cols, level) {
  ds <- .live_demand(state, demand)
  as_ <- .live_avail(state, avail)
  if (nrow(ds) == 0 || nrow(as_) == 0) {
    return(.empty_alloc())
  }
  demand_dt <- data.table::setDT(as.list(ds))
  avail_dt <- data.table::setDT(as.list(as_))
  matched_dt <- .cartesian_match_dt(demand_dt, avail_dt, group_cols)
  if (nrow(matched_dt) == 0L) {
    return(.empty_alloc())
  }
  res <- .cartesian_shares_dt(demand_dt, avail_dt, matched_dt, group_cols)
  .cartesian_assemble(res, group_cols, level)
}

.cartesian_match_dt <- function(demand_dt, avail_dt, group_cols) {
  demand_groups <- demand_dt[,
    .(demand_group = sum(remaining, na.rm = TRUE)),
    by = group_cols
  ]
  avail_groups <- avail_dt[,
    .(avail_group = sum(avail_remaining, na.rm = TRUE)),
    by = group_cols
  ]
  matched <- demand_groups[avail_groups, on = group_cols, nomatch = NULL]
  matched[demand_group > 1e-9 & avail_group > 1e-9]
}

.cartesian_shares_dt <- function(demand_dt, avail_dt, matched_dt, group_cols) {
  dw <- demand_dt[
    matched_dt,
    on = group_cols,
    allow.cartesian = TRUE,
    nomatch = NULL
  ]
  dw[, demand_share := remaining / demand_group]
  aw <- avail_dt[
    matched_dt,
    on = group_cols,
    allow.cartesian = TRUE,
    nomatch = NULL
  ]
  aw[, `:=`(
    avail_share = avail_remaining / avail_group,
    source_prov = sub_territory
  )]
  aw_small <- .rename_avail_side(aw, group_cols)
  if ("source_compartment" %in% names(dw)) {
    dw[, source_compartment := NULL]
  }
  res <- dw[aw_small, on = group_cols, allow.cartesian = TRUE, nomatch = NULL]
  res[,
    intake_dm_t := pmin(demand_group, avail_group) * demand_share * avail_share
  ]
  res[intake_dm_t > 1e-9]
}

.rename_avail_side <- function(aw, group_cols, share_col = "avail_share") {
  item_cols <- c("item_cbs_code", "feed_group", "feed_quality")
  for (nm in setdiff(item_cols, group_cols)) {
    data.table::setnames(aw, nm, paste0(nm, "_sub"))
  }
  extra <- intersect(paste0(item_cols, "_sub"), names(aw))
  keep <- unique(c(group_cols, "avail_id", extra, share_col, "source_prov"))
  aw[, keep, with = FALSE]
}

.cartesian_assemble <- function(res, group_cols, level) {
  if (nrow(res) == 0L) {
    return(.empty_alloc())
  }
  n_rows <- nrow(res)
  tibble::tibble(
    demand_id = res$demand_id,
    year = res$year,
    territory = res$territory,
    sub_territory = res$sub_territory,
    livestock_category = res$livestock_category,
    item_cbs_code = .pick_sub(res, "item_cbs_code"),
    feed_group = .pick_sub(res, "feed_group"),
    feed_quality = .pick_sub(res, "feed_quality"),
    intake_dm_t = res$intake_dm_t,
    hierarchy_level = rep(level, n_rows),
    requested_item = res$requested_item,
    source_compartment = res$source_prov,
    avail_id = res$avail_id
  )
}

.pick_sub <- function(res, col) {
  sub <- paste0(col, "_sub")
  if (sub %in% names(res)) {
    v <- res[[sub]]
    miss <- is.na(v)
    if (any(miss)) {
      v[miss] <- res[[col]][miss]
    }
    v
  } else {
    res[[col]]
  }
}

# ---- Grouped allocator (national scale) -------------------------------------

.allocate_grouped <- function(state, demand, avail, group_cols, level) {
  ds <- .live_demand(state, demand)
  as_ <- .live_avail(state, avail)
  if (nrow(ds) == 0 || nrow(as_) == 0) {
    return(.empty_alloc())
  }
  demand_dt <- data.table::setDT(as.list(ds))
  avail_dt <- data.table::setDT(as.list(as_))
  matched_dt <- .cartesian_match_dt(demand_dt, avail_dt, group_cols)
  if (nrow(matched_dt) == 0L) {
    return(.empty_alloc())
  }
  res <- .grouped_compute_dt(demand_dt, avail_dt, matched_dt, group_cols)
  .cartesian_assemble(res, group_cols, level)
}

.grouped_compute_dt <- function(demand_dt, avail_dt, matched_dt, group_cols) {
  dw <- demand_dt[
    matched_dt,
    on = group_cols,
    allow.cartesian = TRUE,
    nomatch = NULL
  ]
  dw[, intake_dm_t := remaining * pmin(1, avail_group / demand_group)]
  aw <- avail_dt[
    matched_dt,
    on = group_cols,
    allow.cartesian = TRUE,
    nomatch = NULL
  ]
  aw[, `:=`(share = avail_remaining / avail_group, source_prov = sub_territory)]
  aw_small <- .rename_avail_side(aw, group_cols, "share")
  if ("source_compartment" %in% names(dw)) {
    dw[, source_compartment := NULL]
  }
  res <- dw[aw_small, on = group_cols, allow.cartesian = TRUE, nomatch = NULL]
  res[, intake_dm_t := intake_dm_t * share]
  res[intake_dm_t > 1e-9]
}

# ---- Group splitting --------------------------------------------------------

# Allocation is independent per (year, territory). Splitting a table by that
# key once (O(n)) and indexing each group is what keeps the per-group loops
# linear; the previous `df[df$year == y & df$territory == t, ]` rescanned the
# whole multi-year table on every iteration (O(n^2) over a run of many years).
.split_by_group <- function(df) {
  split(df, paste(df$year, df$territory, sep = "\r"))
}

# ---- Live views (apply remaining from state) --------------------------------

.live_demand <- function(state, demand) {
  demand$remaining <- state$demand_remaining[demand$demand_id]
  demand[
    !is.na(demand$remaining) &
      demand$remaining > 1e-9 &
      demand$feed_quality != "zoot_fixed",
    ,
    drop = FALSE
  ]
}

.live_avail <- function(state, avail) {
  avail$avail_remaining <- state$avail_remaining[avail$avail_id]
  avail[
    !is.na(avail$avail_remaining) & avail$avail_remaining > 1e-9,
    ,
    drop = FALSE
  ]
}

.empty_alloc <- function() {
  tibble::tibble(
    demand_id = integer(),
    year = integer(),
    territory = character(),
    sub_territory = character(),
    livestock_category = character(),
    item_cbs_code = integer(),
    feed_group = character(),
    feed_quality = character(),
    intake_dm_t = numeric(),
    hierarchy_level = character(),
    requested_item = integer(),
    source_compartment = character(),
    avail_id = integer()
  )
}

# ---- Level driver -----------------------------------------------------------

.run_allocation_levels <- function(
  state,
  demand,
  avail,
  mode,
  options,
  parts = .eligibility_parts(avail, NULL)
) {
  state <- .run_primary_levels(state, demand, avail, parts)
  state <- .run_secondary_levels(state, demand, avail, mode, parts)
  if (mode %in% c("fixed", "mixed")) {
    state <- .allocate_grassland_sink(
      state,
      demand,
      only_fixed = mode == "mixed"
    )
  }
  if (mode %in% c("variable", "mixed") && isTRUE(options$distribute_surplus)) {
    state <- .by_eligibility(
      state,
      demand,
      avail,
      parts,
      .distribute_surplus,
      only_variable = mode == "mixed"
    )
  }
  state
}

.run_secondary_levels <- function(state, demand, avail, mode, parts) {
  pool_level <- if (mode == "variable") {
    "4_all_substitute"
  } else {
    "5_all_substitute"
  }
  if (mode %in% c("fixed", "mixed")) {
    state <- .by_eligibility(state, demand, avail, parts, .allocate_trade)
  }
  state <- .by_eligibility(
    state,
    demand,
    avail,
    parts,
    .allocate_priority_pool,
    pool_level,
    list(scope = "non_grass")
  )
  state <- .by_eligibility(
    state,
    demand,
    avail,
    parts,
    .allocate_priority_pool,
    pool_level,
    list(scope = "grass")
  )
  .by_eligibility(state, demand, avail, parts, .run_release_pass, pool_level)
}

.run_primary_levels <- function(state, demand, avail, parts) {
  levels <- c(
    item_cbs_code = "1_item_exact",
    feed_group = "2_feed_group_sub",
    feed_quality = "3_feed_quality_sub"
  )
  purrr::reduce2(
    names(levels),
    levels,
    function(st, key, level) {
      .by_eligibility(st, demand, avail, parts, .primary_pair, key, level)
    },
    .init = state
  )
}

.primary_pair <- function(state, demand, avail, key, level) {
  prov <- avail[avail$feed_scale == "provincial", , drop = FALSE]
  nat <- avail[avail$feed_scale == "national", , drop = FALSE]
  prov_cols <- c("year", "territory", "sub_territory", key)
  nat_cols <- c("year", "territory", key)
  alloc <- .allocate_cartesian(state, demand, prov, prov_cols, level)
  state <- .add_alloc(state, alloc)
  alloc <- .allocate_grouped(state, demand, nat, nat_cols, level)
  .add_alloc(state, alloc)
}

# ---- Level 4: inter-provincial trade ----------------------------------------

.allocate_trade <- function(state, demand, avail) {
  trade_avail <- .trade_avail(state, avail)
  ds <- .live_demand(state, demand)
  ds <- ds[!is.na(ds$sub_territory), , drop = FALSE]
  if (nrow(trade_avail) == 0 || nrow(ds) == 0) {
    return(state)
  }
  group_cols <- c("year", "territory", "item_cbs_code")
  alloc <- .allocate_cartesian(
    state,
    ds,
    trade_avail,
    group_cols,
    "4_inter_prov_trade"
  )
  alloc <- .finalise_trade_alloc(alloc, trade_avail)
  .add_alloc(state, alloc)
}

.trade_avail <- function(state, avail) {
  live <- .live_avail(state, avail)
  live <- live[
    live$feed_scale == "provincial" &
      live$feed_quality != "grass" &
      !is.na(live$sub_territory),
    ,
    drop = FALSE
  ]
  if (nrow(live) == 0) {
    return(live)
  }
  live$trade_origin <- live$sub_territory
  live$sub_territory <- NA_character_
  live
}

.finalise_trade_alloc <- function(alloc, trade_avail) {
  if (nrow(alloc) == 0) {
    return(alloc)
  }
  origin <- stats::setNames(trade_avail$trade_origin, trade_avail$avail_id)
  alloc$source_compartment <- unname(origin[as.character(alloc$avail_id)])
  alloc[
    !is.na(alloc$source_compartment) &
      (is.na(alloc$sub_territory) |
        alloc$source_compartment != alloc$sub_territory),
    ,
    drop = FALSE
  ]
}

# ---- Level 5: priority pool (order-preserving cumulative allocation) ---------

.allocate_priority_pool <- function(
  state,
  demand,
  avail,
  label,
  options = list()
) {
  opts <- utils::modifyList(
    list(scope = "all", allow_trade = FALSE),
    options
  )
  pool <- .pool_avail(state, avail, opts)
  if (nrow(pool) == 0L) {
    return(state)
  }
  live_demand <- .live_demand(state, demand)
  if (nrow(live_demand) == 0L) {
    return(state)
  }
  pool_groups <- .split_by_group(pool)
  demand_groups <- .split_by_group(live_demand)
  keys <- names(pool_groups)
  if (!opts$allow_trade) {
    prov_parts <- vector("list", length(keys))
    for (i in seq_along(keys)) {
      k <- keys[[i]]
      d_grp <- demand_groups[[k]]
      if (is.null(d_grp)) {
        next
      }
      sup <- pool_groups[[k]]
      prov <- sup[sup$feed_scale == "provincial", , drop = FALSE]
      if (nrow(prov) > 0L) {
        prov_parts[[i]] <- .pool_match_prov(d_grp, prov, label)
      }
    }
    prov_alloc <- .rf_bind_allocs(prov_parts)
    if (nrow(prov_alloc) > 0L) {
      state <- .add_alloc(state, prov_alloc, respect_cap = TRUE)
      live_demand <- .live_demand(state, live_demand)
      if (nrow(live_demand) == 0L) {
        return(state)
      }
      demand_groups <- .split_by_group(live_demand)
    }
  }
  nat_parts <- vector("list", length(keys))
  for (i in seq_along(keys)) {
    k <- keys[[i]]
    d_grp <- demand_groups[[k]]
    if (is.null(d_grp)) {
      next
    }
    sup <- pool_groups[[k]]
    nat <- if (opts$allow_trade) {
      sup
    } else {
      sup[sup$feed_scale == "national", , drop = FALSE]
    }
    if (nrow(nat) > 0L) {
      nat_parts[[i]] <- .pool_match_one(d_grp, nat, label, NA_character_)
    }
  }
  nat_alloc <- .rf_bind_allocs(nat_parts)
  if (nrow(nat_alloc) > 0L) {
    state <- .add_alloc(state, nat_alloc, respect_cap = TRUE)
  }
  state
}

.rf_bind_allocs <- function(parts) {
  non_empty <- Filter(function(x) !is.null(x) && nrow(x) > 0L, parts)
  if (length(non_empty) == 0L) {
    return(.empty_alloc())
  }
  if (length(non_empty) == 1L) {
    return(non_empty[[1L]])
  }
  .rf_dt_to_tibble(data.table::rbindlist(non_empty, use.names = TRUE))
}

.pool_match_prov <- function(ds, supply, label) {
  provs <- unique(supply$sub_territory)
  out <- vector("list", length(provs))
  for (j in seq_along(provs)) {
    p <- provs[[j]]
    d_sub <- ds[
      !is.na(ds$sub_territory) & ds$sub_territory == p,
      ,
      drop = FALSE
    ]
    if (nrow(d_sub) == 0L) {
      next
    }
    s_sub <- supply[supply$sub_territory == p, , drop = FALSE]
    out[[j]] <- .pool_match_one(d_sub, s_sub, label, p)
  }
  .rf_bind_allocs(out)
}

.pool_avail <- function(state, avail, opts) {
  live <- .live_avail(state, avail)
  live <- live[live$feed_quality != "zoot_fixed", , drop = FALSE]
  if (opts$allow_trade) {
    live <- live[live$feed_group != "grass", , drop = FALSE]
  }
  if (opts$scope == "non_grass") {
    live <- live[live$feed_quality != "grass", , drop = FALSE]
  } else if (opts$scope == "grass") {
    live <- live[live$feed_quality == "grass", , drop = FALSE]
  }
  live
}

# Order-preserving cumulative allocator. Availability is swept in priority
# order (feed_rank asc, then descending supply); demand is filled by priority
# buckets (rank 1 first). Interval overlap on the cumulative supply and
# cumulative demand-bucket axes assigns each availability slice to the bucket
# it covers; the per-bucket fill is then split across rows in proportion to
# remaining demand.
.pool_supply_axis <- function(supply) {
  rank <- .feed_quality_rank(supply$feed_quality)
  ord <- order(rank, -supply$avail_remaining)
  s <- supply[ord, , drop = FALSE]
  hi <- cumsum(s$avail_remaining)
  tibble::tibble(
    avail_id = s$avail_id,
    item_cbs_code = s$item_cbs_code,
    feed_group = s$feed_group,
    feed_quality = s$feed_quality,
    supply_lo = hi - s$avail_remaining,
    supply_hi = hi
  )
}

.pool_bucket_axis <- function(
  prov_demand,
  rank = .feed_quality_rank(prov_demand$feed_quality)
) {
  sums <- rowsum(prov_demand$remaining, rank, reorder = TRUE, na.rm = TRUE)
  prio <- as.numeric(rownames(sums))
  bt <- as.numeric(sums[, 1L])
  hi <- cumsum(bt)
  list(
    priority = prio,
    bucket_total = bt,
    bucket_lo = hi - bt,
    bucket_hi = hi
  )
}

.pool_match_one <- function(prov_demand, supply, label, source_prov) {
  if (nrow(prov_demand) == 0L || nrow(supply) == 0L) {
    return(.empty_alloc())
  }
  rank <- .feed_quality_rank(prov_demand$feed_quality)
  supply_dt <- .pool_supply_axis(supply)
  bucket <- .pool_bucket_axis(prov_demand, rank)
  total_supply <- sum(supply$avail_remaining, na.rm = TRUE)
  keep_b <- bucket$bucket_lo < total_supply - 1e-12
  if (!any(keep_b)) {
    return(.empty_alloc())
  }
  bucket$priority <- bucket$priority[keep_b]
  bucket$bucket_total <- bucket$bucket_total[keep_b]
  bucket$bucket_lo <- bucket$bucket_lo[keep_b]
  bucket$bucket_hi <- pmin(bucket$bucket_hi[keep_b], total_supply)
  contrib <- .pool_overlap(supply_dt, bucket)
  if (nrow(contrib) == 0L) {
    return(.empty_alloc())
  }
  .pool_expand_rows(contrib, prov_demand, rank, bucket, label, source_prov)
}

# Bucket count is at most 5 (the priority ranks), so a direct vectorised
# overlap check is orders of magnitude faster than data.table::foverlaps().
.pool_overlap <- function(supply_dt, bucket) {
  ns <- nrow(supply_dt)
  nb <- length(bucket$priority)
  s_idx <- rep.int(seq_len(ns), nb)
  b_idx <- rep(seq_len(nb), each = ns)
  contrib <- pmin(supply_dt$supply_hi[s_idx], bucket$bucket_hi[b_idx]) -
    pmax(supply_dt$supply_lo[s_idx], bucket$bucket_lo[b_idx])
  keep <- contrib > 1e-9
  if (!any(keep)) {
    return(tibble::tibble(
      priority = numeric(),
      avail_id = integer(),
      item_cbs_code = integer(),
      feed_group = character(),
      feed_quality = character(),
      contribution = numeric()
    ))
  }
  si <- s_idx[keep]
  bi <- b_idx[keep]
  tibble::tibble(
    priority = bucket$priority[bi],
    avail_id = supply_dt$avail_id[si],
    item_cbs_code = supply_dt$item_cbs_code[si],
    feed_group = supply_dt$feed_group[si],
    feed_quality = supply_dt$feed_quality[si],
    contribution = contrib[keep]
  )
}

.pool_expand_rows <- function(
  contrib,
  prov_demand,
  rank,
  bucket,
  label,
  source_prov
) {
  b_match <- match(rank, bucket$priority)
  keep_d <- !is.na(b_match)
  if (!any(keep_d)) {
    return(.empty_alloc())
  }
  d_idx <- which(keep_d)
  r_d <- rank[d_idx]
  rem_share <- prov_demand$remaining[d_idx] /
    bucket$bucket_total[b_match[d_idx]]
  u_prio <- unique(contrib$priority)
  d_by_p <- split(seq_along(d_idx), r_d)
  c_by_p <- split(seq_len(nrow(contrib)), contrib$priority)
  d_out <- vector("list", length(u_prio))
  c_out <- vector("list", length(u_prio))
  for (i in seq_along(u_prio)) {
    pk <- as.character(u_prio[[i]])
    di <- d_by_p[[pk]]
    ci <- c_by_p[[pk]]
    if (length(di) == 0L || length(ci) == 0L) {
      next
    }
    d_out[[i]] <- rep.int(di, length(ci))
    c_out[[i]] <- rep(ci, each = length(di))
  }
  di_all <- unlist(d_out, use.names = FALSE)
  ci_all <- unlist(c_out, use.names = FALSE)
  if (length(di_all) == 0L) {
    return(.empty_alloc())
  }
  intake <- contrib$contribution[ci_all] * rem_share[di_all]
  pos <- intake > 1e-9
  if (!any(pos)) {
    return(.empty_alloc())
  }
  di_pos <- d_idx[di_all[pos]]
  ci_pos <- ci_all[pos]
  n_rows <- length(di_pos)
  tibble::tibble(
    demand_id = prov_demand$demand_id[di_pos],
    year = prov_demand$year[di_pos],
    territory = prov_demand$territory[di_pos],
    sub_territory = prov_demand$sub_territory[di_pos],
    livestock_category = prov_demand$livestock_category[di_pos],
    item_cbs_code = contrib$item_cbs_code[ci_pos],
    feed_group = contrib$feed_group[ci_pos],
    feed_quality = contrib$feed_quality[ci_pos],
    intake_dm_t = intake[pos],
    hierarchy_level = rep(label, n_rows),
    requested_item = prov_demand$requested_item[di_pos],
    source_compartment = rep(source_prov, n_rows),
    avail_id = contrib$avail_id[ci_pos]
  )
}

# ---- Release pass: trade leftover non-grass supply across provinces ----------

.run_release_pass <- function(state, demand, avail, label) {
  ds <- .live_demand(state, demand)
  releasable <- .live_avail(state, avail)
  releasable <- releasable[
    releasable$feed_quality != "grass" &
      releasable$feed_quality != "zoot_fixed",
    ,
    drop = FALSE
  ]
  if (nrow(ds) == 0 || nrow(releasable) == 0) {
    return(state)
  }
  .allocate_priority_pool(
    state,
    demand,
    avail,
    label,
    list(scope = "all", allow_trade = TRUE)
  )
}

# ---- Surplus distribution (variable mode): intake may exceed demand ----------

.distribute_surplus <- function(state, demand, avail, only_variable = FALSE) {
  surplus <- .live_avail(state, avail)
  surplus <- surplus[surplus$feed_quality != "zoot_fixed", , drop = FALSE]
  if (nrow(surplus) == 0) {
    return(state)
  }
  surplus_groups <- .split_by_group(surplus)
  demand_groups <- .split_by_group(demand)
  for (key in names(surplus_groups)) {
    state <- .surplus_group(
      state,
      demand_groups[[key]],
      surplus_groups[[key]],
      only_variable
    )
  }
  state
}

# `demand_grp`/`items` are this group's pre-split demand and surplus slices.
.surplus_group <- function(state, demand_grp, items, only_variable) {
  if (is.null(demand_grp) || nrow(items) == 0) {
    return(state)
  }
  ds <- demand_grp[
    demand_grp$demand_dm_t > 0 & demand_grp$feed_quality != "zoot_fixed",
    ,
    drop = FALSE
  ]
  if (only_variable) {
    ds <- ds[!ds$fixed_demand, , drop = FALSE]
  }
  if (nrow(ds) == 0) {
    return(state)
  }
  alloc <- purrr::map(
    seq_len(nrow(items)),
    function(i) .surplus_one_item(items[i, , drop = FALSE], ds)
  ) |>
    dplyr::bind_rows()
  .add_alloc(state, .filter_positive_intake(alloc), respect_cap = FALSE)
}

.surplus_one_item <- function(item, ds) {
  eligible <- if (item$feed_scale == "provincial") {
    ds[
      !is.na(ds$sub_territory) & ds$sub_territory == item$sub_territory,
      ,
      drop = FALSE
    ]
  } else {
    ds
  }
  total_weight <- sum(eligible$demand_dm_t, na.rm = TRUE)
  if (nrow(eligible) == 0 || total_weight <= 1e-9) {
    return(.empty_alloc())
  }
  tibble::tibble(
    demand_id = eligible$demand_id,
    year = eligible$year,
    territory = eligible$territory,
    sub_territory = eligible$sub_territory,
    livestock_category = eligible$livestock_category,
    item_cbs_code = item$item_cbs_code,
    feed_group = item$feed_group,
    feed_quality = item$feed_quality,
    intake_dm_t = item$avail_remaining * eligible$demand_dm_t / total_weight,
    hierarchy_level = "5_surplus_distribution",
    requested_item = eligible$requested_item,
    source_compartment = item$sub_territory,
    avail_id = item$avail_id
  )
}

.allocate_grassland_sink <- function(state, demand, only_fixed = FALSE) {
  demand$remaining <- state$demand_remaining[demand$demand_id]
  target <- demand[
    !is.na(demand$remaining) &
      demand$remaining > 1e-9 &
      demand$feed_quality != "zoot_fixed",
    ,
    drop = FALSE
  ]
  if (only_fixed) {
    target <- target[target$fixed_demand, , drop = FALSE]
  }
  if (nrow(target) == 0) {
    return(state)
  }
  rows <- tibble::tibble(
    demand_id = target$demand_id,
    year = target$year,
    territory = target$territory,
    sub_territory = target$sub_territory,
    livestock_category = target$livestock_category,
    item_cbs_code = NA_integer_,
    feed_group = "grass",
    feed_quality = "grass",
    intake_dm_t = target$remaining,
    hierarchy_level = "6_grassland_unlimited",
    requested_item = target$requested_item,
    source_compartment = target$sub_territory,
    avail_id = NA_integer_
  )
  .add_alloc(state, rows)
}

# ---- Assembly ---------------------------------------------------------------

.assemble_result <- function(state, demand, avail, mode, caps, options) {
  if (length(state$allocations) == 0) {
    return(.empty_redistribute_result())
  }
  grass_availability <- options$grass_availability
  maintenance_share <- options$maintenance_share
  exclusions <- options$feed_exclusions
  result <- .rf_dt_to_tibble(
    data.table::rbindlist(state$allocations, use.names = TRUE, fill = TRUE)
  )
  result <- .add_zero_rows(result, demand)
  result <- .reroute_excess_to_grass(result, avail, mode)
  live_avail <- avail
  live_avail$avail_remaining <- state$avail_remaining[avail$avail_id]
  if (!is.null(grass_availability)) {
    result <- .grass_deficit_cascade(
      result,
      grass_availability,
      live_avail,
      exclusions
    )
  }
  result <- .apply_max_intake_caps(result, live_avail, caps, exclusions)
  result$demand_dm_t <- demand$demand_dm_t[result$demand_id]
  result$fixed_demand <- demand$fixed_demand[result$demand_id]
  result$scaling_factor <- .compute_scaling(result, demand)
  diagnosis <- NULL
  if (!is.null(grass_availability) && !is.null(maintenance_share)) {
    diagnosis <- .grass_deficit_diagnosis(result, demand, maintenance_share)
  }
  out_cols <- c(
    "year",
    "territory",
    "sub_territory",
    "livestock_category",
    "item_cbs_code",
    "feed_group",
    "feed_quality",
    "demand_dm_t",
    "intake_dm_t",
    "scaling_factor",
    "hierarchy_level",
    "requested_item",
    "source_compartment",
    "fixed_demand"
  )
  dt <- data.table::setDT(as.list(result[out_cols]))
  data.table::setorderv(
    dt,
    c(
      "year",
      "territory",
      "sub_territory",
      "livestock_category",
      "requested_item",
      "hierarchy_level",
      "item_cbs_code",
      "source_compartment"
    ),
    na.last = TRUE
  )
  out <- .rf_dt_to_tibble(dt)
  if (!is.null(diagnosis)) {
    attr(out, "grass_deficit_diagnosis") <- diagnosis
  }
  out
}

.add_zero_rows <- function(result, demand) {
  missing_ids <- setdiff(demand$demand_id, result$demand_id)
  if (length(missing_ids) == 0) {
    return(result)
  }
  zero <- demand[demand$demand_id %in% missing_ids, , drop = FALSE] |>
    dplyr::transmute(
      demand_id,
      year,
      territory,
      sub_territory,
      livestock_category,
      item_cbs_code,
      feed_group,
      feed_quality,
      intake_dm_t = 0,
      hierarchy_level = "1_item_exact",
      requested_item,
      source_compartment
    )
  dplyr::bind_rows(result, zero)
}

# ---- Reroute grass intake exceeding availability to the unlimited sink ------

# In fixed/mixed modes the primary levels can over-allocate a finite grass
# item (the priority pool fills demand buckets and may exceed an item's
# availability). Any grass-item intake above its availability is moved to the
# unlimited grassland sink (item_cbs_code = NA), preserving conservation.
.reroute_excess_to_grass <- function(result, avail, mode) {
  if (mode == "variable") {
    return(result)
  }
  limits <- .grass_avail_limits(avail)
  if (nrow(limits) == 0) {
    return(result)
  }
  viol <- .grass_violations(result, limits)
  if (nrow(viol) == 0) {
    return(result)
  }
  .split_grass_excess(result, viol)
}

.grass_avail_limits <- function(avail) {
  grass <- avail[
    avail$feed_quality == "grass" & !is.na(avail$item_cbs_code),
    ,
    drop = FALSE
  ]
  if (nrow(grass) == 0) {
    return(grass[, c("year", "territory", "item_cbs_code"), drop = FALSE])
  }
  grass |>
    dplyr::summarise(
      avail_limit = sum(avail_dm_t, na.rm = TRUE),
      .by = c(year, territory, item_cbs_code)
    )
}

.grass_violations <- function(result, limits) {
  intake <- result[
    result$feed_quality == "grass" & !is.na(result$item_cbs_code),
    ,
    drop = FALSE
  ] |>
    dplyr::summarise(
      total_intake = sum(intake_dm_t, na.rm = TRUE),
      .by = c(year, territory, item_cbs_code)
    )
  intake |>
    dplyr::left_join(limits, by = c("year", "territory", "item_cbs_code")) |>
    dplyr::mutate(
      avail_limit = dplyr::coalesce(avail_limit, 0),
      excess = total_intake - avail_limit
    ) |>
    dplyr::filter(excess > 1e-6)
}

.split_grass_excess <- function(result, viol) {
  result$row_id <- seq_len(nrow(result))
  grass_rows <- result[
    result$feed_quality == "grass" & !is.na(result$item_cbs_code),
    ,
    drop = FALSE
  ] |>
    dplyr::inner_join(
      viol[, c("year", "territory", "item_cbs_code", "total_intake", "excess")],
      by = c("year", "territory", "item_cbs_code")
    ) |>
    dplyr::mutate(
      reduction = pmax(
        0,
        pmin(
          intake_dm_t,
          intake_dm_t / total_intake * pmin(excess, total_intake)
        )
      )
    )
  result$intake_dm_t[grass_rows$row_id] <-
    pmax(0, result$intake_dm_t[grass_rows$row_id] - grass_rows$reduction)
  additions <- .grass_sink_rows(
    result[grass_rows$row_id, ],
    grass_rows$reduction
  )
  result$row_id <- NULL
  dplyr::bind_rows(result, additions)
}

.grass_sink_rows <- function(rows, reduction) {
  rows$intake_dm_t <- reduction
  rows$item_cbs_code <- NA_integer_
  rows$feed_group <- "grass"
  rows$feed_quality <- "grass"
  rows$hierarchy_level <- "6_grassland_unlimited"
  rows$source_compartment <- rows$sub_territory
  rows$row_id <- NULL
  if ("avail_id" %in% names(rows)) {
    rows$avail_id <- NA_integer_
  }
  rows[rows$intake_dm_t > 1e-9, , drop = FALSE]
}

# ---- Bounded grass deficit cascade -----------------------------------------

# With options$grass_availability supplied, the otherwise-unlimited pasture
# grass (item_cbs_code = NA, "6_grassland_unlimited") is bounded by the LPJmL
# grass supply per (territory, year). The grass deficit then cascades:
#   1. cap pasture grass at the ceiling (excess removed pro-rata),
#   2. redistribute the deficit to leftover non-grass availability in the same
#      polity (limited by it), added as substitution intake,
#   3. the residual is biologically-feasible underfeeding (intake < demand, so
#      scaling_factor < 1).
# A separate maintenance diagnosis (.grass_deficit_diagnosis) flags polities
# pushed below maintenance.
.grass_deficit_cascade <- function(
  result,
  grass_availability,
  live_avail,
  exclusions = NULL
) {
  capped <- .cap_grass_to_availability(
    result,
    grass_availability,
    return_deficit = TRUE
  )
  result <- capped$result
  deficit <- capped$deficit
  if (is.null(deficit) || nrow(deficit) == 0) {
    return(result)
  }
  .redistribute_grass_deficit(result, deficit, live_avail, exclusions)
}

# Cap the pasture grass at the polity ceiling, removing the excess pro-rata.
# With return_deficit = TRUE, also return the per-grazer reduction (the grass
# deficit) used by the redistribution step.
.cap_grass_to_availability <- function(
  result,
  grass_availability,
  return_deficit = FALSE
) {
  is_pasture <- result$feed_quality == "grass" & is.na(result$item_cbs_code)
  if (!any(is_pasture)) {
    return(.cap_return(result, NULL, return_deficit))
  }
  keys <- .grass_cap_keys(grass_availability)
  p_idx <- which(is_pasture)
  p_dt <- data.table::setDT(as.list(result[p_idx, , drop = FALSE]))
  p_dt[, .rf_rid := p_idx]
  tot_dt <- p_dt[, .(total = sum(intake_dm_t, na.rm = TRUE)), by = keys]
  ga_dt <- data.table::setDT(as.list(.grass_avail_keyed(
    grass_availability,
    keys
  )))
  tot_dt <- tot_dt[ga_dt, on = keys, nomatch = NULL]
  tot_dt[, excess := pmax(0, total - grass_avail_dm_t)]
  tot_dt <- tot_dt[excess > 1e-6]
  if (nrow(tot_dt) == 0L) {
    return(.cap_return(result, NULL, return_deficit))
  }
  cut_dt <- p_dt[
    tot_dt[, c(keys, "total", "excess"), with = FALSE],
    on = keys,
    nomatch = NULL
  ]
  cut_dt[, reduction := intake_dm_t / total * excess]
  result$intake_dm_t[cut_dt$.rf_rid] <- pmax(
    0,
    result$intake_dm_t[cut_dt$.rf_rid] - cut_dt$reduction
  )
  deficit <- NULL
  if (return_deficit) {
    deficit <- .rf_dt_to_tibble(cut_dt[,
      .(
        demand_id,
        year,
        territory,
        sub_territory,
        livestock_category,
        reduction
      )
    ])
  }
  .cap_return(result, deficit, return_deficit)
}

.cap_return <- function(result, deficit, return_deficit) {
  if (return_deficit) {
    list(result = result, deficit = deficit)
  } else {
    result
  }
}

# Redistribute the grass deficit to leftover non-grass availability in the same
# polity (year, territory), pro-rata across the deficit grazers and capped at
# that leftover. The filled portion is added as substitution intake; the rest
# stays as underfeeding. A category barred from some items (`exclusions`) only
# counts the leftover it may eat, so the fill never exceeds the total leftover.
.redistribute_grass_deficit <- function(
  result,
  deficit,
  live_avail,
  exclusions = NULL
) {
  leftover <- .leftover_nongrass(live_avail)
  if (nrow(leftover) == 0) {
    return(result)
  }
  fill <- deficit |>
    dplyr::left_join(leftover, by = c("year", "territory")) |>
    .net_barred_leftover(live_avail, exclusions) |>
    dplyr::mutate(leftover = dplyr::coalesce(leftover, 0)) |>
    dplyr::mutate(
      terr_deficit = sum(reduction, na.rm = TRUE),
      .by = c(year, territory)
    ) |>
    dplyr::mutate(
      substitute = dplyr::if_else(
        terr_deficit > 0,
        reduction / terr_deficit * pmin(leftover, terr_deficit),
        0
      )
    ) |>
    dplyr::filter(substitute > 1e-9)
  if (nrow(fill) == 0) {
    return(result)
  }
  dplyr::bind_rows(result, .grass_substitute_rows(fill))
}

# Leftover (unallocated) non-grass availability per polity (year, territory).
# The prepared availability already carries `territory`, so it is grouped
# directly (no sub_territory -> territory remapping needed).
.leftover_nongrass <- function(live_avail) {
  empty <- tibble::tibble(
    year = integer(),
    territory = character(),
    leftover = numeric()
  )
  if (is.null(live_avail) || nrow(live_avail) == 0) {
    return(empty)
  }
  live_avail |>
    dplyr::filter(feed_quality != "grass", avail_remaining > 1e-9) |>
    dplyr::summarise(
      leftover = sum(avail_remaining, na.rm = TRUE),
      .by = c(year, territory)
    )
}

# Build the substitution intake rows that fill part of the grass deficit.
.grass_substitute_rows <- function(fill) {
  tibble::tibble(
    demand_id = fill$demand_id,
    year = fill$year,
    territory = fill$territory,
    sub_territory = fill$sub_territory,
    livestock_category = fill$livestock_category,
    item_cbs_code = NA_integer_,
    feed_group = "substitute",
    feed_quality = "substitute",
    intake_dm_t = fill$substitute,
    hierarchy_level = "7_grass_deficit_substitute",
    requested_item = NA_integer_,
    source_compartment = fill$sub_territory,
    avail_id = NA_integer_
  )
}

# Diagnose polities pushed below maintenance: total intake < demand x
# maintenance_share. `maintenance_share` is a scalar fraction or a tibble
# (livestock_category, maintenance_share). Returns the over-stocked demand rows.
.grass_deficit_diagnosis <- function(result, demand, maintenance_share) {
  share <- .maintenance_share_lookup(demand, maintenance_share)
  result |>
    dplyr::summarise(
      intake_dm_t = sum(intake_dm_t, na.rm = TRUE),
      .by = demand_id
    ) |>
    dplyr::inner_join(share, by = "demand_id") |>
    dplyr::mutate(maintenance_dm_t = demand_dm_t * maintenance_share) |>
    dplyr::filter(intake_dm_t < maintenance_dm_t - 1e-9) |>
    dplyr::select(
      demand_id,
      livestock_category,
      demand_dm_t,
      maintenance_dm_t,
      intake_dm_t
    )
}

# Per-demand maintenance share (scalar broadcast or per-category join).
.maintenance_share_lookup <- function(demand, maintenance_share) {
  base <- tibble::tibble(
    demand_id = demand$demand_id,
    livestock_category = demand$livestock_category,
    demand_dm_t = demand$demand_dm_t
  )
  if (is.numeric(maintenance_share) && length(maintenance_share) == 1L) {
    base$maintenance_share <- maintenance_share
    return(base)
  }
  ms <- tibble::as_tibble(maintenance_share)
  base |>
    dplyr::left_join(ms, by = "livestock_category") |>
    dplyr::mutate(maintenance_share = dplyr::coalesce(maintenance_share, 0))
}

# Grass binds per cell when supplied per sub_territory (local grain), else
# per polity (national grain). The cap key follows the grain of the supplied
# grass availability. When a sub_territory is present the polity is kept in the
# key too (year, territory, sub_territory) so a 0.5-degree border cell shared by
# two polities is not conflated against a single ceiling; if no polity column is
# supplied it falls back to (year, sub_territory).
.grass_cap_keys <- function(grass_availability) {
  ga <- tibble::as_tibble(grass_availability)
  has_sub <- rlang::has_name(ga, "sub_territory") &&
    !all(is.na(ga$sub_territory))
  if (!has_sub) {
    return(c("year", "territory"))
  }
  has_terr <- rlang::has_name(ga, "territory") ||
    rlang::has_name(ga, "area_code")
  if (has_terr) {
    c("year", "territory", "sub_territory")
  } else {
    c("year", "sub_territory")
  }
}

# Normalise supplied grass availability to (keys, grass_avail_dm_t), where keys
# is the cap grain from `.grass_cap_keys` (per territory or per sub_territory).
.grass_avail_keyed <- function(grass_availability, keys) {
  ga <- tibble::as_tibble(grass_availability)
  if ("area_code" %in% names(ga) && !("territory" %in% names(ga))) {
    ga$territory <- ga$area_code
  }
  if ("territory" %in% names(ga)) {
    ga$territory <- as.character(ga$territory)
  }
  if ("sub_territory" %in% names(ga)) {
    ga$sub_territory <- as.character(ga$sub_territory)
  }
  dplyr::summarise(
    ga,
    grass_avail_dm_t = sum(grass_avail_dm_t, na.rm = TRUE),
    .by = dplyr::all_of(keys)
  )
}

# ---- Max-intake caps (per item_cbs_code and per feed_quality) ---------------

.resolve_max_intake_caps <- function(max_intake_share) {
  if (is.null(max_intake_share)) {
    return(.empty_caps())
  }
  caps <- tibble::as_tibble(max_intake_share)
  if (nrow(caps) == 0) {
    return(.empty_caps())
  }
  caps |>
    dplyr::transmute(
      livestock_category = as.character(livestock_category),
      var = as.character(var),
      var_value = as.character(var_value),
      max_intake_share = pmin(pmax(max_intake_share, 0), 1)
    ) |>
    dplyr::filter(is.finite(max_intake_share)) |>
    dplyr::summarise(
      max_intake_share = max(max_intake_share, na.rm = TRUE),
      .by = c(livestock_category, var, var_value)
    )
}

.empty_caps <- function() {
  tibble::tibble(
    livestock_category = character(),
    var = character(),
    var_value = character(),
    max_intake_share = numeric()
  )
}

# Reduce any (livestock_category, item or feed_quality) intake that exceeds
# its allowed share of the livestock's diet, then reroute the freed DM to the
# unlimited grassland sink so conservation per demand row is preserved. The
# strict-share limit keeps the post-reduction share at or below the cap.
.apply_max_intake_caps <- function(
  result,
  live_avail,
  caps,
  exclusions = NULL
) {
  if (nrow(caps) == 0) {
    return(result)
  }
  r_dt <- data.table::setDT(as.list(result))
  by_lc <- c("year", "territory", "sub_territory", "livestock_category")
  totals_dt <- r_dt[, .(total_dm = sum(intake_dm_t, na.rm = TRUE)), by = by_lc]
  item_viol <- .item_cap_violations(r_dt, caps, totals_dt)
  qual_viol <- .quality_cap_violations(r_dt, caps, totals_dt)
  if (nrow(item_viol) == 0 && nrow(qual_viol) == 0) {
    return(result)
  }
  result <- .reduce_item_caps(result, item_viol)
  result <- .reduce_quality_caps(result, qual_viol)
  freed <- .freed_excess(item_viol, qual_viol)
  result <- .reroute_freed_excess(
    result,
    freed,
    live_avail,
    caps,
    exclusions
  )
  result[result$intake_dm_t > 1e-9, , drop = FALSE]
}

# Freed DM goes to the unlimited grassland sink unless grass itself is capped
# for the livestock; in that case it draws from remaining non-grass
# availability (priority order) and any leftover is dropped (the strict cap
# wins over conservation, matching the afsetools Phase-3 behaviour).
.reroute_freed_excess <- function(
  result,
  freed,
  live_avail,
  caps,
  exclusions = NULL
) {
  if (nrow(freed) == 0) {
    return(result)
  }
  grass_capped_lc <- caps$livestock_category[
    caps$var == "feed_quality" & caps$var_value == "grass"
  ]
  to_grass <- freed[
    !freed$livestock_category %in% grass_capped_lc,
    ,
    drop = FALSE
  ]
  to_other <- freed[
    freed$livestock_category %in% grass_capped_lc,
    ,
    drop = FALSE
  ]
  result <- dplyr::bind_rows(result, .cap_grass_rows(result, to_grass))
  dplyr::bind_rows(
    result,
    .cap_nongrass_rows(result, to_other, live_avail, exclusions)
  )
}

.strict_limit <- function(other_dm, max_share) {
  dplyr::if_else(
    max_share >= 1 - 1e-9,
    Inf,
    other_dm * max_share / pmax(1 - max_share, 1e-9)
  )
}

.item_cap_violations <- function(r_dt, caps, totals_dt) {
  item_caps <- caps[caps$var == "item_cbs_code", , drop = FALSE]
  if (nrow(item_caps) == 0L) {
    return(.empty_viol("item_cbs_code"))
  }
  item_caps$item_cbs_code <- suppressWarnings(as.integer(item_caps$var_value))
  sub_dt <- r_dt[
    livestock_category %in%
      item_caps$livestock_category &
      item_cbs_code %in% item_caps$item_cbs_code
  ]
  if (nrow(sub_dt) == 0L) {
    return(.empty_viol("item_cbs_code"))
  }
  by_k <- c(
    "year",
    "territory",
    "sub_territory",
    "livestock_category",
    "item_cbs_code"
  )
  grp <- sub_dt[, .(group_dm = sum(intake_dm_t, na.rm = TRUE)), by = by_k]
  cap_dt <- data.table::setDT(as.list(
    item_caps[, c("livestock_category", "item_cbs_code", "max_intake_share")]
  ))
  joined <- grp[
    cap_dt,
    on = c("livestock_category", "item_cbs_code"),
    nomatch = NULL
  ]
  .finalise_violation(joined, totals_dt)
}

.quality_cap_violations <- function(r_dt, caps, totals_dt) {
  qual_caps <- caps[caps$var == "feed_quality", , drop = FALSE]
  if (nrow(qual_caps) == 0L) {
    return(.empty_viol("feed_quality"))
  }
  qual_caps$feed_quality <- qual_caps$var_value
  sub_dt <- r_dt[
    livestock_category %in%
      qual_caps$livestock_category &
      feed_quality %in% qual_caps$feed_quality
  ]
  if (nrow(sub_dt) == 0L) {
    return(.empty_viol("feed_quality"))
  }
  by_k <- c(
    "year",
    "territory",
    "sub_territory",
    "livestock_category",
    "feed_quality"
  )
  grp <- sub_dt[, .(group_dm = sum(intake_dm_t, na.rm = TRUE)), by = by_k]
  cap_dt <- data.table::setDT(as.list(
    qual_caps[, c("livestock_category", "feed_quality", "max_intake_share")]
  ))
  joined <- grp[
    cap_dt,
    on = c("livestock_category", "feed_quality"),
    nomatch = NULL
  ]
  .finalise_violation(joined, totals_dt)
}

.finalise_violation <- function(grouped_dt, totals_dt) {
  if (nrow(grouped_dt) == 0L) {
    return(.rf_dt_to_tibble(grouped_dt))
  }
  by_lc <- c("year", "territory", "sub_territory", "livestock_category")
  out <- totals_dt[grouped_dt, on = by_lc]
  out[is.na(total_dm), total_dm := 0]
  out[, `:=`(
    other_dm = total_dm - group_dm,
    limit_dm = .strict_limit(total_dm - group_dm, max_intake_share)
  )]
  out[, excess := group_dm - limit_dm]
  .rf_dt_to_tibble(out[is.finite(excess) & excess > 1e-6])
}

.empty_viol <- function(key) {
  base <- tibble::tibble(
    year = integer(),
    territory = character(),
    sub_territory = character(),
    livestock_category = character(),
    group_dm = numeric(),
    max_intake_share = numeric(),
    total_dm = numeric(),
    other_dm = numeric(),
    limit_dm = numeric(),
    excess = numeric()
  )
  base[[key]] <- if (key == "item_cbs_code") integer() else character()
  base
}

.reduce_item_caps <- function(result, viol) {
  if (nrow(viol) == 0) {
    return(result)
  }
  .reduce_by_key(
    result,
    viol,
    c(
      "year",
      "territory",
      "sub_territory",
      "livestock_category",
      "item_cbs_code"
    )
  )
}

.reduce_quality_caps <- function(result, viol) {
  if (nrow(viol) == 0) {
    return(result)
  }
  .reduce_by_key(
    result,
    viol,
    c(
      "year",
      "territory",
      "sub_territory",
      "livestock_category",
      "feed_quality"
    )
  )
}

.reduce_by_key <- function(result, viol, keys) {
  result$row_id <- seq_len(nrow(result))
  matches <- result |>
    dplyr::inner_join(
      viol[, c(keys, "group_dm", "excess")],
      by = keys
    ) |>
    dplyr::mutate(
      factor = pmax(0, (group_dm - excess) / group_dm),
      new_intake = intake_dm_t * factor
    )
  result$intake_dm_t[matches$row_id] <- matches$new_intake
  result$row_id <- NULL
  result
}

.cap_excess_rows <- function(v) {
  if (nrow(v) == 0) {
    return(NULL)
  }
  v |>
    dplyr::transmute(
      year,
      territory,
      sub_territory,
      livestock_category,
      capped_excess = pmin(excess, group_dm)
    )
}

.freed_excess <- function(item_viol, qual_viol) {
  dplyr::bind_rows(
    .cap_excess_rows(item_viol),
    .cap_excess_rows(qual_viol)
  ) |>
    dplyr::summarise(
      total_excess = sum(capped_excess, na.rm = TRUE),
      .by = c(year, territory, sub_territory, livestock_category)
    ) |>
    dplyr::filter(total_excess > 1e-9)
}

.cap_grass_rows <- function(result, freed) {
  if (nrow(freed) == 0) {
    return(.empty_alloc())
  }
  donors <- result |>
    dplyr::slice_head(
      n = 1L,
      by = c(
        year,
        territory,
        sub_territory,
        livestock_category
      )
    )
  donors |>
    dplyr::inner_join(
      freed,
      by = c("year", "territory", "sub_territory", "livestock_category")
    ) |>
    dplyr::transmute(
      demand_id,
      year,
      territory,
      sub_territory,
      livestock_category,
      item_cbs_code = NA_integer_,
      feed_group = "grass",
      feed_quality = "grass",
      intake_dm_t = total_excess,
      hierarchy_level = "6_grassland_unlimited",
      requested_item,
      source_compartment = sub_territory,
      avail_id = NA_integer_
    )
}

# Route freed DM to remaining non-grass availability within the same
# compartment, priority order, capped by what is left; leftover is dropped.
.cap_nongrass_rows <- function(
  result,
  freed,
  live_avail,
  exclusions = NULL
) {
  if (nrow(freed) == 0) {
    return(.empty_alloc())
  }
  supply <- live_avail[
    live_avail$feed_quality != "grass" &
      live_avail$feed_quality != "zoot_fixed" &
      !is.na(live_avail$avail_remaining) &
      live_avail$avail_remaining > 1e-9,
    ,
    drop = FALSE
  ]
  if (nrow(supply) == 0) {
    return(.empty_alloc())
  }
  donors <- result |>
    dplyr::slice_head(
      n = 1L,
      by = c(
        year,
        territory,
        sub_territory,
        livestock_category
      )
    )
  matched <- .match_nongrass_supply(freed, supply, exclusions)
  .nongrass_alloc_rows(matched, donors)
}

.match_nongrass_supply <- function(freed, supply, exclusions = NULL) {
  supply$rank <- .feed_quality_rank(supply$feed_quality)
  freed |>
    dplyr::inner_join(
      supply[, c(
        "year",
        "territory",
        "avail_id",
        "item_cbs_code",
        "feed_group",
        "feed_quality",
        "avail_remaining",
        "rank"
      )],
      by = c("year", "territory"),
      relationship = "many-to-many"
    ) |>
    .drop_barred(exclusions) |>
    dplyr::arrange(
      year,
      territory,
      sub_territory,
      livestock_category,
      rank,
      avail_id
    ) |>
    dplyr::mutate(
      prev = cumsum(avail_remaining) - avail_remaining,
      alloc = pmax(0, pmin(avail_remaining, total_excess - prev)),
      .by = c(year, territory, sub_territory, livestock_category)
    ) |>
    dplyr::filter(alloc > 1e-9)
}

.nongrass_alloc_rows <- function(matched, donors) {
  if (nrow(matched) == 0) {
    return(.empty_alloc())
  }
  matched |>
    dplyr::inner_join(
      donors[, c(
        "year",
        "territory",
        "sub_territory",
        "livestock_category",
        "demand_id",
        "requested_item"
      )],
      by = c("year", "territory", "sub_territory", "livestock_category")
    ) |>
    dplyr::transmute(
      demand_id,
      year,
      territory,
      sub_territory,
      livestock_category,
      item_cbs_code,
      feed_group,
      feed_quality,
      intake_dm_t = alloc,
      hierarchy_level = "6_grassland_unlimited",
      requested_item,
      source_compartment = sub_territory,
      avail_id = NA_integer_
    )
}

.compute_scaling <- function(result, demand) {
  agg <- .rf_sum_by_id(result$intake_dm_t, result$demand_id)
  ids <- agg$.rf_id
  tot <- agg$.rf_s
  dm <- demand$demand_dm_t[ids]
  sf <- numeric(nrow(demand))
  sf[ids] <- data.table::fifelse(
    dm > 0,
    tot / dm,
    data.table::fifelse(tot > 0, NA_real_, 0)
  )
  sf[result$demand_id]
}

.empty_redistribute_result <- function() {
  tibble::tibble(
    year = integer(),
    territory = character(),
    sub_territory = character(),
    livestock_category = character(),
    item_cbs_code = integer(),
    feed_group = character(),
    feed_quality = character(),
    demand_dm_t = numeric(),
    intake_dm_t = numeric(),
    scaling_factor = numeric(),
    hierarchy_level = character(),
    requested_item = integer(),
    source_compartment = character(),
    fixed_demand = logical(),
    method_feed_eligibility = character()
  )
}

# ---- Feed eligibility (whep#1218) --------------------------------------------

# Validate and normalise the (livestock_category, item_cbs_code) pairs barred
# from allocation. NULL (or zero rows) means every category may eat every item.
.prep_feed_exclusions <- function(feed_exclusions) {
  if (is.null(feed_exclusions)) {
    return(NULL)
  }
  excl <- tibble::as_tibble(feed_exclusions)
  .check_required_cols(
    excl,
    c("livestock_category", "item_cbs_code"),
    "feed_exclusions"
  )
  excl |>
    dplyr::transmute(
      livestock_category = as.character(livestock_category),
      item_cbs_code = as.integer(item_cbs_code)
    ) |>
    dplyr::filter(!is.na(livestock_category), !is.na(item_cbs_code)) |>
    dplyr::distinct()
}

# Partition availability by the set of categories barred from each item. Each
# part pairs its avail_ids with the categories barred from them. Restricted
# parts come first, so a barred item is offered to the categories that may eat
# it before the unrestricted items are shared among everyone; the reverse order
# would let those categories fill up on shared items and leave the restricted
# item stranded. With no exclusions there is one part holding every item.
.eligibility_parts <- function(avail, exclusions) {
  if (is.null(exclusions) || nrow(exclusions) == 0) {
    return(list(list(avail_ids = avail$avail_id, barred = character())))
  }
  barred <- exclusions |>
    dplyr::summarise(
      part_key = paste(sort(unique(livestock_category)), collapse = "\r"),
      .by = item_cbs_code
    )
  keyed <- tibble::tibble(
    avail_id = avail$avail_id,
    item_cbs_code = as.integer(avail$item_cbs_code)
  ) |>
    dplyr::left_join(barred, by = "item_cbs_code") |>
    dplyr::mutate(part_key = dplyr::coalesce(part_key, ""))
  keys <- unique(keyed$part_key)
  keys <- c(sort(setdiff(keys, "")), intersect("", keys))
  purrr::map(keys, function(k) {
    list(
      avail_ids = keyed$avail_id[keyed$part_key == k],
      barred = if (k == "") character() else stringr::str_split_1(k, "\r")
    )
  })
}

# Run one allocation step once per eligibility part: the part's items against
# the demand of the categories allowed to eat them. `allocate` has the
# signature (state, demand, avail, ...). Demand and availability are row
# subsets of the full tables, so the id-indexed state vectors still line up.
.by_eligibility <- function(state, demand, avail, parts, allocate, ...) {
  single_part <- length(parts) == 1L
  purrr::reduce(
    parts,
    function(st, part) {
      if (length(part$avail_ids) == 0L) {
        return(st)
      }
      if (!any(st$avail_remaining[part$avail_ids] > 1e-9, na.rm = TRUE)) {
        return(st)
      }
      d_sub <- if (length(part$barred) == 0L) {
        demand
      } else {
        demand[!demand$livestock_category %in% part$barred, , drop = FALSE]
      }
      a_sub <- if (single_part) {
        avail
      } else {
        avail[avail$avail_id %in% part$avail_ids, , drop = FALSE]
      }
      allocate(st, d_sub, a_sub, ...)
    },
    .init = state
  )
}

# Drop candidate (category, item) rows that the exclusions bar.
.drop_barred <- function(rows, exclusions) {
  if (is.null(exclusions) || nrow(exclusions) == 0) {
    return(rows)
  }
  dplyr::anti_join(
    rows,
    exclusions,
    by = c("livestock_category", "item_cbs_code")
  )
}

# Subtract, per deficit row, the leftover of items barred from its category.
.net_barred_leftover <- function(fill, live_avail, exclusions) {
  if (is.null(exclusions) || nrow(exclusions) == 0 || nrow(fill) == 0) {
    return(fill)
  }
  barred <- live_avail |>
    dplyr::filter(feed_quality != "grass", avail_remaining > 1e-9) |>
    dplyr::mutate(item_cbs_code = as.integer(item_cbs_code)) |>
    dplyr::inner_join(exclusions, by = "item_cbs_code") |>
    dplyr::summarise(
      barred_leftover = sum(avail_remaining, na.rm = TRUE),
      .by = c(year, territory, livestock_category)
    )
  fill |>
    dplyr::left_join(
      barred,
      by = c("year", "territory", "livestock_category")
    ) |>
    dplyr::mutate(
      leftover = pmax(0, leftover - dplyr::coalesce(barred_leftover, 0))
    ) |>
    dplyr::select(-barred_leftover)
}

# Record which eligibility rule the allocation applied.
.stamp_feed_eligibility <- function(result, options) {
  label <- options$feed_eligibility
  if (is.null(label)) {
    has_rule <- !is.null(options$feed_exclusions) &&
      nrow(options$feed_exclusions) > 0
    label <- if (has_rule) "custom" else "none"
  }
  if (!rlang::is_string(label)) {
    cli::cli_abort("{.arg feed_eligibility} must be a single string.")
  }
  result$method_feed_eligibility <- rep(label, nrow(result))
  result
}
