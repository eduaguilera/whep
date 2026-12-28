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
#'   or `polity_code`, and `grass_avail_dm_t`) to bound the otherwise-unlimited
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
    return(whep_carry_access(
      .empty_redistribute_result(),
      feed_demand,
      feed_avail,
      options$grass_availability
    ))
  }
  encoded <- .encode_rf_keys(demand, avail)
  demand <- encoded$demand
  avail <- encoded$avail

  has_fixed <- any(demand$fixed_demand)
  has_variable <- any(!demand$fixed_demand)
  mode <- dplyr::case_when(
    has_fixed && has_variable ~ "mixed",
    has_fixed ~ "fixed",
    TRUE ~ "variable"
  )
  parts <- .eligibility_parts(avail, options$feed_exclusions, demand)
  state <- .init_state(demand, avail)
  state <- .apply_zoot_fixed(state, demand, avail, options)
  state <- .run_allocation_levels(state, demand, avail, mode, options, parts)
  caps <- .resolve_max_intake_caps(options$max_intake_share)
  out <- .assemble_result(state, demand, avail, mode, caps, options) |>
    .stamp_feed_eligibility(options)
  whep_carry_access(out, feed_demand, feed_avail, options$grass_availability)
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
  if (is.data.frame(data) && all(rlang::has_name(data, required))) {
    return(invisible(NULL))
  }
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
  if (anyNA(fixed)) {
    cli::cli_abort("{.field fixed_demand} cannot contain NA values.")
  }
  invisible(NULL)
}

# ---- Preprocessing ----------------------------------------------------------

.prep_feed_demand <- function(feed_demand) {
  dt <- data.table::setDT(as.list(feed_demand))
  terr <- .blank_to_default(dt$territory, "All_territories")
  sub_t <- .blank_to_na(dt$sub_territory)
  dt[, `:=`(
    territory = terr,
    sub_territory = sub_t,
    demand_id = seq_len(.N),
    requested_item = item_cbs_code,
    source_compartment = sub_t,
    remaining = demand_dm_t
  )]
  dt
}

.prep_feed_avail <- function(feed_avail) {
  dt <- data.table::setDT(as.list(feed_avail))
  if (!"territory" %in% names(dt)) {
    dt[, territory := "All_territories"]
  }
  terr <- .blank_to_default(dt$territory, "All_territories")
  fscale <- .normalise_feed_scale(dt$feed_scale, dt$sub_territory)
  sub_t <- data.table::fifelse(
    fscale == "national",
    NA_character_,
    .blank_to_na(dt$sub_territory)
  )
  dt[, `:=`(
    territory = terr,
    feed_scale = fscale,
    sub_territory = sub_t
  )]
  out <- dt[,
    .(avail_dm_t = sum(avail_dm_t, na.rm = TRUE)),
    by = c(
      "year",
      "territory",
      "sub_territory",
      "feed_scale",
      "item_cbs_code",
      "feed_group",
      "feed_quality"
    )
  ]
  out[, avail_id := seq_len(.N)]
  out
}

.blank_to_default <- function(x, default) {
  x <- as.character(x)
  data.table::fifelse(is.na(x) | x == "" | x == "NA", default, x)
}

.blank_to_na <- function(x) {
  x <- as.character(x)
  data.table::fifelse(is.na(x) | x == "" | x == "NA", NA_character_, x)
}

.normalise_feed_scale <- function(feed_scale, sub_territory) {
  scale <- tolower(as.character(feed_scale))
  data.table::fcase(
    scale %in% c("national", "nacional", "import")  ,
    "national"                                      ,
    scale %in% c("provincial", "province", "local") ,
    "provincial"                                    ,
    is.na(sub_territory)                            ,
    "national"                                      ,
    default = "provincial"
  )
}

# Pre-encode string grouping columns onto shared dense integer IDs once so
# multi-pass allocation joins operate purely on 32-bit integers with zero
# string hashing/sorting across demand rows. Vocabularies are built from the
# much smaller `avail` table; non-NA demand values absent from `avail` map to
# `0L` (distinct from `1..K` and from `NA_integer_`, preserving `!is.na()`).
.rf_encode_col <- function(d_vec, a_vec) {
  if (!is.character(d_vec)) {
    d_vec <- as.character(d_vec)
  }
  if (!is.character(a_vec)) {
    a_vec <- as.character(a_vec)
  }
  vocab <- unique(a_vec)
  vocab <- vocab[!is.na(vocab)]
  a_code <- data.table::chmatch(a_vec, vocab)
  d_code <- data.table::chmatch(d_vec, vocab)
  unmatched <- !is.na(d_vec) & is.na(d_code)
  if (any(unmatched)) {
    d_code[unmatched] <- 0L
  }
  list(d = d_code, a = a_code)
}

.encode_rf_keys <- function(demand, avail) {
  kt <- .rf_encode_col(demand$territory, avail$territory)
  ks <- .rf_encode_col(demand$sub_territory, avail$sub_territory)
  kfg <- .rf_encode_col(demand$feed_group, avail$feed_group)
  kfq <- .rf_encode_col(demand$feed_quality, avail$feed_quality)

  demand[, `:=`(
    .rf_ky = as.integer(year),
    .rf_kt = kt$d,
    .rf_ks = ks$d,
    .rf_ki = as.integer(item_cbs_code),
    .rf_kfg = kfg$d,
    .rf_kfq = kfq$d,
    .rf_nz = !is.na(feed_quality) & feed_quality != "zoot_fixed",
    .rf_rk = .feed_quality_rank(feed_quality)
  )]
  avail[, `:=`(
    .rf_ky = as.integer(year),
    .rf_kt = kt$a,
    .rf_ks = ks$a,
    .rf_ki = as.integer(item_cbs_code),
    .rf_kfg = kfg$a,
    .rf_kfq = kfq$a,
    .rf_prov = feed_scale == "provincial",
    .rf_nat = feed_scale == "national",
    .rf_rk = .feed_quality_rank(feed_quality)
  )]
  list(demand = demand, avail = avail)
}

# ---- State object -----------------------------------------------------------

.rf_dt_to_tibble <- function(dt) {
  n <- nrow(dt)
  data.table::setDF(dt)
  attr(dt, ".internal.selfref") <- NULL
  tibble::new_tibble(dt, nrow = n)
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

.add_alloc <- function(state, rows, respect_cap = TRUE, unique_d = FALSE) {
  rows <- .filter_positive_intake(rows)
  if (nrow(rows) == 0L) {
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
    if (nrow(rows) == 0L) {
      return(state)
    }
  }
  if (unique_d) {
    ids <- rows$demand_id
    state$demand_remaining[ids] <- pmax(
      0,
      state$demand_remaining[ids] - rows$intake_dm_t
    )
  } else {
    alloc <- .rf_sum_by_id(rows$intake_dm_t, rows$demand_id)
    ids <- alloc$.rf_id
    state$demand_remaining[ids] <- pmax(
      0,
      state$demand_remaining[ids] - alloc$.rf_s
    )
  }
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

# ---- Fast integer-keyed allocator (Levels 1-4) ------------------------------

# Maps semantic grouping names to pre-encoded integer key columns on demand/avail.
.rf_int_key_cols <- function(group_cols) {
  key_map <- c(
    year = ".rf_ky",
    territory = ".rf_kt",
    sub_territory = ".rf_ks",
    item_cbs_code = ".rf_ki",
    feed_group = ".rf_kfg",
    feed_quality = ".rf_kfq"
  )
  unname(key_map[group_cols])
}

# Zero-sort allocator: keys the small live-availability summary `ag` and
# binary-searches integer keys of live demand into `ag` without sorting demand.
# When every matched group has one availability row (typical for 1_item_exact),
# skips the cartesian expansion join and tags `unique_d = TRUE` for .add_alloc.
.allocate_fast <- function(
  state,
  demand,
  avail,
  d_mask,
  a_idx,
  group_cols,
  level,
  is_grouped = FALSE
) {
  if (length(a_idx) == 0L) {
    return(NULL)
  }
  a_rem_all <- state$avail_remaining[a_idx]
  a_keep <- !is.na(a_rem_all) & a_rem_all > 1e-9
  if (!any(a_keep)) {
    return(NULL)
  }
  a_live <- a_idx[a_keep]
  a_rem <- a_rem_all[a_keep]

  key_cols <- .rf_int_key_cols(group_cols)
  a_list <- list(avail_id = a_live, .rf_ar = a_rem)
  for (k in key_cols) {
    a_list[[k]] <- avail[[k]][a_live]
  }
  a_dt <- data.table::setDT(a_list)
  ag <- a_dt[,
    .(
      .rf_ag = sum(.rf_ar),
      .rf_an = .N,
      .rf_a1 = data.table::first(avail_id)
    ),
    by = key_cols
  ]
  ag <- ag[.rf_ag > 1e-9]
  if (nrow(ag) == 0L) {
    return(NULL)
  }
  data.table::setkeyv(ag, key_cols)
  ag[, .rf_gid := seq_len(.N)]

  d_rem_all <- state$demand_remaining
  d_keep <- !is.na(d_rem_all) & d_rem_all > 1e-9 & demand$.rf_nz
  if (!is.null(d_mask)) {
    d_keep <- d_keep & d_mask
  }
  if (!any(d_keep)) {
    return(NULL)
  }
  d_live <- which(d_keep)

  dq_list <- vector("list", length(key_cols))
  names(dq_list) <- key_cols
  for (k in key_cols) {
    dq_list[[k]] <- demand[[k]][d_live]
  }
  dq <- data.table::setDT(dq_list)
  d_gid <- ag[dq, on = key_cols, .rf_gid]
  hit <- !is.na(d_gid)
  if (!any(hit)) {
    return(NULL)
  }
  d_id <- d_live[hit]
  d_g <- d_gid[hit]
  d_r <- d_rem_all[d_id]

  dg_dt <- data.table::setDT(list(.rf_gid = d_g, .rf_v = d_r))[,
    .(.rf_dg = sum(.rf_v)),
    by = .rf_gid
  ]
  dg_vec <- numeric(nrow(ag))
  dg_vec[dg_dt$.rf_gid] <- dg_dt$.rf_dg
  d_dg <- dg_vec[d_g]
  ok_d <- d_dg > 1e-9
  if (!all(ok_d)) {
    if (!any(ok_d)) {
      return(NULL)
    }
    d_id <- d_id[ok_d]
    d_g <- d_g[ok_d]
    d_r <- d_r[ok_d]
    d_dg <- d_dg[ok_d]
  }

  d_ag <- ag$.rf_ag[d_g]
  d_fac <- if (is_grouped) {
    d_r * pmin(1, d_ag / d_dg)
  } else {
    pmin(d_dg, d_ag) * (d_r / d_dg)
  }

  if (all(ag$.rf_an == 1L)) {
    pos <- d_fac > 1e-9
    if (!any(pos)) {
      return(NULL)
    }
    d_out <- d_id[pos]
    a_out <- ag$.rf_a1[d_g[pos]]
    in_out <- d_fac[pos]
    out <- .rf_compact_alloc(d_out, a_out, in_out, level, avail)
    attr(out, ".unique_d") <- TRUE
    return(out)
  }

  # Multi-availability-per-group path: join only compact (id, gid, factor) on
  # single integer `.rf_gid`.
  a_exp <- ag[a_dt, on = key_cols, nomatch = NULL]
  a_exp[, .rf_sh := .rf_ar / .rf_ag]
  a_small <- a_exp[, .(avail_id, .rf_gid, .rf_sh)]
  d_small <- data.table::setDT(list(
    demand_id = d_id,
    .rf_gid = d_g,
    .rf_df = d_fac
  ))
  res <- d_small[
    a_small,
    on = ".rf_gid",
    allow.cartesian = TRUE,
    nomatch = NULL
  ]
  intake <- res$.rf_df * res$.rf_sh
  pos <- intake > 1e-9
  if (!any(pos)) {
    return(NULL)
  }
  .rf_compact_alloc(
    res$demand_id[pos],
    res$avail_id[pos],
    intake[pos],
    level,
    avail
  )
}

.rf_compact_alloc <- function(
  demand_id,
  avail_id,
  intake_dm_t,
  level,
  avail,
  source_compartment = avail$sub_territory[avail_id],
  expand_mode = 1L
) {
  n <- length(demand_id)
  data.table::setDT(list(
    demand_id = demand_id,
    avail_id = avail_id,
    intake_dm_t = intake_dm_t,
    hierarchy_level = rep.int(level, n),
    source_compartment = source_compartment,
    feed_quality = avail$feed_quality[avail_id],
    .rf_mode = rep.int(expand_mode, n)
  ))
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
    state <- .by_eligibility_fast(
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
    state <- .by_eligibility_fast(state, demand, avail, parts, .allocate_trade)
  }
  state <- .by_eligibility_fast(
    state,
    demand,
    avail,
    parts,
    .allocate_priority_pool,
    pool_level,
    list(scope = "non_grass")
  )
  state <- .by_eligibility_fast(
    state,
    demand,
    avail,
    parts,
    .allocate_priority_pool,
    pool_level,
    list(scope = "grass")
  )
  .by_eligibility_fast(
    state,
    demand,
    avail,
    parts,
    .run_release_pass,
    pool_level
  )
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
      .by_eligibility_fast(st, demand, avail, parts, .primary_pair, key, level)
    },
    .init = state
  )
}

.primary_pair <- function(state, demand, avail, part, key, level) {
  prov_cols <- c("year", "territory", "sub_territory", key)
  nat_cols <- c("year", "territory", key)
  alloc <- .allocate_fast(
    state,
    demand,
    avail,
    part$demand_ok,
    part$avail_prov_idx,
    prov_cols,
    level,
    is_grouped = FALSE
  )
  if (!is.null(alloc)) {
    state <- .add_alloc(
      state,
      alloc,
      unique_d = isTRUE(attr(alloc, ".unique_d"))
    )
  }
  alloc <- .allocate_fast(
    state,
    demand,
    avail,
    part$demand_ok,
    part$avail_nat_idx,
    nat_cols,
    level,
    is_grouped = TRUE
  )
  if (!is.null(alloc)) {
    state <- .add_alloc(
      state,
      alloc,
      unique_d = isTRUE(attr(alloc, ".unique_d"))
    )
  }
  state
}

# ---- Level 4: inter-provincial trade ----------------------------------------

.allocate_trade <- function(state, demand, avail, part) {
  a_idx <- part$avail_prov_idx
  if (length(a_idx) == 0L) {
    return(state)
  }
  a_idx <- a_idx[
    avail$feed_quality[a_idx] != "grass" & !is.na(avail$.rf_ks[a_idx])
  ]
  if (length(a_idx) == 0L) {
    return(state)
  }
  d_mask <- !is.na(demand$.rf_ks)
  if (!is.null(part$demand_ok)) {
    d_mask <- d_mask & part$demand_ok
  }
  alloc <- .allocate_fast(
    state,
    demand,
    avail,
    d_mask,
    a_idx,
    c("year", "territory", "item_cbs_code"),
    "4_inter_prov_trade",
    is_grouped = FALSE
  )
  if (is.null(alloc) || nrow(alloc) == 0L) {
    return(state)
  }
  d_sub <- demand$sub_territory[alloc$demand_id]
  keep <- !is.na(alloc$source_compartment) &
    (is.na(d_sub) | alloc$source_compartment != d_sub)
  if (!all(keep)) {
    alloc <- alloc[keep]
  }
  .add_alloc(state, alloc)
}

# ---- Level 5: priority pool (order-preserving cumulative allocation) ---------

.allocate_priority_pool <- function(
  state,
  demand,
  avail,
  part,
  label,
  options = list()
) {
  opts <- utils::modifyList(
    list(scope = "all", allow_trade = FALSE),
    options
  )
  a_idx <- .pool_avail_idx(state, avail, part$avail_ids, opts)
  if (length(a_idx) == 0L) {
    return(state)
  }
  if (!opts$allow_trade) {
    a_prov <- a_idx[avail$.rf_prov[a_idx] & !is.na(avail$.rf_ks[a_idx])]
    if (length(a_prov) > 0L) {
      prov_alloc <- .pool_run_scale(
        state,
        demand,
        avail,
        part$demand_ok,
        a_prov,
        c(".rf_ky", ".rf_kt", ".rf_ks"),
        label,
        use_sub_src = TRUE
      )
      if (!is.null(prov_alloc)) {
        state <- .add_alloc(state, prov_alloc, respect_cap = TRUE)
      }
    }
  }
  a_nat <- if (opts$allow_trade) a_idx else a_idx[avail$.rf_nat[a_idx]]
  if (length(a_nat) > 0L) {
    nat_alloc <- .pool_run_scale(
      state,
      demand,
      avail,
      part$demand_ok,
      a_nat,
      c(".rf_ky", ".rf_kt"),
      label,
      use_sub_src = FALSE
    )
    if (!is.null(nat_alloc)) {
      state <- .add_alloc(state, nat_alloc, respect_cap = TRUE)
    }
  }
  state
}

.pool_avail_idx <- function(state, avail, a_ids, opts) {
  if (length(a_ids) == 0L) {
    return(integer())
  }
  rem <- state$avail_remaining[a_ids]
  fq <- avail$feed_quality[a_ids]
  keep <- !is.na(rem) & rem > 1e-9 & !is.na(fq) & fq != "zoot_fixed"
  if (opts$allow_trade) {
    fg <- avail$feed_group[a_ids]
    keep <- keep & !is.na(fg) & fg != "grass"
  }
  if (opts$scope == "non_grass") {
    keep <- keep & fq != "grass"
  } else if (opts$scope == "grass") {
    keep <- keep & fq == "grass"
  }
  a_ids[which(keep)]
}

.pool_run_scale <- function(
  state,
  demand,
  avail,
  d_mask,
  a_idx,
  key_cols,
  label,
  use_sub_src
) {
  d_rem_all <- state$demand_remaining
  d_keep <- !is.na(d_rem_all) & d_rem_all > 1e-9 & demand$.rf_nz
  if (!is.null(d_mask)) {
    d_keep <- d_keep & d_mask
  }
  if (use_sub_src) {
    d_keep <- d_keep & !is.na(demand$.rf_ks)
  }
  if (!any(d_keep)) {
    return(NULL)
  }
  d_live <- which(d_keep)

  a_list <- vector("list", length(key_cols))
  names(a_list) <- key_cols
  for (k in key_cols) {
    a_list[[k]] <- avail[[k]][a_idx]
  }
  a_dt <- data.table::setDT(a_list)
  keys_dt <- unique(a_dt)
  data.table::setkeyv(keys_dt, key_cols)
  keys_dt[, .rf_gid := seq_len(.N)]

  dq_list <- vector("list", length(key_cols))
  names(dq_list) <- key_cols
  for (k in key_cols) {
    dq_list[[k]] <- demand[[k]][d_live]
  }
  d_gid <- keys_dt[data.table::setDT(dq_list), on = key_cols, .rf_gid]
  hit <- !is.na(d_gid)
  if (!any(hit)) {
    return(NULL)
  }
  d_id <- d_live[hit]
  d_g_raw <- d_gid[hit]
  a_gid <- keys_dt[a_dt, on = key_cols, .rf_gid]

  # Compact matched groups onto dense 1..n_g integer IDs so all downstream
  # priority-pool operations run vectorized across every group with zero
  # per-group R loops or named-list O(n_g^2) lookups.
  u_g <- unique(d_g_raw)
  n_g <- length(u_g)
  g_map <- integer(nrow(keys_dt))
  g_map[u_g] <- seq_len(n_g)
  d_g <- g_map[d_g_raw]
  a_g_all <- g_map[a_gid]
  a_hit <- a_g_all > 0L
  if (!any(a_hit)) {
    return(NULL)
  }
  a_id <- a_idx[a_hit]
  a_g <- a_g_all[a_hit]

  sup <- .pool_supply_intervals(
    a_g,
    a_id,
    state$avail_remaining[a_id],
    avail$.rf_rk[a_id],
    n_g
  )
  dem <- .pool_bucket_intervals(
    d_g,
    d_rem_all[d_id],
    demand$.rf_rk[d_id],
    n_g
  )
  c_dt <- .pool_overlap_contribs(sup, dem)
  if (is.null(c_dt)) {
    return(NULL)
  }
  .pool_expand_contribs(
    d_id,
    dem$d_key,
    d_rem_all[d_id],
    dem$bt_vec,
    c_dt,
    label,
    avail,
    use_sub_src
  )
}

# Sort supply within each group by (rank, -remaining) and compute exact
# per-group cumulative supply intervals [s_lo, s_hi] plus total_supply[g].
# Iterates over at most min(max_items_per_group, n_groups) slices, so the
# addition sequence is bit-identical to per-group cumsum() with O(N) work.
.pool_supply_intervals <- function(a_g, a_id, a_rem, a_rk, n_g) {
  a_ord <- data.table::setDT(list(
    .rf_gid = a_g,
    .rf_rk = a_rk,
    .rf_ar = a_rem,
    avail_id = a_id
  ))
  data.table::setorderv(
    a_ord,
    c(".rf_gid", ".rf_rk", ".rf_ar"),
    c(1L, 1L, -1L)
  )
  ag_s <- a_ord$.rf_gid
  ar_s <- a_ord$.rf_ar
  n_a <- length(ag_s)
  starts <- which(c(TRUE, ag_s[-1L] != ag_s[-n_a]))
  grp_lens <- diff(c(starts, n_a + 1L))
  max_pos <- max(grp_lens)

  s_hi <- numeric(n_a)
  total_supply <- numeric(n_g)
  if (max_pos <= length(starts)) {
    idx_by_pos <- split(seq_len(n_a), sequence(grp_lens))
    for (idx in idx_by_pos) {
      g_k <- ag_s[idx]
      nv <- total_supply[g_k] + ar_s[idx]
      total_supply[g_k] <- nv
      s_hi[idx] <- nv
    }
  } else {
    for (j in seq_along(starts)) {
      st <- starts[[j]]
      en <- st + grp_lens[[j]] - 1L
      cs <- cumsum(ar_s[st:en])
      s_hi[st:en] <- cs
      total_supply[ag_s[[st]]] <- cs[[length(cs)]]
    }
  }
  list(
    a_g = ag_s,
    avail_id = a_ord$avail_id,
    s_lo = s_hi - ar_s,
    s_hi = s_hi,
    total_supply = total_supply
  )
}

# Aggregate demand into priority-rank buckets per group (at most 5 ranks from
# .feed_quality_rank()) and compute cumulative demand intervals [b_lo, b_hi].
.pool_bucket_intervals <- function(d_g, d_rem, d_rk, n_g) {
  u_rks <- sort(unique(d_rk))
  n_r <- length(u_rks)
  rk_slot <- match(d_rk, u_rks)
  d_key <- (d_g - 1L) * n_r + rk_slot

  bt_dt <- data.table::setDT(list(.rf_id = d_key, .rf_v = d_rem))[,
    .(.rf_s = sum(.rf_v, na.rm = TRUE)),
    by = .rf_id
  ]
  bt_vec <- numeric(n_g * n_r)
  bt_vec[bt_dt$.rf_id] <- bt_dt$.rf_s

  bt_mat <- matrix(0, nrow = n_g, ncol = n_r)
  bt_mat[cbind(
    (bt_dt$.rf_id - 1L) %/% n_r + 1L,
    (bt_dt$.rf_id - 1L) %% n_r + 1L
  )] <- bt_dt$.rf_s

  b_lo_mat <- matrix(0, nrow = n_g, ncol = n_r)
  b_hi_mat <- matrix(0, nrow = n_g, ncol = n_r)
  run_b <- numeric(n_g)
  for (r in seq_len(n_r)) {
    b_lo_mat[, r] <- run_b
    run_b <- run_b + bt_mat[, r]
    b_hi_mat[, r] <- run_b
  }
  list(
    n_r = n_r,
    d_key = d_key,
    bt_vec = bt_vec,
    bt_mat = bt_mat,
    b_lo_mat = b_lo_mat,
    b_hi_mat = b_hi_mat
  )
}

# Intersect supply intervals [s_lo, s_hi] with active demand-bucket intervals
# [b_lo, pmin(b_hi, total_supply)] across the <= 5 rank slots.
.pool_overlap_contribs <- function(sup, dem) {
  n_r <- dem$n_r
  ag_s <- sup$a_g
  ai_s <- sup$avail_id
  s_lo <- sup$s_lo
  s_hi <- sup$s_hi
  tot_sup <- sup$total_supply

  c_key_parts <- vector("list", n_r)
  c_ai_parts <- vector("list", n_r)
  c_val_parts <- vector("list", n_r)

  for (r in seq_len(n_r)) {
    bt_r <- dem$bt_mat[, r]
    b_lo_r <- dem$b_lo_mat[, r]
    active_g <- bt_r > 0 & b_lo_r < tot_sup - 1e-12
    if (!any(active_g)) {
      next
    }
    b_hi_r <- pmin.int(dem$b_hi_mat[, r], tot_sup)
    a_sub <- which(active_g[ag_s])
    if (length(a_sub) == 0L) {
      next
    }
    g_sub <- ag_s[a_sub]
    contrib <- pmin.int(s_hi[a_sub], b_hi_r[g_sub]) -
      pmax.int(s_lo[a_sub], b_lo_r[g_sub])
    keep_c <- contrib > 1e-9
    if (!any(keep_c)) {
      next
    }
    a_ok <- a_sub[keep_c]
    c_key_parts[[r]] <- (ag_s[a_ok] - 1L) * n_r + r
    c_ai_parts[[r]] <- ai_s[a_ok]
    c_val_parts[[r]] <- contrib[keep_c]
  }
  c_keys <- unlist(c_key_parts, use.names = FALSE)
  if (length(c_keys) == 0L) {
    return(NULL)
  }
  data.table::setDT(list(
    .rf_id = c_keys,
    avail_id = unlist(c_ai_parts, use.names = FALSE),
    .rf_v = unlist(c_val_parts, use.names = FALSE)
  ))
}

# Fan bucket supply contributions onto member demand rows in one integer-keyed
# data.table join.
.pool_expand_contribs <- function(
  d_id,
  d_key,
  d_rem,
  bt_vec,
  c_dt,
  label,
  avail,
  use_sub_src
) {
  d_dt <- data.table::setDT(list(
    .rf_id = d_key,
    demand_id = d_id,
    .rf_sh = d_rem / bt_vec[d_key]
  ))
  res <- d_dt[c_dt, on = ".rf_id", allow.cartesian = TRUE, nomatch = NULL]
  intake <- res$.rf_v * res$.rf_sh
  pos <- intake > 1e-9
  if (!any(pos)) {
    return(NULL)
  }
  if (all(pos)) {
    d_out <- res$demand_id
    a_out <- res$avail_id
    in_out <- intake
  } else {
    d_out <- res$demand_id[pos]
    a_out <- res$avail_id[pos]
    in_out <- intake[pos]
  }
  src_out <- if (use_sub_src) {
    avail$sub_territory[a_out]
  } else {
    rep.int(NA_character_, length(d_out))
  }
  .rf_compact_alloc(
    d_out,
    a_out,
    in_out,
    label,
    avail,
    src_out,
    expand_mode = 2L
  )
}

# ---- Release pass: trade leftover non-grass supply across provinces ----------

.run_release_pass <- function(state, demand, avail, part, label) {
  a_idx <- .pool_avail_idx(
    state,
    avail,
    part$avail_ids,
    list(scope = "non_grass", allow_trade = FALSE)
  )
  if (length(a_idx) == 0L) {
    return(state)
  }
  .allocate_priority_pool(
    state,
    demand,
    avail,
    part,
    label,
    list(scope = "all", allow_trade = TRUE)
  )
}

# ---- Surplus distribution (variable mode): intake may exceed demand ----------

.distribute_surplus <- function(
  state,
  demand,
  avail,
  part,
  only_variable = FALSE
) {
  a_ids <- part$avail_ids
  if (length(a_ids) == 0L) {
    return(state)
  }
  rem <- state$avail_remaining[a_ids]
  fq <- avail$feed_quality[a_ids]
  s_keep <- !is.na(rem) & rem > 1e-9 & !is.na(fq) & fq != "zoot_fixed"
  if (!any(s_keep)) {
    return(state)
  }
  s_idx <- a_ids[s_keep]
  s_rem <- rem[s_keep]

  d_ok <- !is.na(demand$demand_dm_t) & demand$demand_dm_t > 0 & demand$.rf_nz
  if (only_variable) {
    d_ok <- d_ok & !demand$fixed_demand
  }
  if (!is.null(part$demand_ok)) {
    d_ok <- d_ok & part$demand_ok
  }
  if (!any(d_ok)) {
    return(state)
  }

  is_prov <- avail$.rf_prov[s_idx]
  prov_sel <- is_prov & !is.na(avail$.rf_ks[s_idx])
  if (any(prov_sel)) {
    d_prov <- which(d_ok & !is.na(demand$.rf_ks))
    alloc <- .surplus_alloc_scale(
      s_idx[prov_sel],
      s_rem[prov_sel],
      d_prov,
      demand,
      avail,
      c(".rf_ky", ".rf_kt", ".rf_ks")
    )
    if (!is.null(alloc)) {
      state <- .add_alloc(state, alloc, respect_cap = FALSE)
    }
  }
  nat_sel <- !is_prov
  if (any(nat_sel)) {
    d_nat <- which(d_ok)
    alloc <- .surplus_alloc_scale(
      s_idx[nat_sel],
      s_rem[nat_sel],
      d_nat,
      demand,
      avail,
      c(".rf_ky", ".rf_kt")
    )
    if (!is.null(alloc)) {
      state <- .add_alloc(state, alloc, respect_cap = FALSE)
    }
  }
  state
}

# Vectorized surplus allocation over pre-encoded integer keys for one scale
# (provincial or national), emitting compact allocations in one pass.
.surplus_alloc_scale <- function(
  s_idx,
  s_rem,
  d_live,
  demand,
  avail,
  key_cols
) {
  if (length(s_idx) == 0L || length(d_live) == 0L) {
    return(NULL)
  }
  a_list <- vector("list", length(key_cols))
  names(a_list) <- key_cols
  for (k in key_cols) {
    a_list[[k]] <- avail[[k]][s_idx]
  }
  a_dt <- data.table::setDT(a_list)
  keys_dt <- unique(a_dt)
  data.table::setkeyv(keys_dt, key_cols)
  keys_dt[, .rf_gid := seq_len(.N)]

  dq_list <- vector("list", length(key_cols))
  names(dq_list) <- key_cols
  for (k in key_cols) {
    dq_list[[k]] <- demand[[k]][d_live]
  }
  d_gid <- keys_dt[data.table::setDT(dq_list), on = key_cols, .rf_gid]
  hit <- !is.na(d_gid)
  if (!any(hit)) {
    return(NULL)
  }
  d_id <- d_live[hit]
  d_g <- d_gid[hit]
  d_dm <- as.numeric(demand$demand_dm_t[d_id])

  tw_dt <- data.table::setDT(list(.rf_gid = d_g, .rf_v = d_dm))[,
    .(.rf_ag = sum(.rf_v, na.rm = TRUE)),
    by = .rf_gid
  ]
  tw_vec <- numeric(nrow(keys_dt))
  tw_vec[tw_dt$.rf_gid] <- tw_dt$.rf_ag
  d_tw <- tw_vec[d_g]
  ok_d <- d_tw > 1e-9
  if (!any(ok_d)) {
    return(NULL)
  }
  if (!all(ok_d)) {
    d_id <- d_id[ok_d]
    d_g <- d_g[ok_d]
    d_dm <- d_dm[ok_d]
    d_tw <- d_tw[ok_d]
  }

  a_gid <- keys_dt[a_dt, on = key_cols, .rf_gid]
  a_ok <- tw_vec[a_gid] > 1e-9
  if (!any(a_ok)) {
    return(NULL)
  }
  d_small <- data.table::setDT(list(
    demand_id = d_id,
    .rf_gid = d_g,
    .rf_v = d_dm,
    .rf_ag = d_tw
  ))
  a_small <- data.table::setDT(list(
    avail_id = s_idx[a_ok],
    .rf_gid = a_gid[a_ok],
    .rf_ar = s_rem[a_ok]
  ))
  res <- d_small[
    a_small,
    on = ".rf_gid",
    allow.cartesian = TRUE,
    nomatch = NULL
  ]
  if (nrow(res) == 0L) {
    return(NULL)
  }
  intake <- res$.rf_ar * res$.rf_v / res$.rf_ag
  pos <- !is.na(intake) & intake > 1e-9
  if (!any(pos)) {
    return(NULL)
  }
  if (all(pos)) {
    d_out <- res$demand_id
    a_out <- res$avail_id
    in_out <- intake
  } else {
    d_out <- res$demand_id[pos]
    a_out <- res$avail_id[pos]
    in_out <- intake[pos]
  }
  .rf_compact_alloc(
    d_out,
    a_out,
    in_out,
    "5_surplus_distribution",
    avail,
    avail$sub_territory[a_out],
    expand_mode = 2L
  )
}

.allocate_grassland_sink <- function(state, demand, only_fixed = FALSE) {
  rem <- state$demand_remaining
  keep <- !is.na(rem) & rem > 1e-9 & demand$.rf_nz
  if (only_fixed) {
    keep <- keep & demand$fixed_demand
  }
  if (!any(keep)) {
    return(state)
  }
  idx <- which(keep)
  n_rows <- length(idx)
  rows <- data.table::setDT(list(
    demand_id = idx,
    avail_id = rep.int(NA_integer_, n_rows),
    item_cbs_code = rep.int(NA_integer_, n_rows),
    feed_group = rep.int("grass", n_rows),
    feed_quality = rep.int("grass", n_rows),
    intake_dm_t = rem[idx],
    hierarchy_level = rep.int("6_grassland_unlimited", n_rows),
    source_compartment = demand$sub_territory[idx]
  ))
  .add_alloc(state, rows, unique_d = TRUE)
}

# ---- Assembly ---------------------------------------------------------------

.rf_expand_allocs <- function(dt, demand, avail) {
  d_id <- dt$demand_id
  a_id <- dt$avail_id
  has_mode <- ".rf_mode" %in% names(dt)
  mode_vec <- if (has_mode) dt$.rf_mode else rep.int(NA_integer_, nrow(dt))
  compact_idx <- which(!is.na(mode_vec))

  if (!"item_cbs_code" %in% names(dt)) {
    dt[, item_cbs_code := NA_integer_]
  }
  if (!"feed_group" %in% names(dt)) {
    dt[, feed_group := NA_character_]
  }
  if (length(compact_idx) > 0L) {
    ai <- a_id[compact_idx]
    di <- d_id[compact_idx]
    fallback <- mode_vec[compact_idx] == 1L

    it <- avail$item_cbs_code[ai]
    miss_it <- fallback & is.na(it)
    if (any(miss_it)) {
      d_it <- demand$item_cbs_code[di[miss_it]]
      if (typeof(it) != typeof(d_it) && is.numeric(it) && is.numeric(d_it)) {
        it <- as.numeric(it)
        d_it <- as.numeric(d_it)
      }
      it[miss_it] <- d_it
    }
    if (typeof(dt$item_cbs_code) != typeof(it)) {
      if (is.double(it) || is.double(dt$item_cbs_code)) {
        dt[, item_cbs_code := as.numeric(item_cbs_code)]
        it <- as.numeric(it)
      } else {
        dt[, item_cbs_code := as.integer(item_cbs_code)]
        it <- as.integer(it)
      }
    }

    fg <- as.character(avail$feed_group[ai])
    miss_fg <- fallback & is.na(fg)
    if (any(miss_fg)) {
      fg[miss_fg] <- as.character(demand$feed_group[di[miss_fg]])
    }
    fq <- as.character(avail$feed_quality[ai])
    miss_fq <- fallback & is.na(fq)
    if (any(miss_fq)) {
      fq[miss_fq] <- as.character(demand$feed_quality[di[miss_fq]])
    }
    if (!is.character(dt$feed_group)) {
      dt[, feed_group := as.character(feed_group)]
    }
    if (!is.character(dt$feed_quality)) {
      dt[, feed_quality := as.character(feed_quality)]
    }
    dt[
      compact_idx,
      `:=`(item_cbs_code = it, feed_group = fg, feed_quality = fq)
    ]
  }
  if (has_mode) {
    dt[, .rf_mode := NULL]
  }
  dt[, `:=`(
    year = demand$year[d_id],
    territory = demand$territory[d_id],
    sub_territory = demand$sub_territory[d_id],
    livestock_category = demand$livestock_category[d_id],
    requested_item = demand$requested_item[d_id]
  )]
  dt
}

.assemble_result <- function(state, demand, avail, mode, caps, options) {
  if (length(state$allocations) == 0) {
    return(.empty_redistribute_result())
  }
  grass_availability <- options$grass_availability
  maintenance_share <- options$maintenance_share
  exclusions <- options$feed_exclusions
  raw_dt <- data.table::rbindlist(
    state$allocations,
    use.names = TRUE,
    fill = TRUE
  )
  result <- .rf_expand_allocs(raw_dt, demand, avail)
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
  data.table::set(
    result,
    j = "demand_dm_t",
    value = demand$demand_dm_t[result$demand_id]
  )
  data.table::set(
    result,
    j = "fixed_demand",
    value = demand$fixed_demand[result$demand_id]
  )
  data.table::set(
    result,
    j = "scaling_factor",
    value = .compute_scaling(result, demand)
  )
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
  dt <- result[, out_cols, with = FALSE]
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
  seen <- logical(nrow(demand))
  seen[result$demand_id] <- TRUE
  if (all(seen)) {
    return(result)
  }
  m <- which(!seen)
  n_m <- length(m)
  zero <- data.table::setDT(list(
    demand_id = demand$demand_id[m],
    year = demand$year[m],
    territory = demand$territory[m],
    sub_territory = demand$sub_territory[m],
    livestock_category = demand$livestock_category[m],
    item_cbs_code = demand$item_cbs_code[m],
    feed_group = demand$feed_group[m],
    feed_quality = demand$feed_quality[m],
    intake_dm_t = numeric(n_m),
    hierarchy_level = rep.int("1_item_exact", n_m),
    requested_item = demand$requested_item[m],
    source_compartment = demand$source_compartment[m]
  ))
  out <- data.table::rbindlist(
    list(result, zero),
    use.names = TRUE,
    fill = TRUE
  )
  if (data.table::is.data.table(result)) out else .rf_dt_to_tibble(out)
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
  if (nrow(limits) == 0L) {
    return(result)
  }
  viol <- .grass_violations(result, limits)
  if (nrow(viol) == 0L) {
    return(result)
  }
  .split_grass_excess(result, viol)
}

.grass_avail_limits <- function(avail) {
  keep <- which(
    !is.na(avail$feed_quality) &
      avail$feed_quality == "grass" &
      !is.na(avail$item_cbs_code)
  )
  if (length(keep) == 0L) {
    return(data.table::data.table(
      year = avail$year[0L],
      territory = character(),
      item_cbs_code = avail$item_cbs_code[0L],
      avail_limit = numeric()
    ))
  }
  dt <- data.table::setDT(list(
    year = avail$year[keep],
    territory = avail$territory[keep],
    item_cbs_code = avail$item_cbs_code[keep],
    .rf_v = as.numeric(avail$avail_dm_t[keep])
  ))
  dt[,
    .(avail_limit = sum(.rf_v, na.rm = TRUE)),
    by = c("year", "territory", "item_cbs_code")
  ]
}

.grass_violations <- function(result, limits) {
  keep <- which(
    !is.na(result$feed_quality) &
      result$feed_quality == "grass" &
      !is.na(result$item_cbs_code)
  )
  if (length(keep) == 0L) {
    return(data.table::data.table())
  }
  dt <- data.table::setDT(list(
    year = result$year[keep],
    territory = result$territory[keep],
    item_cbs_code = result$item_cbs_code[keep],
    .rf_v = as.numeric(result$intake_dm_t[keep])
  ))
  intake <- dt[,
    .(total_intake = sum(.rf_v, na.rm = TRUE)),
    by = c("year", "territory", "item_cbs_code")
  ]
  lim_dt <- data.table::as.data.table(limits)
  joined <- lim_dt[intake, on = c("year", "territory", "item_cbs_code")]
  joined[, avail_limit := data.table::fcoalesce(avail_limit, 0)]
  joined[, excess := total_intake - avail_limit]
  joined[excess > 1e-6]
}

.split_grass_excess <- function(result, viol) {
  is_dt <- data.table::is.data.table(result)
  keep <- which(
    !is.na(result$feed_quality) &
      result$feed_quality == "grass" &
      !is.na(result$item_cbs_code)
  )
  if (length(keep) == 0L) {
    return(result)
  }
  g_dt <- data.table::setDT(list(
    .rf_id = keep,
    year = result$year[keep],
    territory = result$territory[keep],
    item_cbs_code = result$item_cbs_code[keep],
    intake_dm_t = as.numeric(result$intake_dm_t[keep])
  ))
  v_dt <- data.table::as.data.table(viol)[,
    c("year", "territory", "item_cbs_code", "total_intake", "excess"),
    with = FALSE
  ]
  m_dt <- v_dt[
    g_dt,
    on = c("year", "territory", "item_cbs_code"),
    nomatch = NULL
  ]
  if (nrow(m_dt) == 0L) {
    return(result)
  }
  red <- pmax(
    0,
    pmin(
      m_dt$intake_dm_t,
      m_dt$intake_dm_t /
        m_dt$total_intake *
        pmin(m_dt$excess, m_dt$total_intake)
    )
  )
  rids <- m_dt$.rf_id
  new_in <- result$intake_dm_t
  new_in[rids] <- pmax(0, new_in[rids] - red)
  if (is_dt) {
    data.table::set(result, j = "intake_dm_t", value = new_in)
  } else {
    result$intake_dm_t <- new_in
  }
  pos <- red > 1e-9
  if (!any(pos)) {
    return(result)
  }
  additions <- .grass_sink_rows(result[rids[pos], , drop = FALSE], red[pos])
  out <- data.table::rbindlist(
    list(result, additions),
    use.names = TRUE,
    fill = TRUE
  )
  if (is_dt) out else .rf_dt_to_tibble(out)
}

.grass_sink_rows <- function(rows, reduction) {
  out <- if (data.table::is.data.table(rows)) {
    data.table::copy(rows)
  } else {
    data.table::setDT(as.list(rows))
  }
  n <- nrow(out)
  data.table::set(out, j = "intake_dm_t", value = reduction)
  data.table::set(out, j = "item_cbs_code", value = rep.int(NA_integer_, n))
  data.table::set(out, j = "feed_group", value = rep.int("grass", n))
  data.table::set(out, j = "feed_quality", value = rep.int("grass", n))
  data.table::set(
    out,
    j = "hierarchy_level",
    value = rep.int("6_grassland_unlimited", n)
  )
  data.table::set(out, j = "source_compartment", value = out$sub_territory)
  if ("avail_id" %in% names(out)) {
    data.table::set(out, j = "avail_id", value = rep.int(NA_integer_, n))
  }
  out[intake_dm_t > 1e-9]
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
  need_cols <- unique(c(
    keys,
    "demand_id",
    "year",
    "territory",
    "sub_territory",
    "livestock_category",
    "intake_dm_t"
  ))
  need_cols <- intersect(need_cols, names(result))
  p_list <- lapply(need_cols, function(col) result[[col]][p_idx])
  names(p_list) <- need_cols
  p_list$.rf_rid <- p_idx
  p_dt <- data.table::setDT(p_list)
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
  rids <- cut_dt$.rf_rid
  new_in <- result$intake_dm_t
  new_in[rids] <- pmax(0, new_in[rids] - cut_dt$reduction)
  if (data.table::is.data.table(result)) {
    data.table::set(result, j = "intake_dm_t", value = new_in)
  } else {
    result$intake_dm_t <- new_in
  }
  deficit <- NULL
  if (return_deficit) {
    deficit <- cut_dt[,
      .(
        demand_id,
        year,
        territory,
        sub_territory,
        livestock_category,
        reduction
      )
    ]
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
  if (nrow(leftover) == 0L) {
    return(result)
  }
  is_dt <- data.table::is.data.table(result)
  def_dt <- if (data.table::is.data.table(deficit)) {
    data.table::copy(deficit)
  } else {
    data.table::as.data.table(deficit)
  }
  fill <- leftover[def_dt, on = c("year", "territory")]
  fill <- .net_barred_leftover(fill, live_avail, exclusions)
  fill[, leftover := data.table::fcoalesce(leftover, 0)]
  fill[,
    terr_deficit := sum(reduction, na.rm = TRUE),
    by = c("year", "territory")
  ]
  fill[,
    substitute := data.table::fifelse(
      terr_deficit > 0,
      reduction / terr_deficit * pmin(leftover, terr_deficit),
      0
    )
  ]
  fill <- fill[substitute > 1e-9]
  if (nrow(fill) == 0L) {
    return(result)
  }
  out <- data.table::rbindlist(
    list(result, .grass_substitute_rows(fill)),
    use.names = TRUE,
    fill = TRUE
  )
  if (is_dt) out else .rf_dt_to_tibble(out)
}

# Leftover (unallocated) non-grass availability per polity (year, territory).
# The prepared availability already carries `territory`, so it is grouped
# directly (no sub_territory -> territory remapping needed).
.leftover_nongrass <- function(live_avail) {
  empty <- data.table::data.table(
    year = integer(),
    territory = character(),
    leftover = numeric()
  )
  if (is.null(live_avail) || nrow(live_avail) == 0L) {
    return(empty)
  }
  keep <- which(
    !is.na(live_avail$feed_quality) &
      live_avail$feed_quality != "grass" &
      !is.na(live_avail$avail_remaining) &
      live_avail$avail_remaining > 1e-9
  )
  if (length(keep) == 0L) {
    return(empty)
  }
  dt <- data.table::setDT(list(
    year = live_avail$year[keep],
    territory = as.character(live_avail$territory[keep]),
    .rf_v = as.numeric(live_avail$avail_remaining[keep])
  ))
  dt[, .(leftover = sum(.rf_v, na.rm = TRUE)), by = c("year", "territory")]
}

# Build the substitution intake rows that fill part of the grass deficit.
.grass_substitute_rows <- function(fill) {
  n <- nrow(fill)
  data.table::setDT(list(
    demand_id = fill$demand_id,
    year = fill$year,
    territory = fill$territory,
    sub_territory = fill$sub_territory,
    livestock_category = fill$livestock_category,
    item_cbs_code = rep.int(NA_integer_, n),
    feed_group = rep.int("substitute", n),
    feed_quality = rep.int("substitute", n),
    intake_dm_t = fill$substitute,
    hierarchy_level = rep.int("7_grass_deficit_substitute", n),
    requested_item = rep.int(NA_integer_, n),
    source_compartment = fill$sub_territory,
    avail_id = rep.int(NA_integer_, n)
  ))
}

# Diagnose polities pushed below maintenance: total intake < demand x
# maintenance_share. `maintenance_share` is a scalar fraction or a tibble
# (livestock_category, maintenance_share). Returns the over-stocked demand rows.
.grass_deficit_diagnosis <- function(result, demand, maintenance_share) {
  if (nrow(result) == 0L || nrow(demand) == 0L) {
    return(tibble::tibble(
      demand_id = integer(),
      livestock_category = character(),
      demand_dm_t = numeric(),
      maintenance_dm_t = numeric(),
      intake_dm_t = numeric()
    ))
  }
  agg <- .rf_sum_by_id(result$intake_dm_t, result$demand_id)
  idx <- match(agg$.rf_id, demand$demand_id)
  hit <- !is.na(idx)
  if (!any(hit)) {
    return(tibble::tibble(
      demand_id = integer(),
      livestock_category = character(),
      demand_dm_t = numeric(),
      maintenance_dm_t = numeric(),
      intake_dm_t = numeric()
    ))
  }
  ids <- agg$.rf_id[hit]
  intake <- agg$.rf_s[hit]
  d_idx <- idx[hit]
  lc <- demand$livestock_category[d_idx]
  dm <- as.numeric(demand$demand_dm_t[d_idx])
  ms <- if (is.numeric(maintenance_share) && length(maintenance_share) == 1L) {
    rep(as.numeric(maintenance_share), length(ids))
  } else {
    ms_tbl <- tibble::as_tibble(maintenance_share)
    m_i <- data.table::chmatch(
      as.character(lc),
      as.character(ms_tbl$livestock_category)
    )
    data.table::fcoalesce(as.numeric(ms_tbl$maintenance_share[m_i]), 0)
  }
  maint <- dm * ms
  below <- !is.na(intake) & !is.na(maint) & intake < maint - 1e-9
  tibble::new_tibble(
    list(
      demand_id = ids[below],
      livestock_category = lc[below],
      demand_dm_t = dm[below],
      maintenance_dm_t = maint[below],
      intake_dm_t = intake[below]
    ),
    nrow = sum(below)
  )
}

.grass_avail_terr_col <- function(ga) {
  cands <- c("territory", "polity_code", "reporting_polity_code")
  hits <- cands[rlang::has_name(ga, cands)]
  if (length(hits) == 0L) {
    return(NULL)
  }
  hits[[1L]]
}

.resolve_grass_terr <- function(ga) {
  terr_col <- .grass_avail_terr_col(ga)
  if (is.null(terr_col) || identical(terr_col, "territory")) {
    return(ga)
  }
  ga <- .ensure_polity_key(ga)
  ga$territory <- ga$polity_code
  ga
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
  if (!is.null(.grass_avail_terr_col(ga))) {
    c("year", "territory", "sub_territory")
  } else {
    c("year", "sub_territory")
  }
}

# Normalise supplied grass availability to (keys, grass_avail_dm_t), where keys
# is the cap grain from `.grass_cap_keys` (per territory or per sub_territory).
.grass_avail_keyed <- function(grass_availability, keys) {
  ga <- .resolve_grass_terr(grass_availability)
  cols <- vector("list", length(keys) + 1L)
  names(cols) <- c(keys, ".rf_v")
  for (k in keys) {
    cols[[k]] <- if (k %in% c("territory", "sub_territory")) {
      as.character(ga[[k]])
    } else {
      ga[[k]]
    }
  }
  cols[[".rf_v"]] <- as.numeric(ga$grass_avail_dm_t)
  dt <- data.table::setDT(cols)
  dt[, .(grass_avail_dm_t = sum(.rf_v, na.rm = TRUE)), by = keys]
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
  caps <- caps |>
    dplyr::transmute(
      livestock_category = as.character(livestock_category),
      var = as.character(var),
      var_value = as.character(var_value),
      max_intake_share = pmin(pmax(max_intake_share, 0), 1)
    ) |>
    dplyr::filter(is.finite(max_intake_share))
  item_mask <- !is.na(caps$var) & caps$var == "item_cbs_code"
  if (any(item_mask)) {
    raw_vals <- caps$var_value[item_mask]
    num_vals <- suppressWarnings(as.numeric(raw_vals))
    int_vals <- suppressWarnings(as.integer(num_vals))
    bad <- is.na(raw_vals) |
      is.na(num_vals) |
      !is.finite(num_vals) |
      num_vals != floor(num_vals) |
      is.na(int_vals)
    if (any(bad)) {
      bad_vals <- unique(raw_vals[bad])
      cli::cli_abort(
        c(
          "{.arg max_intake_share} has non-integer {.field var_value} for \\
           {.val item_cbs_code}: {.val {bad_vals}}.",
          i = "Rows with {.code var == \"item_cbs_code\"} must supply valid \\
               integer item codes."
        ),
        class = "whep_invalid_max_intake_share"
      )
    }
  }
  caps |>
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
  if (nrow(caps) == 0L) {
    return(result)
  }
  is_dt <- data.table::is.data.table(result)
  r_dt <- if (is_dt) result else data.table::setDT(as.list(result))
  by_lc <- c("year", "territory", "sub_territory", "livestock_category")
  pre_in <- r_dt$intake_dm_t
  totals_dt <- r_dt[, .(total_dm = sum(intake_dm_t, na.rm = TRUE)), by = by_lc]
  item_viol <- .item_cap_violations(r_dt, caps, totals_dt)
  qual_viol <- .quality_cap_violations(r_dt, caps, totals_dt)
  if (nrow(item_viol) == 0L && nrow(qual_viol) == 0L) {
    return(result)
  }
  r_dt <- .reduce_item_caps(r_dt, item_viol)
  if (nrow(item_viol) > 0L && nrow(qual_viol) > 0L) {
    qual_viol <- .refresh_quality_violations(r_dt, qual_viol)
  }
  r_dt <- .reduce_quality_caps(r_dt, qual_viol)
  freed <- .freed_intake(r_dt, pre_in, by_lc)
  r_dt <- .reroute_freed_excess(
    r_dt,
    freed,
    live_avail,
    caps,
    exclusions
  )
  r_dt <- r_dt[intake_dm_t > 1e-9]
  if (is_dt) r_dt else .rf_dt_to_tibble(r_dt)
}

# Freed DM goes to the unlimited grassland sink unless grass itself is capped
# for the livestock; in that case it draws from remaining non-grass
# availability (priority order) and any leftover is dropped (the strict cap
# wins over conservation, matching the afsetools Phase-3 behaviour).
.reroute_freed_excess <- function(
  r_dt,
  freed,
  live_avail,
  caps,
  exclusions = NULL
) {
  if (nrow(freed) == 0L) {
    return(r_dt)
  }
  by_lc <- c("year", "territory", "sub_territory", "livestock_category")
  donors <- r_dt[
    !duplicated(r_dt, by = by_lc),
    c(by_lc, "demand_id", "requested_item"),
    with = FALSE
  ]
  grass_capped_lc <- caps$livestock_category[
    !is.na(caps$var) &
      caps$var == "feed_quality" &
      !is.na(caps$var_value) &
      caps$var_value == "grass"
  ]
  is_capped <- freed$livestock_category %in% grass_capped_lc
  parts <- list(r_dt)
  if (any(!is_capped)) {
    g_rows <- .cap_grass_rows(donors, freed[!is_capped])
    if (nrow(g_rows) > 0L) {
      parts[[length(parts) + 1L]] <- g_rows
    }
  }
  if (any(is_capped)) {
    ng_rows <- .cap_nongrass_rows(
      donors,
      freed[is_capped],
      live_avail,
      exclusions
    )
    if (nrow(ng_rows) > 0L) {
      parts[[length(parts) + 1L]] <- ng_rows
    }
  }
  if (length(parts) == 1L) {
    return(r_dt)
  }
  data.table::rbindlist(parts, use.names = TRUE, fill = TRUE)
}

.strict_limit <- function(other_dm, max_share) {
  data.table::fifelse(
    max_share >= 1 - 1e-9,
    Inf,
    other_dm * max_share / pmax(1 - max_share, 1e-9)
  )
}

.item_cap_violations <- function(r_dt, caps, totals_dt) {
  item_caps <- caps[
    !is.na(caps$var) & caps$var == "item_cbs_code",
    ,
    drop = FALSE
  ]
  if (nrow(item_caps) == 0L) {
    return(.empty_viol("item_cbs_code"))
  }
  item_caps$item_cbs_code <- suppressWarnings(as.integer(item_caps$var_value))
  item_caps <- item_caps[!is.na(item_caps$item_cbs_code), , drop = FALSE]
  if (nrow(item_caps) == 0L) {
    return(.empty_viol("item_cbs_code"))
  }
  sub_dt <- r_dt[
    !is.na(item_cbs_code) &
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
  qual_caps <- caps[
    !is.na(caps$var) & caps$var == "feed_quality",
    ,
    drop = FALSE
  ]
  if (nrow(qual_caps) == 0L) {
    return(.empty_viol("feed_quality"))
  }
  qual_caps$feed_quality <- qual_caps$var_value
  qual_caps <- qual_caps[!is.na(qual_caps$feed_quality), , drop = FALSE]
  if (nrow(qual_caps) == 0L) {
    return(.empty_viol("feed_quality"))
  }
  sub_dt <- r_dt[
    !is.na(feed_quality) &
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
    return(grouped_dt)
  }
  by_lc <- c("year", "territory", "sub_territory", "livestock_category")
  out <- totals_dt[grouped_dt, on = by_lc]
  out[is.na(total_dm), total_dm := 0]
  out[, `:=`(
    other_dm = total_dm - group_dm,
    limit_dm = .strict_limit(total_dm - group_dm, max_intake_share)
  )]
  out[, excess := group_dm - limit_dm]
  out[is.finite(excess) & excess > 1e-6]
}

.empty_viol <- function(key) {
  base <- data.table::data.table(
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

.reduce_item_caps <- function(r_dt, viol) {
  if (nrow(viol) == 0L) {
    return(r_dt)
  }
  .reduce_by_key(
    r_dt,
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

.reduce_quality_caps <- function(r_dt, viol) {
  if (nrow(viol) == 0L) {
    return(r_dt)
  }
  .reduce_by_key(
    r_dt,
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

.reduce_by_key <- function(r_dt, viol, keys) {
  v_dt <- viol[, c(keys, "group_dm", "excess"), with = FALSE]
  v_dt[, .rf_sh := pmax(0, (group_dm - excess) / group_dm)]
  fac <- v_dt[r_dt, on = keys, .rf_sh]
  hit <- which(!is.na(fac))
  if (length(hit) > 0L) {
    new_in <- r_dt$intake_dm_t
    new_in[hit] <- new_in[hit] * fac[hit]
    data.table::set(r_dt, j = "intake_dm_t", value = new_in)
  }
  r_dt
}

.refresh_quality_violations <- function(r_dt, qual_viol) {
  keys <- c(
    "year",
    "territory",
    "sub_territory",
    "livestock_category",
    "feed_quality"
  )
  sub_dt <- r_dt[
    livestock_category %in%
      qual_viol$livestock_category &
      feed_quality %in% qual_viol$feed_quality
  ]
  grp <- sub_dt[, .(group_dm = sum(intake_dm_t, na.rm = TRUE)), by = keys]
  out <- grp[
    qual_viol[, c(keys, "limit_dm"), with = FALSE],
    on = keys
  ]
  out[is.na(group_dm), group_dm := 0]
  out[, excess := group_dm - limit_dm]
  out[is.finite(excess) & excess > 1e-6]
}

.freed_intake <- function(r_dt, pre_in, by_lc) {
  delta <- pmax(0, pre_in - r_dt$intake_dm_t)
  pos <- which(!is.na(delta) & delta > 0)
  if (length(pos) == 0L) {
    return(data.table::data.table(
      year = integer(),
      territory = character(),
      sub_territory = character(),
      livestock_category = character(),
      total_excess = numeric()
    ))
  }
  dt <- data.table::setDT(list(
    year = r_dt$year[pos],
    territory = r_dt$territory[pos],
    sub_territory = r_dt$sub_territory[pos],
    livestock_category = r_dt$livestock_category[pos],
    .rf_v = delta[pos]
  ))
  agg <- dt[, .(total_excess = sum(.rf_v, na.rm = TRUE)), by = by_lc]
  agg[total_excess > 1e-9]
}

.cap_grass_rows <- function(donors, freed) {
  if (nrow(freed) == 0L) {
    return(.empty_alloc())
  }
  by_lc <- c("year", "territory", "sub_territory", "livestock_category")
  m <- donors[freed, on = by_lc, nomatch = NULL]
  n <- nrow(m)
  if (n == 0L) {
    return(.empty_alloc())
  }
  data.table::setDT(list(
    demand_id = m$demand_id,
    year = m$year,
    territory = m$territory,
    sub_territory = m$sub_territory,
    livestock_category = m$livestock_category,
    item_cbs_code = rep.int(NA_integer_, n),
    feed_group = rep.int("grass", n),
    feed_quality = rep.int("grass", n),
    intake_dm_t = m$total_excess,
    hierarchy_level = rep.int("6_grassland_unlimited", n),
    requested_item = m$requested_item,
    source_compartment = m$sub_territory,
    avail_id = rep.int(NA_integer_, n)
  ))
}

# Route freed DM to remaining non-grass availability within the same
# compartment, priority order, capped by what is left; leftover is dropped.
.cap_nongrass_rows <- function(
  donors,
  freed,
  live_avail,
  exclusions = NULL
) {
  if (nrow(freed) == 0L) {
    return(.empty_alloc())
  }
  keep <- which(
    !is.na(live_avail$feed_quality) &
      live_avail$feed_quality != "grass" &
      live_avail$feed_quality != "zoot_fixed" &
      !is.na(live_avail$avail_remaining) &
      live_avail$avail_remaining > 1e-9
  )
  if (length(keep) == 0L) {
    return(.empty_alloc())
  }
  supply <- data.table::setDT(list(
    year = live_avail$year[keep],
    territory = live_avail$territory[keep],
    avail_id = live_avail$avail_id[keep],
    item_cbs_code = live_avail$item_cbs_code[keep],
    feed_group = live_avail$feed_group[keep],
    feed_quality = live_avail$feed_quality[keep],
    avail_remaining = as.numeric(live_avail$avail_remaining[keep]),
    rank = .feed_quality_rank(live_avail$feed_quality[keep])
  ))
  matched <- .match_nongrass_supply(freed, supply, exclusions)
  .nongrass_alloc_rows(matched, donors)
}

.match_nongrass_supply <- function(freed, supply, exclusions = NULL) {
  if (nrow(freed) == 0L || nrow(supply) == 0L) {
    return(supply[0L])
  }
  f_dt <- data.table::copy(freed)
  f_dt[, .rf_id := seq_len(.N)]
  s_dt <- data.table::copy(supply)
  data.table::setorderv(
    s_dt,
    c("year", "territory", "rank", "avail_id"),
    na.last = TRUE
  )
  s_dt[, .rf_pos := seq_len(.N), by = c("year", "territory")]
  m <- s_dt[
    f_dt,
    on = c("year", "territory"),
    allow.cartesian = TRUE,
    nomatch = NULL
  ]
  if (nrow(m) == 0L) {
    return(m)
  }
  m <- .drop_barred(m, exclusions)
  if (nrow(m) == 0L) {
    return(m)
  }
  alloc <- .allocate_nongrass_slots(m, as.numeric(f_dt$total_excess))
  m[, .rf_v := alloc]
  m[.rf_v > 1e-9]
}

.allocate_nongrass_slots <- function(m, rem) {
  n_m <- nrow(m)
  alloc <- numeric(n_m)
  idx_by_pos <- split(seq_len(n_m), m$.rf_pos)
  for (idx in idx_by_pos) {
    b_k <- m$.rf_id[idx]
    need_k <- rem[b_k]
    act <- need_k > 1e-9
    if (!any(act)) {
      next
    }
    idx_a <- idx[act]
    b_a <- b_k[act]
    need_a <- need_k[act]
    aid_a <- m$avail_id[idx_a]
    tot_dt <- .rf_sum_by_id(need_a, aid_a)
    tot_a <- tot_dt$.rf_s[match(aid_a, tot_dt$.rf_id)]
    sup_a <- pmax(0, data.table::fcoalesce(m$avail_remaining[idx_a], 0))
    take <- need_a * pmin(1, sup_a / tot_a)
    alloc[idx_a] <- take
    rem[b_a] <- pmax(0, need_a - take)
  }
  alloc
}

.nongrass_alloc_rows <- function(matched, donors) {
  if (nrow(matched) == 0L) {
    return(.empty_alloc())
  }
  by_lc <- c("year", "territory", "sub_territory", "livestock_category")
  m <- donors[matched, on = by_lc, nomatch = NULL]
  n <- nrow(m)
  if (n == 0L) {
    return(.empty_alloc())
  }
  data.table::setDT(list(
    demand_id = m$demand_id,
    year = m$year,
    territory = m$territory,
    sub_territory = m$sub_territory,
    livestock_category = m$livestock_category,
    item_cbs_code = m$item_cbs_code,
    feed_group = m$feed_group,
    feed_quality = m$feed_quality,
    intake_dm_t = m$.rf_v,
    hierarchy_level = rep.int("6_grassland_unlimited", n),
    requested_item = m$requested_item,
    source_compartment = m$sub_territory,
    avail_id = rep.int(NA_integer_, n)
  ))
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
.make_eligibility_part <- function(a_ids, barred, avail, demand = NULL) {
  d_ok <- if (length(barred) == 0L || is.null(demand)) {
    NULL
  } else {
    !(demand$livestock_category %in% barred)
  }
  list(
    avail_ids = a_ids,
    avail_prov_idx = a_ids[avail$feed_scale[a_ids] == "provincial"],
    avail_nat_idx = a_ids[avail$feed_scale[a_ids] == "national"],
    barred = barred,
    demand_ok = d_ok
  )
}

.eligibility_parts <- function(avail, exclusions, demand = NULL) {
  if (is.null(exclusions) || nrow(exclusions) == 0L) {
    return(list(.make_eligibility_part(
      avail$avail_id,
      character(),
      avail,
      demand
    )))
  }
  by_item <- split(exclusions$livestock_category, exclusions$item_cbs_code)
  item_codes <- as.integer(names(by_item))
  item_keys <- vapply(
    by_item,
    function(x) paste(sort(unique(x)), collapse = "\r"),
    character(1L),
    USE.NAMES = FALSE
  )
  m <- match(as.integer(avail$item_cbs_code), item_codes)
  part_key <- rep.int("", nrow(avail))
  hit <- !is.na(m)
  if (any(hit)) {
    part_key[hit] <- item_keys[m[hit]]
  }
  keys <- unique(part_key)
  keys <- c(sort(setdiff(keys, "")), intersect("", keys))
  lapply(keys, function(k) {
    .make_eligibility_part(
      avail$avail_id[part_key == k],
      if (k == "") character() else strsplit(k, "\r", fixed = TRUE)[[1L]],
      avail,
      demand
    )
  })
}

# Zero-copy eligibility dispatch for fast allocators that take `part` directly
# (precomputed `demand_ok` mask and `avail_*_idx` integer vectors).
.by_eligibility_fast <- function(state, demand, avail, parts, allocate, ...) {
  for (part in parts) {
    if (length(part$avail_ids) == 0L) {
      next
    }
    if (!any(state$avail_remaining[part$avail_ids] > 1e-9, na.rm = TRUE)) {
      next
    }
    state <- allocate(state, demand, avail, part, ...)
  }
  state
}

# Drop candidate (category, item) rows that the exclusions bar.
.drop_barred <- function(rows, exclusions) {
  if (is.null(exclusions) || nrow(exclusions) == 0L || nrow(rows) == 0L) {
    return(rows)
  }
  excl_dt <- data.table::setDT(list(
    livestock_category = as.character(exclusions$livestock_category),
    item_cbs_code = as.integer(exclusions$item_cbs_code)
  ))
  if (data.table::is.data.table(rows)) {
    if (!is.integer(rows$item_cbs_code)) {
      data.table::set(
        rows,
        j = "item_cbs_code",
        value = as.integer(rows$item_cbs_code)
      )
    }
    return(rows[!excl_dt, on = c("livestock_category", "item_cbs_code")])
  }
  dplyr::anti_join(
    rows,
    exclusions,
    by = c("livestock_category", "item_cbs_code")
  )
}

# Subtract, per deficit row, the leftover of items barred from its category.
.net_barred_leftover <- function(fill, live_avail, exclusions) {
  if (is.null(exclusions) || nrow(exclusions) == 0L || nrow(fill) == 0L) {
    return(fill)
  }
  keep <- which(
    !is.na(live_avail$feed_quality) &
      live_avail$feed_quality != "grass" &
      !is.na(live_avail$avail_remaining) &
      live_avail$avail_remaining > 1e-9
  )
  if (length(keep) == 0L) {
    return(fill)
  }
  la_dt <- data.table::setDT(list(
    year = live_avail$year[keep],
    territory = as.character(live_avail$territory[keep]),
    item_cbs_code = as.integer(live_avail$item_cbs_code[keep]),
    .rf_v = as.numeric(live_avail$avail_remaining[keep])
  ))
  excl_dt <- data.table::setDT(list(
    livestock_category = as.character(exclusions$livestock_category),
    item_cbs_code = as.integer(exclusions$item_cbs_code)
  ))
  joined <- la_dt[
    excl_dt,
    on = "item_cbs_code",
    allow.cartesian = TRUE,
    nomatch = NULL
  ]
  if (nrow(joined) == 0L) {
    return(fill)
  }
  barred <- joined[,
    .(barred_leftover = sum(.rf_v, na.rm = TRUE)),
    by = c("year", "territory", "livestock_category")
  ]
  bl <- barred[
    fill,
    on = c("year", "territory", "livestock_category"),
    barred_leftover
  ]
  hit <- !is.na(bl) & bl > 0
  if (any(hit)) {
    fill[, leftover := pmax(0, leftover - data.table::fcoalesce(bl, 0))]
  }
  fill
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
