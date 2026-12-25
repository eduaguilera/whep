# redistribute_feed-based feed-intake path (migration in progress).
#
# Plan: plans/2026-06-19-wire-redistribute-feed-migration. Three engines:
#   Engine 1 DEMAND   = a 3-method hybrid: IPCC Tier-2 energy for the 4 ruminant
#                       species it covers (Cattle, Buffalo, Sheep, Goats),
#                       Bouwman FCR for pigs/poultry (no Tier-2 energy model
#                       exists for monogastrics), Krausmann per-head for draft /
#                       other species.
#   Engine 2 MIX      = Bouwman dm_share (within-species feed_type split).
#   Engine 3 ALLOCATE = redistribute_feed() at 0.5-degree cell grain
#                       (territory = country, sub_territory = cell), with the
#                       grass ceiling/deficit cascade + the distance-decay
#                       feed-access buffer on the roughage trade.
#
# Both grains are wired. The national grain (Engines 1-3 + the Phase-6 reshape)
# is the package default (grain = "national", demand_tier = "ipcc") and runs in
# memory. The local grain (sub_territory = 0.5-degree cell) runs via
# build_feed_intake_local(), which chunks the per-cell allocation by year;
# get_feed_intake(grain = "local") redirects there. Local cell bridges operate
# natively on `(polity_code, year)`. Local coverage is then bounded only by
# the gridded inputs themselves: demand for a (territory, category) with no
# per-cell share is dropped from the local allocation and surfaced by a warning
# -- micro-states with no 0.5-degree land cell and geometry-less aggregates.

.build_redistribute_intake <- function(
  grain,
  demand_tier,
  feed_mode,
  production = NULL,
  cbs = NULL,
  years = NULL,
  feed_eligibility = "feed_table",
  residues = NULL,
  feed_loss = "wirsenius",
  format = c("redistribute", "cbs")
) {
  format <- rlang::arg_match(format)
  if (grain == "local") {
    cli::cli_abort(c(
      "Run the {.val local} grain with {.fn build_feed_intake_local}.",
      i = "It chunks the per-cell allocation by year (the full run is too large
        for one in-memory result): pass {.arg out_dir} to write per-year output
        to disk, or a small {.arg years} subset to return it in memory."
    ))
  }
  production <- .filter_years(
    production %||% get_primary_production(years = years),
    years
  )
  cbs <- .filter_years(cbs %||% get_wide_cbs(years = years), years)
  # The CBS residue feed is fresh matter of a crop mix; convert it with that
  # mix's own dry-matter content, not the item's single one (whep#1215).
  data <- .with_residue_kgdm(
    .feed_demand_data(),
    .filter_years(residues %||% get_primary_residues(), years),
    cbs = if (is.null(residues)) cbs
  )
  data$feed_loss <- feed_loss
  entered <- .feed_enter_legacy(production, cbs, data)
  engine <- .national_redistribute(
    entered$production,
    entered$cbs,
    demand_tier,
    entered$data,
    options = list(distribute_surplus = feed_mode == "scenario"),
    feed_eligibility = feed_eligibility
  )
  if (format == "redistribute") {
    if (!is.null(entered$legacy_map)) {
      return(.feed_exit_legacy_redist(
        engine$result,
        entered$legacy_map,
        attach_col = TRUE
      ))
    }
    return(.attach_redistribute_geo_col(engine$result))
  }
  out <- .reshape_redistribute_intake(
    engine$result,
    engine$code_shares,
    data = .reshape_data(entered$data$residue_kgdm)
  )
  .feed_exit_legacy_cbs(out, entered$legacy_map)
}

# Attach `polity_code` onto a canonical redistribute_feed() result so
# reporting-polity metadata can be attached while keeping every
# redistribute_feed() column intact for estimate_n_excretion().
.attach_redistribute_geo_col <- function(result) {
  out <- tibble::as_tibble(result)
  if (nrow(out) == 0L && !rlang::has_name(out, "territory")) {
    out <- .empty_redistribute_result()
  }
  out$polity_code <- as.character(out$territory)
  out
}

.is_pure_polity_frame <- function(df) {
  is.data.frame(df) &&
    !rlang::has_name(df, "area_code") &&
    (rlang::has_name(df, "polity_code") ||
      rlang::has_name(df, "reporting_polity_code"))
}

.is_legacy_area_frame <- function(df) {
  is.data.frame(df) &&
    rlang::has_name(df, "area_code") &&
    !rlang::has_name(df, "polity_code")
}

.ensure_residue_kgdm_polity <- function(residue_kgdm) {
  if (!is.data.frame(residue_kgdm)) {
    return(residue_kgdm)
  }
  if (
    rlang::has_name(residue_kgdm, "polity_code") &&
      !rlang::has_name(residue_kgdm, "area_code")
  ) {
    residue_kgdm$polity_code <- as.character(residue_kgdm$polity_code)
    return(residue_kgdm)
  }
  had_pol <- rlang::has_name(residue_kgdm, "polity_code") ||
    (rlang::has_name(residue_kgdm, "reporting_polity_code") &&
      !rlang::has_name(residue_kgdm, "area_code"))
  out <- .ensure_polity_key(residue_kgdm)
  if (rlang::has_name(out, "area_code")) {
    out$area_code <- NULL
  }
  out$polity_code <- as.character(out$polity_code)
  if (!had_pol) {
    out <- out[!is.na(out$polity_code), , drop = FALSE]
  }
  out
}

# Boundary-1 / Boundary-2 adapter for pre-Policy-11 external callers passing
# legacy `area_code` inputs without `polity_code`. Native `polity_code` callers
# bypass this with `legacy_map = NULL`; legacy callers resolve once at entry
# and run 100% on `polity_code` internally.
.feed_enter_legacy <- function(
  production,
  cbs = NULL,
  data = NULL,
  spatial = NULL
) {
  pure <- .is_pure_polity_frame(production) || .is_pure_polity_frame(cbs)
  is_legacy <- !pure &&
    (.is_legacy_area_frame(production) || .is_legacy_area_frame(cbs))
  if (is.list(data) && is.data.frame(data$residue_kgdm)) {
    data$residue_kgdm <- .ensure_residue_kgdm_polity(data$residue_kgdm)
  }
  if (!is_legacy) {
    if (is.data.frame(production)) {
      production <- .feed_ensure_polity(production)
    }
    if (is.data.frame(cbs)) {
      cbs <- .feed_ensure_polity(cbs)
    }
    return(list(
      production = production,
      cbs = cbs,
      data = data,
      spatial = spatial,
      legacy_map = NULL
    ))
  }
  map_parts <- list()
  if (is.data.frame(production)) {
    resolved <- .ensure_polity_key(production)
    if (rlang::has_name(resolved, "area_code")) {
      map_parts[[length(map_parts) + 1L]] <- .legacy_key_pairs(resolved)
      resolved$area_code <- NULL
    }
    resolved$polity_code <- as.character(resolved$polity_code)
    production <- resolved
  }
  if (is.data.frame(cbs)) {
    resolved <- .ensure_polity_key(cbs)
    if (rlang::has_name(resolved, "area_code")) {
      map_parts[[length(map_parts) + 1L]] <- .legacy_key_pairs(resolved)
      resolved$area_code <- NULL
    }
    resolved$polity_code <- as.character(resolved$polity_code)
    cbs <- resolved
  }
  legacy_map <- if (length(map_parts) > 0L) {
    combined <- dplyr::bind_rows(map_parts)
    if (nrow(combined) > 0L) {
      key <- paste0(combined$year, "\r", combined$polity_code)
      combined[!duplicated(key), , drop = FALSE]
    } else {
      combined
    }
  } else {
    tibble::tibble(
      year = integer(),
      polity_code = character(),
      area_code = integer()
    )
  }
  if (!is.null(spatial)) {
    spatial <- .feed_enter_legacy_spatial(spatial, legacy_map)
  }
  list(
    production = production,
    cbs = cbs,
    data = data,
    spatial = spatial,
    legacy_map = legacy_map
  )
}

.legacy_key_pairs <- function(df) {
  if (nrow(df) == 0L || !rlang::has_name(df, "year")) {
    return(tibble::tibble(
      year = integer(),
      polity_code = character(),
      area_code = integer()
    ))
  }
  yr <- as.integer(df$year)
  pol <- as.character(df$polity_code)
  ac <- as.integer(df$area_code)
  ok <- !is.na(yr) & !is.na(pol) & !is.na(ac)
  if (!any(ok)) {
    return(tibble::tibble(
      year = integer(),
      polity_code = character(),
      area_code = integer()
    ))
  }
  yr <- yr[ok]
  pol <- pol[ok]
  ac <- ac[ok]
  key <- paste0(yr, "\r", pol)
  keep <- !duplicated(key)
  tibble::tibble(year = yr[keep], polity_code = pol[keep], area_code = ac[keep])
}

.feed_enter_legacy_spatial <- function(spatial, legacy_map) {
  if (is.null(legacy_map) || nrow(legacy_map) == 0L || !is.list(spatial)) {
    return(spatial)
  }
  a_key <- paste0(legacy_map$year, "\r", legacy_map$area_code)
  for (slot in c("cell_shares", "grass_avail")) {
    tbl <- spatial[[slot]]
    if (
      is.data.frame(tbl) &&
        nrow(tbl) > 0L &&
        all(rlang::has_name(tbl, c("year", "territory")))
    ) {
      t_key <- paste0(as.integer(tbl$year), "\r", as.character(tbl$territory))
      idx <- data.table::chmatch(t_key, a_key)
      hit <- !is.na(idx)
      if (any(hit)) {
        tbl$territory <- as.character(tbl$territory)
        tbl$territory[hit] <- legacy_map$polity_code[idx[hit]]
        spatial[[slot]] <- tbl
      }
    }
  }
  spatial
}

.feed_exit_legacy_cbs <- function(df, legacy_map) {
  if (is.null(legacy_map) || !rlang::has_name(df, "polity_code")) {
    return(df)
  }
  nms <- names(df)
  pos <- match("polity_code", nms)
  ac <- if (nrow(df) == 0L || nrow(legacy_map) == 0L) {
    rep(NA_integer_, nrow(df))
  } else {
    idx <- data.table::chmatch(
      paste0(as.integer(df$year), "\r", as.character(df$polity_code)),
      paste0(legacy_map$year, "\r", legacy_map$polity_code)
    )
    legacy_map$area_code[idx]
  }
  cols <- as.list(df)
  cols[[pos]] <- ac
  names(cols)[pos] <- "area_code"
  whep_carry_access(tibble::new_tibble(cols, nrow = nrow(df)), df)
}

.feed_exit_legacy_redist <- function(result, legacy_map, attach_col = FALSE) {
  if (is.null(legacy_map)) {
    if (attach_col) {
      return(.attach_redistribute_geo_col(result))
    }
    return(result)
  }
  out <- tibble::as_tibble(result)
  if (nrow(out) == 0L && !rlang::has_name(out, "territory")) {
    out <- .empty_redistribute_result()
  }
  ac <- if (nrow(out) == 0L || nrow(legacy_map) == 0L) {
    rep(NA_integer_, nrow(out))
  } else {
    idx <- data.table::chmatch(
      paste0(as.integer(out$year), "\r", as.character(out$territory)),
      paste0(legacy_map$year, "\r", legacy_map$polity_code)
    )
    legacy_map$area_code[idx]
  }
  hit <- !is.na(ac)
  if (any(hit)) {
    out$territory <- as.character(out$territory)
    out$territory[hit] <- as.character(ac[hit])
  }
  if (attach_col) {
    out$area_code <- ac
    out$polity_code <- NULL
  }
  out
}

#' Build local (per-cell) feed intake, chunked by year.
#'
#' @description
#' Runs the `redistribute_feed` local path (0.5-degree cell grain) one year
#' at a time, so the per-cell allocation stays within memory and the full
#' multi-year run is restartable. By default it sources pinned LPJmL-derived
#' grass availability and pinned gridded livestock inputs. Pass `run_dir`,
#' `grass_availability`, `grass_availability_path`, or `input_dir` to use
#' custom local inputs instead.
#'
#' @param years Integer vector of years to build. Default `NULL` builds every
#'   year present in the production data.
#' @param out_dir Directory to write per-year `feed_intake_local_<year>`
#'   parquet files to. If `NULL`, the bound result is returned in memory (only
#'   practical for a few years).
#' @param demand_tier Demand-estimation tier, `"ipcc"` (default) or `"fcr"`.
#' @param feed_mode Whether to distribute surplus feed availability.
#'   `"historical"` (default) suppresses the surplus-distribution pass: the CBS
#'   feed element is treated as realised consumption, so leftover availability is
#'   not dumped onto variable-demand livestock (which would inflate non-grass
#'   intake). `"scenario"` distributes the surplus.
#' @param overwrite Re-run years whose output file already exists. Default
#'   `FALSE` skips them so the batch is restartable.
#' @param example If `TRUE`, return a small example output without sourcing the
#'   remote and gridded data. Default is `FALSE`.
#' @param run_dir Optional path to a finished local LPJmL output directory
#'   holding `pft_npp.nc` and `cftfrac.nc`. If `NULL`, pinned grass availability
#'   is used unless `grass_availability` or `grass_availability_path` is
#'   supplied.
#' @param input_dir Optional directory holding locally prepared spatialization
#'   inputs. If `NULL`, pinned gridded livestock/spatial inputs are used.
#' @param grass_availability Optional already-derived grass availability
#'   tibble/data frame passed to [build_grass_availability_lpjml()].
#' @param grass_availability_path Optional path to an already-derived grass
#'   availability artifact passed to [build_grass_availability_lpjml()].
#' @param feed_eligibility Which feeds each livestock category may receive.
#'   `"feed_table"` (default) follows `feed_taxonomy`: an item with a grazer
#'   feed type but no granivore feed type (straw and green fodder) is fibrous
#'   roughage that pigs and poultry do not eat, so it is never allocated to
#'   them, at any allocation level. Granivore demand that the feeds they may
#'   eat cannot cover stays unmet rather than being filled with roughage.
#'   `"none"` lets any category receive any item (the behaviour before
#'   whep#1218), for sensitivity analysis.
#' @param grass_shortage How to handle cellular grass demand that remains unmet
#'   after own-cell capping and immediate-neighbour border grazing (whep#1864).
#'   Recorded in `method_grass_shortage`:
#'   - `"drop"` (default): keep the own-cell plus neighbour-grazing ceiling;
#'     any remaining unmet grass demand stays dropped (legacy behaviour).
#'   - `"polity_room"`: meet remaining unmet grass demand from unused grass in
#'     other cells of the same polity, weighted proportionally to each cell's
#'     remaining spare grass (booked on donor cells as `9_grass_polity_room`,
#'     strictly conserving polity grass availability and never crossing
#'     borders).
#'   - `"polity_room_and_beyond"`: apply `"polity_room"` first, then book any
#'     still-unmet grass demand on the animals' own cells as separate
#'     `10_grass_beyond_estimate` rows so total local intake matches the
#'     national run while keeping the beyond-estimate gap visible.
#' @param format Output schema to return:
#'   - `"cbs"` (default): the reshaped per-animal Commodity Balance Sheet view
#'     plus `sub_territory` (0.5-degree cell) and `method_grass_shortage`.
#'   - `"redistribute"`: the canonical [redistribute_feed()] per-cell schema
#'     carrying `hierarchy_level` (including `9_grass_polity_room` and
#'     `10_grass_beyond_estimate` when selected) and `method_grass_shortage`.
#' @inheritParams get_feed_intake
#'
#' @returns
#' When `out_dir` is `NULL`, a tibble in the requested `format` (`"cbs"` by
#' default, carrying `sub_territory` and `method_grass_shortage`; or
#' `"redistribute"` carrying `hierarchy_level` and `method_grass_shortage`).
#' Otherwise, invisibly, the written file paths.
#'
#' @inheritSection whep_polity_columns Polity columns
#'
#' @export
#'
#' @examples
#' build_feed_intake_local(example = TRUE)
#' build_feed_intake_local(example = TRUE, format = "redistribute")
build_feed_intake_local <- function(
  years = NULL,
  out_dir = NULL,
  demand_tier = c("ipcc", "fcr"),
  feed_mode = c("historical", "scenario"),
  overwrite = FALSE,
  example = FALSE,
  run_dir = NULL,
  input_dir = NULL,
  grass_availability = NULL,
  grass_availability_path = NULL,
  feed_eligibility = c("feed_table", "none"),
  feed_loss = c("wirsenius", "flat", "none"),
  grass_shortage = c("drop", "polity_room", "polity_room_and_beyond"),
  format = c("cbs", "redistribute")
) {
  demand_tier <- rlang::arg_match(demand_tier)
  feed_mode <- rlang::arg_match(feed_mode)
  feed_eligibility <- rlang::arg_match(feed_eligibility)
  feed_loss <- rlang::arg_match(feed_loss)
  grass_shortage <- rlang::arg_match(grass_shortage)
  format <- rlang::arg_match(format)
  if (example) {
    return(.example_local_intake(format = format))
  }
  ctx <- .local_run_context(
    demand_tier,
    feed_mode,
    run_dir = run_dir,
    input_dir = input_dir,
    grass_availability = grass_availability,
    grass_availability_path = grass_availability_path,
    grass_shortage = grass_shortage
  )
  ctx$feed_eligibility <- feed_eligibility
  ctx$data$feed_loss <- feed_loss
  ctx$grass_shortage <- grass_shortage
  ctx$format <- format
  years <- .resolve_local_years(years, ctx$production)
  if (is.list(ctx$paths)) {
    ctx$paths$years <- years
  }
  if (is.null(out_dir)) {
    return(.bind_local_years(years, ctx))
  }
  .write_local_years(years, ctx, out_dir, overwrite)
}

#' Build livestock feed demand.
#'
#' @description
#' Estimate the dry-matter feed demand of each livestock category: the first
#' stage of [get_feed_intake()], exposed on its own. Demand is national, per
#' `(year, polity_code, livestock_category)`, and is computed before any
#' matching against feed supply, so it can be audited or reused (for example in
#' land or nitrogen footprints) independently of the allocation.
#'
#' @param demand_tier Demand-estimation tier. `"ipcc"` (default) uses the IPCC
#'   Tier-2 energy model for the ruminant species, Bouwman feed-conversion ratios
#'   for pigs and poultry, and Krausmann per-head intake for draft and other
#'   species. `"fcr"` uses the Bouwman / Krausmann magnitude for every species.
#'   The method actually used for each row is recorded in `method_demand`.
#' @param by Output grain. `"category"` (default) returns the per-livestock
#'   category demand. `"feed_type"` splits it across feed types and returns the
#'   `feed_demand` table that [redistribute_feed()] consumes, so the two compose:
#'   `build_feed_demand(by = "feed_type") |> redistribute_feed(feed_avail)`.
#' @param region_fallback How to give a Bouwman feed region to a reporting
#'   bucket the crosswalk leaves without one. `"member_mix"` (default) splits
#'   Rest of World (`ROW-1850-2025` / legacy bucket 999) across the Bouwman
#'   regions of the 62 reporting areas folded into it, weighted by the livestock
#'   those members carry. `"none"` leaves the bucket unmapped, which drops its
#'   whole feed demand from the feed-type mix; that was the behaviour before
#'   whep#467 and is kept selectable for comparison. Neither value affects any
#'   bucket the crosswalk already resolves.
#' @param example If `TRUE`, return a small example output without downloading
#'   remote data. Default is `FALSE`.
#'
#' @returns
#' With `by = "category"`, a tibble with one row per
#' `(year, polity_code, livestock_category)` (or legacy numeric key):
#' - `year`: The year of the demand.
#' - `polity_code`: The historical polity identifier (legacy callers keyed by
#'    FAOSTAT country code receive that key alongside reporting polity columns).
#' - `livestock_category`: The feed-demand grouping of livestock (e.g.
#'    `Cattle_milk`, `Cattle_meat`, `Pigs`, `Poultry`).
#' - `demand_dm_t`: Dry-matter feed demand in tonnes.
#' - `method_demand`: The demand method(s) used, e.g. `ipcc_tier2_energy`,
#'    `bouwman_fcr` or `krausmann_per_head` (a `+`-joined set for a mixed
#'    category whose animals used different methods).
#'
#' plus the polity columns below.
#'
#' With `by = "feed_type"`, the demand split across feed types as the
#' [redistribute_feed()] `feed_demand` contract: `year`, `territory`,
#' `sub_territory`, `livestock_category`, `item_cbs_code`, `feed_group`,
#' `feed_quality`, `demand_dm_t`, `fixed_demand`. That grain is keyed by
#' `territory` alone, so it carries no separate polity metadata columns.
#'
#' @inheritSection whep_polity_columns Polity columns
#'
#' @export
#'
#' @examples
#' build_feed_demand(example = TRUE)
#' build_feed_demand(example = TRUE, by = "feed_type")
build_feed_demand <- function(
  demand_tier = c("ipcc", "fcr"),
  by = c("category", "feed_type"),
  region_fallback = c("member_mix", "none"),
  example = FALSE
) {
  by <- rlang::arg_match(by)
  if (example) {
    return(.example_build_feed_demand(by))
  }
  demand_tier <- rlang::arg_match(demand_tier)
  region_fallback <- rlang::arg_match(region_fallback)
  data <- .feed_demand_data(region_fallback)
  entered <- .feed_enter_legacy(get_primary_production(), data = data)
  total <- .build_feed_demand_total(
    entered$production,
    demand_tier,
    entered$data
  )
  if (by == "category") {
    out <- .feed_exit_legacy_cbs(total, entered$legacy_map)
    return(.add_reporting_polity_columns(out))
  }
  mix <- .build_feed_mix(total, entered$data)
  .feed_exit_legacy_redist(mix, entered$legacy_map)
}

# Shared per-run context (configured paths + the once-fetched, normalised
# production / CBS / coefficient data), grouped so the per-year helpers take few
# arguments.
#
# `production` and `cbs` default to the full pins; a caller that has already
# read them for its own years (the gridded nitrogen balance) passes them in
# rather than paying for a second, all-years read.
.local_run_context <- function(
  demand_tier,
  feed_mode,
  run_dir = NULL,
  input_dir = NULL,
  grass_availability = NULL,
  grass_availability_path = NULL,
  production = NULL,
  cbs = NULL,
  grass_shortage = "drop"
) {
  grass_shortage <- rlang::arg_match(
    grass_shortage,
    .grass_shortage_methods()
  )
  cbs <- cbs %||% get_wide_cbs()
  prod_raw <- production %||% get_primary_production()
  data <- .with_residue_kgdm(
    .feed_demand_data(),
    get_primary_residues(),
    cbs = cbs
  )
  entered <- .feed_enter_legacy(prod_raw, cbs, data)
  prod_norm <- .normalise_feed_primary(entered$production)
  cbs_norm <- .normalise_feed_cbs(entered$cbs)
  prod_years <- if (rlang::has_name(prod_norm, "year")) {
    sort(unique(as.integer(prod_norm$year)))
  }
  list(
    paths = .local_paths(
      run_dir = run_dir,
      input_dir = input_dir,
      grass_availability = grass_availability,
      grass_availability_path = grass_availability_path,
      years = prod_years
    ),
    production = prod_norm,
    cbs = cbs_norm,
    prod_by_year = .split_by_int_year(prod_norm),
    cbs_by_year = .split_by_int_year(cbs_norm),
    data = entered$data,
    legacy_map = entered$legacy_map,
    demand_tier = demand_tier,
    feed_mode = feed_mode,
    grass_shortage = grass_shortage,
    grass_border_allowance = .local_intake_defaults()$grass_border_allowance
  )
}

.split_by_int_year <- function(df) {
  if (is.null(df) || nrow(df) == 0L || !rlang::has_name(df, "year")) {
    return(list())
  }
  split(df, as.integer(df$year))
}

.slice_local_year <- function(ctx, field, cache_field, yr) {
  by_yr <- ctx[[cache_field]]
  if (!is.null(by_yr)) {
    hit <- by_yr[[as.character(as.integer(yr))]]
    if (!is.null(hit)) {
      return(hit)
    }
    return(ctx[[field]][0L, , drop = FALSE])
  }
  dplyr::filter(ctx[[field]], as.integer(.data$year) == yr)
}

# The local grain's engine settings that no argument exposes, owned here once
# so every caller of the local engine runs it the same way.
#
# grass_border_allowance: border-strip ratio (grazing range / cell width,
# ~ 5 km / 55 km), the share of a deficit cell's animals that can graze
# across the cell edge (.apply_grass_border_grazing()).
.local_intake_defaults <- function() {
  list(grass_border_allowance = 0.1)
}

# Years to build: every production year, or the requested subset intersected
# with the production years.
.resolve_local_years <- function(years, production) {
  all_years <- sort(unique(as.integer(
    .normalise_feed_primary(production)$year
  )))
  if (is.null(years)) {
    all_years
  } else {
    intersect(as.integer(years), all_years)
  }
}

# One year's local intake: per-cell spatial inputs -> engine -> contract.
.local_year_intake <- function(yr, ctx) {
  engine <- .local_year_engine(yr, ctx, exit_legacy = FALSE)
  fmt <- ctx$format %||% "cbs"
  if (identical(fmt, "redistribute")) {
    out <- if (!is.null(ctx$legacy_map)) {
      .feed_exit_legacy_redist(engine$result, ctx$legacy_map, attach_col = TRUE)
    } else {
      .attach_redistribute_geo_col(engine$result)
    }
    return(.add_reporting_polity_columns(out))
  }
  out <- .reshape_redistribute_intake(
    engine$result,
    engine$code_shares,
    data = .reshape_data(ctx$data$residue_kgdm),
    local = TRUE
  )
  out <- .stamp_grass_shortage(out, ctx$grass_shortage %||% "drop")
  out <- .feed_exit_legacy_cbs(out, ctx$legacy_map)
  .add_reporting_polity_columns(out)
}

# One year of the local engine: the raw redistribute_feed() result and the
# per-animal reverse-split weights. `country_grid`, when given, is the cell
# support the heads and the grass ceiling are placed on (see
# .local_spatial_inputs()).
.local_year_engine <- function(
  yr,
  ctx,
  country_grid = NULL,
  exit_legacy = TRUE
) {
  spatial <- .local_spatial_inputs(yr, ctx$paths, country_grid)
  spatial$grass_border_allowance <- ctx$grass_border_allowance
  spatial <- .feed_enter_legacy_spatial(spatial, ctx$legacy_map)
  prod_y <- .slice_local_year(ctx, "production", "prod_by_year", yr)
  cbs_y <- .slice_local_year(ctx, "cbs", "cbs_by_year", yr)
  eng <- .run_redistribute_local(
    prod_y,
    cbs_y,
    ctx$demand_tier,
    spatial,
    ctx$data,
    list(
      distribute_surplus = ctx$feed_mode == "scenario",
      feed_eligibility = ctx$feed_eligibility %||% "feed_table",
      grass_shortage = ctx$grass_shortage %||% "drop"
    )
  )
  if (isTRUE(exit_legacy) && !is.null(ctx$legacy_map)) {
    eng$result <- .feed_exit_legacy_redist(eng$result, ctx$legacy_map)
  }
  eng
}

# Write per-year output to disk, skipping years already written (restartable)
# and releasing each year's memory before the next.
.write_local_years <- function(years, ctx, out_dir, overwrite) {
  if (!dir.exists(out_dir)) {
    dir.create(out_dir, recursive = TRUE)
  }
  if (!overwrite && is.list(ctx$paths)) {
    pending <- years[
      !file.exists(file.path(
        out_dir,
        sprintf("feed_intake_local_%d.parquet", years)
      ))
    ]
    ctx$paths$years <- pending
  }
  written <- purrr::map_chr(years, function(yr) {
    f <- file.path(out_dir, sprintf("feed_intake_local_%d.parquet", yr))
    if (file.exists(f) && !overwrite) {
      cli::cli_alert_info("Year {yr}: output exists, skipping.")
      return(f)
    }
    out <- .local_year_intake(yr, ctx)
    nanoparquet::write_parquet(out, f)
    cli::cli_alert_success("Year {yr}: {nrow(out)} rows written.")
    gc()
    f
  })
  invisible(written)
}

# Bind years in memory (practical only for a few years).
.bind_local_years <- function(years, ctx) {
  if (length(years) > 5) {
    cli::cli_warn(c(
      "Binding {length(years)} years of local intake in memory.",
      i = "Pass {.arg out_dir} to write per-year output to disk for large runs."
    ))
  }
  dplyr::bind_rows(purrr::map(years, function(yr) {
    .local_year_intake(yr, ctx)
  }))
}

# Resolve optional local input directories. NULL values mean the pinned defaults
# are used.
.local_paths <- function(
  run_dir = NULL,
  input_dir = NULL,
  grass_availability = NULL,
  grass_availability_path = NULL,
  years = NULL
) {
  list(
    run_dir = run_dir,
    input_dir = input_dir,
    grass_availability = grass_availability,
    grass_availability_path = grass_availability_path,
    years = years,
    cache = new.env(parent = emptyenv())
  )
}

# Source the local spatial inputs (per-cell livestock head shares + per-cell
# grass availability). A heavy global computation: gridded livestock plus
# LPJmL-derived grass for every model year. Years outside a local LPJmL run's
# coverage get unbounded grass; pinned grass is already clipped to its coverage.
#
# `country_grid` replaces the livestock inputs' own cell support
# (.load_country_grid(), the polycell support by default). The heads and the
# grass ceiling are both placed on whichever one is used, so a caller that
# places other inputs on its own support can put the animals on the same one.
#
# The unfolded polity support is passed on as `run_spatialize()` passes it, so
# the herd a national table still books to a dissolving polity in its final
# year finds that polity's cells on a year-aware grid (whep#1312). Without it
# the default grid dropped Sudan (former)'s whole 2011 herd, 175.9 M head, and
# the USSR's 1991 herd, 1.62 G head. The reconciliation is a no-op on a grid
# with no validity intervals, which is what every caller-supplied support
# today is.
.local_spatial_inputs <- function(years, paths, country_grid = NULL) {
  input_dir <- if (.has_path(paths$input_dir)) paths$input_dir else NULL
  run_dir <- if (.has_path(paths$run_dir)) paths$run_dir else NULL
  ls_inputs <- .cached_livestock_inputs(input_dir, paths$cache, country_grid)
  grid <- country_grid %||% ls_inputs$country_grid
  gridded_heads <- build_gridded_livestock(
    livestock_data = ls_inputs$livestock_data,
    gridded_pasture = ls_inputs$gridded_pasture,
    gridded_cropland = ls_inputs$gridded_cropland,
    country_grid = grid,
    species_proxy = ls_inputs$species_proxy,
    manure_pattern = ls_inputs$manure_pattern,
    years = years,
    polity_support = ls_inputs$polity_support
  )
  grass <- .cached_grass_availability(years, run_dir, paths)
  list(
    cell_shares = .heads_to_cell_shares(gridded_heads),
    grass_avail = .grass_to_cells(grass, grid)
  )
}

# Read the pinned lpjml-grass-availability table once for the run's requested
# year span and slice per year, avoiding repeated pin reads across multi-year
# runs without over-reading on single-year calls.
.cached_grass_availability <- function(years, run_dir, paths) {
  req <- unique(as.integer(years))
  use_cache <- is.environment(paths$cache) &&
    is.null(run_dir) &&
    is.null(paths$grass_availability) &&
    is.null(paths$grass_availability_path) &&
    length(paths$years) > 1L &&
    length(req) > 0L &&
    !anyNA(req)
  if (!use_cache) {
    return(build_grass_availability(
      method = "lpjml",
      run_dir = run_dir,
      availability = paths$grass_availability,
      availability_path = paths$grass_availability_path,
      years = years
    ))
  }
  cache <- paths$cache
  if (!exists("grass_by_year", envir = cache, inherits = FALSE)) {
    fetch_years <- sort(unique(as.integer(c(paths$years, req))))
    raw <- build_grass_availability(
      method = "lpjml",
      run_dir = NULL,
      availability = NULL,
      availability_path = NULL,
      years = fetch_years
    )
    if (!is.data.frame(raw) || !rlang::has_name(raw, "year")) {
      return(raw)
    }
    cache$grass_by_year <- .split_by_int_year(raw)
    cache$grass_empty <- raw[0L, , drop = FALSE]
    cache$grass_loaded_years <- fetch_years
  }
  if (!all(req %in% cache$grass_loaded_years)) {
    return(build_grass_availability(
      method = "lpjml",
      run_dir = NULL,
      availability = NULL,
      availability_path = NULL,
      years = years
    ))
  }
  .slice_cached_grass(cache, req)
}

.slice_cached_grass <- function(cache, req) {
  if (length(req) == 1L) {
    return(cache$grass_by_year[[as.character(req)]] %||% cache$grass_empty)
  }
  hits <- purrr::compact(cache$grass_by_year[as.character(req)])
  if (length(hits) == 0L) {
    return(cache$grass_empty)
  }
  dplyr::bind_rows(hits)
}

# Load the multi-year livestock spatialization inputs once per run context
# instead of re-reading every pin (and rebuilding the year-aware country_grid
# only to discard it) on every calendar year.
.cached_livestock_inputs <- function(input_dir, cache, country_grid) {
  skip_grid <- !is.null(country_grid)
  skip_support <- skip_grid && !.grid_has_intervals(country_grid)
  key <- paste0(
    input_dir %||% "<pins>",
    "|grid=",
    !skip_grid,
    "|sup=",
    !skip_support
  )
  if (is.environment(cache) && exists(key, envir = cache, inherits = FALSE)) {
    return(get(key, envir = cache, inherits = FALSE))
  }
  cfg <- list(
    skip_country_grid = skip_grid,
    skip_polity_support = skip_support
  )
  val <- .load_livestock_inputs(input_dir, cfg)
  if (is.environment(cache)) {
    assign(key, val, envir = cache)
  }
  val
}

# Curated live_anim_code -> livestock_category crosswalk: maps each live animal
# (animals_codes.csv) to its feed livestock_category (max_intake_share.csv) and
# marks which demand method it uses (`demand_source`: "ipcc" Tier-2 energy for
# the 4 ruminant species, "fcr" Bouwman for pigs/poultry, "krausmann" per-head
# for draft / other). `energy_species` is INFORMATIONAL ONLY: the energy model
# resolves the species itself from animals_codes via .get_general_species, so
# this column documents (it does not drive) which energy species each IPCC row
# uses. Built + adversarially verified against the three source code systems.
.livestock_crosswalk <- function() {
  system.file(
    "extdata",
    "feed",
    "livestock_category_crosswalk.csv",
    package = "whep"
  ) |>
    data.table::fread(na.strings = "") |>
    tibble::as_tibble()
}

# ---- Engine 1: DEMAND -------------------------------------------------------

# Total dry-matter feed demand per (year, polity_code, livestock_category). Each
# live animal's demand uses the method the crosswalk assigns it; methods are
# alternatives, never silent fallbacks, and the chosen one is recorded in
# `method_demand`:
#   * demand_tier = "ipcc": IPCC Tier-2 energy (gross_energy -> DM) for the
#     ruminant species (the only ones IPCC's energy model covers); Bouwman FCR
#     for pigs and poultry; Krausmann per-head for draft / other species.
#   * demand_tier = "fcr": the legacy Bouwman / Krausmann magnitude for every
#     species (the regression baseline that reproduces today's output).
.build_feed_demand_total <- function(
  production,
  demand_tier,
  data = .feed_demand_data()
) {
  .build_feed_demand_codes(production, demand_tier, data) |>
    .aggregate_demand_to_category(data$crosswalk)
}

# Per-(year, polity_code, live_anim_code) dry-matter demand, each row tagged
# with the method that produced it. This pre-aggregation breakdown is the
# reverse-split weight the reshape uses to attribute a livestock_category's
# allocated intake back to its individual live animals (feed follows the demand
# it generated).
.build_feed_demand_codes <- function(
  production,
  demand_tier,
  data = .feed_demand_data()
) {
  prod <- .normalise_feed_primary(production)
  if (nrow(prod) == 0L) {
    return(.empty_feed_demand_codes())
  }
  fcr <- .build_bouwman_fcr(data$conv_bouwman, sort(unique(prod$year)))
  dem <- .build_feed_demand(
    prod,
    data$items_prod_full,
    data$animals_codes,
    data$conv_krausmann,
    .feed_region_of(data),
    fcr
  )
  totals <- if (nrow(dem) == 0L) {
    .empty_demand_codes()
  } else {
    dt <- data.table::data.table(
      year = as.integer(dem$year),
      polity_code = as.character(dem$polity_code),
      live_anim_code = as.integer(dem$live_anim_code),
      .fi_x = as.numeric(dem$demand_aft)
    )
    agg <- dt[,
      .(demand_dm_t = sum(.fi_x, na.rm = TRUE)),
      by = c("year", "polity_code", "live_anim_code")
    ]
    tibble::new_tibble(as.list(agg), nrow = nrow(agg))
  }
  totals <- .tag_legacy_method(totals, data$crosswalk)

  if (demand_tier == "ipcc") {
    totals <- .overlay_energy_demand(totals, prod, data$crosswalk)
  }
  whep_carry_access(totals, production, prod)
}

# Tag every legacy (`.build_feed_demand`) row with the method that actually
# produced it: that path is always the Bouwman / Krausmann magnitude, so the
# label is the "fcr"-tier label (`bouwman_fcr` or `krausmann_per_head`). The
# ipcc tier later overwrites the covered ruminant rows with energy demand and
# re-tags them; any uncovered ruminant keeps this FCR-fallback label, so the
# recorded method always reflects the number actually used.
.tag_legacy_method <- function(totals, crosswalk) {
  src_codes <- as.integer(crosswalk$live_anim_code)
  src_methods <- .demand_method_label(crosswalk$demand_source, "fcr")
  lac <- as.integer(totals$live_anim_code)
  totals$live_anim_code <- lac
  .warn_uncrosswalked_codes(totals, src_codes, "legacy tagging")
  if (nrow(totals) == 0L) {
    return(.empty_feed_demand_codes())
  }
  if (anyDuplicated(src_codes) == 0L) {
    idx <- match(lac, src_codes)
    hit <- which(!is.na(idx))
    if (length(hit) == 0L) {
      return(.empty_feed_demand_codes())
    }
    return(tibble::new_tibble(
      list(
        year = totals$year[hit],
        polity_code = as.character(totals$polity_code[hit]),
        live_anim_code = lac[hit],
        demand_dm_t = totals$demand_dm_t[hit],
        method_demand = src_methods[idx[hit]]
      ),
      nrow = length(hit)
    ))
  }
  src <- tibble::tibble(
    live_anim_code = src_codes,
    method_demand = src_methods
  )
  totals |>
    dplyr::inner_join(src, by = "live_anim_code") |>
    dplyr::select(
      "year",
      "polity_code",
      "live_anim_code",
      "demand_dm_t",
      "method_demand"
    )
}

# Surface demand an `inner_join` on `live_anim_code` would silently drop: a
# live animal in production but absent from `livestock_category_crosswalk.csv`.
# The crosswalk currently covers every `animals_codes` entry, so this is
# unreachable today -- but a future new animal code would otherwise vanish
# with no trace, unlike `.warn_dropped_mix` a few steps downstream.
.warn_uncrosswalked_codes <- function(totals, known_codes, context) {
  unknown <- setdiff(unique(totals$live_anim_code), known_codes)
  if (length(unknown) == 0) {
    return(invisible(NULL))
  }
  dropped <- totals[totals$live_anim_code %in% unknown, , drop = FALSE]
  dropped_dm <- round(sum(dropped$demand_dm_t, na.rm = TRUE))
  n <- length(unknown)
  cli::cli_warn(c(
    "{n} live_anim_code{?s} not in the crosswalk at {context}:
     {.val {unknown}}.",
    i = "{dropped_dm} t DM of demand is dropped."
  ))
  invisible(NULL)
}

# Package datasets the demand engine needs, grouped so the signature stays
# small and tests can inject fixtures. `region_fallback` travels with the data
# rather than through every helper signature, so one argument reaches both
# engines.
.feed_demand_data <- function(region_fallback = "member_mix") {
  list(
    items_prod_full = whep::items_prod_full,
    animals_codes = whep::animals_codes,
    conv_krausmann = whep::conv_krausmann,
    conv_bouwman = whep::conv_bouwman,
    polity_area_crosswalk = whep::polity_area_crosswalk,
    feed_region = .feed_region_lookup(
      whep::polity_regions,
      fallback = region_fallback
    ),
    crosswalk = .livestock_crosswalk()
  )
}

# The weighted Bouwman-region lookup a run is using. Fixture `data` lists built
# by tests carry no `feed_region`, so fall back to deriving it from whatever
# crosswalk they do carry.
.feed_region_of <- function(data) {
  data$feed_region %||%
    .feed_region_lookup(data$polity_area_crosswalk %||% whep::polity_regions)
}

# Replace the ruminant codes' legacy FCR totals with IPCC Tier-2 energy totals,
# re-tagging those rows as energy-derived. Ruminant codes the energy model could
# not cover (e.g. a polity with ruminant product but no heads row) keep their
# legacy FCR total and its `bouwman_fcr` label, so their demand is never
# silently dropped and the recorded method stays honest.
.overlay_energy_demand <- function(totals, production, crosswalk) {
  ruminant_codes <- crosswalk$live_anim_code[crosswalk$demand_source == "ipcc"]
  energy <- .build_demand_energy(production, ruminant_codes)
  energy$method_demand <- rep("ipcc_tier2_energy", nrow(energy))
  covered <- intersect(ruminant_codes, unique(energy$live_anim_code))
  uncovered <- setdiff(
    intersect(ruminant_codes, totals$live_anim_code),
    covered
  )
  if (length(uncovered) > 0) {
    n <- length(uncovered)
    cli::cli_warn(c(
      "IPCC energy demand could not be computed for {n} ruminant
       live_anim_code{?s}: {.val {uncovered}}.",
      i = "Keeping the Bouwman FCR magnitude for {cli::qty(n)}{?it/them}."
    ))
  }
  kept <- totals[!totals$live_anim_code %in% covered, , drop = FALSE]
  dplyr::bind_rows(
    kept,
    energy[,
      c(
        "year",
        "polity_code",
        "live_anim_code",
        "demand_dm_t",
        "method_demand"
      ),
      drop = FALSE
    ]
  )
}

# IPCC Tier-2 energy demand for ruminant species: gross_energy (MJ/day/head)
# converted to dry-matter tonnes/year via the diet gross-energy content and a
# 365-day year, summed over the GLEAM cohorts of each animal.
.build_demand_energy <- function(production, ruminant_codes) {
  production <- .feed_ensure_polity(production)
  if (nrow(production) == 0L) {
    return(.empty_demand_codes())
  }
  # Filter before casting so the 3M+ crop rows are never copied or mutated.
  # The emissions bridge joins yield (t_head) rows on a CHARACTER
  # live_anim_code; real production carries it as double/integer, so cast it
  # (do NOT drop it: the milk-yield join needs it, or lactation energy silently
  # drops to zero).
  unit_vec <- production$unit
  idx_h <- which(unit_vec == "heads")
  if (length(idx_h) == 0L) {
    return(.empty_demand_codes())
  }
  pol_v <- production$polity_code
  idx_h <- idx_h[
    !is.na(pol_v[idx_h]) &
      as.integer(production$item_cbs_code[idx_h]) %in% ruminant_codes
  ]
  if (length(idx_h) == 0L) {
    return(.empty_demand_codes())
  }
  idx_y <- which(unit_vec == "t_head")
  if (length(idx_y) > 0L) {
    idx_y <- idx_y[!is.na(pol_v[idx_y])]
  }
  keep <- if (length(idx_y) > 0L) sort(c(idx_h, idx_y)) else idx_h
  sub <- tibble::new_tibble(
    lapply(as.list(production), `[`, keep),
    nrow = length(keep)
  )
  sub$item_cbs_code <- as.integer(sub$item_cbs_code)
  if (rlang::has_name(sub, "live_anim_code")) {
    sub$live_anim_code <- as.character(sub$live_anim_code)
  }
  sub |>
    .bootstrap_diet_quality() |>
    prepare_livestock_emissions(expand_cohorts = TRUE) |>
    estimate_energy_demand() |>
    .energy_to_dm()
}

# The IPCC energy demand needs a diet before any feed has been allocated, and
# the allocation this demand feeds is what would tell us the diet: the two are
# circular at this point in the pipeline. Break it with the explicitly named
# uniform-medium rung of the diet ladder rather than an inline default, so the
# assumption is selected by name, recorded per row in `method_diet`, and a diet
# the caller did supply is kept rather than overwritten. It sets DE% (65%) and
# hence both the gross energy and the gross-energy density used in the
# dry-matter conversion.
.bootstrap_diet_quality <- function(data) {
  .resolve_diet_quality(data, "uniform_medium", feed_intake = NULL)
}

# gross_energy (MJ/day/head) -> dry-matter tonnes/year, summed over cohorts.
.energy_to_dm <- function(energy) {
  energy <- .feed_ensure_polity(energy)
  if (nrow(energy) == 0L) {
    return(.empty_demand_codes())
  }
  fc <- feed_characteristics
  u_dq <- !duplicated(fc$diet_quality)
  dq_keys <- as.character(fc$diet_quality[u_dq])
  dq_ge <- as.numeric(fc$ge_content_mj_kg_dm[u_dq])
  ge_vals <- dq_ge[data.table::chmatch(
    as.character(energy$diet_quality),
    dq_keys
  )]
  days <- livestock_constants$days_in_year
  dm_t <- as.numeric(energy$cohort_heads) *
    (as.numeric(energy$gross_energy) / ge_vals) *
    days /
    1000
  if (any(is.na(dm_t) & energy$cohort_heads > 0)) {
    cli::cli_warn(
      "Some ruminant cohorts have undefined dry-matter demand and are excluded:
       missing gross energy (check GLEAM cohort weights) or an unrecognised
       diet_quality with no gross-energy density."
    )
  }
  dt <- data.table::data.table(
    year = as.integer(energy$year),
    polity_code = as.character(energy$polity_code),
    live_anim_code = as.integer(energy$item_cbs_code),
    .fi_x = dm_t
  )
  agg <- dt[,
    .(demand_dm_t = sum(.fi_x, na.rm = TRUE)),
    by = c("year", "polity_code", "live_anim_code")
  ]
  tibble::as_tibble(as.list(agg))
}

# Aggregate per-animal totals (already carrying the method that produced each
# row) to livestock_category, recording the method(s) the category's demand was
# actually built from.
.aggregate_demand_to_category <- function(totals, crosswalk) {
  totals <- .feed_ensure_polity(totals)
  cat_map <- crosswalk |>
    dplyr::transmute(
      live_anim_code = as.integer(live_anim_code),
      livestock_category
    )
  totals$live_anim_code <- as.integer(totals$live_anim_code)
  .warn_uncrosswalked_codes(
    totals,
    cat_map$live_anim_code,
    "category aggregation"
  )
  joined <- .join_crosswalk_category(totals, cat_map)
  if (nrow(joined) == 0L) {
    return(tibble::tibble(
      year = totals$year[0L],
      polity_code = character(),
      livestock_category = character(),
      demand_dm_t = double(),
      method_demand = character()
    ))
  }
  md <- as.character(joined$method_demand)
  md_lvls <- sort(unique(md[!is.na(md)]))
  md_id <- match(md, md_lvls)
  md_id[is.na(md_id)] <- 0L
  dt <- data.table::data.table(
    year = joined$year,
    polity_code = as.character(joined$polity_code),
    livestock_category = joined$livestock_category,
    demand_dm_t = as.numeric(joined$demand_dm_t),
    .fi_mid = md_id,
    .fi_md = md
  )
  by_cols <- c("year", "polity_code", "livestock_category")
  agg <- dt[,
    .(
      demand_dm_t = sum(demand_dm_t, na.rm = TRUE),
      .fi_lo = min(.fi_mid),
      .fi_hi = max(.fi_mid)
    ),
    by = by_cols
  ]
  out_md <- rep("", nrow(agg))
  single <- agg$.fi_lo > 0L & agg$.fi_lo == agg$.fi_hi
  if (any(single)) {
    out_md[single] <- md_lvls[agg$.fi_lo[single]]
  }
  mixed <- agg$.fi_lo != agg$.fi_hi
  if (any(mixed)) {
    mix_keys <- agg[mixed, by_cols, with = FALSE]
    mix_dt <- dt[mix_keys, on = by_cols, nomatch = NULL]
    mix_agg <- mix_dt[,
      .(method_demand = .combine_demand_methods(.fi_md)),
      by = by_cols
    ]
    idx <- mix_agg[mix_keys, on = by_cols, which = TRUE]
    out_md[mixed] <- mix_agg$method_demand[idx]
  }
  agg[, c(".fi_lo", ".fi_hi") := NULL]
  agg[, method_demand := out_md]
  whep_carry_access(
    tibble::new_tibble(as.list(agg), nrow = nrow(agg)),
    totals
  )
}

.join_crosswalk_category <- function(df, cat_map) {
  if (anyDuplicated(cat_map$live_anim_code) > 0L) {
    return(dplyr::inner_join(df, cat_map, by = "live_anim_code"))
  }
  idx <- match(df$live_anim_code, cat_map$live_anim_code)
  keep <- !is.na(idx)
  out <- df[keep, , drop = FALSE]
  out$livestock_category <- cat_map$livestock_category[idx[keep]]
  out
}

# Method label per (demand_source, demand_tier): energy only for ruminants under
# the ipcc tier; Krausmann for draft; Bouwman FCR otherwise.
.demand_method_label <- function(demand_source, demand_tier) {
  dplyr::case_when(
    demand_source == "ipcc" & demand_tier == "ipcc" ~ "ipcc_tier2_energy",
    demand_source == "krausmann" ~ "krausmann_per_head",
    TRUE ~ "bouwman_fcr"
  )
}

# The method(s) a category's demand was built from. A single method for pure
# categories; a "+"-joined set for a mixed category (e.g. Cattle_meat when one
# ruminant came from energy and another fell back to FCR), so the provenance is
# never hidden.
.combine_demand_methods <- function(x) {
  paste(sort(unique(x)), collapse = "+")
}

# Reverse-split weights: within each (year, polity_code, livestock_category),
# the share of the category's demand that each live animal generated. The
# reshape multiplies a category's allocated intake by these shares to attribute
# it to the individual live_anim_codes.
.demand_code_shares <- function(codes, crosswalk) {
  codes <- .feed_ensure_polity(codes)
  cat_map <- crosswalk |>
    dplyr::transmute(
      live_anim_code = as.integer(live_anim_code),
      livestock_category
    )
  codes$live_anim_code <- as.integer(codes$live_anim_code)
  .warn_uncrosswalked_codes(codes, cat_map$live_anim_code, "reverse split")
  joined <- .join_crosswalk_category(codes, cat_map)
  if (nrow(joined) == 0L) {
    return(tibble::tibble(
      year = codes$year[0L],
      polity_code = character(),
      livestock_category = character(),
      live_anim_code = integer(),
      code_share = double()
    ))
  }
  dt <- data.table::data.table(
    year = joined$year,
    polity_code = as.character(joined$polity_code),
    livestock_category = joined$livestock_category,
    live_anim_code = joined$live_anim_code,
    .fi_x = pmax(data.table::fcoalesce(as.numeric(joined$demand_dm_t), 0), 0)
  )
  by_cols <- c("year", "polity_code", "livestock_category")
  dt[, `:=`(.fi_tot = sum(.fi_x), .fi_n = .N), by = by_cols]
  dt[,
    code_share := data.table::fifelse(.fi_tot > 0, .fi_x / .fi_tot, 1 / .fi_n)
  ]
  out_cols <- c(
    "year",
    "polity_code",
    "livestock_category",
    "live_anim_code",
    "code_share"
  )
  whep_carry_access(
    tibble::new_tibble(as.list(dt[, out_cols, with = FALSE]), nrow = nrow(dt)),
    codes
  )
}

# Share of x within a group. NA and negative entries are treated as 0 (a missing
# or invalid cell/code contributes nothing and can neither leak nor inflate the
# total via NA propagation), falling back to an equal split when every entry is 0
# so the group's demand is never dropped.
.safe_share <- function(x) {
  x <- pmax(dplyr::coalesce(x, 0), 0)
  total <- sum(x)
  if (total > 0) {
    x / total
  } else {
    rep(1 / length(x), length(x))
  }
}

.empty_feed_demand_codes <- function() {
  tibble::tibble(
    year = integer(),
    polity_code = character(),
    live_anim_code = integer(),
    demand_dm_t = numeric(),
    method_demand = character()
  )
}

.empty_demand_codes <- function() {
  tibble::tibble(
    year = integer(),
    polity_code = character(),
    live_anim_code = integer(),
    demand_dm_t = numeric()
  )
}

# ---- Engine 2: MIX ----------------------------------------------------------

# Split Engine-1's per-category DM total across Bouwman feed types and emit the
# `redistribute_feed()` `feed_demand` schema. Ports the feed-type mix of an
# earlier regional historical reconstruction (feed shares from Bouwman, per
# livestock_category with a grazer-average fallback for the draft species
# IPCC/Bouwman does not cover), globalised: the Bouwman region comes from each
# polity (not a hardcoded "OECD Europe") and the Spain-specific reallocations
# are dropped. Demand is emitted at feed-type grain (item_cbs_code/feed_group
# NA); `redistribute_feed` resolves items via its feed_quality matching level.
.build_feed_mix <- function(demand_total, data = .feed_demand_data()) {
  if (nrow(demand_total) == 0L) {
    return(.empty_feed_demand())
  }
  demand_total <- .feed_ensure_polity(demand_total)
  years <- sort(unique(as.integer(demand_total$year)))
  shares <- .bouwman_feedtype_shares(data$conv_bouwman, years)
  grazer_shares <- .grazer_feedtype_shares(shares)
  region <- .feed_region_of(data)
  # One bridge row per category: a category maps to a single Bouwman class (NA
  # for draft species). graniv_grazers is NOT a key here (a category can span
  # several graniv_grazers values, e.g. Other) and keeping it would fan a
  # category's demand into duplicates.
  bridge <- dplyr::distinct(data$crosswalk, livestock_category, item_bouwman)

  base <- tibble::as_tibble(demand_total)
  base$year <- as.integer(base$year)
  base$polity_code <- as.character(base$polity_code)
  b_idx <- data.table::chmatch(
    as.character(base$livestock_category),
    as.character(bridge$livestock_category)
  )
  base$item_bouwman <- as.character(bridge$item_bouwman[b_idx])
  keyed <- .attach_polity_feed_region(base, region) |>
    .with_region_weight()
  .warn_dropped_mix(keyed, data$crosswalk)

  keyed |>
    .join_feedtype_shares(shares, grazer_shares) |>
    .emit_feed_demand() |>
    whep_carry_access(demand_total)
}

# Surface demand that the mix cannot place (so it is never silently lost):
# categories absent from the crosswalk, and polities with no Bouwman region
# (whose demand the share join drops to NA and the emit step filters out).
.warn_dropped_mix <- function(keyed, crosswalk) {
  unknown <- setdiff(
    unique(keyed$livestock_category),
    crosswalk$livestock_category
  )
  if (length(unknown) > 0) {
    n <- length(unknown)
    cli::cli_warn(c(
      "Feed mix received {n} livestock categor{?y/ies} not in the crosswalk:
       {.val {unknown}}.",
      i = "Treated as draft grazers (no Bouwman class)."
    ))
  }
  no_region <- keyed[is.na(keyed$region_bouwman), , drop = FALSE]
  if (nrow(no_region) > 0) {
    areas <- unique(no_region$polity_code)
    dropped <- round(sum(no_region$demand_dm_t, na.rm = TRUE))
    cli::cli_warn(c(
      "No Bouwman region for {length(areas)} area{?s} ({.val {areas}}):
       {dropped} t of feed demand is dropped from the mix.",
      i = "Map the {cli::qty(length(areas))}area{?s} to a Bouwman region in
        {.field polity_regions}, or give the aggregate buckets one with
        {.code region_fallback = \"member_mix\"}."
    ))
  }
  invisible(NULL)
}

# Bouwman feed-type shares: the share of each feed type in a livestock product's
# feed, normalised per (item_bouwman, region, year) from `conv_bouwman` and
# interpolated to every model year. This is the source implementation's
# feed-share step, without the Spain-specific Pigs->grass reallocation.
.bouwman_feedtype_shares <- function(conv_bouwman, years) {
  years <- sort(unique(as.integer(years)))
  if (length(years) == 0L || nrow(conv_bouwman) == 0L) {
    return(whep_carry_access(
      tibble::tibble(
        year = integer(),
        region_bouwman = character(),
        item_bouwman = character(),
        feed_type = character(),
        dm_share = numeric(),
        source_dm_share = character()
      ),
      conv_bouwman
    ))
  }
  ft_col <- if (rlang::has_name(conv_bouwman, "feed_type")) {
    "feed_type"
  } else {
    "feedtype"
  }
  rg_col <- if (rlang::has_name(conv_bouwman, "region_bouwman")) {
    "region_bouwman"
  } else {
    "region"
  }
  yr <- as.integer(conv_bouwman$year)
  reg <- as.character(conv_bouwman[[rg_col]])
  item <- as.character(conv_bouwman$item_bouwman)
  ft <- as.character(conv_bouwman[[ft_col]])
  conv <- as.numeric(conv_bouwman$conversion)

  k_yri <- paste0(yr, "\r", reg, "\r", item)
  u_yri <- unique(k_yri)
  i_yri <- data.table::chmatch(k_yri, u_yri)
  conv_nz <- conv
  conv_nz[is.na(conv_nz)] <- 0
  tot_g <- as.numeric(rowsum(conv_nz, i_yri, reorder = FALSE))
  dm_share <- conv / tot_g[i_yri]

  out <- .interp_bouwman_series(
    yr,
    reg,
    item,
    ft,
    dm_share,
    "dm_share",
    years,
    include_source = TRUE
  )
  whep_carry_access(out, conv_bouwman)
}

# Grazer-average feed-type shares: the mean Bouwman share across the grazing
# products (the draft / other species borrow this, as in the source
# implementation).
.grazer_feedtype_shares <- function(shares) {
  grazers <- c("Beef cattle", "Dairy cattle", "Sheep and goats")
  idx <- which(shares$item_bouwman %in% grazers)
  if (length(idx) == 0L) {
    return(whep_carry_access(
      tibble::tibble(
        year = integer(),
        region_bouwman = character(),
        feed_type = character(),
        dm_share = numeric()
      ),
      shares
    ))
  }
  yr <- shares$year[idx]
  reg <- as.character(shares$region_bouwman[idx])
  ft <- as.character(shares$feed_type[idx])
  val <- as.numeric(shares$dm_share[idx])

  k <- paste0(yr, "\r", reg, "\r", ft)
  first_k <- which(!duplicated(k))
  gi <- data.table::chmatch(k, k[first_k])
  ok <- !is.na(val)
  sums <- as.numeric(rowsum(ifelse(ok, val, 0), gi, reorder = FALSE))
  cnts <- as.numeric(rowsum(as.numeric(ok), gi, reorder = FALSE))
  whep_carry_access(
    tibble::new_tibble(
      list(
        year = yr[first_k],
        region_bouwman = reg[first_k],
        feed_type = ft[first_k],
        dm_share = sums / cnts
      ),
      nrow = length(first_k)
    ),
    shares
  )
}

# Attach the per-feed-type share to each demand row: the product-specific share
# where the category has a Bouwman class, the grazer-average otherwise.
.join_feedtype_shares <- function(demand, shares, grazer_shares) {
  is_bouw <- !is.na(demand$item_bouwman)
  parts <- list()
  if (any(is_bouw)) {
    d_dt <- data.table::as.data.table(demand[is_bouw, , drop = FALSE])
    data.table::set(d_dt, j = "year", value = as.integer(d_dt$year))
    s_dt <- data.table::data.table(
      year = as.integer(shares$year),
      region_bouwman = as.character(shares$region_bouwman),
      item_bouwman = as.character(shares$item_bouwman),
      feed_type = as.character(shares$feed_type),
      dm_share = as.numeric(shares$dm_share)
    )
    parts[[length(parts) + 1L]] <- s_dt[
      d_dt,
      on = c("year", "region_bouwman", "item_bouwman"),
      allow.cartesian = TRUE
    ]
  }
  if (any(!is_bouw)) {
    d_dt <- data.table::as.data.table(demand[!is_bouw, , drop = FALSE])
    data.table::set(d_dt, j = "year", value = as.integer(d_dt$year))
    g_dt <- data.table::data.table(
      year = as.integer(grazer_shares$year),
      region_bouwman = as.character(grazer_shares$region_bouwman),
      feed_type = as.character(grazer_shares$feed_type),
      dm_share = as.numeric(grazer_shares$dm_share)
    )
    parts[[length(parts) + 1L]] <- g_dt[
      d_dt,
      on = c("year", "region_bouwman"),
      allow.cartesian = TRUE
    ]
  }
  if (length(parts) == 0L) {
    out <- demand[0L, , drop = FALSE]
    out$feed_type <- character()
    out$dm_share <- numeric()
    return(out)
  }
  combined <- if (length(parts) == 1L) {
    parts[[1L]]
  } else {
    data.table::rbindlist(parts, use.names = TRUE, fill = TRUE)
  }
  tibble::as_tibble(as.list(combined))
}

# Final feed_demand schema for redistribute_feed. Demand stays at feed-type grain
# (item_cbs_code / feed_group NA); each feed type maps to a representative
# feed_quality and a fixed_demand flag.
.emit_feed_demand <- function(mix) {
  if (nrow(mix) == 0L) {
    return(.empty_feed_demand())
  }
  wt <- if (rlang::has_name(mix, "region_weight")) {
    as.numeric(mix$region_weight)
  } else {
    rep(1, nrow(mix))
  }
  dft <- as.numeric(mix$demand_dm_t) * as.numeric(mix$dm_share) * wt
  keep <- which(!is.na(mix$feed_type) & !is.na(dft) & dft > 0)
  if (length(keep) == 0L) {
    return(.empty_feed_demand())
  }
  fq <- .feedtype_feed_quality()
  m <- data.table::chmatch(as.character(mix$feed_type[keep]), fq$feed_type)
  dt <- data.table::data.table(
    year = as.integer(mix$year[keep]),
    polity_code = as.character(mix$polity_code[keep]),
    livestock_category = as.character(mix$livestock_category[keep]),
    feed_quality = as.character(fq$feed_quality[m]),
    fixed_demand = as.logical(fq$fixed_demand[m]),
    .fi_x = dft[keep]
  )
  agg <- dt[,
    .(demand_dm_t = sum(.fi_x, na.rm = TRUE)),
    by = c(
      "year",
      "polity_code",
      "livestock_category",
      "feed_quality",
      "fixed_demand"
    )
  ]
  n <- nrow(agg)
  tibble::new_tibble(
    list(
      year = agg$year,
      territory = agg$polity_code,
      sub_territory = rep(NA_character_, n),
      livestock_category = agg$livestock_category,
      item_cbs_code = rep(NA_integer_, n),
      feed_group = rep(NA_character_, n),
      feed_quality = agg$feed_quality,
      demand_dm_t = agg$demand_dm_t,
      fixed_demand = agg$fixed_demand
    ),
    nrow = n
  )
}

# Bouwman feed type -> representative redistribute_feed feed_quality + whether
# demand is fixed (guaranteed met). Each feed type carries items of more than one
# feed_quality (e.g. crops are mostly high_quality with some low_quality); the
# representative quality is a documented simplification to refine later. Only
# grass is fixed (it is met from the bounded grassland sink); other feed types
# may be underfed when supply is short.
.feedtype_feed_quality <- function() {
  tibble::tribble(
    ~feed_type,
    ~feed_quality,
    ~fixed_demand,
    "grass",
    "grass",
    TRUE,
    "crops",
    "high_quality",
    FALSE,
    "residues",
    "residues",
    FALSE,
    "animals",
    "high_quality",
    FALSE,
    "scavenging",
    "scavenging",
    FALSE
  )
}

.empty_feed_demand <- function() {
  tibble::tibble(
    year = integer(),
    territory = character(),
    sub_territory = character(),
    livestock_category = character(),
    item_cbs_code = integer(),
    feed_group = character(),
    feed_quality = character(),
    demand_dm_t = numeric(),
    fixed_demand = logical()
  )
}

# ---- Engine 3: ALLOCATION (national grain) ----------------------------------

# Run the full national-grain feed allocation: Engine-1 demand -> Engine-2 mix ->
# national CBS availability -> redistribute_feed. Returns the raw redistribute
# result (reshaped to the get_feed_intake contract by a later phase). Grass is
# the unlimited grassland sink unless `grass_availability` bounds it.
.run_redistribute_national <- function(
  production,
  cbs,
  demand_tier,
  data = .raw_national_feed_data(cbs),
  options = list(),
  feed_eligibility = "feed_table"
) {
  .national_redistribute(
    production,
    cbs,
    demand_tier,
    data,
    options,
    feed_eligibility
  )$result
}

# Match the public/local conversion (whep#1215, whep#1599). Prefer the
# CBS-owned mix, including its historical method, when available (whep#1556).
# Otherwise use the same residue reader as those paths, scoped to the CBS
# years. An explicit `data` argument bypasses this default entirely.
.raw_national_feed_data <- function(cbs) {
  data <- .feed_demand_data()
  kgdm <- attr(cbs, "residue_feed_kgdm")
  if (!is.null(kgdm)) {
    data$residue_kgdm <- kgdm
    return(data)
  }
  .with_residue_kgdm(
    data,
    .filter_years(get_primary_residues(), unique(cbs$year))
  )
}

# Run the national-grain engine, returning both the raw redistribute result and
# the per-animal reverse-split weights from the same demand pass (so the reshape
# never recomputes demand).
.national_redistribute <- function(
  production,
  cbs,
  demand_tier,
  data = .feed_demand_data(),
  options = list(),
  feed_eligibility = "feed_table"
) {
  entered <- .feed_enter_legacy(production, cbs, data)
  production <- entered$production
  cbs <- entered$cbs
  data <- entered$data
  codes <- .build_feed_demand_codes(production, demand_tier, data)
  demand_total <- .aggregate_demand_to_category(codes, data$crosswalk)
  feed_demand <- .build_feed_mix(demand_total, data)
  feed_avail <- cbs |>
    .build_feed_avail_national(
      residue_kgdm = data$residue_kgdm,
      feed_loss = data$feed_loss %||% "wirsenius"
    ) |>
    .add_scavenging_avail(feed_demand)
  options <- .with_feed_eligibility(options, feed_eligibility, data$crosswalk)
  result <- redistribute_feed(feed_demand, feed_avail, options = options)
  code_shares <- .demand_code_shares(codes, data$crosswalk)
  if (!is.null(entered$legacy_map)) {
    result <- .feed_exit_legacy_redist(result, entered$legacy_map)
    code_shares <- .feed_exit_legacy_cbs(code_shares, entered$legacy_map)
  }
  list(
    result = result,
    code_shares = code_shares
  )
}

# Scavenging (household waste, free-range foraging for monogastrics) is a non-CBS
# free source. Give it availability exactly equal to its own demand per
# (year, territory): enough to meet scavenging in full (scaling 1), with zero
# leftover that surplus distribution could spill onto other feed types. The
# canonical Scavenging item (3500) carries the scavenging feed_type label and the
# dry-matter density the reshape needs.
.add_scavenging_avail <- function(feed_avail, feed_demand) {
  keep <- which(
    !is.na(feed_demand$feed_quality) &
      feed_demand$feed_quality == "scavenging" &
      !is.na(feed_demand$demand_dm_t) &
      feed_demand$demand_dm_t > 0
  )
  if (length(keep) == 0L) {
    return(feed_avail)
  }
  dt <- data.table::data.table(
    year = feed_demand$year[keep],
    territory = as.character(feed_demand$territory[keep]),
    .fi_x = as.numeric(feed_demand$demand_dm_t[keep])
  )
  scav <- dt[,
    .(avail_dm_t = sum(.fi_x, na.rm = TRUE)),
    by = c("year", "territory")
  ]
  n <- nrow(scav)
  scav_avail <- tibble::new_tibble(
    list(
      year = scav$year,
      territory = scav$territory,
      sub_territory = rep(NA_character_, n),
      item_cbs_code = rep(3500L, n),
      feed_group = rep("scavenging", n),
      feed_quality = rep("scavenging", n),
      avail_dm_t = scav$avail_dm_t,
      feed_scale = rep("national", n)
    ),
    nrow = n
  )
  dplyr::bind_rows(feed_avail, scav_avail)
}

# Feed eligibility (whep#1218). `feed_taxonomy` gives each item a feed type
# for grazers and one for granivores; `granivore_feedtype` is NA for the fibrous
# roughage granivores never request (data-raw/feed_coefficients.R: "granivores
# get a restricted set; only grazers eat fibrous roughage"). Under
# "feed_table", every item a grazer eats but a granivore does not (Straw 2105,
# Other crop residues 2106 and the green fodders 2000, 2001, 2003) is barred
# from every category whose crosswalk rows are all Granivores (Pigs, Poultry).
# An explicit `options$feed_exclusions` from the caller wins over the derived
# table.
#
# 2106 follows the rule of the Global project's `animal_feed.r`, "only grazers
# are allowed to eat straw and fibrous green fodder": by residue dry matter at
# 2020 it is about 34% soybean stalks, 22% sugarcane tops, 9% rape straw and
# under a quarter vegetable, root and tuber leaves, so it is straw in all but
# its CBS label (soybean straw lands there only because soy is an oilcrop,
# while pea straw is 2105). The afsetools `Codes_coefs.xlsx` table this
# taxonomy came from gave 2106 a granivore feed type; it is blanked in
# `inst/extdata/feed/feed_items.csv` (whep#1218).
.with_feed_eligibility <- function(options, feed_eligibility, crosswalk) {
  feed_eligibility <- rlang::arg_match(
    feed_eligibility,
    c("feed_table", "none")
  )
  derived <- list(feed_eligibility = feed_eligibility)
  if (feed_eligibility == "feed_table") {
    derived$feed_exclusions <- .feed_table_exclusions(crosswalk)
  }
  # Not utils::modifyList(): it recurses into a data-frame value column by
  # column and would merge a caller's exclusion table into the derived one.
  c(derived[setdiff(names(derived), names(options))], options)
}

.feed_table_exclusions <- function(
  crosswalk,
  feed_taxonomy = whep::feed_taxonomy
) {
  granivores <- tibble::as_tibble(crosswalk) |>
    dplyr::summarise(
      granivore = all(graniv_grazers %in% "Granivores"),
      .by = livestock_category
    ) |>
    dplyr::filter(granivore) |>
    dplyr::pull(livestock_category)
  roughage <- tibble::as_tibble(feed_taxonomy) |>
    dplyr::filter(is.na(granivore_feedtype), !is.na(grazer_feedtype)) |>
    dplyr::pull(item_cbs_code) |>
    as.integer() |>
    unique()
  tidyr::expand_grid(livestock_category = granivores, item_cbs_code = roughage)
}

# National feed availability from the Commodity Balance Sheet `feed` element:
# per-item dry-matter supply net of the feed lost before intake, tagged with its
# feed_group + feed_quality from `feed_taxonomy` and feed_scale = "national"
# (served to every territory by the national-scale allocator). Grass is not a
# CBS item; it enters redistribute_feed as the grassland sink, not here.
#
# `feed_loss` selects the loss between the CBS `feed` element and intake
# (`.feed_loss_shares()`, whep#1420) and is stamped on each row as
# `method_feed_loss`. It is the only route by which a loss reaches residue feed
# (whep#1138).
#
# `residue_kgdm` (from `.residue_feed_kgdm()`) gives the crop residue items
# their own per-country dry-matter content in place of the item's single one
# (whep#1215); `NULL` applies the item coefficient to every row.
.build_feed_avail_national <- function(
  cbs,
  items_full = whep::items_full,
  biomass_coefs = whep::biomass_coefs,
  feed_taxonomy = whep::feed_taxonomy,
  residue_kgdm = NULL,
  feed_loss = "wirsenius"
) {
  feed_loss <- rlang::arg_match(feed_loss, .feed_loss_methods())
  cbs <- .normalise_feed_cbs(cbs)
  if (is.data.frame(residue_kgdm)) {
    residue_kgdm <- .ensure_residue_kgdm_polity(residue_kgdm)
  }
  keep_nz <- which(cbs$feed != 0)
  if (length(keep_nz) == 0L) {
    return(tibble::tibble(
      year = cbs$year[0L],
      territory = character(),
      sub_territory = character(),
      item_cbs_code = cbs$item_cbs_code[0L],
      feed_group = character(),
      feed_quality = character(),
      avail_dm_t = numeric(),
      feed_scale = character(),
      method_feed_loss = character()
    ))
  }
  items <- .feed_items_lookup(items_full)
  biomass <- .feed_biomass_lookup(biomass_coefs)
  tax_tbl <- tibble::as_tibble(feed_taxonomy)
  tax_keep <- !duplicated(tax_tbl$item_cbs_code)
  tax_code <- as.integer(tax_tbl$item_cbs_code[tax_keep])
  tax_group <- as.character(tax_tbl$feed_group[tax_keep])
  tax_qual <- as.character(tax_tbl$feed_quality[tax_keep])

  ic <- cbs$item_cbs_code[keep_nz]
  ic_int <- as.integer(ic)
  it_idx <- match(ic_int, items$item_cbs_code)
  nb <- items$Name_biomass[it_idx]
  bm_idx <- data.table::chmatch(nb, biomass$Name_biomass)
  tx_idx <- match(ic_int, tax_code)

  joined <- tibble::new_tibble(
    list(
      year = cbs$year[keep_nz],
      polity_code = as.character(cbs$polity_code[keep_nz]),
      item_cbs_code = ic,
      feed = cbs$feed[keep_nz],
      item_cbs = items$item_cbs[it_idx],
      Name_biomass = nb,
      product_kgdm_kgfm = biomass$product_kgdm_kgfm[bm_idx],
      feed_group = tax_group[tx_idx],
      feed_quality = tax_qual[tx_idx]
    ),
    nrow = length(keep_nz)
  )
  joined <- .apply_residue_kgdm_fast(joined, residue_kgdm, mass_col = "feed")
  loss_sh <- .feed_loss_shares(ic_int, feed_loss)
  avail_dm <- joined$feed * (1 - loss_sh) * joined$product_kgdm_kgfm
  joined$avail_dm_t <- avail_dm
  .warn_unclassified_feed(joined)

  ok <- which(
    !is.na(avail_dm) &
      avail_dm > 0 &
      !is.na(joined$feed_quality) &
      joined$feed_quality != "non_feed"
  )
  n_ok <- length(ok)
  whep_carry_access(
    tibble::new_tibble(
      list(
        year = joined$year[ok],
        territory = joined$polity_code[ok],
        sub_territory = rep(NA_character_, n_ok),
        item_cbs_code = joined$item_cbs_code[ok],
        feed_group = joined$feed_group[ok],
        feed_quality = joined$feed_quality[ok],
        avail_dm_t = avail_dm[ok],
        feed_scale = rep("national", n_ok),
        method_feed_loss = rep(feed_loss, n_ok)
      ),
      nrow = n_ok
    ),
    cbs,
    residue_kgdm
  )
}

# Restrict `.apply_residue_kgdm()` to rows whose `item_cbs_code` can actually
# match `residue_kgdm` (or trigger `.warn_residue_kgdm_gap()` when `mass_col`
# is supplied), avoiding full-table polity validation and joins over non-residue
# feeds while preserving identical output and warnings.
.apply_residue_kgdm_fast <- function(df, residue_kgdm, mass_col = NULL) {
  if (is.null(residue_kgdm) || nrow(df) == 0L) {
    return(df)
  }
  kgdm_pol <- .ensure_residue_kgdm_polity(residue_kgdm)
  if (is.null(kgdm_pol) || !rlang::has_name(kgdm_pol, "polity_code")) {
    return(.apply_residue_kgdm(df, residue_kgdm, mass_col = mass_col))
  }
  res_codes <- unique(as.integer(kgdm_pol$item_cbs_code))
  if (!is.null(mass_col)) {
    res_codes <- unique(c(2105L, 2106L, res_codes))
  }
  if (length(res_codes) == 0L) {
    return(df)
  }
  items_int <- as.integer(df$item_cbs_code)
  idx <- which(items_int %in% res_codes)
  if (length(idx) == 0L) {
    return(df)
  }
  if (!rlang::has_name(df, "polity_code")) {
    sub_out <- .apply_residue_kgdm(
      df[idx, , drop = FALSE],
      residue_kgdm,
      mass_col = mass_col
    )
    df$product_kgdm_kgfm[idx] <- sub_out$product_kgdm_kgfm
    return(df)
  }
  k_dt <- data.table::data.table(
    year = as.integer(kgdm_pol$year),
    polity_code = as.character(kgdm_pol$polity_code),
    item_cbs_code = as.integer(kgdm_pol$item_cbs_code),
    residue_kgdm_kgfm = as.numeric(kgdm_pol$residue_kgdm_kgfm)
  )
  k_valid <- !is.na(k_dt$year) &
    !is.na(k_dt$polity_code) &
    !is.na(k_dt$item_cbs_code)
  if (!all(k_valid)) {
    k_dt <- k_dt[k_valid]
  }
  if (
    anyDuplicated(k_dt, by = c("year", "polity_code", "item_cbs_code")) > 0L
  ) {
    sub_out <- .apply_residue_kgdm(
      df[idx, , drop = FALSE],
      residue_kgdm,
      mass_col = mass_col
    )
    df$product_kgdm_kgfm[idx] <- sub_out$product_kgdm_kgfm
    return(df)
  }
  q_dt <- data.table::data.table(
    year = as.integer(df$year[idx]),
    polity_code = as.character(df$polity_code[idx]),
    item_cbs_code = items_int[idx]
  )
  matched <- k_dt[
    q_dt,
    on = c("year", "polity_code", "item_cbs_code"),
    nomatch = NA
  ]$residue_kgdm_kgfm
  q_na <- is.na(q_dt$year) | is.na(q_dt$polity_code) | is.na(q_dt$item_cbs_code)
  if (any(q_na)) {
    matched[q_na] <- NA_real_
  }
  if (!is.null(mass_col)) {
    gap <- items_int[idx] %in% c(2105L, 2106L) & is.na(matched)
    if (any(gap)) {
      gap_df <- tibble::tibble(
        .item_cbs_code = items_int[idx][gap],
        residue_kgdm_kgfm = NA_real_
      )
      gap_df[[mass_col]] <- df[[mass_col]][idx][gap]
      .warn_residue_kgdm_gap(gap_df, mass_col)
    }
  }
  hit <- !is.na(matched)
  if (any(hit)) {
    df$product_kgdm_kgfm[idx[hit]] <- matched[hit]
  }
  df
}

# The feed-loss methods `.feed_loss_shares()` knows, the default first.
.feed_loss_methods <- function() {
  c("wirsenius", "flat", "none")
}

# Share of the CBS `feed` element (fresh matter) lost before intake, per item
# (whep#1420). FAOSTAT books storage and transport losses in its own `Losses`
# element, separate from `Feed`, so the `feed` element is already net of them;
# what is left is the loss between feed distributed and feed eaten.
#
# "wirsenius" (default) follows Wirsenius (2000), Human Use of Land and Organic
# Materials, PhD thesis, Chalmers University of Technology, section 3.1.5
# (pp. 98-99) and the feed-processing section of 3.1.2 (pp. 86-87):
# - FBS products: losses "taken directly" from the FBS waste element and none
#   added, so 0 here, where that element is already separate from `feed`.
#   Conversion by-products (brans, cakes, pulp, DDGS): "assumed to be zero".
# - Crop by-products (cereals straw and stover, etc.; WHEP's 2105 Straw and
#   2106 Other crop residues): "dry matter losses were uniformly set to 10
#   percent".
# - Harvested grass-legume and whole-cereals forage (2000 Fodder cereal and
#   grasses, 2001 Fodder legumes, 2003 Fodder mix): their distribution losses
#   are inside the hay-making and ensiling loss, "uniformly assumed to be 20
#   percent ... from the harvest (that is, cutting in field) to the actual
#   intake". Wirsenius feeds harvested forage only as hay or silage (his
#   Table 2.3), so the 20% here also reaches any fodder WHEP's CBS carries that
#   is fed fresh; that is the source's assumption, applied as published.
# - 2002 Fodder vegetables and roots is Wirsenius's "other animal forage
#   crops", which he does not ensile. His Table 3.21 (world, p. 126) books it
#   5.0 Tg DM of distribution and storage loss against 104 Tg DM supplied
#   (110 generated, 6 not recovered): 4.8%, used here as 0.05.
# - 3002 Temporary grassland stays at 0: WHEP books it as fresh grass with the
#   grazer feed type "grass", and Wirsenius's grazed "cropland pasture" has no
#   distribution loss (Table 3.21; p. 51, note 77: "distribution losses ... are
#   ... zero for the pasture flows"). The share of it that is mown for hay or
#   silage, which would carry the 20%, is not known.
# His shares are on dry matter; WHEP applies them to the fresh-matter `feed`
# before the dry-matter conversion, which is the same product.
#
# "flat" is the 10% loss on every item WHEP applied before whep#1420, carried
# over from the Global project's `animal_feed.r` ("A minimum of 10% feed loss is
# assumed"). Assumed, unverified: neither project gives a source. "none" takes
# the CBS `feed` element as intake. GLEAM 2.0 (FAO 2018, model description,
# revision 5, Table 3.4) does so for grains, by-products and silages (feed use
# efficiency 1); its below-one efficiencies for grass and crop residues act on
# the gross field yield, the step WHEP's residue recovery and feed-use share
# already take. Both stay selectable for sensitivity analysis.
.feed_loss_shares <- function(item_cbs_code, method = "wirsenius") {
  method <- rlang::arg_match(method, .feed_loss_methods())
  code <- as.integer(item_cbs_code)
  switch(
    method,
    none = rep(0, length(code)),
    flat = rep(0.1, length(code)),
    wirsenius = dplyr::case_when(
      code %in% c(2105L, 2106L) ~ 0.10,
      code %in% c(2000L, 2001L, 2003L) ~ 0.20,
      code %in% 2002L ~ 0.05,
      .default = 0
    )
  )
}

# Surface CBS feed mass this join cannot classify: an item_cbs_code with a
# non-zero `feed` element that is absent from `feed_taxonomy` (`feed_quality`
# stays NA) or has no matching `biomass_coefs` density (`avail_dm_t` stays
# NA). Either drops real feed supply from availability with no trace, unlike
# the demand-side steps (`.warn_dropped_mix`, `.warn_uncelled_demand`,
# `.warn_unsplit_intake`).
#
# Each item is named with its own tonnage and its own reason (whep#970): the
# code alone does not say whether the taxonomy or the `items_full` bridge is
# the gap, and the two need different fixes. Items tagged "non_feed" are an
# intentional exclusion, not a classification gap, so they are skipped on the
# density leg too, which the plain `is.na(avail_dm_t)` test did not do: CBS
# item 2899 "Miscellaneous" is both "non_feed" and unbridged, so any feed mass
# it ever carried would have been reported as lost to a gap when it is
# excluded by design.
.warn_unclassified_feed <- function(joined) {
  fq <- joined$feed_quality
  gap_idx <- which(
    !(fq %in% "non_feed") & (is.na(fq) | is.na(joined$avail_dm_t))
  )
  if (length(gap_idx) == 0L) {
    return(invisible(NULL))
  }
  gaps <- joined[gap_idx, , drop = FALSE] |>
    dplyr::summarise(
      feed_t = sum(.data$feed, na.rm = TRUE),
      .by = c("item_cbs_code", "item_cbs", "Name_biomass", "feed_quality")
    )
  labels <- sprintf(
    "%s (%s): %.0f t, %s",
    dplyr::coalesce(gaps$item_cbs, "not in items_full"),
    gaps$item_cbs_code,
    gaps$feed_t,
    .feed_gap_reason(gaps$feed_quality, gaps$Name_biomass)
  )
  cli::cli_warn(c(
    "{nrow(gaps)} CBS feed item{?s} could not be classified for national
     availability: {.val {labels}}.",
    i = "{round(sum(gaps$feed_t))} t of CBS feed mass is dropped (missing from
      {.field feed_taxonomy} or {.field biomass_coefs})."
  ))
  invisible(NULL)
}

# Why one CBS feed item failed to classify, so the warning says which table to
# repair.
.feed_gap_reason <- function(feed_quality, name_biomass) {
  dplyr::case_when(
    is.na(feed_quality) ~ "absent from feed_taxonomy",
    is.na(name_biomass) ~ "no Name_biomass in items_full",
    .default = paste0("no biomass_coefs row named ", name_biomass)
  )
}

# ---- Provincial grain (sub_territory = cell) --------------------------------

# Run the local-grain allocation: national category demand + Bouwman mix,
# distributed to cells by each cell's share of the category's livestock, then
# allocated by redistribute_feed with national CBS feed served to every cell
# (feed_scale "national") and per-cell grass bounding the pasture sink
# (options$grass_availability, keyed by sub_territory). Returns the raw result
# and the per-animal reverse-split weights. `spatial` carries the per-cell inputs
# (cell_shares = per-cell head shares, grass_avail = per-cell grass ceiling).
.run_redistribute_local <- function(
  production,
  cbs,
  demand_tier,
  spatial,
  data = .feed_demand_data(),
  run = list(
    distribute_surplus = FALSE,
    feed_eligibility = "feed_table",
    grass_shortage = "drop"
  )
) {
  run <- utils::modifyList(
    list(
      distribute_surplus = FALSE,
      feed_eligibility = "feed_table",
      grass_shortage = "drop"
    ),
    run
  )
  grass_shortage <- rlang::arg_match0(
    run$grass_shortage,
    .grass_shortage_methods(),
    arg_nm = "grass_shortage"
  )
  entered <- .feed_enter_legacy(production, cbs, data, spatial = spatial)
  production <- entered$production
  cbs <- entered$cbs
  data <- entered$data
  spatial <- entered$spatial
  codes <- .build_feed_demand_codes(production, demand_tier, data)
  demand_total <- .aggregate_demand_to_category(codes, data$crosswalk)
  feed_demand <- .build_feed_mix(demand_total, data) |>
    .distribute_demand_to_cells(spatial$cell_shares)
  feed_avail <- cbs |>
    .build_feed_avail_national(
      residue_kgdm = data$residue_kgdm,
      feed_loss = data$feed_loss %||% "wirsenius"
    ) |>
    .add_scavenging_avail(feed_demand)
  options <- .with_feed_eligibility(
    list(
      grass_availability = spatial$grass_avail,
      distribute_surplus = run$distribute_surplus
    ),
    run$feed_eligibility,
    data$crosswalk
  )
  result <- redistribute_feed(feed_demand, feed_avail, options = options)
  border_donated <- NULL
  allowance <- spatial$grass_border_allowance
  if (!is.null(allowance) && allowance > 0) {
    bordered <- .apply_grass_border_grazing(
      result,
      spatial$grass_avail,
      allowance,
      return_donated = TRUE
    )
    result <- bordered$result
    border_donated <- bordered$donated
  }
  if (grass_shortage != "drop") {
    result <- .apply_grass_shortage(
      result,
      spatial$grass_avail,
      method = grass_shortage,
      border_donated = border_donated
    )
  }
  result <- .stamp_grass_shortage(result, grass_shortage)
  code_shares <- .demand_code_shares(codes, data$crosswalk)
  if (!is.null(entered$legacy_map)) {
    result <- .feed_exit_legacy_redist(result, entered$legacy_map)
    code_shares <- .feed_exit_legacy_cbs(code_shares, entered$legacy_map)
  }
  list(
    result = result,
    code_shares = code_shares
  )
}

# Distribute national feed demand to cells: each (year, territory, category)
# demand row is split across the territory's cells by `cell_share` (the cell's
# share of the category's livestock heads), which sums to 1 per category so the
# total is conserved. The mix shares are polity-level, so distributing the mixed
# demand is equivalent to mixing per cell.
.distribute_demand_to_cells <- function(feed_demand, cell_shares) {
  if (nrow(feed_demand) == 0L) {
    return(whep_carry_access(feed_demand, cell_shares))
  }
  cs_dt <- .normalise_cell_shares_dt(cell_shares)
  .warn_uncelled_demand(feed_demand, cs_dt)
  if (nrow(cs_dt) == 0L) {
    return(whep_carry_access(.empty_feed_demand(), feed_demand, cell_shares))
  }
  fd_dt <- data.table::setDT(list(
    year = as.integer(feed_demand$year),
    territory = as.character(feed_demand$territory),
    livestock_category = as.character(feed_demand$livestock_category),
    item_cbs_code = feed_demand$item_cbs_code,
    feed_group = feed_demand$feed_group,
    feed_quality = feed_demand$feed_quality,
    demand_dm_t = as.numeric(feed_demand$demand_dm_t),
    fixed_demand = feed_demand$fixed_demand
  ))
  joined <- cs_dt[
    fd_dt,
    on = c("year", "territory", "livestock_category"),
    allow.cartesian = TRUE,
    nomatch = NULL
  ]
  n <- nrow(joined)
  yr_out <- if (is.double(feed_demand$year)) {
    as.numeric(joined$year)
  } else {
    joined$year
  }
  out <- tibble::new_tibble(
    list(
      year = yr_out,
      territory = joined$territory,
      sub_territory = joined$sub_territory,
      livestock_category = joined$livestock_category,
      item_cbs_code = joined$item_cbs_code,
      feed_group = joined$feed_group,
      feed_quality = joined$feed_quality,
      demand_dm_t = joined$demand_dm_t * joined$cell_share,
      fixed_demand = joined$fixed_demand
    ),
    nrow = n
  )
  whep_carry_access(out, feed_demand, cell_shares)
}

# Renormalise cell shares to sum to 1 per (year, territory, livestock_category)
# so per-cell heads that do not sum exactly to 1 (rounding, partial coverage,
# border cells split across polities) neither drop nor inflate the distributed
# demand. Reuses the demand-share semantics (equal split if a group sums to 0).
.normalise_cell_shares_dt <- function(cell_shares) {
  if (nrow(cell_shares) == 0L) {
    return(data.table::data.table(
      year = integer(),
      territory = character(),
      livestock_category = character(),
      sub_territory = character(),
      cell_share = numeric()
    ))
  }
  dt <- data.table::setDT(list(
    year = as.integer(cell_shares$year),
    territory = as.character(cell_shares$territory),
    livestock_category = as.character(cell_shares$livestock_category),
    sub_territory = as.character(cell_shares$sub_territory),
    .fi_x = pmax(
      data.table::fcoalesce(as.numeric(cell_shares$cell_share), 0),
      0
    )
  ))
  by_cols <- c("year", "territory", "livestock_category")
  dt[, `:=`(.fi_tot = sum(.fi_x), .fi_n = .N), by = by_cols]
  data.table::set(
    dt,
    j = "cell_share",
    value = data.table::fifelse(
      dt$.fi_tot > 0,
      dt$.fi_x / dt$.fi_tot,
      1 / dt$.fi_n
    )
  )
  dt[, c(".fi_x", ".fi_tot", ".fi_n") := NULL]
  dt
}

.normalise_cell_shares <- function(cell_shares) {
  if (nrow(cell_shares) == 0L) {
    return(cell_shares)
  }
  dt <- .normalise_cell_shares_dt(cell_shares)
  whep_carry_access(
    tibble::new_tibble(as.list(dt), nrow = nrow(dt)),
    cell_shares
  )
}

# Stable per-cell id (sub_territory) from the 0.5-degree cell centre, shared by
# the grass and livestock cell bridges so their cells align.
.cell_id <- function(lon, lat) {
  sprintf("%.2f_%.2f", lon, lat)
}

# Map gridded grass availability to the local grass_availability schema:
# each 0.5-degree cell becomes a sub_territory under its polity (territory =
# polity_code), and a border cell's grass is split across its polities by the
# SAME share build_gridded_livestock() splits the heads by. The result is the
# per-cell forage ceiling redistribute_feed binds the pasture sink to.
#
# The share is read through .normalize_country_grid(), so every name the heads
# accept (`cell_area_frac`, `polity_frac`, ...) is accepted here too, and a
# support with none is refused (S-A5). This used to read `polity_frac` only and
# default to 1 without it; the polycell support the local grain reads by
# default names its share `cell_area_frac`, so each polity of a border cell was
# given the whole cell's grass (whep#1300).
.grass_to_cells <- function(grass, cell_polity) {
  cp <- .normalize_country_grid(cell_polity, "cell_polity")
  if (nrow(grass) == 0L) {
    if (
      rlang::has_name(cp, "polity_code") ||
        rlang::has_name(cp, "reporting_polity_code") ||
        rlang::has_name(cp, "year")
    ) {
      .feed_ensure_polity(cp)
    }
    return(whep_carry_access(
      tibble::tibble(
        year = integer(),
        territory = character(),
        sub_territory = character(),
        grass_avail_dm_t = numeric()
      ),
      grass,
      cell_polity
    ))
  }
  g_yr <- as.integer(grass$year)
  g_lon <- round(as.numeric(grass$lon), 2)
  g_lat <- round(as.numeric(grass$lat), 2)
  grass_dt <- data.table::setDT(list(
    year = g_yr,
    .fi_mid = as.integer(round(g_lon * 100)),
    .fi_n = as.integer(round(g_lat * 100)),
    lon = g_lon,
    lat = g_lat,
    grass_avail_dm_t = as.numeric(grass$grass_avail_dm_t)
  ))
  cp <- .grass_cell_polity_key(cp, sort(unique(g_yr)))
  time_cols <- intersect(
    c(
      "year",
      "valid_from",
      "valid_to",
      "start_year",
      "end_year",
      "from_year",
      "to_year"
    ),
    names(cp)
  )
  joined <- if (length(time_cols) > 0L) {
    .join_grass_cells_by_year(grass_dt, cp, time_cols)
  } else {
    cp_dt <- data.table::setDT(list(
      .fi_mid = as.integer(round(round(as.numeric(cp$lon), 2) * 100)),
      .fi_n = as.integer(round(round(as.numeric(cp$lat), 2) * 100)),
      polity_code = as.character(cp$polity_code),
      polity_frac = as.numeric(cp$cell_area_frac)
    ))
    cp_dt[
      grass_dt,
      on = c(".fi_mid", ".fi_n"),
      allow.cartesian = TRUE,
      nomatch = NULL
    ]
  }
  whep_carry_access(
    tibble::new_tibble(
      list(
        year = as.integer(joined$year),
        territory = as.character(joined$polity_code),
        sub_territory = .cell_id(joined$lon, joined$lat),
        grass_avail_dm_t = joined$grass_avail_dm_t * joined$polity_frac
      ),
      nrow = nrow(joined)
    ),
    grass,
    cell_polity
  )
}

# Resolve a cell_polity table to polity_code. Supports that already carry
# polity_code, reporting_polity_code, or year go straight through
# .feed_ensure_polity(); yearless area_code supports (such as
# build_cell_polity(area_key = "polity_area", year = yr, ...)) resolve each
# grass year so historical area codes map to that year's polity (#1811).
.grass_cell_polity_key <- function(cp, yrs) {
  if (
    rlang::has_name(cp, "polity_code") ||
      rlang::has_name(cp, "reporting_polity_code") ||
      rlang::has_name(cp, "year")
  ) {
    return(.feed_ensure_polity(cp))
  }
  has_validity <- any(
    c(
      "valid_from",
      "valid_to",
      "start_year",
      "end_year",
      "from_year",
      "to_year"
    ) %in%
      names(cp)
  )
  purrr::map(yrs, function(yr) {
    cp_yr <- if (has_validity) .filter_country_grid_year(cp, yr) else cp
    codes <- unique(cp_yr$area_code)
    lookup <- .feed_ensure_polity(tibble::tibble(
      area_code = codes,
      year = as.integer(yr)
    ))
    cp_yr$polity_code <- lookup$polity_code[match(cp_yr$area_code, codes)]
    cp_yr$year <- as.integer(yr)
    cp_yr$area_code <- NULL
    cp_yr
  }) |>
    dplyr::bind_rows()
}

.join_grass_cells_by_year <- function(grass_dt, cp, time_cols) {
  yrs <- sort(unique(grass_dt$year))
  parts <- lapply(yrs, function(yr) {
    cp_yr <- .filter_country_grid_year(cp, yr)
    if (nrow(cp_yr) == 0L) {
      return(NULL)
    }
    cp_dt <- data.table::setDT(list(
      .fi_mid = as.integer(round(round(as.numeric(cp_yr$lon), 2) * 100)),
      .fi_n = as.integer(round(round(as.numeric(cp_yr$lat), 2) * 100)),
      polity_code = as.character(cp_yr$polity_code),
      polity_frac = as.numeric(cp_yr$cell_area_frac)
    ))
    g_yr <- grass_dt[year == yr]
    cp_dt[
      g_yr,
      on = c(".fi_mid", ".fi_n"),
      allow.cartesian = TRUE,
      nomatch = NULL
    ]
  })
  parts <- parts[!vapply(parts, is.null, logical(1L))]
  if (length(parts) == 0L) {
    return(data.table::data.table(
      year = integer(),
      polity_code = character(),
      lon = numeric(),
      lat = numeric(),
      grass_avail_dm_t = numeric(),
      polity_frac = numeric()
    ))
  }
  if (length(parts) == 1L) parts[[1L]] else data.table::rbindlist(parts)
}

# Per-cell livestock head shares for the demand distribution: map each gridded
# species_group to its feed livestock_category, sum heads per (year, territory,
# category, cell), and normalise to the cell's share of that category's heads in
# the polity. Gridded heads already carry their polity key, so no cell->polity
# join is needed.
.heads_to_cell_shares <- function(
  gridded_heads,
  mapping = .species_group_to_category()
) {
  gridded_heads <- .feed_ensure_polity(gridded_heads)
  if (nrow(gridded_heads) == 0L || nrow(mapping) == 0L) {
    return(tibble::tibble(
      year = integer(),
      territory = character(),
      livestock_category = character(),
      sub_territory = character(),
      cell_share = numeric()
    ))
  }
  gh_dt <- data.table::data.table(
    year = as.integer(gridded_heads$year),
    polity_code = as.character(gridded_heads$polity_code),
    species_group = as.character(gridded_heads$species_group),
    lon = as.numeric(gridded_heads$lon),
    lat = as.numeric(gridded_heads$lat),
    heads = as.numeric(gridded_heads$heads)
  )
  map_dt <- data.table::data.table(
    species_group = as.character(mapping$species_group),
    livestock_category = as.character(mapping$livestock_category)
  )
  joined <- map_dt[
    gh_dt,
    on = "species_group",
    nomatch = NULL,
    allow.cartesian = TRUE
  ]
  if (nrow(joined) == 0L) {
    return(tibble::tibble(
      year = integer(),
      territory = character(),
      livestock_category = character(),
      sub_territory = character(),
      cell_share = numeric()
    ))
  }
  agg <- joined[,
    .(heads = sum(heads, na.rm = TRUE)),
    by = c("year", "polity_code", "livestock_category", "lon", "lat")
  ]
  data.table::set(
    agg,
    j = ".fi_x",
    value = pmax(data.table::fcoalesce(agg$heads, 0), 0)
  )
  agg[,
    `:=`(.fi_tot = sum(.fi_x), .fi_n = .N),
    by = c("year", "polity_code", "livestock_category")
  ]
  whep_carry_access(
    tibble::new_tibble(
      list(
        year = agg$year,
        territory = agg$polity_code,
        livestock_category = agg$livestock_category,
        sub_territory = .cell_id(agg$lon, agg$lat),
        cell_share = data.table::fifelse(
          agg$.fi_tot > 0,
          agg$.fi_x / agg$.fi_tot,
          1 / agg$.fi_n
        )
      ),
      nrow = nrow(agg)
    ),
    gridded_heads
  )
}

# Gridded livestock species_group -> feed livestock_category. Many-to-many where
# the gridded data is coarser than the feed categories: sheep_goats and equines
# each share their spatial pattern across two categories (the grids do not
# separate them); cattle_non_dairy + buffalo both inform Cattle_meat; the three
# poultry grids (broilers, layers, other poultry) all inform Poultry; camels +
# other inform Other, and Rabbits borrow the `other` pattern (no rabbit grid).
# An MVP mapping to refine if finer gridded layers become available.
.species_group_to_category <- function() {
  tibble::tribble(
    ~species_group,
    ~livestock_category,
    "cattle_dairy",
    "Cattle_milk",
    "cattle_non_dairy",
    "Cattle_meat",
    "buffalo",
    "Cattle_meat",
    "sheep_goats",
    "Sheep",
    "sheep_goats",
    "Goats",
    "pigs",
    "Pigs",
    "poultry",
    "Poultry",
    "chickens_broilers",
    "Poultry",
    "chickens_layers",
    "Poultry",
    "equines",
    "Horses",
    "equines",
    "Donkeys_mules",
    "camels",
    "Other",
    "other",
    "Other",
    "other",
    "Rabbits"
  )
}

# Surface demand the cell distribution would silently drop: a (year, territory,
# category) with no per-cell share (no gridded livestock for that category).
.warn_uncelled_demand <- function(feed_demand, cell_shares) {
  pos <- which(!is.na(feed_demand$demand_dm_t) & feed_demand$demand_dm_t > 0)
  if (length(pos) == 0L) {
    return(invisible(NULL))
  }
  if (nrow(cell_shares) == 0L) {
    miss <- seq_along(pos)
  } else {
    fd_dt <- data.table::setDT(list(
      year = as.integer(feed_demand$year[pos]),
      territory = as.character(feed_demand$territory[pos]),
      livestock_category = as.character(feed_demand$livestock_category[pos])
    ))
    cs_keys <- unique(data.table::setDT(list(
      year = as.integer(cell_shares$year),
      territory = as.character(cell_shares$territory),
      livestock_category = as.character(cell_shares$livestock_category)
    )))
    miss <- fd_dt[
      !cs_keys,
      on = c("year", "territory", "livestock_category"),
      which = TRUE
    ]
  }
  if (length(miss) == 0L) {
    return(invisible(NULL))
  }
  u_idx <- pos[miss]
  dropped <- round(sum(feed_demand$demand_dm_t[u_idx], na.rm = TRUE))
  cats <- unique(feed_demand$livestock_category[u_idx])
  cli::cli_warn(c(
    "No per-cell share for {length(cats)} category-territory
     combination{?s}: {dropped} t DM of demand is dropped from the local
     allocation.",
    i = "Provide {.field cell_shares} (per-cell livestock heads) for the
      {cli::qty(length(cats))}missing categor{?y/ies}."
  ))
  invisible(NULL)
}

# ---- Phase 5b: grass border grazing -----------------------------------------

# Border grazing: a grass-deficit cell accesses a small fraction (`allowance`,
# the border-strip ratio grazing-range / cell-width, ~0.1 at 0.5 degree) of its
# eight immediate (king-move) same-polity neighbours' UNUSED grass, since animals
# near a cell edge graze across it. The recovered grass is added as intake to the
# deficit cell (it may exceed the cell's own per-cell ceiling, bounded by the
# neighbours' surplus), so the total still respects the global grass available.
# Empirically a ~1% correction at 0.5 degree (the surplus is mostly far from the
# deficit), so this is the immediate-neighbour version, not a long-range buffer.
.apply_grass_border_grazing <- function(
  result,
  grass_availability,
  allowance,
  return_donated = FALSE
) {
  is_sink <- !is.na(result$feed_quality) &
    result$feed_quality == "grass" &
    is.na(result$item_cbs_code) &
    !is.na(result$hierarchy_level) &
    result$hierarchy_level == "6_grassland_unlimited"
  if (!any(is_sink)) {
    return(.border_grazing_return(
      whep_carry_access(result, grass_availability),
      .empty_border_donated(),
      return_donated
    ))
  }
  s_idx <- which(is_sink)
  sink <- result[s_idx, , drop = FALSE]
  pair <- .grass_border_cells(sink, grass_availability) |>
    .grass_border_pair_flows(allowance)
  flows <- pair$received
  if (nrow(flows) == 0L) {
    return(.border_grazing_return(
      whep_carry_access(result, grass_availability),
      .empty_border_donated(),
      return_donated
    ))
  }
  rows <- .grass_border_rows(sink, flows)
  if (nrow(rows) == 0L) {
    return(.border_grazing_return(
      whep_carry_access(result, grass_availability),
      .empty_border_donated(),
      return_donated
    ))
  }
  combined <- data.table::rbindlist(
    list(result, rows),
    use.names = TRUE,
    fill = TRUE
  )
  out <- whep_carry_access(
    .rf_dt_to_tibble(combined),
    result,
    grass_availability
  )
  .border_grazing_return(out, pair$donated, return_donated)
}

.border_grazing_return <- function(result, donated, return_donated) {
  if (isTRUE(return_donated)) {
    list(result = result, donated = donated)
  } else {
    result
  }
}

# Unmet demand for a grass-sink row. `scaling_factor` reflects intake from all
# prior levels (straw, fodder, concentrates, grass, and grass-deficit
# substitutes), so `demand_dm_t * pmax(0, 1 - scaling_factor)` gives the true
# remainder without double-counting non-grass intake.
.grass_row_unmet <- function(demand_dm_t, scaling_factor) {
  sf <- data.table::fcoalesce(as.numeric(scaling_factor), 1)
  dm <- pmax(0, data.table::fcoalesce(as.numeric(demand_dm_t), 0))
  dm * pmax(0, 1 - sf)
}

# Per-cell grass balance: capped grass intake, ceiling, surplus, and the unmet
# demand across grass-sink rows (so border grazing tops up only the remainder
# and a cell's total intake never exceeds its demand).
.grass_border_cells <- function(sink, grass_availability) {
  keys <- c("year", "territory", "sub_territory")
  s_dt <- data.table::setDT(list(
    year = as.integer(sink$year),
    territory = as.character(sink$territory),
    sub_territory = as.character(sink$sub_territory),
    .fi_x = as.numeric(sink$intake_dm_t),
    .fi_tot = .grass_row_unmet(sink$demand_dm_t, sink$scaling_factor)
  ))
  per_cell <- s_dt[,
    .(
      intake = sum(.fi_x, na.rm = TRUE),
      deficit = sum(.fi_tot, na.rm = TRUE)
    ),
    by = keys
  ]
  if (!is.null(grass_availability) && nrow(grass_availability) > 0L) {
    ga_dt <- data.table::setDT(list(
      year = as.integer(grass_availability$year),
      territory = as.character(grass_availability$territory),
      sub_territory = as.character(grass_availability$sub_territory),
      .fi_x = as.numeric(grass_availability$grass_avail_dm_t)
    ))
    ceil_dt <- ga_dt[, .(ceil = sum(.fi_x, na.rm = TRUE)), by = keys]
    out_dt <- ceil_dt[per_cell, on = keys]
    ceil_v <- data.table::fcoalesce(out_dt$ceil, 0)
  } else {
    out_dt <- per_cell
    ceil_v <- numeric(nrow(out_dt))
  }
  surp_v <- pmax(0, ceil_v - out_dt$intake)
  coords <- .parse_cell_id(out_dt$sub_territory)
  yr_out <- if (is.double(sink$year)) as.numeric(out_dt$year) else out_dt$year
  tibble::new_tibble(
    list(
      year = yr_out,
      territory = out_dt$territory,
      sub_territory = out_dt$sub_territory,
      intake = out_dt$intake,
      deficit = out_dt$deficit,
      ceil = ceil_v,
      surplus = surp_v,
      lon = coords$lon,
      lat = coords$lat
    ),
    nrow = nrow(out_dt)
  )
}

# Each surplus cell offers `allowance` x surplus to its same-polity king-move
# deficit neighbours, shared in proportion to their deficit; a deficit cell's
# received grass is the sum of inflows, capped at its deficit.
.grass_border_flows <- function(cells, allowance) {
  .grass_border_pair_flows(cells, allowance)$received
}

# Compute both receiver-side inflows (`received`) and donor-side outflows
# (`donated`) with exact conservation (`sum(donated) == sum(received)` per
# polity-year), scaling each edge by `pmin(1, deficit / raw_received)` when a
# deficit cell's inflows exceed its remaining deficit.
.grass_border_pair_flows <- function(cells, allowance) {
  s_idx <- which(!is.na(cells$surplus) & cells$surplus > 1e-9)
  d_idx <- which(!is.na(cells$deficit) & cells$deficit > 1e-9)
  if (length(s_idx) == 0L || length(d_idx) == 0L) {
    return(list(
      received = .empty_border_flows(),
      donated = .empty_border_donated()
    ))
  }
  dlon_i <- c(-50L, 0L, 50L, -50L, 50L, -50L, 0L, 50L)
  dlat_i <- c(-50L, -50L, -50L, 0L, 0L, 50L, 50L, 50L)
  n_s <- length(s_idx)
  s_yr <- as.integer(cells$year[s_idx])
  s_terr <- as.character(cells$territory[s_idx])
  s_cell <- as.character(cells$sub_territory[s_idx])
  s_lon_i <- as.integer(round(as.numeric(cells$lon[s_idx]) * 100))
  s_lat_i <- as.integer(round(as.numeric(cells$lat[s_idx]) * 100))
  s_surp <- as.numeric(cells$surplus[s_idx])

  cand_dt <- data.table::setDT(list(
    year = rep.int(s_yr, 8L),
    territory = rep.int(s_terr, 8L),
    source_cell = rep.int(s_cell, 8L),
    surplus = rep.int(s_surp, 8L),
    .fi_mid = rep.int(s_lon_i, 8L) + rep(dlon_i, each = n_s),
    .fi_n = rep.int(s_lat_i, 8L) + rep(dlat_i, each = n_s)
  ))
  def_dt <- data.table::setDT(list(
    year = as.integer(cells$year[d_idx]),
    territory = as.character(cells$territory[d_idx]),
    sub_territory = as.character(cells$sub_territory[d_idx]),
    .fi_mid = as.integer(round(as.numeric(cells$lon[d_idx]) * 100)),
    .fi_n = as.integer(round(as.numeric(cells$lat[d_idx]) * 100)),
    .gs_dem = as.numeric(cells$deficit[d_idx])
  ))
  edges <- def_dt[
    cand_dt,
    on = c("year", "territory", ".fi_mid", ".fi_n"),
    allow.cartesian = TRUE,
    nomatch = NULL
  ]
  if (nrow(edges) == 0L) {
    return(list(
      received = .empty_border_flows(),
      donated = .empty_border_donated()
    ))
  }
  edges[,
    .fi_tot := sum(.gs_dem),
    by = c("year", "territory", "source_cell")
  ]
  edges[, .fi_x := allowance * surplus * .gs_dem / .fi_tot]
  edges[,
    .fi_tot := sum(.fi_x, na.rm = TRUE),
    by = c("year", "territory", "sub_territory")
  ]
  edges[,
    .fi_x := .fi_x *
      data.table::fifelse(.fi_tot > 0, pmin(1, .gs_dem / .fi_tot), 0)
  ]

  rec_dt <- edges[,
    .(received = sum(.fi_x, na.rm = TRUE)),
    by = c("year", "territory", "sub_territory")
  ]
  don_dt <- edges[,
    .(donated = sum(.fi_x, na.rm = TRUE)),
    by = c("year", "territory", "source_cell")
  ]
  yr_is_dbl <- is.double(cells$year)
  received <- tibble::new_tibble(
    list(
      year = if (yr_is_dbl) as.numeric(rec_dt$year) else rec_dt$year,
      territory = rec_dt$territory,
      sub_territory = rec_dt$sub_territory,
      received = rec_dt$received
    ),
    nrow = nrow(rec_dt)
  )
  donated <- tibble::new_tibble(
    list(
      year = if (yr_is_dbl) as.numeric(don_dt$year) else don_dt$year,
      territory = don_dt$territory,
      sub_territory = don_dt$source_cell,
      donated = don_dt$donated
    ),
    nrow = nrow(don_dt)
  )
  list(received = received, donated = donated)
}

.empty_border_donated <- function() {
  tibble::tibble(
    year = integer(),
    territory = character(),
    sub_territory = character(),
    donated = numeric()
  )
}

# Split each deficit cell's recovered grass across its grass-sink rows in
# proportion to their unmet demand, and emit them as border-grazing intake.
.grass_border_rows <- function(sink, flows) {
  keys <- c("year", "territory", "sub_territory")
  s_dt <- data.table::setDT(list(
    year = as.integer(sink$year),
    territory = as.character(sink$territory),
    sub_territory = as.character(sink$sub_territory),
    livestock_category = as.character(sink$livestock_category),
    .fi_x = .grass_row_unmet(sink$demand_dm_t, sink$scaling_factor)
  ))
  f_dt <- data.table::setDT(list(
    year = as.integer(flows$year),
    territory = as.character(flows$territory),
    sub_territory = as.character(flows$sub_territory),
    received = as.numeric(flows$received)
  ))
  rows <- f_dt[s_dt, on = keys, nomatch = NULL]
  if (nrow(rows) == 0L) {
    return(sink[0L, , drop = FALSE])
  }
  rows[, .fi_tot := sum(.fi_x, na.rm = TRUE), by = keys]
  rows[,
    .fi_x := data.table::fifelse(
      .fi_tot > 0,
      received * .fi_x / .fi_tot,
      0
    )
  ]
  rows <- rows[.fi_x > 1e-9]
  n <- nrow(rows)
  if (n == 0L) {
    return(sink[0L, , drop = FALSE])
  }
  yr_out <- if (is.double(sink$year)) as.numeric(rows$year) else rows$year
  tibble::new_tibble(
    list(
      year = yr_out,
      territory = rows$territory,
      sub_territory = rows$sub_territory,
      livestock_category = rows$livestock_category,
      item_cbs_code = rep.int(NA_integer_, n),
      feed_group = rep.int("grass", n),
      feed_quality = rep.int("grass", n),
      # 0, not the sink row's demand: the grass demand is already carried on the
      # 6_grassland_unlimited row, so a demand sum across levels never double-counts.
      demand_dm_t = numeric(n),
      intake_dm_t = rows$.fi_x,
      scaling_factor = rep.int(NA_real_, n),
      hierarchy_level = rep.int("8_grass_border_grazing", n),
      requested_item = rep.int(NA_integer_, n),
      source_compartment = rows$sub_territory,
      fixed_demand = rep.int(TRUE, n)
    ),
    nrow = n
  )
}

# Parse "lon_lat" cell ids back to numeric coordinates.
.parse_cell_id <- function(sub_territory) {
  n <- length(sub_territory)
  if (n > 1000L) {
    u <- unique(sub_territory)
    parts <- stringr::str_split_fixed(u, "_", 2)
    idx <- match(sub_territory, u)
    return(list(
      lon = as.numeric(parts[, 1])[idx],
      lat = as.numeric(parts[, 2])[idx]
    ))
  }
  parts <- stringr::str_split_fixed(sub_territory, "_", 2)
  list(lon = as.numeric(parts[, 1]), lat = as.numeric(parts[, 2]))
}

# The eight king-move neighbour offsets on the 0.5-degree grid.
.king_move_offsets <- function() {
  g <- expand.grid(dlon = c(-0.5, 0, 0.5), dlat = c(-0.5, 0, 0.5))
  g[!(g$dlon == 0 & g$dlat == 0), , drop = FALSE]
}

.empty_border_flows <- function() {
  tibble::tibble(
    year = integer(),
    territory = character(),
    sub_territory = character(),
    received = numeric()
  )
}

# ---- Phase 6: reshape to the get_feed_intake contract -----------------------

# Reshape the raw redistribute_feed result to the get_feed_intake contract:
# reverse-split each livestock_category's intake to its live animals (by the
# Engine-1 demand share), label each allocated item with its Bouwman feed type,
# and convert dry matter to fresh matter. The allocator is demand-pull, so every
# allocated tonne is eaten: supply = intake and loss = 0 (underfeeding is carried
# by redistribute's scaling_factor, not by a loss term).
.reshape_redistribute_intake <- function(
  result,
  code_shares,
  data = .reshape_data(),
  local = FALSE
) {
  raw_result <- result
  raw_shares <- code_shares
  is_legacy <- .is_legacy_area_frame(code_shares)
  legacy_map <- NULL
  if (is_legacy) {
    entered <- .feed_enter_legacy(code_shares, data = data)
    code_shares <- entered$production
    data <- entered$data
    legacy_map <- entered$legacy_map
  } else {
    code_shares <- .feed_ensure_polity(code_shares)
  }
  if (nrow(result) == 0L) {
    empty <- .empty_feed_intake(local)
    return(whep_carry_access(
      .feed_exit_legacy_cbs(empty, legacy_map),
      raw_result,
      raw_shares
    ))
  }
  residue_kgdm <- data$residue_kgdm
  if (is.data.frame(residue_kgdm)) {
    residue_kgdm <- .ensure_residue_kgdm_polity(residue_kgdm)
  }

  pol_all <- as.character(result$territory)
  yr_all <- as.integer(result$year)
  if (is_legacy && !is.null(legacy_map) && nrow(legacy_map) > 0L) {
    r_key <- paste0(yr_all, "\r", pol_all)
    a_key <- paste0(legacy_map$year, "\r", legacy_map$area_code)
    idx <- data.table::chmatch(r_key, a_key)
    hit <- !is.na(idx)
    if (any(hit)) {
      pol_all[hit] <- legacy_map$polity_code[idx[hit]]
    }
  }

  dm_all <- as.numeric(result$intake_dm_t)
  pos <- which(!is.na(dm_all) & dm_all > 0)
  if (length(pos) == 0L) {
    empty <- .empty_feed_intake(local)
    return(whep_carry_access(
      .feed_exit_legacy_cbs(empty, legacy_map),
      raw_result,
      raw_shares
    ))
  }

  lc_all <- as.character(result$livestock_category)
  if (nrow(code_shares) == 0L) {
    .emit_unsplit_intake_warn(dm_all[pos], lc_all[pos])
    empty <- .empty_feed_intake(local)
    return(whep_carry_access(
      .feed_exit_legacy_cbs(empty, legacy_map),
      raw_result,
      raw_shares
    ))
  }

  cs_dt <- data.table::setDT(list(
    year = as.integer(code_shares$year),
    polity_code = as.character(code_shares$polity_code),
    livestock_category = as.character(code_shares$livestock_category),
    live_anim_code = as.integer(code_shares$live_anim_code),
    code_share = as.numeric(code_shares$code_share)
  ))
  cs_keys <- unique(cs_dt[, .(year, polity_code, livestock_category)])
  cs_keys[, .fi_mid := seq_len(.N)]

  # Match positive-intake rows to dense integer `(year, polity_code, category)`
  # IDs once and reuse those IDs for both the unsplit warning and animal split.
  pos_dt <- data.table::setDT(list(
    year = yr_all[pos],
    polity_code = pol_all[pos],
    livestock_category = lc_all[pos]
  ))
  gid_pos <- cs_keys[
    pos_dt,
    on = c("year", "polity_code", "livestock_category"),
    .fi_mid
  ]
  miss <- which(is.na(gid_pos))
  if (length(miss) > 0L) {
    unm <- pos[miss]
    .emit_unsplit_intake_warn(dm_all[unm], lc_all[unm])
  }

  ic_pos <- as.integer(result$item_cbs_code[pos])
  fg_pos <- as.character(result$feed_group[pos])
  is_gs <- is.na(ic_pos) & !is.na(fg_pos) & fg_pos == "grass"
  if (any(is_gs)) {
    ic_pos[is_gs] <- 3000L
  }
  is_sub_pos <- !is.na(fg_pos) & fg_pos == "substitute"
  keep_sub <- which((!is.na(ic_pos) | is_sub_pos) & !is.na(gid_pos))
  if (length(keep_sub) == 0L) {
    empty <- .empty_feed_intake(local)
    return(whep_carry_access(
      .feed_exit_legacy_cbs(empty, legacy_map),
      raw_result,
      raw_shares
    ))
  }

  k_idx <- pos[keep_sub]
  k_gid <- gid_pos[keep_sub]
  ic_k <- ic_pos[keep_sub]
  is_sub_k <- is_sub_pos[keep_sub]
  dm_k <- dm_all[k_idx]

  # Label feed_type and fresh-matter density before expanding to live animals.
  ft_idx <- match(ic_k, as.integer(data$item_feedtype$item_cbs_code))
  ft_k <- as.character(data$item_feedtype$feed_type[ft_idx])
  ft_k[is.na(ft_k)] <- "crops"
  if (any(is_sub_k)) {
    ft_k[is_sub_k] <- "residues"
  }

  kg_idx <- match(ic_k, as.integer(data$item_kgdm$item_cbs_code))
  kgdm_k <- as.numeric(data$item_kgdm$product_kgdm_kgfm[kg_idx])
  kgdm_k <- .apply_residue_kgdm_vec(
    yr_all[k_idx],
    pol_all[k_idx],
    ic_k,
    kgdm_k,
    residue_kgdm
  )
  if (any(is_sub_k)) {
    kgdm_k[is_sub_k] <- 0.9
  }
  intake_k <- dm_k / kgdm_k

  has_sub_col <- rlang::has_name(result, "sub_territory")
  sub_k <- if (has_sub_col) result$sub_territory[k_idx] else NULL
  has_sub <- local || (has_sub_col && any(!is.na(sub_k)))

  pre_list <- list(
    .fi_mid = k_gid,
    item_cbs_code = ic_k,
    feed_type = ft_k,
    intake = intake_k,
    intake_dry_matter = dm_k
  )
  if (has_sub) {
    pre_list$sub_territory <- sub_k
    by_pre <- c(".fi_mid", "sub_territory", "item_cbs_code", "feed_type")
  } else {
    by_pre <- c(".fi_mid", "item_cbs_code", "feed_type")
  }
  pre_dt <- data.table::setDT(pre_list)
  agg_pre <- pre_dt[,
    .(
      intake = sum(intake, na.rm = TRUE),
      intake_dry_matter = sum(intake_dry_matter, na.rm = TRUE)
    ),
    by = by_pre
  ]

  cs_exp <- cs_keys[cs_dt, on = c("year", "polity_code", "livestock_category")]
  cs_exp <- cs_exp[!is.na(code_share) & code_share > 0]
  if (nrow(cs_exp) == 0L) {
    empty <- .empty_feed_intake(local)
    return(whep_carry_access(
      .feed_exit_legacy_cbs(empty, legacy_map),
      raw_result,
      raw_shares
    ))
  }

  exp_dt <- cs_exp[, .(.fi_mid, live_anim_code, code_share)][
    agg_pre,
    on = ".fi_mid",
    allow.cartesian = TRUE,
    nomatch = NULL
  ]
  if (nrow(exp_dt) == 0L) {
    empty <- .empty_feed_intake(local)
    return(whep_carry_access(
      .feed_exit_legacy_cbs(empty, legacy_map),
      raw_result,
      raw_shares
    ))
  }
  data.table::set(
    exp_dt,
    j = "intake",
    value = exp_dt$intake * exp_dt$code_share
  )
  data.table::set(
    exp_dt,
    j = "intake_dry_matter",
    value = exp_dt$intake_dry_matter * exp_dt$code_share
  )
  data.table::set(exp_dt, j = "year", value = cs_keys$year[exp_dt$.fi_mid])
  data.table::set(
    exp_dt,
    j = "polity_code",
    value = cs_keys$polity_code[exp_dt$.fi_mid]
  )
  exp_dt[, c(".fi_mid", "code_share") := NULL]

  if (
    anyDuplicated(cs_exp, by = c("year", "polity_code", "live_anim_code")) > 0L
  ) {
    by_fin <- if (has_sub) {
      c(
        "year",
        "polity_code",
        "sub_territory",
        "live_anim_code",
        "item_cbs_code",
        "feed_type"
      )
    } else {
      c("year", "polity_code", "live_anim_code", "item_cbs_code", "feed_type")
    }
    exp_dt <- exp_dt[,
      .(
        intake = sum(intake, na.rm = TRUE),
        intake_dry_matter = sum(intake_dry_matter, na.rm = TRUE)
      ),
      by = by_fin
    ]
  }
  n_out <- nrow(exp_dt)
  data.table::set(exp_dt, j = "supply", value = exp_dt$intake)
  data.table::set(exp_dt, j = "loss", value = numeric(n_out))
  data.table::set(exp_dt, j = "loss_share", value = numeric(n_out))
  if (local && !has_sub_col) {
    data.table::set(
      exp_dt,
      j = "sub_territory",
      value = rep.int(NA_character_, n_out)
    )
  }
  out <- .select_feed_intake_cols(exp_dt, local)
  out <- .feed_exit_legacy_cbs(out, legacy_map)
  whep_carry_access(out, raw_result, raw_shares)
}

.emit_unsplit_intake_warn <- function(dm_vals, cats_vals) {
  dropped <- round(sum(dm_vals, na.rm = TRUE))
  cats <- unique(cats_vals)
  cli::cli_warn(c(
    "Reverse-split has no demand share for {length(cats)} category-area
     combination{?s}: {dropped} t DM of intake is dropped.",
    i = "Cause: a {.field polity_code} key that did not parse from territory, or
      a category absent from the Engine-1 demand. Totals will under-count."
  ))
  invisible(NULL)
}

.apply_residue_kgdm_vec <- function(yr, pol, ic, kgdm, residue_kgdm) {
  if (is.null(residue_kgdm) || length(ic) == 0L) {
    return(kgdm)
  }
  kgdm_pol <- .ensure_residue_kgdm_polity(residue_kgdm)
  if (is.null(kgdm_pol) || !rlang::has_name(kgdm_pol, "polity_code")) {
    tmp <- tibble::new_tibble(
      list(
        year = yr,
        polity_code = pol,
        item_cbs_code = ic,
        product_kgdm_kgfm = kgdm
      ),
      nrow = length(ic)
    )
    return(.apply_residue_kgdm_fast(tmp, residue_kgdm)$product_kgdm_kgfm)
  }
  res_codes <- unique(as.integer(kgdm_pol$item_cbs_code))
  if (length(res_codes) == 0L) {
    return(kgdm)
  }
  idx <- which(ic %in% res_codes)
  if (length(idx) == 0L) {
    return(kgdm)
  }
  k_dt <- data.table::setDT(list(
    year = as.integer(kgdm_pol$year),
    polity_code = as.character(kgdm_pol$polity_code),
    item_cbs_code = as.integer(kgdm_pol$item_cbs_code),
    residue_kgdm_kgfm = as.numeric(kgdm_pol$residue_kgdm_kgfm)
  ))
  k_valid <- !is.na(k_dt$year) &
    !is.na(k_dt$polity_code) &
    !is.na(k_dt$item_cbs_code)
  if (!all(k_valid)) {
    k_dt <- k_dt[k_valid]
  }
  if (
    anyDuplicated(k_dt, by = c("year", "polity_code", "item_cbs_code")) > 0L
  ) {
    tmp <- tibble::new_tibble(
      list(
        year = yr[idx],
        polity_code = pol[idx],
        item_cbs_code = ic[idx],
        product_kgdm_kgfm = kgdm[idx]
      ),
      nrow = length(idx)
    )
    kgdm[idx] <- .apply_residue_kgdm(tmp, residue_kgdm)$product_kgdm_kgfm
    return(kgdm)
  }
  q_dt <- data.table::setDT(list(
    year = yr[idx],
    polity_code = pol[idx],
    item_cbs_code = ic[idx]
  ))
  matched <- k_dt[
    q_dt,
    on = c("year", "polity_code", "item_cbs_code"),
    residue_kgdm_kgfm
  ]
  q_na <- is.na(q_dt$year) | is.na(q_dt$polity_code) | is.na(q_dt$item_cbs_code)
  if (any(q_na)) {
    matched[q_na] <- NA_real_
  }
  hit <- !is.na(matched)
  if (any(hit)) {
    kgdm[idx[hit]] <- matched[hit]
  }
  kgdm
}

# Surface intake the reverse-split would silently drop: rows whose territorial
# key did not parse from territory, or whose (year, territory,
# livestock_category) has no Engine-1 demand share. On the national path neither
# occurs; the guard turns a future upstream desync into a visible warning rather
# than corrupted totals.
.warn_unsplit_intake <- function(result, code_shares) {
  pos <- which(result$intake_dm_t > 0)
  if (length(pos) == 0L) {
    return(invisible(NULL))
  }
  if (nrow(code_shares) == 0L) {
    miss <- seq_along(pos)
  } else {
    r_dt <- data.table::data.table(
      year = as.integer(result$year[pos]),
      polity_code = as.character(result$polity_code[pos]),
      livestock_category = as.character(result$livestock_category[pos])
    )
    c_dt <- data.table::data.table(
      year = as.integer(code_shares$year),
      polity_code = as.character(code_shares$polity_code),
      livestock_category = as.character(code_shares$livestock_category)
    )
    miss <- r_dt[
      !c_dt,
      on = c("year", "polity_code", "livestock_category"),
      which = TRUE
    ]
  }
  if (length(miss) == 0L) {
    return(invisible(NULL))
  }
  unm_idx <- pos[miss]
  dropped <- round(sum(result$intake_dm_t[unm_idx], na.rm = TRUE))
  cats <- unique(result$livestock_category[unm_idx])
  cli::cli_warn(c(
    "Reverse-split has no demand share for {length(cats)} category-area
     combination{?s}: {dropped} t DM of intake is dropped.",
    i = "Cause: a {.field polity_code} key that did not parse from territory, or
      a category absent from the Engine-1 demand. Totals will under-count."
  ))
  invisible(NULL)
}

# The unlimited grassland sink emits item_cbs_code = NA; label it with the
# canonical Grassland item (3000) so it carries a real feeding-item code and its
# grass biomass density for the fresh-matter conversion. Grass-deficit substitute
# rows (feed_group "substitute") are left item NA here and handled as leftover
# roughage downstream (NOT folded into grass: their feed is non-grass, so the
# grass density would corrupt fresh matter). Also recover the territorial key.
.assign_grass_sink_item <- function(result) {
  out <- tibble::as_tibble(result)
  ic <- as.integer(out$item_cbs_code)
  is_grass_sink <- is.na(ic) &
    !is.na(out$feed_group) &
    out$feed_group == "grass"
  if (any(is_grass_sink)) {
    ic[is_grass_sink] <- 3000L
  }
  out$item_cbs_code <- ic
  out$polity_code <- as.character(out$territory)
  out
}

# Reverse-split each category row to its live animals, scaling intake by the
# per-animal demand share (so the per-animal intakes sum back to the category's).
.split_intake_to_animals <- function(result, code_shares) {
  if (nrow(result) == 0L || nrow(code_shares) == 0L) {
    out <- result[0L, , drop = FALSE]
    out$live_anim_code <- integer()
    out$code_share <- numeric()
    return(out)
  }
  r_dt <- data.table::data.table(
    year = as.integer(result$year),
    polity_code = as.character(result$polity_code),
    sub_territory = if (rlang::has_name(result, "sub_territory")) {
      result$sub_territory
    } else {
      rep(NA_character_, nrow(result))
    },
    livestock_category = as.character(result$livestock_category),
    item_cbs_code = as.integer(result$item_cbs_code),
    feed_group = as.character(result$feed_group),
    intake_dm_t = as.numeric(result$intake_dm_t)
  )
  cs_dt <- data.table::data.table(
    year = as.integer(code_shares$year),
    polity_code = as.character(code_shares$polity_code),
    livestock_category = as.character(code_shares$livestock_category),
    live_anim_code = as.integer(code_shares$live_anim_code),
    code_share = as.numeric(code_shares$code_share)
  )
  joined <- cs_dt[
    r_dt,
    on = c("year", "polity_code", "livestock_category"),
    nomatch = NULL,
    allow.cartesian = TRUE
  ]
  data.table::set(
    joined,
    j = "intake_dm_t",
    value = joined$intake_dm_t * joined$code_share
  )
  tibble::new_tibble(as.list(joined), nrow = nrow(joined))
}

# Label every allocated item with its Bouwman feed type. Grass-deficit substitute
# rows (leftover non-grass roughage filling a bounded-grass deficit) are labelled
# residues; unmatched items (none expected nationally) default to crops.
.label_feed_type <- function(result, item_feedtype) {
  idx <- match(
    as.integer(result$item_cbs_code),
    as.integer(item_feedtype$item_cbs_code)
  )
  ft <- as.character(item_feedtype$feed_type[idx])
  ft[is.na(ft)] <- "crops"
  ft[result$feed_group %in% "substitute"] <- "residues"
  result$feed_type <- ft
  result
}

# Convert dry-matter intake to fresh matter via each item's biomass density.
# Substitute rows have no item; report them at a dry-roughage density (0.9) so
# their fresh matter is realistic, not the 5x over-statement a grass density
# would give (a documented MVP value, until the substitute's items are tracked).
.intake_to_fresh_matter <- function(result, item_kgdm, residue_kgdm = NULL) {
  idx <- match(
    as.integer(result$item_cbs_code),
    as.integer(item_kgdm$item_cbs_code)
  )
  result$product_kgdm_kgfm <- as.numeric(item_kgdm$product_kgdm_kgfm[idx])
  # The same per-country residue content availability was converted with, so
  # a residue tonne returns to the fresh mass it left the balance as.
  result <- .apply_residue_kgdm_fast(result, residue_kgdm)
  kgdm <- result$product_kgdm_kgfm
  kgdm[result$feed_group %in% "substitute"] <- 0.9
  result$product_kgdm_kgfm <- kgdm
  result$intake_dry_matter <- result$intake_dm_t
  result$intake <- result$intake_dm_t / kgdm
  result
}

# Collapse to the contract grain and emit its columns. Demand-pull semantics:
# supply = intake, loss = 0, loss_share = 0. The local grain keeps
# sub_territory (cell); the national grain (sub_territory all NA) drops it.
.summarise_feed_intake <- function(result, local = FALSE) {
  result <- .feed_ensure_polity(result)
  keep <- (!is.na(result$item_cbs_code) | result$feed_group %in% "substitute") &
    !is.na(result$intake_dm_t) &
    result$intake_dm_t > 0
  if (!any(keep)) {
    empty <- tibble::tibble(
      year = integer(),
      polity_code = character(),
      sub_territory = result$sub_territory[0L],
      live_anim_code = integer(),
      item_cbs_code = integer(),
      feed_type = as.character(result$feed_type[0L]),
      supply = double(),
      intake = double(),
      intake_dry_matter = double(),
      loss = double(),
      loss_share = double()
    )
    return(.select_feed_intake_cols(empty, local))
  }
  dt <- data.table::data.table(
    year = as.integer(result$year[keep]),
    polity_code = as.character(result$polity_code[keep]),
    sub_territory = result$sub_territory[keep],
    live_anim_code = as.integer(result$live_anim_code[keep]),
    item_cbs_code = as.integer(result$item_cbs_code[keep]),
    feed_type = result$feed_type[keep],
    intake = as.numeric(result$intake[keep]),
    intake_dry_matter = as.numeric(result$intake_dry_matter[keep])
  )
  by_cols <- c(
    "year",
    "polity_code",
    "sub_territory",
    "live_anim_code",
    "item_cbs_code",
    "feed_type"
  )
  agg <- dt[,
    .(
      intake = sum(intake, na.rm = TRUE),
      intake_dry_matter = sum(intake_dry_matter, na.rm = TRUE)
    ),
    by = by_cols
  ]
  agg[, `:=`(supply = intake, loss = 0, loss_share = 0)]
  .select_feed_intake_cols(agg, local)
}

# Emit the contract columns, inserting sub_territory (cell) for the local
# grain, and order by the key columns.
.select_feed_intake_cols <- function(agg, local) {
  cols <- c(
    "year",
    "polity_code",
    "live_anim_code",
    "item_cbs_code",
    "feed_type",
    "supply",
    "intake",
    "intake_dry_matter",
    "loss",
    "loss_share"
  )
  if (local) {
    cols <- append(cols, "sub_territory", after = 2)
  }
  key_cols <- intersect(
    c(
      "year",
      "polity_code",
      "sub_territory",
      "live_anim_code",
      "item_cbs_code",
      "feed_type"
    ),
    cols
  )
  if (data.table::is.data.table(agg)) {
    out <- agg[, cols, with = FALSE]
    data.table::setorderv(out, key_cols, na.last = TRUE)
    return(.rf_dt_to_tibble(out))
  }
  agg |>
    dplyr::select(dplyr::all_of(cols)) |>
    dplyr::arrange(dplyr::across(dplyr::all_of(key_cols)))
}

# Datasets the reshape needs (feed-type labels and DM->fresh densities), grouped
# so the reshape signature stays small and tests can inject fixtures.
# `residue_kgdm` is the per-country residue content from `.residue_feed_kgdm()`.
.reshape_data <- function(residue_kgdm = NULL) {
  list(
    item_feedtype = .item_feedtype_lookup(),
    item_kgdm = .item_kgdm_lookup(),
    residue_kgdm = residue_kgdm
  )
}

# Use the mix computed by the CBS itself (whep#1556), including its chosen
# historical method and aggregate proxy. This also avoids reading a different
# pin vintage. A caller-built CBS without this attribute keeps the existing
# residue-reader fallback and the warning for uncovered feed rows.
.with_residue_kgdm <- function(data, residues, cbs = NULL) {
  data$residue_kgdm <- attr(cbs, "residue_feed_kgdm") %||%
    .residue_feed_kgdm(residues)
  data
}

# item_cbs_code -> Bouwman feed type. grazer_feedtype is the complete per-item
# labeling (granivore_feedtype is NA only for fibrous items granivores never
# request); additives (compound-feed ingredients) fold into crops.
.item_feedtype_lookup <- function(feed_taxonomy = whep::feed_taxonomy) {
  ic <- as.integer(feed_taxonomy$item_cbs_code)
  ft <- data.table::fcoalesce(
    as.character(feed_taxonomy$grazer_feedtype),
    as.character(feed_taxonomy$granivore_feedtype)
  )
  ft[!is.na(ft) & ft == "additives"] <- "crops"
  keep <- !is.na(ic) & !is.na(ft)
  if (any(keep)) {
    keep[keep] <- !duplicated(ic[keep])
  }
  whep_carry_access(
    tibble::new_tibble(
      list(item_cbs_code = ic[keep], feed_type = ft[keep]),
      nrow = sum(keep)
    ),
    feed_taxonomy
  )
}

# item_cbs_code -> dry-matter fraction (kg DM / kg fresh) via the biomass coefs.
.item_kgdm_lookup <- function(
  items_full = whep::items_full,
  biomass_coefs = whep::biomass_coefs
) {
  items <- .feed_items_lookup(items_full)
  bm <- .feed_biomass_lookup(biomass_coefs)
  idx <- data.table::chmatch(items$Name_biomass, bm$Name_biomass)
  ic <- as.integer(items$item_cbs_code)
  kgdm <- as.numeric(bm$product_kgdm_kgfm[idx])
  keep <- !is.na(ic) & !is.na(kgdm) & kgdm > 0
  if (any(keep)) {
    keep[keep] <- !duplicated(ic[keep])
  }
  whep_carry_access(
    tibble::new_tibble(
      list(item_cbs_code = ic[keep], product_kgdm_kgfm = kgdm[keep]),
      nrow = sum(keep)
    ),
    items_full,
    biomass_coefs
  )
}
