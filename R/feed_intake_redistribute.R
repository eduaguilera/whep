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
# natively on `(polity_code, year)` and fall back to legacy crosswalk alignment
# only for `area_code`-keyed supports. Local coverage is then bounded only by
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
  aligned <- .align_feed_polity(production, cbs, data)
  engine <- .national_redistribute(
    aligned$production,
    aligned$cbs,
    demand_tier,
    aligned$data,
    options = list(distribute_surplus = feed_mode == "scenario"),
    feed_eligibility = feed_eligibility
  )
  if (format == "redistribute") {
    geo_col <- .geo_key_col(engine$code_shares)
    return(.attach_redistribute_geo_col(engine$result, geo_col = geo_col))
  }
  .reshape_redistribute_intake(
    engine$result,
    engine$code_shares,
    data = .reshape_data(aligned$data$residue_kgdm)
  )
}

# Attach the active territorial key (`polity_code`, or legacy `area_code`) onto
# a canonical redistribute_feed() result so reporting-polity metadata can be
# attached while keeping every redistribute_feed() column intact for
# estimate_n_excretion().
.attach_redistribute_geo_col <- function(result, geo_col = "polity_code") {
  out <- tibble::as_tibble(result)
  if (nrow(out) == 0L && !rlang::has_name(out, "territory")) {
    out <- .empty_redistribute_result()
  }
  out[[geo_col]] <- .cast_geo_key(out$territory, geo_col)
  out
}

# Boundary-1 territorial key normaliser for feed-intake tables:
# - Pure `polity_code` or `reporting_polity_code` inputs (no legacy integer key)
#   are validated / promoted onto `polity_code` via `.ensure_polity_key()`.
# - Legacy inputs pass through unchanged unless `require_polity = TRUE`, in
#   which case `(area_code, year)` is resolved once via `.ensure_polity_key()`
#   so peer tables align natively on `(polity_code, year)`.
.prepare_feed_geo <- function(df, require_polity = FALSE) {
  if (!is.data.frame(df)) {
    return(df)
  }
  has_area <- rlang::has_name(df, "area_code")
  has_pol <- rlang::has_name(df, "polity_code")
  has_rep <- rlang::has_name(df, "reporting_polity_code")
  if (isTRUE(require_polity)) {
    out <- .ensure_polity_key(df)
    if (has_area) {
      out <- dplyr::select(out, -dplyr::any_of("area_code"))
    }
    return(out)
  }
  if (!has_area && (has_pol || has_rep)) {
    return(.ensure_polity_key(df))
  }
  df
}

# Align peer feed-engine inputs onto native `polity_code` whenever either
# `production` or `cbs` arrives keyed on `polity_code` / `reporting_polity_code`.
.align_feed_polity <- function(production, cbs, data) {
  production <- .prepare_feed_geo(production)
  cbs <- .prepare_feed_geo(cbs)
  use_polity <- (is.data.frame(production) &&
    identical(.geo_key_col(production), "polity_code")) ||
    (is.data.frame(cbs) && identical(.geo_key_col(cbs), "polity_code"))
  if (use_polity) {
    production <- .prepare_feed_geo(production, require_polity = TRUE)
    cbs <- .prepare_feed_geo(cbs, require_polity = TRUE)
    if (is.list(data) && is.data.frame(data$residue_kgdm)) {
      data$residue_kgdm <- .align_residue_kgdm_polity(data$residue_kgdm)
    }
  }
  list(production = production, cbs = cbs, data = data)
}

.align_residue_kgdm_polity <- function(residue_kgdm) {
  had_pol <- identical(.geo_key_col(residue_kgdm), "polity_code")
  out <- .prepare_feed_geo(residue_kgdm, require_polity = TRUE)
  if (!had_pol && rlang::has_name(out, "polity_code")) {
    out <- dplyr::filter(out, !is.na(.data$polity_code))
  }
  out
}

.cast_geo_key <- function(x, geo_col) {
  if (identical(geo_col, "polity_code")) as.character(x) else as.integer(x)
}

.empty_geo_vec <- function(geo_col) {
  if (identical(geo_col, "polity_code")) character() else integer()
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
#' @inheritParams get_feed_intake
#'
#' @returns
#' When `out_dir` is `NULL`, a tibble in the `get_feed_intake(format = "cbs")`
#' contract plus a `sub_territory` (0.5-degree cell) column. Otherwise,
#' invisibly, the written file paths.
#'
#' @inheritSection whep_polity_columns Polity columns
#'
#' @export
#'
#' @examples
#' build_feed_intake_local(example = TRUE)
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
  feed_loss = c("wirsenius", "flat", "none")
) {
  if (example) {
    return(.example_local_intake())
  }
  demand_tier <- rlang::arg_match(demand_tier)
  feed_mode <- rlang::arg_match(feed_mode)
  feed_eligibility <- rlang::arg_match(feed_eligibility)
  feed_loss <- rlang::arg_match(feed_loss)
  ctx <- .local_run_context(
    demand_tier,
    feed_mode,
    run_dir = run_dir,
    input_dir = input_dir,
    grass_availability = grass_availability,
    grass_availability_path = grass_availability_path
  )
  ctx$feed_eligibility <- feed_eligibility
  ctx$data$feed_loss <- feed_loss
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
  total <- .build_feed_demand_total(get_primary_production(), demand_tier, data)
  if (by == "category") {
    return(.add_reporting_polity_columns(total))
  }
  .build_feed_mix(total, data)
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
  cbs = NULL
) {
  cbs <- cbs %||% get_wide_cbs()
  prod_raw <- production %||% get_primary_production()
  data <- .with_residue_kgdm(
    .feed_demand_data(),
    get_primary_residues(),
    cbs = cbs
  )
  aligned <- .align_feed_polity(prod_raw, cbs, data)
  prod_norm <- .normalise_feed_primary(aligned$production)
  cbs_norm <- .normalise_feed_cbs(aligned$cbs)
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
    data = aligned$data,
    demand_tier = demand_tier,
    feed_mode = feed_mode,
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
    .normalise_feed_primary(.prepare_feed_geo(production))$year
  )))
  if (is.null(years)) {
    all_years
  } else {
    intersect(as.integer(years), all_years)
  }
}

# One year's local intake: per-cell spatial inputs -> engine -> contract.
.local_year_intake <- function(yr, ctx) {
  engine <- .local_year_engine(yr, ctx)
  .reshape_redistribute_intake(
    engine$result,
    engine$code_shares,
    data = .reshape_data(ctx$data$residue_kgdm),
    local = TRUE
  ) |>
    .add_reporting_polity_columns()
}

# One year of the local engine: the raw redistribute_feed() result and the
# per-animal reverse-split weights. `country_grid`, when given, is the cell
# support the heads and the grass ceiling are placed on (see
# .local_spatial_inputs()).
.local_year_engine <- function(yr, ctx, country_grid = NULL) {
  spatial <- .local_spatial_inputs(yr, ctx$paths, country_grid)
  spatial$grass_border_allowance <- ctx$grass_border_allowance
  prod_y <- .slice_local_year(ctx, "production", "prod_by_year", yr)
  cbs_y <- .slice_local_year(ctx, "cbs", "cbs_by_year", yr)
  .run_redistribute_local(
    prod_y,
    cbs_y,
    ctx$demand_tier,
    spatial,
    ctx$data,
    list(
      distribute_surplus = ctx$feed_mode == "scenario",
      feed_eligibility = ctx$feed_eligibility %||% "feed_table"
    )
  )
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
  prod <- .normalise_feed_primary(.prepare_feed_geo(production))
  geo_col <- .geo_key_col(prod)
  if (nrow(prod) == 0) {
    return(.empty_feed_demand_codes(geo_col))
  }
  fcr <- .build_bouwman_fcr(data$conv_bouwman, sort(unique(prod$year)))
  totals <- .build_feed_demand(
    prod,
    data$items_prod_full,
    data$animals_codes,
    data$conv_krausmann,
    .feed_region_of(data),
    fcr
  ) |>
    dplyr::summarise(
      demand_dm_t = sum(.data$demand_aft, na.rm = TRUE),
      .by = dplyr::all_of(c("year", geo_col, "live_anim_code"))
    ) |>
    .tag_legacy_method(data$crosswalk)

  if (demand_tier == "ipcc") {
    totals <- .overlay_energy_demand(totals, prod, data$crosswalk)
  }
  totals
}

# Tag every legacy (`.build_feed_demand`) row with the method that actually
# produced it: that path is always the Bouwman / Krausmann magnitude, so the
# label is the "fcr"-tier label (`bouwman_fcr` or `krausmann_per_head`). The
# ipcc tier later overwrites the covered ruminant rows with energy demand and
# re-tags them; any uncovered ruminant keeps this FCR-fallback label, so the
# recorded method always reflects the number actually used.
.tag_legacy_method <- function(totals, crosswalk) {
  geo_col <- .geo_key_col(totals)
  src <- crosswalk |>
    dplyr::transmute(
      live_anim_code = as.integer(live_anim_code),
      demand_source
    )
  totals <- totals |>
    dplyr::mutate(live_anim_code = as.integer(live_anim_code))
  .warn_uncrosswalked_codes(totals, src$live_anim_code, "legacy tagging")
  totals |>
    dplyr::inner_join(src, by = "live_anim_code") |>
    dplyr::mutate(
      method_demand = .demand_method_label(.data$demand_source, "fcr")
    ) |>
    dplyr::select(
      "year",
      dplyr::all_of(geo_col),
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
      whep::polity_area_crosswalk,
      fallback = region_fallback
    ),
    crosswalk = .livestock_crosswalk()
  )
}

# The weighted Bouwman-region lookup a run is using. Fixture `data` lists built
# by tests carry no `feed_region`, so fall back to deriving it from whatever
# crosswalk they do carry.
.feed_region_of <- function(data) {
  data$feed_region %||% .feed_region_lookup(data$polity_area_crosswalk)
}

# Replace the ruminant codes' legacy FCR totals with IPCC Tier-2 energy totals,
# re-tagging those rows as energy-derived. Ruminant codes the energy model could
# not cover (e.g. a polity with ruminant product but no heads row) keep their
# legacy FCR total and its `bouwman_fcr` label, so their demand is never
# silently dropped and the recorded method stays honest.
.overlay_energy_demand <- function(totals, production, crosswalk) {
  geo_col <- .geo_key_col(totals)
  ruminant_codes <- crosswalk$live_anim_code[crosswalk$demand_source == "ipcc"]
  energy <- .build_demand_energy(production, ruminant_codes) |>
    dplyr::mutate(method_demand = "ipcc_tier2_energy")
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
  totals |>
    dplyr::filter(!live_anim_code %in% covered) |>
    dplyr::bind_rows(
      dplyr::select(
        energy,
        "year",
        dplyr::all_of(geo_col),
        "live_anim_code",
        "demand_dm_t",
        "method_demand"
      )
    )
}

# IPCC Tier-2 energy demand for ruminant species: gross_energy (MJ/day/head)
# converted to dry-matter tonnes/year via the diet gross-energy content and a
# 365-day year, summed over the GLEAM cohorts of each animal.
.build_demand_energy <- function(production, ruminant_codes) {
  production <- .prepare_feed_geo(production)
  geo_col <- .geo_key_col(production)
  # The emissions bridge joins the yield (t_head) rows on a CHARACTER
  # live_anim_code (the animal code); real production carries it as a double, so
  # cast it (do NOT drop it: the milk-yield join needs it, or lactation energy
  # silently drops to zero). Keep item_cbs_code integer for the code filter.
  production <- production |>
    dplyr::mutate(
      item_cbs_code = as.integer(item_cbs_code),
      dplyr::across(dplyr::any_of("live_anim_code"), as.character)
    )
  heads <- production |>
    dplyr::filter(unit == "heads", item_cbs_code %in% ruminant_codes)
  if (nrow(heads) == 0) {
    return(.empty_demand_codes(geo_col))
  }
  sub <- production |>
    dplyr::filter(
      (unit == "heads" & item_cbs_code %in% ruminant_codes) | unit == "t_head"
    ) |>
    .bootstrap_diet_quality()
  .prepare_energy_emissions(sub, geo_col) |>
    estimate_energy_demand() |>
    .energy_to_dm()
}

# Prevent cross-polity yield fan-out and dropped meat yields inside
# `prepare_livestock_emissions()` when a `polity_code`-only input carries
# `t_head` yield rows (`.meat_to_weight_gain()` drops `polity_code`, leaving
# `polity_code` NA after `full_join(milk_yields, meat_yields)`).
.prepare_energy_emissions <- function(sub, geo_col) {
  if (
    !identical(geo_col, "polity_code") ||
      !any(sub$unit == "t_head", na.rm = TRUE)
  ) {
    return(prepare_livestock_emissions(sub, expand_cohorts = TRUE))
  }
  pr <- whep::polity_regions
  pols <- sub$polity_code
  idx_list <- split(seq_len(nrow(sub)), pols)
  parts <- purrr::map2(
    idx_list,
    names(idx_list),
    function(idx, pol_val) {
      .prepare_polity_energy_part(sub[idx, , drop = FALSE], pol_val, pr)
    }
  )
  if (anyNA(pols)) {
    na_part <- .prepare_polity_energy_part(
      sub[is.na(pols), , drop = FALSE],
      NA_character_,
      pr
    )
    parts <- c(parts, list(na_part))
  }
  dplyr::bind_rows(parts)
}

.prepare_polity_energy_part <- function(part, pol_val, pr) {
  if (!any(part$unit == "heads", na.rm = TRUE)) {
    return(NULL)
  }
  if (!rlang::has_name(part, "iso3")) {
    part$iso3 <- as.character(pr$iso3c[match(pol_val, pr$polity_code)])
  }
  out <- prepare_livestock_emissions(
    dplyr::select(part, -"polity_code"),
    expand_cohorts = TRUE
  )
  out$polity_code <- rep(pol_val, nrow(out))
  out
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
  geo_col <- .geo_key_col(energy)
  ge_content <- feed_characteristics |>
    dplyr::select(diet_quality, ge_content_mj_kg_dm) |>
    dplyr::distinct()
  days <- livestock_constants$days_in_year
  out <- energy |>
    dplyr::left_join(ge_content, by = "diet_quality") |>
    dplyr::mutate(
      dm_t = cohort_heads * (gross_energy / ge_content_mj_kg_dm) * days / 1000
    )
  if (any(is.na(out$dm_t) & out$cohort_heads > 0)) {
    cli::cli_warn(
      "Some ruminant cohorts have undefined dry-matter demand and are excluded:
       missing gross energy (check GLEAM cohort weights) or an unrecognised
       diet_quality with no gross-energy density."
    )
  }
  res <- out |>
    dplyr::summarise(
      demand_dm_t = sum(.data$dm_t, na.rm = TRUE),
      .by = dplyr::all_of(c("year", geo_col, "item_cbs_code"))
    ) |>
    dplyr::mutate(live_anim_code = as.integer(.data$item_cbs_code))
  res[[geo_col]] <- .cast_geo_key(res[[geo_col]], geo_col)
  dplyr::select(
    res,
    "year",
    dplyr::all_of(geo_col),
    "live_anim_code",
    "demand_dm_t"
  )
}

# Aggregate per-animal totals (already carrying the method that produced each
# row) to livestock_category, recording the method(s) the category's demand was
# actually built from.
.aggregate_demand_to_category <- function(totals, crosswalk) {
  totals <- .prepare_feed_geo(totals)
  geo_col <- .geo_key_col(totals)
  cat_map <- crosswalk |>
    dplyr::transmute(
      live_anim_code = as.integer(live_anim_code),
      livestock_category
    )
  totals <- totals |>
    dplyr::mutate(live_anim_code = as.integer(live_anim_code))
  .warn_uncrosswalked_codes(
    totals,
    cat_map$live_anim_code,
    "category aggregation"
  )
  joined <- .join_crosswalk_category(totals, cat_map)
  if (nrow(joined) == 0L) {
    return(tibble::as_tibble(c(
      list(year = totals$year[0L]),
      rlang::set_names(list(totals[[geo_col]][0L]), geo_col),
      list(
        livestock_category = character(),
        demand_dm_t = double(),
        method_demand = character()
      )
    )))
  }
  md <- as.character(joined$method_demand)
  md_lvls <- sort(unique(md[!is.na(md)]))
  md_id <- match(md, md_lvls)
  md_id[is.na(md_id)] <- 0L
  dt <- data.table::data.table(
    year = joined$year,
    .fi_geo = joined[[geo_col]],
    livestock_category = joined$livestock_category,
    demand_dm_t = as.numeric(joined$demand_dm_t),
    .fi_mid = md_id,
    .fi_md = md
  )
  data.table::setnames(dt, ".fi_geo", geo_col)
  by_cols <- c("year", geo_col, "livestock_category")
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
  tibble::as_tibble(as.list(agg))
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
  codes <- .prepare_feed_geo(codes)
  geo_col <- .geo_key_col(codes)
  cat_map <- crosswalk |>
    dplyr::transmute(
      live_anim_code = as.integer(live_anim_code),
      livestock_category
    )
  codes <- codes |>
    dplyr::mutate(live_anim_code = as.integer(live_anim_code))
  .warn_uncrosswalked_codes(codes, cat_map$live_anim_code, "reverse split")
  joined <- .join_crosswalk_category(codes, cat_map)
  if (nrow(joined) == 0L) {
    return(tibble::as_tibble(c(
      list(year = codes$year[0L]),
      rlang::set_names(list(codes[[geo_col]][0L]), geo_col),
      list(
        livestock_category = character(),
        live_anim_code = integer(),
        code_share = double()
      )
    )))
  }
  dt <- data.table::data.table(
    year = joined$year,
    .fi_geo = joined[[geo_col]],
    livestock_category = joined$livestock_category,
    live_anim_code = joined$live_anim_code,
    .fi_x = pmax(data.table::fcoalesce(as.numeric(joined$demand_dm_t), 0), 0)
  )
  data.table::setnames(dt, ".fi_geo", geo_col)
  by_cols <- c("year", geo_col, "livestock_category")
  dt[, `:=`(.fi_tot = sum(.fi_x), .fi_n = .N), by = by_cols]
  dt[,
    code_share := data.table::fifelse(.fi_tot > 0, .fi_x / .fi_tot, 1 / .fi_n)
  ]
  out_cols <- c(
    "year",
    geo_col,
    "livestock_category",
    "live_anim_code",
    "code_share"
  )
  tibble::as_tibble(as.list(dt[, out_cols, with = FALSE]))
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

.empty_feed_demand_codes <- function(geo_col = "polity_code") {
  empty_geo <- .empty_geo_vec(geo_col)
  tibble::as_tibble(c(
    list(year = integer()),
    rlang::set_names(list(empty_geo), geo_col),
    list(
      live_anim_code = integer(),
      demand_dm_t = numeric(),
      method_demand = character()
    )
  ))
}

.empty_demand_codes <- function(geo_col = "polity_code") {
  empty_geo <- .empty_geo_vec(geo_col)
  tibble::as_tibble(c(
    list(year = integer()),
    rlang::set_names(list(empty_geo), geo_col),
    list(
      live_anim_code = integer(),
      demand_dm_t = numeric()
    )
  ))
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
  if (nrow(demand_total) == 0) {
    return(.empty_feed_demand())
  }
  demand_total <- .prepare_feed_geo(demand_total)
  geo_col <- .geo_key_col(demand_total)
  years <- sort(unique(as.integer(demand_total$year)))
  shares <- .bouwman_feedtype_shares(data$conv_bouwman, years)
  grazer_shares <- .grazer_feedtype_shares(shares)
  region <- .feed_region_of(data)
  # One bridge row per category: a category maps to a single Bouwman class (NA
  # for draft species). graniv_grazers is NOT a key here (a category can span
  # several graniv_grazers values, e.g. Other) and keeping it would fan a
  # category's demand into duplicates.
  bridge <- dplyr::distinct(data$crosswalk, livestock_category, item_bouwman)

  base <- demand_total |>
    dplyr::mutate(year = as.integer(.data$year)) |>
    dplyr::left_join(bridge, by = "livestock_category")
  if (identical(geo_col, "polity_code")) {
    base$polity_code <- as.character(base$polity_code)
    keyed <- .attach_polity_feed_region(base, region) |>
      .with_region_weight()
  } else {
    base[[geo_col]] <- as.integer(base[[geo_col]])
    keyed <- dplyr::left_join(base, region, by = "area_code") |>
      .with_region_weight()
  }
  .warn_dropped_mix(keyed, data$crosswalk)

  keyed |>
    .join_feedtype_shares(shares, grazer_shares) |>
    .emit_feed_demand()
}

# Surface demand that the mix cannot place (so it is never silently lost):
# categories absent from the crosswalk, and areas with no Bouwman region (whose
# demand the share join drops to NA and the emit step filters out).
.warn_dropped_mix <- function(keyed, crosswalk) {
  geo_col <- .geo_key_col(keyed)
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
    areas <- unique(no_region[[geo_col]])
    dropped <- round(sum(no_region$demand_dm_t, na.rm = TRUE))
    cli::cli_warn(c(
      "No Bouwman region for {length(areas)} area{?s} ({.val {areas}}):
       {dropped} t of feed demand is dropped from the mix.",
      i = "Map the {cli::qty(length(areas))}area{?s} to a Bouwman region in
        {.field polity_area_crosswalk}, or give the aggregate buckets one with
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
  conv <- tibble::as_tibble(conv_bouwman) |>
    dplyr::rename(feed_type = dplyr::any_of("feedtype")) |>
    dplyr::rename(region_bouwman = dplyr::any_of("region")) |>
    dplyr::mutate(year = as.integer(year)) |>
    dplyr::mutate(
      dm_share = conversion / sum(conversion, na.rm = TRUE),
      .by = c(item_bouwman, region_bouwman, year)
    )
  all_years <- seq(
    min(c(years, conv$year), na.rm = TRUE),
    max(c(years, conv$year), na.rm = TRUE)
  )
  conv |>
    dplyr::select(year, region_bouwman, item_bouwman, feed_type, dm_share) |>
    tidyr::complete(
      year = all_years,
      tidyr::nesting(region_bouwman, item_bouwman, feed_type)
    ) |>
    dplyr::arrange(year) |>
    fill_linear(
      dm_share,
      time_col = year,
      .by = c("region_bouwman", "item_bouwman", "feed_type")
    ) |>
    dplyr::filter(year %in% years)
}

# Grazer-average feed-type shares: the mean Bouwman share across the grazing
# products (the draft / other species borrow this, as in the source
# implementation).
.grazer_feedtype_shares <- function(shares) {
  shares |>
    dplyr::filter(
      item_bouwman %in% c("Beef cattle", "Dairy cattle", "Sheep and goats")
    ) |>
    dplyr::summarise(
      dm_share = mean(dm_share, na.rm = TRUE),
      .by = c(year, region_bouwman, feed_type)
    )
}

# Attach the per-feed-type share to each demand row: the product-specific share
# where the category has a Bouwman class, the grazer-average otherwise.
.join_feedtype_shares <- function(demand, shares, grazer_shares) {
  with_bouwman <- demand |>
    dplyr::filter(!is.na(item_bouwman)) |>
    dplyr::left_join(
      shares,
      by = c("year", "region_bouwman", "item_bouwman"),
      relationship = "many-to-many"
    )
  borrow_grazer <- demand |>
    dplyr::filter(is.na(item_bouwman)) |>
    dplyr::left_join(
      grazer_shares,
      by = c("year", "region_bouwman"),
      relationship = "many-to-many"
    )
  dplyr::bind_rows(with_bouwman, borrow_grazer)
}

# Final feed_demand schema for redistribute_feed. Demand stays at feed-type grain
# (item_cbs_code / feed_group NA); each feed type maps to a representative
# feed_quality and a fixed_demand flag.
.emit_feed_demand <- function(mix) {
  geo_col <- .geo_key_col(mix)
  mix |>
    .with_region_weight() |>
    dplyr::mutate(
      demand_ft = .data$demand_dm_t * .data$dm_share * .data$region_weight
    ) |>
    dplyr::filter(!is.na(.data$feed_type), .data$demand_ft > 0) |>
    dplyr::left_join(.feedtype_feed_quality(), by = "feed_type") |>
    dplyr::summarise(
      demand_dm_t = sum(.data$demand_ft, na.rm = TRUE),
      .by = dplyr::all_of(c(
        "year",
        geo_col,
        "livestock_category",
        "feed_quality",
        "fixed_demand"
      ))
    ) |>
    dplyr::transmute(
      year = .data$year,
      territory = as.character(.data[[geo_col]]),
      sub_territory = NA_character_,
      livestock_category = .data$livestock_category,
      item_cbs_code = NA_integer_,
      feed_group = NA_character_,
      feed_quality = .data$feed_quality,
      demand_dm_t = .data$demand_dm_t,
      fixed_demand = .data$fixed_demand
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
  aligned <- .align_feed_polity(production, cbs, data)
  production <- aligned$production
  cbs <- aligned$cbs
  data <- aligned$data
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
  list(
    result = redistribute_feed(feed_demand, feed_avail, options = options),
    code_shares = .demand_code_shares(codes, data$crosswalk)
  )
}

# Scavenging (household waste, free-range foraging for monogastrics) is a non-CBS
# free source. Give it availability exactly equal to its own demand per
# (year, territory): enough to meet scavenging in full (scaling 1), with zero
# leftover that surplus distribution could spill onto other feed types. The
# canonical Scavenging item (3500) carries the scavenging feed_type label and the
# dry-matter density the reshape needs.
.add_scavenging_avail <- function(feed_avail, feed_demand) {
  scav <- feed_demand |>
    dplyr::filter(.data$feed_quality == "scavenging", .data$demand_dm_t > 0) |>
    dplyr::summarise(
      avail_dm_t = sum(demand_dm_t, na.rm = TRUE),
      .by = c(year, territory)
    )
  if (nrow(scav) == 0) {
    return(feed_avail)
  }
  scav_avail <- scav |>
    dplyr::transmute(
      year,
      territory,
      sub_territory = NA_character_,
      item_cbs_code = 3500L,
      feed_group = "scavenging",
      feed_quality = "scavenging",
      avail_dm_t,
      feed_scale = "national"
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
  cbs <- .normalise_feed_cbs(.prepare_feed_geo(cbs))
  geo_col <- .geo_key_col(cbs)
  if (identical(geo_col, "polity_code") && is.data.frame(residue_kgdm)) {
    residue_kgdm <- .align_residue_kgdm_polity(residue_kgdm)
  }
  items <- .feed_items_lookup(items_full)
  biomass <- .feed_biomass_lookup(biomass_coefs)
  tax <- tibble::as_tibble(feed_taxonomy) |>
    dplyr::select(item_cbs_code, feed_group, feed_quality) |>
    dplyr::distinct(item_cbs_code, .keep_all = TRUE)

  joined <- cbs |>
    dplyr::filter(!is.na(.data$feed), .data$feed != 0) |>
    dplyr::left_join(items, by = "item_cbs_code") |>
    dplyr::left_join(biomass, by = "Name_biomass") |>
    dplyr::left_join(tax, by = "item_cbs_code") |>
    .apply_residue_kgdm(residue_kgdm, mass_col = "feed") |>
    dplyr::mutate(
      feed_loss_share = .feed_loss_shares(.data$item_cbs_code, feed_loss),
      avail_dm_t = .data$feed *
        (1 - .data$feed_loss_share) *
        .data$product_kgdm_kgfm
    )
  .warn_unclassified_feed(joined)
  joined |>
    dplyr::transmute(
      year = .data$year,
      territory = as.character(.data[[geo_col]]),
      sub_territory = NA_character_,
      item_cbs_code = .data$item_cbs_code,
      feed_group = .data$feed_group,
      feed_quality = .data$feed_quality,
      avail_dm_t = .data$avail_dm_t,
      feed_scale = "national",
      method_feed_loss = feed_loss
    ) |>
    dplyr::filter(
      !is.na(avail_dm_t),
      avail_dm_t > 0,
      !is.na(feed_quality),
      feed_quality != "non_feed"
    )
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
  gaps <- joined |>
    dplyr::filter(
      !(.data$feed_quality %in% "non_feed"),
      is.na(.data$feed_quality) | is.na(.data$avail_dm_t)
    ) |>
    dplyr::summarise(
      feed_t = sum(.data$feed, na.rm = TRUE),
      .by = c("item_cbs_code", "item_cbs", "Name_biomass", "feed_quality")
    )
  if (nrow(gaps) == 0) {
    return(invisible(NULL))
  }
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
  run = list(distribute_surplus = FALSE, feed_eligibility = "feed_table")
) {
  run <- utils::modifyList(
    list(distribute_surplus = FALSE, feed_eligibility = "feed_table"),
    run
  )
  aligned <- .align_feed_polity(production, cbs, data)
  production <- aligned$production
  cbs <- aligned$cbs
  data <- aligned$data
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
  allowance <- spatial$grass_border_allowance
  if (!is.null(allowance) && allowance > 0) {
    result <- .apply_grass_border_grazing(
      result,
      spatial$grass_avail,
      allowance
    )
  }
  list(
    result = result,
    code_shares = .demand_code_shares(codes, data$crosswalk)
  )
}

# Distribute national feed demand to cells: each (year, territory, category)
# demand row is split across the territory's cells by `cell_share` (the cell's
# share of the category's livestock heads), which sums to 1 per category so the
# total is conserved. The mix shares are polity-level, so distributing the mixed
# demand is equivalent to mixing per cell.
.distribute_demand_to_cells <- function(feed_demand, cell_shares) {
  if (nrow(feed_demand) == 0) {
    return(feed_demand)
  }
  cell_shares <- .normalise_cell_shares(cell_shares)
  .warn_uncelled_demand(feed_demand, cell_shares)
  feed_demand |>
    dplyr::select(-sub_territory) |>
    dplyr::inner_join(
      cell_shares,
      by = c("year", "territory", "livestock_category"),
      relationship = "many-to-many"
    ) |>
    dplyr::transmute(
      year,
      territory,
      sub_territory,
      livestock_category,
      item_cbs_code,
      feed_group,
      feed_quality,
      demand_dm_t = demand_dm_t * cell_share,
      fixed_demand
    )
}

# Renormalise cell shares to sum to 1 per (year, territory, livestock_category)
# so per-cell heads that do not sum exactly to 1 (rounding, partial coverage,
# border cells split across polities) neither drop nor inflate the distributed
# demand. Reuses the demand-share helper (equal split if a group sums to 0).
.normalise_cell_shares <- function(cell_shares) {
  cell_shares |>
    dplyr::mutate(
      cell_share = .safe_share(cell_share),
      .by = c(year, territory, livestock_category)
    )
}

# Stable per-cell id (sub_territory) from the 0.5-degree cell centre, shared by
# the grass and livestock cell bridges so their cells align.
.cell_id <- function(lon, lat) {
  sprintf("%.2f_%.2f", lon, lat)
}

# Legacy cell re-keying helper for integer-keyed supports. Native `polity_code`
# cell tables bypass this helper and pass through untouched.
.cells_to_polity_area <- function(cells) {
  if (
    rlang::has_name(cells, "polity_code") &&
      !rlang::has_name(cells, "area_code")
  ) {
    return(cells)
  }
  lookup <- .polity_crosswalk() |>
    as.data.frame() |>
    tibble::as_tibble() |>
    dplyr::filter(!is.na(.data$area_code), !is.na(.data$polity_area_code)) |>
    dplyr::transmute(
      area_code = as.integer(.data$area_code),
      polity_area_code = as.integer(.data$polity_area_code)
    ) |>
    dplyr::distinct(area_code, .keep_all = TRUE)
  cells |>
    dplyr::mutate(area_code = as.integer(.data$area_code)) |>
    dplyr::left_join(lookup, by = "area_code") |>
    dplyr::mutate(
      area_code = dplyr::coalesce(.data$polity_area_code, .data$area_code)
    ) |>
    dplyr::select(-"polity_area_code")
}

# Map gridded grass availability to the local grass_availability schema:
# each 0.5-degree cell becomes a sub_territory under its polity (territory =
# polity_code, or legacy numeric code), and a border cell's grass is split
# across its polities by the SAME share build_gridded_livestock() splits the
# heads by. The result is the per-cell forage ceiling redistribute_feed binds
# the pasture sink to.
#
# The share is read through .normalize_country_grid(), so every name the heads
# accept (`cell_area_frac`, `polity_frac`, ...) is accepted here too, and a
# support with none is refused (S-A5). This used to read `polity_frac` only and
# default to 1 without it; the polycell support the local grain reads by
# default names its share `cell_area_frac`, so each polity of a border cell was
# given the whole cell's grass (whep#1300).
.grass_to_cells <- function(grass, cell_polity) {
  cp <- .normalize_country_grid(.prepare_feed_geo(cell_polity), "cell_polity")
  geo_col <- .geo_key_col(cp)
  grass_norm <- grass |>
    dplyr::mutate(
      year = as.integer(.data$year),
      lon = round(.data$lon, 2),
      lat = round(.data$lat, 2)
    )
  if (nrow(grass_norm) == 0L) {
    return(tibble::tibble(
      year = integer(),
      territory = character(),
      sub_territory = character(),
      grass_avail_dm_t = numeric()
    ))
  }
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
  cp <- cp |>
    dplyr::mutate(
      lon = round(.data$lon, 2),
      lat = round(.data$lat, 2),
      polity_frac = .data$cell_area_frac
    ) |>
    dplyr::select(
      "lon",
      "lat",
      dplyr::all_of(geo_col),
      "polity_frac",
      dplyr::all_of(time_cols)
    )
  joined <- if (length(time_cols) > 0L) {
    .join_grass_cells_by_year(grass_norm, cp)
  } else {
    dplyr::inner_join(
      grass_norm,
      cp,
      by = c("lon", "lat"),
      relationship = "many-to-many"
    )
  }
  if (!identical(geo_col, "polity_code")) {
    joined <- .cells_to_polity_area(joined)
  }
  joined |>
    dplyr::transmute(
      year = as.integer(.data$year),
      territory = as.character(.cast_geo_key(.data[[geo_col]], geo_col)),
      sub_territory = .cell_id(.data$lon, .data$lat),
      grass_avail_dm_t = .data$grass_avail_dm_t * .data$polity_frac
    )
}

.join_grass_cells_by_year <- function(grass_norm, cp) {
  yrs <- sort(unique(grass_norm$year))
  purrr::map(yrs, function(yr) {
    cp_yr <- .filter_country_grid_year(cp, yr) |>
      dplyr::select(-dplyr::any_of("year"))
    grass_norm[grass_norm$year == yr, , drop = FALSE] |>
      dplyr::inner_join(
        cp_yr,
        by = c("lon", "lat"),
        relationship = "many-to-many"
      )
  }) |>
    dplyr::bind_rows()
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
  gridded_heads <- .prepare_feed_geo(gridded_heads)
  geo_col <- .geo_key_col(gridded_heads)
  out <- gridded_heads |>
    dplyr::inner_join(
      mapping,
      by = "species_group",
      relationship = "many-to-many"
    ) |>
    dplyr::summarise(
      heads = sum(.data$heads, na.rm = TRUE),
      .by = dplyr::all_of(c(
        "year",
        geo_col,
        "livestock_category",
        "lon",
        "lat"
      ))
    )
  if (!identical(geo_col, "polity_code")) {
    out <- .cells_to_polity_area(out)
  }
  out |>
    dplyr::mutate(
      year = as.integer(.data$year),
      territory = as.character(.cast_geo_key(.data[[geo_col]], geo_col)),
      sub_territory = .cell_id(.data$lon, .data$lat)
    ) |>
    dplyr::mutate(
      cell_share = .safe_share(.data$heads),
      .by = c(year, territory, livestock_category)
    ) |>
    dplyr::select(
      "year",
      "territory",
      "livestock_category",
      "sub_territory",
      "cell_share"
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
  keys <- dplyr::distinct(cell_shares, year, territory, livestock_category)
  unmatched <- feed_demand |>
    dplyr::filter(.data$demand_dm_t > 0) |>
    dplyr::anti_join(keys, by = c("year", "territory", "livestock_category"))
  if (nrow(unmatched) == 0) {
    return(invisible(NULL))
  }
  dropped <- round(sum(unmatched$demand_dm_t, na.rm = TRUE))
  cats <- unique(unmatched$livestock_category)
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
.apply_grass_border_grazing <- function(result, grass_availability, allowance) {
  sink <- result[
    result$feed_quality == "grass" &
      is.na(result$item_cbs_code) &
      result$hierarchy_level == "6_grassland_unlimited",
    ,
    drop = FALSE
  ]
  if (nrow(sink) == 0) {
    return(result)
  }
  flows <- .grass_border_cells(result, sink, grass_availability) |>
    .grass_border_flows(allowance)
  if (nrow(flows) == 0) {
    return(result)
  }
  rows <- .grass_border_rows(sink, flows)
  if (nrow(rows) == 0) {
    return(result)
  }
  dplyr::bind_rows(result, rows)
}

# Per-cell grass balance: grass demand, capped grass intake, ceiling, surplus,
# and the deficit STILL UNMET after the non-grass substitute cascade already
# filled part of it (so border grazing tops up only the remainder and a cell's
# total intake never exceeds its demand). Coordinates parse from the cell id.
.grass_border_cells <- function(result, sink, grass_availability) {
  per_cell <- sink |>
    dplyr::summarise(
      demand = sum(demand_dm_t, na.rm = TRUE),
      intake = sum(intake_dm_t, na.rm = TRUE),
      .by = c(year, territory, sub_territory)
    )
  substitute <- result[result$feed_group == "substitute", , drop = FALSE] |>
    dplyr::summarise(
      filled = sum(intake_dm_t, na.rm = TRUE),
      .by = c(year, territory, sub_territory)
    )
  ceil <- tibble::as_tibble(grass_availability) |>
    dplyr::mutate(territory = as.character(territory)) |>
    dplyr::summarise(
      ceil = sum(grass_avail_dm_t, na.rm = TRUE),
      .by = c(year, territory, sub_territory)
    )
  out <- per_cell |>
    dplyr::left_join(ceil, by = c("year", "territory", "sub_territory")) |>
    dplyr::left_join(
      substitute,
      by = c("year", "territory", "sub_territory")
    ) |>
    dplyr::mutate(
      ceil = dplyr::coalesce(ceil, 0),
      filled = dplyr::coalesce(filled, 0),
      deficit = pmax(0, demand - intake - filled),
      surplus = pmax(0, ceil - intake)
    )
  coords <- .parse_cell_id(out$sub_territory)
  out$lon <- coords$lon
  out$lat <- coords$lat
  out
}

# Each surplus cell offers `allowance` x surplus to its same-polity king-move
# deficit neighbours, shared in proportion to their deficit; a deficit cell's
# received grass is the sum of inflows, capped at its deficit.
.grass_border_flows <- function(cells, allowance) {
  surplus <- cells |>
    dplyr::filter(surplus > 1e-9) |>
    dplyr::transmute(year, territory, slon = lon, slat = lat, surplus)
  deficit <- cells |>
    dplyr::filter(deficit > 1e-9) |>
    dplyr::select(year, territory, sub_territory, lon, lat, deficit)
  if (nrow(surplus) == 0 || nrow(deficit) == 0) {
    return(.empty_border_flows())
  }
  surplus |>
    tidyr::crossing(.king_move_offsets()) |>
    dplyr::mutate(lon = round(slon + dlon, 2), lat = round(slat + dlat, 2)) |>
    dplyr::inner_join(deficit, by = c("year", "territory", "lon", "lat")) |>
    dplyr::mutate(d_tot = sum(deficit), .by = c(year, territory, slon, slat)) |>
    dplyr::mutate(flow = allowance * surplus * deficit / d_tot) |>
    dplyr::summarise(
      received = sum(flow, na.rm = TRUE),
      deficit = dplyr::first(deficit),
      .by = c(year, territory, sub_territory)
    ) |>
    dplyr::transmute(
      year,
      territory,
      sub_territory,
      received = pmin(received, deficit)
    )
}

# Split each deficit cell's recovered grass across its grass-sink rows in
# proportion to their unmet demand, and emit them as border-grazing intake.
.grass_border_rows <- function(sink, flows) {
  rows <- sink |>
    dplyr::mutate(row_deficit = pmax(0, demand_dm_t - intake_dm_t)) |>
    dplyr::inner_join(flows, by = c("year", "territory", "sub_territory")) |>
    dplyr::mutate(
      cell_deficit = sum(row_deficit),
      .by = c(year, territory, sub_territory)
    ) |>
    dplyr::mutate(
      got = dplyr::if_else(
        cell_deficit > 0,
        received * row_deficit / cell_deficit,
        0
      )
    ) |>
    dplyr::filter(got > 1e-9)
  if (nrow(rows) == 0) {
    return(rows[0, names(sink), drop = FALSE])
  }
  rows |>
    dplyr::transmute(
      year,
      territory,
      sub_territory,
      livestock_category,
      item_cbs_code = NA_integer_,
      feed_group = "grass",
      feed_quality = "grass",
      # 0, not the sink row's demand: the grass demand is already carried on the
      # 6_grassland_unlimited row, so a demand sum across levels never double-counts.
      demand_dm_t = 0,
      intake_dm_t = got,
      scaling_factor = NA_real_,
      hierarchy_level = "8_grass_border_grazing",
      requested_item = NA_integer_,
      source_compartment = sub_territory,
      fixed_demand = TRUE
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
  code_shares <- .prepare_feed_geo(code_shares)
  geo_col <- .geo_key_col(code_shares)
  if (nrow(result) == 0) {
    return(.empty_feed_intake(local, geo_col = geo_col))
  }
  residue_kgdm <- data$residue_kgdm
  if (identical(geo_col, "polity_code") && is.data.frame(residue_kgdm)) {
    residue_kgdm <- .align_residue_kgdm_polity(residue_kgdm)
  }
  result <- .assign_grass_sink_item(result, geo_col = geo_col)
  .warn_unsplit_intake(result, code_shares, geo_col = geo_col)
  result |>
    .split_intake_to_animals(code_shares, geo_col = geo_col) |>
    .label_feed_type(data$item_feedtype) |>
    .intake_to_fresh_matter(data$item_kgdm, residue_kgdm) |>
    .summarise_feed_intake(local, geo_col = geo_col)
}

# Surface intake the reverse-split would silently drop: rows whose territorial
# key did not parse from territory, or whose (year, territory,
# livestock_category) has no Engine-1 demand share. On the national path neither
# occurs; the guard turns a future upstream desync into a visible warning rather
# than corrupted totals.
.warn_unsplit_intake <- function(result, code_shares, geo_col = NULL) {
  geo_col <- geo_col %||% .geo_key_col(code_shares)
  keys <- code_shares |>
    dplyr::select("year", dplyr::all_of(geo_col), "livestock_category") |>
    dplyr::distinct()
  unmatched <- result |>
    dplyr::filter(.data$intake_dm_t > 0) |>
    dplyr::anti_join(keys, by = c("year", geo_col, "livestock_category"))
  if (nrow(unmatched) == 0) {
    return(invisible(NULL))
  }
  dropped <- round(sum(unmatched$intake_dm_t, na.rm = TRUE))
  cats <- unique(unmatched$livestock_category)
  cli::cli_warn(c(
    "Reverse-split has no demand share for {length(cats)} category-area
     combination{?s}: {dropped} t DM of intake is dropped.",
    i = "Cause: a {.field {geo_col}} key that did not parse from territory, or a
      category absent from the Engine-1 demand. Totals will under-count."
  ))
  invisible(NULL)
}

# The unlimited grassland sink emits item_cbs_code = NA; label it with the
# canonical Grassland item (3000) so it carries a real feeding-item code and its
# grass biomass density for the fresh-matter conversion. Grass-deficit substitute
# rows (feed_group "substitute") are left item NA here and handled as leftover
# roughage downstream (NOT folded into grass: their feed is non-grass, so the
# grass density would corrupt fresh matter). Also recover the territorial key.
.assign_grass_sink_item <- function(result, geo_col = "polity_code") {
  out <- result |>
    tibble::as_tibble() |>
    dplyr::mutate(
      item_cbs_code = dplyr::if_else(
        is.na(.data$item_cbs_code) & .data$feed_group == "grass",
        3000L,
        as.integer(.data$item_cbs_code)
      )
    )
  out[[geo_col]] <- .cast_geo_key(out$territory, geo_col)
  out
}

# Reverse-split each category row to its live animals, scaling intake by the
# per-animal demand share (so the per-animal intakes sum back to the category's).
.split_intake_to_animals <- function(
  result,
  code_shares,
  geo_col = NULL
) {
  geo_col <- geo_col %||% .geo_key_col(code_shares)
  result |>
    dplyr::inner_join(
      code_shares,
      by = c("year", geo_col, "livestock_category"),
      relationship = "many-to-many"
    ) |>
    dplyr::mutate(intake_dm_t = .data$intake_dm_t * .data$code_share)
}

# Label every allocated item with its Bouwman feed type. Grass-deficit substitute
# rows (leftover non-grass roughage filling a bounded-grass deficit) are labelled
# residues; unmatched items (none expected nationally) default to crops.
.label_feed_type <- function(result, item_feedtype) {
  result |>
    dplyr::left_join(item_feedtype, by = "item_cbs_code") |>
    dplyr::mutate(
      feed_type = dplyr::case_when(
        feed_group %in% "substitute" ~ "residues",
        !is.na(feed_type) ~ feed_type,
        TRUE ~ "crops"
      )
    )
}

# Convert dry-matter intake to fresh matter via each item's biomass density.
# Substitute rows have no item; report them at a dry-roughage density (0.9) so
# their fresh matter is realistic, not the 5x over-statement a grass density
# would give (a documented MVP value, until the substitute's items are tracked).
.intake_to_fresh_matter <- function(result, item_kgdm, residue_kgdm = NULL) {
  result |>
    dplyr::left_join(item_kgdm, by = "item_cbs_code") |>
    # The same per-country residue content availability was converted with, so
    # a residue tonne returns to the fresh mass it left the balance as.
    .apply_residue_kgdm(residue_kgdm) |>
    dplyr::mutate(
      product_kgdm_kgfm = dplyr::if_else(
        feed_group %in% "substitute",
        0.9,
        product_kgdm_kgfm
      ),
      intake_dry_matter = intake_dm_t,
      intake = intake_dm_t / product_kgdm_kgfm
    )
}

# Collapse to the contract grain and emit its columns. Demand-pull semantics:
# supply = intake, loss = 0, loss_share = 0. The local grain keeps
# sub_territory (cell); the national grain (sub_territory all NA) drops it.
.summarise_feed_intake <- function(
  result,
  local = FALSE,
  geo_col = NULL
) {
  geo_col <- geo_col %||% .geo_key_col(result)
  keep <- (!is.na(result$item_cbs_code) | result$feed_group %in% "substitute") &
    !is.na(result$intake_dm_t) &
    result$intake_dm_t > 0
  if (!any(keep)) {
    empty_geo <- .empty_geo_vec(geo_col)
    empty <- tibble::as_tibble(c(
      list(year = integer()),
      rlang::set_names(list(empty_geo), geo_col),
      list(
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
    ))
    return(.select_feed_intake_cols(empty, local, geo_col = geo_col))
  }
  geo_vals <- .cast_geo_key(result[[geo_col]][keep], geo_col)
  dt <- data.table::data.table(
    year = as.integer(result$year[keep]),
    .fi_geo = geo_vals,
    sub_territory = result$sub_territory[keep],
    live_anim_code = as.integer(result$live_anim_code[keep]),
    item_cbs_code = as.integer(result$item_cbs_code[keep]),
    feed_type = result$feed_type[keep],
    intake = as.numeric(result$intake[keep]),
    intake_dry_matter = as.numeric(result$intake_dry_matter[keep])
  )
  data.table::setnames(dt, ".fi_geo", geo_col)
  by_cols <- c(
    "year",
    geo_col,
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
  .select_feed_intake_cols(agg, local, geo_col = geo_col)
}

# Emit the contract columns, inserting sub_territory (cell) for the local
# grain, and order by the key columns.
.select_feed_intake_cols <- function(agg, local, geo_col = NULL) {
  geo_col <- geo_col %||% .geo_key_col(agg)
  cols <- c(
    "year",
    geo_col,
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
      geo_col,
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
    return(tibble::as_tibble(as.list(out)))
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
  tibble::as_tibble(feed_taxonomy) |>
    dplyr::transmute(
      item_cbs_code = as.integer(item_cbs_code),
      feed_type = dplyr::coalesce(grazer_feedtype, granivore_feedtype)
    ) |>
    dplyr::mutate(
      feed_type = dplyr::if_else(feed_type == "additives", "crops", feed_type)
    ) |>
    dplyr::filter(!is.na(item_cbs_code), !is.na(feed_type)) |>
    dplyr::distinct(item_cbs_code, .keep_all = TRUE)
}

# item_cbs_code -> dry-matter fraction (kg DM / kg fresh) via the biomass coefs.
.item_kgdm_lookup <- function(
  items_full = whep::items_full,
  biomass_coefs = whep::biomass_coefs
) {
  .feed_items_lookup(items_full) |>
    dplyr::left_join(
      .feed_biomass_lookup(biomass_coefs),
      by = "Name_biomass"
    ) |>
    dplyr::transmute(
      item_cbs_code = as.integer(item_cbs_code),
      product_kgdm_kgfm
    ) |>
    dplyr::filter(
      !is.na(item_cbs_code),
      !is.na(product_kgdm_kgfm),
      product_kgdm_kgfm > 0
    ) |>
    dplyr::distinct(item_cbs_code, .keep_all = TRUE)
}
