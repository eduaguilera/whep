# The pre-1962 back-cast estimates production as `tonnes = ha * t_ha`. The yield
# half is already historical: `.fill_yields()` back-casts `t_ha` against the
# `international-yields` pin, 1,058,295 usable pre-1962 observations over
# 1840-1961. The area half is not. It comes from the `luh2-areas` pin, which is
# LUH2 land pre-aggregated to PRESENT-DAY ISO3, so a row labelled with the 1961
# entity is measured on the borders that entity has today.
#
# This file measures the area half on each year's own borders instead, by
# summing gridded LUH2 inside the polygon of the polity that `area_code`
# resolves to IN THAT YEAR, resolved unfloored (`backcast_anchor = -Inf`, the
# switch `.resolve_hist_trade_polities()` already uses for genuinely historical
# trade sources). It adds no information -- every pre-1961 year still derives
# from the 1961 anchor, a land reconstruction and the yield series -- it frames
# the same information on the right territory.
#
# `.add_federation_land_rows()` is the precedent: it already rewrites the land
# table before this same seam, for the same reason (LUH2 keyed on present-day
# ISO3 cannot answer for a dissolved federation). This is that intervention
# generalised from total dissolutions to every territorial change, and it
# subsumes it -- Czechoslovakia has a polygon, so it needs no successor union.
#
# WHICH cells a polity holds is NOT decided here. whep#776 rasterised the
# polygons itself with `terra::extract(exact = TRUE)`; whep#619 had already
# shipped the same intersection as the package's canonical spatial support, the
# polycell -- geodesic `sf::st_area()` on s2, keyed on validity intervals,
# conserving by construction, and unable to hand one cell to two polities twice
# over. This file now reads that table instead of building a second answer to
# the same question (whep#800).

#' Build a pre-1962 land series measured on each year's own borders
#'
#' @description
#' Emit the land table the pre-1962 production back-cast consumes -- `year`,
#' `polity_code`, `Cropland`, `Pasture` and `agriland`, all in Mha -- with the
#' hectares summed from gridded LUH2 inside each polity's own polygon in that
#' year, instead of inside present-day borders.
#'
#' The cell-by-polity intersection is not measured here: it is read from the
#' polycell support table ([read_polycell_support()]), which is that
#' intersection measured geodesically on s2 and keyed on each polity's validity
#' interval. By default (`overlap = "include"`), both the partitioning layer
#' (`support_role == "partition"`) and the non-partitioning overlap layer
#' (`support_role == "overlap"`, covering aggregate reporting buckets such as
#' `BLX-1850-1999`, `F249-1918-1990`, `F237-1954-1975`, `ANT-1961-2010`,
#' regional residuals, and crosswalk reporting-area subnationals such as
#' `PAK-WP-1949-1971`) are measured. Overlap-layer polities are evaluated
#' independently against the partition's own cell denominator so neither
#' partition polities nor nested overlap polities dilute one another.
#'
#' A cell's land is shared among the polities whose territory covers it in
#' proportion to their `polity_area_ha`, capped at the cell's terrestrial area
#' (`terrestrial_ha` from [read_luh2_terrestrial()], falling back to
#' `cell_area_ha` from `support`). When polities partition a cell disjointly
#' (including coastal cells where total polygon area is below the cap), the
#' denominator equals the sum of polity areas so coastal land is never double-
#' discounted. When an overlapping historical umbrella and its constituent
#' polities coexist in the same cell (`sum(frac) > cap`), capping the
#' denominator at the cell's terrestrial/cell area prevents umbrellas and their
#' constituents from being halved.
#'
#' `fill_proxy_growth()` consumes only this series' year-on-year ratios, so a
#' change of territory can only reach the back-cast as a ratio. What that ratio
#' should be is a real choice, and `boundary_step` makes it:
#'
#' * `"relink"` re-measures the previous year inside the **incoming**
#'   polity's polygon before taking the ratio, so only within-territory growth
#'   is ever used and annexing a province never moves the back-cast. On Ethiopia
#'   in 1952, when Eritrea joins, that is +1.9% instead of +8.0%.
#' * `"level_step"` (default) takes the ratio between the two polygons as
#'   measured, so the territorial change passes through as a level step and the
#'   1850 row is scaled to the smaller empire it is labelled with. That is the
#'   reframing the whole method exists for; it is also the option most exposed
#'   to a bad polygon, because an artefact of the polity database then compounds
#'   down the back-cast exactly as a real annexation would.
#'
#' Measured over 1850-1961 against the present-day series, 18.0% of back-cast
#' crop tonnage at 1850 sits between the two rules, falling to 0.07% by 1960.
#'
#' This reads gridded LUH2 for every requested year and is minutes-to-tens-of-
#' minutes of work, so it belongs in a `data-raw/` materialisation step, not in
#' a test or an example.
#'
#' @param years Integer vector of calendar years to measure. Defaults to
#'   `1850:1961`, the span the back-cast uses.
#' @param boundary_step How a year-on-year ratio is taken across a change of
#'   territory: `"level_step"` (default) or `"relink"`. They answer different
#'   questions and differ by up to 18% of back-cast tonnage, so the choice is
#'   the method, not a tuning knob -- see the description.
#'
#'   `"level_step"` lets the series step when the territory changes, because a
#'   different polity is a different thing being measured. That is what a
#'   per-polity series means, and it is why this function exists: on Ethiopia it
#'   puts 1850 cropland at 1.52 Mha against the present-day 3.22, dropping the
#'   land Menelik annexed in the 1880s-90s that the area never held in 1850.
#'
#'   `"relink"` re-measures the previous year inside the incoming polity's
#'   polygon so a change of territory never appears as growth. That suits a
#'   FIXED-territory series, where the step is an artefact. It is NOT the
#'   conservative choice here: because `fill_proxy_growth()` consumes only
#'   ratios, suppressing that channel also suppresses the correction, and
#'   Ethiopia's 1850 comes back to 3.24 Mha -- within 0.6% of the present-day
#'   figure this method exists to replace (whep#761).
#' @param data Named list of pre-loaded inputs bypassing the readers, for tests:
#'   `polity_areas` (`year`, `polity_code`), `support` (a
#'   [read_polycell_support()] table), `cover` (`polity_code`, `lon`, `lat`,
#'   `frac`, optionally `cell_area_ha` and `support_role`, which is `support`
#'   already reduced to one weight per cell), `cell_areas` (`year`, `lon`,
#'   `lat`, `land_use`, `area_ha`), and `cell_land` (`lon`, `lat`,
#'   `terrestrial_ha`, as [read_luh2_terrestrial()] returns it). Each falls back
#'   to its reader when absent.
#' @param overlap Whether to measure `support_role == "overlap"` polities
#'   (aggregates such as `BLX-1850-1999` and crosswalk reporting-area
#'   subnationals) alongside the partition: `"include"` (default) reads
#'   `read_polycell_support(role = "all")` and measures each overlap polity
#'   independently against the partition cell denominator without altering any
#'   partition polity; `"exclude"` reads only `role = "partition"`.
#' @param example If `TRUE`, return a small fixture instead of reading remote
#'   data. Defaults to `FALSE`.
#'
#' @returns A tibble with columns `year`, `polity_code`, `Cropland`, `Pasture`
#'   and `agriland`, measured natively on each polity's polygon in each year.
#'
#' @export
#'
#' @examples
#' build_historical_land_areas(example = TRUE)
build_historical_land_areas <- function(
  years = 1850:1961,
  boundary_step = c("level_step", "relink"),
  data = NULL,
  overlap = c("include", "exclude"),
  example = FALSE
) {
  if (isTRUE(example)) {
    return(.example_historical_land_areas())
  }
  boundary_step <- rlang::arg_match(boundary_step)
  overlap <- rlang::arg_match(overlap)
  include_overlap <- identical(overlap, "include")
  years <- sort(unique(as.integer(years)))
  data <- data %||% list()
  polity_areas <- data$polity_areas %||%
    .polities_by_year(years, include_overlap = include_overlap)
  .check_columns(polity_areas, c("year", "polity_code"), "data$polity_areas")
  cover <- data$cover %||%
    .polity_cell_cover(
      unique(polity_areas$polity_code),
      data$support,
      include_overlap = include_overlap
    )
  cell_land <- data$cell_land %||% .hist_land_cell_terrestrial(data$cell_areas)
  if (!is.null(cell_land)) {
    .check_columns(
      cell_land,
      c("lon", "lat", "terrestrial_ha"),
      "data$cell_land"
    )
  }
  .warn_land_without_polycell(polity_areas, cover)

  pa_dt <- data.table::as.data.table(polity_areas)
  pa_by_yr <- split(
    as.character(pa_dt[["polity_code"]]),
    as.integer(pa_dt[["year"]])
  )
  cover_dt <- data.table::as.data.table(cover)
  cell_land_dt <- if (!is.null(cell_land)) {
    unique(
      data.table::as.data.table(cell_land)[,
        c("lon", "lat", "terrestrial_ha"),
        with = FALSE
      ],
      by = c("lon", "lat")
    )
  } else {
    NULL
  }
  ca_by_yr <- if (!is.null(data$cell_areas)) {
    ca_dt <- data.table::as.data.table(data$cell_areas)
    ca_sub <- ca_dt[
      ca_dt[["year"]] %in%
        years &
        ca_dt[["land_use"]] %in% c("cropland", "grassland")
    ]
    split(
      ca_sub[, c("lon", "lat", "land_use", "area_ha"), with = FALSE],
      as.integer(ca_sub[["year"]])
    )
  } else {
    NULL
  }
  need_next <- identical(boundary_step, "relink")
  shares_cache <- new.env(hash = TRUE, parent = emptyenv())

  n_years <- length(years)
  measured_list <- lapply(seq_len(n_years), function(i) {
    yr <- years[[i]]
    next_yr <- if (i < n_years) years[[i + 1L]] else NA_integer_
    .measure_land_year_fast(
      yr = yr,
      pa_by_yr = pa_by_yr,
      cover_dt = cover_dt,
      ca_by_yr = ca_by_yr,
      has_cell_areas = !is.null(data$cell_areas),
      cell_land_dt = cell_land_dt,
      need_next = need_next,
      shares_cache = shares_cache,
      next_yr = next_yr
    )
  })
  out <- data.table::rbindlist(measured_list, use.names = TRUE) |>
    .check_land_classes() |>
    .chain_link_land(boundary_step)
  whep_carry_access(
    out,
    data$polity_areas,
    polity_areas,
    data$support,
    data$cover,
    cover,
    data$cell_areas,
    data$cell_land,
    cell_land,
    measured_list
  )
}

# Both classes must reach `.land_series_to_wide()`, because a class with no
# rows at all is filled with 0 there by `ensure_columns()` (whep#1034): the
# back-cast then reads a Cropland or Pasture series of zeros, and
# `agriland == Cropland + Pasture` still holds exactly while one half of it is
# missing. On the reader path both labels come from `.luh2_map_classes()`,
# which keeps zero-fraction rows, so a real series always carries both; an
# injected `cell_areas`, or a change to that lookup, is what can drop one.
.check_land_classes <- function(measured) {
  check_labels_supplied(
    measured,
    "land_use",
    c("cropland", "grassland"),
    details = c(
      i = "{.fn build_historical_land_areas} measures the {.val cropland} and
           {.val grassland} classes of {.fn read_luh2_landuse}; check the
           labels of any injected {.code data$cell_areas}."
    )
  )
}

# Native `(year, polity_code)` schedule read directly from `whep::polities`
# real `[start_year, join_end_year)` validity spans (Policy 1 & Policy 11:
# zero `area_code`, zero fabricated pre-1961 polities). When `include_overlap`
# is TRUE, also admits live aggregates and FAOSTAT crosswalk reporting-area
# subnationals that live in `polycell_support(role = "overlap")` (#874) while
# keeping non-crosswalk subnational provinces excluded.
.polities_by_year <- function(years, include_overlap = TRUE) {
  years <- sort(unique(as.integer(years)))
  if (length(years) == 0L) {
    return(data.table::data.table(year = integer(), polity_code = character()))
  }
  p <- whep::polities
  alive <- .polity_is_live(.subset2(p, "wiki_status"))
  ptype <- as.character(.subset2(p, "polity_type"))
  codes <- as.character(.subset2(p, "polity_code"))
  pstart <- as.integer(.subset2(p, "start_year"))
  pend <- as.integer(.subset2(p, "end_year"))
  jend <- .polity_join_end_year(
    pend,
    NA_integer_,
    codes %in% .open_polity_codes()
  )
  in_partition <- !(ptype %in% c("aggregate", "subnational"))
  in_overlap <- isTRUE(include_overlap) &
    (ptype %in%
      "aggregate" |
      (ptype %in% "subnational" & codes %in% .crosswalk_polity_codes()))
  keep <- alive &
    !is.na(codes) &
    !is.na(pstart) &
    !is.na(jend) &
    !is.na(ptype) &
    (in_partition | in_overlap)
  codes <- codes[keep]
  pstart <- pstart[keep]
  jend <- jend[keep]
  rows <- lapply(years, function(yr) {
    hit <- pstart <= yr & jend > yr
    if (!any(hit)) {
      return(NULL)
    }
    data.table::data.table(year = yr, polity_code = codes[hit])
  })
  out <- data.table::rbindlist(rows, use.names = TRUE)
  if (nrow(out) == 0L) {
    return(data.table::data.table(year = integer(), polity_code = character()))
  }
  out <- unique(out, by = c("year", "polity_code"))
  data.table::setorder(out, year, polity_code)
  out
}

.crosswalk_polity_codes <- function() {
  unique(stats::na.omit(as.character(whep::polity_area_crosswalk$polity_code)))
}

# Keep only rows whose polity period is valid and mapped for that year.
.keep_measurable_polities <- function(resolved) {
  dt <- data.table::as.data.table(resolved)
  keep <- dt[!(mapping_status %in% c("out_of_span", "unmapped"))]
  data.table::setorder(keep, year, polity_code)
  unique(keep[, .(year, polity_code)])
}

# How much of each 0.5-degree LUH2 cell each polity holds, read off the polycell
# support table rather than measured here.
#
# WHICH COLUMN IS THE WEIGHT is a decision, and it is measured rather than
# assumed. It is `polity_area_ha`, the polity's whole territory in the cell, and
# NOT `land_area_ha`:
#
#   * `.land_in_polygons()` renormalises the weights to one per cell, and
#     `build_polycell_support()` apportions a cell's inland water across its
#     polycells PRO RATA BY `polity_area_ha`. Within a cell the water is
#     therefore a common factor that cancels exactly in that renormalisation, so
#     subtracting it changes nothing -- except where the cap that keeps
#     `land_area_ha` non-negative bites, and there it does something bad. 1,502
#     polycells covering 62.4 Mha of territory have their whole territory
#     consumed by apportioned water and carry `land_area_ha == 0`: Canada on the
#     Great Lakes and Hudson Bay (12.7 Mha over its periods) and the USSR on the
#     Caspian and Arctic shores (~3 Mha per period) are the largest. Weighting
#     by land drops their claim on those cells outright and hands the cell to a
#     neighbour -- the 12-15% coastal loss whep#776 fought, arriving through a
#     different door. Measured over 1850-1961 it moves Eritrea by up to 23.5%,
#     Switzerland 21.7%, Mali 20.7% and Eswatini 12.1%, and takes two
#     bucket-years to NA outright.
#   * Permanent ice is the one component that does NOT cancel, and it is the
#     small one. `polity_area_ha - ice_area_ha` is a one-expression alternative
#     that moves no bucket-year by as much as 1% -- its largest single-bucket
#     maximum over 1850-1961 is 0.52% on Switzerland, and 246 of 16,125
#     bucket-years move by more than 0.1%. It would also discount 1850 land with
#     a present-day glacier outline, so it is left in.
#
# `polity_area_ha` is also EXACTLY time-invariant per (cell, polity): a maximum
# relative standard deviation of 0 over the 33,433 (cell, polity) pairs the
# shipped table splits into more than one interval, because it is pure geometry.
# That is what lets one cover serve every year, and it is why
# `.land_in_polygons()`'s join on `polity_code` alone really is the
# time-invariant join `.territorial_join_baseline()` classifies it as.
# `land_area_ha` is not time-invariant -- it moves with the water apportionment
# as a cell's set of claimants changes -- so a single cover built on it would
# mix bases across intervals.
.polity_cell_cover <- function(
  polity_codes,
  support = NULL,
  include_overlap = TRUE
) {
  role <- if (isTRUE(include_overlap)) "all" else "partition"
  raw_support <- support %||% read_polycell_support(role = role)
  support <- data.table::as.data.table(raw_support)
  has_role <- rlang::has_name(support, "support_role")
  if (has_role && !isTRUE(include_overlap)) {
    support <- support[!(support[["support_role"]] %in% "overlap")]
  }
  held <- support[
    polity_code %in%
      polity_codes &
      is.finite(polity_area_ha) &
      polity_area_ha > 0
  ]
  if (nrow(held) == 0L) {
    cli::cli_abort(c(
      "No polity in {.arg polity_codes} has a row in the polycell support.",
      i = "The support is keyed on {.field polity_code}. None of
           {.val {utils::head(polity_codes, 3)}} appears in it, which usually
           means it was built against a different {.code polities} vintage;
           regenerate it with {.fn build_polycell_support}."
    ))
  }
  # `max()`, not `unique()`: successive intervals of one polycell repeat the
  # same geometry, and reducing them cannot be allowed to emit the polity twice
  # in one cell, which would double its weight there.
  has_cell_area <- rlang::has_name(held, "cell_area_ha")
  if (!has_cell_area) {
    held[, cell_area_ha := NA_real_]
  }
  if (has_role) {
    # Partition explicitly wins over overlap if both ever appear for the same
    # (polity_code, lon, lat), independent of input row order (#874).
    is_ov <- held[["support_role"]] %in% "overlap"
    held_key <- paste(
      held[["polity_code"]],
      held[["lon"]],
      held[["lat"]],
      sep = "\r"
    )
    if (any(!is_ov) && any(is_ov)) {
      drop_ov <- which(is_ov)[held_key[is_ov] %in% held_key[!is_ov]]
      if (length(drop_ov) > 0L) {
        held <- held[-drop_ov]
        is_ov <- is_ov[-drop_ov]
        held_key <- held_key[-drop_ov]
      }
    }
    role_vals <- dplyr::if_else(is_ov, "overlap", "partition")
    keep_first <- !duplicated(held_key)
    role_lut <- stats::setNames(role_vals[keep_first], held_key[keep_first])
  }
  ca_raw <- as.numeric(held[["cell_area_ha"]])
  held[, cell_area_ha := data.table::fifelse(is.finite(ca_raw), ca_raw, -Inf)]
  out <- held[,
    .(frac = max(polity_area_ha), cell_area_ha = max(cell_area_ha)),
    by = .(polity_code, lon, lat)
  ]
  if (has_cell_area) {
    out[!is.finite(cell_area_ha), cell_area_ha := NA_real_]
  } else {
    out[, cell_area_ha := NULL]
  }
  if (has_role) {
    out_key <- paste(
      out[["polity_code"]],
      out[["lon"]],
      out[["lat"]],
      sep = "\r"
    )
    data.table::set(out, j = "support_role", value = unname(role_lut[out_key]))
  }
  whep_carry_access(out, raw_support)
}

# Read LUH2 static terrestrial area when running on real LUH2 (`cell_areas` is
# NULL) and a local `staticData_quarterdeg.nc` exists. Never aborts when unset,
# falling back cleanly to `cell_area_ha` from `support`.
.hist_land_cell_terrestrial <- function(cell_areas) {
  if (!is.null(cell_areas) || !rlang::is_installed("ncdf4")) {
    return(NULL)
  }
  .hist_land_try_terrestrial("GCB2022") %||%
    .hist_land_try_terrestrial("v2h")
}

.hist_land_try_terrestrial <- function(vintage) {
  dir <- .resolve_whep_path(NULL, .luh2_vintage_var(vintage), required = FALSE)
  if (
    is.null(dir) || !file.exists(file.path(dir, "staticData_quarterdeg.nc"))
  ) {
    return(NULL)
  }
  read_luh2_terrestrial(vintage = vintage, dir = dir)
}

.hist_land_shares_cached <- function(
  codes,
  cover_dt,
  cell_land_dt,
  shares_cache
) {
  if (length(codes) == 0L) {
    return(data.table::data.table(
      polity_code = character(0L),
      lon = numeric(0L),
      lat = numeric(0L),
      share = numeric(0L)
    ))
  }
  ckey <- rlang::hash(codes)
  cached <- get0(ckey, envir = shares_cache, inherits = FALSE)
  if (!is.null(cached)) {
    return(cached)
  }
  shares <- cover_dt[cover_dt[["polity_code"]] %in% codes]
  if (nrow(shares) == 0L) {
    res <- data.table::data.table(
      polity_code = character(0L),
      lon = numeric(0L),
      lat = numeric(0L),
      share = numeric(0L)
    )
    assign(ckey, res, envir = shares_cache)
    return(res)
  }
  if (rlang::has_name(shares, "support_role")) {
    shares <- .dedup_cell_roles(shares)
    is_ov <- shares[["support_role"]] %in% "overlap"
    part_sh <- .share_cell_weights(
      shares[!is_ov],
      cell_land_dt,
      dedup_land = FALSE
    )
    part_den <- unique(
      part_sh[, c("lon", "lat", "denom"), with = FALSE],
      by = c("lon", "lat")
    )
    ov_sh <- .share_overlap_weights(shares[is_ov], part_den)
    keep_cols <- c("polity_code", "lon", "lat", "share")
    res <- data.table::rbindlist(
      list(
        part_sh[, keep_cols, with = FALSE],
        ov_sh[, keep_cols, with = FALSE]
      ),
      use.names = TRUE
    )
  } else {
    shares <- unique(shares, by = c("polity_code", "lon", "lat"))
    shares <- .share_cell_weights(shares, cell_land_dt, dedup_land = FALSE)
    res <- shares[, c("polity_code", "lon", "lat", "share"), with = FALSE]
  }
  data.table::setkeyv(res, c("lon", "lat"))
  assign(ckey, res, envir = shares_cache)
  res
}

.hist_land_sum_year <- function(areas, shares, yr) {
  if (nrow(areas) == 0L || nrow(shares) == 0L) {
    return(data.table::data.table(
      year = integer(0L),
      polity_code = character(0L),
      land_use = character(0L),
      land_mha = numeric(0L)
    ))
  }
  joined <- shares[
    areas,
    on = c("lon", "lat"),
    nomatch = NULL,
    allow.cartesian = TRUE
  ]
  if (nrow(joined) == 0L) {
    return(data.table::data.table(
      year = integer(0L),
      polity_code = character(0L),
      land_use = character(0L),
      land_mha = numeric(0L)
    ))
  }
  data.table::set(joined, j = "year", value = rep(as.integer(yr), nrow(joined)))
  data.table::set(
    joined,
    j = "weighted_ha",
    value = joined[["area_ha"]] * joined[["share"]]
  )
  out <- joined[,
    lapply(.SD, sum),
    by = c("year", "polity_code", "land_use"),
    .SDcols = "weighted_ha"
  ]
  data.table::set(out, j = "land_mha", value = out[["weighted_ha"]] / 1e6)
  out[, "weighted_ha" := NULL]
  out
}

.measure_land_year_fast <- function(
  yr,
  pa_by_yr,
  cover_dt,
  ca_by_yr,
  has_cell_areas,
  cell_land_dt,
  need_next,
  shares_cache,
  next_yr = yr + 1L
) {
  yr_chr <- as.character(yr)
  areas <- if (isTRUE(has_cell_areas)) {
    ca_by_yr[[yr_chr]] %||%
      data.table::data.table(
        lon = numeric(0L),
        lat = numeric(0L),
        land_use = character(0L),
        area_ha = numeric(0L)
      )
  } else {
    .luh2_year_cell_areas(yr, NULL)
  }
  live_codes <- sort(unique(pa_by_yr[[yr_chr]] %||% character(0L)))
  sh_now <- .hist_land_shares_cached(
    live_codes,
    cover_dt,
    cell_land_dt,
    shares_cache
  )
  now <- .hist_land_sum_year(areas, sh_now, yr)
  data.table::setnames(now, "land_mha", "land_now")
  if (!isTRUE(need_next)) {
    data.table::set(now, j = "land_next", value = now[["land_now"]])
    return(whep_carry_access(now, areas))
  }
  ahead_codes <- if (is.na(next_yr)) {
    character(0L)
  } else {
    sort(unique(pa_by_yr[[as.character(next_yr)]] %||% character(0L)))
  }
  if (length(ahead_codes) == 0L || identical(live_codes, ahead_codes)) {
    data.table::set(now, j = "land_next", value = now[["land_now"]])
    return(whep_carry_access(now, areas))
  }
  sh_next <- .hist_land_shares_cached(
    ahead_codes,
    cover_dt,
    cell_land_dt,
    shares_cache
  )
  nxt <- .hist_land_sum_year(areas, sh_next, yr)
  data.table::setnames(nxt, "land_mha", "land_next")
  # Left-join `nxt` onto `now` so a polity that only comes into existence in
  # `next_yr` is never fabricated in `yr` (Policy 1).
  out <- merge(
    now,
    nxt,
    by = c("year", "polity_code", "land_use"),
    all.x = TRUE
  )
  whep_carry_access(out, areas)
}

# Sum gridded land into each polity, sharing every cell among partition polygons
# in proportion to `frac`, capped by the cell's terrestrial area (or
# `cell_area_ha`) so overlapping historical umbrellas and their constituents are
# never halved while disjoint coastal cells still sum to 1. Overlap-layer
# polities (`support_role == "overlap"`) are evaluated independently against the
# partition's cell denominator so neither partition polities nor nested overlap
# polities (e.g. ROW > REUR > BLX) dilute one another (#874).
.land_in_polygons <- function(cell_areas, live, cover, cell_land = NULL) {
  live_dt <- data.table::as.data.table(live)
  shares <- merge(
    unique(live_dt[, .(polity_code)]),
    cover,
    by = "polity_code",
    allow.cartesian = TRUE
  )
  if (rlang::has_name(shares, "support_role")) {
    shares <- .dedup_cell_roles(shares)
    is_ov <- shares[["support_role"]] %in% "overlap"
    part_sh <- .share_cell_weights(shares[!is_ov], cell_land)
    part_den <- unique(part_sh[, .(lon, lat, denom)], by = c("lon", "lat"))
    ov_sh <- .share_overlap_weights(shares[is_ov], part_den)
    shares <- data.table::rbindlist(
      list(
        part_sh[, .(polity_code, lon, lat, share)],
        ov_sh[, .(polity_code, lon, lat, share)]
      ),
      use.names = TRUE
    )
  } else {
    shares <- unique(shares, by = c("polity_code", "lon", "lat"))
    shares <- .share_cell_weights(shares, cell_land)
  }
  joined <- merge(
    cell_areas,
    shares[, .(polity_code, lon, lat, share)],
    by = c("lon", "lat"),
    allow.cartesian = TRUE
  )
  joined[,
    .(land_mha = sum(area_ha * share) / 1e6),
    by = .(polity_code, land_use)
  ]
}

.dedup_cell_roles <- function(shares) {
  if (nrow(shares) == 0L) {
    return(shares)
  }
  ord <- order(shares[["support_role"]] %in% "overlap")
  unique(shares[ord], by = c("polity_code", "lon", "lat"))
}

.share_overlap_weights <- function(ov_shares, part_den) {
  ov_shares <- data.table::copy(data.table::as.data.table(ov_shares))
  if (nrow(ov_shares) == 0L) {
    ov_shares[, share := numeric()]
    return(ov_shares)
  }
  merged <- merge(ov_shares, part_den, by = c("lon", "lat"), all.x = TRUE)
  merged[,
    share := data.table::fifelse(
      !is.finite(frac) | frac <= 0,
      0,
      data.table::fifelse(
        is.na(denom) | denom <= 0,
        1,
        pmin(1, frac / denom)
      )
    )
  ]
  merged
}

.share_cell_weights <- function(shares, cell_land = NULL, dedup_land = TRUE) {
  shares <- data.table::copy(data.table::as.data.table(shares))
  if (nrow(shares) == 0L) {
    shares[, `:=`(denom = numeric(), share = numeric())]
    return(shares)
  }
  if (!is.null(cell_land)) {
    cl <- if (isTRUE(dedup_land)) {
      unique(
        data.table::as.data.table(cell_land)[, .(lon, lat, terrestrial_ha)],
        by = c("lon", "lat")
      )
    } else {
      cell_land
    }
    shares <- cl[shares, on = c("lon", "lat")]
  }
  has_terr <- rlang::has_name(shares, "terrestrial_ha")
  has_cell <- rlang::has_name(shares, "cell_area_ha")
  frac_num <- as.numeric(shares[["frac"]])
  frac_pos <- data.table::fifelse(
    is.finite(frac_num) & frac_num > 0,
    frac_num,
    0
  )
  data.table::set(shares, j = "frac", value = frac_pos)
  shares[, `:=`(sum_p = sum(frac), max_p = max(frac)), by = .(lon, lat)]
  if (!has_terr && !has_cell) {
    shares[, denom := sum_p]
    shares[,
      share := data.table::fifelse(
        frac <= 0 | !is.finite(denom) | denom <= 0,
        0,
        frac / denom
      )
    ]
    return(shares)
  }
  terr_cap <- if (has_terr) {
    tv <- as.numeric(shares[["terrestrial_ha"]])
    data.table::fifelse(is.finite(tv) & tv > 0, tv, NA_real_)
  } else {
    NULL
  }
  cell_cap <- if (has_cell) {
    cv <- as.numeric(shares[["cell_area_ha"]])
    data.table::fifelse(is.finite(cv) & cv > 0, cv, NA_real_)
  } else {
    NULL
  }
  cap <- if (has_terr && has_cell) {
    data.table::fcoalesce(terr_cap, cell_cap)
  } else if (has_terr) {
    terr_cap
  } else {
    cell_cap
  }
  shares[, cap_ha := cap]
  shares[,
    cap_eff := data.table::fifelse(is.na(cap_ha), sum_p, pmax(cap_ha, max_p))
  ]
  shares[, denom := pmin(sum_p, cap_eff)]
  shares[,
    share := data.table::fifelse(
      frac <= 0 | !is.finite(denom) | denom <= 0,
      0,
      pmin(1, frac / denom)
    )
  ]
  shares
}

# Per-cell LUH2 class areas for one year, UNCLIPPED by the present-day country
# grid. read_luh2_landuse() clips to it, which is what this file exists to stop
# doing, so the raw states are aggregated here instead.
.luh2_year_cell_areas <- function(yr, cell_areas = NULL) {
  if (!is.null(cell_areas)) {
    out <- data.table::as.data.table(cell_areas)
    out <- out[
      year == yr & land_use %in% c("cropland", "grassland"),
      .(lon, lat, land_use, area_ha)
    ]
    return(whep_carry_access(out, cell_areas))
  }
  states <- .luh2_read_states_source(years = yr, states_source = "auto")
  out <- data.table::as.data.table(.luh2_map_classes(states))
  out <- out[
    land_use %in% c("cropland", "grassland"),
    .(lon, lat, land_use, area_ha = fraction * .cell_area_ha_lat(lat))
  ]
  whep_carry_access(out, states)
}

# Turn the per-year measurements into one series per bucket whose consecutive
# ratios are all taken between two measurements of the SAME polygon.
#
# `fill_proxy_growth()` reads nothing but those ratios, so re-integrating the
# corrected ratios from the last year backwards is the level-step rule stated as
# a series: L*(last) = land_now(last), and L*(y-1) = L*(y) * land_next(y-1) /
# land_now(y). Where the territory does not change, land_next == land_now and
# the series is the plain measurement. It also makes every ratio immune to a
# CONSTANT overlap between two polygons, because both sides of it are measured
# with the same year's polity set and a constant factor cancels.
.chain_link_land <- function(measured, boundary_step) {
  dt <- data.table::as.data.table(measured)
  data.table::setorder(dt, polity_code, land_use, year)
  if (boundary_step == "level_step") {
    dt[, land_mha := land_now]
  } else {
    dt[,
      log_ratio := .safe_log_ratio(land_next, land_now),
      by = .(polity_code, land_use)
    ]
    dt[,
      land_mha := utils::tail(land_now, 1) * exp(.suffix_sum(log_ratio)),
      by = .(polity_code, land_use)
    ]
  }
  .land_series_to_wide(dt)
}

# log( land_next(y-1) / land_now(y) ): preserves genuine zero land steps
# (`0 / pos -> -Inf`, `0 / 0 -> 0`) while keeping missing or undefined (`pos / 0`)
# breaks as NA so `.suffix_sum()` cuts off only unreachable earlier years.
.safe_log_ratio <- function(land_next, land_now) {
  n <- length(land_now)
  if (n <= 1L) {
    return(rep(0, n))
  }
  num <- utils::head(land_next, -1L)
  den <- land_now[-1L]
  fin <- is.finite(num) & is.finite(den)
  both_zero <- fin & num == 0 & den == 0
  zero_to_pos <- fin & num == 0 & den > 0
  pos_both <- fin & num > 0 & den > 0
  step <- rep(NA_real_, n - 1L)
  step[both_zero] <- 0
  step[zero_to_pos] <- -Inf
  step[pos_both] <- log(num[pos_both] / den[pos_both])
  step[!is.finite(step) & !zero_to_pos] <- NA_real_
  c(0, step)
}

# `sum(x[(k + 1):n])` per position, accumulated from the END so a break stops
# only the years BEFORE it. `cumsum(x)[n] - cumsum(x)` is the same arithmetic
# and the wrong NA behaviour: one unmeasurable year in the middle would make
# `cumsum(x)[n]` NA and wipe out the bucket's whole 1850-1961 series instead of
# just the part the break cuts off. Four polities have no polygon
# (whep-polities#155), so this is reachable, not hypothetical.
.suffix_sum <- function(x) {
  rev(cumsum(rev(c(x[-1], 0))))
}

.land_series_to_wide <- function(measured) {
  lu <- as.character(measured$land_use)
  keep <- !is.na(lu) & lu %in% c("cropland", "grassland")
  dt <- data.table::data.table(
    year = as.integer(measured$year[keep]),
    polity_code = as.character(measured$polity_code[keep]),
    land_use = dplyr::if_else(lu[keep] == "cropland", "Cropland", "Pasture"),
    land_mha = as.numeric(measured$land_mha[keep])
  )
  if (nrow(dt) == 0L) {
    return(tibble::tibble(
      year = integer(0L),
      polity_code = character(0L),
      Cropland = double(0L),
      Pasture = double(0L),
      agriland = double(0L)
    ))
  }
  wide <- data.table::dcast(
    dt,
    year + polity_code ~ land_use,
    value.var = "land_mha",
    fill = 0
  )
  if (!rlang::has_name(wide, "Cropland")) {
    data.table::set(wide, j = "Cropland", value = rep(0, nrow(wide)))
  }
  if (!rlang::has_name(wide, "Pasture")) {
    data.table::set(wide, j = "Pasture", value = rep(0, nrow(wide)))
  }
  data.table::setorderv(wide, c("year", "polity_code"))
  cropland <- as.double(wide[["Cropland"]])
  pasture <- as.double(wide[["Pasture"]])
  tibble::new_tibble(
    list(
      year = wide[["year"]],
      polity_code = wide[["polity_code"]],
      Cropland = cropland,
      Pasture = pasture,
      agriland = cropland + pasture
    ),
    nrow = nrow(wide)
  )
}

# A polity with data and no polycell cannot be measured, and because the series
# is chain-linked a hole also stops every earlier year of that bucket from being
# reached. Say so with the codes, rather than emitting a shorter series and
# letting the loss look like a year range.
#
# Two disjoint reasons land here and the message keeps them apart, because only
# one of them is this package's to fix. A polity has no polycell either because
# it has no polygon at all (`polygon_status = "unassigned"`, whep-polities#155)
# or because `build_polycell_support()` excludes it: it drops
# `polity_type == "aggregate"`, since an aggregate's polygon overlaps its
# members' and the support has to be a partition. Ten of the polities the
# pre-1962 resolver reaches are aggregates, `BLX-1850-1999` among them.
.warn_land_without_polycell <- function(polity_areas, cover) {
  missing <- setdiff(
    unique(polity_areas$polity_code),
    unique(cover$polity_code)
  )
  if (length(missing) == 0L) {
    return(invisible(NULL))
  }
  cli::cli_warn(c(
    "!" = "{length(missing)} polit{?y/ies} have no polycell and cannot be
      measured in every year: {.val {utils::head(missing, 5)}}.",
    "i" = "A polity has none when it carries no polygon
      (whep-polities#155) or when {.code overlap = \"exclude\"} drops the
      aggregate overlap layer.",
    "i" = "The series is chain-linked, so a hole also cuts off every earlier
      year of that polity."
  ))
  invisible(NULL)
}

# Say when the PUBLISHED series was measured on a polity vocabulary the current
# `whep::polities` no longer agrees with (whep#905).
#
# The pin is static per LUH2 vintage AND polities snapshot, and nothing
# rebuilds it when the snapshot is re-synced. The only guard
# `.historical_land_wide()` carried was on year coverage, which cannot see the
# failure that actually happens: the buckets and the years are unchanged, every
# row still carries a number, and each one is measured inside the borders of a
# polity period that has since been redrawn or retired. No identity or total
# over the pin can detect that either -- the land still adds up, on the wrong
# territory. That is the same shape as whep#885, where a missing water layer
# was zero-filled and the producer's own
# `polity_area_ha == land + water + ice` still held.
#
# So the check is on the INPUT the pin was built from rather than on its
# totals. The pin records, per bucket-year, the `polity_code` it was measured
# on, and that label must be what `.polity_area_by_year()` resolves for the
# same bucket-year today. Two things are reported and they fail differently:
#
#   * a code the pin names that `whep::polities` has dropped outright -- the
#     unambiguous proof of a snapshot change;
#   * a bucket-year whose label has moved -- a redrawn period boundary, which
#     is where the land actually shifts, because a different period is a
#     different polygon.
#
# It WARNS rather than aborts. A stale label is a mislabelling, not a missing
# number: the series is still a land reconstruction, and aborting would make
# `land_method = "historical_polity"` unusable for everyone until a
# tens-of-minutes rebuild had been re-uploaded, which no caller can do.
# Aborting, matching the year-gap guard beside it, is the alternative.
#
# Bucket-years the pin does NOT carry are deliberately not reported: the pin
# legitimately omits a bucket whose polity has no polycell, so counting those
# as drift would fire on every run. The check therefore has no false positives
# and one blind spot -- a bucket that is new in the snapshot and absent from
# the pin is invisible here.
.warn_stale_hist_land <- function(land, years) {
  if (!rlang::has_name(land, "polity_code")) {
    cli::cli_warn(c(
      "!" = "The {.val historical-land-areas} pin carries no
        {.field polity_code} column, so it cannot be checked against
        {.code whep::polities}.",
      "i" = "Regenerate it with {.file data-raw/historical_land_areas.R}; the
        column has been part of the schema since whep#800."
    ))
    return(invisible(NULL))
  }
  labelled <- land |>
    dplyr::filter(!is.na(.data$polity_code)) |>
    dplyr::select("year", "polity_code")
  retired <- .hist_land_retired_codes(labelled$polity_code)
  moved <- .hist_land_moved_polities(labelled, years, retired)
  .inform_hist_land_drift(retired, moved)
}

# Polity codes the pin names that the current snapshot has dropped. Split on
# "; " for compatibility with older semicolon-separated pin labels.
.hist_land_retired_codes <- function(labels) {
  named <- unique(unlist(stringr::str_split(labels, "; ")))
  sort(setdiff(named, whep::polities$polity_code))
}

# Pure `polity_code`-keyed rows whose polity exists in `whep::polities` but is
# no longer live in that `year` under the current snapshot.
.hist_land_moved_polities <- function(labelled, years, retired = character()) {
  live <- .polities_by_year(years) |> tibble::as_tibble()
  labelled |>
    dplyr::filter(!(.data$polity_code %in% retired)) |>
    dplyr::anti_join(live, by = c("year", "polity_code")) |>
    dplyr::mutate(expected = "out_of_span")
}

.inform_hist_land_drift <- function(retired, moved) {
  if (length(retired) == 0L && nrow(moved) == 0L) {
    return(invisible(NULL))
  }
  examples <- utils::head(
    paste0(
      moved$polity_code,
      "@",
      moved$year,
      ": ",
      moved$polity_code,
      " -> ",
      moved$expected
    ),
    3
  )
  cli::cli_warn(c(
    "!" = "The {.val historical-land-areas} pin was measured on a different
      {.code whep::polities} snapshot: it names {length(retired)} polity
      code{?s} the snapshot no longer has, and {nrow(moved)} polity-year{?s}
      resolve to a different polity today.",
    "*" = "Retired: {.val {utils::head(retired, 5)}}.",
    "*" = "Moved: {.val {examples}}.",
    "i" = "Those polity-years are measured inside a period's polygon that has
      since been redrawn, so their land is attributed to the wrong territory.
      Regenerate the pin with {.file data-raw/historical_land_areas.R} against
      the current snapshot and re-upload."
  ))
  invisible(NULL)
}
