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
#' `area_code`, `Cropland`, `Pasture` and `agriland`, all in Mha -- with the
#' hectares summed from gridded LUH2 inside the polygon of the polity that
#' `area_code` resolved to in that year, instead of inside present-day borders.
#'
#' The cell-by-polity intersection is not measured here: it is read from the
#' polycell support table ([read_polycell_support()]), which is that
#' intersection measured geodesically on s2 and keyed on each polity's validity
#' interval.
#'
#' A cell's land is shared among the polities whose territory covers it, in
#' proportion to that territory renormalised to one per cell, which is the rule
#' `build_cell_polity_fraction()` already uses. Renormalising matters: LUH2's
#' state fractions are fractions of the whole cell and already discount open
#' water, so weighting them by a raw coastal cell's land share would discount it
#' twice and lose 12-15% of the land of an island or heavily coastal country.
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
#'   `polity_areas` (`year`, `area_code`, `polity_code`), `support` (a
#'   [read_polycell_support()] table), `cover` (`polity_code`, `lon`, `lat`,
#'   `frac`, which is `support` already reduced to one weight per cell) and
#'   `cell_areas` (`year`, `lon`, `lat`, `land_use`, `area_ha`). Each falls back
#'   to its reader when absent.
#' @param example If `TRUE`, return a small fixture instead of reading remote
#'   data. Defaults to `FALSE`.
#'
#' @returns A tibble with columns `year`, `area_code`, `polity_code`,
#'   `Cropland`, `Pasture` and `agriland`. `area_code` is the
#'   `polity_area_code` aggregation bucket, the same key `.read_land_areas()`
#'   emits, so the result is a drop-in for it at the back-cast seam.
#'   `polity_code` names the territory each year was measured on, and is
#'   semicolon-separated where a bucket holds more than one polity in a year.
#'
#' @export
#'
#' @examples
#' build_historical_land_areas(example = TRUE)
build_historical_land_areas <- function(
  years = 1850:1961,
  boundary_step = c("level_step", "relink"),
  data = NULL,
  example = FALSE
) {
  if (isTRUE(example)) {
    return(.example_historical_land_areas())
  }
  boundary_step <- rlang::arg_match(boundary_step)
  years <- sort(unique(as.integer(years)))
  data <- data %||% list()
  polity_areas <- data$polity_areas %||% .polity_area_by_year(years)
  if (
    !rlang::has_name(polity_areas, "polity_code") &&
      rlang::has_name(polity_areas, "area_code")
  ) {
    polity_areas <- .resolve_hist_land_areas(polity_areas)
  }
  cover <- data$cover %||%
    .polity_cell_cover(unique(polity_areas$polity_code), data$support)
  .warn_land_without_polycell(polity_areas, cover)

  purrr::map(
    years,
    \(yr) .measure_land_year(yr, polity_areas, cover, data$cell_areas)
  ) |>
    data.table::rbindlist(use.names = TRUE) |>
    .check_land_classes() |>
    .chain_link_land(boundary_step) |>
    .label_land_polities(polity_areas)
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

.hist_land_key_col <- function(df) {
  if (rlang::has_name(df, "area_code")) {
    return("area_code")
  }
  "polity_code"
}

.resolve_hist_land_areas <- function(polity_areas) {
  req <- data.table::as.data.table(polity_areas)
  resolved <- .add_polity_columns_dt(
    req,
    code_col = "area_code",
    year_col = "year",
    include_unmapped = FALSE,
    backcast_anchor = -Inf
  )
  out <- unique(resolved[
    !is.na(polity_code) & !is.na(polity_area_code),
    .(
      year = as.integer(year),
      area_code = as.integer(polity_area_code),
      polity_code = as.character(polity_code),
      mapping_status
    )
  ])
  .keep_measurable_polities(out)
}

# Native `(year, polity_code)` schedule read directly from `whep::polities`
# real `[start_year, join_end_year)` validity spans (Policy 1 & Policy 11:
# zero `area_code`, zero fabricated pre-1961 polities).
.polities_by_year <- function(years) {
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
  keep <- alive &
    !is.na(codes) &
    !is.na(pstart) &
    !is.na(jend) &
    !is.na(ptype) &
    ptype != "aggregate"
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

# Name the territory each row was measured on. Native `polity_code`-keyed
# tables already carry their territory key and pass through unchanged.
.label_land_polities <- function(wide, polity_areas) {
  if (rlang::has_name(wide, "polity_code")) {
    return(wide)
  }
  key_col <- .hist_land_key_col(wide)
  labels <- polity_areas |>
    tibble::as_tibble() |>
    dplyr::summarise(
      polity_code = paste(sort(unique(.data$polity_code)), collapse = "; "),
      .by = dplyr::all_of(c("year", key_col))
    )
  wide |>
    dplyr::left_join(labels, by = c("year", key_col)) |>
    dplyr::relocate("polity_code", .after = dplyr::all_of(key_col))
}

# The polity every reporting bucket resolves to in every requested year, with
# the back-cast floor switched OFF. Floored (the pipeline default), 1900 Ethiopia
# resolves to the 1961 entity and is measured on its borders; unfloored it
# resolves to ETH-1897-1902 and is measured on that empire's borders, which is
# the whole point of this file.
#
# A bucket can hold more than one polity in one year -- bucket 206 is Sudan
# (former) and holds both Sudan and South Sudan once they split -- so the result
# is deliberately long, and the caller sums land over the bucket's polities.
.polity_area_by_year <- function(years) {
  areas <- unique(.current_area_lookup(include_unmapped = FALSE)$area_code)
  request <- data.table::CJ(
    area_code = areas[!is.na(areas)],
    year = as.integer(years)
  )
  .resolve_hist_land_areas(request)
}

# A polygon can only be measured for a bucket when it really is that bucket's
# territory in that year. Two things break that, and both are silent:
#
# 1. `.add_polity_columns_dt()` falls back to the NEAREST period when no period
#    covers the year, stamping `mapping_status = "out_of_span"`. In 1961 that
#    hands bucket 167 (Czechia) and bucket 185 (the Russian Federation)
#    polygons for states that did not exist, sitting inside Czechoslovakia's and
#    the USSR's. Two live polygons then claim the same cells and split them.
# 2. Most reporting areas have no polity of their own before FAOSTAT begins and
#    resolve to the residual `ROW-1850-2025` -- 62 buckets do in 1961 alone. Each
#    then took 1/62 of every ROW cell, which is what shrank Belgium-Luxembourg
#    to 0.026 Mha of cropland.
#
# Neither is a territory, so neither is measured: the bucket gets no land that
# year and its production is simply not back-cast, exactly as an area with no
# LUH2 match is treated today. A residual standing in for 62 areas cannot be
# any one of their borders, and saying so is the point of the whole exercise.
#
# `out_of_span` is the only status excluded, because it is the only one that
# means "no period covers this year". `manual` is a real, hand-checked mapping
# and carries three of the four dissolved federations -- Czechoslovakia, the
# USSR and Yugoslavia -- which this method reaches WITHOUT
# `federation_land = "successor_union"`, because each has a polygon of its own.
.keep_measurable_polities <- function(resolved) {
  dt <- data.table::as.data.table(resolved)
  key_col <- .hist_land_key_col(dt)
  if (identical(key_col, "polity_code")) {
    keep <- dt[!(mapping_status %in% c("out_of_span", "unmapped"))]
    data.table::setorder(keep, year, polity_code)
    return(unique(keep[, .(year, polity_code)]))
  }
  claims <- dt[,
    .(n_buckets = data.table::uniqueN(.SD[[1L]])),
    by = .(year, polity_code),
    .SDcols = key_col
  ]
  out <- merge(dt, claims, by = c("year", "polity_code"), sort = FALSE)
  keep <- out[
    !(mapping_status %in% c("out_of_span", "unmapped")) & n_buckets == 1L
  ]
  .inform_unmeasurable_buckets(out, keep)
  keep_cols <- c("year", key_col, "polity_code")
  data.table::setorderv(keep, keep_cols)
  keep[, keep_cols, with = FALSE]
}

.inform_unmeasurable_buckets <- function(resolved, keep) {
  key_col <- .hist_land_key_col(resolved)
  lost <- setdiff(unique(resolved[[key_col]]), unique(keep[[key_col]]))
  partial <- keep[, .(n = data.table::uniqueN(year)), by = key_col]
  full <- data.table::uniqueN(keep$year)
  n_kept <- length(unique(keep[[key_col]]))
  cli::cli_inform(c(
    "i" = "{n_kept} bucket{?s} can be measured on
      {?its/their} own borders; {length(lost)} cannot in any year and
      {sum(partial$n < full)} only in some.",
    "i" = "A bucket is skipped where the resolver falls back out of span, or
      where its polity is a residual standing in for several areas. Its
      pre-1962 production is then not back-cast."
  ))
  invisible(NULL)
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
.polity_cell_cover <- function(polity_codes, support = NULL) {
  support <- data.table::as.data.table(support %||% read_polycell_support())
  held <- support[polity_code %in% polity_codes & polity_area_ha > 0]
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
  held[, .(frac = max(polity_area_ha)), by = .(polity_code, lon, lat)]
}

# Land measured for one year, twice: `land_now` inside the polygons live THAT
# year, and `land_next` inside the polygons live the FOLLOWING year. The second
# is what makes the boundary rule possible -- it is the previous year of the
# following year's territory, so `.chain_link_land()` can take every ratio
# between two measurements of the same polygon.
#
# `yr`, not `year`: inside a data.table `[` an argument named after a column is
# shadowed by the column, so `polity_areas[year == year]` silently keeps every
# row. That defect made the polity set never change, which made every boundary
# step disappear -- `test_historical_land_areas.R` is what caught it.
.measure_land_year <- function(yr, polity_areas, cover, cell_areas = NULL) {
  areas <- .luh2_year_cell_areas(yr, cell_areas)
  pa_dt <- data.table::as.data.table(polity_areas)
  key_col <- .hist_land_key_col(pa_dt)
  live <- pa_dt[year == yr]
  now <- .land_in_polygons(areas, live, cover)
  data.table::setnames(now, "land_mha", "land_now")
  now[, year := yr]
  ahead <- pa_dt[year == yr + 1L]
  if (nrow(ahead) == 0L) {
    return(now[, land_next := land_now][])
  }
  nxt <- .land_in_polygons(areas, ahead, cover)
  data.table::setnames(nxt, "land_mha", "land_next")
  nxt[, year := yr]
  # Native `polity_code` mode left-joins `nxt` onto `now` so a polity that only
  # comes into existence in `yr + 1` is never fabricated in `yr` (Policy 1).
  if (identical(key_col, "polity_code")) {
    return(merge(now, nxt, by = c("year", key_col, "land_use"), all.x = TRUE))
  }
  merge(now, nxt, by = c("year", key_col, "land_use"), all = TRUE)
}

# Sum gridded land into each territory, sharing every cell among the polygons
# that cover it in proportion to the covered fraction, renormalised to one per
# cell. Runs natively on `polity_code` when no legacy `area_code` is supplied.
.land_in_polygons <- function(cell_areas, live, cover) {
  live_dt <- data.table::as.data.table(live)
  key_col <- .hist_land_key_col(live_dt)
  sel_cols <- unique(c(key_col, "polity_code"))
  shares <- merge(
    unique(live_dt[, sel_cols, with = FALSE]),
    cover,
    by = "polity_code",
    allow.cartesian = TRUE
  )
  shares <- unique(shares, by = c(key_col, "lon", "lat"))
  shares[, share := frac / sum(frac), by = .(lon, lat)]
  joined <- merge(
    cell_areas,
    shares[, c(key_col, "lon", "lat", "share"), with = FALSE],
    by = c("lon", "lat"),
    allow.cartesian = TRUE
  )
  if (identical(key_col, "polity_code")) {
    grp <- c("polity_code", "land_use")
    return(joined[, .(land_mha = sum(area_ha * share) / 1e6), by = grp])
  }
  joined[,
    .(land_mha = sum(area_ha * share) / 1e6),
    by = .(area_code, land_use)
  ]
}

# Per-cell LUH2 class areas for one year, UNCLIPPED by the present-day country
# grid. read_luh2_landuse() clips to it, which is what this file exists to stop
# doing, so the raw states are aggregated here instead.
.luh2_year_cell_areas <- function(yr, cell_areas = NULL) {
  if (!is.null(cell_areas)) {
    out <- data.table::as.data.table(cell_areas)
    return(out[year == yr, .(lon, lat, land_use, area_ha)])
  }
  states <- .luh2_read_states_source(years = yr, states_source = "auto")
  out <- data.table::as.data.table(.luh2_map_classes(states))
  out[
    land_use %in% c("cropland", "grassland"),
    .(lon, lat, land_use, area_ha = fraction * .cell_area_ha_lat(lat))
  ]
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
  key_col <- .hist_land_key_col(dt)
  data.table::setorderv(dt, c(key_col, "land_use", "year"))
  if (boundary_step == "level_step") {
    dt[, land_mha := land_now]
  } else if (identical(key_col, "polity_code")) {
    grp <- c("polity_code", "land_use")
    dt[, log_ratio := .safe_log_ratio(land_next, land_now), by = grp]
    dt[,
      land_mha := utils::tail(land_now, 1) * exp(.suffix_sum(log_ratio)),
      by = grp
    ]
  } else {
    dt[,
      log_ratio := .safe_log_ratio(land_next, land_now),
      by = .(area_code, land_use)
    ]
    dt[,
      land_mha := utils::tail(land_now, 1) * exp(.suffix_sum(log_ratio)),
      by = .(area_code, land_use)
    ]
  }
  .land_series_to_wide(dt)
}

# log( land_next(y-1) / land_now(y) ), NA where either side is missing or zero.
.safe_log_ratio <- function(land_next, land_now) {
  ratio <- c(NA_real_, utils::head(land_next, -1) / land_now[-1])
  out <- log(ratio)
  out[!is.finite(out)] <- NA_real_
  out[1] <- 0
  out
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
  key_col <- .hist_land_key_col(measured)
  proto <- if (identical(key_col, "polity_code")) {
    tibble::tibble(
      year = integer(),
      polity_code = character(),
      Cropland = double(),
      Pasture = double()
    )
  } else {
    tibble::tibble(
      year = integer(),
      area_code = integer(),
      Cropland = double(),
      Pasture = double()
    )
  }
  measured |>
    tibble::as_tibble() |>
    dplyr::mutate(
      land_use = dplyr::if_else(
        .data$land_use == "cropland",
        "Cropland",
        "Pasture"
      )
    ) |>
    dplyr::select(dplyr::all_of(c("year", key_col, "land_use", "land_mha"))) |>
    tidyr::pivot_wider(names_from = "land_use", values_from = "land_mha") |>
    ensure_columns(proto, defaults = list(Cropland = 0, Pasture = 0)) |>
    dplyr::mutate(agriland = .data$Cropland + .data$Pasture) |>
    dplyr::arrange(.data$year, .data[[key_col]])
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
  key_col <- .hist_land_key_col(polity_areas)
  affected <- unique(
    polity_areas[[key_col]][polity_areas$polity_code %in% missing]
  )
  cli::cli_warn(c(
    "!" = "{length(missing)} polit{?y/ies} reachable from a reporting area have
      no polycell, so {length(affected)} bucket{?s} cannot be measured in every
      year: {.val {utils::head(missing, 5)}}.",
    "i" = "A polity has none when it carries no polygon
      (whep-polities#155) or when {.fn build_polycell_support} excludes it,
      which it does for every {.val aggregate}.",
    "i" = "The series is chain-linked, so a hole also cuts off every earlier
      year of that bucket."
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
  key_col <- .hist_land_key_col(land)
  sel_cols <- unique(c("year", key_col, "polity_code"))
  labelled <- land |>
    dplyr::filter(!is.na(.data$polity_code)) |>
    dplyr::select(dplyr::all_of(sel_cols))
  retired <- .hist_land_retired_codes(labelled$polity_code)
  moved <- if (identical(key_col, "polity_code")) {
    .hist_land_moved_polities(labelled, years, retired)
  } else {
    .hist_land_moved_labels(labelled, years)
  }
  .inform_hist_land_drift(retired, moved)
}

# Polity codes the pin names that the current snapshot has dropped. Split on
# "; " because `.label_land_polities()` collapses a bucket holding more than
# one polity in a year into one semicolon-separated label.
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

# Bucket-years whose label is not what the resolver returns today. The
# resolver's own census is suppressed: it reports on the request made here, not
# on the pin, so repeating it would read as a diagnostic of the drift.
.hist_land_moved_labels <- function(labelled, years) {
  key_col <- .hist_land_key_col(labelled)
  if (identical(key_col, "polity_code")) {
    return(.hist_land_moved_polities(labelled, years))
  }
  today <- suppressMessages(.polity_area_by_year(years)) |>
    tibble::as_tibble() |>
    dplyr::summarise(
      expected = paste(sort(unique(.data$polity_code)), collapse = "; "),
      .by = dplyr::all_of(c("year", key_col))
    )
  labelled |>
    dplyr::inner_join(today, by = c("year", key_col)) |>
    dplyr::filter(.data$polity_code != .data$expected)
}

.inform_hist_land_drift <- function(retired, moved) {
  if (length(retired) == 0L && nrow(moved) == 0L) {
    return(invisible(NULL))
  }
  key_col <- .hist_land_key_col(moved)
  examples <- utils::head(
    paste0(
      moved[[key_col]],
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
      code{?s} the snapshot no longer has, and {nrow(moved)} bucket-year{?s}
      resolve to a different polity today.",
    "*" = "Retired: {.val {utils::head(retired, 5)}}.",
    "*" = "Moved: {.val {examples}}.",
    "i" = "Those bucket-years are measured inside a period's polygon that has
      since been redrawn, so their land is attributed to the wrong territory.
      Regenerate the pin with {.file data-raw/historical_land_areas.R} against
      the current snapshot and re-upload."
  ))
  invisible(NULL)
}
