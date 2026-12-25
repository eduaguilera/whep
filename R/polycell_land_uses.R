#' Partition each polycell into mutually exclusive land uses.
#'
#' @description
#' Split every polycell-year's `land_area_ha` into `cropland`, `grassland`,
#' `urban`, `natural` and `unclassified`, so territorial quantities can be
#' attributed to a land class instead of being assumed agricultural or dropped
#' (issue #423).
#'
#' The **level** of each agricultural class comes from the statistical record,
#' which is authoritative; LUH2 supplies only the **within-country spatial
#' pattern**. The two provenances are recorded in separate columns
#' (`level_source`, `pattern_source`), and their per-polycell difference is
#' emitted as `statistical_pattern_disagreement_ha` rather than being absorbed
#' into the natural class. That column is a transition instrument: its magnitude
#' measures how much LUH2 is still doing, and it is the criterion for retiring
#' LUH2 as a source.
#'
#' Inland water and ice are not land uses. They stay on the polycell as their
#' own categories and never enter a class.
#'
#' @details
#' Per polycell-year:
#'
#' 1. Class **shares** come from the LUH2 `fraction` column - LUH2's share of
#'    the whole cell, which is identical on every polycell of a border cell and
#'    invariant to the reader's `area_basis`. They are applied to the polycell's
#'    own measured `land_area_ha`, so the classes tile the polycell's land by
#'    construction rather than to a tolerance.
#' 2. FAO counts temporary meadows and pastures (item 6633) inside arable land,
#'    while LUH2 books that ground as grassland. That component is therefore
#'    spread over the LUH2 **grassland** pattern but still emitted as
#'    `cropland`, because FAO's class definition is the one being anchored.
#' 3. Each agricultural class is rescaled so its polycells sum to the
#'    statistical national total for that `(polity_code, year)`.
#' 4. Where the anchored area exceeds a polycell's land, it is reconciled by
#'    `overfull_method`, never renormalised in silence.
#' 5. `natural` takes the remainder of `land_area_ha`.
#' 6. A polycell with no pattern coverage is `unclassified` in full - never
#'    `natural`.
#'
#' Where a statistical level is absent for a class-country-year, the LUH2
#' pattern level is used and the row is labelled (`level_source = "luh2"`,
#' `area_source = "pattern_only"`, `allocation_status = "level_missing"`). It is
#' never silently filled. `urban` has no statistical source and is always
#' pattern-only.
#'
#' # Pre-1961 levels
#'
#' FAOSTAT land use starts in 1961, so an unextended level would step at that
#' year. Both agricultural classes are therefore backcast the same way: the FAO
#' 1961 level is carried backwards by LUH2's own national trend, matching FAO
#' exactly at the splice. [get_arable_permanent_land()] already does this for
#' cropland; the pasture backcast here mirrors it, reading the same
#' `luh2-areas` input. A country with no FAO 1961 anchor receives no backcast.
#'
#' A backcast row is labelled `luh2_backcast_cropland` or
#' `luh2_backcast_pasture` in `level_source` and is **excluded** from the
#' statistical-versus-pattern diagnostic, because comparing a backcast with the
#' pattern compares LUH2 with itself.
#'
#' # Reconciling an overfull polycell
#'
#' A national statistical total spread by the LUH2 pattern can give a polycell
#' more agricultural land than it has, driven by countries where FAO and LUH2
#' disagree about how much land is permanent pasture. Measured on this function
#' at 2020: 63.50 Mha, 1.33% of the anchored agricultural area, of which Saudi
#' Arabia is 35.10 Mha and Sudan (former) 14.20 Mha. `overfull_method` selects
#' the treatment and is recorded per row in `method_overfull`:
#'
#' * `"spillover"` (default) places the excess on same-country neighbours,
#'   widening the search ring until it is absorbed, taking non-forested natural
#'   land (LUH2 `primn`, `secdn`) first and forest (`primf`, `secdf`) only as a
#'   fallback. A neighbour can only receive a class it has a row for, so land
#'   the pattern classified nowhere is never quietly credited. The ring each
#'   hectare reached is reported in `spillover_max_ring`; at 2020 it places
#'   63.45 of the 63.50 Mha across 3,878 receiving polycells, at a median ring
#'   of 2 and a maximum of 22, and names the remaining 42,765 ha (two
#'   polycell-classes, in a country whose free land holds neither class) in
#'   `unplaceable_statistical_ha`.
#' * `"cap"` caps the agricultural classes at `land_area_ha` pro rata and leaves
#'   the whole 63.50 Mha in `unplaceable_statistical_ha`. It is the sensitivity
#'   baseline that quantifies what spillover buys.
#'
#' The methods are alternatives, never fallbacks. If `"spillover"` cannot place
#' a hectare anywhere in the country, it stays in `unplaceable_statistical_ha`
#' with a warning and the row still reads `method_overfull = "spillover"`.
#'
#' @param years Integer vector of calendar years to return, or `NULL` (default)
#'   for every year present in the support.
#' @param grassland_level_source Grassland level basis, `"faostat_pasture"`
#'   (default, FAO Land Use item 6655) or `"luh2"`. The default matches the
#'   cropland anchor so both agricultural classes rest on one convention;
#'   `"luh2"` remains selectable for sensitivity analysis and is recorded in
#'   `level_source`. It is never used as a fallback. Note this differs from
#'   [build_grassland_land_extension()]'s own default, which is `"luh2"`: item
#'   6655 excludes temporary meadows and pastures, so the two are a difference
#'   in what `grassland` means and not only in provenance. The divergence is
#'   deliberate and tracked in whep#759; this function always passes its choice
#'   explicitly rather than inheriting a default.
#' @param overfull_method How to reconcile a polycell whose anchored
#'   agricultural area exceeds its land: `"spillover"` (default) or `"cap"`.
#'   See Details.
#' @param data Named list of pre-loaded inputs bypassing the readers:
#'   `polycell_support` (the [read_polycell_support()] table, interval or year
#'   grain), `pattern` (the [read_luh2_landuse()] grid table), `natural_split`
#'   (per cell, the non-forested share of natural land), `cropland_level` (the
#'   [get_arable_permanent_land()] table), `grassland_level` (the
#'   [build_grassland_land_extension()] table) and `temporary_meadows`.
#' @param example If `TRUE`, return a small fixture instead of reading remote
#'   data. Defaults to `FALSE`.
#'
#' @return A tibble with one row per polycell-year-class: `polycell_id`, `lon`,
#'   `lat`, `polity_code`, `year`, `land_use`, `area_ha`,
#'   `area_source` (`anchored`, `pattern_only`, `residual` or `unclassified`),
#'   `level_source`, `pattern_source`, `allocation_status`,
#'   `statistical_pattern_disagreement_ha` (`NA` where no statistical level
#'   applies), `unplaceable_statistical_ha`, `method_overfull`,
#'   `spillover_max_ring`, `coverage_status`, and the polity reporting columns
#'   carried through from the support.
#' @inheritSection whep_polity_columns Polity columns
#'
#' @export
#'
#' @examples
#' build_polycell_land_uses(example = TRUE)
build_polycell_land_uses <- function(
  years = NULL,
  grassland_level_source = c("faostat_pasture", "luh2"),
  overfull_method = c("spillover", "cap"),
  data = list(),
  example = FALSE
) {
  if (isTRUE(example)) {
    return(.example_polycell_land_uses())
  }
  grassland_level_source <- rlang::arg_match(grassland_level_source)
  overfull_method <- rlang::arg_match(overfull_method)

  support <- .plu_support(data$polycell_support, years)
  pattern <- .plu_pattern_shares(.plu_pattern(data$pattern, years), support)
  levels <- .plu_levels(data, pattern, grassland_level_source, years)

  .plu_check_level_key(levels)
  allocated <- .plu_anchored(pattern, levels)
  .plu_warn_unplaced_levels(pattern, levels)
  allocated <- .plu_reconcile(allocated, support, overfull_method, data, years)

  out <- dplyr::bind_rows(
    allocated,
    .plu_residual_natural(support, allocated),
    .plu_unclassified(support, pattern)
  ) |>
    .plu_finalise(overfull_method)
  whep_carry_access(
    out,
    support,
    pattern,
    levels,
    data$polycell_support,
    data$pattern,
    data$cropland_level,
    data$grassland_level,
    data$temporary_meadows,
    data$luh2_grassland,
    data$natural_split
  )
}

# ---- Private helpers: inputs -------------------------------------------------

# The support is read at whatever grain it was published in. The pin is
# interval-keyed (start_year/end_year), so `year` has to be expanded rather than
# assumed; the reader itself validates nothing, hence the column check here.
.plu_support <- function(support, years) {
  support <- support %||% read_polycell_support()
  .plu_check_cols(
    support,
    c("polycell_id", "lon", "lat", "polity_code", "land_area_ha"),
    "data$polycell_support"
  )
  if (!rlang::has_name(support, "year")) {
    support <- expand_polycell_years(support, years)
  }
  keep <- c(
    "polycell_id",
    "lon",
    "lat",
    "polity_code",
    "year",
    "land_area_ha",
    intersect(.plu_polity_cols(), names(support))
  )
  support |>
    dplyr::select(dplyr::any_of(unique(keep))) |>
    .plu_filter_years(years) |>
    .ensure_polity_key() |>
    .plu_check_support_key() |>
    .plu_check_land_area()
}

# Every balance-critical sum below uses `na.rm = TRUE`, so an NA or negative
# land area would propagate to an NA `natural` that the overfull guard cannot
# see and nothing warns about. Missing has to stay missing (S-B7), so it is
# refused here rather than becoming a zero three joins later.
.plu_check_land_area <- function(support) {
  la <- support$land_area_ha
  bad <- which(is.na(la) | la < 0)
  if (length(bad) == 0L) {
    return(support)
  }
  first <- bad[[1L]]
  cli::cli_abort(c(
    "{.field land_area_ha} is missing or negative in {length(bad)} polycell-year{?s}.",
    i = "First: {.val {support$polycell_id[first]}} in {.val {support$year[first]}}
         ({.val {la[first]}}).",
    i = "A land area that cannot be partitioned must not be silently zeroed."
  ))
}

# (polycell_id, year) is the support's only unique key: the interval grain
# splits one polity's interval in a cell whenever a co-occupant arrives or
# leaves, so polycell_id alone repeats. Both the overfull reconciliation and the
# natural residual assume uniqueness, so assert it rather than double-count.
.plu_check_support_key <- function(support) {
  if (nrow(support) <= 1L) {
    return(support)
  }
  dt <- data.table::data.table(
    polycell_id = support$polycell_id,
    year = support$year
  )
  dup_flag <- duplicated(dt)
  if (any(dup_flag)) {
    dup_keys <- unique(dt[dup_flag])
    cli::cli_abort(c(
      "{.arg data$polycell_support} repeats {nrow(dup_keys)} {.field polycell_id} by
       {.field year} pair{?s}.",
      i = "Expand intervals to years before partitioning them.",
      i = "First: {.val {dup_keys$polycell_id[1]}} in {.val {dup_keys$year[1]}}."
    ))
  }
  support
}

# Whole-cell class shares. `fraction` is LUH2's share of the WHOLE cell and is
# repeated identically on every polycell of a border cell, so it is a source
# datum rather than a per-polity quantity: taking shares from it makes the
# partition independent of the reader's area_basis and of its static 2015
# cell-to-country snapshot. Summing `area_ha` over area_code would instead
# import that snapshot into every historical year.
.plu_pattern <- function(pattern, years) {
  pattern <- pattern %||% read_luh2_landuse(resolution = "grid", years = years)
  .plu_check_cols(
    pattern,
    c("lon", "lat", "year", "land_use", "fraction"),
    "data$pattern"
  )
  dt <- data.table::data.table(
    lon = pattern$lon,
    lat = pattern$lat,
    year = pattern$year,
    land_use = pattern$land_use,
    fraction = pattern$fraction
  )
  if (!is.null(years)) {
    yrs <- as.integer(years)
    dt <- dt[dt$year %in% yrs]
  }
  if (nrow(dt) > 1L) {
    keep <- !duplicated(dt, by = c("lon", "lat", "year", "land_use"))
    if (!all(keep)) {
      dt <- dt[keep]
    }
  }
  whep_carry_access(.plu_dt_to_tibble(dt), pattern)
}

# Turn whole-cell shares into polycell areas. The shares are renormalised over
# the four classes so they tile the polycell's own land exactly; a cell whose
# states sum to zero carries no composition and drops out here, to be recovered
# as `unclassified`.
.plu_pattern_shares <- function(pattern, support) {
  sup_cols <- names(support)
  if (nrow(pattern) == 0L || nrow(support) == 0L) {
    empty <- support[0L, , drop = FALSE]
    empty$land_use <- character(0L)
    empty$pattern_ha <- numeric(0L)
    return(whep_carry_access(empty, pattern, support))
  }
  pat_dt <- data.table::data.table(
    lon = pattern$lon,
    lat = pattern$lat,
    year = pattern$year,
    land_use = pattern$land_use,
    fraction = pattern$fraction
  )
  tot_dt <- pat_dt[,
    lapply(.SD, sum, na.rm = TRUE),
    by = c("lon", "lat", "year"),
    .SDcols = "fraction"
  ]
  data.table::setnames(tot_dt, "fraction", "total")
  tot_dt <- tot_dt[tot_dt$total > 0]
  if (nrow(tot_dt) == 0L) {
    empty <- support[0L, , drop = FALSE]
    empty$land_use <- character(0L)
    empty$pattern_ha <- numeric(0L)
    return(whep_carry_access(empty, pattern, support))
  }
  # `natural` is deliberately absent: it is the residual of `land_area_ha`,
  # not a patterned quantity, so taking it from LUH2 as well would let the
  # pattern and the statistical anchor both claim the same hectares.
  ag_dt <- pat_dt[pat_dt$land_use %in% c("cropland", "grassland", "urban")]
  shares <- tot_dt[ag_dt, on = c("lon", "lat", "year"), nomatch = 0L]
  data.table::set(
    shares,
    j = "share",
    value = shares$fraction / shares$total
  )
  shares <- shares[, c("lon", "lat", "year", "land_use", "share"), with = FALSE]
  sup_dt <- data.table::as.data.table(as.list(support))
  joined <- shares[
    sup_dt,
    on = c("lon", "lat", "year"),
    nomatch = 0L,
    allow.cartesian = TRUE
  ]
  data.table::set(
    joined,
    j = "pattern_ha",
    value = joined$share * joined$land_area_ha
  )
  data.table::set(joined, j = "share", value = NULL)
  data.table::setcolorder(joined, c(sup_cols, "land_use", "pattern_ha"))
  whep_carry_access(.plu_dt_to_tibble(joined), pattern, support)
}

# ---- Private helpers: statistical levels -------------------------------------

.plu_levels <- function(data, pattern, grassland_level_source, years) {
  meadows <- .plu_temporary_meadows(data$temporary_meadows, years)
  dplyr::bind_rows(
    .plu_cropland_level(data$cropland_level, meadows, years),
    .plu_grassland_level(
      data$grassland_level,
      pattern,
      grassland_level_source,
      years,
      data$luh2_grassland,
      sort(unique(pattern$year))
    )
  )
}

# FAO physical cropland (arable plus permanent), the DB-1 anchor. Its own
# `source` column distinguishes the FAO record from the pre-1961 LUH2 backcast
# and must be carried through: a backcast row's disagreement with the pattern is
# LUH2 measured against itself, not evidence about LUH2.
.plu_cropland_level <- function(cropland, meadows, years) {
  cropland <- cropland %||% get_arable_permanent_land(years = years)
  df <- cropland |>
    .plu_normalize_polity(
      c("year", "cropland_ha", "source"),
      "data$cropland_level"
    ) |>
    # Scoped here and not only in the reader call, because an INJECTED level
    # table arrives at its own span. The anchoring join keys on `year` and so
    # ignores the surplus rows, but `.plu_warn_unplaced_levels()` does not: left
    # unscoped it measures every year's level against one year's pattern and
    # reports a total larger than the planet. Mirrors the grassland level, which
    # is scoped after its backcast.
    .plu_filter_years(years)
  lvl_ha <- as.numeric(df$cropland_ha)
  keep <- which(!is.na(lvl_ha))
  n <- length(keep)
  src <- df$source[keep]
  out <- tibble::new_tibble(
    list(
      polity_code = as.character(df$polity_code[keep]),
      year = as.integer(df$year[keep]),
      land_use = rep("cropland", n),
      level_ha = lvl_ha[keep],
      level_source = dplyr::if_else(
        !is.na(src) & src == "fao",
        "fao_cropland",
        "luh2_backcast_cropland"
      )
    ),
    nrow = n
  )
  whep_carry_access(.plu_split_meadows(out, meadows), cropland, meadows)
}

# FAO books temporary meadows and pastures inside arable land; LUH2 books that
# ground as grassland. Anchoring the whole cropland level onto the cropland
# pattern therefore squeezes pasture-shaped land into a crop-shaped pattern. The
# component keeps its FAO class and moves to the grassland pattern instead.
.plu_split_meadows <- function(cropland, meadows) {
  n <- nrow(cropland)
  if (is.null(meadows)) {
    cols <- as.list(cropland)
    cols$pattern_class <- cropland$land_use
    return(whep_carry_access(tibble::new_tibble(cols, nrow = n), cropland))
  }
  if (n == 0L) {
    cols <- as.list(cropland)
    cols$pattern_class <- character(0L)
    return(whep_carry_access(
      tibble::new_tibble(cols, nrow = 0L),
      cropland,
      meadows
    ))
  }
  c_key <- paste0(cropland$polity_code, "\r", cropland$year)
  m_key <- paste0(meadows$polity_code, "\r", meadows$year)
  m_idx <- match(c_key, m_key)
  m_ha <- meadows$meadow_ha[m_idx]
  m_ha[is.na(m_ha)] <- 0
  m_ha <- pmin(pmax(m_ha, 0), cropland$level_ha)

  core_ha <- cropland$level_ha - m_ha
  keep_mead <- which(m_ha > 0)
  nm <- length(keep_mead)
  idx_all <- c(seq_len(n), keep_mead)
  out <- tibble::new_tibble(
    list(
      polity_code = cropland$polity_code[idx_all],
      year = cropland$year[idx_all],
      land_use = cropland$land_use[idx_all],
      level_ha = c(core_ha, m_ha[keep_mead]),
      level_source = cropland$level_source[idx_all],
      pattern_class = c(rep("cropland", n), rep("grassland", nm))
    ),
    nrow = n + nm
  )
  whep_carry_access(out, cropland, meadows)
}

# FAOSTAT Land Use item 6633, in hectares.
.plu_temporary_meadows <- function(meadows, years) {
  meadows <- meadows %||% .plu_read_landuse_item(6633L, years)
  if (is.null(meadows) || nrow(meadows) == 0L) {
    return(NULL)
  }
  df <- .plu_normalize_polity(meadows, c("year", "meadow_ha"), "meadows")
  m_ha <- as.numeric(df$meadow_ha)
  keep <- which(!is.na(m_ha))
  if (length(keep) == 0L) {
    return(whep_carry_access(
      tibble::tibble(
        polity_code = character(0L),
        year = integer(0L),
        meadow_ha = numeric(0L)
      ),
      meadows
    ))
  }
  dt <- data.table::data.table(
    polity_code = as.character(df$polity_code[keep]),
    year = as.integer(df$year[keep]),
    meadow_ha = m_ha[keep]
  )
  agg <- dt[,
    lapply(.SD, sum),
    by = c("polity_code", "year"),
    .SDcols = "meadow_ha"
  ]
  whep_carry_access(.plu_dt_to_tibble(agg), meadows)
}

# DB-2. The "luh2" method takes the level from the pattern itself, so the
# disagreement collapses to zero by construction and `level_source` records the
# choice. It is a selectable method, never a fallback.
.plu_grassland_level <- function(
  grassland,
  pattern,
  grassland_level_source,
  years,
  luh2_grassland,
  built_years
) {
  if (identical(grassland_level_source, "luh2")) {
    g_keep <- pattern$land_use == "grassland"
    if (!any(g_keep)) {
      return(whep_carry_access(
        tibble::tibble(
          polity_code = character(0L),
          year = integer(0L),
          land_use = character(0L),
          level_ha = numeric(0L),
          level_source = character(0L),
          pattern_class = character(0L)
        ),
        pattern
      ))
    }
    g_dt <- data.table::data.table(
      polity_code = pattern$polity_code[g_keep],
      year = pattern$year[g_keep],
      land_use = pattern$land_use[g_keep],
      pattern_ha = pattern$pattern_ha[g_keep]
    )
    g_sum <- g_dt[,
      lapply(.SD, sum, na.rm = TRUE),
      by = c("polity_code", "year", "land_use"),
      .SDcols = "pattern_ha"
    ]
    data.table::setnames(g_sum, "pattern_ha", "level_ha")
    n_g <- nrow(g_sum)
    data.table::set(g_sum, j = "level_source", value = rep("luh2", n_g))
    data.table::set(g_sum, j = "pattern_class", value = rep("grassland", n_g))
    return(whep_carry_access(.plu_dt_to_tibble(g_sum), pattern))
  }
  # Passed explicitly, never inherited: the extension's own default is "luh2"
  # (whep#759), which is a different class definition, not a different source.
  grassland <- grassland %||%
    build_grassland_land_extension(source = "faostat_pasture")
  grassland |>
    .plu_normalize_polity(c("year", "impact_u"), "data$grassland_level") |>
    .plu_grassland_statistical() |>
    .plu_bind_pasture_backcast(built_years, luh2_grassland) |>
    .plu_filter_years(years) |>
    dplyr::mutate(pattern_class = "grassland")
}

# `impact_u` summed over (polity_code, year) is FAO item 6655 itself: verified
# 2026-08-11 at a median ratio of 1.0000 over 204 matched areas, with no area
# differing by more than 1%.
.plu_grassland_statistical <- function(grassland) {
  imp <- as.numeric(grassland$impact_u)
  keep <- which(!is.na(imp))
  if (length(keep) == 0L) {
    return(whep_carry_access(
      tibble::tibble(
        polity_code = character(0L),
        year = integer(0L),
        land_use = character(0L),
        level_ha = numeric(0L),
        level_source = character(0L)
      ),
      grassland
    ))
  }
  dt <- data.table::data.table(
    polity_code = as.character(grassland$polity_code[keep]),
    year = as.integer(grassland$year[keep]),
    impact_u = imp[keep]
  )
  agg <- dt[,
    lapply(.SD, sum),
    by = c("polity_code", "year"),
    .SDcols = "impact_u"
  ]
  n <- nrow(agg)
  out <- tibble::new_tibble(
    list(
      polity_code = agg$polity_code,
      year = agg$year,
      land_use = rep("grassland", n),
      level_ha = agg$impact_u,
      level_source = rep("faostat_pasture", n)
    ),
    nrow = n
  )
  whep_carry_access(out, grassland)
}

# ---- Private helpers: the pre-1961 pasture backcast --------------------------

# Carry the FAO 1961 pasture level backwards on LUH2's own national trend, so
# the gridded grassland series does not step at FAOSTAT's start. This mirrors
# .luh2_perennial_backcast() in R/arable_permanent_land.R exactly - same input,
# same splice, same "no FAO anchor means no backcast" rule - so cropland and
# grassland rest on one convention rather than two.
.plu_bind_pasture_backcast <- function(grassland, built_years, luh2_grassland) {
  anchor_year <- 1961L
  # Decided by the years actually being built. A modern-only build needs no
  # backcast, and must not read the trend input to discover that.
  if (length(built_years) == 0L || all(built_years >= anchor_year)) {
    return(grassland)
  }
  luh2 <- luh2_grassland %||% .plu_luh2_grassland()
  if (is.null(luh2)) {
    return(grassland)
  }
  .plu_backcast_polity(grassland, luh2, anchor_year)
}

.plu_backcast_polity <- function(grassland, luh2, anchor_year) {
  luh2_norm <- .plu_normalize_polity(
    luh2,
    c("year", "luh2_ha"),
    "luh2_grassland"
  )
  if (nrow(luh2_norm) == 0L || nrow(grassland) == 0L) {
    return(grassland)
  }
  luh2_dt <- data.table::data.table(
    polity_code = as.character(luh2_norm$polity_code),
    year = as.integer(luh2_norm$year),
    luh2_ha = as.numeric(luh2_norm$luh2_ha)
  )
  luh2_agg <- luh2_dt[,
    lapply(.SD, sum, na.rm = TRUE),
    by = c("polity_code", "year"),
    .SDcols = "luh2_ha"
  ]
  anc_idx <- which(grassland$year == anchor_year & grassland$level_ha > 0)
  luh_anc_idx <- which(
    luh2_agg$year == anchor_year & luh2_agg$luh2_ha > 0
  )
  if (length(anc_idx) == 0L || length(luh_anc_idx) == 0L) {
    return(grassland)
  }
  anc_pol <- as.character(grassland$polity_code[anc_idx])
  anc_fao <- grassland$level_ha[anc_idx]
  luh_pol <- luh2_agg$polity_code[luh_anc_idx]
  luh_1961 <- luh2_agg$luh2_ha[luh_anc_idx]
  m <- match(anc_pol, luh_pol)
  ok_m <- which(!is.na(m))
  if (length(ok_m) == 0L) {
    return(grassland)
  }
  ratio_pol <- anc_pol[ok_m]
  ratio_val <- anc_fao[ok_m] / luh_1961[m[ok_m]]

  pre_idx <- which(luh2_agg$year < anchor_year)
  if (length(pre_idx) == 0L) {
    return(grassland)
  }
  pre_pol <- luh2_agg$polity_code[pre_idx]
  pm <- match(pre_pol, ratio_pol)
  ok_p <- which(!is.na(pm))
  if (length(ok_p) == 0L) {
    return(grassland)
  }
  lvl <- luh2_agg$luh2_ha[pre_idx[ok_p]] * ratio_val[pm[ok_p]]
  fin <- which(is.finite(lvl) & lvl > 0)
  if (length(fin) == 0L) {
    return(grassland)
  }
  sel <- pre_idx[ok_p[fin]]
  n_pre <- length(sel)
  pre <- tibble::new_tibble(
    list(
      polity_code = luh2_agg$polity_code[sel],
      year = luh2_agg$year[sel],
      land_use = rep("grassland", n_pre),
      level_ha = lvl[fin],
      level_source = rep("luh2_backcast_pasture", n_pre)
    ),
    nrow = n_pre
  )
  whep_carry_access(dplyr::bind_rows(grassland, pre), grassland, luh2)
}

# National LUH2 grassland (pastr + range) per polity_code and year, from the same
# `luh2-areas` input the cropland backcast reads. A read that fails yields no
# trend and so no backcast; a pin whose state labels moved is a broken
# contract rather than a failed read, and is re-raised (whep#1034).
# One handler rather than a `whep_absent_input =` sibling: tryCatch() nests
# its handlers, so a re-raise from the first would land in the second.
.plu_luh2_grassland <- function() {
  tryCatch(
    .luh2_national_states(c("pastr", "range")),
    error = function(e) {
      if (inherits(e, "whep_absent_input")) {
        rlang::cnd_signal(e)
      }
      NULL
    }
  )
}

# ---- Private helpers: allocation ---------------------------------------------

# The level join must be many-to-many, because the meadow split deliberately
# puts two levels on the grassland pattern. That permits a fan-out, so the
# levels' own key is asserted here instead: a duplicated row would double a
# country's anchored area and read downstream as twice its cropland.
.plu_check_level_key <- function(levels) {
  if (nrow(levels) <= 1L) {
    return(invisible(NULL))
  }
  key_cols <- c("polity_code", "year", "land_use", "pattern_class")
  dt <- data.table::as.data.table(as.list(levels[key_cols]))
  dup_flag <- duplicated(dt)
  if (!any(dup_flag)) {
    return(invisible(NULL))
  }
  counts <- dt[, list(n = .N), by = key_cols]
  dup <- counts[counts$n > 1L]
  cli::cli_abort(c(
    "{nrow(dup)} statistical level{?s} {?is/are} duplicated.",
    i = "First: {.field {dup$land_use[1]}} for polity
         {.val {dup$polity_code[1]}} in {.val {dup$year[1]}}, {dup$n[1]} rows.",
    i = "One class-polity-year carries one level."
  ))
}

# Rescale each class so its polycells sum to the statistical national total, and
# record the per-polycell difference from the raw pattern. The join is on
# `pattern_class`, so a level whose FAO class differs from the pattern that
# carries it (temporary meadows) lands on the right shape.
.plu_anchored <- function(pattern, levels) {
  group_cols <- intersect(
    c(
      "polycell_id",
      "lon",
      "lat",
      "polity_code",
      "year",
      "land_use",
      "area_source",
      "level_source",
      "pattern_source",
      "allocation_status",
      "coverage_status",
      .plu_polity_cols()
    ),
    c(
      names(pattern),
      "area_source",
      "level_source",
      "pattern_source",
      "allocation_status",
      "coverage_status"
    )
  )
  if (nrow(pattern) == 0L) {
    empty_cols <- list(
      polycell_id = character(0L),
      lon = numeric(0L),
      lat = numeric(0L),
      polity_code = character(0L),
      year = integer(0L),
      land_use = character(0L),
      area_source = character(0L),
      level_source = character(0L),
      pattern_source = character(0L),
      allocation_status = character(0L),
      coverage_status = character(0L)
    )
    for (pc in intersect(.plu_polity_cols(), names(pattern))) {
      empty_cols[[pc]] <- pattern[[pc]][0L]
    }
    empty_cols$area_ha <- numeric(0L)
    empty_cols$statistical_pattern_disagreement_ha <- numeric(0L)
    return(whep_carry_access(
      tibble::new_tibble(empty_cols, nrow = 0L),
      pattern,
      levels
    ))
  }
  pat_dt <- data.table::as.data.table(as.list(pattern))
  nat_dt <- pat_dt[,
    lapply(.SD, sum, na.rm = TRUE),
    by = c("polity_code", "year", "land_use"),
    .SDcols = "pattern_ha"
  ]
  data.table::setnames(nat_dt, "pattern_ha", "pattern_national_ha")
  pat_dt <- nat_dt[pat_dt, on = c("polity_code", "year", "land_use")]
  lvl_dt <- data.table::data.table(
    polity_code = as.character(levels$polity_code),
    year = as.integer(levels$year),
    land_use = as.character(levels$pattern_class),
    land_use_level = as.character(levels$land_use),
    level_ha = as.numeric(levels$level_ha),
    level_source = as.character(levels$level_source)
  )
  joined <- lvl_dt[
    pat_dt,
    on = c("polity_code", "year", "land_use"),
    allow.cartesian = TRUE
  ]
  n <- nrow(joined)
  lu <- joined$land_use_level
  lu_na <- is.na(lu)
  if (any(lu_na)) {
    lu[lu_na] <- joined$land_use[lu_na]
  }
  pat_ha <- joined$pattern_ha
  pat_nat <- joined$pattern_national_ha
  lvl_ha <- joined$level_ha
  lvl_src <- joined$level_source
  anchored <- !is.na(lvl_ha) & (pat_nat > 0 | lvl_ha == 0)
  area_ha <- pat_ha
  scale_mask <- anchored & pat_nat > 0
  if (any(scale_mask)) {
    area_ha[scale_mask] <-
      lvl_ha[scale_mask] * pat_ha[scale_mask] / pat_nat[scale_mask]
  }
  zero_anc <- anchored & pat_nat == 0
  if (any(zero_anc)) {
    area_ha[zero_anc] <- 0
  }
  # A backcast level is LUH2 carried on the FAO 1961 anchor, so its difference
  # from the LUH2 pattern measures LUH2 against itself and must not enter the
  # LUH2-exit metric.
  is_stat <- anchored & (lvl_src %in% c("fao_cropland", "faostat_pasture"))
  disagree <- rep(NA_real_, n)
  if (any(is_stat)) {
    disagree[is_stat] <- area_ha[is_stat] - pat_ha[is_stat]
  }
  area_src <- ifelse(anchored, "anchored", "pattern_only")
  out_lvl_src <- ifelse(anchored, lvl_src, "luh2")
  alloc_status <- rep("level_missing", n)
  alloc_status[lu == "urban"] <- "no_level_source"
  alloc_status[anchored] <- "ok"

  data.table::set(joined, j = "land_use", value = lu)
  data.table::set(joined, j = "area_ha", value = area_ha)
  data.table::set(
    joined,
    j = "statistical_pattern_disagreement_ha",
    value = disagree
  )
  data.table::set(joined, j = "area_source", value = area_src)
  data.table::set(joined, j = "level_source", value = out_lvl_src)
  data.table::set(joined, j = "allocation_status", value = alloc_status)
  data.table::set(joined, j = "pattern_source", value = rep("luh2", n))
  data.table::set(joined, j = "coverage_status", value = rep("observed", n))

  collapsed <- .plu_collapse_split_dt(joined, group_cols)
  whep_carry_access(.plu_dt_to_tibble(collapsed), pattern, levels)
}

# Sum the components a split level produced, so one polycell-year-class is one
# row. area_ha and the disagreement are additive; the labels are identical
# across the components because they come from the same statistical level.
.plu_collapse_split_dt <- function(dt, group_cols) {
  val_cols <- c("area_ha", "statistical_pattern_disagreement_ha")
  keep_cols <- c(group_cols, val_cols)
  if (nrow(dt) <= 1L) {
    return(dt[, keep_cols, with = FALSE])
  }
  dup_fwd <- duplicated(dt, by = group_cols)
  if (!any(dup_fwd)) {
    return(dt[, keep_cols, with = FALSE])
  }
  dup <- dup_fwd | duplicated(dt, by = group_cols, fromLast = TRUE)
  agg <- dt[
    dup,
    lapply(.SD, sum),
    by = group_cols,
    .SDcols = val_cols
  ]
  if (all(dup)) {
    return(agg)
  }
  data.table::rbindlist(
    list(dt[!dup, keep_cols, with = FALSE], agg),
    use.names = TRUE
  )
}

# A statistical level whose class has no pattern anywhere in the country cannot
# be placed, so the anchor does not bind and the national total will not
# reproduce the source (S-B2). That must never pass silently.
.plu_warn_unplaced_levels <- function(pattern, levels) {
  pos_lvl <- levels[
    !is.na(levels$level_ha) & levels$level_ha > 0,
    ,
    drop = FALSE
  ]
  if (nrow(pos_lvl) == 0L) {
    return(invisible(NULL))
  }
  if (nrow(pattern) == 0L) {
    unplaced <- pos_lvl
  } else {
    pat_dt <- data.table::data.table(
      polity_code = pattern$polity_code,
      year = pattern$year,
      land_use = pattern$land_use,
      pattern_ha = pattern$pattern_ha
    )
    placed <- pat_dt[,
      lapply(.SD, sum, na.rm = TRUE),
      by = c("polity_code", "year", "land_use"),
      .SDcols = "pattern_ha"
    ]
    placed <- placed[placed$pattern_ha > 0]
    lvl_dt <- data.table::data.table(
      polity_code = pos_lvl$polity_code,
      year = pos_lvl$year,
      land_use = pos_lvl$pattern_class,
      row_id = seq_len(nrow(pos_lvl))
    )
    unp_dt <- lvl_dt[!placed, on = c("polity_code", "year", "land_use")]
    unplaced <- pos_lvl[unp_dt$row_id, , drop = FALSE]
  }
  if (nrow(unplaced) == 0L) {
    return(invisible(NULL))
  }
  cli::cli_warn(c(
    "{nrow(unplaced)} statistical level{?s} could not be placed: the class has
     no spatial pattern in that polity-year.",
    i = "Affected classes: {.val {sort(unique(unplaced$land_use))}}.",
    i = "Unplaced in total: {.val {sum(unplaced$level_ha)}} ha.",
    i = "Those polity-years do not reproduce their statistical total."
  ))
  invisible(unplaced)
}

# ---- Private helpers: overfull reconciliation --------------------------------

# Dispatch on the selected method. The two are alternatives, not a fallback
# chain: "spillover" that cannot place a hectare reports it rather than capping.
.plu_reconcile <- function(allocated, support, overfull_method, data, years) {
  overfull <- .plu_overfull(allocated, support)
  if (nrow(overfull) == 0L) {
    cols <- as.list(allocated)
    cols$unplaceable_statistical_ha <- rep(0, nrow(allocated))
    cols$spillover_max_ring <- rep(NA_integer_, nrow(allocated))
    return(whep_carry_access(
      tibble::new_tibble(cols, nrow = nrow(allocated)),
      allocated,
      support
    ))
  }
  if (identical(overfull_method, "cap")) {
    return(.plu_cap(allocated, overfull))
  }
  .plu_spillover(allocated, support, overfull, data, years)
}

# Agricultural area a polycell cannot hold, given that urban is pattern-only and
# is not rescaled.
.plu_overfull <- function(allocated, support) {
  if (nrow(allocated) == 0L || nrow(support) == 0L) {
    return(tibble::tibble(
      polycell_id = character(0L),
      year = integer(0L),
      claimed_ha = numeric(0L),
      land_area_ha = numeric(0L),
      excess_ha = numeric(0L)
    ))
  }
  alloc_dt <- data.table::data.table(
    polycell_id = allocated$polycell_id,
    year = allocated$year,
    area_ha = allocated$area_ha
  )
  claimed <- alloc_dt[,
    lapply(.SD, sum, na.rm = TRUE),
    by = c("polycell_id", "year"),
    .SDcols = "area_ha"
  ]
  data.table::setnames(claimed, "area_ha", "claimed_ha")
  sup_dt <- data.table::data.table(
    polycell_id = support$polycell_id,
    year = support$year,
    land_area_ha = support$land_area_ha
  )
  joined <- sup_dt[claimed, on = c("polycell_id", "year"), nomatch = 0L]
  excess <- joined$claimed_ha - joined$land_area_ha
  # Relative tolerance, because real polycells reach 1e5 ha and a fixed
  # 1e-6 ha bound sits at the edge of double-precision noise.
  keep <- excess > 1e-6 + 1e-9 * abs(joined$land_area_ha)
  if (!any(keep)) {
    return(tibble::tibble(
      polycell_id = character(0L),
      year = integer(0L),
      claimed_ha = numeric(0L),
      land_area_ha = numeric(0L),
      excess_ha = numeric(0L)
    ))
  }
  out <- joined[keep]
  data.table::set(out, j = "excess_ha", value = excess[keep])
  data.table::setcolorder(
    out,
    c("polycell_id", "year", "claimed_ha", "land_area_ha", "excess_ha")
  )
  .plu_dt_to_tibble(out)
}

# Cap the rescaled classes pro rata at the polycell's land and leave the
# shortfall named. Measured cost at 2020: 63.50 Mha, 1.33% of the anchored
# total, of which Saudi Arabia alone is 35.10 Mha.
.plu_cap <- function(allocated, overfull) {
  n <- nrow(allocated)
  area_ha <- allocated$area_ha
  unplaceable <- rep(0, n)
  alloc_key <- data.table::data.table(
    polycell_id = allocated$polycell_id,
    year = allocated$year,
    row_id = seq_len(n)
  )
  ov_dt <- data.table::data.table(
    polycell_id = overfull$polycell_id,
    year = overfull$year,
    land_area_ha = overfull$land_area_ha
  )
  hit <- ov_dt[alloc_key, on = c("polycell_id", "year"), nomatch = 0L]
  if (nrow(hit) > 0L) {
    rows <- hit$row_id
    is_anc <- allocated$area_source[rows] == "anchored"
    sub_area <- area_ha[rows]
    sub_dt <- data.table::data.table(
      polycell_id = hit$polycell_id,
      year = hit$year,
      anc_part = ifelse(is_anc, sub_area, 0),
      oth_part = ifelse(is_anc, 0, sub_area)
    )
    sums <- sub_dt[,
      lapply(.SD, sum),
      by = c("polycell_id", "year"),
      .SDcols = c("anc_part", "oth_part")
    ]
    matched <- sums[
      data.table::data.table(
        polycell_id = hit$polycell_id,
        year = hit$year
      ),
      on = c("polycell_id", "year")
    ]
    anc_tot <- matched$anc_part
    oth_tot <- matched$oth_part
    scale <- ifelse(
      anc_tot > 0 & is_anc,
      pmax(hit$land_area_ha - oth_tot, 0) / anc_tot,
      1
    )
    unplaceable[rows] <- sub_area * (1 - scale)
    area_ha[rows] <- sub_area * scale
  }
  cols <- as.list(allocated)
  cols$area_ha <- area_ha
  cols$unplaceable_statistical_ha <- unplaceable
  cols$spillover_max_ring <- rep(NA_integer_, n)
  whep_carry_access(tibble::new_tibble(cols, nrow = n), allocated, overfull)
}

# The published schema, in order. Single source of truth, so the producer and
# the toy fixture cannot drift apart: the fixture selects the same vector.
.plu_output_cols <- function() {
  c(
    "polycell_id",
    "lon",
    "lat",
    "polity_code",
    "year",
    "land_use",
    "area_ha",
    "area_source",
    "level_source",
    "pattern_source",
    "allocation_status",
    "statistical_pattern_disagreement_ha",
    "unplaceable_statistical_ha",
    "method_overfull",
    "spillover_max_ring",
    "coverage_status",
    .plu_polity_cols()
  )
}

.plu_finalise <- function(x, overfull_method) {
  n <- nrow(x)
  dt <- data.table::as.data.table(as.list(x))
  data.table::set(dt, j = "method_overfull", value = rep(overfull_method, n))
  unp <- dt$unplaceable_statistical_ha
  unp[is.na(unp)] <- 0
  data.table::set(dt, j = "unplaceable_statistical_ha", value = unp)
  keep <- intersect(.plu_output_cols(), names(dt))
  dt <- dt[, keep, with = FALSE]
  if (n > 1L) {
    data.table::setorderv(
      dt,
      c("year", "polycell_id", "land_use"),
      na.last = TRUE
    )
  }
  whep_carry_access(.plu_dt_to_tibble(dt), x)
}

# `natural` is the remainder of land_area_ha. It carries no disagreement of its
# own: the anchor gap is named on the agricultural rows that produced it.
.plu_residual_natural <- function(support, allocated) {
  if (nrow(allocated) == 0L || nrow(support) == 0L) {
    empty <- support[0L, , drop = FALSE]
    empty$allocated_ha <- numeric(0L)
    empty$land_use <- character(0L)
    empty$area_ha <- numeric(0L)
    empty$area_source <- character(0L)
    empty$level_source <- character(0L)
    empty$pattern_source <- character(0L)
    empty$allocation_status <- character(0L)
    empty$statistical_pattern_disagreement_ha <- numeric(0L)
    empty$unplaceable_statistical_ha <- numeric(0L)
    empty$spillover_max_ring <- integer(0L)
    empty$coverage_status <- character(0L)
    return(whep_carry_access(empty, support, allocated))
  }
  alloc_dt <- data.table::data.table(
    polycell_id = allocated$polycell_id,
    year = allocated$year,
    area_ha = allocated$area_ha
  )
  tot <- alloc_dt[,
    lapply(.SD, sum, na.rm = TRUE),
    by = c("polycell_id", "year"),
    .SDcols = "area_ha"
  ]
  data.table::setnames(tot, "area_ha", "allocated_ha")
  sup_dt <- data.table::as.data.table(as.list(support))
  res <- sup_dt[tot, on = c("polycell_id", "year"), nomatch = 0L]
  n <- nrow(res)
  data.table::set(res, j = "land_use", value = rep("natural", n))
  data.table::set(
    res,
    j = "area_ha",
    value = pmax(res$land_area_ha - res$allocated_ha, 0)
  )
  data.table::set(res, j = "area_source", value = rep("residual", n))
  data.table::set(res, j = "level_source", value = rep(NA_character_, n))
  data.table::set(res, j = "pattern_source", value = rep("luh2", n))
  data.table::set(res, j = "allocation_status", value = rep("ok", n))
  data.table::set(
    res,
    j = "statistical_pattern_disagreement_ha",
    value = rep(NA_real_, n)
  )
  data.table::set(res, j = "unplaceable_statistical_ha", value = rep(0, n))
  data.table::set(res, j = "spillover_max_ring", value = rep(NA_integer_, n))
  data.table::set(res, j = "coverage_status", value = rep("observed", n))
  whep_carry_access(.plu_dt_to_tibble(res), support, allocated)
}

# Step 6: land the pattern cannot classify stays `unclassified`, never natural.
# A cell whose LUH2 states sum to zero is dropped by .plu_pattern_shares() and
# so is absent here, which is what routes its land to this branch rather than
# letting the residual book it as natural.
.plu_unclassified <- function(support, pattern) {
  sup_dt <- data.table::as.data.table(as.list(support))
  if (nrow(pattern) > 0L && nrow(sup_dt) > 0L) {
    pat_keys <- unique(data.table::data.table(
      polycell_id = pattern$polycell_id,
      year = pattern$year
    ))
    uncl <- sup_dt[!pat_keys, on = c("polycell_id", "year")]
  } else {
    uncl <- sup_dt
  }
  n <- nrow(uncl)
  data.table::set(uncl, j = "land_use", value = rep("unclassified", n))
  data.table::set(uncl, j = "area_ha", value = uncl$land_area_ha)
  data.table::set(uncl, j = "area_source", value = rep("unclassified", n))
  data.table::set(uncl, j = "level_source", value = rep(NA_character_, n))
  data.table::set(uncl, j = "pattern_source", value = rep(NA_character_, n))
  data.table::set(
    uncl,
    j = "allocation_status",
    value = rep("pattern_missing", n)
  )
  data.table::set(
    uncl,
    j = "statistical_pattern_disagreement_ha",
    value = rep(NA_real_, n)
  )
  data.table::set(uncl, j = "unplaceable_statistical_ha", value = rep(0, n))
  data.table::set(uncl, j = "spillover_max_ring", value = rep(NA_integer_, n))
  data.table::set(uncl, j = "coverage_status", value = rep("unavailable", n))
  whep_carry_access(.plu_dt_to_tibble(uncl), support, pattern)
}

# ---- Private helpers: spillover ----------------------------------------------

# Place the excess on same-country neighbours instead of discarding it, widening
# the search ring until it is absorbed (there is no distance cap: measured at
# 2020 it reaches a median ring of 2 but a maximum of 22, because overfull
# polycells cluster and the free land is far from the countries that need it;
# capping the search would strand what the tail places).
# Non-forested natural land is consumed first and forest only as a fallback.
.plu_spillover <- function(allocated, support, overfull, data, years) {
  donors <- .plu_donor_excess(allocated, overfull)
  receivers <- .plu_receiver_capacity(allocated, support, data, years)
  # Restrict pairing to real slots (polycell-year-class rows present in the
  # pattern) so a hectare is either placed on a neighbour that can hold it or
  # reported as unplaceable rather than dropped in `.plu_apply_received()`.
  slots <- unique(data.table::data.table(
    polycell_id = allocated$polycell_id,
    year = allocated$year,
    land_use = allocated$land_use
  ))
  moved <- .plu_spill_rings(donors, receivers, slots)

  out <- allocated |>
    .plu_apply_donor_excess(donors) |>
    .plu_apply_received(moved$received) |>
    .plu_apply_unplaced(moved$unplaced)
  whep_carry_access(out, allocated, support, overfull, data$natural_split)
}

# The polycell-year excess, apportioned across that polycell's classes pro rata,
# so a hectare keeps the class it was anchored as when it moves.
.plu_donor_excess <- function(allocated, overfull) {
  alloc_dt <- data.table::data.table(
    polycell_id = allocated$polycell_id,
    year = allocated$year,
    land_use = allocated$land_use,
    polity_code = allocated$polity_code,
    lon = allocated$lon,
    lat = allocated$lat,
    area_ha = allocated$area_ha,
    area_source = allocated$area_source
  )
  ov_dt <- data.table::data.table(
    polycell_id = overfull$polycell_id,
    year = overfull$year,
    excess_ha = overfull$excess_ha
  )
  joined <- ov_dt[alloc_dt, on = c("polycell_id", "year"), nomatch = 0L]
  if (nrow(joined) == 0L) {
    return(tibble::tibble(
      polycell_id = character(0L),
      year = integer(0L),
      land_use = character(0L),
      polity_code = character(0L),
      lon = numeric(0L),
      lat = numeric(0L),
      donated_ha = numeric(0L)
    ))
  }
  is_anc <- joined$area_source == "anchored"
  data.table::set(
    joined,
    j = "anc_part",
    value = ifelse(is_anc, joined$area_ha, 0)
  )
  anc_tot <- joined[,
    lapply(.SD, sum),
    by = c("polycell_id", "year"),
    .SDcols = "anc_part"
  ]
  data.table::setnames(anc_tot, "anc_part", "anchored_ha")
  joined <- anc_tot[joined, on = c("polycell_id", "year")]
  donated <- ifelse(
    joined$anchored_ha > 0 & joined$area_source == "anchored",
    joined$excess_ha * joined$area_ha / joined$anchored_ha,
    0
  )
  keep <- !is.na(donated) & donated > 0
  out <- joined[
    keep,
    c("polycell_id", "year", "land_use", "polity_code", "lon", "lat"),
    with = FALSE
  ]
  data.table::set(out, j = "donated_ha", value = donated[keep])
  .plu_dt_to_tibble(out)
}

# What a polycell can absorb: its unclaimed land, which the residual would
# otherwise book as natural. Split by the non-forested share so `primn`/`secdn`
# is consumed before `primf`/`secdf`.
.plu_receiver_capacity <- function(allocated, support, data, years) {
  split <- .plu_natural_split(data$natural_split, years)
  sup_dt <- data.table::data.table(
    polycell_id = support$polycell_id,
    year = support$year,
    polity_code = support$polity_code,
    lon = support$lon,
    lat = support$lat,
    land_area_ha = support$land_area_ha
  )
  if (nrow(allocated) > 0L) {
    alloc_dt <- data.table::data.table(
      polycell_id = allocated$polycell_id,
      year = allocated$year,
      area_ha = allocated$area_ha
    )
    claimed <- alloc_dt[,
      lapply(.SD, sum, na.rm = TRUE),
      by = c("polycell_id", "year"),
      .SDcols = "area_ha"
    ]
    data.table::setnames(claimed, "area_ha", "claimed_ha")
    rec <- claimed[sup_dt, on = c("polycell_id", "year")]
    cl <- rec$claimed_ha
    cl[is.na(cl)] <- 0
  } else {
    rec <- sup_dt
    cl <- rep(0, nrow(rec))
  }
  spare <- pmax(rec$land_area_ha - cl, 0)
  keep <- spare > 0
  if (!any(keep)) {
    return(tibble::tibble(
      polycell_id = character(0L),
      year = integer(0L),
      polity_code = character(0L),
      lon = numeric(0L),
      lat = numeric(0L),
      free_nonforest = numeric(0L),
      free_forest = numeric(0L)
    ))
  }
  rec <- rec[keep]
  spare <- spare[keep]
  if (nrow(split) > 0L) {
    sp_dt <- data.table::data.table(
      lon = split$lon,
      lat = split$lat,
      nonforest_share = split$nonforest_share
    )
    rec <- sp_dt[rec, on = c("lon", "lat")]
    nf_share <- rec$nonforest_share
    nf_share[is.na(nf_share)] <- 1
  } else {
    nf_share <- rep(1, nrow(rec))
  }
  free_nf <- spare * nf_share
  out <- data.table::data.table(
    polycell_id = rec$polycell_id,
    year = rec$year,
    polity_code = rec$polity_code,
    lon = rec$lon,
    lat = rec$lat,
    free_nonforest = free_nf,
    free_forest = spare - free_nf
  )
  .plu_dt_to_tibble(out)
}

# The non-forested share of natural land per cell, from the raw LUH2 states.
# Absent, every hectare of spare land counts as non-forested, which makes the
# forest fallback unreachable rather than silently permissive.
.plu_natural_split <- function(split, years) {
  if (!is.null(split)) {
    .plu_check_cols(split, c("lon", "lat", "nonforest_share"), "natural_split")
    return(dplyr::select(split, "lon", "lat", "nonforest_share"))
  }
  .plu_read_natural_split(years)
}

# WHEP's LUH2 reader collapses primf, secdf, primn and secdn into one `natural`
# class, so the forest split has to come from the raw states. Without it every
# hectare of spare land would count as non-forested, the forest fallback would
# be unreachable, and spillover would silently ignore the preference it
# documents. Returns an empty table when the states cannot be read, which makes
# the preference inert rather than wrong.
.plu_read_natural_split <- function(years) {
  states <- tryCatch(
    .luh2_read_states_source(years = years),
    error = function(e) NULL
  )
  if (is.null(states) || !rlang::has_name(states, "land_use")) {
    return(tibble::tibble(
      lon = numeric(0),
      lat = numeric(0),
      nonforest_share = numeric(0)
    ))
  }
  nat_classes <- c("primf", "secdf", "primn", "secdn")
  keep <- states$land_use %in% nat_classes
  if (!any(keep)) {
    return(tibble::tibble(
      lon = numeric(0),
      lat = numeric(0),
      nonforest_share = numeric(0)
    ))
  }
  frac <- states$fraction[keep]
  is_for <- states$land_use[keep] %in% c("primf", "secdf")
  dt <- data.table::data.table(
    lon = states$lon[keep],
    lat = states$lat[keep],
    nonforest = ifelse(is_for, 0, frac),
    total = frac
  )
  agg <- dt[,
    lapply(.SD, sum, na.rm = TRUE),
    by = c("lon", "lat"),
    .SDcols = c("nonforest", "total")
  ]
  nf_share <- ifelse(agg$total > 0, agg$nonforest / agg$total, 1)
  tibble::new_tibble(
    list(lon = agg$lon, lat = agg$lat, nonforest_share = nf_share),
    nrow = nrow(agg)
  )
}

# Indexed spillover ring search. Tracks donor demand and receiver capacity as
# dense numeric vectors with an n_receivers x n_classes slot mask so each ring
# updates only matched pairs without rebuilding full tables.
.plu_spill_rings <- function(donors, receivers, slots) {
  n_d <- nrow(donors)
  if (n_d == 0L) {
    return(list(
      received = .plu_empty_received(),
      unplaced = .plu_empty_unplaced()
    ))
  }
  left_ha <- as.numeric(donors$donated_ha)
  d_py_str <- paste0(donors$polity_code, "\r", donors$year)
  u_py <- unique(d_py_str)
  d_py <- match(d_py_str, u_py)
  u_lu <- unique(donors$land_use)
  n_lu <- length(u_lu)
  d_lu <- match(donors$land_use, u_lu)
  d_lon <- as.numeric(donors$lon)
  d_lat <- as.numeric(donors$lat)

  r_py_all <- match(paste0(receivers$polity_code, "\r", receivers$year), u_py)
  r_keep <- which(!is.na(r_py_all))
  r_sub <- receivers[r_keep, , drop = FALSE]
  n_r <- nrow(r_sub)
  r_py <- r_py_all[r_keep]
  r_lon <- as.numeric(r_sub$lon)
  r_lat <- as.numeric(r_sub$lat)
  free_nf <- as.numeric(r_sub$free_nonforest)
  free_f <- as.numeric(r_sub$free_forest)

  has_slot <- matrix(FALSE, nrow = n_r, ncol = n_lu)
  if (n_r > 0L && nrow(slots) > 0L) {
    s_lu <- match(slots$land_use, u_lu)
    s_ok <- !is.na(s_lu)
    if (any(s_ok)) {
      rec_idx_dt <- data.table::data.table(
        polycell_id = r_sub$polycell_id,
        year = r_sub$year,
        r_idx = seq_len(n_r)
      )
      slot_dt <- data.table::data.table(
        polycell_id = slots$polycell_id[s_ok],
        year = slots$year[s_ok],
        lu_id = s_lu[s_ok]
      )
      m <- rec_idx_dt[slot_dt, on = c("polycell_id", "year"), nomatch = 0L]
      if (nrow(m) > 0L) {
        has_slot[cbind(m$r_idx, m$lu_id)] <- TRUE
      }
    }
  }

  # Pre-index receivers by (py, lon, lat) once outside the ring loop so
  # single-match lookups use C-level match() instead of per-ring data.table
  # joins (which incur OpenMP thread spin on small tables).
  r_key <- if (n_r > 0L) paste(r_py, r_lon, r_lat, sep = "|") else character(0L)
  r_key_unique <- anyDuplicated(r_key) == 0L

  ctx <- list(
    d_py = d_py,
    d_lu = d_lu,
    d_lon = d_lon,
    d_lat = d_lat,
    r_py = r_py,
    r_lon = r_lon,
    r_lat = r_lat,
    r_key = r_key,
    r_key_unique = r_key_unique,
    has_slot = has_slot,
    n_lu = n_lu,
    n_r = n_r
  )

  moved_parts <- list()
  ring <- 1L
  max_ring <- .plu_max_ring()
  repeat {
    d_act <- which(left_ha > 1e-9)
    if (length(d_act) == 0L || n_r == 0L || ring > max_ring) {
      break
    }
    r_act <- .plu_reachable_idx(d_act, free_nf + free_f, ctx)
    if (length(r_act) == 0L) {
      break
    }
    p1 <- .plu_allocate_pool_idx(d_act, r_act, left_ha, free_nf, ring, ctx)
    left_ha <- p1$left_ha
    free_nf <- p1$pool_vec
    if (!is.null(p1$moved)) {
      moved_parts[[length(moved_parts) + 1L]] <- p1$moved
    }
    d_act2 <- d_act[left_ha[d_act] > 1e-9]
    if (length(d_act2) > 0L) {
      p2 <- .plu_allocate_pool_idx(d_act2, r_act, left_ha, free_f, ring, ctx)
      left_ha <- p2$left_ha
      free_f <- p2$pool_vec
      if (!is.null(p2$moved)) {
        moved_parts[[length(moved_parts) + 1L]] <- p2$moved
      }
    }
    ring <- ring + 1L
  }

  received <- if (length(moved_parts) == 0L) {
    .plu_empty_received()
  } else {
    all_m <- data.table::rbindlist(moved_parts, use.names = TRUE)
    tibble::new_tibble(
      list(
        polycell_id = r_sub$polycell_id[all_m$r_idx],
        year = r_sub$year[all_m$r_idx],
        land_use = u_lu[all_m$lu_id],
        received_ha = all_m$received_ha,
        ring = all_m$ring
      ),
      nrow = nrow(all_m)
    )
  }

  rem <- which(left_ha > 1e-9)
  unplaced <- if (length(rem) == 0L) {
    .plu_empty_unplaced()
  } else {
    tibble::new_tibble(
      list(
        polycell_id = donors$polycell_id[rem],
        year = donors$year[rem],
        land_use = donors$land_use[rem],
        unplaceable_statistical_ha = left_ha[rem]
      ),
      nrow = length(rem)
    )
  }
  .plu_warn_unplaced_spill(unplaced, ring)
  list(received = received, unplaced = unplaced)
}

# Receivers that still have positive spare capacity and hold a class demanded
# within their own polity-year.
.plu_reachable_idx <- function(d_act, spare_tot, ctx) {
  has_spare <- spare_tot > 1e-9
  if (!any(has_spare)) {
    return(integer(0L))
  }
  n_r <- length(spare_tot)
  ok <- rep(FALSE, n_r)
  d_py_act <- ctx$d_py[d_act]
  d_lu_act <- ctx$d_lu[d_act]
  for (lu in seq_len(ctx$n_lu)) {
    pys <- unique(d_py_act[d_lu_act == lu])
    if (length(pys) > 0L) {
      ok <- ok | (ctx$has_slot[, lu] & (ctx$r_py %in% pys))
    }
  }
  which(has_spare & ok)
}

# Sum numeric `vals` by integer group indices `grp` in single-threaded C via
# rowsum(), avoiding OpenMP thread-spin overhead on small ring tables.
.plu_sum_by_int <- function(vals, grp) {
  mat <- rowsum(vals, group = grp, reorder = FALSE)
  list(
    idx = as.integer(rownames(mat)),
    sum = as.numeric(mat[, 1L])
  )
}

# One ring against ONE capacity pool (non-forested or forested), matching
# donors and receivers at exact Chebyshev distance `ring` on the 0.5-degree
# grid, then running the two-pass proportional offer/take allocation.
.plu_allocate_pool_idx <- function(d_act, r_act, left_ha, pool_vec, ring, ctx) {
  u_r <- r_act[pool_vec[r_act] > 1e-9]
  if (length(u_r) == 0L) {
    return(list(moved = NULL, left_ha = left_ha, pool_vec = pool_vec))
  }
  r_pys <- unique(ctx$r_py[u_r])
  u_d <- d_act[ctx$d_py[d_act] %in% r_pys]
  if (length(u_d) == 0L) {
    return(list(moved = NULL, left_ha = left_ha, pool_vec = pool_vec))
  }
  d_pys <- unique(ctx$d_py[u_d])
  u_r <- u_r[ctx$r_py[u_r] %in% d_pys]

  pairs <- .plu_ring_pairs_idx(u_d, u_r, ring, ctx)
  if (length(pairs$r_idx) == 0L) {
    return(list(moved = NULL, left_ha = left_ha, pool_vec = pool_vec))
  }

  p_d <- pairs$d_idx
  p_r <- pairs$r_idx
  p_left <- left_ha[p_d]
  p_cap <- pool_vec[p_r]

  dem <- .plu_sum_by_int(p_left, p_r)
  dem_vec <- dem$sum[match(p_r, dem$idx)]
  offer <- pmin(p_left, p_cap * p_left / dem_vec)

  off <- .plu_sum_by_int(offer, p_d)
  off_vec <- off$sum[match(p_d, off$idx)]
  take <- ifelse(off_vec > p_left, offer * p_left / off_vec, offer)

  keep <- take > 1e-12
  if (!any(keep)) {
    return(list(moved = NULL, left_ha = left_ha, pool_vec = pool_vec))
  }
  k_d <- p_d[keep]
  k_r <- p_r[keep]
  k_take <- take[keep]
  k_lu <- ctx$d_lu[k_d]

  taken_d <- .plu_sum_by_int(k_take, k_d)
  left_ha[taken_d$idx] <- pmax(left_ha[taken_d$idx] - taken_d$sum, 0)

  used_r <- .plu_sum_by_int(k_take, k_r)
  pool_vec[used_r$idx] <- pmax(pool_vec[used_r$idx] - used_r$sum, 0)

  rlu_key <- (k_r - 1L) * ctx$n_lu + k_lu
  m_agg <- .plu_sum_by_int(k_take, rlu_key)
  m_r <- ((m_agg$idx - 1L) %/% ctx$n_lu) + 1L
  m_lu <- ((m_agg$idx - 1L) %% ctx$n_lu) + 1L
  moved <- list(
    r_idx = m_r,
    lu_id = m_lu,
    received_ha = m_agg$sum,
    ring = rep.int(as.integer(ring), length(m_r))
  )
  list(moved = moved, left_ha = left_ha, pool_vec = pool_vec)
}

# Exact same-polity-year Chebyshev distance `ring` pairs on the 0.5-degree
# grid, filtered to receivers carrying the donor's land-use slot.
.plu_ring_pairs_idx <- function(u_d, u_r, ring, ctx) {
  n_off <- 8L * ring
  n_probe <- as.numeric(length(u_d)) * n_off
  d_py_u <- ctx$d_py[u_d]
  r_py_u <- ctx$r_py[u_r]
  d_tab <- tabulate(d_py_u)
  r_tab <- tabulate(r_py_u, nbins = max(length(d_tab), max(r_py_u)))
  n_cart <- sum(as.numeric(d_tab) * as.numeric(r_tab[seq_along(d_tab)]))

  if (n_probe <= n_cart) {
    span <- seq.int(-ring, ring)
    inner <- seq.int(-(ring - 1L), ring - 1L)
    off_lon <- c(
      span,
      span,
      rep.int(-ring, length(inner)),
      rep.int(ring, length(inner))
    ) *
      0.5
    off_lat <- c(
      rep.int(-ring, length(span)),
      rep.int(ring, length(span)),
      inner,
      inner
    ) *
      0.5
    nd <- length(u_d)
    p_py <- rep(d_py_u, each = n_off)
    p_lon <- rep(ctx$d_lon[u_d], each = n_off) + rep.int(off_lon, nd)
    p_lat <- rep(ctx$d_lat[u_d], each = n_off) + rep.int(off_lat, nd)
    p_d_all <- rep(u_d, each = n_off)
    if (ctx$r_key_unique) {
      usable_mask <- rep(FALSE, ctx$n_r)
      usable_mask[u_r] <- TRUE
      probe_key <- paste(p_py, p_lon, p_lat, sep = "|")
      hit_r <- match(probe_key, ctx$r_key)
      ok <- which(!is.na(hit_r))
      if (length(ok) == 0L) {
        return(list(r_idx = integer(0L), d_idx = integer(0L)))
      }
      r_cand <- hit_r[ok]
      d_cand <- p_d_all[ok]
      keep <- usable_mask[r_cand] &
        ctx$has_slot[cbind(r_cand, ctx$d_lu[d_cand])]
      return(list(r_idx = r_cand[keep], d_idx = d_cand[keep]))
    }
    rec_dt <- data.table::data.table(
      py = r_py_u,
      lon = ctx$r_lon[u_r],
      lat = ctx$r_lat[u_r],
      r_idx = u_r
    )
    probe_dt <- data.table::data.table(
      py = p_py,
      lon = p_lon,
      lat = p_lat,
      d_idx = p_d_all
    )
    m <- rec_dt[
      probe_dt,
      on = c("py", "lon", "lat"),
      nomatch = 0L,
      allow.cartesian = TRUE
    ]
  } else {
    rec_dt <- data.table::data.table(
      py = r_py_u,
      r_lon = ctx$r_lon[u_r],
      r_lat = ctx$r_lat[u_r],
      r_idx = u_r
    )
    don_dt <- data.table::data.table(
      py = d_py_u,
      d_lon = ctx$d_lon[u_d],
      d_lat = ctx$d_lat[u_d],
      d_idx = u_d
    )
    cand <- rec_dt[don_dt, on = "py", nomatch = 0L, allow.cartesian = TRUE]
    dlon <- round((cand$r_lon - cand$d_lon) * 2)
    dlat <- round((cand$r_lat - cand$d_lat) * 2)
    hit <- pmax(abs(dlon), abs(dlat)) == ring &
      cand$r_lon == cand$d_lon + dlon * 0.5 &
      cand$r_lat == cand$d_lat + dlat * 0.5
    m <- cand[hit, c("r_idx", "d_idx"), with = FALSE]
  }
  if (nrow(m) == 0L) {
    return(list(r_idx = integer(0L), d_idx = integer(0L)))
  }
  ok_slot <- ctx$has_slot[cbind(m$r_idx, ctx$d_lu[m$d_idx])]
  list(r_idx = m$r_idx[ok_slot], d_idx = m$d_idx[ok_slot])
}

# The documented contract: spillover that cannot place a hectare says so rather
# than quietly behaving like `cap`.
.plu_warn_unplaced_spill <- function(unplaced, ring) {
  if (nrow(unplaced) == 0L) {
    return(invisible(NULL))
  }
  cli::cli_warn(c(
    "Spillover could not place {.val {sum(unplaced$unplaceable_statistical_ha)}}
     ha across {nrow(unplaced)} polycell-class{?es}.",
    i = "The search reached ring {ring}.",
    i = "It stays in {.field unplaceable_statistical_ha}; it is not capped."
  ))
  invisible(unplaced)
}

# An unconditional ceiling on the search. It has to be unconditional: a ring
# that keeps placing vanishing amounts would otherwise never satisfy a
# "moved nothing" exit and the loop would not terminate. 200 rings is 100
# degrees, far beyond the widest country and an order of magnitude past the
# 22 the 2020 build actually needed, so it binds only on a pathological input --
# and when it binds the remainder is reported rather than absorbed.
.plu_max_ring <- function() 200L

.plu_empty_received <- function() {
  tibble::tibble(
    polycell_id = character(0),
    year = integer(0),
    land_use = character(0),
    received_ha = numeric(0),
    ring = integer(0)
  )
}

.plu_empty_unplaced <- function() {
  tibble::tibble(
    polycell_id = character(0),
    year = integer(0),
    land_use = character(0),
    unplaceable_statistical_ha = numeric(0)
  )
}

.plu_apply_donor_excess <- function(allocated, donors) {
  if (nrow(donors) == 0L) {
    return(allocated)
  }
  alloc_key <- data.table::data.table(
    polycell_id = allocated$polycell_id,
    year = allocated$year,
    land_use = allocated$land_use,
    row_id = seq_len(nrow(allocated))
  )
  don_dt <- data.table::data.table(
    polycell_id = donors$polycell_id,
    year = donors$year,
    land_use = donors$land_use,
    donated_ha = donors$donated_ha
  )
  hit <- don_dt[
    alloc_key,
    on = c("polycell_id", "year", "land_use"),
    nomatch = 0L
  ]
  area_ha <- allocated$area_ha
  if (nrow(hit) > 0L) {
    area_ha[hit$row_id] <- area_ha[hit$row_id] - hit$donated_ha
  }
  cols <- as.list(allocated)
  cols$area_ha <- area_ha
  whep_carry_access(tibble::new_tibble(cols, nrow = nrow(allocated)), allocated)
}

.plu_apply_received <- function(allocated, received) {
  n <- nrow(allocated)
  cols <- as.list(allocated)
  if (nrow(received) == 0L) {
    cols$spillover_max_ring <- rep(NA_integer_, n)
    return(whep_carry_access(tibble::new_tibble(cols, nrow = n), allocated))
  }
  rec_dt <- data.table::data.table(
    polycell_id = received$polycell_id,
    year = received$year,
    land_use = received$land_use,
    received_ha = received$received_ha,
    ring = received$ring
  )
  rec_sum <- rec_dt[,
    lapply(.SD, sum),
    by = c("polycell_id", "year", "land_use"),
    .SDcols = "received_ha"
  ]
  rec_max <- rec_dt[,
    lapply(.SD, max),
    by = c("polycell_id", "year", "land_use"),
    .SDcols = "ring"
  ]
  data.table::setnames(rec_max, "ring", "spillover_max_ring")
  rec_agg <- rec_max[rec_sum, on = c("polycell_id", "year", "land_use")]
  alloc_key <- data.table::data.table(
    polycell_id = allocated$polycell_id,
    year = allocated$year,
    land_use = allocated$land_use,
    row_id = seq_len(n)
  )
  hit <- rec_agg[
    alloc_key,
    on = c("polycell_id", "year", "land_use"),
    nomatch = 0L
  ]
  area_ha <- allocated$area_ha
  max_ring <- rep(NA_integer_, n)
  if (nrow(hit) > 0L) {
    area_ha[hit$row_id] <- area_ha[hit$row_id] + hit$received_ha
    max_ring[hit$row_id] <- hit$spillover_max_ring
  }
  cols$area_ha <- area_ha
  cols$spillover_max_ring <- max_ring
  whep_carry_access(tibble::new_tibble(cols, nrow = n), allocated)
}

.plu_apply_unplaced <- function(allocated, unplaced) {
  n <- nrow(allocated)
  unp <- rep(0, n)
  if (nrow(unplaced) > 0L) {
    alloc_key <- data.table::data.table(
      polycell_id = allocated$polycell_id,
      year = allocated$year,
      land_use = allocated$land_use,
      row_id = seq_len(n)
    )
    unp_dt <- data.table::data.table(
      polycell_id = unplaced$polycell_id,
      year = unplaced$year,
      land_use = unplaced$land_use,
      unp_ha = unplaced$unplaceable_statistical_ha
    )
    hit <- unp_dt[
      alloc_key,
      on = c("polycell_id", "year", "land_use"),
      nomatch = 0L
    ]
    if (nrow(hit) > 0L) {
      unp[hit$row_id] <- hit$unp_ha
    }
  }
  cols <- as.list(allocated)
  cols$unplaceable_statistical_ha <- unp
  whep_carry_access(tibble::new_tibble(cols, nrow = n), allocated)
}

.plu_dt_to_tibble <- function(dt) {
  lst <- as.list(dt)
  attr(lst, ".internal.selfref") <- NULL
  tibble::new_tibble(lst, nrow = nrow(dt))
}

# ---- Private helpers: shared -------------------------------------------------

# The reporting tail resolved on the support, keyed natively on polity_code.
.plu_polity_cols <- function() {
  c(
    "reporting_polity_code",
    "reporting_polity_name",
    "reporting_polity_has_geometry"
  )
}

# One FAOSTAT Land Use item, in hectares. Returns NULL when the input is not
# reachable, so the temporary-meadow split degrades to "not applied".
#
# That degradation is NOT visible in the output: the meadow rows inherit the
# cropland row's `level_source`, so a build with the split and a build without
# it carry the same labels. A pin that IS reachable but whose item or element
# code has moved is therefore refused here (whep#1034). Unguarded, the filter
# below matches no rows, `.plu_temporary_meadows()` reads the empty result as
# "no meadows", and every hectare of FAO item 6633 is spread over the cropland
# pattern instead of the grassland one -- while the classes still tile every
# polycell exactly, because the partition holds whichever pattern the land is
# put on. This pin has already changed shape once (whep#1178).
.plu_read_landuse_item <- function(item_code, years) {
  raw <- tryCatch(
    .read_input("faostat-landuse", years = NULL),
    error = function(e) NULL
  )
  if (is.null(raw)) {
    return(NULL)
  }
  out <- tibble::as_tibble(raw)
  names(out) <- names(out) |>
    stringr::str_to_lower() |>
    stringr::str_replace_all("[^a-z0-9]+", "_") |>
    stringr::str_remove("_$")
  .plu_check_landuse_labels(out, item_code)
  out |>
    dplyr::filter(
      .data$item_code == !!item_code,
      .data$element_code == 5110L
    ) |>
    dplyr::transmute(
      area_code = as.integer(.data$area_code),
      year = as.integer(.data$year),
      meadow_ha = as.numeric(.data$value) * 1000
    ) |>
    .plu_filter_years(years) |>
    .ensure_polity_key() |>
    dplyr::filter(!is.na(.data$polity_code)) |>
    dplyr::select("polity_code", "year", "meadow_ha")
}

.plu_normalize_polity <- function(df, required_cols, arg) {
  .plu_check_cols(df, required_cols, arg)
  .ensure_polity_key(df) |>
    dplyr::filter(!is.na(.data$polity_code))
}

.plu_check_landuse_labels <- function(landuse, item_code) {
  remedy <- c(
    i = "Check the {.val faostat-landuse} pin: the code was renamed, or the
         version frozen in {.file inst/extdata/whep_inputs.csv} is a different
         FAOSTAT domain."
  )
  check_labels_supplied(landuse, "item_code", item_code, details = remedy)
  check_labels_supplied(landuse, "element_code", 5110L, details = remedy)
}

.plu_filter_years <- function(x, years) {
  if (is.null(years)) {
    return(x)
  }
  dplyr::filter(x, .data$year %in% as.integer(years))
}

.plu_check_cols <- function(x, required, arg) {
  missing <- required[!purrr::map_lgl(required, \(nm) rlang::has_name(x, nm))]
  if (length(missing) == 0L) {
    return(invisible(NULL))
  }
  cli::cli_abort(
    "{.arg {arg}} is missing column{?s}: {.field {missing}}."
  )
}
