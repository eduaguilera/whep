# -- The carbon path's spatial support ----------------------------------------
#
# One support for the whole carbon path (S-A5): `read_luh2_landuse()`,
# `build_carbon_balance()`, `build_grass_natural_carbon_inputs()`,
# `build_soil_carbon_inputs()` and `build_carbon_inputs()` all resolve their
# cell-to-polity table through here, so the path cannot be half-migrated with
# one reader left on the centroid grid -- the failure `.cb_join_modifier()` and
# `.cb_drop_uncovered_climate()` would report as an ordinary climate gap.
#
# `cell_area_frac` is the polycell's share of the cell's LAND, never
# `land_area_ha / cell_area_ha`: everything this fraction splits (LUH2 class
# areas, crop-pattern hectares) is already land-only, so dividing by the whole
# cell would subtract the water a second time -- invisibly, because a share's
# denominator still makes the polity totals add up (AM-5 risk 3). The assertion
# that the shares sum to 1 per cell is what makes that structural.

# The reference year the static cell-to-polity assignment is read at. The carbon
# path has always used a present-day snapshot -- LUH2 carries no territorial
# history and `read_luh2_landuse()` documents a pre-modern year as "the
# present-day cell's area read at that year". Migrating the EXTENT (DA-26) does
# not migrate the ATTRIBUTION (DA-28, issue #549), so the snapshot is kept and
# made explicit instead of being implicit in an undated pin.
.carbon_support_year <- function() 2015L

# Resolve the polycell support to the carbon path's grain: one row per cell and
# `polity_code` (native) or legacy `area_code` (under `geographic_key =
# "reporting_area"`), carrying the cell's own area, the polycell's land, and
# the polycell's share of the cell's land.
.carbon_cell_support <- function(
  support = NULL,
  year = .carbon_support_year(),
  geographic_key = NULL,
  active_polities = NULL,
  overlap_polities = NULL
) {
  active_polities <- .check_active_polities(active_polities)
  overlap_polities <- .check_active_polities(
    overlap_polities,
    arg = "overlap_polities"
  )
  if (is.null(geographic_key)) {
    geographic_key <- if (
      !is.null(active_polities) ||
        !is.null(overlap_polities) ||
        (!is.null(support) &&
          .carbon_support_geo_key(support) %in%
            c("polity_code", "reporting_polity_code"))
    ) {
      "polity"
    } else {
      "reporting_area"
    }
  } else {
    geographic_key <- rlang::arg_match0(
      geographic_key,
      c("reporting_area", "polity"),
      arg_nm = "geographic_key"
    )
  }
  raw <- support %||%
    if (!is.null(overlap_polities)) {
      read_polycell_support(role = "all")
    } else {
      read_polycell_support()
    }
  if (geographic_key == "polity") {
    return(
      raw |>
        .carbon_support_at_year(year) |>
        .carbon_support_ensure_polity(year) |>
        .carbon_resolve_overlap(year, overlap_polities) |>
        .carbon_support_to_polity(year, active_polities = active_polities)
    )
  }
  raw |>
    .carbon_support_at_year(year) |>
    .filter_active_support(active_polities, year = year) |>
    .carbon_key_recorded(year) |>
    .carbon_support_to_area_code()
}

# Admit requested `support_role == "overlap"` footprints at `year` and drop
# their gross partition containers while keeping unrelated partition polities.
.carbon_resolve_overlap <- function(support, year, overlap_polities = NULL) {
  if (!rlang::has_name(support, "support_role")) {
    return(support)
  }
  .cpy_resolve_overlap_rows(
    support,
    map = NULL,
    year = as.integer(year),
    reporting = overlap_polities,
    mode = "polity"
  )
}

# Active territorial key column for a carbon cell support: prefers native
# `polity_code` / `reporting_polity_code` whenever legacy numeric keys are
# absent.
.carbon_support_geo_key <- function(support) {
  if (!rlang::has_name(support, "area_code")) {
    if (rlang::has_name(support, "polity_code")) {
      return("polity_code")
    }
    if (rlang::has_name(support, "reporting_polity_code")) {
      return("reporting_polity_code")
    }
  }
  "area_code"
}

# Boundary-1 polity normaliser for `.carbon_cell_support(geographic_key =
# "polity")`: trusts existing `polity_code`, promotes `reporting_polity_code`,
# or resolves legacy numeric keys once via `.ensure_polity_key()`, then drops
# legacy numeric columns before internal land-share computations.
.carbon_support_ensure_polity <- function(support, year) {
  out <- if (rlang::has_name(support, "polity_code")) {
    support
  } else if (rlang::has_name(support, "reporting_polity_code")) {
    .ensure_polity_key(support)
  } else if (rlang::has_name(support, "area_code")) {
    with_year <- if (rlang::has_name(support, "year")) {
      support
    } else {
      dplyr::mutate(support, year = as.integer(.env$year))
    }
    .ensure_polity_key(with_year)
  } else {
    support
  }
  dplyr::select(out, -dplyr::any_of("area_code"))
}

# Polity-native single-year carbon support: keeps `polity_code` directly
# without folding through numeric buckets.
.carbon_support_to_polity <- function(support, year, active_polities = NULL) {
  .check_columns(
    support,
    c("lon", "lat", "polity_code", "cell_area_ha", "land_area_ha"),
    "country_grid"
  )
  .carbon_check_polity_key(support, "country_grid")
  land <- support$land_area_ha
  if (!is.numeric(land) || anyNA(land) || any(!is.finite(land) | land < 0)) {
    cli::cli_abort(
      "{.field country_grid$land_area_ha} must be finite and non-negative.",
      class = "whep_polity_grid_area"
    )
  }
  support <- .filter_active_support(support, active_polities, year = year)
  cell_land <- support |>
    dplyr::summarise(
      cell_land_ha = sum(.data$land_area_ha),
      .by = c("lon", "lat")
    )
  .carbon_attach_land_share(
    support,
    cell_land,
    key_col = "polity_code",
    year = year
  )
}

# Key a polity the reporting vocabulary cannot express on the code the
# recorded mapping (`inst/extdata/polity_cell_support_map.csv`) gives it at
# `year`, as `.level0_key_recorded()` does for the year-aware grid. Without
# this the carbon snapshot dropped Kosovo, the Canary Islands, Ceuta and
# Melilla, Guam, Bonaire and Sint Maarten -- 48 polycells, 1.913 Mha of land
# at 2015 on the `20260907T111653Z-e654d` support -- while the statistics of
# Serbia and Spain already cover the first four (whep#1008).
#
# Only a row with NO code takes one, and `.carbon_rekey_area_code()` runs
# after this and overrides wherever the crosswalk resolves the polity, so the
# map fills the crosswalk's silence and never answers it a second way.
.carbon_key_recorded <- function(
  support,
  year,
  map = .cell_polity_support_map()
) {
  if (!rlang::has_name(support, "polity_code")) {
    return(support)
  }
  unkeyed <- is.na(support$area_code)
  if (!any(unkeyed)) {
    return(support)
  }
  code <- .cpy_recorded_code(
    support$polity_code[unkeyed],
    year,
    year + 1L,
    map
  )
  support$area_code[unkeyed] <- dplyr::coalesce(
    code,
    as.integer(support$area_code[unkeyed])
  )
  support
}

# Take the interval covering `year`, using the package's own predicate so the
# exclusive-at-a-succession / inclusive-at-the-open-end rule (DA-24) is stated
# once. A support already expanded to one row per polycell-year is filtered on
# its `year` column by the same helper.
.carbon_support_at_year <- function(support, year) {
  .check_columns(
    support,
    c("lon", "lat", .carbon_support_geo_key(support)),
    "country_grid"
  )
  if (!.country_grid_is_dynamic(support)) {
    return(support)
  }
  out <- .filter_country_grid_year(support, year)
  if (nrow(out) == 0L) {
    cli::cli_abort(c(
      "No polycell support rows are valid at {year}.",
      i = "The carbon path reads the support at a single reference year."
    ))
  }
  out
}

# Legacy reporting-area boundary adapter (DA-23): collapses `polity_code` to
# reporting `area_code` for legacy callers that have not migrated to native
# `polity_code` yet. Rows with no reporting code are dropped with their land
# reported, and polycells sharing one code inside one cell are summed with the
# fold reported. `.carbon_rekey_area_code()` recovers each polity's reporting
# code from `polity_code` so frozen pre-#907 pins do not stay on retired 206 /
# 999 buckets.
.carbon_support_to_area_code <- function(support) {
  .check_columns(
    support,
    c("lon", "lat", "area_code", "cell_area_ha", "land_area_ha"),
    "country_grid"
  )
  support <- .carbon_rekey_area_code(support) |>
    .carbon_discount_duplicates(by = c("lon", "lat"))
  # The share denominator is the cell's WHOLE measured land, taken before any
  # row is dropped. Taking it after would renormalise the survivors over a
  # smaller cell, handing an unkeyable polity's hectares to its neighbour --
  # the absorption S-A11 exists to forbid, and invisible because the shares
  # would still sum to 1. The one exception is land the cell's own area
  # proves is counted twice, which `.carbon_discount_duplicates()` has already
  # taken out (whep#1318).
  cell_land <- support |>
    dplyr::summarise(
      cell_land_ha = sum(.data$land_area_ha, na.rm = TRUE),
      .by = c("lon", "lat")
    )
  support |>
    .carbon_drop_unkeyed() |>
    .carbon_fold_area_code() |>
    .carbon_attach_land_share(cell_land, key_col = "area_code")
}

# Re-resolve `area_code` from `polity_code` so the support is keyed on the
# REPORTING vocabulary its consumers use, not on the matrix bucket the pinned
# column carries. This is a relabelling and an un-folding: no row is added or
# dropped and no hectare moves, so `sum(land_area_ha)` is invariant.
#
# A support the caller built itself may not carry `polity_code` at all, and a
# polity the crosswalk does not know resolves to NA; in both cases the incoming
# code is left alone rather than being replaced by a guess. `.pcs_area_code()`
# writes the same codes at the producer, so this is a no-op on a support
# regenerated after whep#907 and the correction for every pin published before
# it.
.carbon_rekey_area_code <- function(support) {
  if (!rlang::has_name(support, "polity_code")) {
    return(support)
  }
  support$area_code <- as.integer(support$area_code)
  resolved <- .polity_reporting_area_code(support$polity_code)
  moved <- !is.na(resolved) &
    !is.na(support$area_code) &
    support$area_code != resolved
  support$area_code[!is.na(resolved)] <- resolved[!is.na(resolved)]
  if (any(moved)) {
    .carbon_inform_rekey(support[moved, , drop = FALSE], resolved[moved])
  }
  support
}

.carbon_inform_rekey <- function(moved, codes) {
  land <- round(sum(moved$land_area_ha, na.rm = TRUE) / 1e6, 2)
  n_codes <- dplyr::n_distinct(codes)
  cli::cli_inform(c(
    i = "Re-keyed {nrow(moved)} polycell{?s} ({land} Mha of land) from a matrix
         bucket onto {cli::qty(n_codes)}{n_codes} reporting
         {.field area_code}{?s}.",
    i = "The support is read by {.field area_code}-keyed callers; the bucket
         space folds Sudan with South Sudan and 43 territories into Rest of
         World (whep#907)."
  ))
}

# Take out of an unkeyed claim the land its cell proves is counted twice
# (whep#1318).
#
# The support is documented as a partition, but some cells carry a polity on
# top of the ones that partition them: a federation over its colonies (French
# West Africa), a country over its own halves (Germany over the East and West
# German polities). Where that layer has no key it is dropped below, and its
# land left in the share denominator halved every member's share -- on the
# `20260907T111653Z-e654d` support, 1,296 Mha of unkeyed land lies in such
# cells at 1950. This removes the layer only as far as the cell's own area
# proves, the bound the nitrogen path's year-aware support applies too
# (`.cpy_mark_removed()`, whep#1405). A cell cannot hold more territory than it
# has, so what it claims beyond `cell_area_ha` is counted twice, and no more
# of the unkeyed claim than that leaves. Removing the whole claim would hand
# the rest of it to the neighbours, the absorption the denominator is taken
# before the drop to prevent: at 2015 the one such cell is Kosovo's at
# (20.25, 42.75), 117 kha claimed against an excess of 90 ha.
#
# The proof is one-sided -- a coastal cell can hide a second count under its
# own area -- so a layer that copies a claim leaves whole
# (`.carbon_duplicate_frac()`). Keyed claims are never touched: two
# claimants that both report keep their halves.
# The overlap is measured on `polity_area_ha`, the territory the cell's area
# bounds; a support without it cannot be measured, and the read says so.
#
# `by` is the cell, or the cell-epoch on the year-aware fold, whose intervals
# inside one cell coincide or are disjoint (`.level0_check_epochs()`).
.carbon_discount_duplicates <- function(support, by) {
  key_col <- .carbon_support_geo_key(support)
  removable <- is.na(support[[key_col]])
  if (!any(removable)) {
    return(support)
  }
  if (!rlang::has_name(support, "polity_area_ha")) {
    cli::cli_inform(c(
      i = "The support carries no {.field polity_area_ha}, so an unkeyed
           claim counted twice in its cell cannot be measured.",
      i = "Every claim with no {.field {key_col}} stays in its cell's share
           denominator."
    ))
    return(support)
  }
  dup_frac <- .carbon_discount_fracs(support, by, removable)
  hit_idx <- which(dup_frac > 0)
  if (length(hit_idx) == 0L) {
    return(support)
  }
  hit <- support[hit_idx, , drop = FALSE]
  hit$duplicate_frac <- dup_frac[hit_idx]
  .carbon_inform_duplicates(hit, key_col = key_col)
  # A claim counted twice in full holds no land of its own: it leaves the
  # table here rather than entering a fold or the unkeyed report at zero.
  keep <- dup_frac < 1
  out <- support[keep, , drop = FALSE]
  adj <- dup_frac[keep]
  nz <- which(adj > 0)
  if (length(nz) > 0L) {
    out$land_area_ha[nz] <- out$land_area_ha[nz] * (1 - adj[nz])
  }
  tibble::as_tibble(out)
}

.carbon_discount_fracs <- function(support, by, removable) {
  tol <- .cpy_overlap_tolerance()
  dup_frac <- numeric(nrow(support))
  cand_idx <- which(vctrs::vec_in(
    support[by],
    support[which(removable), by, drop = FALSE]
  ))
  if (length(cand_idx) == 0L) {
    return(dup_frac)
  }

  cand <- data.table::as.data.table(
    support[cand_idx, c(by, "polity_area_ha", "cell_area_ha"), drop = FALSE]
  )
  rem_cand <- removable[cand_idx]
  data.table::set(cand, j = ".row_id", value = cand_idx)
  data.table::set(cand, j = ".rem", value = rem_cand)
  data.table::set(
    cand,
    j = ".p_rem",
    value = data.table::fifelse(rem_cand, cand$polity_area_ha, 0)
  )
  data.table::set(
    cand,
    j = ".p_kept",
    value = data.table::fifelse(rem_cand, 0, cand$polity_area_ha)
  )
  data.table::set(cand, j = ".n_kept", value = as.integer(!rem_cand))

  grp <- cand[,
    lapply(.SD, sum),
    by = by,
    .SDcols = c("polity_area_ha", ".p_rem", ".p_kept", ".n_kept")
  ]
  first_cell <- cand[,
    list(cell_area_ha = data.table::first(cell_area_ha)),
    by = by
  ]
  grp <- first_cell[grp, on = by]

  over <- !is.na(grp$polity_area_ha) &
    !is.na(grp$cell_area_ha) &
    grp$polity_area_ha > grp$cell_area_ha * (1 + tol) &
    !is.na(grp$.p_rem) &
    grp$.p_rem > 0
  active <- grp[over]
  if (nrow(active) == 0L) {
    return(dup_frac)
  }

  min_kept_gap <- .carbon_min_kept_gap(cand, active, by)
  sum_gap <- abs(active$.p_kept - active$.p_rem) / active$.p_rem
  copies <- active$.n_kept > 0L & pmin(min_kept_gap, sum_gap) <= tol
  frac_val <- data.table::fifelse(
    copies,
    1,
    pmin(1, (active$polity_area_ha - active$cell_area_ha) / active$.p_rem)
  )
  data.table::set(active, j = ".frac_val", value = frac_val)

  act_rem <- cand[which(cand$.rem), c(by, ".row_id"), with = FALSE][
    active[, c(by, ".frac_val"), with = FALSE],
    on = by,
    nomatch = 0L
  ]
  dup_frac[act_rem$.row_id] <- act_rem$.frac_val
  dup_frac
}

.carbon_min_kept_gap <- function(cand, active, by) {
  kept <- cand[which(!cand$.rem), c(by, "polity_area_ha"), with = FALSE][
    active[, c(by, ".p_rem"), with = FALSE],
    on = by,
    nomatch = 0L
  ]
  if (nrow(kept) == 0L) {
    return(rep(Inf, nrow(active)))
  }
  data.table::set(
    kept,
    j = ".gap",
    value = abs(kept$polity_area_ha - kept$.p_rem) / kept$.p_rem
  )
  min_dt <- kept[, lapply(.SD, min), by = by, .SDcols = ".gap"]
  matched <- min_dt[active[, by, with = FALSE], on = by]
  out <- matched$.gap
  out[is.na(out)] <- Inf
  out
}

# One cell's rows: the share of each removable claim that is counted twice,
# the same share for every removable row of the cell, and 0 for the others.
# The level-0 fold and the carbon snapshot remove unkeyed claims; the
# nitrogen path's year-aware support (`.cpy_mark_removed()`) also removes
# claims with no national data or that duplicate their container.
#
# The excess bounds the share, but that proof is one-sided: in a coastal cell
# the sea is nobody's territory, so a layer copying a claim -- West Germany
# under Germany, 60 ha each in a cell of 100 -- proves only 20 ha twice. Such
# a layer leaves whole when its territory equals one kept claim's, or all
# kept claims' together, within `.cpy_overlap_tolerance()`: the same geometry
# clipped to the same coast. On the `20260907T111653Z-e654d` support at 1961,
# with every reporting code taken as reporting, 288 of the 368 cells the
# bound alone leaves partly claimed in the nitrogen path match to within
# 1e-6 (0.68 Mha of land: East and West Germany, the Baltic SSRs). Kosovo's
# 117 kha at 2015 against its neighbours' 110 kha differs by 6% and keeps its
# land (whep#1405).
.carbon_duplicate_frac <- function(polity_area_ha, cell_area_ha, removable) {
  claimed <- sum(polity_area_ha[removable])
  overlaps <- isTRUE(.cpy_cell_overlaps(polity_area_ha, cell_area_ha))
  if (!overlaps || !isTRUE(claimed > 0)) {
    return(rep(0, length(removable)))
  }
  if (.carbon_claim_copies(polity_area_ha, removable, claimed)) {
    return(as.numeric(removable))
  }
  excess <- sum(polity_area_ha) - dplyr::first(cell_area_ha)
  dplyr::if_else(removable, min(1, excess / claimed), 0)
}

# Does the removable claim equal one kept claim, or all of them together?
.carbon_claim_copies <- function(polity_area_ha, removable, claimed) {
  kept <- polity_area_ha[!removable]
  if (length(kept) == 0L) {
    return(FALSE)
  }
  gap <- abs(c(kept, sum(kept)) - claimed) / claimed
  min(gap) <= .cpy_overlap_tolerance()
}

.carbon_inform_duplicates <- function(rows, key_col = "polity_code") {
  hit <- dplyr::filter(rows, .data$duplicate_frac > 0)
  if (nrow(hit) == 0L) {
    return(invisible(NULL))
  }
  land <- signif(sum(hit$land_area_ha * hit$duplicate_frac) / 1e6, 4)
  n_hit <- nrow(hit)
  epochs <- rlang::has_name(hit, "start_year") &&
    dplyr::n_distinct(hit$start_year) > 1L
  cli::cli_inform(c(
    i = "{cli::qty(n_hit)}{n_hit} polycell{?s} with no {.field {key_col}}
         {?lies/lie} under other claims in cells holding more territory than
         their area.",
    i = "{land} Mha of their land{if (epochs) ', summed over epochs,' else ''}
         is counted twice and leaves the share denominator; the rest stays in
         it, attributed to nobody."
  ))
}

# Rows the active vocabulary cannot express: missing territorial key, or no
# measured land. The guard stays because this function takes a support from
# the caller and an NA land area silently deletes one polity's claim while
# the rest of the cell still looks like a complete partition.
.carbon_drop_unkeyed <- function(support) {
  key_col <- .carbon_support_geo_key(support)
  keep <- !is.na(support[[key_col]]) & !is.na(support$land_area_ha)
  if (!all(keep)) {
    lost <- support[!keep, , drop = FALSE]
    .carbon_warn_unkeyed(lost, key_col = key_col)
  }
  support[keep, , drop = FALSE]
}

.carbon_warn_unkeyed <- function(lost, key_col = "polity_code") {
  land <- sum(lost$land_area_ha, na.rm = TRUE)
  codes <- if (rlang::has_name(lost, "polity_code")) {
    lost |>
      dplyr::summarise(
        land = sum(.data$land_area_ha, na.rm = TRUE),
        .by = "polity_code"
      ) |>
      dplyr::slice_max(.data$land, n = 3L) |>
      dplyr::pull("polity_code")
  } else {
    character()
  }
  cli::cli_warn(c(
    "!" = "{nrow(lost)} polycell{?s} ({round(land / 1e6, 2)} Mha of land) carry
           no {.field {key_col}} and are outside the carbon ledger.",
    i = "Largest: {.val {codes}}. The reporting vocabulary has no bucket for
         them; they are dropped here rather than folded into one.",
    .carbon_unkeyed_by_year(lost)
  ))
}

# The summed figure above adds epochs that overlap in time, so it can exceed
# the Earth's land. Where the support carries epochs, report the land dropped
# at each epoch's start year instead: that is what a single year loses.
.carbon_unkeyed_by_year <- function(lost) {
  if (!all(rlang::has_name(lost, c("start_year", "end_year")))) {
    return(character())
  }
  years <- sort(unique(lost$start_year[!is.na(lost$start_year)]))
  per_year <- vapply(
    years,
    function(y) {
      covered <- lost$start_year <= y & lost$end_year >= y
      sum(lost$land_area_ha[covered], na.rm = TRUE) / 1e6
    },
    numeric(1)
  )
  if (length(years) == 0L) {
    return(character())
  }
  worst <- which.max(per_year)
  c(
    i = paste0(
      "Per year, the dropped land ranges ",
      round(min(per_year), 2),
      " to ",
      round(max(per_year), 2),
      " Mha across ",
      length(years),
      " epoch start year(s) (",
      min(years),
      "-",
      max(years),
      "); the largest is ",
      years[worst],
      " (",
      round(per_year[worst], 2),
      " Mha)."
    ),
    i = paste(
      "Rows of these polities are missing from the year-aware grid for those",
      "years, not only once."
    )
  )
}

# Sum the land of polycells sharing an `area_code` in one cell (DA-23's fold),
# reporting it. `cell_area_ha` is a property of the cell, so it is taken once.
.carbon_fold_area_code <- function(support) {
  folded <- support |>
    dplyr::summarise(
      cell_area_ha = dplyr::first(.data$cell_area_ha),
      land_area_ha = sum(.data$land_area_ha),
      n_polities = dplyr::n(),
      .by = c("lon", "lat", "area_code")
    )
  .carbon_warn_fold(folded, support)
  dplyr::select(folded, -"n_polities")
}

.carbon_warn_fold <- function(folded, support) {
  hit <- dplyr::filter(folded, .data$n_polities > 1L)
  if (nrow(hit) == 0L) {
    return(invisible(NULL))
  }
  codes <- if (rlang::has_name(support, "polity_code")) {
    support |>
      dplyr::semi_join(hit, by = c("lon", "lat", "area_code")) |>
      dplyr::pull("polity_code") |>
      unique() |>
      sort()
  } else {
    character()
  }
  cli::cli_warn(c(
    "!" = "{nrow(hit)} cell-{.field area_code} group{?s}
           ({round(sum(hit$land_area_ha) / 1e6, 2)} Mha of land) fold more than
           one {.field polity_code}.",
    i = "Folded: {.val {codes}}. Their land is summed, which is correct for a
         territorial EXTENT and would not be for a value."
  ))
}

# The polycell's share of the cell's land. A cell whose polycells hold no land
# at all has no share to take, so it is dropped rather than divided by zero.
.carbon_attach_land_share <- function(
  support,
  cell_land,
  key_col = "polity_code",
  year = NULL
) {
  out <- dplyr::left_join(support, cell_land, by = c("lon", "lat"))
  dry <- dplyr::filter(out, .data$cell_land_ha <= 0)
  if (nrow(dry) > 0L) {
    cli::cli_warn(
      "{dplyr::n_distinct(dry$lon, dry$lat)} cell{?s} hold no land and carry no
       carbon; dropped from the carbon support."
    )
  }
  out <- out |>
    dplyr::filter(.data$cell_land_ha > 0) |>
    dplyr::mutate(cell_area_frac = .data$land_area_ha / .data$cell_land_ha)
  if (!is.null(year)) {
    out <- dplyr::mutate(out, year = as.integer(.env$year))
  }
  cols <- c(
    "lon",
    "lat",
    key_col,
    if (!is.null(year)) "year",
    "cell_area_ha",
    "land_area_ha",
    "cell_area_frac"
  )
  dplyr::select(out, dplyr::all_of(cols))
}

# The single normaliser every carbon consumer runs its support through, whether
# it came from `.carbon_cell_support()` or straight from the caller. A support
# that is not already one row per cell and territorial key is REFUSED here:
# folding it silently would merge two territories' land under one label, and
# the fold belongs at the boundary that can report it.
.normalize_carbon_support <- function(support, arg = "country_grid") {
  geo_key <- .carbon_support_geo_key(support)
  if (geo_key == "reporting_polity_code") {
    support <- .ensure_polity_key(support)
    geo_key <- "polity_code"
  }
  .check_columns(support, c("lon", "lat", geo_key), arg)
  if (geo_key == "polity_code") {
    .carbon_check_polity_key(support, arg)
  } else {
    .carbon_check_support_key(support, arg)
  }
  .normalize_country_grid(support, arg = arg)
}

.carbon_check_polity_key <- function(support, arg = "country_grid") {
  code <- support$polity_code
  if (!is.character(code) || anyNA(code) || any(!nzchar(trimws(code)))) {
    cli::cli_abort(
      "{.arg {arg}} must carry nonmissing, nonempty character
       {.field polity_code} values.",
      class = "whep_polity_grid_identity"
    )
  }
  time_cols <- intersect(
    c(
      "year",
      "start_year",
      "end_year",
      "valid_from",
      "valid_to",
      "from_year",
      "to_year"
    ),
    names(support)
  )
  key_cols <- c("lon", "lat", "polity_code", time_cols)
  if (anyDuplicated(support[key_cols]) > 0L) {
    cli::cli_abort(
      "{.arg {arg}} must hold one row per cell and {.field polity_code}.",
      class = "whep_polity_grid_duplicate"
    )
  }
  invisible(NULL)
}

.carbon_check_support_key <- function(support, arg = "country_grid") {
  dup <- support |>
    dplyr::count(.data$lon, .data$lat, .data$area_code, name = "n_rows") |>
    dplyr::filter(.data$n_rows > 1L | is.na(.data$area_code))
  if (nrow(dup) == 0L) {
    return(invisible(NULL))
  }
  cli::cli_abort(c(
    "{.arg {arg}} must hold one row per cell and {.field area_code}.",
    x = "{nrow(dup)} cell-{.field area_code} group{?s} {?is/are} duplicated
         or {.val NA}.",
    i = "Convert {.field polity_code} to {.field area_code} before calling;
         the carbon path reports on {.field area_code} and will not fold two
         polities into one silently."
  ))
}

# Per-cell topsoil clay percent from HWSD: the map-unit share-weighted mean of
# the HWSD topsoil clay fraction (t_clay), aggregated to the 0.5-degree grid
# (cropped to `cell_polity`) via the shared HWSD aggregation helper. Reuses the
# HWSD attribute/raster path read_soil_hydraulic() uses so the clay driver is
# consistent with the hydraulic drivers.
#
# EXEMPT from the `polity_validity` year-check (whep#675), for the reason given
# in R/hwsd_soil.R: `cell_polity` is a spatial extent here, the output has no
# `year` and no `area_code`, so no row can name a polity that did not exist.
.cb_hwsd_clay <- function(
  cell_polity,
  source = c("auto", "pin", "local"),
  version = NULL
) {
  .resolve_hwsd_grid(
    alias = .hwsd_clay_pin(),
    cols = "clay_pct",
    derive = .derive_hwsd_clay,
    source = source,
    version = version,
    target_grid = cell_polity
  )
}

# Aggregate per-cell clay from a local HWSD archive. Unlike the hydraulic
# properties this IS an HWSD quantity throughout -- a share-weighted mean of
# HWSD's own `t_clay` -- so the pinned grid carries it directly.
.derive_hwsd_clay <- function(hwsd_dir, target_grid) {
  rlang::check_installed("terra")
  mu_clay <- .read_hwsd_attributes_local(
    hwsd_dir,
    required = .hwsd_clay_columns()
  ) |>
    dplyr::filter(!is.na(.data$t_clay)) |>
    dplyr::summarise(
      clay_pct = stats::weighted.mean(.data$t_clay, .data$share),
      .by = "mu_global"
    )
  .aggregate_hwsd(
    hwsd_dir,
    mu_clay,
    target_res = 0.5,
    target_grid = target_grid,
    value_col = "clay_pct",
    out_col = "clay_pct"
  )
}

# -- Year-aware polity carbon support and lineage helpers (whep#1812, #1817) --

# Attribute-only view of whep::polities (geometry stripped) for lineage walks.
.polities_attr_table <- function(polities = whep::polities) {
  cols <- as.list(polities)
  is_geom <- vapply(cols, inherits, logical(1), "sfc") |
    names(cols) %in% attr(polities, "sf_column")
  tibble::as_tibble(cols[!is_geom])
}

# Pure polity_code lineage walk (Policy 11): resolves unmatched polity codes in
# year `yr` onto polities actually carried by `support_polities`, using
# whep::polities predecessor, sibling-interval and aggregate edges.
.polity_lineage_walk_codes <- function(
  codes,
  yr,
  support_polities,
  pol_tbl = .polities_attr_table()
) {
  u_codes <- unique(as.character(codes[!is.na(codes) & nzchar(trimws(codes))]))
  u_sup <- unique(as.character(
    support_polities[
      !is.na(support_polities) & nzchar(trimws(support_polities))
    ]
  ))
  if (length(u_codes) == 0L || length(u_sup) == 0L) {
    return(stats::setNames(rep(NA_character_, length(u_codes)), u_codes))
  }
  yr_int <- as.integer(yr)
  sup_int <- tibble::tibble(
    polity_code = u_sup,
    start_year = yr_int,
    end_year = yr_int + 1L
  )
  pairs <- tibble::tibble(
    pair_id = seq_along(u_codes),
    area_code = NA_integer_,
    year = yr_int,
    code = u_codes
  )
  res <- .lineage_walk(pairs, sup_int, pol_tbl)
  stats::setNames(as.character(res$lineage_polity_code), u_codes)
}

# Direct successors of `code` from semicolon-separated `polities$predecessor`.
.polity_direct_successors <- function(code, pol_tbl = .polities_attr_table()) {
  preds <- pol_tbl$predecessor
  has_pred <- !is.na(preds) & nzchar(preds)
  if (!any(has_pred)) {
    return(character(0L))
  }
  tokens <- stringr::str_split(preds[has_pred], ";")
  hit <- vapply(
    tokens,
    function(x) code %in% stringr::str_trim(x),
    logical(1)
  )
  unique(as.character(pol_tbl$polity_code[has_pred][hit]))
}

# Build the polity-native year-aware carbon cell support for a single calendar
# year `year` from unfolded `polycell_support` (whep#1812). Applies the
# recorded `polity_cell_support_map.csv`, Policy-12 containment container
# synthesis, terminal-year handback, 1-to-1 unclaimed lineage alignment for
# active reporting polities, and fast data.table overlap deduplication.
.carbon_year_support <- function(
  support = NULL,
  year,
  active_polities = NULL
) {
  if (
    length(year) != 1L ||
      !is.numeric(year) ||
      !is.finite(year) ||
      year != round(year)
  ) {
    cli::cli_abort(
      "{.arg year} must be a single whole calendar year.",
      class = "whep_cell_polity_year"
    )
  }
  yr <- as.integer(year)
  raw <- support %||% read_polycell_support(role = "all")
  if (!all(c("start_year", "end_year") %in% names(raw))) {
    return(.carbon_cell_support(
      raw,
      year = yr,
      geographic_key = "polity",
      active_polities = active_polities
    ))
  }
  raw <- .carbon_support_ensure_polity(raw, yr)
  .check_columns(
    raw,
    c(
      "lon",
      "lat",
      "polity_code",
      "start_year",
      "end_year",
      "cell_area_ha",
      "land_area_ha"
    ),
    "polycell_support"
  )
  active <- if (!is.null(active_polities)) {
    unique(as.character(
      active_polities[!is.na(active_polities) & nzchar(trimws(active_polities))]
    ))
  }
  map <- .cpy_active_map(.cell_polity_support_map(), yr)
  rows <- raw |>
    .cpy_rows_at_year(map, yr, reporting = active, mode = "polity") |>
    .carbon_year_restore_active(raw, map, yr, active) |>
    .cpy_key_polity(map, yr)
  if (!is.null(active) && length(active) > 0L) {
    rows <- .carbon_year_align_active(rows, yr, active)
  }
  rows <- .carbon_year_dedup(rows, active)
  .carbon_year_shares(rows, yr)
}

# Restore an active partition polity dropped as an overlap ancestor/descendant
# when both report in the same year (e.g. MYS-1963-1965 alongside SGP-1963-1965
# in 1963-1964), skipping any polity whose recorded map target is already held.
.carbon_year_restore_active <- function(rows, raw, map, yr, active) {
  if (is.null(active) || length(active) == 0L) {
    return(rows)
  }
  have <- unique(rows$polity_code)
  mapped_already <- map$polity_code[map$target_polity_code %in% have]
  need <- setdiff(active, c(have, mapped_already))
  if (length(need) == 0L) {
    return(rows)
  }
  roles <- raw[["support_role"]] %||% rep("partition", nrow(raw))
  cand <- raw[
    !(roles %in% "overlap") & raw$polity_code %in% need,
    ,
    drop = FALSE
  ]
  if (nrow(cand) == 0L) {
    return(rows)
  }
  restore <- .filter_country_grid_year(cand, yr)
  if (nrow(restore) == 0L) {
    return(rows)
  }
  dplyr::bind_rows(rows, restore)
}

# Align year-`yr` support labels to active reporting polities absent from the
# raw year slice using Policy 12 containment, terminal-year succession, and
# unambiguous 1-to-1 unclaimed lineage matches.
.carbon_year_align_active <- function(rows, yr, active) {
  have <- unique(rows$polity_code[!is.na(rows$polity_code)])
  miss <- setdiff(active, have)
  if (length(miss) == 0L || length(have) == 0L) {
    return(rows)
  }
  # 1. Policy 12 containment: synthesize active container from unclaimed members
  #    (e.g. F215-1961-1964 from TZA-1961-1964 and ZNZ-1890-1963 in 1961-1963).
  pc <- whep::polity_containment
  pc_yr <- pc[
    pc$start_year <= yr &
      yr < pc$end_year &
      pc$container_code %in% miss &
      pc$member_code %in% have &
      !pc$member_code %in% active,
    c("member_code", "container_code"),
    drop = FALSE
  ]
  if (nrow(pc_yr) > 0L) {
    pc_yr <- dplyr::distinct(pc_yr)
    unambig <- !duplicated(pc_yr$member_code) &
      !duplicated(pc_yr$member_code, fromLast = TRUE)
    pc_yr <- pc_yr[unambig, , drop = FALSE]
    if (nrow(pc_yr) > 0L) {
      idx <- match(rows$polity_code, pc_yr$member_code)
      hit <- !is.na(idx)
      rows$polity_code[hit] <- pc_yr$container_code[idx[hit]]
      rows$polity_rule[hit] <- "containment_container"
      have <- unique(rows$polity_code[!is.na(rows$polity_code)])
      miss <- setdiff(active, have)
    }
  }
  if (length(miss) == 0L) {
    return(rows)
  }
  pol_tbl <- .polities_attr_table()
  # 2. Terminal dissolution year handback (e.g. SUD-1956-2011 in 2011 reclaiming
  #    unclaimed SDN-2011-2025 + SSD-2011-2025 cells).
  succ_pairs <- purrr::map(miss, function(code) {
    kids <- setdiff(
      intersect(.polity_direct_successors(code, pol_tbl), have),
      active
    )
    if (length(kids) == 0L) {
      return(NULL)
    }
    tibble::tibble(from_code = kids, to_code = code)
  }) |>
    dplyr::bind_rows()
  if (nrow(succ_pairs) > 0L) {
    unambig <- !duplicated(succ_pairs$from_code) &
      !duplicated(succ_pairs$from_code, fromLast = TRUE)
    succ_pairs <- succ_pairs[unambig, , drop = FALSE]
    if (nrow(succ_pairs) > 0L) {
      idx <- match(rows$polity_code, succ_pairs$from_code)
      hit <- !is.na(idx)
      rows$polity_code[hit] <- succ_pairs$to_code[idx[hit]]
      rows$polity_rule[hit] <- "terminal_year"
      have <- unique(rows$polity_code[!is.na(rows$polity_code)])
      miss <- setdiff(active, have)
    }
  }
  if (length(miss) == 0L) {
    return(rows)
  }
  # 3. Unambiguous 1-to-1 lineage match onto an unclaimed support polity
  #    (e.g. CYP-RA-1975-2025 -> CYP-1879-2025, ISR-RA-1967-2025 -> ISR-1979-2025).
  walked <- .polity_lineage_walk_codes(miss, yr, have, pol_tbl)
  ok <- !is.na(walked) & !(walked %in% active)
  if (any(ok)) {
    targets <- unname(walked[ok])
    sources <- names(walked)[ok]
    uniq_target <- !duplicated(targets) & !duplicated(targets, fromLast = TRUE)
    if (any(uniq_target)) {
      idx <- match(rows$polity_code, targets[uniq_target])
      hit <- !is.na(idx)
      rows$polity_code[hit] <- sources[uniq_target][idx[hit]]
      rows$polity_rule[hit] <- "lineage_reporting"
    }
  }
  rows
}

# Fast data.table deduplication of overlapping double-claimed cells.
.carbon_year_dedup <- function(rows, active) {
  if (!rlang::has_name(rows, "polity_area_ha") || nrow(rows) == 0L) {
    return(rows)
  }
  is_fold <- rows$polity_rule == "contained_fold"
  non_fold_keys <- paste(
    rows$lon[!is_fold],
    rows$lat[!is_fold],
    rows$polity_code[!is_fold],
    sep = "\r"
  )
  row_keys <- paste(rows$lon, rows$lat, rows$polity_code, sep = "\r")
  dup_container <- is_fold & (row_keys %in% non_fold_keys)
  inactive <- if (!is.null(active) && length(active) > 0L) {
    !is.na(rows$polity_code) & !(rows$polity_code %in% active)
  } else {
    rep(FALSE, nrow(rows))
  }
  removable <- is.na(rows$polity_code) | dup_container | inactive
  if (!any(removable)) {
    return(rows)
  }
  dup_frac <- .carbon_discount_fracs(rows, by = c("lon", "lat"), removable)
  keep <- dup_frac < 1
  out <- rows[keep, , drop = FALSE]
  adj <- dup_frac[keep]
  nz <- which(adj > 0)
  if (length(nz) > 0L) {
    out$land_area_ha[nz] <- out$land_area_ha[nz] * (1 - adj[nz])
  }
  out
}

# Aggregate year-aware polycells to (lon, lat, polity_code) and compute land
# shares with full cell denominator taken before dropping unkeyed rows (S-A11).
.carbon_year_shares <- function(rows, yr) {
  dt <- data.table::data.table(
    lon = as.numeric(rows$lon),
    lat = as.numeric(rows$lat),
    polity_code = as.character(rows$polity_code),
    year = rep.int(as.integer(yr), nrow(rows)),
    cell_area_ha = as.numeric(rows$cell_area_ha),
    land_area_ha = as.numeric(rows$land_area_ha)
  )
  cell_land <- dt[,
    list(cell_land_ha = sum(land_area_ha, na.rm = TRUE)),
    by = c("lon", "lat")
  ]
  dt <- dt[!is.na(polity_code) & !is.na(land_area_ha)]
  agg <- dt[,
    list(
      cell_area_ha = data.table::first(cell_area_ha),
      land_area_ha = sum(land_area_ha)
    ),
    by = c("lon", "lat", "polity_code", "year")
  ]
  agg <- cell_land[agg, on = c("lon", "lat")]
  agg <- agg[cell_land_ha > 0]
  data.table::set(
    agg,
    j = "cell_area_frac",
    value = agg$land_area_ha / agg$cell_land_ha
  )
  cols <- c(
    "lon",
    "lat",
    "polity_code",
    "year",
    "cell_area_ha",
    "land_area_ha",
    "cell_area_frac"
  )
  out <- agg[, cols, with = FALSE]
  data.table::setDF(out)
  tibble::as_tibble(out)
}
