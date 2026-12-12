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
# `area_code` (or `polity_code` under `geographic_key = "polity"` or when a
# polity-only support is supplied), carrying the cell's own area, the
# polycell's land, and the polycell's share of the cell's land.
.carbon_cell_support <- function(
  support = NULL,
  year = .carbon_support_year(),
  geographic_key = NULL
) {
  if (is.null(geographic_key)) {
    geographic_key <- if (
      !is.null(support) && .spatial_geo_key(support) == "polity_code"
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
  raw <- support %||% read_polycell_support()
  if (geographic_key == "polity") {
    return(
      raw |>
        dplyr::select(-dplyr::any_of("area_code")) |>
        .carbon_support_at_year(year) |>
        .carbon_support_to_polity(year)
    )
  }
  raw |>
    .carbon_support_at_year(year) |>
    .carbon_key_recorded(year) |>
    .carbon_support_to_area_code()
}

# Polity-native single-year carbon support: keeps `polity_code` directly
# without folding through integer `area_code` or matrix buckets.
.carbon_support_to_polity <- function(support, year) {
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
  out <- support |>
    dplyr::mutate(
      cell_land_ha = sum(.data$land_area_ha),
      .by = c("lon", "lat")
    )
  dry <- dplyr::filter(out, .data$cell_land_ha <= 0)
  if (nrow(dry) > 0L) {
    cli::cli_warn(
      "{dplyr::n_distinct(dry$lon, dry$lat)} cell{?s} hold no land and carry no
       carbon; dropped from the carbon support."
    )
  }
  out |>
    dplyr::filter(.data$cell_land_ha > 0) |>
    dplyr::mutate(
      year = as.integer(year),
      cell_area_frac = .data$land_area_ha / .data$cell_land_ha
    ) |>
    dplyr::select(dplyr::all_of(c(
      "lon",
      "lat",
      "polity_code",
      "year",
      "cell_area_ha",
      "land_area_ha",
      "cell_area_frac"
    )))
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
    c("lon", "lat", .spatial_geo_key(support)),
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

# Collapse `polity_code` to the `area_code` the carbon path reports on.
#
# DA-23: the support keys on `polity_code` and the conversion to a reporting
# code is lossy -- some polities have no reporting area at all, and two can
# share one. Both losses are made visible here rather than absorbed: rows with
# no `area_code` are dropped with their land reported, and polycells that share
# an `area_code` inside one cell are summed with the fold reported. The sum is
# right for an EXTENT and would be wrong for a value, which is why it is done
# here, once, at the boundary that owns it, and refused by
# `.normalize_carbon_support()` everywhere else.
#
# The code the fold runs on is resolved in two steps, and they are not the same
# step. `.carbon_rekey_area_code()` re-resolves the pinned `area_code` column
# from `polity_code`, because that column holds a FROZEN bucket vocabulary --
# 206 for Sudan plus South Sudan, 999 for Syria and 42 other territories -- that
# the crosswalk has since moved on from (whep#907). `.carbon_fold_to_bucket()`
# then folds the recovered reporting codes onto TODAY'S bucket, because that is
# the space the national carbon tables are keyed on (whep#1168). Syria comes
# back as 212 and stays there; Sudan comes back as 276 and 277 and folds to 206,
# which is where its crop totals are.
.carbon_support_to_area_code <- function(support) {
  .check_columns(
    support,
    c("lon", "lat", "area_code", "cell_area_ha", "land_area_ha"),
    "country_grid"
  )
  support <- .carbon_rekey_area_code(support) |>
    .carbon_fold_to_bucket() |>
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
    .carbon_attach_land_share(cell_land)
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

# Fold the reporting `area_code` onto the matrix BUCKET the carbon path's
# national tables are keyed on (whep#1168).
#
# The two sides of the gridded carbon join are in different code spaces. Every
# national table the carbon path consumes -- crop NPP, manure, harvested area --
# comes through `.aggregate_to_polities()`, which groups on `polity_area_code`
# and renames it `area_code`, so Sudan's crop totals arrive as bucket 206. The
# support, after `.carbon_rekey_area_code()`, is on the reporting codes 276 and
# 277. Measured on the shipped `polycell_support` pin at 2015: 704 cells at 276
# and 253 at 277, and no row at all at 206, against 11.73 Mha of FAOSTAT
# harvested area over 50 crops booked to 206 at 2010. The join named the same
# ground twice and matched nothing, so that cropland was spatialized nowhere.
#
# The fold is read through `.polity_crosswalk()`, NOT the shipped table, for the
# same reason `.cell_polity_bucket_lookup()` is -- which is the lookup reused
# here, so the two gridded chains cannot drift apart. That makes this a no-op
# the day the un-fold is published (whep#680 / whep#1167): with the switch set,
# 276 and 277 are their own buckets and nothing moves. It keys the support on
# whatever code space the national tables are actually in, rather than on a
# fixed one.
#
# It is a relabelling: no row is added or dropped and no hectare moves here.
# The EXTENT fold that follows -- 276's and 277's land summed inside a border
# cell -- is `.carbon_fold_area_code()`'s, which reports it. A code the
# crosswalk does not bucket keeps its own code rather than being guessed at.
.carbon_fold_to_bucket <- function(support) {
  lookup <- .cell_polity_bucket_lookup()
  support$area_code <- as.integer(support$area_code)
  bucket <- lookup$polity_area_code[match(support$area_code, lookup$area_code)]
  moved <- !is.na(bucket) & support$area_code != bucket
  if (any(moved)) {
    .carbon_inform_bucket(support[moved, , drop = FALSE], bucket[moved])
  }
  support$area_code[!is.na(bucket)] <- bucket[!is.na(bucket)]
  support
}

.carbon_inform_bucket <- function(moved, codes) {
  land <- round(sum(moved$land_area_ha, na.rm = TRUE) / 1e6, 2)
  n_moved <- nrow(moved)
  from <- sort(unique(moved$area_code))
  n_from <- length(from)
  cli::cli_inform(c(
    i = "Folded {cli::qty(n_moved)}{n_moved} polycell{?s} ({land} Mha of land)
         onto the matrix bucket the national carbon tables are keyed on.",
    i = "{cli::qty(n_from)}Reporting {.field area_code}{?s} folded:
         {.val {from}} onto {.val {sort(unique(codes))}}."
  ))
}

# Take out of an unkeyed claim the land its cell proves is counted twice
# (whep#1318).
#
# The support is documented as a partition, but some cells carry a polity on
# top of the ones that partition them: a federation over its colonies (French
# West Africa), a country over its own halves (Germany over the East and West
# German polities). Where that layer has no `area_code` it is dropped below,
# and its land left in the share denominator halved every member's share --
# on the `20260907T111653Z-e654d` support, 1,296 Mha of unkeyed land lies in
# such cells at 1950. This removes the layer only as far as the cell's own
# area proves, the bound the nitrogen path's year-aware support applies too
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
  if (!anyNA(support$area_code)) {
    return(support)
  }
  if (!rlang::has_name(support, "polity_area_ha")) {
    cli::cli_inform(c(
      i = "The support carries no {.field polity_area_ha}, so an unkeyed
           claim counted twice in its cell cannot be measured.",
      i = "Every claim with no {.field area_code} stays in its cell's share
           denominator."
    ))
    return(support)
  }
  out <- support |>
    dplyr::mutate(
      duplicate_frac = .carbon_duplicate_frac(
        .data$polity_area_ha,
        .data$cell_area_ha,
        is.na(.data$area_code)
      ),
      .by = dplyr::all_of(by)
    )
  .carbon_inform_duplicates(out)
  # A claim counted twice in full holds no land of its own: it leaves the
  # table here rather than entering a fold or the unkeyed report at zero.
  out |>
    dplyr::filter(.data$duplicate_frac < 1) |>
    dplyr::mutate(
      land_area_ha = .data$land_area_ha * (1 - .data$duplicate_frac)
    ) |>
    dplyr::select(-"duplicate_frac")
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

.carbon_inform_duplicates <- function(rows) {
  hit <- dplyr::filter(rows, .data$duplicate_frac > 0)
  if (nrow(hit) == 0L) {
    return(invisible(NULL))
  }
  land <- signif(sum(hit$land_area_ha * hit$duplicate_frac) / 1e6, 4)
  n_hit <- nrow(hit)
  epochs <- rlang::has_name(hit, "start_year") &&
    dplyr::n_distinct(hit$start_year) > 1L
  cli::cli_inform(c(
    i = "{cli::qty(n_hit)}{n_hit} polycell{?s} with no {.field area_code}
         {?lies/lie} under other claims in cells holding more territory than
         their area.",
    i = "{land} Mha of their land{if (epochs) ', summed over epochs,' else ''}
         is counted twice and leaves the share denominator; the rest stays in
         it, attributed to nobody."
  ))
}

# Rows the reporting vocabulary cannot express: no `area_code`, or no measured
# land. The second case was the DA-13 shim's `"crosswalk_only"` padding, which
# was NA throughout; C9 removed the padding, so `build_polycell_support()` no
# longer produces it, but the guard stays because this function takes a support
# from the caller and an NA land area silently deletes one polity's claim while
# the rest of the cell still looks like a complete partition.
.carbon_drop_unkeyed <- function(support) {
  keep <- !is.na(support$area_code) & !is.na(support$land_area_ha)
  if (!all(keep)) {
    lost <- support[!keep, , drop = FALSE]
    .carbon_warn_unkeyed(lost)
  }
  support[keep, , drop = FALSE]
}

.carbon_warn_unkeyed <- function(lost) {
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
           no {.field area_code} and are outside the carbon ledger.",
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
.carbon_attach_land_share <- function(support, cell_land) {
  out <- dplyr::left_join(support, cell_land, by = c("lon", "lat"))
  dry <- dplyr::filter(out, .data$cell_land_ha <= 0)
  if (nrow(dry) > 0L) {
    cli::cli_warn(
      "{dplyr::n_distinct(dry$lon, dry$lat)} cell{?s} hold no land and carry no
       carbon; dropped from the carbon support."
    )
  }
  out |>
    dplyr::filter(.data$cell_land_ha > 0) |>
    dplyr::mutate(cell_area_frac = .data$land_area_ha / .data$cell_land_ha) |>
    dplyr::select(
      "lon",
      "lat",
      "area_code",
      "cell_area_ha",
      "land_area_ha",
      "cell_area_frac"
    )
}

# The single normaliser every carbon consumer runs its support through, whether
# it came from `.carbon_cell_support()` or straight from the caller. A support
# that is not already one row per cell and `area_code` is REFUSED here (the
# pattern C3a used at `.nd_check_area_key()`): folding it silently would merge
# two territories' land under one label, and the fold belongs at the boundary
# that can report it.
.normalize_carbon_support <- function(support, arg = "country_grid") {
  geo_key <- .spatial_geo_key(support)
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
  key_cols <- c("lon", "lat", "polity_code", intersect("year", names(support)))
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
