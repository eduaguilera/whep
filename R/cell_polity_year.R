# The year-aware cell support behind `build_cell_polity(year = )` (whep#1196).
#
# The year-invariant crosswalk keys every cell on today's reporting area, so a
# national row reported by a polity that no longer exists -- the USSR (228),
# Czechoslovakia (51), the Yugoslav SFR (248), Serbia and Montenegro (186) --
# has no cell at all. This support is read instead from the polycell support
# (`read_polycell_support()`), at the interval covering the driven year, so in
# 1961 the former-USSR cells carry 228. That is the same read the carbon path
# makes at its fixed 2015 snapshot (`.carbon_cell_support()`), done at the
# year being built.
#
# Three rules decided with the maintainer on whep#1196 sit on top of the read,
# because the polity grid and FAOSTAT's reporting units do not line up
# everywhere. Each is an explicit row of
# `inst/extdata/polity_cell_support_map.csv`, never inferred:
#
#   aggregate_member    An aggregate FAOSTAT reports whose members the support
#                       carries separately: its cells are the union of its
#                       members' cells in its reporting years (Belgium-
#                       Luxembourg 15; Viet Nam 237 in 1954-1974; Yemen 249
#                       in 1918-1961).
#   contained_fold      A polity with no FAOSTAT row that year folds into the
#                       reporting unit containing it (the Baltic and
#                       Azerbaijan SSRs into the USSR to 1990; the fifteen USSR
#                       successors in 1991; North Macedonia into 248 in 1991).
#   constant_territory  A reporting unit whose predecessors the support does
#                       not carry: its modern territory's cells are used
#                       (Yemen 249 in 1962-1989, on the cells of YEM-1990-2025).
#
# And one rule for cells the support labels twice. The support is documented as
# a partition, but some cells carry an aggregate on top of its members (Germany
# over East and West Germany, the Federation of Rhodesia and Nyasaland over its
# three members) or two claimants. The land share's denominator is the cell's
# land, so such a cell hands each polity roughly half: measured on the shipped
# pin, Germany's 1961 cropland support fell from 12.54 to 6.54 Mha. In an
# OVERLAPPING cell, a polity that has no area code, no national data in the
# year (`reporting_areas`), or duplicates the container it folds into is
# therefore removed from the denominator -- but only as far as the cell's own
# area proves it is counted twice (whep#1405). Two claimants that both report
# keep their halves; they are listed in the `overlap_kept` attribute.

# How far a cell's summed territory may exceed its area before the cell counts
# as labelled twice. Measured on the shipped `polycell_support` pin at 2010, the
# geodesic territory of a partitioned cell differs from the latitude formula's
# cell area by at most ~1e-5 of it (99th percentile 9.5e-6); 1e-4 sits an order
# of magnitude above that noise and below every real overlap (537 cells over it
# at 2010 against 30,858 over 1e-9).
.cpy_overlap_tolerance <- function() 1e-4

# Does one cell, handed all its rows, hold more territory than its area? The
# year-aware fold and the carbon snapshot ask the same question of an unkeyed
# claim (`.carbon_discount_duplicates()`), on this threshold.
.cpy_cell_overlaps <- function(polity_area_ha, cell_area_ha) {
  sum(polity_area_ha) >
    dplyr::first(cell_area_ha) * (1 + .cpy_overlap_tolerance())
}

.cpy_rules <- function() {
  c("aggregate_member", "contained_fold", "constant_territory")
}

# The recorded mapping. Read from the installed package so the tarball, the
# source checkout and every consumer read one table.
.cell_polity_support_map <- function() {
  path <- system.file(
    "extdata",
    "polity_cell_support_map.csv",
    package = "whep",
    mustWork = TRUE
  )
  map <- utils::read.csv(path, stringsAsFactors = FALSE) |>
    tibble::as_tibble() |>
    dplyr::mutate(
      target_polity_code = as.character(.data$target_polity_code),
      start_year = as.integer(.data$start_year),
      end_year = as.integer(.data$end_year)
    )
  if (rlang::has_name(map, "area_code")) {
    map$area_code <- as.integer(map$area_code)
  }
  .cpy_check_map(map)
}

.cpy_check_map <- function(map) {
  .check_columns(
    map,
    c(
      "polity_code",
      "target_polity_code",
      "start_year",
      "end_year",
      "rule"
    ),
    "polity_cell_support_map"
  )
  bad_area <- if (rlang::has_name(map, "area_code")) {
    is.na(map$area_code)
  } else {
    rep(FALSE, nrow(map))
  }
  bad <- !map$rule %in% .cpy_rules() |
    is.na(map$target_polity_code) |
    !nzchar(trimws(map$target_polity_code)) |
    bad_area |
    !(map$start_year < map$end_year)
  if (any(bad)) {
    cli::cli_abort(c(
      "{.file polity_cell_support_map.csv} has {sum(bad)} invalid row{?s}.",
      x = "First: {.val {map$polity_code[bad][1]}}."
    ))
  }
  map
}

# The code a recorded row gives each polity over the years `[from, to)`, or NA
# where no row covers the whole span. The level-0 spatialization reads it for
# polities the reporting vocabulary cannot key (whep#1318), on its grid and on
# its national side, so both sides land on the same code.
.cpy_recorded_code <- function(
  polity_code,
  from,
  to,
  map = .cell_polity_support_map()
) {
  hits <- tibble::tibble(
    row = seq_along(polity_code),
    polity_code = polity_code,
    from = as.integer(from),
    to = as.integer(to)
  ) |>
    dplyr::inner_join(
      dplyr::select(
        map,
        "polity_code",
        map_start = "start_year",
        map_end = "end_year",
        map_code = "area_code"
      ),
      by = "polity_code",
      relationship = "many-to-many"
    ) |>
    dplyr::filter(
      .data$from >= .data$map_start,
      .data$to <= .data$map_end
    )
  if (anyDuplicated(hits$row) > 0L) {
    cli::cli_abort(
      "Two rows of {.file polity_cell_support_map.csv} cover
       {.val {hits$polity_code[duplicated(hits$row)][1]}} in the same year."
    )
  }
  code <- rep(NA_integer_, length(polity_code))
  code[hits$row] <- hits$map_code
  code
}

# Validate the year-aware arguments, then build. Character `reporting_areas`
# runs natively on `(polity_code, year)` via `.cell_polity_support_polity()`;
# numeric codes remain supported for legacy callers.
.cell_polity_at_year <- function(year, reporting_areas, area_key, version) {
  if (is.character(reporting_areas)) {
    .cpy_check_polity_args(year, reporting_areas)
    return(
      read_polycell_support(version = version) |>
        .cell_polity_support_polity(as.integer(year), reporting_areas)
    )
  }
  .cpy_check_args(year, reporting_areas)
  read_polycell_support(version = version) |>
    .cell_polity_year_support(as.integer(year), reporting_areas, area_key)
}

.cpy_check_args <- function(year, reporting_areas) {
  if (
    length(year) != 1L ||
      !is.numeric(year) ||
      is.na(year) ||
      year != round(year)
  ) {
    cli::cli_abort(
      "{.arg year} must be one whole year; the support is read per year.",
      class = "whep_cell_polity_year"
    )
  }
  if (length(reporting_areas) == 0L || !is.numeric(reporting_areas)) {
    cli::cli_abort(
      c(
        "{.arg reporting_areas} is required with {.arg year}.",
        i = "Pass the area codes that carry national data in {year}: an
             overlapping cell drops the polities that have none from its share
             denominator."
      ),
      class = "whep_cell_polity_reporting_areas"
    )
  }
}

.cell_polity_year_support <- function(
  support,
  year,
  reporting_areas,
  area_key = "grid"
) {
  if (is.character(reporting_areas)) {
    return(.cell_polity_support_polity(support, year, reporting_areas))
  }
  .check_columns(
    support,
    c(
      "lon",
      "lat",
      "polity_code",
      "start_year",
      "end_year",
      "cell_area_ha",
      "polity_area_ha",
      "land_area_ha"
    ),
    "polycell_support"
  )
  map <- .cpy_active_map(.cell_polity_support_map(), year)
  rows <- support |>
    .cpy_rows_at_year(map, year) |>
    .cpy_key(map, area_key) |>
    .cpy_mark_removed(as.integer(reporting_areas))
  out <- .cpy_shares(rows, area_key)
  attr(out, "deduplicated") <- .cpy_removed(rows)
  attr(out, "overlap_kept") <- .cpy_overlap_kept(rows)
  .cpy_inform(rows, year)
  out
}

.cpy_active_map <- function(map, year) {
  dplyr::filter(map, .data$start_year <= year, year < .data$end_year)
}

# The polycells valid at `year`, plus the cells of any polity a
# constant_territory row places outside its own interval. A polity already
# valid at `year` is not added twice.
#
# The injected polity is read at its own first year, not in full: the support
# splits a polycell's rows at every breakpoint a neighbour introduces, so
# taking every row would count such a polycell once per piece. On the shipped
# pin one of YEM-1990-2025's 193 polycells is split at 1993.
.cpy_rows_at_year <- function(support, map, year) {
  valid <- .carbon_support_at_year(support, year)
  constant <- map$polity_code[map$rule == "constant_territory"]
  injected <- support |>
    dplyr::filter(
      .data$polity_code %in% constant,
      !.data$polity_code %in% valid$polity_code
    )
  if (nrow(injected) == 0L) {
    return(valid)
  }
  first <- injected |>
    dplyr::filter(
      .data$start_year == min(.data$start_year),
      .by = "polity_code"
    )
  dplyr::bind_rows(valid, first)
}

# Key every row on `target_polity_code` from the recorded mapping, then resolve
# the legacy FAOSTAT reporting `area_code` once at this boundary (preserving an
# optional supplied `area_code` only where the crosswalk resolves none).
.cpy_key <- function(rows, map, area_key) {
  has_area <- rlang::has_name(rows, "area_code")
  rows <- dplyr::mutate(
    rows,
    ..cpy_fallback = if (has_area) {
      as.integer(.data$area_code)
    } else {
      NA_integer_
    }
  )
  rows |>
    dplyr::left_join(
      dplyr::select(map, "polity_code", "target_polity_code", "rule"),
      by = "polity_code"
    ) |>
    dplyr::mutate(
      target_polity = dplyr::coalesce(
        .data$target_polity_code,
        .data$polity_code
      ),
      area_code = dplyr::coalesce(
        .polity_reporting_area_code(.data$target_polity),
        .data$..cpy_fallback
      ),
      polity_rule = dplyr::coalesce(.data$rule, "reporting"),
      grid_area_code = .data$area_code
    ) |>
    dplyr::select(
      -"..cpy_fallback",
      -"target_polity_code",
      -"target_polity",
      -"rule"
    )
}

# Flag, per cell, the rows an overlapping cell takes out of its denominator,
# and how much of each. A cell cannot hold more territory than its area, so
# what it claims beyond `cell_area_ha` is counted twice; no more of the
# removable claims than that leaves, shared between them in proportion to
# their territory (whep#1405). It is the bound the level-0 spatialization
# and the carbon snapshot apply to an unkeyed claim
# (`.carbon_discount_duplicates()`), so the two gridded chains run one rule.
# Removing whole rows instead handed the rest of the claim to its neighbours:
# at 2015 Kosovo's cell (20.25, 42.75) is over-claimed by 90 ha, and its 117
# kha claim left in full, doubling the shares of Albania, Montenegro and
# Serbia. A claim that copies a kept one still leaves whole; see
# `.carbon_duplicate_frac()`.
.cpy_mark_removed <- function(rows, reporting_areas) {
  .cpy_mark_removed_by(rows, "area_code", reporting_areas, "no_area_code")
}

.cpy_mark_removed_by <- function(rows, key_col, reporting, missing_reason) {
  if (anyNA(rows$land_area_ha) || any(rows$land_area_ha < 0)) {
    cli::cli_abort(
      "{.field polycell_support$land_area_ha} must be non-negative and
       non-missing."
    )
  }
  has_filter <- !is.null(reporting)
  rows |>
    dplyr::mutate(
      ..cpy_key = .data[[key_col]],
      no_data = is.na(.data$..cpy_key) |
        (has_filter & !.data$..cpy_key %in% reporting)
    ) |>
    dplyr::mutate(
      overlap = .cpy_cell_overlaps(.data$polity_area_ha, .data$cell_area_ha),
      container = .data$polity_rule == "contained_fold" &
        .data$..cpy_key %in%
          .data$..cpy_key[
            .data$polity_rule != "contained_fold" & !.data$no_data
          ],
      .by = c("lon", "lat")
    ) |>
    dplyr::mutate(
      removed_frac = .carbon_duplicate_frac(
        .data$polity_area_ha,
        .data$cell_area_ha,
        .data$overlap & (.data$no_data | .data$container)
      ),
      .by = c("lon", "lat")
    ) |>
    dplyr::mutate(
      removed = .data$removed_frac > 0,
      removed_reason = dplyr::case_when(
        !.data$removed ~ NA_character_,
        is.na(.data$..cpy_key) ~ missing_reason,
        .data$no_data ~ "no_national_data",
        .default = "duplicates_container"
      )
    ) |>
    dplyr::select(-"..cpy_key")
}

# The land share over the land the cell keeps. The denominator includes the
# land of kept rows with no area code, so an unkeyable polity's hectares are
# never handed to its neighbour; those rows then leave the table.
.cpy_shares <- function(rows, area_key) {
  out <- rows |>
    dplyr::mutate(
      land_area_ha = .data$land_area_ha * (1 - .data$removed_frac),
      denominator = sum(.data$land_area_ha),
      .by = c("lon", "lat")
    ) |>
    dplyr::filter(
      .data$removed_frac < 1,
      !is.na(.data$area_code),
      .data$denominator > 0
    ) |>
    dplyr::summarise(
      land_ha = sum(.data$land_area_ha),
      denominator = dplyr::first(.data$denominator),
      grid_area_code = paste(
        sort(unique(.data$grid_area_code)),
        collapse = "+"
      ),
      polity_rule = paste(sort(unique(.data$polity_rule)), collapse = "+"),
      .by = c("lon", "lat", "area_code")
    ) |>
    dplyr::mutate(
      polity_frac = .data$land_ha / .data$denominator,
      cell_area_frac = .data$polity_frac,
      cell_area_ha = .cell_area_ha_lat(.data$lat),
      method_cell_polity = "year_aware"
    )
  keep <- c(
    "lon",
    "lat",
    "area_code",
    "polity_frac",
    "cell_area_ha",
    "cell_area_frac",
    if (area_key == "polity_area") "grid_area_code",
    "polity_rule",
    "method_cell_polity"
  )
  dplyr::select(out, dplyr::all_of(keep))
}

.cpy_removed <- function(rows) {
  rows |>
    dplyr::filter(.data$removed) |>
    dplyr::summarise(
      cells = dplyr::n_distinct(.data$lon, .data$lat),
      land_area_ha = sum(.data$land_area_ha * .data$removed_frac),
      .by = c("polity_code", "area_code", "removed_reason")
    ) |>
    dplyr::arrange(dplyr::desc(.data$land_area_ha))
}

# Overlapping cells where more than one reporting polity keeps its share: two
# claimants that both carry national data, left at their halves.
.cpy_overlap_kept <- function(rows) {
  rows |>
    dplyr::filter(
      .data$overlap,
      !.data$no_data,
      !.data$container
    ) |>
    dplyr::mutate(
      n_kept = dplyr::n_distinct(.data$area_code),
      .by = c("lon", "lat")
    ) |>
    dplyr::filter(.data$n_kept > 1L) |>
    dplyr::summarise(
      cells = dplyr::n_distinct(.data$lon, .data$lat),
      land_area_ha = sum(.data$land_area_ha),
      .by = c("polity_code", "area_code")
    ) |>
    dplyr::arrange(dplyr::desc(.data$land_area_ha))
}

.cpy_inform <- function(rows, year) {
  mapped <- dplyr::filter(rows, .data$polity_rule != "reporting")
  removed <- dplyr::filter(rows, .data$removed)
  cli::cli_inform(c(
    i = "Year-aware cell support at {year}: {nrow(mapped)} polycell{?s} keyed
         by the recorded mapping ({dplyr::n_distinct(mapped$polity_code)}
         polit{?y/ies}).",
    i = "{nrow(removed)} polycell{?s}
         ({round(sum(removed$land_area_ha * removed$removed_frac) / 1e6, 2)}
         Mha of land) counted twice and removed from overlapping cells' share
         denominators."
  ))
}

# Polity-native recorded target lookup: resolves `polity_code` directly to its
# recorded `target_polity_code` over `[from, to)`, with no `area_code` step.
.cpy_recorded_polity <- function(
  polity_code,
  from,
  to,
  map = .cell_polity_support_map()
) {
  from <- as.integer(from)
  to <- as.integer(to)
  vapply(
    seq_along(polity_code),
    function(i) {
      hit <- which(
        map$polity_code == polity_code[[i]] &
          from[[i]] >= map$start_year &
          to[[i]] <= map$end_year
      )
      if (length(hit) > 1L) {
        cli::cli_abort(
          "Two rows of {.file polity_cell_support_map.csv} cover
           {.val {polity_code[[i]]}} in the same year."
        )
      }
      if (length(hit) == 0L) NA_character_ else map$target_polity_code[[hit]]
    },
    character(1)
  )
}

# Polity-native year-aware cell support: applies the three recorded rules
# (`aggregate_member`, `contained_fold`, `constant_territory`) directly in
# `polity_code` space via `target_polity_code`, without requiring or rounding
# through integer `area_code`.
.cell_polity_support_polity <- function(
  support,
  year,
  reporting_polities = NULL,
  active_polities = NULL
) {
  .cpy_check_polity_args(year, reporting_polities)
  active <- .check_active_polities(active_polities)
  .check_columns(
    support,
    c(
      "lon",
      "lat",
      "polity_code",
      "start_year",
      "end_year",
      "cell_area_ha",
      "polity_area_ha",
      "land_area_ha"
    ),
    "polycell_support"
  )
  yr <- as.integer(year)
  if (!is.null(reporting_polities)) {
    .assert_no_containment_overlap(reporting_polities, year = yr)
  }
  if (!is.null(active)) {
    .assert_no_containment_overlap(active, year = yr)
  }
  map <- .cpy_active_map(.cell_polity_support_map(), yr)
  rows <- support |>
    .cpy_rows_at_year(map, yr) |>
    .cpy_key_polity(map, yr)
  if (!is.null(active)) {
    rows <- rows[rows$polity_code %in% active, , drop = FALSE]
  }
  rows <- .cpy_mark_removed_polity(rows, reporting_polities %||% active)
  out <- .cpy_shares_polity(rows)
  attr(out, "deduplicated") <- .cpy_removed_polity(rows)
  attr(out, "overlap_kept") <- .cpy_overlap_kept_polity(rows)
  .cpy_inform(rows, yr)
  out
}

.cpy_check_polity_args <- function(year, reporting_polities) {
  if (
    length(year) != 1L ||
      !is.numeric(year) ||
      is.na(year) ||
      year != round(year)
  ) {
    cli::cli_abort(
      "{.arg year} must be one whole year; the support is read per year.",
      class = "whep_cell_polity_year"
    )
  }
  if (!is.null(reporting_polities)) {
    ok <- is.character(reporting_polities) &&
      length(reporting_polities) > 0L &&
      !anyNA(reporting_polities) &&
      all(nzchar(trimws(reporting_polities)))
    if (!ok) {
      cli::cli_abort(
        "{.arg reporting_polities} must be a non-empty character vector of
         polity codes, or {.val {NULL}}.",
        class = "whep_cell_polity_reporting_polities"
      )
    }
  }
}

.cpy_key_polity <- function(rows, map, year) {
  idx <- match(rows$polity_code, map$polity_code)
  target <- dplyr::coalesce(map$target_polity_code[idx], rows$polity_code)
  rule <- dplyr::coalesce(map$rule[idx], "reporting")
  rows |>
    dplyr::mutate(
      source_polity_code = .data$polity_code,
      polity_code = target,
      polity_rule = rule,
      year = as.integer(year)
    )
}

.cpy_mark_removed_polity <- function(rows, reporting_polities) {
  .cpy_mark_removed_by(
    rows,
    "polity_code",
    reporting_polities,
    "no_polity_code"
  )
}

.cpy_shares_polity <- function(rows) {
  rows |>
    dplyr::mutate(
      land_area_ha = .data$land_area_ha * (1 - .data$removed_frac),
      denominator = sum(.data$land_area_ha),
      .by = c("lon", "lat")
    ) |>
    dplyr::filter(
      .data$removed_frac < 1,
      !is.na(.data$polity_code),
      .data$denominator > 0
    ) |>
    dplyr::summarise(
      land_ha = sum(.data$land_area_ha),
      denominator = dplyr::first(.data$denominator),
      polity_rule = paste(sort(unique(.data$polity_rule)), collapse = "+"),
      .by = c("lon", "lat", "polity_code", "year")
    ) |>
    dplyr::mutate(
      polity_frac = .data$land_ha / .data$denominator,
      cell_area_frac = .data$polity_frac,
      cell_area_ha = .cell_area_ha_lat(.data$lat),
      method_cell_polity = "year_aware"
    ) |>
    dplyr::select(dplyr::all_of(c(
      "lon",
      "lat",
      "polity_code",
      "year",
      "polity_frac",
      "cell_area_ha",
      "cell_area_frac",
      "polity_rule",
      "method_cell_polity"
    )))
}

.cpy_removed_polity <- function(rows) {
  rows |>
    dplyr::filter(.data$removed) |>
    dplyr::summarise(
      cells = dplyr::n_distinct(.data$lon, .data$lat),
      land_area_ha = sum(.data$land_area_ha * .data$removed_frac),
      .by = c("source_polity_code", "polity_code", "year", "removed_reason")
    ) |>
    dplyr::arrange(dplyr::desc(.data$land_area_ha))
}

.cpy_overlap_kept_polity <- function(rows) {
  rows |>
    dplyr::filter(
      .data$overlap,
      !.data$no_data,
      !.data$container
    ) |>
    dplyr::mutate(
      n_kept = dplyr::n_distinct(.data$polity_code),
      .by = c("lon", "lat")
    ) |>
    dplyr::filter(.data$n_kept > 1L) |>
    dplyr::summarise(
      cells = dplyr::n_distinct(.data$lon, .data$lat),
      land_area_ha = sum(.data$land_area_ha),
      .by = c("source_polity_code", "polity_code", "year")
    ) |>
    dplyr::arrange(dplyr::desc(.data$land_area_ha))
}
