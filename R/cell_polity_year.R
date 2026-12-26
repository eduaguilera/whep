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
    is.na(map$start_year) |
    is.na(map$end_year) |
    !is.finite(map$start_year) |
    !is.finite(map$end_year) |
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
      .data$from < .data$to,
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
.cell_polity_at_year <- function(
  year,
  reporting_areas,
  area_key,
  version,
  containment_overlap = c("abort", "carve_children")
) {
  containment_overlap <- rlang::arg_match(containment_overlap)
  if (is.character(reporting_areas)) {
    .cpy_check_polity_args(year, reporting_areas)
    return(
      read_polycell_support(version = version, role = "all") |>
        .cell_polity_support_polity(
          as.integer(year),
          reporting_areas,
          containment_overlap = containment_overlap
        )
    )
  }
  .cpy_check_args(year, reporting_areas)
  read_polycell_support(version = version, role = "all") |>
    .cell_polity_year_support(
      as.integer(year),
      reporting_areas,
      area_key,
      containment_overlap = containment_overlap
    )
}

.cpy_valid_year <- function(year) {
  length(year) == 1L &&
    is.numeric(year) &&
    !is.na(year) &&
    is.finite(year) &&
    abs(year) <= .Machine$integer.max &&
    year == round(year)
}

.cpy_check_args <- function(year, reporting_areas) {
  if (!.cpy_valid_year(year)) {
    cli::cli_abort(
      "{.arg year} must be one whole year; the support is read per year.",
      class = "whep_cell_polity_year"
    )
  }
  if (
    length(reporting_areas) == 0L ||
      !is.numeric(reporting_areas) ||
      anyNA(reporting_areas) ||
      !all(is.finite(reporting_areas)) ||
      !all(abs(reporting_areas) <= .Machine$integer.max) ||
      !all(reporting_areas == trunc(reporting_areas))
  ) {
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
  area_key = "grid",
  containment_overlap = c("abort", "carve_children")
) {
  containment_overlap <- rlang::arg_match(containment_overlap)
  if (is.character(reporting_areas)) {
    return(.cell_polity_support_polity(
      support,
      year,
      reporting_areas,
      containment_overlap = containment_overlap
    ))
  }
  .cpy_check_args(year, reporting_areas)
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
  reporting <- as.integer(reporting_areas)
  map <- .cpy_active_map(.cell_polity_support_map(), yr)
  carve <- identical(containment_overlap, "carve_children")
  rows <- support |>
    .cpy_rows_at_year(
      map,
      yr,
      reporting = reporting,
      mode = "area",
      keep_reporting = carve
    ) |>
    .cpy_key(map, area_key)
  carved_summary <- NULL
  if (carve) {
    idx <- match(rows$polity_code, map$polity_code)
    rows$..cpy_target <- dplyr::coalesce(
      map$target_polity_code[idx],
      rows$polity_code
    )
    rep_mask <- !is.na(rows$area_code) & rows$area_code %in% reporting
    overlaps <- .pcd_scan_year(
      rows$..cpy_target[rep_mask],
      yr,
      .pcd_check_containment(.containment_edges())
    )
    carved <- .pcd_carve_cell_rows(rows, overlaps, "..cpy_target", yr)
    rows <- carved$rows
    rows$..cpy_target <- NULL
    carved_summary <- carved$summary
    .pcd_warn_carved(overlaps, carved$summary, carved$n_cells, yr)
  }
  rows <- .cpy_mark_removed(rows, reporting)
  out <- .cpy_shares(rows, area_key) |>
    whep_carry_access(rows, support)
  if (carve) {
    out$method_containment_overlap <- "carve_children"
    attr(out, "containment_carved") <- whep_carry_access(
      carved_summary,
      rows,
      support
    )
  }
  attr(out, "deduplicated") <- whep_carry_access(
    .cpy_removed(rows),
    rows,
    support
  )
  attr(out, "overlap_kept") <- whep_carry_access(
    .cpy_overlap_kept(rows),
    rows,
    support
  )
  .cpy_inform(rows, yr)
  .cpy_warn_unplaced(out, reporting, yr, "area_code")
  out
}

.cpy_active_map <- function(map, year) {
  dplyr::filter(map, .data$start_year <= year, year < .data$end_year)
}

# The polycells valid at `year`, with active overlap-layer reporting polities
# resolved against `whep::polity_containment`, plus the cells of any polity a
# constant_territory row places outside its own interval (only when neither the
# source polity nor its target already carries cells at `year`).
#
# The injected polity is read at its own first year, not in full: the support
# splits a polycell's rows at every breakpoint a neighbour introduces, so
# taking every row would count such a polycell once per piece. On the shipped
# pin one of YEM-1990-2025's 193 polycells is split at 1993.
.cpy_rows_at_year <- function(
  support,
  map,
  year,
  reporting = NULL,
  mode = c("polity", "area"),
  keep_reporting = FALSE
) {
  mode <- rlang::arg_match(mode)
  valid <- .carbon_support_at_year(support, year) |>
    .cpy_resolve_overlap_rows(
      map,
      year,
      reporting,
      mode,
      keep_reporting = keep_reporting
    )
  const_map <- map[map$rule == "constant_territory", , drop = FALSE]
  constant <- const_map$polity_code[
    !(const_map$polity_code %in% valid$polity_code) &
      !(const_map$target_polity_code %in% valid$polity_code)
  ]
  if (length(constant) == 0L) {
    return(valid)
  }
  roles <- support[["support_role"]] %||% rep("partition", nrow(support))
  injected <- support[
    !(roles %in% "overlap") & support$polity_code %in% constant,
    ,
    drop = FALSE
  ]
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

# Resolve `support_role == "overlap"` rows for `year` using
# `whep::polity_containment` (Policies 12 & 13). Only overlap polities matching
# `reporting` are admitted; for each admitted polity, every transitive container
# (ancestor) and contained member (descendant) is dropped from the partition
# layer so cells are neither lost nor double-claimed. In legacy numeric mode, a
# partition container carrying a distinct active reporting area (e.g. Malaysia
# 131 when Singapore 200 also reports in 1963-1964) is preserved.
.cpy_resolve_overlap_rows <- function(
  valid,
  map,
  year,
  reporting,
  mode,
  keep_reporting = FALSE
) {
  roles <- valid[["support_role"]] %||% rep("partition", nrow(valid))
  is_ov <- roles %in% "overlap"
  if (!any(is_ov)) {
    return(valid)
  }
  part <- valid[!is_ov, , drop = FALSE]
  ov <- valid[is_ov, , drop = FALSE]
  if (is.null(reporting) || length(reporting) == 0L) {
    return(part)
  }
  if (identical(mode, "polity")) {
    admitted <- intersect(unique(ov$polity_code), reporting)
    if (length(admitted) == 0L) {
      return(part)
    }
    drop_part <- union(
      .cpy_containment_relatives(admitted, year, "ancestors"),
      .cpy_containment_relatives(admitted, year, "descendants")
    )
    if (isTRUE(keep_reporting)) {
      drop_part <- setdiff(drop_part, reporting)
    }
  } else {
    ov_pols <- unique(ov$polity_code)
    ov_area <- .cpy_overlap_area_code(ov_pols)
    keep_ov <- !is.na(ov_area) & ov_area %in% reporting
    admitted <- ov_pols[keep_ov]
    if (length(admitted) == 0L) {
      return(part)
    }
    admitted_area <- stats::setNames(ov_area[keep_ov], admitted)
    drop_part <- .cpy_overlap_drop_area(
      admitted,
      admitted_area,
      part,
      map,
      year,
      reporting
    )
  }
  dplyr::bind_rows(
    part[!(part$polity_code %in% drop_part), , drop = FALSE],
    ov[ov$polity_code %in% admitted, , drop = FALSE]
  )
}

# Restrict legacy area-mode overlap admission to upstream-mapped reporting
# polities so synthetic regional/RoW buckets (901-906, 999) are not injected
# over real countries unless explicitly requested in polity-native mode.
.cpy_overlap_area_code <- function(polity_code) {
  xw <- whep::polity_area_crosswalk
  upstream <- unique(xw$polity_code[
    !is.na(xw$polity_code) &
      !is.na(xw$mapping_source) &
      xw$mapping_source == "upstream_map"
  ])
  out <- rep(NA_integer_, length(polity_code))
  keep <- polity_code %in% upstream
  if (any(keep)) {
    out[keep] <- .polity_reporting_area_code(polity_code[keep])
  }
  out
}

.cpy_overlap_drop_area <- function(
  admitted,
  admitted_area,
  part,
  map,
  year,
  reporting
) {
  part_pols <- unique(part$polity_code)
  idx <- match(part_pols, map$polity_code)
  part_target <- dplyr::coalesce(map$target_polity_code[idx], part_pols)
  part_area <- stats::setNames(
    .polity_reporting_area_code(part_target),
    part_pols
  )
  drops <- lapply(admitted, function(pol) {
    rels <- union(
      .cpy_containment_relatives(pol, year, "ancestors"),
      .cpy_containment_relatives(pol, year, "descendants")
    )
    rels <- intersect(rels, part_pols)
    if (length(rels) == 0L) {
      return(character())
    }
    ra <- unname(part_area[rels])
    other_active <- !is.na(ra) &
      ra %in% reporting &
      ra != admitted_area[[pol]]
    rels[!other_active]
  })
  unique(unlist(drops, use.names = FALSE))
}

# Transitive ancestors (containers) or descendants (members) of `seeds` in
# `year` from `whep::polity_containment` (Policy 12).
.cpy_containment_relatives <- function(
  seeds,
  year,
  direction = c("ancestors", "descendants"),
  containment = .containment_edges()
) {
  direction <- rlang::arg_match(direction)
  seeds <- unique(seeds[!is.na(seeds)])
  if (length(seeds) == 0L) {
    return(character())
  }
  edges <- tibble::as_tibble(containment)
  if (
    nrow(edges) == 0L ||
      !all(c("member_code", "container_code") %in% names(edges))
  ) {
    return(character())
  }
  edges <- edges[
    !is.na(edges$member_code) & !is.na(edges$container_code),
    ,
    drop = FALSE
  ]
  if (all(c("start_year", "end_year") %in% names(edges))) {
    yr <- as.integer(year)
    edges <- edges[edges$start_year <= yr & yr < edges$end_year, , drop = FALSE]
  }
  if (nrow(edges) == 0L) {
    return(character())
  }
  adj <- if (identical(direction, "ancestors")) {
    split(edges$container_code, edges$member_code)
  } else {
    split(edges$member_code, edges$container_code)
  }
  adj <- lapply(adj, unique)
  visited <- character()
  frontier <- seeds
  while (length(frontier) > 0L) {
    nxt <- unique(unlist(adj[frontier], use.names = FALSE))
    nxt <- setdiff(nxt, c(visited, seeds))
    if (length(nxt) == 0L) {
      break
    }
    visited <- c(visited, nxt)
    frontier <- nxt
  }
  visited
}

# Declared micro-islands / micro-territories plus unmapped non-territorial
# FAOSTAT codes that legitimately carry zero cells on 0.5-degree grids.
.cpy_micro_island_areas <- function() {
  xw <- whep::polity_area_crosswalk
  unmapped <- xw$area_code[!is.na(xw$area_code) & is.na(xw$polity_code)]
  micro <- c(
    17L,
    42L,
    43L,
    82L,
    94L,
    140L,
    148L,
    160L,
    161L,
    172L,
    218L,
    227L,
    243L,
    258L
  )
  sort(unique(as.integer(c(unmapped, micro))))
}

.cpy_micro_island_polities <- function() {
  xw <- whep::polity_area_crosswalk
  micro_pols <- xw$polity_code[
    !is.na(xw$polity_code) & xw$area_code %in% .cpy_micro_island_areas()
  ]
  pol <- whep::polities
  no_geom <- pol$polity_code[
    is.na(pol$has_geometry) |
      !pol$has_geometry |
      (!is.na(pol$polygon_status) & pol$polygon_status == "unassigned")
  ]
  unique(c(micro_pols, no_geom))
}

# Codes known to be outside their reporting/validity window at `year` (e.g.
# USSR 228 passed in a multi-year vector built at 2020) are excluded from the
# unplaced warning so callers that pool historical codes do not get false
# positives; active or unknown codes still warn loudly.
.cpy_inactive_in_year <- function(codes, year, key_col) {
  yr <- as.integer(year)
  if (identical(key_col, "polity_code")) {
    pol <- whep::polities
    pcode <- as.character(pol$polity_code)
    known <- pcode[!is.na(pcode)]
    jend <- .polity_join_end_year(
      pol$end_year,
      NA_integer_,
      pcode %in% .open_polity_codes()
    )
    active <- pcode[
      !is.na(pcode) &
        !is.na(pol$start_year) &
        !is.na(jend) &
        pol$start_year <= yr &
        yr < jend
    ]
    return(setdiff(intersect(codes, known), active))
  }
  xw <- whep::polity_area_crosswalk
  mapped <- xw[
    !is.na(xw$area_code) &
      !is.na(xw$polity_code) &
      !is.na(xw$map_year_start) &
      !is.na(xw$map_year_end),
    ,
    drop = FALSE
  ]
  known <- unique(as.integer(mapped$area_code))
  max_end <- max(mapped$map_year_end, na.rm = TRUE)
  in_window <- if (yr >= 1961L) {
    mapped$map_year_start <= yr &
      (yr <= mapped$map_year_end |
        (mapped$map_year_end >= max_end & yr <= mapped$polity_end_year))
  } else {
    mapped$polity_start_year <= yr & yr < mapped$polity_end_year
  }
  active <- unique(as.integer(mapped$area_code[in_window]))
  setdiff(intersect(as.integer(codes), known), active)
}

.cpy_warn_unplaced <- function(out, reporting, year, key_col) {
  if (is.null(reporting) || length(reporting) == 0L) {
    return(invisible(NULL))
  }
  present <- unique(out[[key_col]])
  exempt <- if (identical(key_col, "polity_code")) {
    .cpy_micro_island_polities()
  } else {
    .cpy_micro_island_areas()
  }
  candidates <- setdiff(reporting[!is.na(reporting)], c(present, exempt))
  if (length(candidates) == 0L) {
    return(invisible(NULL))
  }
  inactive <- .cpy_inactive_in_year(candidates, year, key_col)
  missing <- sort(unique(setdiff(candidates, inactive)))
  if (length(missing) == 0L) {
    return(invisible(NULL))
  }
  shown <- utils::head(missing, 20L)
  more <- length(missing) - length(shown)
  suffix <- if (more > 0L) paste0(" (and ", more, " more)") else ""
  msg <- if (identical(key_col, "polity_code")) {
    "{length(missing)} reporting polit{?y/ies} received zero cells in {year}."
  } else {
    "{length(missing)} reporting area{?s} received zero cells in {year}."
  }
  cli::cli_warn(
    c(
      msg,
      x = "Unplaced {.field {key_col}}: {.val {shown}}{suffix}.",
      i = "Check {.code polycell_support} coverage or {.code polity_area_crosswalk}
           windows for {year}."
    ),
    class = "whep_cell_polity_unplaced",
    unplaced = missing
  )
  invisible(NULL)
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
  if (any(!is.finite(rows$land_area_ha)) || any(rows$land_area_ha < 0)) {
    cli::cli_abort(
      "{.field polycell_support$land_area_ha} must be finite, non-negative and
       non-missing."
    )
  }
  n <- nrow(rows)
  if (n == 0L) {
    out <- tibble::as_tibble(rows)
    out$no_data <- logical(0L)
    out$overlap <- logical(0L)
    out$container <- logical(0L)
    out$removed_frac <- numeric(0L)
    out$removed <- logical(0L)
    out$removed_reason <- character(0L)
    return(whep_carry_access(out, rows))
  }
  has_filter <- !is.null(reporting)
  key_vec <- rows[[key_col]]
  no_data <- is.na(key_vec) | (has_filter & !(key_vec %in% reporting))

  dt <- data.table::data.table(
    lon = rows$lon,
    lat = rows$lat,
    polity_area_ha = rows$polity_area_ha,
    cell_area_ha = rows$cell_area_ha
  )
  tol_mult <- 1 + .cpy_overlap_tolerance()
  dt[,
    c("sum_pa", "first_ca") := list(
      sum(polity_area_ha),
      data.table::first(cell_area_ha)
    ),
    by = c("lon", "lat")
  ]
  overlap <- dt[["sum_pa"]] > dt[["first_ca"]] * tol_mult

  container <- rep(FALSE, n)
  is_cf <- !is.na(rows$polity_rule) & rows$polity_rule == "contained_fold"
  if (any(is_cf)) {
    non_cf_kept <- which(!is_cf & !no_data & !is.na(key_vec))
    cf_idx <- which(is_cf & !is.na(key_vec))
    if (length(non_cf_kept) > 0L && length(cf_idx) > 0L) {
      kept_sig <- paste(
        rows$lon[non_cf_kept],
        rows$lat[non_cf_kept],
        key_vec[non_cf_kept],
        sep = "\r"
      )
      cf_sig <- paste(
        rows$lon[cf_idx],
        rows$lat[cf_idx],
        key_vec[cf_idx],
        sep = "\r"
      )
      container[cf_idx] <- cf_sig %in% kept_sig
    }
  }

  removed_frac <- rep(0, n)
  removable <- !is.na(overlap) & overlap & (no_data | container)
  if (any(removable)) {
    data.table::set(dt, j = "row_id", value = seq_len(n))
    data.table::set(dt, j = "rem_flag", value = removable)
    ov_cells <- unique(dt[removable, c("lon", "lat"), with = FALSE])
    sub_dt <- dt[ov_cells, on = c("lon", "lat"), nomatch = NULL]
    sub_dt[,
      "rf" := .carbon_duplicate_frac(
        polity_area_ha,
        cell_area_ha,
        .SD[["rem_flag"]]
      ),
      by = c("lon", "lat")
    ]
    removed_frac[sub_dt[["row_id"]]] <- sub_dt[["rf"]]
  }

  removed <- removed_frac > 0
  removed_reason <- rep(NA_character_, n)
  if (any(removed)) {
    rem_idx <- which(removed)
    removed_reason[rem_idx] <- ifelse(
      is.na(key_vec[rem_idx]),
      missing_reason,
      ifelse(no_data[rem_idx], "no_national_data", "duplicates_container")
    )
  }

  out <- tibble::as_tibble(rows)
  out$no_data <- no_data
  out$overlap <- overlap
  out$container <- container
  out$removed_frac <- removed_frac
  out$removed <- removed
  out$removed_reason <- removed_reason
  whep_carry_access(out, rows)
}

# The land share over the land the cell keeps. The denominator includes the
# land of kept rows with no area code, so an unkeyable polity's hectares are
# never handed to its neighbour; those rows then leave the table.
.cpy_shares <- function(rows, area_key) {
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
  if (nrow(rows) == 0L) {
    empty <- tibble::tibble(
      lon = numeric(0L),
      lat = numeric(0L),
      area_code = integer(0L),
      polity_frac = numeric(0L),
      cell_area_ha = numeric(0L),
      cell_area_frac = numeric(0L),
      grid_area_code = character(0L),
      polity_rule = character(0L),
      method_cell_polity = character(0L)
    )
    return(whep_carry_access(dplyr::select(empty, dplyr::all_of(keep)), rows))
  }
  dt <- data.table::data.table(
    lon = rows$lon,
    lat = rows$lat,
    area_code = rows$area_code,
    grid_area_code = rows$grid_area_code,
    polity_rule = rows$polity_rule,
    land_area_ha = rows$land_area_ha * (1 - rows$removed_frac),
    removed_frac = rows$removed_frac
  )
  dt[, "denominator" := sum(land_area_ha), by = c("lon", "lat")]
  dt <- dt[
    dt[["removed_frac"]] < 1 &
      !is.na(dt[["area_code"]]) &
      dt[["denominator"]] > 0
  ]
  if (nrow(dt) == 0L) {
    return(.cpy_shares(rows[0L, , drop = FALSE], area_key))
  }
  key_cols <- c("lon", "lat", "area_code")
  dup <- duplicated(dt, by = key_cols) |
    duplicated(dt, by = key_cols, fromLast = TRUE)
  if (any(dup)) {
    data.table::set(dt, j = "row_ord", value = seq_len(nrow(dt)))
    dup_agg <- tibble::as_tibble(dt[dup]) |>
      dplyr::summarise(
        land_ha = sum(.data$land_area_ha),
        denominator = dplyr::first(.data$denominator),
        grid_area_code = paste(
          sort(unique(.data$grid_area_code)),
          collapse = "+"
        ),
        polity_rule = paste(sort(unique(.data$polity_rule)), collapse = "+"),
        row_ord = dplyr::first(.data$row_ord),
        .by = c("lon", "lat", "area_code")
      )
    uniq_dt <- dt[!dup]
    uniq_tbl <- tibble::tibble(
      lon = uniq_dt[["lon"]],
      lat = uniq_dt[["lat"]],
      area_code = uniq_dt[["area_code"]],
      land_ha = uniq_dt[["land_area_ha"]],
      denominator = uniq_dt[["denominator"]],
      grid_area_code = as.character(uniq_dt[["grid_area_code"]]),
      polity_rule = as.character(uniq_dt[["polity_rule"]]),
      row_ord = uniq_dt[["row_ord"]]
    )
    res <- dplyr::bind_rows(uniq_tbl, dup_agg)
    res <- res[order(res$row_ord), , drop = FALSE]
  } else {
    res <- tibble::tibble(
      lon = dt[["lon"]],
      lat = dt[["lat"]],
      area_code = dt[["area_code"]],
      land_ha = dt[["land_area_ha"]],
      denominator = dt[["denominator"]],
      grid_area_code = as.character(dt[["grid_area_code"]]),
      polity_rule = as.character(dt[["polity_rule"]])
    )
  }
  polity_frac <- res$land_ha / res$denominator
  out <- tibble::tibble(
    lon = res$lon,
    lat = res$lat,
    area_code = res$area_code,
    polity_frac = polity_frac,
    cell_area_ha = .cell_area_ha_lat(res$lat),
    cell_area_frac = polity_frac,
    grid_area_code = res$grid_area_code,
    polity_rule = res$polity_rule,
    method_cell_polity = rep("year_aware", nrow(res))
  )
  whep_carry_access(dplyr::select(out, dplyr::all_of(keep)), rows)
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
  n <- length(polity_code)
  if (n == 0L) {
    return(character(0L))
  }
  from <- as.integer(from)
  to <- as.integer(to)
  map_idx <- .build_key_groups(as.character(map$polity_code))
  gid <- match(as.character(polity_code), map_idx$u)
  matched <- which(!is.na(gid))
  out <- rep(NA_character_, n)
  if (length(matched) == 0L) {
    return(out)
  }
  m_start <- map$start_year
  m_end <- map$end_year
  m_target <- map$target_polity_code
  for (i in matched) {
    fi <- from[i]
    ti <- to[i]
    if (is.na(fi) || is.na(ti) || !(fi < ti)) {
      next
    }
    cand <- map_idx$grp[[gid[i]]]
    hit <- cand[which(fi >= m_start[cand] & ti <= m_end[cand])]
    if (length(hit) > 1L) {
      cli::cli_abort(
        "Two rows of {.file polity_cell_support_map.csv} cover
         {.val {polity_code[[i]]}} in the same year."
      )
    }
    if (length(hit) == 1L) {
      out[i] <- m_target[hit]
    }
  }
  out
}

# Polity-native year-aware cell support: applies the three recorded rules
# (`aggregate_member`, `contained_fold`, `constant_territory`) directly in
# `polity_code` space via `target_polity_code`, without requiring or rounding
# through integer `area_code`.
.cell_polity_support_polity <- function(
  support,
  year,
  reporting_polities = NULL,
  active_polities = NULL,
  containment_overlap = c("abort", "carve_children")
) {
  containment_overlap <- rlang::arg_match(containment_overlap)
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
  carve <- identical(containment_overlap, "carve_children")
  if (!carve) {
    if (!is.null(reporting_polities)) {
      .assert_no_containment_overlap(reporting_polities, year = yr)
    }
    if (!is.null(active)) {
      .assert_no_containment_overlap(active, year = yr)
    }
    overlaps <- .pcd_overlaps_empty()
  } else {
    overlaps <- .pcd_scan_year(
      unique(c(reporting_polities, active)),
      yr,
      .pcd_check_containment(.containment_edges())
    )
  }
  wanted <- reporting_polities %||% active
  map <- .cpy_active_map(.cell_polity_support_map(), yr)
  rows <- support |>
    .cpy_rows_at_year(
      map,
      yr,
      reporting = wanted,
      mode = "polity",
      keep_reporting = carve
    ) |>
    .cpy_key_polity(map, yr)
  if (!is.null(active)) {
    rows <- rows[rows$polity_code %in% active, , drop = FALSE]
  }
  carved_summary <- NULL
  if (carve) {
    carved <- .pcd_carve_cell_rows(rows, overlaps, "polity_code", yr)
    rows <- carved$rows
    carved_summary <- carved$summary
    .pcd_warn_carved(overlaps, carved$summary, carved$n_cells, yr)
  }
  rows <- .cpy_mark_removed_polity(rows, wanted)
  out <- .cpy_shares_polity(rows) |>
    whep_carry_access(rows, support)
  if (carve) {
    out$method_containment_overlap <- "carve_children"
    attr(out, "containment_carved") <- whep_carry_access(
      carved_summary,
      rows,
      support
    )
  }
  attr(out, "deduplicated") <- whep_carry_access(
    .cpy_removed_polity(rows),
    rows,
    support
  )
  attr(out, "overlap_kept") <- whep_carry_access(
    .cpy_overlap_kept_polity(rows),
    rows,
    support
  )
  .cpy_inform(rows, yr)
  .cpy_warn_unplaced(out, wanted, yr, "polity_code")
  out
}

.cpy_check_polity_args <- function(year, reporting_polities) {
  if (!.cpy_valid_year(year)) {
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
  if (nrow(rows) == 0L) {
    empty <- tibble::tibble(
      lon = numeric(0L),
      lat = numeric(0L),
      polity_code = character(0L),
      year = integer(0L),
      polity_frac = numeric(0L),
      cell_area_ha = numeric(0L),
      cell_area_frac = numeric(0L),
      polity_rule = character(0L),
      method_cell_polity = character(0L)
    )
    return(whep_carry_access(empty, rows))
  }
  dt <- data.table::data.table(
    lon = rows$lon,
    lat = rows$lat,
    polity_code = rows$polity_code,
    year = rows$year,
    polity_rule = rows$polity_rule,
    land_area_ha = rows$land_area_ha * (1 - rows$removed_frac),
    removed_frac = rows$removed_frac
  )
  dt[, "denominator" := sum(land_area_ha), by = c("lon", "lat")]
  dt <- dt[
    dt[["removed_frac"]] < 1 &
      !is.na(dt[["polity_code"]]) &
      dt[["denominator"]] > 0
  ]
  if (nrow(dt) == 0L) {
    return(.cpy_shares_polity(rows[0L, , drop = FALSE]))
  }
  key_cols <- c("lon", "lat", "polity_code", "year")
  dup <- duplicated(dt, by = key_cols) |
    duplicated(dt, by = key_cols, fromLast = TRUE)
  if (any(dup)) {
    data.table::set(dt, j = "row_ord", value = seq_len(nrow(dt)))
    dup_dt <- dt[dup]
    dup_agg <- dup_dt[,
      list(
        land_area_ha = sum(land_area_ha),
        denominator = data.table::first(.SD[["denominator"]]),
        polity_rule = paste(
          sort(unique(.SD[["polity_rule"]])),
          collapse = "+"
        ),
        row_ord = data.table::first(.SD[["row_ord"]])
      ),
      by = c("lon", "lat", "polity_code", "year")
    ]
    uniq_dt <- dt[
      !dup,
      c(
        "lon",
        "lat",
        "polity_code",
        "year",
        "land_area_ha",
        "denominator",
        "polity_rule",
        "row_ord"
      ),
      with = FALSE
    ]
    dt <- data.table::rbindlist(list(uniq_dt, dup_agg), use.names = TRUE)
    data.table::setorderv(dt, "row_ord")
  }
  polity_frac <- dt[["land_area_ha"]] / dt[["denominator"]]
  out <- tibble::tibble(
    lon = dt[["lon"]],
    lat = dt[["lat"]],
    polity_code = dt[["polity_code"]],
    year = dt[["year"]],
    polity_frac = polity_frac,
    cell_area_ha = .cell_area_ha_lat(dt[["lat"]]),
    cell_area_frac = polity_frac,
    polity_rule = as.character(dt[["polity_rule"]]),
    method_cell_polity = rep("year_aware", nrow(dt))
  )
  whep_carry_access(out, rows)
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
  keep <- !is.na(rows$overlap) & rows$overlap & !rows$no_data & !rows$container
  sub <- rows[keep, , drop = FALSE]
  if (nrow(sub) == 0L) {
    return(tibble::tibble(
      source_polity_code = character(0L),
      polity_code = character(0L),
      year = integer(0L),
      cells = integer(0L),
      land_area_ha = numeric(0L)
    ))
  }
  dt <- data.table::data.table(
    lon = sub$lon,
    lat = sub$lat,
    polity_code = sub$polity_code
  )
  dt[, "n_kept" := data.table::uniqueN(polity_code), by = c("lon", "lat")]
  sub[dt[["n_kept"]] > 1L, , drop = FALSE] |>
    dplyr::summarise(
      cells = dplyr::n_distinct(.data$lon, .data$lat),
      land_area_ha = sum(.data$land_area_ha),
      .by = c("source_polity_code", "polity_code", "year")
    ) |>
    dplyr::arrange(dplyr::desc(.data$land_area_ha))
}
