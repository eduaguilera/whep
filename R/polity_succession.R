# -- Dissolved-federation successor closure ------------------------------------

# A dissolved federation (USSR, Czechoslovakia, Yugoslav SFR) carries no
# present-day ISO3 code, so any lookup keyed on present-day ISO3 -- LUH2 land
# use among them -- cannot reach its territory at all. The polities database
# publishes the dissolution relation as `successor`, so the territory is
# recoverable as the union of the states that replaced it. The walk has to be
# transitive: the Yugoslav SFR reaches Serbia only through the 1992-2006
# Serbia-and-Montenegro union, three hops down.
#
# `available_iso3` is the ISO3 vocabulary the caller can actually resolve, and a
# branch stops as soon as it lands inside it, so no successor is expanded past
# the point where it becomes reachable.
.successor_iso3_map <- function(
  polity_codes,
  available_iso3,
  max_depth = 12L,
  reused_iso3_policy = c("stop_at_iso3", "descend_partition")
) {
  reused_iso3_policy <- rlang::arg_match(reused_iso3_policy)
  iso3 <- .polity_iso3_lookup()
  purrr::map(
    .successor_stop_map(
      polity_codes,
      available_iso3,
      max_depth = max_depth,
      reused_iso3_policy = reused_iso3_policy
    ),
    \(nodes) sort(unique(unname(iso3[nodes])))
  )
}

# The same walk, reporting the POLITIES it stopped on rather than their ISO3
# codes. The ISO3 map above is one lookup away from this, and the stop nodes are
# what a caller needs to ask whether a stop under-reaches -- see
# `.successor_code_reuse()`, which the ISO3 codes alone cannot answer because
# the parent and the part it stands for carry the same code.
#
# `reused_iso3_policy` controls what happens when the frontier hits a polity
# that reuses one of its own direct successors' ISO3 codes (#933):
# - `"stop_at_iso3"` (default): legacy behavior, stop as soon as the node's
#   ISO3 is in `available_iso3`.
# - `"descend_partition"`: expand reused-ISO3 partition nodes into their direct
#   successors instead of stopping on the parent.
.successor_stop_map <- function(
  polity_codes,
  available_iso3,
  max_depth = 12L,
  reused_iso3_policy = c("stop_at_iso3", "descend_partition")
) {
  reused_iso3_policy <- rlang::arg_match(reused_iso3_policy)
  edges <- .polity_successor_edges()
  iso3 <- .polity_iso3_lookup()
  reused_nodes <- if (reused_iso3_policy == "descend_partition") {
    .ri3_reused_nodes(edges, iso3)
  } else {
    character(0)
  }
  polity_codes <- unique(polity_codes[!is.na(polity_codes)])
  purrr::map(
    rlang::set_names(polity_codes),
    \(code) {
      .walk_successor_nodes(
        code,
        edges,
        iso3,
        available_iso3,
        max_depth,
        reused_nodes = reused_nodes
      )
    }
  )
}

.walk_successor_nodes <- function(
  polity_code,
  edges,
  iso3,
  available_iso3,
  max_depth,
  reused_nodes = character(0)
) {
  .ri3_walk_trace(
    polity_code = polity_code,
    edges = edges,
    iso3 = iso3,
    available_iso3 = available_iso3,
    max_depth = max_depth,
    reused_nodes = reused_nodes
  )$found
}

.ri3_walk_trace <- function(
  polity_code,
  edges,
  iso3,
  available_iso3,
  max_depth,
  reused_nodes = character(0)
) {
  frontier <- polity_code
  seen <- character(0)
  found <- character(0)
  unreached_leaves <- character(0)
  depth <- 0L
  while (length(frontier) > 0L && depth < max_depth) {
    frontier <- setdiff(frontier, seen)
    if (length(frontier) == 0L) {
      break
    }
    seen <- c(seen, frontier)
    reached <- unname(iso3[frontier])
    in_vocab <- !is.na(reached) & reached %in% available_iso3
    descend <- frontier %in% reused_nodes
    resolved <- in_vocab & !descend
    found <- c(found, frontier[resolved])
    expand_nodes <- frontier[!resolved]
    next_lists <- edges[expand_nodes]
    no_edges <- lengths(next_lists) == 0L
    if (any(no_edges)) {
      unreached_leaves <- c(unreached_leaves, expand_nodes[no_edges])
    }
    frontier <- unique(unlist(next_lists, use.names = FALSE))
    depth <- depth + 1L
  }
  list(
    found = sort(unique(found)),
    unreached_leaves = sort(unique(unreached_leaves))
  )
}

# The FULL transitive descendant closure of each polity, with no stop rule.
#
# `.successor_stop_map()` answers "which ISO3 codes can stand in for this
# polity", so it stops a branch as soon as it lands in the caller's vocabulary,
# and that is right for a substitution. A DOUBLE-COUNT check needs the
# opposite: every polity describing ground inside the ancestor's, however many
# hops down and whether or not it is separately reachable. `read_population()`
# uses it to see that a 1961 row for the USSR and a 1961 row for Russia are the
# same ground under two area codes, which a `(year, area_code)` anti-join
# cannot (whep#939).
#
# The relation is acyclic in the shipped snapshot -- no polity is its own
# descendant and no pair is mutually ancestral -- and `setdiff()` against
# `seen` terminates the walk regardless, so a future cycle costs a truncated
# closure rather than a hang.
.polity_descendant_map <- function(polity_codes, max_depth = 40L) {
  edges <- .polity_successor_edges()
  polity_codes <- unique(polity_codes[!is.na(polity_codes)])
  purrr::map(
    rlang::set_names(polity_codes),
    \(code) {
      frontier <- unique(unlist(edges[code], use.names = FALSE))
      seen <- character(0)
      depth <- 0L
      while (length(frontier) > 0L && depth < max_depth) {
        frontier <- setdiff(frontier, seen)
        seen <- c(seen, frontier)
        frontier <- unique(unlist(edges[frontier], use.names = FALSE))
        depth <- depth + 1L
      }
      sort(setdiff(unique(seen), code))
    }
  )
}

# WHERE THE STOP RULE UNDER-REACHES, censused rather than remembered (#863).
#
# Stopping on the first available ISO3 assumes a polity's `iso3_code` is
# COEXTENSIVE with its territory. For ten polities in the shipped snapshot it is
# not: upstream publishes a PARTITION in which the parent keeps the ISO3 of one
# of its parts, so the parent is reachable, the walk stops there, and the other
# parts are never seen. `SRB-2006-2008` is "Serbia (including Kosovo)" carrying
# `SRB`; `SUD-1956-2011` is Sudan-with-South-Sudan carrying `SDN`;
# `PAK-1949-1971` is Pakistan-with-East-Pakistan carrying `PAK`.
#
# This is NOT a missing edge -- `SRB-2006-2008` publishes both `SRB-2008-2025`
# and `KOS-2008-2025` -- and one more hop does not repair it either, because the
# ISO3 sum then double-counts nothing but still misses any part whose code the
# consumer's vocabulary lacks. So this REPORTS the shape and repairs nothing:
# whether a walk should descend past such a node is a methodological choice with
# different answers for land (a territorial union) and for a population
# denominator (a partition of the source's own geography). See the note at the
# top of `R/population_reach.R`.
#
# A temporal continuation is excluded by construction: a period succeeded only
# by later periods of the same state has no part carrying a DIFFERENT code, so
# nothing is out of reach.
.successor_code_reuse <- function() {
  .ri3_code_reuse_table(.polity_successor_edges(), .polity_iso3_lookup())
}

.ri3_code_reuse_table <- function(edges, iso3) {
  own <- unname(iso3[names(edges)])
  missed <- purrr::map2(
    own,
    edges,
    \(code, parts) {
      part_iso3 <- unname(iso3[parts])
      part_iso3 <- part_iso3[!is.na(part_iso3)]
      if (is.na(code) || !(code %in% part_iso3)) {
        return(character(0))
      }
      sort(setdiff(part_iso3, code))
    }
  )
  keep <- lengths(missed) > 0L
  tibble::tibble(
    polity_code = names(edges)[keep],
    iso3_code = own[keep],
    iso3_not_reached = purrr::map_chr(missed[keep], paste, collapse = "; ")
  )
}

.ri3_reused_nodes <- function(edges, iso3) {
  .ri3_code_reuse_table(edges, iso3)$polity_code
}

# The polity a FAOSTAT-routed part stands for in the succession relation, in
# the given year; every other code is returned unchanged.
#
# whep-polities d45990a3 routes some FAOSTAT areas to a part of their country
# (`map_match_route == "manual-territory"`): Serbia without Kosovo
# `SRB-XK-2006-2008`, West Pakistan `PAK-WP-1949-1971`, the Israeli statistics
# area `ISR-RA-1967-2025`, and others. Upstream publishes those parts with no
# successor or predecessor, so a walk over `successor` cannot see that Serbia's
# 1970 back-cast row lies inside the Yugoslav SFR. The containment edge does
# say which polity each part sits inside, and in which years, so the part
# takes that container's place in the lineage (#1306). The lineage itself is
# asked of upstream in whep-polities#740; this bridge can go once it lands.
.routed_part_container <- function(polity_codes, years) {
  edges <- .routed_part_edges()
  # A back-cast year lies outside every edge of the part (Serbia's 1970 row on
  # `SRB-XK-2006-2008`), so the nearest edge in time answers, the same
  # nearest-period reading `add_polity_code()` gives that row.
  hit <- tibble::tibble(
    row = seq_along(polity_codes),
    member_code = polity_codes,
    year = as.integer(years)
  ) |>
    dplyr::inner_join(
      edges,
      by = "member_code",
      relationship = "many-to-many"
    ) |>
    dplyr::mutate(
      distance = pmax(
        .data$start_year - .data$year,
        .data$year - (.data$end_year - 1L),
        0L
      )
    ) |>
    dplyr::arrange(.data$row, .data$distance, .data$start_year) |>
    dplyr::distinct(.data$row, .keep_all = TRUE)
  out <- polity_codes
  out[hit$row] <- hit$container_code
  out
}

# The containment edges of the FAOSTAT-routed parts described above.
.routed_part_edges <- function() {
  routed <- polity_area_crosswalk$polity_code[
    polity_area_crosswalk$map_match_route %in% "manual-territory"
  ]
  tibble::as_tibble(polity_containment) |>
    dplyr::filter(.data$member_code %in% routed) |>
    dplyr::select("member_code", "container_code", "start_year", "end_year")
}

.polity_successor_edges <- function() {
  successors <- stringr::str_split(polities$successor, ";\\s*")
  successors <- purrr::map(
    successors,
    \(codes) codes[!is.na(codes) & codes != ""]
  )
  rlang::set_names(successors, polities$polity_code)
}

.polity_iso3_lookup <- function() {
  rlang::set_names(polities$iso3_code, polities$polity_code)
}
