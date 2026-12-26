#' Resolve a national row onto the polity its grid support carries that year
#'
#' @description
#' The national tables and the cell support are keyed on **different polity
#' vintages**. A 1961 harvested-area row is keyed `area_code` 185, whose
#' reporting polity is `RUS-1991-2014`; a year-aware read of the polycell
#' support holds `F228-1945-1991` (the USSR) in 1961 and no Russian polity at
#' all. The row then matches no cell and
#' `build_gridded_landuse()`'s missing-reporter guard drops its whole national
#' total.
#'
#' This is the **national-side lineage step**: for every `(area_code, year)` it
#' walks the `predecessor` edges of [polities] from the row's reporting polity
#' back to the polity the supplied `support` actually carries in that year, and
#' records which rule answered. It moves no value and allocates nothing --
#' splitting a predecessor's cells between its successors is the consumer's
#' job, and this function only says **which polity's cells** a row belongs on.
#'
#' Measured on the live `polycell_support` pin (`20260907T111653Z-e654d`) and
#' the `spatialize-country-areas` pin, over the 1961 crop tables: 27 of 194
#' reporting areas carry 164.2 Mha of harvested area (17.2% of the world) that
#' a year-aware support cannot place. Under `basis = "historical_polity"` the
#' lineage places 21 of them, 156.5 Mha, leaving a 7.7 Mha (0.81%) residue
#' that is **not** a lineage failure: 0.13 Mha is four Rest-of-region
#' reporting buckets, which are aggregate polities the support excludes by
#' construction under either vintage, and 7.6 Mha is Viet Nam and Yemen. Their
#' reporting polities are the aggregates `F237-1954-1975` and
#' `F249-1918-1990`, which the support carries no cell for and which no polity
#' names as its `predecessor`, so no walk reaches the polities that do hold
#' the ground (North and South Vietnam; the Mutawakkilite Kingdom and Aden)
#' and this function leaves them unresolved. The level-0 grid places them
#' instead from the recorded rows of `polity_cell_support_map.csv`, which key
#' those polities' cells on 237 and 249 and put Yemen on its modern cells in
#' 1962-1989 (whep#1317).
#'
#' @section Which vintage binds is a choice, not a fact:
#' Two bases are defensible and they differ numerically, so `basis` selects
#' between them and the answer is stamped on every row in
#' `method_polity_lineage`. They are alternatives, never a silent fallback.
#'
#' \describe{
#'   \item{`"historical_polity"`}{The default and the more rigorous. A row is
#'     understood as a share of the entity that reported in that year -- the
#'     FAOSTAT back-series is a modern-territory reconstruction of it -- and is
#'     placed on that entity's cells. Conserves every national total against a
#'     year-aware support; leaves the successor's share of the predecessor's
#'     cells for the consumer to decide.}
#'   \item{`"constant_territory"`}{The row keeps its reporting polity, i.e.
#'     modern borders wherever a territory changed. Simpler, and what a
#'     present-day snapshot support does implicitly, but it keeps the
#'     attribution error at every succession: 164.2 Mha of 1961 harvested area
#'     has no cell to land on.}
#' }
#'
#' @section The support is an input, and its supply is asserted:
#' `support` is required and is checked for rows covering every year in
#' `national`, because a lineage resolved against [polities] alone can be
#' confidently wrong. `polities` carries two overlapping Yugoslav intervals,
#' `F248-1920-1991` and `F248-1947-1991`, and the published support emitted
#' only the second: a walk that consulted the edges alone would answer
#' `F248-1920-1991`, satisfy every totals check, and still find no cell. An
#' edgeless `polities` is refused for the same reason -- it would return every
#' anchor unchanged and reconcile perfectly.
#'
#' @param national A tibble of national rows with at least `area_code` and
#'   `year`. Any other column is carried through untouched; no row is added,
#'   dropped or reordered.
#' @param support A tibble of the polity intervals the spatial support actually
#'   holds cells for, with `polity_code`, `start_year` and `end_year`.
#'   `start_year` is inclusive and `end_year` exclusive, the [polities]
#'   convention. `read_polycell_support()` returns a superset of these columns.
#' @param basis Which polity vintage binds a row, `"historical_polity"`
#'   (default) or `"constant_territory"`. See *Which vintage binds is a
#'   choice, not a fact*.
#' @param polities The polity table carrying the `predecessor` edges the walk
#'   follows; defaults to [polities]. Supplied as an argument so a caller can
#'   pin a vintage rather than inherit whichever one the package ships.
#'
#' @return `national` with three columns added: `lineage_polity_code`, the
#'   polity whose cells the row belongs on, `lineage_polity_name`, and
#'   `method_polity_lineage`, one of `"anchor"` (the reporting polity is
#'   itself carried at that year), `"predecessor"` (a predecessor is),
#'   `"sibling_interval"` (a different interval of the polity the walk landed
#'   on is -- the support and `polities` disagree about the interval; an
#'   interval that succeeded the polity the walk reached is a different
#'   country and is never taken), `"aggregate"` (an aggregate reporting union
#'   whose `successor` list names a polity on the walk is, e.g.
#'   Belgium-Luxembourg for Belgium before 2000), `"constant_territory"`, or
#'   `"unresolved"`. An unresolved row keeps `NA`
#'   rather than being dropped, so the gap stays visible, and is warned about
#'   with condition class `whep_lineage_unresolved`.
#'
#' @export
#'
#' @examples
#' national <- tibble::tribble(
#'   ~area_code, ~year, ~harvested_area_ha,
#'          185, 1961L,           85049155,
#'          185, 2015L,           45000000
#' )
#' support <- tibble::tribble(
#'   ~polity_code, ~start_year, ~end_year,
#'   "F228-1945-1991",      1945L,     1991L,
#'   "RUS-2014-2025",       2014L,     2025L
#' )
#' resolve_polity_lineage(national, support)
resolve_polity_lineage <- function(
  national,
  support,
  basis = c("historical_polity", "constant_territory"),
  polities = whep::polities
) {
  basis <- rlang::arg_match(basis)
  .check_columns(national, c("area_code", "year"), "national")
  .check_columns(
    support,
    c("polity_code", "start_year", "end_year"),
    "support"
  )
  years <- sort(unique(as.integer(national$year)))
  .check_lineage_support(support, years)
  polities_orig <- polities
  columns <- as.list(polities)
  is_geometry <- purrr::map_lgl(columns, \(col) inherits(col, "sfc")) |
    names(columns) %in% attr(polities, "sf_column")
  polities <- tibble::as_tibble(columns[!is_geometry])
  .check_lineage_edges(polities, basis)

  pairs <- .lineage_anchor_pairs(national)
  resolved <- if (basis == "constant_territory") {
    tibble::new_tibble(
      list(
        pair_id = pairs$pair_id,
        area_code = pairs$area_code,
        year = pairs$year,
        lineage_polity_code = pairs$code,
        method_polity_lineage = data.table::fifelse(
          is.na(pairs$code),
          "unresolved",
          "constant_territory"
        )
      ),
      nrow = nrow(pairs)
    )
  } else {
    .lineage_walk(pairs, support, polities)
  }
  out <- .lineage_attach(national, resolved, polities)
  whep_carry_access(out, national, support, polities_orig)
}

# --- Private helpers ----------------------------------------------------------

# An empty support is not a support. Without this the function would answer
# every row "unresolved" and look like a lineage that found nothing, which is
# indistinguishable from a lineage that was never given anything to find --
# the shape a zero-filled optional layer already produced once in this package.
.check_lineage_support <- function(support, years) {
  if (nrow(support) == 0L) {
    cli::cli_abort(
      c(
        "{.arg support} holds no polity interval.",
        x = "A lineage resolved against an empty support cannot distinguish
             a polity the grid does not carry from a grid that carries
             nothing.",
        i = "Pass the intervals the spatial support really holds, e.g.
             {.fun read_polycell_support}."
      ),
      class = "whep_lineage_support_empty"
    )
  }
  iv <- unique(data.table::data.table(
    .s = support$start_year,
    .e = support$end_year
  ))
  u_s <- iv[[".s"]]
  u_e <- iv[[".e"]]
  covered <- vapply(
    years,
    function(yr) any(!is.na(u_s) & !is.na(u_e) & u_s <= yr & u_e > yr),
    logical(1L)
  )
  if (all(covered)) {
    return(invisible(NULL))
  }
  gaps <- years[!covered]
  cli::cli_abort(
    c(
      "{.arg support} carries no polity interval covering
       {length(gaps)} of the {length(years)} year{?s} in {.arg national}.",
      x = "Uncovered: {.val {gaps}}.",
      i = "Every row in those years would resolve to {.val {NA}}, which reads
           as a lineage gap rather than as a support that was never supplied."
    ),
    class = "whep_lineage_support_year"
  )
}

# The `predecessor` edges are the walk's only input. A `polities` table without
# them returns every anchor unchanged and reconciles perfectly -- an invariant
# that holds by construction cannot detect the missing input, so the input is
# asserted instead.
.check_lineage_edges <- function(polities, basis) {
  .check_columns(
    polities,
    c("polity_code", "polity_name", "start_year", "end_year", "predecessor"),
    "polities"
  )
  if (basis == "constant_territory") {
    return(invisible(NULL))
  }
  n_edges <- sum(!is.na(polities$predecessor))
  if (n_edges > 0L) {
    return(invisible(NULL))
  }
  cli::cli_abort(
    c(
      "{.arg polities} carries no {.field predecessor} edge.",
      x = "With no edge the walk returns every reporting polity unchanged,
           which is {.code basis = \"constant_territory\"} under another
           name.",
      i = "Rebuild the polity tables, or ask for
           {.code basis = \"constant_territory\"} explicitly."
    ),
    class = "whep_lineage_no_edges"
  )
}

# The distinct (area_code, year) pairs and the reporting polity each resolves
# to. Resolved on the pairs rather than the rows: a national table is millions
# of rows over a few thousand pairs, and the answer is a property of the pair.
.lineage_anchor_pairs <- function(national) {
  dt <- unique(data.table::data.table(
    area_code = as.integer(national$area_code),
    year = as.integer(national$year)
  ))
  data.table::setDF(dt)
  attr(dt, ".internal.selfref") <- NULL
  pairs <- tibble::new_tibble(dt, nrow = nrow(dt)) |>
    .add_reporting_polity_columns()
  tibble::new_tibble(
    list(
      pair_id = seq_len(nrow(pairs)),
      area_code = pairs$area_code,
      year = pairs$year,
      code = pairs$reporting_polity_code
    ),
    nrow = nrow(pairs)
  )
}

# Breadth-first over the `predecessor` edges. A `while` rather than a map: the
# frontier is the whole vector of unresolved pairs at one depth, so each pass
# is vectorised and only the depth is iterated.
.lineage_walk <- function(pairs, support, polities) {
  n_pairs <- nrow(pairs)
  frontier <- tibble::new_tibble(
    list(
      pair_id = pairs$pair_id,
      year = pairs$year,
      code = pairs$code,
      depth = rep.int(0L, n_pairs),
      path = rep.int("0", n_pairs),
      via_aggregate = rep.int(FALSE, n_pairs)
    ),
    nrow = n_pairs
  )
  sup_u <- unique(data.table::data.table(
    .sc = support$polity_code,
    .ss = support$start_year,
    .se = support$end_year
  ))
  sup_compact <- tibble::new_tibble(
    list(
      polity_code = sup_u[[".sc"]],
      start_year = sup_u[[".ss"]],
      end_year = sup_u[[".se"]]
    ),
    nrow = nrow(sup_u)
  )
  descendants <- .lineage_descendants(polities)
  edges <- .lineage_edges(polities)
  hits_list <- vector("list", 13L)
  depth <- 0L
  # Cap at 12 hops (longest real chain is 4) so upstream cycles terminate.
  while (nrow(frontier) > 0L && depth <= 12L) {
    # At depth 0 the candidate is the row's own polity, and a later interval
    # of it is that same country continued, so nothing is excluded there.
    excluded <- if (depth > 0L) descendants
    step <- .lineage_resolve_frontier(frontier, sup_compact, excluded)
    if (nrow(step$hits) > 0L) {
      hits_list[[depth + 1L]] <- step$hits
    }
    frontier <- .lineage_expand(step$pending, edges)
    depth <- depth + 1L
  }
  non_empty <- hits_list[!vapply(hits_list, is.null, logical(1L))]
  hits <- if (length(non_empty) == 0L) {
    tibble::new_tibble(
      list(
        pair_id = integer(0),
        lineage_polity_code = character(0),
        method_polity_lineage = character(0),
        depth = integer(0),
        path = character(0)
      ),
      nrow = 0L
    )
  } else if (length(non_empty) == 1L) {
    non_empty[[1L]]
  } else {
    tibble::new_tibble(
      list(
        pair_id = unlist(
          lapply(non_empty, `[[`, "pair_id"),
          use.names = FALSE
        ),
        lineage_polity_code = unlist(
          lapply(non_empty, `[[`, "lineage_polity_code"),
          use.names = FALSE
        ),
        method_polity_lineage = unlist(
          lapply(non_empty, `[[`, "method_polity_lineage"),
          use.names = FALSE
        ),
        depth = unlist(lapply(non_empty, `[[`, "depth"), use.names = FALSE),
        path = unlist(lapply(non_empty, `[[`, "path"), use.names = FALSE)
      ),
      nrow = sum(vapply(non_empty, nrow, integer(1L)))
    )
  }
  .lineage_pick(hits, pairs)
}

# Split one depth's frontier into the candidates the support carries and those
# it does not.
.lineage_resolve_frontier <- function(frontier, support, descendants) {
  carried <- .lineage_carried(frontier, support, descendants)
  hit <- !is.na(carried$code)
  if (any(hit)) {
    f_hit <- frontier[hit, , drop = FALSE]
    n_h <- nrow(f_hit)
    method <- rep.int("predecessor", n_h)
    method[f_hit$depth == 0L] <- "anchor"
    method[f_hit$via_aggregate] <- "aggregate"
    method[carried$is_sibling[hit]] <- "sibling_interval"
    hits <- tibble::new_tibble(
      list(
        pair_id = f_hit$pair_id,
        lineage_polity_code = carried$code[hit],
        method_polity_lineage = method,
        depth = f_hit$depth,
        path = f_hit$path
      ),
      nrow = n_h
    )
  } else {
    hits <- tibble::new_tibble(
      list(
        pair_id = integer(0),
        lineage_polity_code = character(0),
        method_polity_lineage = character(0),
        depth = integer(0),
        path = character(0)
      ),
      nrow = 0L
    )
  }
  list(hits = hits, pending = frontier[!hit, , drop = FALSE])
}

# For each candidate `(code, year)`, the polity code the support carries at
# that year: the candidate itself, or -- when the support holds a different
# interval of the same polity family -- that interval instead. A family
# interval that descends from the candidate is not a sibling of it but a
# co-successor of the row's own polity (whep#1298): present-day Belgium walks
# to NLD-1800-1830, the United Kingdom of the Netherlands, whose family also
# holds NLD-1830-2025 -- the Netherlands, a different country that coexists
# with Belgium. `descendants` lists those (code, live_code) pairs, or is
# `NULL` when nothing is excluded.
.lineage_carried <- function(candidates, support, descendants) {
  live <- support |>
    dplyr::distinct(polity_code, start_year, end_year) |>
    dplyr::mutate(
      live_code = polity_code,
      family = .polity_family(polity_code)
    )
  self <- .lineage_match(candidates, live, "polity_code", "code")
  cand_fam <- candidates
  cand_fam$family <- .polity_family(candidates$code)
  sibling <- .lineage_match(
    cand_fam,
    live,
    "family",
    "family",
    exclude = descendants
  )
  tibble::new_tibble(
    list(
      code = data.table::fcoalesce(self, sibling),
      is_sibling = is.na(self) & !is.na(sibling)
    ),
    nrow = nrow(candidates)
  )
}

# The lowest-sorting live polity code matching `candidates` on `key`, per
# candidate row. Deterministic by code so the answer cannot depend on row
# order, and `NA` where nothing matches. `exclude` holds (code, live_code)
# pairs that may not match.
.lineage_match <- function(
  candidates,
  live,
  live_key,
  cand_key,
  exclude = NULL
) {
  n_c <- nrow(candidates)
  out <- rep.int(NA_character_, n_c)
  if (n_c == 0L || nrow(live) == 0L) {
    return(out)
  }
  c_dt <- data.table::data.table(
    .lr = seq_len(n_c),
    .lk = candidates[[cand_key]],
    .lc = candidates[["code"]],
    .ly = candidates[["year"]]
  )
  l_dt <- data.table::data.table(
    .lk = live[[live_key]],
    .lv = live[["live_code"]],
    .ls = live[["start_year"]],
    .le = live[["end_year"]]
  )
  l_dt <- l_dt[!is.na(l_dt[[".lv"]]) & !is.na(l_dt[[".lk"]])]
  c_dt <- c_dt[!is.na(c_dt[[".lk"]])]
  if (nrow(c_dt) == 0L || nrow(l_dt) == 0L) {
    return(out)
  }
  m <- l_dt[c_dt, on = ".lk", nomatch = NULL, allow.cartesian = TRUE]
  if (nrow(m) == 0L) {
    return(out)
  }
  keep <- !is.na(m[[".ls"]]) &
    !is.na(m[[".le"]]) &
    !is.na(m[[".ly"]]) &
    m[[".ls"]] <= m[[".ly"]] &
    m[[".le"]] > m[[".ly"]]
  m <- m[keep]
  if (nrow(m) == 0L) {
    return(out)
  }
  if (!is.null(exclude) && nrow(exclude) > 0L) {
    ex_dt <- data.table::data.table(
      .lc = exclude[["code"]],
      .lv = exclude[["live_code"]]
    )
    m <- m[!ex_dt, on = c(".lc", ".lv")]
    if (nrow(m) == 0L) {
      return(out)
    }
  }
  data.table::setorderv(m, c(".lr", ".lv"))
  first_m <- !duplicated(m[[".lr"]])
  out[m[[".lr"]][first_m]] <- m[[".lv"]][first_m]
  out
}

# The (code, live_code) pairs in which `live_code` directly succeeds `code`,
# read from both directions of the edges: `live_code` names `code` as a
# predecessor, or `code` names `live_code` as a successor. Both are read
# because `polities` does not keep them symmetric.
.lineage_descendants <- function(polities) {
  from_predecessor <- polities |>
    dplyr::filter(!is.na(predecessor)) |>
    dplyr::transmute(
      live_code = polity_code,
      code = stringr::str_split(predecessor, ";")
    ) |>
    tidyr::unnest_longer(code)
  from_successor <- if (rlang::has_name(polities, "successor")) {
    polities |>
      dplyr::filter(!is.na(successor)) |>
      dplyr::transmute(
        code = polity_code,
        live_code = stringr::str_split(successor, ";")
      ) |>
      tidyr::unnest_longer(live_code)
  }
  dplyr::bind_rows(from_predecessor, from_successor) |>
    dplyr::transmute(
      code = stringr::str_trim(code),
      live_code = stringr::str_trim(live_code)
    ) |>
    dplyr::filter(code != "", live_code != "") |>
    dplyr::distinct()
}

# One depth step: replace each pending candidate by its predecessors. A polity
# with several predecessors expands to one candidate each, ranked by the order
# the edge lists them, so the pick below is deterministic.
.lineage_expand <- function(pending, edges) {
  pending <- pending[!is.na(pending$code), , drop = FALSE]
  edges <- edges[
    !is.na(edges$code) & !is.na(edges$predecessor),
    ,
    drop = FALSE
  ]
  if (nrow(pending) == 0L || nrow(edges) == 0L) {
    return(pending[0L, , drop = FALSE])
  }
  p_dt <- data.table::data.table(
    .pid = pending$pair_id,
    .yr = pending$year,
    .cd = pending$code,
    .dp = pending$depth,
    .pt = pending$path,
    .va = pending$via_aggregate
  )
  e_dt <- data.table::data.table(
    .cd = edges$code,
    .pr = edges$predecessor,
    .rk = as.integer(edges$edge_rank),
    .ia = edges$is_aggregate
  )
  m <- e_dt[p_dt, on = ".cd", nomatch = NULL, allow.cartesian = TRUE]
  n_m <- nrow(m)
  if (n_m == 0L) {
    return(pending[0L, , drop = FALSE])
  }
  tibble::new_tibble(
    list(
      pair_id = m[[".pid"]],
      year = m[[".yr"]],
      code = m[[".pr"]],
      depth = m[[".dp"]] + 1L,
      path = paste0(m[[".pt"]], "-", sprintf("%03d", m[[".rk"]])),
      via_aggregate = m[[".va"]] | m[[".ia"]]
    ),
    nrow = n_m
  )
}

# The edges the walk follows, one row per (code, predecessor): the
# `predecessor` a polity lists, ranked in the order it lists them, and then
# every aggregate whose `successor` lists the polity (whep#1298). An aggregate
# reporting union -- Belgium-Luxembourg, Syria-Lebanon -- names its members as
# successors, but no member names it as a predecessor, so the walk could not
# reach the entity that reported for the member's territory. Only aggregates'
# successor lists are read: a national polity's successors are already linked
# back by their own predecessor edges where the succession is real, and
# reading them all inverts edges such as Norway's onto Sweden.
.lineage_edges <- function(polities) {
  own <- polities |>
    dplyr::distinct(.data$polity_code, .data$predecessor) |>
    dplyr::filter(!is.na(.data$polity_code), !is.na(.data$predecessor)) |>
    dplyr::transmute(
      code = .data$polity_code,
      predecessor = stringr::str_split(.data$predecessor, ";")
    ) |>
    tidyr::unnest_longer("predecessor", indices_to = "edge_rank") |>
    dplyr::mutate(
      predecessor = stringr::str_trim(.data$predecessor),
      is_aggregate = FALSE
    )
  aggregate <- .lineage_aggregate_edges(polities) |>
    dplyr::anti_join(own, by = c("code", "predecessor")) |>
    dplyr::arrange(.data$code, .data$predecessor) |>
    dplyr::mutate(
      # Aggregate edges rank after a polity's own predecessor edges (offset 500).
      edge_rank = 500L + dplyr::row_number(),
      is_aggregate = TRUE,
      .by = "code"
    )
  dplyr::bind_rows(own, aggregate, .lineage_routed_part_edges(own)) |>
    dplyr::filter(
      !is.na(.data$code),
      .data$code != "",
      !is.na(.data$predecessor),
      .data$predecessor != ""
    )
}

# A part of a country that upstream routes a FAOSTAT area to (e.g. West
# Pakistan `PAK-WP-1949-1971`, or Serbia without Kosovo `SRB-XK-2006-2008` when
# a support carries only national `SRB-2006-2008`) shares its container's
# lineage, so the walk can step to its container after any predecessor edge the
# part lists itself (#1306, #1570). The support check picks the container
# carried in the row's year.
.lineage_routed_part_edges <- function(own) {
  .routed_part_edges() |>
    dplyr::distinct(
      code = .data$member_code,
      predecessor = .data$container_code
    ) |>
    dplyr::anti_join(own, by = c("code", "predecessor")) |>
    dplyr::mutate(
      edge_rank = 500L + dplyr::row_number(),
      is_aggregate = FALSE,
      .by = "code"
    )
}

# (code, predecessor) pairs read from the `successor` list of every polity
# whose `polity_type` is `"aggregate"`; none when `polities` has no such
# columns.
.lineage_aggregate_edges <- function(polities) {
  if (!all(rlang::has_name(polities, c("polity_type", "successor")))) {
    return(tibble::tibble(code = character(0), predecessor = character(0)))
  }
  polities |>
    dplyr::filter(polity_type == "aggregate", !is.na(successor)) |>
    dplyr::distinct(polity_code, successor) |>
    dplyr::transmute(
      predecessor = polity_code,
      code = stringr::str_split(successor, ";")
    ) |>
    tidyr::unnest_longer(code) |>
    dplyr::mutate(code = stringr::str_trim(code)) |>
    dplyr::filter(code != "")
}

# The nearest answer per pair: fewest predecessor steps, then the edge order.
.lineage_pick <- function(hits, pairs) {
  n_p <- nrow(pairs)
  code_out <- rep.int(NA_character_, n_p)
  meth_out <- rep.int("unresolved", n_p)
  if (nrow(hits) > 0L) {
    ord <- order(hits$pair_id, hits$depth, hits$path, method = "radix")
    pid_s <- hits$pair_id[ord]
    first <- !duplicated(pid_s)
    hit_pid <- pid_s[first]
    hit_idx <- ord[first]
    pos <- match(hit_pid, pairs$pair_id)
    ok <- !is.na(pos)
    code_out[pos[ok]] <- hits$lineage_polity_code[hit_idx[ok]]
    meth_out[pos[ok]] <- hits$method_polity_lineage[hit_idx[ok]]
  }
  tibble::new_tibble(
    list(
      pair_id = pairs$pair_id,
      area_code = pairs$area_code,
      year = pairs$year,
      lineage_polity_code = code_out,
      method_polity_lineage = meth_out
    ),
    nrow = n_p
  )
}

# Join the per-pair answer back onto every row and name the polity. The join is
# on `(area_code, year)` integers, never on a label, and cannot change the row
# count: `resolved` is one row per distinct pair of `national`.
.lineage_attach <- function(national, resolved, polities) {
  names_by_code <- polities |>
    dplyr::select("polity_code", "polity_name") |>
    dplyr::distinct(polity_code, .keep_all = TRUE)
  resolved_named <- dplyr::left_join(
    resolved,
    names_by_code,
    by = c("lineage_polity_code" = "polity_code")
  )

  res_dt <- data.table::data.table(
    area_code = as.integer(resolved_named$area_code),
    year = as.integer(resolved_named$year)
  )
  nat_dt <- data.table::data.table(
    area_code = as.integer(national$area_code),
    year = as.integer(national$year)
  )
  idx <- res_dt[nat_dt, on = c("area_code", "year"), which = TRUE]

  nat_src <- if (data.table::is.data.table(national)) {
    data.table::copy(national)
  } else {
    national
  }
  out <- tibble::new_tibble(
    .subset(nat_src, seq_along(nat_src)),
    nrow = nrow(nat_src)
  )
  out[["lineage_polity_code"]] <- resolved_named$lineage_polity_code[idx]
  out[["method_polity_lineage"]] <- resolved_named$method_polity_lineage[idx]
  out[["lineage_polity_name"]] <- resolved_named$polity_name[idx]
  out <- whep_carry_access(out, national, polities)
  .warn_lineage_unresolved(out)
  out
}

.warn_lineage_unresolved <- function(out) {
  unres <- which(out$method_polity_lineage == "unresolved")
  if (length(unres) == 0L) {
    return(invisible(NULL))
  }
  gaps <- unique(data.table::data.table(
    area_code = as.integer(out$area_code[unres]),
    year = as.integer(out$year[unres])
  ))
  codes <- sort(unique(gaps$area_code))
  cli::cli_warn(
    c(
      paste0(
        "{nrow(gaps)} {.field (area_code, year)} pair{?s} resolve to no ",
        "polity the support carries."
      ),
      x = "{cli::qty(length(codes))}{length(codes)} area_code{?s}:
           {.val {codes}}.",
      i = "They keep {.val {NA}} rather than being dropped. A reporting area
           whose polity is an aggregate no edge leads out of reaches no cell
           here; a recorded row of {.file polity_cell_support_map.csv} is
           what places it."
    ),
    class = "whep_lineage_unresolved"
  )
}
