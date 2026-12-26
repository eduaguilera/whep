# Polity-native level-0 support (Refs #458, #1310 and #1483). Source-system
# codes are deliberately absent from the matching key. Existing area-code
# readers remain explicit compatibility paths while their consumers are
# migrated.
.read_polity_grid <- function(support, reference_year, options) {
  if (
    !identical(as.integer(options$level), 0L) ||
      options$vintage != "year_aware" ||
      !is.null(options$containment) ||
      !is.null(options$containers)
  ) {
    cli::cli_abort(
      "Polity-keyed grids currently require level 0 and year-aware support.",
      class = "whep_polity_grid_mode"
    )
  }
  active <- .check_active_polities(options$active_polities)
  if (is.null(support)) {
    support <- read_polycell_support()
    if (
      is.null(active) &&
        (!all(rlang::has_name(
          support,
          c("partition_method", "domain_land_area_ha")
        )) ||
          anyNA(support$partition_method) ||
          any(support$partition_method != "explicit_reporting_inventory"))
    ) {
      cli::cli_abort(
        c(
          "The default support has no native reporting-partition provenance.",
          i = "Supply a bundle from {.fn build_reporting_support} or pass
             {.arg active_polities}; legacy source-code selection does not
             certify native geographic identity."
        ),
        class = "whep_reporting_uncertified"
      )
    }
  }
  if (inherits(support, "whep_reporting_support")) {
    support <- read_reporting_support(support)
  }
  .polity_grid_year_aware(
    support,
    active_polities = active,
    reference_year = reference_year
  )
}

.polity_grid_year_aware <- function(
  support,
  active_polities = NULL,
  reference_year = NULL
) {
  orig_support <- support
  support <- if (data.table::is.data.table(support)) {
    tibble::new_tibble(
      as.list(data.table::copy(support)),
      nrow = nrow(support)
    )
  } else {
    tibble::as_tibble(support)
  }
  active <- .check_active_polities(active_polities)
  .check_polity_grid_input(support, allow_overlap_role = !is.null(active))
  if (!is.null(reference_year)) {
    ref_yr <- .check_polity_grid_year(
      reference_year,
      arg = "reference_year",
      scalar = TRUE
    )
    if (!is.null(active)) {
      .assert_no_containment_overlap(active, year = ref_yr)
    }
    support <- .filter_country_grid_year(support, ref_yr)
    if (!is.null(active)) {
      support <- support[support$polity_code %in% active, , drop = FALSE]
    }
    if (nrow(support) == 0L) {
      return(whep_carry_access(.polity_grid_empty(), orig_support))
    }
    dt_slice <- data.table::data.table(
      lon = support[["lon"]],
      lat = support[["lat"]],
      polity_code = support[["polity_code"]]
    )
    if (anyDuplicated(dt_slice) > 0L) {
      cli::cli_abort(
        "Support repeats a polity within a cell at {.arg reference_year} ({ref_yr}).",
        class = "whep_polity_grid_duplicate"
      )
    }
    by_cols <- c("lon", "lat")
  } else {
    if (!is.null(active)) {
      support <- .filter_active_support(support, active, year = NULL)
      if (nrow(support) == 0L) {
        return(whep_carry_access(.polity_grid_empty(), orig_support))
      }
    }
    .level0_check_epochs(support)
    by_cols <- c("lon", "lat", "start_year", "end_year")
  }
  out <- .polity_grid_shares(
    support,
    by = by_cols,
    allow_slivers = !is.null(active)
  )
  whep_carry_access(out, orig_support)
}

.polity_grid_shares <- function(support, by, allow_slivers = FALSE) {
  has_domain <- rlang::has_name(support, "domain_land_area_ha")
  dom <- if (has_domain) support[["domain_land_area_ha"]] else NULL
  dom_num_fin <- has_domain && is.numeric(dom) && all(is.finite(dom))
  cols <- c(by, "cell_area_ha", "land_area_ha")
  dt_list <- lapply(stats::setNames(cols, cols), \(k) support[[k]])
  if (dom_num_fin) {
    dt_list[["v"]] <- dom
  }
  dt <- data.table::as.data.table(dt_list)
  if (dom_num_fin) {
    dt[,
      c("c_min", "c_max", "claimed", "d_min", "d_max") := list(
        min(cell_area_ha),
        max(cell_area_ha),
        sum(land_area_ha),
        min(v),
        max(v)
      ),
      by = by
    ]
  } else {
    dt[,
      c("c_min", "c_max", "claimed") := list(
        min(cell_area_ha),
        max(cell_area_ha),
        sum(land_area_ha)
      ),
      by = by
    ]
  }
  over <- any(dt[["c_min"]] != dt[["c_max"]]) ||
    (!isTRUE(allow_slivers) && any(dt[["claimed"]] > dt[["c_min"]]))
  if (over) {
    cli::cli_abort(
      "Support has inconsistent cell areas or claims more land than a cell.",
      class = "whep_polity_grid_overclaim"
    )
  }
  if (has_domain) {
    if (
      !dom_num_fin ||
        any(dom < 0) ||
        any(dt[["claimed"]] > dom) ||
        any(dt[["d_min"]] != dt[["d_max"]])
    ) {
      cli::cli_abort(
        "Reporting support has an invalid physical denominator.",
        class = "whep_reporting_denominator"
      )
    }
    cell_land_ha <- dom
  } else {
    cell_land_ha <- dt[["claimed"]]
  }
  keep <- cell_land_ha > 0
  n_out <- sum(keep)
  if (n_out == 0L) {
    return(.polity_grid_empty())
  }
  land <- support[["land_area_ha"]]
  if (n_out == nrow(support)) {
    out_cols <- list(
      lon = support[["lon"]],
      lat = support[["lat"]],
      polity_code = support[["polity_code"]],
      start_year = support[["start_year"]],
      end_year = support[["end_year"]],
      cell_area_ha = support[["cell_area_ha"]],
      land_area_ha = land,
      cell_area_frac = land / cell_land_ha
    )
  } else {
    out_cols <- list(
      lon = support[["lon"]][keep],
      lat = support[["lat"]][keep],
      polity_code = support[["polity_code"]][keep],
      start_year = support[["start_year"]][keep],
      end_year = support[["end_year"]][keep],
      cell_area_ha = support[["cell_area_ha"]][keep],
      land_area_ha = land[keep],
      cell_area_frac = land[keep] / cell_land_ha[keep]
    )
  }
  tibble::new_tibble(out_cols, nrow = n_out)
}

.polity_grid_empty <- function() {
  tibble::tibble(
    lon = numeric(),
    lat = numeric(),
    polity_code = character(),
    start_year = integer(),
    end_year = integer(),
    cell_area_ha = numeric(),
    land_area_ha = numeric(),
    cell_area_frac = numeric()
  )
}

.check_polity_grid_input <- function(support, allow_overlap_role = FALSE) {
  .check_columns(
    support,
    c(
      "lon",
      "lat",
      "polity_code",
      "start_year",
      "end_year",
      "cell_area_ha",
      "land_area_ha"
    ),
    "support"
  )
  code <- support[["polity_code"]]
  if (
    !is.character(code) || anyNA(code) || any(!nzchar(trimws(unique(code))))
  ) {
    cli::cli_abort(
      "Every support row must carry a nonempty character polity code.",
      class = "whep_polity_grid_identity"
    )
  }
  .check_polity_grid_values(support, allow_overlap_role = allow_overlap_role)
  dt_key <- data.table::data.table(
    lon = support[["lon"]],
    lat = support[["lat"]],
    polity_code = code,
    start_year = support[["start_year"]],
    end_year = support[["end_year"]]
  )
  if (anyDuplicated(dt_key) > 0L) {
    cli::cli_abort(
      "Support repeats a polity within a cell and validity interval.",
      class = "whep_polity_grid_duplicate"
    )
  }
}

.check_polity_grid_values <- function(support, allow_overlap_role = FALSE) {
  cols <- c(
    "lon",
    "lat",
    "start_year",
    "end_year",
    "cell_area_ha",
    "land_area_ha"
  )
  valid <- vapply(
    cols,
    function(k) {
      x <- support[[k]]
      is.numeric(x) && all(is.finite(x))
    },
    logical(1L)
  )
  if (
    nrow(support) == 0L ||
      !all(valid) ||
      any(support[["cell_area_ha"]] <= 0 | support[["land_area_ha"]] < 0) ||
      any(support[["start_year"]] >= support[["end_year"]])
  ) {
    cli::cli_abort(
      "Support needs finite areas and valid, explicit nonempty intervals.",
      class = "whep_polity_grid_area"
    )
  }
  if (rlang::has_name(support, "support_role")) {
    allowed <- if (isTRUE(allow_overlap_role)) {
      c("partition", "overlap")
    } else {
      "partition"
    }
    u_role <- unique(support[["support_role"]])
    if (anyNA(u_role) || any(!(u_role %in% allowed))) {
      cli::cli_abort(
        "Polity-keyed allocation requires partition support, not overlaps.",
        class = "whep_polity_grid_role"
      )
    }
  }
}

# --- Policy 12 & 13: active-set filtering and containment conflict guard -----

.containment_edges <- function() {
  whep::polity_containment
}

.check_polity_grid_year <- function(x, arg = "year", scalar = TRUE) {
  if (is.null(x)) {
    return(NULL)
  }
  max_i <- .Machine$integer.max
  ok_len <- if (isTRUE(scalar)) length(x) == 1L else length(x) >= 1L
  ok <- is.numeric(x) &&
    ok_len &&
    all(is.finite(x)) &&
    all(x == trunc(x)) &&
    all(abs(x) <= max_i)
  if (!ok) {
    if (isTRUE(scalar)) {
      cli::cli_abort(
        "{.arg {arg}} must be a single finite whole integer, or {.code NULL}.",
        class = "whep_polity_grid_year"
      )
    }
    cli::cli_abort(
      "{.arg {arg}} must be finite whole integer(s), or {.code NULL}.",
      class = "whep_polity_grid_year"
    )
  }
  as.integer(x)
}

.check_active_polities <- function(active_polities, arg = "active_polities") {
  if (is.null(active_polities)) {
    return(NULL)
  }
  ok <- is.character(active_polities) &&
    length(active_polities) > 0L &&
    !anyNA(active_polities) &&
    all(nzchar(trimws(active_polities)))
  if (!ok) {
    cli::cli_abort(
      "{.arg {arg}} must be a non-empty character vector of polity codes, or
       {.val {NULL}}.",
      class = "whep_polity_grid_active"
    )
  }
  unique(active_polities)
}

.clean_containment_edges <- function(containment) {
  if (
    !is.data.frame(containment) ||
      nrow(containment) == 0L ||
      !all(c("member_code", "container_code") %in% names(containment))
  ) {
    return(NULL)
  }
  mem <- containment[["member_code"]]
  con <- containment[["container_code"]]
  keep <- !is.na(mem) & !is.na(con)
  if (!any(keep)) {
    return(NULL)
  }
  out <- list(
    member_code = mem[keep],
    container_code = con[keep]
  )
  if (all(c("start_year", "end_year") %in% names(containment))) {
    out[["start_year"]] <- containment[["start_year"]][keep]
    out[["end_year"]] <- containment[["end_year"]][keep]
  }
  out
}

# Transitive directed containment guard (Policies 12 & 13): aborts loudly when
# an active polity set simultaneously contains both a container and any direct
# or transitive descendant in `year` according to `whep::polity_containment`.
.assert_no_containment_overlap <- function(
  polity_codes,
  year = NULL,
  containment = .containment_edges()
) {
  yr <- .check_polity_grid_year(year, arg = "year", scalar = TRUE)
  active <- unique(polity_codes[!is.na(polity_codes)])
  if (length(active) < 2L) {
    return(invisible(NULL))
  }
  edges <- if (is.list(containment) && !is.data.frame(containment)) {
    containment
  } else {
    .clean_containment_edges(containment)
  }
  if (is.null(edges) || !any(active %in% edges[["container_code"]])) {
    return(invisible(NULL))
  }
  if (!is.null(yr) && !is.null(edges[["start_year"]])) {
    s <- edges[["start_year"]]
    e <- edges[["end_year"]]
    keep <- (is.na(s) | s <= yr) & (is.na(e) | yr < e)
    if (!any(keep)) {
      return(invisible(NULL))
    }
    edges <- list(
      member_code = edges[["member_code"]][keep],
      container_code = edges[["container_code"]][keep]
    )
  }
  clashes <- .containment_overlap_pairs(active, edges)
  if (nrow(clashes) == 0L) {
    return(invisible(NULL))
  }
  pairs <- paste0(clashes$container_code, " > ", clashes$member_code)
  shown <- utils::head(pairs, 10L)
  when <- if (is.null(yr)) "" else paste0(" in ", yr)
  cli::cli_abort(
    c(
      "Active polity set contains both a container and a contained
       descendant{when}.",
      x = "Overlapping pair{?s}: {.val {shown}}.",
      i = "Simultaneous container and descendant rows double-count ground in
           cell land shares; drop either the container or its contained
           descendants from the active set."
    ),
    class = "whep_error_containment_overlap",
    overlaps = clashes
  )
}

.containment_overlap_pairs <- function(active, edges) {
  roots <- intersect(active, edges[["container_code"]])
  if (length(roots) == 0L) {
    return(tibble::tibble(
      container_code = character(),
      member_code = character()
    ))
  }
  children <- split(edges[["member_code"]], edges[["container_code"]])
  children <- lapply(children, unique)
  out_c <- character()
  out_m <- character()
  for (root in roots) {
    visited <- character()
    frontier <- root
    while (length(frontier) > 0L) {
      nxt <- unique(unlist(children[frontier], use.names = FALSE))
      nxt <- setdiff(nxt, c(visited, root))
      if (length(nxt) == 0L) {
        break
      }
      visited <- c(visited, nxt)
      frontier <- nxt
    }
    hits <- intersect(visited, active)
    if (length(hits) > 0L) {
      out_c <- c(out_c, rep(root, length(hits)))
      out_m <- c(out_m, sort(hits))
    }
  }
  tibble::tibble(container_code = out_c, member_code = out_m)
}

.reachable_containment_edges <- function(pols, edges) {
  roots <- intersect(pols, edges[["container_code"]])
  if (length(roots) == 0L) {
    return(integer())
  }
  children <- split(edges[["member_code"]], edges[["container_code"]])
  visited <- roots
  frontier <- roots
  while (length(frontier) > 0L) {
    nxt <- unique(unlist(children[frontier], use.names = FALSE))
    nxt <- setdiff(nxt, visited)
    if (length(nxt) == 0L) {
      break
    }
    visited <- c(visited, nxt)
    frontier <- nxt
  }
  which(edges[["container_code"]] %in% visited)
}

.assert_support_containment <- function(
  support,
  year = NULL,
  containment = .containment_edges()
) {
  year <- .check_polity_grid_year(year, arg = "year", scalar = TRUE)
  if (nrow(support) == 0L || !rlang::has_name(support, "polity_code")) {
    return(invisible(NULL))
  }
  edges <- .clean_containment_edges(containment)
  if (is.null(edges)) {
    return(invisible(NULL))
  }
  if (!is.null(year)) {
    return(.assert_no_containment_overlap(
      support[["polity_code"]],
      year = year,
      containment = edges
    ))
  }
  if (rlang::has_name(support, "year")) {
    pairs <- unique(data.table::data.table(
      polity_code = support[["polity_code"]],
      year = support[["year"]]
    ))
    pols <- unique(pairs[["polity_code"]][!is.na(pairs[["polity_code"]])])
    if (length(pols) < 2L || !any(pols %in% edges[["container_code"]])) {
      return(invisible(NULL))
    }
    for (yr in sort(unique(pairs[["year"]]))) {
      .assert_no_containment_overlap(
        pairs[["polity_code"]][pairs[["year"]] == yr],
        year = yr,
        containment = edges
      )
    }
    return(invisible(NULL))
  }
  if (all(c("start_year", "end_year") %in% names(support))) {
    spans <- unique(data.table::data.table(
      polity_code = support[["polity_code"]],
      start_year = support[["start_year"]],
      end_year = support[["end_year"]]
    ))
    pols <- unique(spans[["polity_code"]][!is.na(spans[["polity_code"]])])
    if (length(pols) < 2L || !any(pols %in% edges[["container_code"]])) {
      return(invisible(NULL))
    }
    sp_start <- spans[["start_year"]]
    sp_end <- spans[["end_year"]]
    sp_pol <- spans[["polity_code"]]
    fin_s <- sp_start[is.finite(sp_start)]
    fin_e <- sp_end[is.finite(sp_end)]
    has_open_s <- any(is.na(sp_start))
    has_open_e <- any(is.na(sp_end))
    lo <- if (has_open_s || length(fin_s) == 0L) -Inf else min(fin_s)
    hi <- if (has_open_e || length(fin_e) == 0L) Inf else max(fin_e)
    reach_idx <- .reachable_containment_edges(pols, edges)
    edge_starts <- if (
      !is.null(edges[["start_year"]]) && length(reach_idx) > 0L
    ) {
      edges[["start_year"]][reach_idx]
    } else {
      integer()
    }
    edge_ends <- if (!is.null(edges[["end_year"]]) && length(reach_idx) > 0L) {
      edges[["end_year"]][reach_idx]
    } else {
      integer()
    }
    yrs <- sort(unique(c(fin_s, edge_starts[is.finite(edge_starts)])))
    yrs <- yrs[yrs >= lo & yrs < hi]
    if (has_open_s) {
      all_fin <- c(
        fin_s,
        fin_e,
        edge_starts[is.finite(edge_starts)],
        edge_ends[is.finite(edge_ends)]
      )
      probe <- if (length(all_fin) > 0L) {
        min_pt <- trunc(min(all_fin))
        if (min_pt > -.Machine$integer.max) min_pt - 1L else min_pt
      } else {
        0L
      }
      if (probe >= lo && probe < hi) {
        yrs <- sort(unique(c(probe, yrs)))
      }
    }
    for (yr in yrs) {
      keep_sp <- (is.na(sp_start) | sp_start <= yr) &
        (is.na(sp_end) | yr < sp_end)
      act <- sp_pol[keep_sp]
      .assert_no_containment_overlap(act, year = yr, containment = edges)
    }
    return(invisible(NULL))
  }
  .assert_no_containment_overlap(
    support[["polity_code"]],
    year = NULL,
    containment = edges
  )
}

.filter_active_support <- function(
  support,
  active_polities,
  year = NULL,
  containment = .containment_edges()
) {
  yrs <- .check_polity_grid_year(year, arg = "year", scalar = FALSE)
  active <- .check_active_polities(active_polities)
  if (is.null(active)) {
    return(support)
  }
  if (!is.null(yrs)) {
    edges <- .clean_containment_edges(containment)
    if (
      !is.null(edges) &&
        length(active) >= 2L &&
        any(active %in% edges[["container_code"]])
    ) {
      for (yr in sort(unique(yrs))) {
        .assert_no_containment_overlap(
          active,
          year = yr,
          containment = edges
        )
      }
    }
  }
  if (rlang::has_name(support, "polity_code")) {
    support <- support[support[["polity_code"]] %in% active, , drop = FALSE]
  }
  if (is.null(yrs)) {
    .assert_support_containment(support, year = NULL, containment = containment)
  }
  support
}
