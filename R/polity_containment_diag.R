#' Diagnose active territorial containment overlaps in reporting polity sets
#'
#' @description
#' Scans one or more reporting polity sets across `years` against the directed
#' valid-time containment graph (`containment`, defaulting to
#' [polity_containment]) and returns every active `(parent, child)` pair
#' (direct or transitive) where both the container and a contained descendant
#' are present in the same year. This mirrors the Policy 12/13 containment
#' conflict guard enforced by [build_cell_polity()] without aborting, so
#' reporting-set collisions such as `CHN-1950-2025` containing
#' `HKG-1898-2025` (1997+) and `MAC-1800-2025` (1999+) can be audited offline
#' across historical series.
#'
#' Containment intervals in [polity_containment] are half-open
#' `[start_year, end_year)`. When `polities` (an `sf` object carrying
#' `polity_code` geometries) is supplied, exact geodesic areas (`overlap_km2`,
#' `child_km2`, `parent_km2`) and `overlap_share_of_child` are computed once
#' per unique colliding `(parent, child)` pair using spherical WGS84 geometry
#' (`s2` when installed for lon/lat or transformable CRS, falling back to
#' `sf::st_area()` / `sf::st_intersection()`).
#'
#' @param reporting_polities Reporting polities to scan. Accepts:
#'   * a character vector of polity codes (static set checked for every year
#'     in `years`);
#'   * a data frame with `year` and `polity_code` (or
#'     `reporting_polity_code`) for year-varying reporting sets; or
#'   * a named list of character vectors whose names parse to integer years.
#' @param years Integer vector of years to scan. Required when
#'   `reporting_polities` is a character vector. When `reporting_polities` is a
#'   data frame or named list, `NULL` (default) scans all years present in
#'   `reporting_polities`.
#' @param containment Containment edge table carrying `member_code`,
#'   `container_code`, `start_year` and `end_year`. Defaults to
#'   [whep::polity_containment].
#' @param polities Optional `sf` table with `polity_code` geometries (e.g.
#'   [whep::polities]). Requires the suggested package `sf`. When supplied,
#'   adds `overlap_km2`, `child_km2`, `parent_km2` and
#'   `overlap_share_of_child`.
#'
#' @return A tibble sorted by `year`, `parent_polity_code` and
#'   `child_polity_code` with columns `year`, `parent_polity_code`,
#'   `child_polity_code`, `edge_start_year` and `edge_end_year`. When
#'   `polities` is supplied, also includes `overlap_km2`, `child_km2`,
#'   `parent_km2` and `overlap_share_of_child`. Returns zero rows with the
#'   same typed schema when no overlap is active.
#' @seealso [build_cell_polity()], [polity_containment], [polities].
#' @export
#' @examples
#' # China (PRC) contains Hong Kong from 1997 and Macao from 1999, so 1996 has
#' # zero active collisions while 1997-1999 surface them.
#' diagnose_containment_overlap(
#'   reporting_polities = c(
#'     "CHN-1950-2025",
#'     "HKG-1898-2025",
#'     "MAC-1800-2025"
#'   ),
#'   years = 1996:1999
#' )
diagnose_containment_overlap <- function(
  reporting_polities,
  years = NULL,
  containment = whep::polity_containment,
  polities = NULL
) {
  edges <- .pcd_check_containment(containment)
  if (!is.null(polities)) {
    .pcd_check_polities(polities)
  }
  plan <- .pcd_resolve_reporting(reporting_polities, years)
  if (length(plan$years) == 0L || nrow(edges) == 0L) {
    out <- .pcd_overlaps_empty()
  } else {
    parts <- lapply(seq_along(plan$years), function(i) {
      .pcd_scan_year(plan$polities[[i]], plan$years[[i]], edges)
    })
    out <- dplyr::bind_rows(parts)
    if (nrow(out) > 0L) {
      ord <- order(out$year, out$parent_polity_code, out$child_polity_code)
      out <- out[ord, , drop = FALSE]
    } else {
      out <- .pcd_overlaps_empty()
    }
  }
  if (!is.null(polities)) {
    out <- .pcd_attach_geometry(out, polities)
  }
  out
}

# ---- Validation and input normalization helpers ----------------------------

.pcd_overlaps_empty <- function(with_geom = FALSE) {
  out <- tibble::tibble(
    year = integer(),
    parent_polity_code = character(),
    child_polity_code = character(),
    edge_start_year = integer(),
    edge_end_year = integer()
  )
  if (isTRUE(with_geom)) {
    out$overlap_km2 <- numeric()
    out$child_km2 <- numeric()
    out$parent_km2 <- numeric()
    out$overlap_share_of_child <- numeric()
  }
  out
}

.pcd_carved_empty <- function() {
  tibble::tibble(
    year = integer(),
    parent_polity_code = character(),
    child_polity_code = character(),
    cells = integer(),
    carved_land_ha = numeric()
  )
}

.pcd_check_containment <- function(containment) {
  if (!is.data.frame(containment)) {
    cli::cli_abort(
      "{.arg containment} must be a data frame.",
      class = "whep_containment_diag_edges"
    )
  }
  req <- c("member_code", "container_code", "start_year", "end_year")
  missing <- setdiff(req, names(containment))
  if (length(missing) > 0L) {
    cli::cli_abort(
      "{.arg containment} is missing required column{?s}: {.field {missing}}.",
      class = "whep_containment_diag_edges"
    )
  }
  edges <- tibble::as_tibble(containment)
  edges <- edges[
    !is.na(edges$member_code) &
      !is.na(edges$container_code) &
      !is.na(edges$start_year) &
      !is.na(edges$end_year),
    ,
    drop = FALSE
  ]
  edges$member_code <- as.character(edges$member_code)
  edges$container_code <- as.character(edges$container_code)
  edges$start_year <- as.integer(edges$start_year)
  edges$end_year <- as.integer(edges$end_year)
  edges
}

.pcd_check_years <- function(years, allow_empty = TRUE) {
  if (is.null(years) || !is.numeric(years)) {
    cli::cli_abort(
      "{.arg years} must be a numeric vector of finite whole years.",
      class = "whep_containment_diag_years"
    )
  }
  if (length(years) == 0L) {
    if (isTRUE(allow_empty)) {
      return(integer())
    }
    cli::cli_abort(
      "{.arg years} must contain at least one whole year.",
      class = "whep_containment_diag_years"
    )
  }
  if (anyNA(years) || any(!is.finite(years)) || any(years != round(years))) {
    cli::cli_abort(
      "{.arg years} must contain only finite, non-missing whole years.",
      class = "whep_containment_diag_years"
    )
  }
  sort(unique(as.integer(years)))
}

.pcd_check_polities <- function(polities) {
  if (!.sf_namespace_available()) {
    cli::cli_abort(
      c(
        "Package {.pkg sf} is required when {.arg polities} is supplied.",
        i = "Install {.pkg sf}, or omit {.arg polities} for the
             graph-only diagnostic."
      ),
      class = "whep_sf_required"
    )
  }
  if (!inherits(polities, "sf") || !rlang::has_name(polities, "polity_code")) {
    cli::cli_abort(
      "{.arg polities} must be an {.cls sf} table with a {.field polity_code}
       column.",
      class = "whep_containment_diag_polities"
    )
  }
  invisible(NULL)
}

.pcd_clean_codes <- function(codes) {
  if (length(codes) == 0L) {
    return(character())
  }
  if (!is.character(codes)) {
    cli::cli_abort(
      "{.arg reporting_polities} polity codes must be character.",
      class = "whep_containment_diag_input"
    )
  }
  keep <- !is.na(codes) & nzchar(trimws(codes))
  unique(codes[keep])
}

.pcd_resolve_reporting <- function(reporting_polities, years) {
  if (is.data.frame(reporting_polities)) {
    return(.pcd_resolve_df(reporting_polities, years))
  }
  if (is.list(reporting_polities)) {
    return(.pcd_resolve_list(reporting_polities, years))
  }
  if (is.character(reporting_polities)) {
    if (is.null(years)) {
      cli::cli_abort(
        "{.arg years} is required when {.arg reporting_polities} is a
         character vector.",
        class = "whep_containment_diag_years"
      )
    }
    yrs <- .pcd_check_years(years, allow_empty = TRUE)
    codes <- .pcd_clean_codes(reporting_polities)
    return(list(years = yrs, polities = rep(list(codes), length(yrs))))
  }
  cli::cli_abort(
    "{.arg reporting_polities} must be a character vector, a data frame with
     {.field year} and {.field polity_code}, or a year-named list.",
    class = "whep_containment_diag_input"
  )
}

.pcd_resolve_df <- function(df, years) {
  code_col <- if (rlang::has_name(df, "polity_code")) {
    "polity_code"
  } else if (rlang::has_name(df, "reporting_polity_code")) {
    "reporting_polity_code"
  } else {
    NULL
  }
  if (is.null(code_col) || !rlang::has_name(df, "year")) {
    cli::cli_abort(
      "{.arg reporting_polities} data frame must carry {.field year} and
       {.field polity_code} (or {.field reporting_polity_code}).",
      class = "whep_containment_diag_input"
    )
  }
  yr_vals <- df$year
  if (!is.numeric(yr_vals)) {
    cli::cli_abort(
      "Column {.field year} in {.arg reporting_polities} must be numeric.",
      class = "whep_containment_diag_years"
    )
  }
  bad_yr <- !is.na(yr_vals) &
    (!is.finite(yr_vals) | yr_vals != round(yr_vals))
  if (any(bad_yr)) {
    cli::cli_abort(
      "Column {.field year} in {.arg reporting_polities} must contain whole
       years.",
      class = "whep_containment_diag_years"
    )
  }
  if (!is.character(df[[code_col]]) && nrow(df) > 0L) {
    cli::cli_abort(
      "Column {.field {code_col}} in {.arg reporting_polities} must be
       character.",
      class = "whep_containment_diag_input"
    )
  }
  yrs <- if (is.null(years)) {
    sort(unique(as.integer(yr_vals[!is.na(yr_vals)])))
  } else {
    .pcd_check_years(years, allow_empty = TRUE)
  }
  yr_int <- as.integer(yr_vals)
  codes_raw <- as.character(df[[code_col]])
  by_yr <- lapply(yrs, function(y) {
    .pcd_clean_codes(codes_raw[!is.na(yr_int) & yr_int == y])
  })
  list(years = yrs, polities = by_yr)
}

.pcd_resolve_list <- function(lst, years) {
  if (length(lst) == 0L) {
    yrs <- if (is.null(years)) {
      integer()
    } else {
      .pcd_check_years(years, allow_empty = TRUE)
    }
    return(list(years = yrs, polities = rep(list(character()), length(yrs))))
  }
  nms <- names(lst)
  if (is.null(nms) || any(!nzchar(trimws(nms)))) {
    cli::cli_abort(
      "A list {.arg reporting_polities} must be named by whole years.",
      class = "whep_containment_diag_input"
    )
  }
  parsed <- suppressWarnings(as.numeric(nms))
  if (
    anyNA(parsed) || any(!is.finite(parsed)) || any(parsed != round(parsed))
  ) {
    cli::cli_abort(
      "Names of list {.arg reporting_polities} must parse to whole years.",
      class = "whep_containment_diag_years"
    )
  }
  list_yrs <- as.integer(parsed)
  yrs <- if (is.null(years)) {
    sort(unique(list_yrs))
  } else {
    .pcd_check_years(years, allow_empty = TRUE)
  }
  by_yr <- lapply(yrs, function(y) {
    hits <- which(list_yrs == y)
    if (length(hits) == 0L) {
      return(character())
    }
    vals <- unlist(lapply(lst[hits], .pcd_clean_codes), use.names = FALSE)
    unique(vals)
  })
  list(years = yrs, polities = by_yr)
}

# ---- Per-year transitive containment scan ----------------------------------

.pcd_scan_year <- function(active_codes, year, edges) {
  active <- unique(active_codes[!is.na(active_codes)])
  if (length(active) < 2L || nrow(edges) == 0L) {
    return(.pcd_overlaps_empty())
  }
  yr <- as.integer(year)
  act_edges <- edges[
    edges$start_year <= yr & yr < edges$end_year,
    ,
    drop = FALSE
  ]
  if (nrow(act_edges) == 0L) {
    return(.pcd_overlaps_empty())
  }
  roots <- sort(intersect(active, act_edges$container_code))
  if (length(roots) == 0L) {
    return(.pcd_overlaps_empty())
  }
  adj <- split(act_edges, act_edges$container_code)
  rows <- lapply(roots, function(root) {
    .pcd_reachable_windows(root, active, adj, yr)
  })
  out <- dplyr::bind_rows(rows)
  if (nrow(out) == 0L) {
    return(.pcd_overlaps_empty())
  }
  out
}

.pcd_reachable_windows <- function(root, active, adj, yr) {
  best_start <- integer()
  best_end <- integer()
  is_direct <- logical()
  frontier <- root
  f_start <- -2147483647L
  f_end <- 2147483647L

  while (length(frontier) > 0L) {
    nxt_nodes <- character()
    nxt_start <- integer()
    nxt_end <- integer()
    for (i in seq_along(frontier)) {
      u <- frontier[[i]]
      e <- adj[[u]]
      if (is.null(e) || nrow(e) == 0L) {
        next
      }
      direct_step <- identical(u, root)
      for (j in seq_len(nrow(e))) {
        v <- e$member_code[[j]]
        if (identical(v, root)) {
          next
        }
        cand_s <- if (direct_step) {
          e$start_year[[j]]
        } else {
          max(f_start[[i]], e$start_year[[j]])
        }
        cand_e <- if (direct_step) {
          e$end_year[[j]]
        } else {
          min(f_end[[i]], e$end_year[[j]])
        }
        if (!(v %in% names(best_start))) {
          best_start[[v]] <- cand_s
          best_end[[v]] <- cand_e
          is_direct[[v]] <- direct_step
          nxt_nodes <- c(nxt_nodes, v)
          nxt_start <- c(nxt_start, cand_s)
          nxt_end <- c(nxt_end, cand_e)
        } else if (direct_step && !is_direct[[v]]) {
          best_start[[v]] <- cand_s
          best_end[[v]] <- cand_e
          is_direct[[v]] <- TRUE
          nxt_nodes <- c(nxt_nodes, v)
          nxt_start <- c(nxt_start, cand_s)
          nxt_end <- c(nxt_end, cand_e)
        } else if (direct_step == is_direct[[v]]) {
          new_s <- min(best_start[[v]], cand_s)
          new_e <- max(best_end[[v]], cand_e)
          if (new_s < best_start[[v]] || new_e > best_end[[v]]) {
            best_start[[v]] <- new_s
            best_end[[v]] <- new_e
            nxt_nodes <- c(nxt_nodes, v)
            nxt_start <- c(nxt_start, new_s)
            nxt_end <- c(nxt_end, new_e)
          }
        }
      }
    }
    frontier <- nxt_nodes
    f_start <- nxt_start
    f_end <- nxt_end
  }

  hits <- sort(intersect(names(best_start), active))
  if (length(hits) == 0L) {
    return(.pcd_overlaps_empty())
  }
  tibble::tibble(
    year = rep(as.integer(yr), length(hits)),
    parent_polity_code = rep(root, length(hits)),
    child_polity_code = hits,
    edge_start_year = unname(as.integer(best_start[hits])),
    edge_end_year = unname(as.integer(best_end[hits]))
  )
}

# ---- Exact geodesic overlap measurement ------------------------------------

.pcd_attach_geometry <- function(out, polities) {
  if (nrow(out) == 0L) {
    return(.pcd_overlaps_empty(with_geom = TRUE))
  }
  pair_key <- paste(out$parent_polity_code, out$child_polity_code, sep = "\r")
  uniq_idx <- which(!duplicated(pair_key))
  metrics <- lapply(uniq_idx, function(idx) {
    .pcd_pair_geodesic(
      out$parent_polity_code[[idx]],
      out$child_polity_code[[idx]],
      polities
    )
  })
  mat <- do.call(rbind, metrics)
  pos <- match(pair_key, pair_key[uniq_idx])
  out$overlap_km2 <- unname(mat[pos, "overlap_km2"])
  out$child_km2 <- unname(mat[pos, "child_km2"])
  out$parent_km2 <- unname(mat[pos, "parent_km2"])
  out$overlap_share_of_child <- unname(mat[pos, "overlap_share_of_child"])
  out
}

.pcd_pair_geodesic <- function(parent_code, child_code, polities) {
  p_rows <- polities[polities$polity_code == parent_code, , drop = FALSE]
  c_rows <- polities[polities$polity_code == child_code, , drop = FALSE]
  p_geom <- sf::st_geometry(p_rows)
  c_geom <- sf::st_geometry(c_rows)
  p_has <- length(p_geom) > 0L && any(!sf::st_is_empty(p_geom))
  c_has <- length(c_geom) > 0L && any(!sf::st_is_empty(c_geom))
  if (!p_has && !c_has) {
    return(c(
      overlap_km2 = NA_real_,
      child_km2 = NA_real_,
      parent_km2 = NA_real_,
      overlap_share_of_child = NA_real_
    ))
  }
  crs_obj <- sf::st_crs(polities)
  has_s2 <- requireNamespace("s2", quietly = TRUE)
  if (has_s2 && !is.na(crs_obj)) {
    if (!isTRUE(sf::st_is_longlat(polities))) {
      p_geom <- sf::st_transform(p_geom, 4326L)
      c_geom <- sf::st_transform(c_geom, 4326L)
    }
    return(.pcd_pair_s2(p_geom, c_geom, p_has, c_has))
  }
  .pcd_pair_sf(p_geom, c_geom, p_has, c_has)
}

.pcd_pair_s2 <- function(p_geom, c_geom, p_has, c_has) {
  p_s2 <- if (p_has) .pcd_to_s2(p_geom) else NULL
  c_s2 <- if (c_has) .pcd_to_s2(c_geom) else NULL
  parent_km2 <- if (p_has) sum(s2::s2_area(p_s2)) / 1e6 else NA_real_
  child_km2 <- if (c_has) sum(s2::s2_area(c_s2)) / 1e6 else NA_real_
  if (p_has && c_has) {
    opts <- s2::s2_options(model = "semi-open", dimensions = "polygon")
    inter <- s2::s2_intersection(p_s2, c_s2, options = opts)
    overlap_km2 <- sum(s2::s2_area(inter)) / 1e6
    share <- if (is.finite(child_km2) && child_km2 > 0) {
      overlap_km2 / child_km2
    } else {
      NA_real_
    }
  } else {
    overlap_km2 <- NA_real_
    share <- NA_real_
  }
  c(
    overlap_km2 = overlap_km2,
    child_km2 = child_km2,
    parent_km2 = parent_km2,
    overlap_share_of_child = share
  )
}

.pcd_to_s2 <- function(geom) {
  geom <- geom[!sf::st_is_empty(geom)]
  old_s2 <- sf::sf_use_s2()
  on.exit(suppressMessages(sf::sf_use_s2(old_s2)), add = TRUE)
  suppressMessages(sf::sf_use_s2(TRUE))
  fixed <- .s2_repair(geom)
  parts <- lapply(seq_along(fixed$geom), function(i) {
    if (fixed$status[[i]] != "invalid") {
      s2::as_s2_geography(fixed$geom[i])
    } else {
      s2::s2_rebuild(
        s2::as_s2_geography(fixed$geom[i], check = FALSE),
        options = s2::s2_options(dimensions = "polygon")
      )
    }
  })
  combined <- if (length(parts) == 1L) parts[[1L]] else do.call(c, parts)
  if (length(combined) > 1L) {
    s2::s2_union_agg(
      combined,
      options = s2::s2_options(dimensions = "polygon")
    )
  } else {
    combined
  }
}

.pcd_pair_sf <- function(p_geom, c_geom, p_has, c_has) {
  p_clean <- if (p_has) {
    sf::st_union(sf::st_make_valid(p_geom[!sf::st_is_empty(p_geom)]))
  } else {
    NULL
  }
  c_clean <- if (c_has) {
    sf::st_union(sf::st_make_valid(c_geom[!sf::st_is_empty(c_geom)]))
  } else {
    NULL
  }
  parent_km2 <- if (p_has) .pcd_area_km2(p_clean) else NA_real_
  child_km2 <- if (c_has) .pcd_area_km2(c_clean) else NA_real_
  if (p_has && c_has) {
    inter <- suppressWarnings(sf::st_intersection(p_clean, c_clean))
    overlap_km2 <- if (length(inter) == 0L) 0 else .pcd_area_km2(inter)
    share <- if (is.finite(child_km2) && child_km2 > 0) {
      overlap_km2 / child_km2
    } else {
      NA_real_
    }
  } else {
    overlap_km2 <- NA_real_
    share <- NA_real_
  }
  c(
    overlap_km2 = overlap_km2,
    child_km2 = child_km2,
    parent_km2 = parent_km2,
    overlap_share_of_child = share
  )
}

.pcd_area_km2 <- function(geom) {
  if (length(geom) == 0L) {
    return(0)
  }
  sum(as.numeric(sf::st_area(geom))) / 1e6
}

# ---- Opt-in cell-level child carving for build_cell_polity() ---------------

.pcd_carve_cell_rows <- function(rows, overlaps, key_col, year) {
  if (nrow(rows) == 0L || nrow(overlaps) == 0L) {
    return(list(rows = rows, summary = .pcd_carved_empty(), n_cells = 0L))
  }
  key_vals <- rows[[key_col]]
  parents <- unique(overlaps$parent_polity_code)
  children <- unique(overlaps$child_polity_code)
  cell_id <- paste(rows$lon, rows$lat, sep = "\r")
  has_parent <- unique(cell_id[key_vals %in% parents])
  has_child <- unique(cell_id[key_vals %in% children])
  shared_cells <- intersect(has_parent, has_child)
  if (length(shared_cells) == 0L) {
    return(list(rows = rows, summary = .pcd_carved_empty(), n_cells = 0L))
  }
  idx_by_cell <- split(
    which(cell_id %in% shared_cells),
    cell_id[cell_id %in% shared_cells]
  )
  drop_rows <- logical(nrow(rows))
  logs <- vector("list", length(idx_by_cell))
  for (k in seq_along(idx_by_cell)) {
    idx <- idx_by_cell[[k]]
    res <- .pcd_carve_one_cell(rows[idx, , drop = FALSE], overlaps, key_col)
    rows$land_area_ha[idx] <- res$land_area_ha
    rows$polity_area_ha[idx] <- res$polity_area_ha
    drop_rows[idx] <- res$drop
    logs[[k]] <- res$log
  }
  if (any(drop_rows)) {
    rows <- rows[!drop_rows, , drop = FALSE]
  }
  n_cells <- sum(vapply(
    logs,
    function(x) !is.null(x) && nrow(x) > 0L,
    logical(1)
  ))
  summary_tbl <- .pcd_summarise_carved(logs, year)
  list(rows = rows, summary = summary_tbl, n_cells = as.integer(n_cells))
}

.pcd_carve_one_cell <- function(cell_rows, overlaps, key_col) {
  n <- nrow(cell_rows)
  land <- cell_rows$land_area_ha
  terr <- cell_rows$polity_area_ha
  drop <- rep(FALSE, n)
  codes <- cell_rows[[key_col]]
  present <- unique(codes[!is.na(codes)])
  active_pairs <- overlaps[
    overlaps$parent_polity_code %in%
      present &
      overlaps$child_polity_code %in% present,
    c("parent_polity_code", "child_polity_code"),
    drop = FALSE
  ]
  if (nrow(active_pairs) == 0L) {
    return(list(
      land_area_ha = land,
      polity_area_ha = terr,
      drop = drop,
      log = NULL
    ))
  }
  imm <- .pcd_transitive_reduce(active_pairs)
  orig_land <- stats::setNames(
    vapply(present, function(p) sum(land[codes == p]), numeric(1)),
    present
  )
  orig_terr <- stats::setNames(
    vapply(present, function(p) sum(terr[codes == p]), numeric(1)),
    present
  )
  log_p <- character()
  log_c <- character()
  log_ha <- numeric()
  for (p in unique(imm$parent_polity_code)) {
    kids <- imm$child_polity_code[imm$parent_polity_code == p]
    p_idx <- which(codes == p)
    p_land <- orig_land[[p]]
    p_terr <- orig_terr[[p]]
    kid_lands <- unname(orig_land[kids])
    sub_land <- sum(kid_lands)
    sub_terr <- sum(unname(orig_terr[kids]))
    new_land <- max(p_land - sub_land, 0)
    new_terr <- max(p_terr - sub_terr, 0)
    land_scale <- if (p_land > 0) new_land / p_land else 0
    terr_scale <- if (p_terr > 0) new_terr / p_terr else 0
    land[p_idx] <- land[p_idx] * land_scale
    terr[p_idx] <- terr[p_idx] * terr_scale
    if (p_land > 0 && new_land <= 0) {
      drop[p_idx] <- TRUE
    }
    carved_total <- p_land - new_land
    per_kid <- if (sub_land > 0) {
      carved_total * (kid_lands / sub_land)
    } else {
      rep(0, length(kids))
    }
    log_p <- c(log_p, rep(p, length(kids)))
    log_c <- c(log_c, kids)
    log_ha <- c(log_ha, per_kid)
  }
  list(
    land_area_ha = land,
    polity_area_ha = terr,
    drop = drop,
    log = tibble::tibble(
      parent_polity_code = log_p,
      child_polity_code = log_c,
      carved_land_ha = log_ha
    )
  )
}

# Remove transitive edges `(p, c)` when an intermediate active polity `m`
# satisfies `(p, m)` and `(m, c)` on the same cell, so multi-level containment
# hierarchies subtract each descendant's area exactly once.
.pcd_transitive_reduce <- function(pairs) {
  if (nrow(pairs) <= 1L) {
    return(pairs)
  }
  keep <- rep(TRUE, nrow(pairs))
  for (i in seq_len(nrow(pairs))) {
    p <- pairs$parent_polity_code[[i]]
    c_code <- pairs$child_polity_code[[i]]
    p_kids <- pairs$child_polity_code[pairs$parent_polity_code == p]
    c_parents <- pairs$parent_polity_code[pairs$child_polity_code == c_code]
    if (
      length(intersect(setdiff(p_kids, c_code), setdiff(c_parents, p))) > 0L
    ) {
      keep[[i]] <- FALSE
    }
  }
  pairs[keep, , drop = FALSE]
}

.pcd_summarise_carved <- function(logs, year) {
  non_empty <- Filter(function(x) !is.null(x) && nrow(x) > 0L, logs)
  if (length(non_empty) == 0L) {
    return(.pcd_carved_empty())
  }
  all_logs <- dplyr::bind_rows(non_empty)
  key <- paste(
    all_logs$parent_polity_code,
    all_logs$child_polity_code,
    sep = "\r"
  )
  groups <- split(seq_len(nrow(all_logs)), key)
  out <- tibble::tibble(
    year = rep(as.integer(year), length(groups)),
    parent_polity_code = vapply(
      groups,
      function(idx) all_logs$parent_polity_code[[idx[[1L]]]],
      character(1),
      USE.NAMES = FALSE
    ),
    child_polity_code = vapply(
      groups,
      function(idx) all_logs$child_polity_code[[idx[[1L]]]],
      character(1),
      USE.NAMES = FALSE
    ),
    cells = vapply(groups, length, integer(1), USE.NAMES = FALSE),
    carved_land_ha = vapply(
      groups,
      function(idx) sum(all_logs$carved_land_ha[idx]),
      numeric(1),
      USE.NAMES = FALSE
    )
  )
  ord <- order(out$parent_polity_code, out$child_polity_code)
  out[ord, , drop = FALSE]
}

.pcd_warn_carved <- function(overlaps, carved_summary, n_cells, year) {
  if (nrow(overlaps) == 0L) {
    return(invisible(NULL))
  }
  pairs <- paste0(
    overlaps$parent_polity_code,
    " > ",
    overlaps$child_polity_code
  )
  shown <- utils::head(pairs, 10L)
  total_ha <- round(sum(carved_summary$carved_land_ha), 1)
  cli::cli_warn(
    c(
      "Carved {nrow(overlaps)} active containment overlap pair{?s} in {year}
       under {.arg containment_overlap} = {.val carve_children}.",
      x = "Overlapping pair{?s}: {.val {shown}}.",
      i = "Subtracted child territory from parent claims across {n_cells}
           shared cell{?s} ({total_ha} ha of land carved) so total cell
           fractions stay <= 1."
    ),
    class = "whep_containment_overlap_carved",
    overlaps = overlaps,
    carved = carved_summary
  )
  invisible(NULL)
}
