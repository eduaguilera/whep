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
    rlang::check_installed("sf", "to measure geodesic containment overlaps.")
  }
  plan <- .pcd_resolve_reporting(reporting_polities, years)
  if (length(plan$years) == 0L || nrow(edges) == 0L) {
    out <- .pcd_overlaps_empty()
  } else {
    out <- .pcd_scan_plan(plan, edges)
  }
  if (!is.null(polities)) {
    out <- .pcd_attach_geometry(out, polities)
  }
  whep_carry_access(
    out,
    if (is.data.frame(reporting_polities)) reporting_polities,
    containment,
    polities
  )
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
  if (
    anyNA(years) ||
      any(!is.finite(years)) ||
      any(abs(years) > .Machine$integer.max) ||
      any(years != round(years))
  ) {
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
    return(list(
      years = yrs,
      polities = rep(list(codes), length(yrs)),
      is_static = TRUE
    ))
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
  bad_yr <- is.nan(yr_vals) |
    (!is.na(yr_vals) &
      (!is.finite(yr_vals) |
        abs(yr_vals) > .Machine$integer.max |
        yr_vals != round(yr_vals)))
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
  by_yr <- rep(list(character()), length(yrs))
  if (length(yrs) > 0L && nrow(df) > 0L) {
    pos <- match(yr_int, yrs)
    keep <- !is.na(pos) & !is.na(codes_raw) & nzchar(codes_raw)
    if (any(keep)) {
      dt_yr <- unique(data.table::data.table(
        .yr_i = pos[keep],
        .code = codes_raw[keep]
      ))
      u_cd <- unique(dt_yr[[".code"]])
      ok_cd <- u_cd[nzchar(trimws(u_cd))]
      if (length(ok_cd) < length(u_cd)) {
        dt_yr <- dt_yr[!is.na(data.table::chmatch(dt_yr[[".code"]], ok_cd))]
      }
      if (nrow(dt_yr) > 0L) {
        sp <- split(dt_yr[[".code"]], dt_yr[[".yr_i"]])
        by_yr[as.integer(names(sp))] <- unname(sp)
      }
    }
  }
  list(years = yrs, polities = by_yr, is_static = FALSE)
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
    anyNA(parsed) ||
      any(!is.finite(parsed)) ||
      any(abs(parsed) > .Machine$integer.max) ||
      any(parsed != round(parsed))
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
  list(years = yrs, polities = by_yr, is_static = FALSE)
}

# ---- Per-year transitive containment scan ----------------------------------

.pcd_scan_plan <- function(plan, edges) {
  yrs <- plan$years
  bps <- sort(unique(c(edges$start_year, edges$end_year)))
  ep_id <- findInterval(yrs, bps)
  uniq_ep <- unique(ep_id)
  is_static <- isTRUE(plan$is_static)

  yr_parts <- vector("list", length(uniq_ep))
  p_parts <- vector("list", length(uniq_ep))
  c_parts <- vector("list", length(uniq_ep))
  s_parts <- vector("list", length(uniq_ep))
  e_parts <- vector("list", length(uniq_ep))

  for (k in seq_along(uniq_ep)) {
    yr_idx <- which(ep_id == uniq_ep[[k]])
    yr0 <- yrs[[yr_idx[[1L]]]]
    act_edges <- edges[
      edges$start_year <= yr0 & yr0 < edges$end_year,
      ,
      drop = FALSE
    ]
    if (nrow(act_edges) == 0L) {
      next
    }
    union_act <- if (is_static) {
      plan$polities[[1L]]
    } else {
      unique(unlist(plan$polities[yr_idx], use.names = FALSE))
    }
    if (length(union_act) < 2L) {
      next
    }
    tc <- .pcd_closure_for_edges(act_edges, union_act)
    n_tc <- length(tc$parent)
    if (n_tc == 0L) {
      next
    }
    if (is_static) {
      n_y <- length(yr_idx)
      yr_parts[[k]] <- rep(yrs[yr_idx], each = n_tc)
      p_parts[[k]] <- rep.int(tc$parent, n_y)
      c_parts[[k]] <- rep.int(tc$child, n_y)
      s_parts[[k]] <- rep.int(tc$start, n_y)
      e_parts[[k]] <- rep.int(tc$end, n_y)
    } else {
      n_y <- length(yr_idx)
      sub_yr <- vector("list", n_y)
      sub_p <- vector("list", n_y)
      sub_c <- vector("list", n_y)
      sub_s <- vector("list", n_y)
      sub_e <- vector("list", n_y)
      for (j in seq_along(yr_idx)) {
        act_y <- plan$polities[[yr_idx[[j]]]]
        if (length(act_y) < 2L) {
          next
        }
        hit <- !is.na(data.table::chmatch(tc$parent, act_y)) &
          !is.na(data.table::chmatch(tc$child, act_y))
        if (any(hit)) {
          n_h <- sum(hit)
          sub_yr[[j]] <- rep.int(yrs[[yr_idx[[j]]]], n_h)
          sub_p[[j]] <- tc$parent[hit]
          sub_c[[j]] <- tc$child[hit]
          sub_s[[j]] <- tc$start[hit]
          sub_e[[j]] <- tc$end[hit]
        }
      }
      yr_parts[[k]] <- unlist(sub_yr, use.names = FALSE)
      p_parts[[k]] <- unlist(sub_p, use.names = FALSE)
      c_parts[[k]] <- unlist(sub_c, use.names = FALSE)
      s_parts[[k]] <- unlist(sub_s, use.names = FALSE)
      e_parts[[k]] <- unlist(sub_e, use.names = FALSE)
    }
  }

  yr_all <- unlist(yr_parts, use.names = FALSE)
  if (length(yr_all) == 0L) {
    return(.pcd_overlaps_empty())
  }
  p_all <- unlist(p_parts, use.names = FALSE)
  c_all <- unlist(c_parts, use.names = FALSE)
  s_all <- unlist(s_parts, use.names = FALSE)
  e_all <- unlist(e_parts, use.names = FALSE)

  u_codes <- sort(unique(c(p_all, c_all)))
  ord <- order(
    yr_all,
    data.table::chmatch(p_all, u_codes),
    data.table::chmatch(c_all, u_codes),
    method = "radix"
  )
  tibble::new_tibble(
    list(
      year = as.integer(yr_all[ord]),
      parent_polity_code = p_all[ord],
      child_polity_code = c_all[ord],
      edge_start_year = as.integer(s_all[ord]),
      edge_end_year = as.integer(e_all[ord])
    ),
    nrow = length(ord)
  )
}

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
  tc <- .pcd_closure_for_edges(act_edges, active)
  n_tc <- length(tc$parent)
  if (n_tc == 0L) {
    return(.pcd_overlaps_empty())
  }
  tibble::new_tibble(
    list(
      year = rep.int(yr, n_tc),
      parent_polity_code = tc$parent,
      child_polity_code = tc$child,
      edge_start_year = as.integer(tc$start),
      edge_end_year = as.integer(tc$end)
    ),
    nrow = n_tc
  )
}

.pcd_closure_for_edges <- function(act_edges, active) {
  empty <- list(
    parent = character(),
    child = character(),
    start = integer(),
    end = integer()
  )
  roots <- sort(intersect(active, act_edges$container_code))
  if (length(roots) == 0L) {
    return(empty)
  }
  nodes <- sort(unique(c(act_edges$container_code, act_edges$member_code)))
  n_nodes <- length(nodes)
  e_u <- data.table::chmatch(act_edges$container_code, nodes)
  e_v <- data.table::chmatch(act_edges$member_code, nodes)
  e_s <- act_edges$start_year
  e_e <- act_edges$end_year

  adj_raw <- split(seq_along(e_u), e_u)
  adj <- vector("list", n_nodes)
  adj[as.integer(names(adj_raw))] <- adj_raw

  in_active <- !is.na(data.table::chmatch(nodes, active))
  root_ids <- data.table::chmatch(roots, nodes)

  n_roots <- length(root_ids)
  p_list <- vector("list", n_roots)
  c_list <- vector("list", n_roots)
  s_list <- vector("list", n_roots)
  e_list <- vector("list", n_roots)

  for (r_idx in seq_along(root_ids)) {
    root_id <- root_ids[[r_idx]]
    res <- .pcd_bfs_windows(root_id, n_nodes, adj, e_v, e_s, e_e, in_active)
    hits <- res$hits
    if (length(hits) > 0L) {
      p_list[[r_idx]] <- rep.int(nodes[[root_id]], length(hits))
      c_list[[r_idx]] <- nodes[hits]
      s_list[[r_idx]] <- res$best_s[hits]
      e_list[[r_idx]] <- res$best_e[hits]
    }
  }

  parent <- unlist(p_list, use.names = FALSE)
  if (length(parent) == 0L) {
    return(empty)
  }
  list(
    parent = parent,
    child = unlist(c_list, use.names = FALSE),
    start = unlist(s_list, use.names = FALSE),
    end = unlist(e_list, use.names = FALSE)
  )
}

.pcd_bfs_windows <- function(root_id, n_nodes, adj, e_v, e_s, e_e, in_active) {
  best_s <- rep.int(NA_integer_, n_nodes)
  best_e <- rep.int(NA_integer_, n_nodes)
  is_dir <- logical(n_nodes)
  seen <- logical(n_nodes)

  frontier <- root_id
  f_start <- -2147483647L
  f_end <- 2147483647L

  while (length(frontier) > 0L) {
    nxt_nodes <- integer()
    nxt_start <- integer()
    nxt_end <- integer()
    for (i in seq_along(frontier)) {
      u <- frontier[[i]]
      e_idx <- adj[[u]]
      if (is.null(e_idx)) {
        next
      }
      direct_step <- u == root_id
      fs_i <- f_start[[i]]
      fe_i <- f_end[[i]]
      for (ej in e_idx) {
        v <- e_v[[ej]]
        if (v == root_id) {
          next
        }
        cand_s <- if (direct_step) e_s[[ej]] else max(fs_i, e_s[[ej]])
        cand_e <- if (direct_step) e_e[[ej]] else min(fe_i, e_e[[ej]])
        if (!seen[[v]]) {
          seen[[v]] <- TRUE
          best_s[[v]] <- cand_s
          best_e[[v]] <- cand_e
          is_dir[[v]] <- direct_step
          nxt_nodes <- c(nxt_nodes, v)
          nxt_start <- c(nxt_start, cand_s)
          nxt_end <- c(nxt_end, cand_e)
        } else if (direct_step && !is_dir[[v]]) {
          best_s[[v]] <- cand_s
          best_e[[v]] <- cand_e
          is_dir[[v]] <- TRUE
          nxt_nodes <- c(nxt_nodes, v)
          nxt_start <- c(nxt_start, cand_s)
          nxt_end <- c(nxt_end, cand_e)
        } else if (direct_step == is_dir[[v]]) {
          new_s <- min(best_s[[v]], cand_s)
          new_e <- max(best_e[[v]], cand_e)
          if (new_s < best_s[[v]] || new_e > best_e[[v]]) {
            best_s[[v]] <- new_s
            best_e[[v]] <- new_e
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

  list(
    hits = which(seen & in_active),
    best_s = best_s,
    best_e = best_e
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
  rlang::check_installed("sf", "to measure geodesic containment overlaps.")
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
  rlang::check_installed("s2", "to compute spherical geodesic overlaps.")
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
  rlang::check_installed(c("sf", "s2"), "to convert polity geometries to s2.")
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
  rlang::check_installed("sf", "to measure containment overlap geometry.")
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
  rlang::check_installed("sf", "to compute geometry areas.")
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
  overlaps <- overlaps[
    !is.na(overlaps$parent_polity_code) &
      !is.na(overlaps$child_polity_code) &
      overlaps$parent_polity_code != overlaps$child_polity_code,
    c("parent_polity_code", "child_polity_code"),
    drop = FALSE
  ]
  overlaps <- vctrs::vec_unique(overlaps)
  if (nrow(overlaps) == 0L) {
    return(list(rows = rows, summary = .pcd_carved_empty(), n_cells = 0L))
  }
  key_vals <- rows[[key_col]]
  parents <- unique(overlaps$parent_polity_code)
  children <- unique(overlaps$child_polity_code)
  is_p <- !is.na(data.table::chmatch(key_vals, parents))
  is_c <- !is.na(data.table::chmatch(key_vals, children))
  if (!any(is_p) || !any(is_c)) {
    return(list(rows = rows, summary = .pcd_carved_empty(), n_cells = 0L))
  }

  rel_idx <- which(is_p | is_c)
  rel_cid <- vctrs::vec_group_id(
    tibble::new_tibble(
      list(lon = rows$lon[rel_idx], lat = rows$lat[rel_idx]),
      nrow = length(rel_idx)
    )
  )
  n_rel_cells <- max(rel_cid)
  has_p_c <- logical(n_rel_cells)
  has_c_c <- logical(n_rel_cells)
  has_p_c[rel_cid[is_p[rel_idx]]] <- TRUE
  has_c_c[rel_cid[is_c[rel_idx]]] <- TRUE
  shared_cids <- which(has_p_c & has_c_c)
  if (length(shared_cids) == 0L) {
    return(list(rows = rows, summary = .pcd_carved_empty(), n_cells = 0L))
  }

  sh_map <- integer(n_rel_cells)
  sh_map[shared_cids] <- seq_along(shared_cids)
  sh_cid_all <- sh_map[rel_cid]
  keep_sh <- sh_cid_all > 0L
  sh_rows <- rel_idx[keep_sh]
  sh_cid <- sh_cid_all[keep_sh]
  sh_codes <- key_vals[sh_rows]
  n_sh <- length(shared_cids)

  cp_dt <- data.table::data.table(
    .cid = sh_cid,
    .code = sh_codes,
    .land = rows$land_area_ha[sh_rows],
    .terr = rows$polity_area_ha[sh_rows]
  )
  agg <- cp_dt[,
    lapply(.SD, sum),
    by = c(".cid", ".code"),
    .SDcols = c(".land", ".terr")
  ]
  u_pol <- sort(unique(agg[[".code"]]))
  data.table::set(
    agg,
    j = ".rk",
    value = data.table::chmatch(agg[[".code"]], u_pol)
  )
  data.table::setorderv(agg, c(".cid", ".rk"))

  agg_cid <- agg[[".cid"]]
  agg_rk <- agg[[".rk"]]
  agg_land <- agg[[".land"]]
  agg_terr <- agg[[".terr"]]
  cell_counts <- tabulate(agg_cid, nbins = n_sh)
  cell_starts <- cumsum(c(1L, cell_counts[-n_sh]))
  sig_str <- .pcd_cell_signatures(agg_cid, agg_rk, cell_counts, cell_starts)
  sig_groups <- split(seq_len(n_sh), sig_str)

  n_agg <- nrow(agg)
  agg_lscale <- rep(1, n_agg)
  agg_tscale <- rep(1, n_agg)
  agg_drop <- logical(n_agg)
  n_carved_cells <- 0L
  log_p <- list()
  log_c <- list()
  log_n <- list()
  log_ha <- list()
  log_k <- 0L

  for (s_idx in sig_groups) {
    c0 <- s_idx[[1L]]
    m_pol <- cell_counts[[c0]]
    st0 <- cell_starts[[c0]]
    present_s <- u_pol[agg_rk[st0:(st0 + m_pol - 1L)]]
    active_pairs <- overlaps[
      overlaps$parent_polity_code %in%
        present_s &
        overlaps$child_polity_code %in% present_s,
      c("parent_polity_code", "child_polity_code"),
      drop = FALSE
    ]
    if (nrow(active_pairs) == 0L) {
      next
    }
    imm <- .pcd_transitive_reduce(active_pairs)
    n_k <- length(s_idx)
    n_carved_cells <- n_carved_cells + n_k
    s_starts <- cell_starts[s_idx]

    for (p in unique(imm$parent_polity_code)) {
      kids <- imm$child_polity_code[imm$parent_polity_code == p]
      p_slot <- match(p, present_s)
      p_rows <- s_starts + (p_slot - 1L)
      p_land <- agg_land[p_rows]
      p_terr <- agg_terr[p_rows]

      k_slots <- match(kids, present_s)
      sub_land <- numeric(n_k)
      sub_terr <- numeric(n_k)
      kid_lands <- vector("list", length(k_slots))
      for (j in seq_along(k_slots)) {
        k_rows <- s_starts + (k_slots[[j]] - 1L)
        kl <- agg_land[k_rows]
        kt <- agg_terr[k_rows]
        kl_eff <- data.table::fifelse(is.na(kl), 0, kl)
        kt_eff <- data.table::fifelse(is.na(kt), 0, kt)
        kid_lands[[j]] <- kl_eff
        sub_land <- sub_land + kl_eff
        sub_terr <- sub_terr + kt_eff
      }

      p_land_ok <- !is.na(p_land)
      p_terr_ok <- !is.na(p_terr)
      new_land <- pmax(p_land - sub_land, 0)
      new_terr <- pmax(p_terr - sub_terr, 0)
      agg_lscale[p_rows] <- data.table::fifelse(
        !p_land_ok,
        1,
        data.table::fifelse(p_land > 0, new_land / p_land, 0)
      )
      agg_tscale[p_rows] <- data.table::fifelse(
        !p_terr_ok,
        1,
        data.table::fifelse(p_terr > 0, new_terr / p_terr, 0)
      )
      agg_drop[p_rows] <- p_land_ok & p_land > 0 & new_land <= 0

      carved_total <- data.table::fifelse(
        p_land_ok & p_land > 0,
        p_land - new_land,
        0
      )
      pos_sub <- sub_land > 0
      for (j in seq_along(kids)) {
        per_kid <- data.table::fifelse(
          pos_sub,
          carved_total * (kid_lands[[j]] / sub_land),
          0
        )
        log_k <- log_k + 1L
        log_p[[log_k]] <- p
        log_c[[log_k]] <- kids[[j]]
        log_n[[log_k]] <- n_k
        log_ha[[log_k]] <- sum(per_kid)
      }
    }
  }

  m_agg <- agg[cp_dt, on = c(".cid", ".code"), which = TRUE]
  row_ls <- agg_lscale[m_agg]
  row_ts <- agg_tscale[m_agg]
  row_dr <- agg_drop[m_agg]
  changed <- row_ls != 1 | row_ts != 1 | row_dr
  if (any(changed)) {
    chg_rows <- sh_rows[changed]
    rows$land_area_ha[chg_rows] <- rows$land_area_ha[chg_rows] *
      row_ls[changed]
    rows$polity_area_ha[chg_rows] <- rows$polity_area_ha[chg_rows] *
      row_ts[changed]
  }
  if (any(row_dr)) {
    keep_out <- rep(TRUE, nrow(rows))
    keep_out[sh_rows[row_dr]] <- FALSE
    rows <- rows[keep_out, , drop = FALSE]
  }

  summary_tbl <- .pcd_summarise_carved_vecs(
    log_p,
    log_c,
    log_n,
    log_ha,
    year
  )
  list(
    rows = rows,
    summary = summary_tbl,
    n_cells = as.integer(n_carved_cells)
  )
}

.pcd_cell_signatures <- function(agg_cid, agg_rk, cell_counts, cell_starts) {
  n_sh <- length(cell_counts)
  sigs <- character(n_sh)
  c2 <- which(cell_counts == 2L)
  if (length(c2) > 0L) {
    st <- cell_starts[c2]
    sigs[c2] <- paste0(agg_rk[st], ",", agg_rk[st + 1L])
  }
  c3 <- which(cell_counts == 3L)
  if (length(c3) > 0L) {
    st <- cell_starts[c3]
    sigs[c3] <- paste0(agg_rk[st], ",", agg_rk[st + 1L], ",", agg_rk[st + 2L])
  }
  c1 <- which(cell_counts == 1L)
  if (length(c1) > 0L) {
    sigs[c1] <- as.character(agg_rk[cell_starts[c1]])
  }
  cm <- which(cell_counts >= 4L)
  if (length(cm) > 0L) {
    in_m <- agg_cid %in% cm
    sp <- split(agg_rk[in_m], agg_cid[in_m])
    sigs[as.integer(names(sp))] <- vapply(
      sp,
      paste,
      character(1L),
      collapse = ",",
      USE.NAMES = FALSE
    )
  }
  sigs
}

# Remove transitive edges `(p, c)` when an intermediate active polity `m`
# satisfies `(p, m)` and `(m, c)` on the same cell, so multi-level containment
# hierarchies subtract each descendant's area exactly once.
.pcd_transitive_reduce <- function(pairs) {
  pairs <- vctrs::vec_unique(pairs)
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

.pcd_summarise_carved_vecs <- function(log_p, log_c, log_n, log_ha, year) {
  if (length(log_p) == 0L) {
    return(.pcd_carved_empty())
  }
  p_vec <- unlist(log_p, use.names = FALSE)
  c_vec <- unlist(log_c, use.names = FALSE)
  n_vec <- unlist(log_n, use.names = FALSE)
  ha_vec <- unlist(log_ha, use.names = FALSE)
  key <- paste(p_vec, c_vec, sep = "\r")
  groups <- split(seq_along(key), key)
  first_i <- vapply(groups, `[[`, integer(1L), 1L, USE.NAMES = FALSE)
  p_out <- p_vec[first_i]
  c_out <- c_vec[first_i]
  cells_out <- vapply(
    groups,
    function(idx) as.integer(sum(n_vec[idx])),
    integer(1L),
    USE.NAMES = FALSE
  )
  ha_out <- vapply(
    groups,
    function(idx) sum(ha_vec[idx]),
    numeric(1L),
    USE.NAMES = FALSE
  )
  ord <- order(p_out, c_out)
  tibble::new_tibble(
    list(
      year = rep.int(as.integer(year), length(ord)),
      parent_polity_code = p_out[ord],
      child_polity_code = c_out[ord],
      cells = cells_out[ord],
      carved_land_ha = ha_out[ord]
    ),
    nrow = length(ord)
  )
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
