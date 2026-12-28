#' Diagnose parent-reused-ISO3 partitions in the polity succession graph
#'
#' @description
#' Censuses every polity in `polities` whose direct successors include both its
#' own `iso3_code` and at least one distinct `iso3_code` (a parent-reused-ISO3
#' partition, such as `SUD-1956-2011` carrying `SDN` and succeeded by
#' `SDN-2011-2025` and `SSD-2011-2025`, or `SRB-2006-2008` carrying `SRB` and
#' succeeded by `SRB-2008-2025` and `KOS-2008-2025`, issue #933).
#'
#' For each partition, compares the legacy `"stop_at_iso3"` successor walk
#' against opt-in `"descend_partition"` against `iso3_codes` (or the live
#' polity ISO3 vocabulary when omitted), identifies any crosswalk reporting
#' periods that stop on that partition node, and lists ISO3 codes recovered or
#' still missing after descending. When `wpp_population` is supplied, adds
#' exact population totals under both policies at each partition's latest active
#' year covered by `wpp_population`.
#'
#' UN WPP 2024 publishes Kosovo under the ISO 3166-1 user-assigned code `"XKX"`,
#' whereas `whep-polities` publishes `KOS-2008-2025` under `iso3_code = "KOS"`.
#' Inputs carrying `"XKX"` are matched to `"KOS"` inside this diagnostic.
#'
#' @param iso3_codes Optional character vector of ISO3 codes published by the
#'   target source. Defaults to the unique ISO3 codes in `wpp_population` when
#'   supplied, or to the live polities' `iso3_code` values in `polities`
#'   otherwise.
#' @param wpp_population Optional population tibble with columns `year`,
#'   `iso3c`, and `population` (persons), such as the output of
#'   [read_wpp_population()]. Never reads disk or network on its own.
#' @param polities Polity table carrying `polity_code`, `polity_name`,
#'   `iso3_code`, `start_year`, `end_year`, and `successor`. Defaults to
#'   [whep::polities].
#' @param crosswalk Optional crosswalk table (defaults to
#'   [whep::polity_area_crosswalk]) used to report `in_crosswalk` and
#'   `crosswalk_dependents`. Set to `NULL` to skip crosswalk scanning.
#' @param max_depth Maximum successor-walk depth, default `12L`.
#'
#' @return A tibble sorted by `polity_code` with one row per parent-reused-ISO3
#'   partition: `polity_code`, `polity_name`, `own_iso3`, `start_year`,
#'   `end_year`, `direct_successors`, `direct_missed_iso3`, `in_crosswalk`,
#'   `crosswalk_dependents`, `iso3_stop`, `iso3_descend`, `n_iso3_stop`,
#'   `n_iso3_descend`, `recovered_iso3`, and `unreached_iso3`. When
#'   `wpp_population` is supplied, also includes `pop_year`, `pop_stop`,
#'   `pop_descend`, `pop_diff`, and `pop_pct_diff`.
#' @seealso [population_source_reach()], [read_wpp_population()], [polities].
#' @export
#' @examples
#' diag_tbl <- diagnose_reused_iso3_partitions()
#' diag_tbl[, c("polity_code", "own_iso3", "iso3_stop", "iso3_descend")]
# nolint start: object_length_linter.
diagnose_reused_iso3_partitions <- function(
  iso3_codes = NULL,
  wpp_population = NULL,
  polities = whep::polities,
  crosswalk = whep::polity_area_crosswalk,
  max_depth = 12L
) {
  # nolint end
  pol_tbl <- .ri3_check_polities(polities)
  max_depth <- .ri3_check_max_depth(max_depth)
  .ri3_check_crosswalk(crosswalk)
  wpp_tot <- if (is.null(wpp_population)) {
    NULL
  } else {
    .ri3_wpp_totals(wpp_population)
  }
  available <- .ri3_resolve_vocab(iso3_codes, wpp_tot, pol_tbl)
  edges <- .ri3_successor_edges(pol_tbl)
  iso3 <- .ri3_iso3_lookup(pol_tbl)
  census <- .ri3_code_reuse_table(edges, iso3)
  if (nrow(census) == 0L) {
    return(whep_carry_access(
      .ri3_empty_diag(with_wpp = !is.null(wpp_tot)),
      wpp_population,
      polities,
      crosswalk
    ))
  }
  reused_nodes <- census$polity_code
  cw_info <- .ri3_crosswalk_dependents(
    crosswalk,
    edges,
    iso3,
    available,
    max_depth,
    reused_nodes
  )
  p_idx <- match(reused_nodes, pol_tbl$polity_code)
  stop_traces <- purrr::map(
    rlang::set_names(reused_nodes),
    \(code) .ri3_walk_trace(code, edges, iso3, available, max_depth)
  )
  desc_traces <- purrr::map(
    rlang::set_names(reused_nodes),
    \(code) {
      .ri3_walk_trace(
        code,
        edges,
        iso3,
        available,
        max_depth,
        reused_nodes = reused_nodes
      )
    }
  )
  stop_iso <- purrr::map(
    stop_traces,
    \(tr) sort(unique(stats::na.omit(unname(iso3[tr$found]))))
  )
  desc_iso <- purrr::map(
    desc_traces,
    \(tr) sort(unique(stats::na.omit(unname(iso3[tr$found]))))
  )
  rec_iso <- purrr::map2(desc_iso, stop_iso, setdiff)
  unreach_iso <- purrr::map2(
    desc_traces,
    desc_iso,
    \(tr, reached) {
      leaf_iso <- sort(unique(stats::na.omit(unname(
        iso3[tr$unreached_leaves]
      ))))
      setdiff(leaf_iso, reached)
    }
  )
  out <- tibble::tibble(
    polity_code = reused_nodes,
    polity_name = as.character(pol_tbl$polity_name[p_idx]),
    own_iso3 = as.character(census$iso3_code),
    start_year = as.integer(pol_tbl$start_year[p_idx]),
    end_year = as.integer(pol_tbl$end_year[p_idx]),
    direct_successors = vapply(
      reused_nodes,
      \(code) paste(edges[[code]], collapse = "; "),
      character(1),
      USE.NAMES = FALSE
    ),
    direct_missed_iso3 = as.character(census$iso3_not_reached),
    in_crosswalk = reused_nodes %in% cw_info$period_codes,
    crosswalk_dependents = unname(cw_info$dependents[reused_nodes]),
    iso3_stop = .ri3_collapse_iso3(stop_iso),
    iso3_descend = .ri3_collapse_iso3(desc_iso),
    n_iso3_stop = as.integer(lengths(stop_iso)),
    n_iso3_descend = as.integer(lengths(desc_iso)),
    recovered_iso3 = .ri3_collapse_iso3(rec_iso),
    unreached_iso3 = .ri3_collapse_iso3(unreach_iso)
  )
  ord <- order(out$polity_code)
  out <- out[ord, , drop = FALSE]
  if (!is.null(wpp_tot)) {
    out <- .ri3_attach_wpp_pop(
      out,
      stop_iso[out$polity_code],
      desc_iso[out$polity_code],
      wpp_tot
    )
  }
  whep_carry_access(out, wpp_population, polities, crosswalk)
}

# ---- Private helpers -------------------------------------------------------

# UN WPP 2024 publishes Kosovo under the ISO 3166-1 user-assigned code "XKX",
# whereas whep-polities publishes KOS-2008-2025 under iso3_code = "KOS" (#933).
.ri3_wpp_iso3_aliases <- function() {
  c(XKX = "KOS")
}

.ri3_normalize_iso3 <- function(codes) {
  out <- as.character(codes)
  aliases <- .ri3_wpp_iso3_aliases()
  hit <- !is.na(out) & out %in% names(aliases)
  if (any(hit)) {
    out[hit] <- unname(aliases[out[hit]])
  }
  out
}

# Resolve `(iso3c, year)` pairs directly against `whep::polities` by
# `iso3_code` (after applying `.ri3_wpp_iso3_aliases()`). Prefers an active
# interval `[start_year, end_year)`, then the nearest not-yet-started period,
# then the most recently ended period -- matching `add_polity_code()`.
.ri3_resolve_iso3_year_polity <- function(
  iso3c,
  year,
  polities = whep::polities
) {
  n <- length(iso3c)
  if (n == 0L) {
    return(character(0))
  }
  pol_tbl <- .ri3_drop_geometry(polities)
  ok <- !is.na(pol_tbl$polity_code) &
    !is.na(pol_tbl$iso3_code) &
    !is.na(pol_tbl$start_year) &
    !is.na(pol_tbl$end_year)
  pol_tbl <- pol_tbl[ok, , drop = FALSE]
  by_iso <- split(seq_len(nrow(pol_tbl)), as.character(pol_tbl$iso3_code))
  canon <- .ri3_normalize_iso3(iso3c)
  yr_int <- as.integer(year)
  vapply(
    seq_len(n),
    function(i) {
      code <- canon[[i]]
      yr <- yr_int[[i]]
      if (is.na(code) || is.na(yr)) {
        return(NA_character_)
      }
      idx <- by_iso[[code]]
      if (is.null(idx) || length(idx) == 0L) {
        return(NA_character_)
      }
      .ri3_pick_polity_row(pol_tbl[idx, , drop = FALSE], yr)
    },
    character(1),
    USE.NAMES = FALSE
  )
}

.ri3_pick_polity_row <- function(sub_tbl, yr) {
  sy <- as.integer(sub_tbl$start_year)
  ey <- as.integer(sub_tbl$end_year)
  active <- which(sy <= yr & yr < ey)
  if (length(active) > 0L) {
    cand <- sub_tbl[active, , drop = FALSE]
    ord <- order(
      -as.integer(cand$end_year),
      as.integer(cand$end_year) - as.integer(cand$start_year),
      as.character(cand$polity_code)
    )
    return(as.character(cand$polity_code[[ord[[1L]]]]))
  }
  future <- which(sy > yr)
  if (length(future) > 0L) {
    cand <- sub_tbl[future, , drop = FALSE]
    ord <- order(
      as.integer(cand$start_year) - yr,
      -as.integer(cand$end_year),
      as.character(cand$polity_code)
    )
    return(as.character(cand$polity_code[[ord[[1L]]]]))
  }
  ord <- order(
    yr - (ey - 1L),
    -sy,
    as.character(sub_tbl$polity_code)
  )
  as.character(sub_tbl$polity_code[[ord[[1L]]]])
}

.ri3_drop_geometry <- function(tbl) {
  cols <- as.list(tbl)
  is_geom <- vapply(
    cols,
    \(col) inherits(col, "sfc"),
    logical(1),
    USE.NAMES = FALSE
  ) |
    names(cols) %in% attr(tbl, "sf_column")
  tibble::as_tibble(cols[!is_geom])
}

.ri3_check_polities <- function(polities) {
  if (!is.data.frame(polities)) {
    cli::cli_abort(
      "{.arg polities} must be a data frame.",
      class = "whep_reused_iso3_polities"
    )
  }
  pol_tbl <- .ri3_drop_geometry(polities)
  .check_columns(
    pol_tbl,
    c(
      "polity_code",
      "polity_name",
      "iso3_code",
      "start_year",
      "end_year",
      "successor"
    ),
    "polities"
  )
  codes <- as.character(pol_tbl$polity_code)
  if (anyNA(codes) || any(!nzchar(trimws(codes)))) {
    cli::cli_abort(
      "{.field polity_code} in {.arg polities} must not contain missing or blank values.",
      class = "whep_reused_iso3_polities"
    )
  }
  if (anyDuplicated(codes) > 0L) {
    dups <- unique(codes[duplicated(codes)])
    cli::cli_abort(
      "{.arg polities} contains duplicate {.field polity_code} value{?s}: {.val {dups}}.",
      class = "whep_reused_iso3_polities"
    )
  }
  pol_tbl
}

.ri3_check_crosswalk <- function(crosswalk) {
  if (is.null(crosswalk)) {
    return(invisible(NULL))
  }
  if (!is.data.frame(crosswalk)) {
    cli::cli_abort(
      "{.arg crosswalk} must be a data frame or {.code NULL}.",
      class = "whep_reused_iso3_crosswalk"
    )
  }
  nms <- names(crosswalk)
  start_col <- if ("map_year_start" %in% nms) {
    "map_year_start"
  } else if ("start_year" %in% nms) {
    "start_year"
  } else {
    "map_year_start"
  }
  end_col <- if ("map_year_end" %in% nms) {
    "map_year_end"
  } else if ("end_year" %in% nms) {
    "end_year"
  } else {
    "map_year_end"
  }
  .check_columns(
    crosswalk,
    c("polity_code", "polity_name", "iso3_code", start_col, end_col),
    "crosswalk"
  )
  invisible(crosswalk)
}

.ri3_check_max_depth <- function(max_depth) {
  if (
    !is.numeric(max_depth) ||
      length(max_depth) != 1L ||
      is.na(max_depth) ||
      !is.finite(max_depth) ||
      max_depth < 1 ||
      max_depth != round(max_depth)
  ) {
    cli::cli_abort(
      "{.arg max_depth} must be a positive whole number.",
      class = "whep_reused_iso3_depth"
    )
  }
  as.integer(max_depth)
}

.ri3_wpp_totals <- function(wpp_population) {
  if (!is.data.frame(wpp_population)) {
    cli::cli_abort(
      "{.arg wpp_population} must be a data frame.",
      class = "whep_reused_iso3_wpp"
    )
  }
  .check_columns(
    wpp_population,
    c("year", "iso3c", "population"),
    "wpp_population"
  )
  tibble::as_tibble(wpp_population) |>
    dplyr::transmute(
      year = as.integer(.data$year),
      iso3c = .ri3_normalize_iso3(.data$iso3c),
      population = as.numeric(.data$population)
    ) |>
    dplyr::filter(
      !is.na(.data$year),
      !is.na(.data$iso3c),
      nzchar(.data$iso3c),
      is.finite(.data$population),
      .data$population > 0
    ) |>
    dplyr::summarise(
      population = sum(.data$population),
      .by = c("year", "iso3c")
    )
}

.ri3_resolve_vocab <- function(iso3_codes, wpp_tot, pol_tbl) {
  if (!is.null(iso3_codes)) {
    if (!is.character(iso3_codes) || length(iso3_codes) == 0L) {
      cli::cli_abort(
        "{.arg iso3_codes} must be a non-empty character vector of ISO3 codes.",
        class = "whep_bad_iso3_vocabulary"
      )
    }
    clean <- iso3_codes[!is.na(iso3_codes) & nzchar(trimws(iso3_codes))]
    if (length(clean) == 0L) {
      cli::cli_abort(
        "{.arg iso3_codes} must contain at least one non-missing, non-blank ISO3 code.",
        class = "whep_bad_iso3_vocabulary"
      )
    }
    return(sort(unique(.ri3_normalize_iso3(trimws(clean)))))
  }
  if (!is.null(wpp_tot)) {
    return(sort(unique(wpp_tot$iso3c)))
  }
  end_yrs <- as.integer(pol_tbl$end_year)
  if (!any(!is.na(end_yrs))) {
    return(character(0))
  }
  max_end <- max(end_yrs, na.rm = TRUE)
  live <- !is.na(end_yrs) &
    end_yrs >= max_end &
    !is.na(pol_tbl$iso3_code)
  sort(unique(as.character(pol_tbl$iso3_code[live])))
}

.ri3_successor_edges <- function(pol_tbl) {
  succ <- stringr::str_split(as.character(pol_tbl$successor), "\\s*;\\s*")
  succ <- purrr::map(
    succ,
    \(codes) {
      trimmed <- stringr::str_trim(codes)
      trimmed[!is.na(trimmed) & nzchar(trimmed)]
    }
  )
  rlang::set_names(succ, as.character(pol_tbl$polity_code))
}

.ri3_iso3_lookup <- function(pol_tbl) {
  rlang::set_names(
    as.character(pol_tbl$iso3_code),
    as.character(pol_tbl$polity_code)
  )
}

.ri3_crosswalk_dependents <- function(
  crosswalk,
  edges,
  iso3,
  available,
  max_depth,
  reused_nodes
) {
  empty_deps <- rlang::set_names(
    rep(NA_character_, length(reused_nodes)),
    reused_nodes
  )
  if (is.null(crosswalk)) {
    return(list(period_codes = character(0), dependents = empty_deps))
  }
  .ri3_check_crosswalk(crosswalk)
  periods <- .reporting_periods(crosswalk)
  period_codes <- unique(as.character(periods$polity_code))
  if (length(period_codes) == 0L) {
    return(list(period_codes = character(0), dependents = empty_deps))
  }
  stops <- purrr::map(
    rlang::set_names(period_codes),
    \(code) .ri3_walk_trace(code, edges, iso3, available, max_depth)$found
  )
  deps <- vapply(
    reused_nodes,
    function(node) {
      hits <- sort(period_codes[vapply(
        stops[period_codes],
        \(s) node %in% s,
        logical(1),
        USE.NAMES = FALSE
      )])
      if (length(hits) == 0L) {
        NA_character_
      } else {
        paste(hits, collapse = "; ")
      }
    },
    character(1),
    USE.NAMES = TRUE
  )
  list(period_codes = period_codes, dependents = deps)
}

.ri3_collapse_iso3 <- function(iso_list) {
  out <- vapply(
    iso_list,
    \(codes) paste(codes, collapse = ", "),
    character(1),
    USE.NAMES = FALSE
  )
  dplyr::na_if(out, "")
}

.ri3_empty_diag <- function(with_wpp = FALSE) {
  out <- tibble::tibble(
    polity_code = character(),
    polity_name = character(),
    own_iso3 = character(),
    start_year = integer(),
    end_year = integer(),
    direct_successors = character(),
    direct_missed_iso3 = character(),
    in_crosswalk = logical(),
    crosswalk_dependents = character(),
    iso3_stop = character(),
    iso3_descend = character(),
    n_iso3_stop = integer(),
    n_iso3_descend = integer(),
    recovered_iso3 = character(),
    unreached_iso3 = character()
  )
  if (isTRUE(with_wpp)) {
    out$pop_year <- integer()
    out$pop_stop <- numeric()
    out$pop_descend <- numeric()
    out$pop_diff <- numeric()
    out$pop_pct_diff <- numeric()
  }
  out
}

.ri3_attach_wpp_pop <- function(out, stop_iso, desc_iso, wpp_tot) {
  wpp_years <- sort(unique(wpp_tot$year))
  by_year <- split(wpp_tot, wpp_tot$year)
  part_codes <- purrr::map2(stop_iso, desc_iso, \(s, d) unique(c(s, d)))
  pop_year <- purrr::pmap_int(
    list(out$start_year, out$end_year, part_codes),
    \(sy, ey, codes) .ri3_pick_pop_year(sy, ey, codes, by_year, wpp_years)
  )
  pop_stop <- purrr::map2_dbl(
    stop_iso,
    pop_year,
    \(codes, yr) {
      if (is.na(yr)) {
        NA_real_
      } else {
        .ri3_sum_iso3_pop(codes, by_year[[as.character(yr)]])
      }
    }
  )
  pop_descend <- purrr::map2_dbl(
    desc_iso,
    pop_year,
    \(codes, yr) {
      if (is.na(yr)) {
        NA_real_
      } else {
        .ri3_sum_iso3_pop(codes, by_year[[as.character(yr)]])
      }
    }
  )
  pop_diff <- pop_descend - pop_stop
  pop_pct_diff <- dplyr::if_else(
    !is.na(pop_stop) & pop_stop > 0,
    100 * pop_diff / pop_stop,
    NA_real_
  )
  out$pop_year <- unname(pop_year)
  out$pop_stop <- unname(pop_stop)
  out$pop_descend <- unname(pop_descend)
  out$pop_diff <- unname(pop_diff)
  out$pop_pct_diff <- unname(pop_pct_diff)
  out
}

.ri3_sum_iso3_pop <- function(codes, yr_tbl) {
  if (length(codes) == 0L || is.null(yr_tbl) || nrow(yr_tbl) == 0L) {
    return(NA_real_)
  }
  idx <- match(codes, yr_tbl$iso3c)
  if (anyNA(idx)) {
    return(NA_real_)
  }
  sum(yr_tbl$population[idx])
}

.ri3_pick_pop_year <- function(sy, ey, codes, by_year, wpp_years) {
  if (
    is.na(sy) || is.na(ey) || length(codes) == 0L || length(wpp_years) == 0L
  ) {
    return(NA_integer_)
  }
  in_span <- wpp_years[wpp_years >= sy & wpp_years < ey]
  if (length(in_span) == 0L) {
    return(NA_integer_)
  }
  has_all <- vapply(
    in_span,
    \(yr) all(codes %in% by_year[[as.character(yr)]]$iso3c),
    logical(1L),
    USE.NAMES = FALSE
  )
  if (any(has_all)) {
    return(as.integer(max(in_span[has_all])))
  }
  has_any <- vapply(
    in_span,
    \(yr) any(codes %in% by_year[[as.character(yr)]]$iso3c),
    logical(1L),
    USE.NAMES = FALSE
  )
  if (any(has_any)) {
    return(as.integer(max(in_span[has_any])))
  }
  NA_integer_
}
