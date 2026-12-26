# Test-only polity resolution conflict checkers (moved out of R/polities.R).

.area_year_polity_conflicts <- function(crosswalk = NULL) {
  cw <- if (is.null(crosswalk)) {
    whep:::.polity_crosswalk(include_unmapped = TRUE)
  } else {
    crosswalk
  }
  cw <- tibble::as_tibble(cw)
  keep <- !is.na(cw$area_code) &
    !is.na(cw$polity_code) &
    !is.na(cw$polity_start_year) &
    !is.na(cw$polity_end_year)
  cw <- cw[keep, ]
  handover <- if (
    all(rlang::has_name(cw, c("map_year_start", "map_year_end")))
  ) {
    whep:::.polity_map_handover(
      cw$area_code,
      cw$map_year_start,
      cw$map_year_end
    )
  } else {
    Inf
  }
  .area_year_span_conflicts(tibble::tibble(
    area_code = cw$area_code,
    polity_code = cw$polity_code,
    span_start = cw$polity_start_year,
    span_end = pmin(cw$polity_end_year, handover)
  ))
}

.reporting_era_years <- function(crosswalk) {
  seq.int(
    eval(formals(whep::add_polity_code)$backcast_anchor),
    max(as.integer(crosswalk$polity_end_year), na.rm = TRUE)
  )
}

.polity_join_conflicts <- function(crosswalk = NULL, years = NULL) {
  cw <- if (is.null(crosswalk)) {
    whep:::.polity_crosswalk(include_unmapped = TRUE)
  } else {
    crosswalk
  }
  cw <- tibble::as_tibble(cw)
  if (is.null(years)) {
    years <- .reporting_era_years(cw)
  }
  if (length(years) == 0L) {
    return(.empty_conflict_frame())
  }
  if (!rlang::has_name(cw, "map_year_end")) {
    cw$map_year_end <- NA_integer_
  }
  if (!rlang::has_name(cw, "map_year_start")) {
    cw$map_year_start <- NA_integer_
  }
  if (!rlang::has_name(cw, "applies_from_year")) {
    cw$applies_from_year <- NA_integer_
  }
  cw <- cw[!is.na(cw$area_code) & !is.na(cw$polity_code), ]
  span_end <- pmin(
    whep:::.polity_join_end_year(
      cw$polity_end_year,
      cw$map_year_end,
      cw$polity_code %in% whep:::.open_polity_codes()
    ),
    whep:::.polity_map_handover(
      cw$area_code,
      cw$map_year_start,
      cw$map_year_end
    )
  )
  span_start <- whep:::.polity_join_start_year(
    cw$polity_start_year,
    cw$applies_from_year
  )
  out <- .area_year_span_conflicts(tibble::tibble(
    area_code = cw$area_code,
    polity_code = cw$polity_code,
    span_start = pmax(span_start, min(years)),
    span_end = pmin(span_end, max(years) + 1)
  ))
  out[out$year %in% as.integer(years), , drop = FALSE]
}

.bucket_year_polity_conflicts <- function(years = NULL) {
  cw <- whep:::.polity_crosswalk(include_unmapped = TRUE)
  if (is.null(years)) {
    years <- .reporting_era_years(cw)
  }
  if (length(years) == 0L) {
    out <- .empty_conflict_frame()
    names(out)[names(out) == "area_code"] <- "polity_area_code"
    return(out)
  }
  areas <- sort(unique(stats::na.omit(cw$area_code)))
  grid <- tibble::tibble(
    area_code = rep(as.integer(areas), each = length(years)),
    year = rep(as.integer(years), times = length(areas))
  )
  resolved <- tibble::as_tibble(whep::add_polity_code(grid))
  resolved <- resolved[
    !is.na(resolved$polity_code) & !is.na(resolved$polity_area_code),
  ]
  out <- .summarise_conflicts(tibble::tibble(
    area_code = resolved$polity_area_code,
    year = resolved$year,
    polity_code = resolved$polity_code
  ))
  names(out)[names(out) == "area_code"] <- "polity_area_code"
  out
}

.area_year_span_conflicts <- function(spans) {
  spans <- unique(spans[!is.na(spans$span_start) & !is.na(spans$span_end), ])
  if (nrow(spans) == 0L) {
    return(.empty_conflict_frame())
  }
  if (any(!is.finite(spans$span_start) | !is.finite(spans$span_end))) {
    cli::cli_abort("Span bounds must be finite.")
  }
  long <- Map(
    function(a, p, s, e) {
      if (e <= s) {
        return(NULL)
      }
      tibble::tibble(
        area_code = a,
        year = seq.int(s, e - 1L),
        polity_code = p
      )
    },
    spans$area_code,
    spans$polity_code,
    as.integer(spans$span_start),
    as.integer(spans$span_end)
  )
  long <- long[!vapply(long, is.null, logical(1))]
  if (length(long) == 0L) {
    return(.empty_conflict_frame())
  }
  .summarise_conflicts(dplyr::bind_rows(long))
}

.summarise_conflicts <- function(long) {
  long <- unique(long)
  key <- paste(long$area_code, long$year, sep = ":")
  counts <- table(key)
  dup <- names(counts)[counts > 1L]
  if (length(dup) == 0L) {
    return(.empty_conflict_frame())
  }

  hit <- long[key %in% dup, ]
  hit <- hit[order(hit$area_code, hit$year, hit$polity_code), ]
  agg <- stats::aggregate(
    polity_code ~ area_code + year,
    data = hit,
    FUN = function(x) paste(sort(unique(x)), collapse = ", ")
  )
  names(agg)[names(agg) == "polity_code"] <- "polity_codes"
  agg$n <- lengths(strsplit(agg$polity_codes, ", ", fixed = TRUE))
  agg <- agg[order(-agg$n, agg$area_code, agg$year), ]
  tibble::as_tibble(agg[, c("area_code", "year", "n", "polity_codes")])
}

.empty_conflict_frame <- function() {
  tibble::tibble(
    area_code = integer(0),
    year = integer(0),
    n = integer(0),
    polity_codes = character(0)
  )
}
