#' Report which authority a row's territorial identity rests on
#'
#' @description
#' [polity_area_crosswalk] combines the upstream FAOSTAT-to-polity map with
#' prefix-matched rows for periods or areas the map does not declare, and its
#' `mapping_source` column records which:
#'
#' - `"upstream_map"`: a row of `faostat_area_polity_map.csv` in
#'   `eduaguilera/whep-polities`. Upstream's statement about the territory.
#' - `"prefix_fallback"`: WHEP's own ISO3-prefix match for statistical buckets
#'   and non-reporting territories absent from the upstream map (`901-906`,
#'   `999`, and `area_code = NA` rows). No real reporting country falls here.
#'
#' Counting crosswalk rows overstates exposure, because most manufactured
#' rows are never picked. This reports the provenance of the **resolution**: for
#' each `(area_code, year)`, the class of the crosswalk row that
#' [add_polity_code()] actually selected, which is what a published value rests
#' on.
#'
#' @section Authority:
#' `authority` collapses `mapping_source` to the question "who said so":
#'
#' - `"upstream"`: `"upstream_map"`.
#' - `"whep_prefix"`: `"prefix_fallback"`.
#' - `"unresolved"`: the area resolves to no polity, so nothing was said.
#'
#' An unrecognised `mapping_source` aborts rather than being folded into one of
#' these, so a new class of manufactured row cannot arrive already classified.
#'
#' @param table A data frame carrying an area-code column, and a year column if
#'   the resolution is to be year-aware. `NULL` (the default) reports over the
#'   crosswalk's own `(area_code, year)` grid instead, one row per pair, which
#'   is the provenance of the mapping rather than of a build.
#' @param code_column Name of the column holding numeric area codes.
#' @param year_column Name of the column holding years. Set to `NULL`, or leave
#'   it absent from `table`, to use the current/default mapping.
#' @param backcast_anchor First year of reported (non-back-cast) FAOSTAT data;
#'   passed to the same resolution [add_polity_code()] documents. Set to `-Inf`
#'   to resolve strictly by data year against the upstream map spans. The
#'   territory a pre-anchor row is resolved to follows
#'   `options(whep.backcast_polity = )`, as the builds' labels do.
#'
#' @returns A tibble with one row per resolved `(area_code, year)`, ordered by
#'   area code and year, carrying `area_code`, `year`, `polity_code`,
#'   `mapping_source`, `authority`, `mapping_status` and `n_rows`, the number of
#'   rows of `table` that pair carries (always 1 when `table` is `NULL`).
#'
#' @seealso [add_polity_code()] for the resolution itself, and
#'   [polity_coverage_gaps()] for the rows whose polity is a nearest-period
#'   stand-in.
#' @export
#' @examples
#' # Reporting areas resolve through the upstream FAOSTAT map; only synthetic
#' # regional/ROW buckets (e.g. 999) use `"whep_prefix"`.
#' polity_mapping_provenance(
#'   tibble::tibble(area_code = c(238L, 999L), year = 2000L, value = 1)
#' )
#'
#' # The headline is one summarise away.
#' polity_mapping_provenance(
#'   tibble::tibble(area_code = c(11L, 999L), year = 1990L)
#' ) |>
#'   dplyr::summarise(n_rows = sum(n_rows), .by = authority)
polity_mapping_provenance <- function(
  table = NULL,
  code_column = "area_code",
  year_column = "year",
  backcast_anchor = 1961L
) {
  backcast_anchor <- .provenance_validate_anchor(backcast_anchor)
  keys <- .provenance_keys(table, code_column, year_column)
  res_dt <- .add_polity_columns_dt(
    keys,
    code_col = "area_code",
    year_col = if (rlang::has_name(keys, "year")) "year" else NULL,
    include_unmapped = TRUE,
    backcast_anchor = backcast_anchor,
    backcast_polity = .backcast_polity_mode()
  )
  resolved <- tibble::new_tibble(
    .subset(res_dt, seq_along(res_dt)),
    nrow = nrow(res_dt)
  )
  if (!rlang::has_name(resolved, "year")) {
    resolved <- dplyr::mutate(resolved, year = NA_integer_)
  }
  out <- .attach_mapping_source(resolved) |>
    dplyr::mutate(authority = .mapping_authority(.data$mapping_source)) |>
    dplyr::summarise(
      n_rows = dplyr::n(),
      .by = c(
        "area_code",
        "year",
        "polity_code",
        "mapping_source",
        "authority",
        "mapping_status"
      )
    ) |>
    dplyr::arrange(.data$area_code, .data$year)
  if (is.null(table)) {
    return(out)
  }
  whep_carry_access(out, table)
}

# ---- helpers ----------------------------------------------------------------

.provenance_validate_anchor <- function(backcast_anchor) {
  ok <- is.numeric(backcast_anchor) &&
    length(backcast_anchor) == 1L &&
    !is.na(backcast_anchor) &&
    (is.finite(backcast_anchor) ||
      identical(as.numeric(backcast_anchor), -Inf))
  if (!ok) {
    cli::cli_abort(
      "{.arg backcast_anchor} must be a single finite number or {.val -Inf}."
    )
  }
  backcast_anchor
}

.provenance_check_col <- function(x, col) {
  if (is.logical(x) && all(is.na(x))) {
    return(rep.int(NA_integer_, length(x)))
  }
  if (!is.numeric(x)) {
    cli::cli_abort(
      "Column {.field {col}} must be numeric, not {.cls {class(x)}}."
    )
  }
  x
}

# The two key columns the resolution needs, renamed to the names the resolver
# uses, or the crosswalk's own grid when the caller has no table.
.provenance_keys <- function(table, code_column, year_column) {
  if (is.null(table)) {
    return(.provenance_grid())
  }
  if (!is.data.frame(table)) {
    cli::cli_abort("{.arg table} must be a data frame or {.val NULL}.")
  }
  if (!rlang::is_string(code_column) || !nzchar(code_column)) {
    cli::cli_abort("{.arg code_column} must be a single non-empty string.")
  }
  if (
    !is.null(year_column) &&
      (!rlang::is_string(year_column) || !nzchar(year_column))
  ) {
    cli::cli_abort(
      "{.arg year_column} must be a single non-empty string or {.val NULL}."
    )
  }
  if (!is.null(year_column) && identical(code_column, year_column)) {
    cli::cli_abort(
      "{.arg code_column} and {.arg year_column} must name different columns."
    )
  }
  if (!rlang::has_name(table, code_column)) {
    cli::cli_abort(
      "Column {.field {code_column}} is required for {.arg table}."
    )
  }
  has_year <- !is.null(year_column) && rlang::has_name(table, year_column)
  area_vals <- .provenance_check_col(
    .subset2(table, code_column),
    code_column
  )
  if (!has_year) {
    return(tibble::tibble(area_code = area_vals))
  }
  year_vals <- .provenance_check_col(
    .subset2(table, year_column),
    year_column
  )
  tibble::tibble(area_code = area_vals, year = year_vals)
}

# Every reporting area the crosswalk names, over every year WHEP publishes.
#
# The lower bound is the package's own first year rather than the crosswalk's,
# so the grid covers the back-cast era the manufactured periods were built for;
# the upper bound is the open-period sentinel, read from the data for the same
# reason `.reporting_era_years()` reads it (a literal stops covering the newest
# year the next time the snapshot moves).
.provenance_grid <- function() {
  crosswalk <- .polity_crosswalk(include_unmapped = TRUE)
  raw_areas <- crosswalk$area_code
  areas <- sort(unique(as.integer(raw_areas[is.finite(raw_areas)])))
  raw_ends <- crosswalk$polity_end_year
  end_years <- as.integer(raw_ends[is.finite(raw_ends)])
  if (
    length(areas) == 0L ||
      length(end_years) == 0L ||
      max(end_years) < .whep_first_year
  ) {
    return(tibble::tibble(area_code = integer(0), year = integer(0)))
  }
  years <- seq.int(.whep_first_year, max(end_years))
  tidyr::expand_grid(
    area_code = areas,
    year = as.integer(years)
  )
}

# The provenance of the row the resolver picked, read off that row.
#
# Keyed on the crosswalk row's own identity -- the area plus the polity PERIOD --
# rather than on the area alone, because an area carries several periods and
# they need not share a source. The key is unique in the shipped crosswalk
# (0 duplicate `(area_code, polity_code, polity_start_year, polity_end_year)`
# tuples), so this cannot multiply rows.
.attach_mapping_source <- function(resolved) {
  cw <- .polity_crosswalk(include_unmapped = TRUE)
  sources <- tibble::new_tibble(.subset(cw, seq_along(cw)), nrow = nrow(cw)) |>
    dplyr::filter(!is.na(.data$area_code), !is.na(.data$polity_code)) |>
    dplyr::select(
      "area_code",
      "polity_code",
      "polity_start_year",
      "polity_end_year",
      "mapping_source"
    )
  if (nrow(sources) > 1L) {
    tup_key <- paste(
      sources$area_code,
      sources$polity_code,
      sources$polity_start_year,
      sources$polity_end_year,
      sep = "\r"
    )
    dup <- duplicated(tup_key)
    if (any(dup)) {
      first_idx <- match(tup_key[dup], tup_key)
      src_dup <- sources$mapping_source[dup]
      src_first <- sources$mapping_source[first_idx]
      same <- (is.na(src_dup) & is.na(src_first)) |
        (!is.na(src_dup) & !is.na(src_first) & src_dup == src_first)
      if (any(!same)) {
        cli::cli_abort(
          "Conflicting {.field mapping_source} values for duplicate crosswalk
           period rows."
        )
      }
      sources <- sources[!dup, , drop = FALSE]
    }
  }
  resolved |>
    dplyr::left_join(
      sources,
      by = c(
        "area_code",
        "polity_code",
        "polity_start_year",
        "polity_end_year"
      )
    )
}

# Who said so, for each class of crosswalk row. Adding a class here is a
# statement that WHEP may manufacture rows of that kind, so a new
# `mapping_source` aborts instead of landing in whichever bucket looks nearest.
.mapping_source_authority <- function() {
  tibble::tribble(
    ~mapping_source,   ~authority,
    "upstream_map",    "upstream",
    "prefix_fallback", "whep_prefix"
  )
}

.mapping_authority <- function(mapping_source) {
  known <- .mapping_source_authority()
  unknown <- setdiff(
    unique(mapping_source[!is.na(mapping_source)]),
    known$mapping_source
  )
  if (length(unknown) > 0L) {
    # No cli pluralisation markers: `{?s}` needs a quantity in the bullet it
    # sits in, and the second bullet interpolates none, which aborts cli itself
    # with "Cannot pluralize without a quantity" instead of reporting the value.
    cli::cli_abort(c(
      "Unrecognised {.field mapping_source} in the crosswalk:
       {.val {unknown}}.",
      "i" = "Classify each one in {.fn .mapping_source_authority}. A new class
             of crosswalk row is a new statement about who decided the
             territory, not a detail."
    ))
  }
  out <- known$authority[match(mapping_source, known$mapping_source)]
  dplyr::coalesce(out, "unresolved")
}
