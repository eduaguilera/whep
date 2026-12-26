#' Find back-cast rows whose polity label and growth proxy describe different
#' territories
#'
#' @description
#' A pre-1962 WHEP row is a reconstruction with **two territorial references**
#' and they need not agree (whep#748):
#'
#' * its **level** is the area's reported value at the back-cast anchor, walked
#'   backwards by [fill_proxy_growth()], so it describes the territory that
#'   area had in `backcast_anchor`. That is the territory
#'   `reporting_polity_code` names by default, because [add_polity_code()]
#'   floors the polity lookup at the same anchor;
#' * its **year-on-year movement** is a ratio of LUH2 land, and under
#'   `build_primary_production(land_method = "present_day")` the `luh2-areas`
#'   pin is keyed on **present-day ISO3**, so the movement describes the
#'   territory that area has today.
#'
#' Wherever a territory changed after the anchor those are different polygons.
#' Nothing in a built table says so: [polity_coverage_gaps()] answers the
#' neighbouring question "was this polity live in the row's year", which is
#' true of far more rows and says nothing about whether the label's extent is
#' the extent the value was computed on. This reports the disagreement itself,
#' for a table that has already been built, so it can be sized without
#' re-deriving the crosswalk.
#'
#' No row is an error and none is dropped from any build. `drift_kind` says
#' what kind of disagreement a pair carries:
#'
#' - `"entity"`: the anchor polity and the reference polity are different
#'   entities, e.g. area 181 is labelled `SRH-1953-1964` (Southern Rhodesia)
#'   while its LUH2 movement is Zimbabwe's. The label can then overlap a
#'   sibling area's own published rows.
#' - `"interval"`: the same entity in two vintages, e.g. area 4 (Algeria) is
#'   labelled `DZA-1919-1962`, while its movement is `DZA-1962-2025`. The
#'   entity name matches and the polygon does not, which is the harder class
#'   to notice.
#' - `"unmapped_reference"`: the area resolves to no polity at
#'   `reference_year` at all, so what the movement describes cannot be named.
#'
#' The comparison is always against the anchor, whatever
#' `options(whep.backcast_polity = )` is set to. That switch decides which of
#' the two territories a published label names, and its `"present_day"` value
#' relabels exactly the pairs reported here whose reference polity is live in
#' `reference_year`, so this is also the list of rows it would move.
#'
#' A pair whose anchor polity is itself `NA` is **not** reported: that row has
#' no label to disagree with, and it is [polity_mapping_provenance()] and
#' [polity_coverage_gaps()] that account for it.
#'
#' `data_year_polity_code` is reported alongside, resolved unfloored, because
#' it is the third reference in play: `build_primary_production(land_method =
#' "historical_polity")` measures the `ha` half inside that polity's polygon
#' (see [build_historical_land_areas()]), so under that method the movement
#' describes `data_year_polity_code` rather than `reference_polity_code`.
#'
#' @section Only the back-cast era is reported:
#' A row at or after `backcast_anchor` carries a value its own year's territory
#' reported, resolved at its own year, so its label and its level agree by
#' construction and it is not a disagreement this function has anything to say
#' about. Such rows are filtered out, which is why a `table` holding no
#' pre-anchor year returns zero rows. A missing year column aborts rather than
#' returning zero rows for the same reason: an empty answer must mean "no
#' drift", never "nothing was supplied to look at".
#'
#' @param table A data frame carrying an area-code column and a year column.
#' @param code_column Name of the column holding numeric area codes. The
#'   column may hold either a FAOSTAT `area_code` or the `polity_area_code`
#'   bucket that published outputs are keyed by; both resolve through the same
#'   lookup.
#' @param year_column Name of the column holding years. Required: the whole
#'   question is year-dependent.
#' @param backcast_anchor First year of reported (non-back-cast) FAOSTAT data;
#'   passed to the same resolution [add_polity_code()] documents, and the year
#'   the level is anchored at.
#' @param reference_year The year whose territory the growth proxy describes.
#'   Defaults to `2023L`, [build_primary_production()]'s default `end_year`,
#'   i.e. the last year the published artifact covers, which is the vintage the
#'   present-day ISO3 keying of the `luh2-areas` pin resolves to. Measured on
#'   the shipped crosswalk the answer is identical for every reference year
#'   from 2014 to 2024, so the default is not load-bearing.
#'
#' @returns A tibble with one row per drifting `(area_code, year)`, ordered by
#'   area code and year, carrying `area_code`, `year`, `anchor_polity_code`,
#'   `anchor_polity_name`, `data_year_polity_code`, `reference_polity_code`,
#'   `reference_polity_name`, `drift_kind` and `n_rows`, the number of rows of
#'   `table` that pair carries. Zero rows means every pre-anchor row's label
#'   describes the same territory its growth proxy does.
#'
#' @seealso [polity_coverage_gaps()] for rows attributed to a polity not live
#'   in their year, and [polity_mapping_provenance()] for which authority a
#'   row's identity rests on.
#' @export
#' @examples
#' # Area 4 Algeria has historical periods before its present-day interval, so
#' # a pre-anchor 1850 row resolves differently at the anchor than at 2023.
#' polity_anchor_drift(
#'   tibble::tibble(
#'     area_code = c(4L, 4L, 11L),
#'     year = c(1850L, 2000L, 1850L),
#'     value = 1
#'   )
#' )
polity_anchor_drift <- function(
  table,
  code_column = "area_code",
  year_column = "year",
  backcast_anchor = 1961L,
  reference_year = 2023L
) {
  backcast_anchor <- .drift_validate_anchor(backcast_anchor)
  reference_year <- .drift_validate_ref_year(reference_year)
  pairs <- .anchor_drift_pairs(table, code_column, year_column, backcast_anchor)
  if (nrow(pairs) == 0L) {
    empty <- tibble::tibble(
      area_code = integer(0),
      year = integer(0),
      anchor_polity_code = character(0),
      anchor_polity_name = character(0),
      data_year_polity_code = character(0),
      reference_polity_code = character(0),
      reference_polity_name = character(0),
      drift_kind = character(0),
      n_rows = integer(0)
    )
    return(whep_carry_access(empty, table))
  }
  anchored <- .anchor_drift_resolve(pairs, backcast_anchor)
  data_year <- .anchor_drift_resolve(pairs, -Inf)
  # Re-resolve pairs with year replaced rather than joining on year-free
  # `area_code`, avoiding a year-blind territorial join.
  reference <- pairs |>
    dplyr::mutate(year = reference_year) |>
    .anchor_drift_resolve(-Inf)

  out <- tibble::tibble(
    area_code = pairs$area_code,
    year = pairs$year,
    anchor_polity_code = anchored$polity_code,
    anchor_polity_name = anchored$polity_name,
    data_year_polity_code = data_year$polity_code,
    reference_polity_code = reference$polity_code,
    reference_polity_name = reference$polity_name,
    n_rows = pairs$n_rows
  ) |>
    dplyr::filter(
      !is.na(.data$anchor_polity_code),
      is.na(.data$reference_polity_code) |
        .data$anchor_polity_code != .data$reference_polity_code
    ) |>
    dplyr::mutate(
      drift_kind = dplyr::case_when(
        is.na(.data$reference_polity_code) ~ "unmapped_reference",
        .polity_family(.data$anchor_polity_code) ==
          .polity_family(.data$reference_polity_code) ~ "interval",
        .default = "entity"
      ),
      .before = "n_rows"
    ) |>
    dplyr::arrange(.data$area_code, .data$year)
  whep_carry_access(out, table)
}

# ---- helpers ----------------------------------------------------------------

.drift_validate_anchor <- function(backcast_anchor) {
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
  if (is.finite(backcast_anchor) && backcast_anchor != trunc(backcast_anchor)) {
    cli::cli_abort(
      "{.arg backcast_anchor} must be a whole year or {.val -Inf}."
    )
  }
  backcast_anchor
}

.drift_validate_ref_year <- function(reference_year) {
  ok <- is.numeric(reference_year) &&
    length(reference_year) == 1L &&
    is.finite(reference_year) &&
    reference_year == trunc(reference_year) &&
    abs(reference_year) <= .Machine$integer.max
  if (!ok) {
    cli::cli_abort(
      "{.arg reference_year} must be a single finite whole year."
    )
  }
  as.integer(reference_year)
}

.drift_to_int <- function(x, col) {
  if (is.integer(x)) {
    return(x)
  }
  if (is.logical(x) && all(is.na(x))) {
    return(rep.int(NA_integer_, length(x)))
  }
  if (!is.numeric(x)) {
    cli::cli_abort(
      "Column {.field {col}} must be numeric, not {.cls {class(x)}}."
    )
  }
  fin <- is.finite(x)
  if (any(fin & x != trunc(x))) {
    cli::cli_abort("Column {.field {col}} must contain whole numbers.")
  }
  out <- rep.int(NA_integer_, length(x))
  in_range <- fin & abs(x) <= .Machine$integer.max
  out[in_range] <- as.integer(x[in_range])
  out
}

# The distinct pre-anchor `(area_code, year)` pairs of `table`, with the number
# of rows each carries.
#
# The year column is required rather than optional. Resolving without a year
# would give every pair the current mapping, which agrees with itself by
# construction: the function would return zero rows and read as "no
# disagreement" for a table that was never asked the question.
.anchor_drift_pairs <- function(
  table,
  code_column,
  year_column,
  backcast_anchor
) {
  if (!is.data.frame(table)) {
    cli::cli_abort("{.arg table} must be a data frame.")
  }
  if (!rlang::is_string(code_column) || !nzchar(code_column)) {
    cli::cli_abort("{.arg code_column} must be a single non-empty string.")
  }
  if (!rlang::has_name(table, code_column)) {
    cli::cli_abort(
      "Column {.field {code_column}} is required for {.arg table}.",
      class = "whep_anchor_drift_no_code"
    )
  }
  if (
    !is.null(year_column) &&
      (!rlang::is_string(year_column) || !nzchar(year_column))
  ) {
    cli::cli_abort("{.arg year_column} must be a single non-empty string.")
  }
  if (is.null(year_column) || !rlang::has_name(table, year_column)) {
    named <- if (is.null(year_column)) "year" else year_column
    cli::cli_abort(
      c(
        "Column {.field {named}} is required for {.arg table}.",
        x = "The disagreement this reports exists only before
             {.arg backcast_anchor}, so it cannot be read off a table with no
             year.",
        i = "Resolving without a year would return zero rows, which reads as
             {.q no drift} rather than as {.q nothing was supplied}."
      ),
      class = "whep_anchor_drift_no_year"
    )
  }
  if (identical(code_column, year_column)) {
    cli::cli_abort(
      "{.arg code_column} and {.arg year_column} must name different columns."
    )
  }
  area_vals <- .drift_to_int(.subset2(table, code_column), code_column)
  year_vals <- .drift_to_int(.subset2(table, year_column), year_column)
  tibble::tibble(area_code = area_vals, year = year_vals) |>
    dplyr::filter(!is.na(.data$year), .data$year < backcast_anchor) |>
    dplyr::summarise(n_rows = dplyr::n(), .by = c("area_code", "year")) |>
    dplyr::arrange(.data$area_code, .data$year)
}

# The polity each pair resolves to, in `pairs` order and one row per pair.
#
# Pinned to the anchor convention rather than following
# `options(whep.backcast_polity)`: under `"present_day"` the anchored resolution
# would BE the reference, and the function would report no drift for a table
# that has plenty.
.anchor_drift_resolve <- function(pairs, backcast_anchor) {
  res <- pairs |>
    dplyr::select("area_code", "year") |>
    data.table::as.data.table() |>
    .add_polity_columns_dt(
      code_col = "area_code",
      year_col = "year",
      include_unmapped = TRUE,
      backcast_anchor = backcast_anchor,
      backcast_polity = "anchor"
    )
  tibble::new_tibble(
    .subset(res, c("polity_code", "polity_name")),
    nrow = nrow(res)
  )
}
