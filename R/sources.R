#' Trade data sources
#'
#' @description
#' Create a new dataframe where each row has a year range into one where each
#' row is a single year, effectively 'expanding' the whole year range.
#'
#' @param trade_sources A tibble dataframe where each row contains the
#'   year range.
#'
#' @returns A tibble dataframe where each row corresponds to a single year for
#'   a given source.
#'
#' @export
#'
#' @examples
#' trade_sources <- tibble::tibble(
#'   Name = c("a", "b", "c"),
#'   Trade = c("t1", "t2", "t3"),
#'   Info_Format = c("year", "partial_series", "year"),
#'   Timeline_Start = c(1, 1, 2),
#'   Timeline_End = c(3, 4, 5),
#'   Timeline_Freq = c(1, 1, 2),
#'   `Imp/Exp` = "Imp",
#'   SACO_link = NA,
#' )
#' expand_trade_sources(trade_sources)
expand_trade_sources <- function(trade_sources) {
  tbl <- .sources_as_tibble(trade_sources, "trade_sources")
  if (dplyr::is_grouped_df(tbl)) {
    tbl <- dplyr::ungroup(tbl) |> whep_carry_access(tbl)
  }
  req_cols <- c(
    "Name",
    "Trade",
    "Info_Format",
    "Timeline_Start",
    "Timeline_End",
    "Timeline_Freq",
    "Imp/Exp",
    "SACO_link"
  )
  .require_cols(tbl, req_cols, "trade_sources")
  non_na_cols <- c("Trade", "Timeline_Start", "Timeline_End", "Timeline_Freq")
  out <- tbl |>
    dplyr::filter(!.any_na_col(non_na_cols)) |>
    .expand_trade_years() |>
    dplyr::mutate(
      Name = dplyr::if_else(
        .data$Info_Format == "year",
        paste(.data$Name, .data$Year, sep = "_"),
        as.character(.data$Name),
        missing = as.character(.data$Name)
      ),
      ImpExp = .data$`Imp/Exp`,
      In_Saco = as.integer(!is.na(.data$SACO_link)),
    ) |>
    .add_reporter_polity()
  whep_carry_access(out, trade_sources)
}

# Attach the polity each expanded row's reporter names IN THAT YEAR.
#
# This function's output was the last area-keyed table in the package carrying no
# polity at all. Its rows are already one-year-per-row, which is exactly the
# shape year-aware resolution needs, so the reporter and the Year settle it with
# no interpolation.
#
# Resolution goes through the alias table under source "trade-sources", added
# upstream rather than by name-matching here, because that repository owns
# label-to-polity identity. 34 aliases over the 8 reporters, one per polity
# period the reporter's own year span crosses:
#
#   United Kingdom  2 periods   Germany  8    United States  4    India  3
#   France          3           Canada   3    Egypt          1    China  10
#
# The two reporters spelled with a trailing "(the)" -- the United Kingdom and the
# United States -- differ from the canonical area names by nothing else, which is
# precisely what the alias table is for.
#
# CHINA IS THE ONE THAT COULD NOT GO THROUGH AN AREA. Its FAOSTAT area 351 is the
# deliberate China aggregate that maps to no polity, so an area-mediated lookup
# returns nothing for it. The aliases target the CHN chain directly, which the
# alias table permits because it maps labels to polities, not to areas.
#
# `Reporter` may be absent: expand_trade_sources() is exported and documented
# with an example that has no such column, so a missing reporter yields NA rather
# than an error.
.add_reporter_polity <- function(x) {
  out <- .sources_as_tibble(x, "x")
  if (!all(c("Reporter", "Year") %in% names(out))) {
    return(.no_reporter_polity(out))
  }
  yr <- .safe_year_int(out$Year)
  valid <- !is.na(yr)
  # Nothing to resolve the reporter IN, so nothing to resolve it to.
  if (!any(valid)) {
    return(.no_reporter_polity(out))
  }
  # ONE vectorised call over the distinct reporter-year pairs the table holds.
  # Matching via vctrs avoids mutating `x` or colliding with caller columns.
  pairs <- tibble::tibble(.yr = yr, .lbl = as.character(out$Reporter))
  key <- dplyr::distinct(pairs[valid, , drop = FALSE])
  resolved <- resolve_polity_label(
    key$.lbl,
    source = "trade-sources",
    year = key$.yr
  )
  idx <- vctrs::vec_match(pairs, key)
  polity <- rep(NA_character_, nrow(out))
  matched <- !is.na(idx)
  polity[matched] <- resolved[idx[matched]]
  out[["reporting_polity_code"]] <- polity
  whep_carry_access(out, x)
}

.no_reporter_polity <- function(x) {
  out <- .sources_as_tibble(x, "x")
  out[["reporting_polity_code"]] <- rep(NA_character_, nrow(out))
  whep_carry_access(out, x)
}

.expand_trade_years <- function(trade_sources) {
  tbl <- .sources_as_tibble(trade_sources, "trade_sources")
  if (dplyr::is_grouped_df(tbl)) {
    tbl <- dplyr::ungroup(tbl) |> whep_carry_access(tbl)
  }
  .require_cols(
    tbl,
    c("Timeline_Start", "Timeline_End", "Timeline_Freq"),
    "trade_sources"
  )
  if (nrow(tbl) == 0L) {
    year_empty <- if (
      is.integer(tbl$Timeline_Start) &&
        is.integer(tbl$Timeline_End) &&
        is.integer(tbl$Timeline_Freq)
    ) {
      integer()
    } else {
      numeric()
    }
    rest_cols <- setdiff(names(tbl), c("No", "Year"))
    out <- dplyr::select(tbl, dplyr::all_of(rest_cols)) |>
      dplyr::mutate(No = integer(), Year = year_empty, .before = 1L) |>
      dplyr::group_by(.data$No)
    return(whep_carry_access(out, trade_sources))
  }
  .check_trade_timelines(tbl)

  tbl <- dplyr::mutate(tbl, No = dplyr::row_number())
  out <- tbl |>
    dplyr::group_by(.data$No) |>
    tidyr::expand(
      Year = seq(.data$Timeline_Start, .data$Timeline_End, .data$Timeline_Freq)
    ) |>
    dplyr::inner_join(tbl, by = "No")
  whep_carry_access(out, trade_sources)
}

.sources_as_tibble <- function(x, arg) {
  if (!is.data.frame(x)) {
    cli::cli_abort(
      "{.arg {arg}} must be a data frame.",
      class = "whep_sources_input_error"
    )
  }
  if (data.table::is.data.table(x)) {
    out <- tibble::new_tibble(.subset(x, seq_along(x)), nrow = nrow(x))
    return(whep_carry_access(out, x))
  }
  x
}

.safe_year_int <- function(year) {
  if (is.integer(year)) {
    return(year)
  }
  num <- suppressWarnings(as.numeric(year))
  out <- rep(NA_integer_, length(num))
  ok <- is.finite(num) &
    num >= -.Machine$integer.max &
    num <= .Machine$integer.max
  out[ok] <- as.integer(num[ok])
  out
}

.check_trade_timelines <- function(tbl) {
  start <- tbl$Timeline_Start
  end <- tbl$Timeline_End
  freq <- tbl$Timeline_Freq
  if (!is.numeric(start) || !is.numeric(end) || !is.numeric(freq)) {
    cli::cli_abort(
      "{.field Timeline_Start}, {.field Timeline_End}, and
       {.field Timeline_Freq} must be numeric.",
      class = "whep_sources_invalid_timeline"
    )
  }
  bad_freq <- is.na(freq) | !is.finite(freq) | freq <= 0
  if (any(bad_freq)) {
    .abort_trade_timeline(
      "{.field Timeline_Freq} must be finite and positive",
      .trade_row_labels(tbl, bad_freq)
    )
  }
  bad_bounds <- is.na(start) | !is.finite(start) | is.na(end) | !is.finite(end)
  if (any(bad_bounds)) {
    .abort_trade_timeline(
      "{.field Timeline_Start} and {.field Timeline_End} must be finite",
      .trade_row_labels(tbl, bad_bounds)
    )
  }
  bad_order <- start > end
  if (any(bad_order)) {
    .abort_trade_timeline(
      "{.field Timeline_Start} must be <= {.field Timeline_End}",
      .trade_row_labels(tbl, bad_order)
    )
  }
  invisible(tbl)
}

.abort_trade_timeline <- function(msg, labels) {
  cli::cli_abort(
    paste0(msg, " for {.val {labels}}."),
    class = "whep_sources_invalid_timeline"
  )
}

.trade_row_labels <- function(tbl, mask) {
  if (rlang::has_name(tbl, "Name")) {
    tbl$Name[mask]
  } else {
    which(mask)
  }
}

.any_na_col <- function(cols_to_check) {
  dplyr::if_any(dplyr::all_of(cols_to_check), is.na)
}
