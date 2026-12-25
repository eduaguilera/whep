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
  non_na_cols <- c("Trade", "Timeline_Start", "Timeline_End", "Timeline_Freq")
  trade_sources |>
    dplyr::filter(!.any_na_col(non_na_cols)) |>
    .expand_trade_years() |>
    dplyr::mutate(
      Name = dplyr::if_else(
        Info_Format == "year",
        paste(Name, Year, sep = "_"),
        Name
      ),
      ImpExp = `Imp/Exp`,
      In_Saco = as.integer(!is.na(SACO_link)),
    ) |>
    .add_reporter_polity()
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
  if (!all(c("Reporter", "Year") %in% names(x))) {
    return(.no_reporter_polity(x))
  }
  years <- unique(stats::na.omit(as.integer(x$Year)))
  # Nothing to resolve the reporter IN, so nothing to resolve it to.
  if (length(years) == 0L) {
    return(.no_reporter_polity(x))
  }
  x$.yr <- as.integer(x$Year)
  x$.lbl <- as.character(x$Reporter)
  # ONE vectorised call over the reporter-year pairs the table holds. The
  # resolver answers each element from that element's label and year alone, so
  # this is the same answer as one call per year; but every call rebuilds the
  # polity indices first, and one call per year spent ~14 s on the shipped
  # trade_sources.csv's 206 years doing exactly that (whep#1349). A row with no
  # year joins no key, as before.
  key <- dplyr::distinct(tibble::tibble(.yr = x$.yr, .lbl = x$.lbl))
  key <- key[!is.na(key$.yr), , drop = FALSE]
  key$reporting_polity_code <- resolve_polity_label(
    key$.lbl,
    source = "trade-sources",
    year = key$.yr
  )
  out <- dplyr::left_join(x, key, by = c(".yr", ".lbl"))
  dplyr::select(out, -".yr", -".lbl")
}

.no_reporter_polity <- function(x) {
  dplyr::mutate(x, reporting_polity_code = NA_character_)
}

.expand_trade_years <- function(trade_sources) {
  # A non-positive Timeline_Freq makes `seq()` fail deep inside
  # tidyr::expand() with a cryptic "invalid '(to - from)/by'" that names
  # neither the source nor the column at fault (whep#172). No row in the
  # shipped trade_sources.csv currently has one (Timeline_Freq is always a
  # positive divisor there), but a future data-entry typo should fail loud
  # and clear instead.
  bad_freq <- trade_sources$Timeline_Freq <= 0
  if (any(bad_freq)) {
    cli::cli_abort(
      "{.field Timeline_Freq} must be positive for {.val
      {trade_sources$Name[bad_freq]}}."
    )
  }

  trade_sources <- dplyr::mutate(trade_sources, No = dplyr::row_number())

  trade_sources |>
    dplyr::group_by(No) |>
    tidyr::expand(Year = seq(Timeline_Start, Timeline_End, Timeline_Freq)) |>
    dplyr::inner_join(trade_sources, by = "No")
}

.any_na_col <- function(cols_to_check) {
  dplyr::if_any(dplyr::all_of(cols_to_check), is.na)
}
