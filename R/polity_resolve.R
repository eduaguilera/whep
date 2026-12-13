#' Add WHEP polity codes to a table
#'
#' @description
#' Adds periodized `polity_code` information from [polity_area_crosswalk] to
#' a table with FAOSTAT/FABIO `area_code` values. If a `year` column is
#' present, the mapping is year-aware; otherwise the current/default mapping
#' is used.
#'
#' When no mapped period covers a row's year, another period of the same area
#' is used as a stand-in and `mapping_status` reports `"out_of_span"` rather
#' than the crosswalk's `"matched"`/`"manual"`. Such a row is attributed to a
#' polity that did not exist in that year, so treat it as a coverage gap:
#' either the area needs the missing period added to the crosswalk, or the
#' reporting area outlived (or predates) every polity mapped to it.
#'
#' @section The status vocabulary:
#' `mapping_status` here is a property of resolving one `(area_code, year)`,
#' **not** the same column as [polity_area_crosswalk]'s, which is a property of
#' a published crosswalk row (whep#637). The resolver carries the selected
#' crosswalk row's own status through, and overwrites it wherever the resolution
#' substituted something for a real period hit:
#'
#' - `"matched"` / `"manual"`: the year fell inside the polity's period, and the
#'   value is the crosswalk row's own provenance, carried through.
#' - `"backcast_anchor"`: the row is before `backcast_anchor`, so it was
#'   resolved at the anchor year (or at 2023 under `backcast_polity =
#'   "present_day"`), and the polity live then is **not** live in the row's own
#'   year. That polity is still the honest label -- the value is a
#'   reconstruction on the anchor year's territory -- but the row is no evidence
#'   the polity existed then, which is exactly what `"matched"` asserts.
#'   FAOSTAT area 238 reads `ETH-1952-1993` from 1850, 102 years before that
#'   polity began: `"backcast_anchor"` for 1850-1951, `"matched"` from 1952. A
#'   pre-anchor row whose anchor polity *does* cover its own year keeps
#'   `"matched"`.
#' - `"out_of_span"`: no mapped period covered even the anchored year, so a
#'   nearest-period stand-in was used.
#' - `"unmapped"`, or `NA`: no polity at all, carried through from the crosswalk
#'   or left by an area with no applicable period. `polity_code` is `NA` too.
#'
#' `"backcast_anchor"` and `"out_of_span"` exist only here, so a tibble carrying
#' either is unambiguously this column and not the crosswalk's. The two still
#' overlap in `"matched"`, `"manual"` and `"unmapped"`, which is whep#637 and is
#' not resolved here.
#'
#' @section Which stand-in is picked:
#' A period that has **not started yet** is preferred over one that has
#' already **ended**, and only then is the nearest in years taken. Ranking by
#' distance alone split one reporting area's series between two entities at
#' whichever year the arithmetic flipped: FAOSTAT area 178 Eritrea read
#' `ERI-1889-1952` (the Italian colonial administration) up to 1972 and
#' `ERI-1993-2025` from 1973, and area 273 Montenegro split at 1961 between
#' `MNE-1913-1918` and `MNE-2006-2025` on a one-year margin. Preferring the
#' not-yet-started period keeps each area on one entity and agrees with the
#' back-cast anchor, whose purpose is to avoid resolving back-cast rows onto a
#' larger historical-extent period. Set
#' `options(whep.polity_stand_in = "nearest")` to restore ranking by distance
#' alone; it changes 235 of the crosswalk's 46,640 `(area, year)` pairs over
#' 1850-2025, all of them areas 178 and 273 (whep#705).
#'
#' @section Which territory a back-cast row names:
#' A row before `backcast_anchor` has two territorial references, and they
#' differ wherever a territory changed after the anchor (whep#748). Its
#' **level** is the area's value at the anchor, walked backwards by
#' [fill_proxy_growth()], so it describes the anchor year's territory. Its
#' year-on-year **movement** is a ratio of LUH2 land keyed on present-day ISO3,
#' so it describes today's territory. [polity_anchor_drift()] reports where the
#' two differ. `backcast_polity` chooses which one the label names:
#'
#' - `"anchor"` (default): the polity live at `backcast_anchor`, the territory
#'   of the level. Area 238 Ethiopia reads `ETH-1952-1993`, which includes
#'   Eritrea, from 1850 to 1992.
#' - `"present_day"`: the polity live in 2023, the territory of the movement and
#'   the reference year [polity_anchor_drift()] measures against. Area 238 reads
#'   `ETH-1993-2025` from 1850 to 1960, `ETH-1952-1993` from 1961 to 1992 and
#'   `ETH-1993-2025` after. An area with no polity live in 2023, such as 15
#'   Belgium-Luxembourg or 248 Yugoslav SFR, keeps its anchor polity, because
#'   there is no present-day territory to name.
#'
#' Either way the row's `mapping_status` is `"backcast_anchor"` where the polity
#' named is not live in the row's own year. Neither choice moves a value of
#' the table being labelled or a `polity_area_code` bucket: over the
#' crosswalk's 1850-1960 grid, `"present_day"` relabels 5,106 `(area, year)`
#' pairs of 46 areas and leaves every bucket where it was. A consumer that
#' joins on `reporting_polity_code` follows the label it is given.
#'
#' Without an explicit argument the session option
#' `options(whep.backcast_polity = )` decides, and it is the same switch every
#' published output's `reporting_polity_code` and `partner_polity_code` follow,
#' so one setting relabels them all consistently.
#'
#' @param table A data frame.
#' @param code_column Name of the column containing numeric area codes.
#' @param year_column Name of the column containing years. Set to `NULL` to
#'   force current/default mapping.
#' @param polity_code_column Name of the output polity-code column.
#' @param backcast_anchor First year of reported (non-back-cast) FAOSTAT data,
#'   default `1961`. Years before it are matched to the polity active in the
#'   anchor year, because WHEP's pre-anchor series are back-cast onto the
#'   anchor-year territory rather than reported under their data-year borders.
#'   Such a row reports `mapping_status == "backcast_anchor"` where the anchor
#'   polity is not live in its own year. Set to `-Inf` to disable and match
#'   strictly by data year.
#' @param backcast_polity Which territory a row before `backcast_anchor` is
#'   labelled with: `"anchor"` or `"present_day"`. See the section above.
#'   `NULL` (default) reads `getOption("whep.backcast_polity", "anchor")`.
#'
#' @returns A tibble with added polity metadata columns.
#' @seealso [polity_coverage_gaps()], which reports the `"out_of_span"` and
#'   `"backcast_anchor"` rows of an already-built table, whose published columns
#'   no longer carry `mapping_status`.
#' @export
#'
#' @examples
#' # The same area code resolves to different polities in different years:
#' # area 16 reports as East Pakistan before 1971 and as Bangladesh after it.
#' tibble::tibble(area_code = c(16L, 16L), year = c(1965L, 2000L)) |>
#'   add_polity_code() |>
#'   dplyr::select(area_code, year, polity_code, polity_name, mapping_status)
#'
#' # Without a year column the current/default mapping is used.
#' add_polity_code(tibble::tibble(area_code = 231L), year_column = NULL) |>
#'   dplyr::select(area_code, polity_code, polity_name)
add_polity_code <- function(
  table,
  code_column = "area_code",
  year_column = "year",
  polity_code_column = "polity_code",
  backcast_anchor = 1961L,
  backcast_polity = NULL
) {
  backcast_polity <- .backcast_polity_mode(backcast_polity)
  dt <- data.table::as.data.table(table)
  year_col <- if (!is.null(year_column) && year_column %in% names(dt)) {
    year_column
  } else {
    NULL
  }
  out <- .add_polity_columns_dt(
    dt,
    code_col = code_column,
    year_col = year_col,
    include_unmapped = TRUE,
    backcast_anchor = backcast_anchor,
    backcast_polity = backcast_polity
  )

  if (polity_code_column != "polity_code" && "polity_code" %in% names(out)) {
    data.table::setnames(out, "polity_code", polity_code_column)
  }
  tibble::as_tibble(out)
}

.polity_option_mode <- function(option, valid, default, mode = NULL) {
  if (!is.null(mode)) {
    return(rlang::arg_match(mode, valid))
  }
  val <- getOption(option, default)
  if (!rlang::is_string(val) || !val %in% valid) {
    cli::cli_abort(c(
      "{.code options({option})} must be one of {.val {valid}}.",
      "x" = "It is {.val {val}}."
    ))
  }
  val
}

# Which territory a pre-anchor row is labelled with (whep#748): `"anchor"`
# (default, territory of the back-cast level) or `"present_day"` (territory of
# the LUH2 movement at reference year 2023).
.backcast_polity_mode <- function(mode = NULL) {
  .polity_option_mode(
    "whep.backcast_polity",
    c("anchor", "present_day"),
    "anchor",
    mode
  )
}

# Re-resolve the pre-anchor rows of `dt` at the reference year (2023L, matching
# `build_primary_production()` and `polity_anchor_drift()`), keeping the answer
# only where the area has a polity live in that year.
.resolve_backcast_at_reference <- function(
  map,
  dt,
  cols,
  include_unmapped,
  backcast_anchor
) {
  years <- as.numeric(dt[[cols$year]])
  pre_anchor <- which(!is.na(years) & years < backcast_anchor)
  if (length(pre_anchor) == 0L) {
    return(map)
  }
  request <- data.table::data.table(
    ..whep_backcast_rowid = dt[[cols$rowid]][pre_anchor],
    area_code = dt[[cols$code]][pre_anchor],
    year = 2023L
  )
  reference <- .add_polity_columns_dt(
    request,
    code_col = "area_code",
    year_col = "year",
    include_unmapped = include_unmapped,
    backcast_anchor = -Inf
  )
  reference <- reference[mapping_status %in% c("matched", "manual")]
  if (nrow(reference) == 0L) {
    return(map)
  }
  data.table::setnames(reference, "..whep_backcast_rowid", cols$rowid)
  map[
    reference,
    on = cols$rowid,
    (cols$base) := mget(paste0("i.", cols$base))
  ]
  map
}

# `"forward"` (default) prefers a not-yet-started period over an ended one;
# `"nearest"` ranks by pure year distance (whep#705).
.order_stand_in_matches <- function(matches, rowid_col) {
  mode <- .polity_option_mode(
    "whep.polity_stand_in",
    c("forward", "nearest"),
    "forward"
  )
  keys <- if (identical(mode, "forward")) {
    c(rowid_col, "stand_in_ended", "year_distance", "join_start_year")
  } else {
    c(rowid_col, "year_distance", "join_start_year")
  }
  data.table::setorderv(
    matches,
    keys,
    order = rep(1L, length(keys)),
    na.last = TRUE
  )
}

# Say when a row's polity was resolved AT THE ANCHOR rather than at its own
# year, instead of reporting it as `"matched"`.
#
# The floor below is the honest label for a back-cast VALUE: a pre-anchor row is
# the anchor year's tonnage walked backwards, so the anchor year's territory is
# what it describes. What is not honest is the STATUS. `"matched"` is a claim
# about the year -- "the year fell inside this polity's period" -- and for
# 12,208 of the 29,415 `(area, year)` cells of 1850-1960 x the crosswalk's 265
# resolving reporting areas it is false. FAOSTAT area 238's 1850 row reads
# `ETH-1952-1993`, `matched`, 102 years before that polity began.
#
# The floor is applied BEFORE the span check, so `polity_coverage_gaps()` -- the
# instrument built to audit exactly this -- resolved such a row as 1961 and came
# back clean: 9,544 of those cells were invisible to it (whep#763).
#
# Only the rows the anchor actually moved are marked. A floored row whose anchor
# polity DOES cover its own year keeps `"matched"`, which is 125 of the 265
# areas for all 111 back-cast years. `"out_of_span"` outranks this: it says no
# period covered even the ANCHORED year, which is the stronger statement and the
# one the diagnostic already reported (2,664 of the 12,208).
.mark_backcast_anchor_status <- function(map, data_years, rowid_col) {
  map[data_years, on = rowid_col, "data_year" := i.data_year]
  map[
    !is.na(mapping_status) &
      mapping_status != "out_of_span" &
      !is.na(polity_start_year) &
      !is.na(data_year) &
      data_year < polity_start_year,
    mapping_status := "backcast_anchor"
  ]
  map[, "data_year" := NULL]
  map
}

.pack_area_year <- function(area_code, year = NULL) {
  n <- length(area_code)
  if (
    n == 0L ||
      !is.numeric(area_code) ||
      anyNA(area_code) ||
      any(area_code < 0 | area_code >= 100000 | area_code != trunc(area_code))
  ) {
    return(NULL)
  }
  if (is.null(year)) {
    return(as.integer(area_code))
  }
  if (
    !is.numeric(year) ||
      anyNA(year) ||
      any(year < 0 | year >= 10000 | year != trunc(year))
  ) {
    return(NULL)
  }
  as.integer(area_code) * 10000L + as.integer(year)
}

.add_polity_columns_dt <- function(
  data,
  code_col = "area_code",
  year_col = "year",
  prefix = "",
  include_unmapped = FALSE,
  backcast_anchor = 1961L,
  backcast_polity = "anchor"
) {
  if (!code_col %in% names(data)) {
    cli::cli_abort("Column {.field {code_col}} is required for polity mapping.")
  }

  base_cols <- c(
    "area_name",
    "area_iso3c",
    "polity_area_code",
    "polity_code",
    "polity_name",
    "polity_start_year",
    "polity_end_year",
    "mapping_status",
    "has_geometry"
  )
  mapped_cols <- paste0(prefix, base_cols)
  out <- data.table::setDT(as.list(data))
  old_cols <- intersect(mapped_cols, names(out))
  if (length(old_cols) > 0) {
    out[, (old_cols) := NULL]
  }

  has_year <- !is.null(year_col) && year_col %in% names(out)
  key_cols <- if (has_year) c(code_col, year_col) else code_col

  out_packed <- .pack_area_year(
    out[[code_col]],
    if (has_year) out[[year_col]] else NULL
  )
  fast_packed <- !is.null(out_packed)
  if (fast_packed) {
    keep_u <- !duplicated(out_packed)
    u_packed <- out_packed[keep_u]
    dt <- out[keep_u, key_cols, with = FALSE]
  } else {
    dt <- unique(out[, key_cols, with = FALSE])
  }
  rowid_col <- "..whep_polity_rowid"
  dt[, (rowid_col) := .I]

  if (has_year) {
    lookup <- .polity_crosswalk(include_unmapped = include_unmapped)
    lookup <- lookup[!is.na(area_code)]
    # A caller-supplied or mocked crosswalk need not carry the upstream map's
    # reporting years, nor the bucket-aggregate floor; without them the
    # territorial span is the only bound.
    if (!rlang::has_name(lookup, "map_year_end")) {
      lookup[, "map_year_end" := NA_integer_]
    }
    if (!rlang::has_name(lookup, "map_year_start")) {
      lookup[, "map_year_start" := NA_integer_]
    }
    if (!rlang::has_name(lookup, "applies_from_year")) {
      lookup[, "applies_from_year" := NA_integer_]
    }
    lookup <- lookup[,
      c(
        "area_code",
        "join_start_year",
        "join_end_year",
        base_cols,
        "lookup_polity_type"
      ) := .(
        area_code,
        .polity_join_start_year(polity_start_year, get("applies_from_year")),
        pmin(
          .polity_join_end_year(
            polity_end_year,
            get("map_year_end"),
            polity_code %in% .open_polity_codes()
          ),
          .polity_map_handover(
            area_code,
            get("map_year_start"),
            get("map_year_end")
          )
        ),
        area_name,
        area_iso3c,
        polity_area_code,
        polity_code,
        polity_name,
        polity_start_year,
        polity_end_year,
        mapping_status,
        has_geometry,
        get("polity_type")
      )
    ][,
      c(
        "area_code",
        "join_start_year",
        "join_end_year",
        base_cols,
        "lookup_polity_type"
      ),
      with = FALSE
    ]

    # WHEP's pre-1962 series are NOT reported under their data-year borders:
    # they are back-cast from the first reported FAOSTAT year (~1961) onto that
    # year's territory. So a 1900 "Austria" figure represents 1961 Austria, not
    # the 1900 Habsburg crownland. Floor the polity-lookup year at the anchor so
    # pre-anchor data maps to the entity active in 1961 (e.g. AUT-1919-2025, the
    # modern republic; USSR/Yugoslavia/Czechoslovakia for entities that only
    # dissolved AFTER 1961) instead of a larger historical-extent period.
    # Genuine historical-source data (reported under real historical borders) is
    # handled separately, keyed directly to its polity, not via this lookup.
    # The floor names the territory of the back-cast's LEVEL; its MOVEMENT is
    # measured on today's borders, and `backcast_polity = "present_day"`
    # relabels the pre-anchor rows with that territory instead, below (whep#748).
    join_data <- dt[,
      .(
        ..whep_polity_rowid = get(rowid_col),
        area_code = get(code_col),
        year = pmax(as.numeric(get(year_col)), as.numeric(backcast_anchor))
      )
    ]
    matches <- lookup[
      join_data,
      on = .(
        area_code,
        join_start_year <= year,
        join_end_year > year
      ),
      allow.cartesian = TRUE
    ]
    # Prefer the most recent applicable period. An `exact_start` tiebreak used
    # to sit here but was dead code: data.table's non-equi join overwrites
    # `join_start_year` with the query year, so `polity_start_year ==
    # join_start_year` degraded to `== year` and never changed the pick. The
    # `polity_start_year DESC` order below is what actually decides ties.
    data.table::setorderv(
      matches,
      c("..whep_polity_rowid", "polity_start_year"),
      order = c(1L, -1L),
      na.last = TRUE
    )
    matches <- unique(matches, by = "..whep_polity_rowid")
    map <- matches[, c("..whep_polity_rowid", base_cols), with = FALSE]
    fallback_rowids <- map[is.na(polity_code), get(rowid_col)]
    if (length(fallback_rowids) > 0L) {
      fallback_data <- join_data[
        get(rowid_col) %in% fallback_rowids & !is.na(area_code)
      ]
      fallback_matches <- lookup[
        fallback_data,
        on = "area_code",
        allow.cartesian = TRUE
      ]
      # Do not silently extend dataset-specific aggregate reporting areas.
      #
      # An earlier revision of this branch DID extend them, to stop aggregates
      # whose period was cut short from losing their most-recent years -- area
      # 904 "Latin America Other" reaching only 2013 because `RLAM-1850-2013`
      # ends there, while FAOSTAT keeps reporting it. That was the wrong place to
      # fix it, for two measured reasons.
      #
      # It is an upstream data defect, and upstream has fixed it: all seven
      # reporting buckets now run to 2025 ("Extend the seven reporting buckets to
      # 2025 so the data they exist for resolves"), so `RLAM-1850-2013` becomes
      # `RLAM-1850-2025` and the six `-1850-2021` buckets likewise. The
      # short-period vintage this package still embeds is what makes the symptom
      # visible; the re-sync in #470 removes the cause. A territorial validity
      # span is upstream's fact, not something to paper over on read.
      #
      # And extending on nearest-distance is not symmetric in a safe way. It
      # back-fills years BEFORE an aggregate's start as readily as after its end,
      # which attributes a figure to a bucket that did not exist: an 1830
      # Guadeloupe row would be booked to `ROW-1850-2023`. That is 64 rows /
      # 1,722,000 t in the historical trade feed, and dropping them rather than
      # back-filling is deliberate -- see `test_build_cbs.R`'s
      # `.resolve_hist_trade_polities drops pre-range aggregate rows`.
      fallback_matches <- fallback_matches[
        !is.na(polity_code) & get("lookup_polity_type") != "aggregate"
      ]
      if (nrow(fallback_matches) > 0L) {
        # `join_end_year` is the exclusive upper bound, so the last year a
        # period covers is `join_end_year - 1` and a row at `join_end_year`
        # itself is already one year past it.
        fallback_matches[,
          "year_distance" := data.table::fcase(
            year < join_start_year   ,
            join_start_year - year   ,
            year >= join_end_year    ,
            year - join_end_year + 1 ,
            default = 0
          )
        ]
        fallback_matches[,
          "stand_in_ended" := as.integer(!(year < join_start_year))
        ]
        .order_stand_in_matches(fallback_matches, rowid_col)
        fallback_matches <- unique(
          fallback_matches,
          by = "..whep_polity_rowid"
        )
        fallback_map <- fallback_matches[,
          c("..whep_polity_rowid", base_cols),
          with = FALSE
        ]
        # Every row reaching here failed the span join, so the period the
        # fallback lands on does NOT contain the (anchored) year: the polity did
        # not exist then. FAOSTAT area 206 "Sudan (former)" in 1970 lands on
        # SDN-2011-2025, post-secession Sudan, which by definition excludes the
        # territory the 1970 figure covers. Copying the crosswalk's "matched" or
        # "manual" status made that indistinguishable from a real period hit, so
        # the misattribution was invisible rather than merely uncertain. Over the
        # FAOSTAT era, 993 of 16638 resolved area-years across 36 areas are such
        # nearest-period stand-ins, in both directions: pre-independence years
        # (Sudan 1961-2010) and post-dissolution years (Czechoslovakia 1994-2023
        # on F51-1947-1993). Report the substitution instead of hiding it.
        fallback_map[, mapping_status := "out_of_span"]
        data.table::setkeyv(map, rowid_col)
        data.table::setkeyv(fallback_map, rowid_col)
        for (col in base_cols) {
          map[fallback_map, (col) := get(paste0("i.", col))]
        }
        data.table::setkey(map, NULL)
      }
    }
    if (identical(backcast_polity, "present_day")) {
      map <- .resolve_backcast_at_reference(
        map,
        dt,
        list(
          code = code_col,
          year = year_col,
          rowid = rowid_col,
          base = base_cols
        ),
        include_unmapped,
        backcast_anchor
      )
    }
    map <- .mark_backcast_anchor_status(
      map,
      dt[,
        .(
          ..whep_polity_rowid = get(rowid_col),
          data_year = as.numeric(get(year_col))
        )
      ],
      rowid_col
    )
  } else {
    lookup <- .current_area_lookup(include_unmapped = include_unmapped)
    lookup <- lookup[, c("area_code", base_cols), with = FALSE]
    join_data <- dt[,
      .(
        ..whep_polity_rowid = get(rowid_col),
        area_code = get(code_col)
      )
    ]
    map <- lookup[join_data, on = "area_code"]
    map <- map[, c("..whep_polity_rowid", base_cols), with = FALSE]
  }

  data.table::setnames(map, base_cols, mapped_cols)
  u_out <- merge(dt, map, by = rowid_col, all.x = TRUE, sort = FALSE)
  if (nrow(out) == 0L) {
    for (col in mapped_cols) {
      data.table::set(out, j = col, value = u_out[[col]][0L])
    }
    return(out)
  }
  if (fast_packed) {
    data.table::setorderv(u_out, rowid_col)
    idx <- match(out_packed, u_packed)
    for (col in mapped_cols) {
      data.table::set(out, j = col, value = u_out[[col]][idx])
    }
    return(out)
  }
  u_out[, (rowid_col) := NULL]
  i_cols <- paste0("i.", mapped_cols)
  out[u_out, (mapped_cols) := mget(i_cols), on = key_cols]
  out
}

# Out-of-span signal on published outputs (whep#545): `"none"` (default),
# `"flag"` (`*_polity_out_of_span`), or `"status"` (`*_mapping_status`).
.polity_status_mode <- function(mode = NULL) {
  .polity_option_mode(
    "whep.polity_mapping_status",
    c("none", "flag", "status"),
    "none",
    mode
  )
}

# Both column names the switch can emit for a role, so a re-run drops whichever
# the previous run left behind instead of appending a duplicate.
.polity_status_cols <- function(prefix) {
  paste0(prefix, c("mapping_status", "polity_out_of_span"))
}

# Returns the status column `dt` should keep for this role, adding the boolean
# one by reference in `"flag"` mode. Empty when the switch is off, which makes
# the caller's drop list the full set again.
.keep_polity_status_col <- function(dt, prefix, mode) {
  status_col <- paste0(prefix, "mapping_status")
  if (mode == "none" || !status_col %in% names(dt)) {
    return(character(0))
  }
  if (mode == "status") {
    return(status_col)
  }
  flag_col <- paste0(prefix, "polity_out_of_span")
  status <- dt[[status_col]]
  dt[, (flag_col) := !is.na(status) & status == "out_of_span"]
  flag_col
}

# Does the frame already carry a reporting identity resolved for the key it
# still has?
#
# `.aggregate_to_polities()` resolves the polity when it creates the fold and now
# emits it, so the tail helper does not have to resolve it a second time
# (whep#670). Two conditions make keeping it safe rather than hopeful:
#
# - the fixed-point test. A bucket code resolves to itself, so an aggregated
#   frame satisfies `polity_area_code == code_column`. Anything that has since
#   re-keyed the frame -- a FABIO collapse, a `bind_rows()` with rows the
#   aggregator never saw, a join that brought in foreign area codes -- breaks it,
#   and the full resolution below runs as before.
# - the agreement test, on the DISTINCT (code, year) pairs rather than the whole
#   frame, so it costs a fraction of the resolution it is checking. It is what
#   turns "the two paths should agree" into something the build asserts.
#
# The status switch is deliberately excluded: `mapping_status` is not part of the
# carried set, so a run that asked for it re-resolves and gets it.
.carried_reporting_polity <- function(dt, code_column, mode) {
  if (mode != "none") {
    return(FALSE)
  }
  # The fold resolves its identity under the default back-cast convention, so
  # under the other one it is a different answer by design rather than a
  # re-keyed frame, and is re-resolved without the contradiction warning.
  if (.backcast_polity_mode() != "anchor") {
    return(FALSE)
  }
  if (!all(c(code_column, .reporting_polity_cols()) %in% names(dt))) {
    return(FALSE)
  }
  key <- dt[[code_column]]
  bucket <- dt[["polity_area_code"]]
  # NA is allowed on the bucket side and only there: a bucket whose own code
  # resolves to no polity in that year has NA, and so does the tail resolution.
  # A non-NA bucket that is not the key is a frame someone re-keyed.
  if (!all(is.na(bucket) | (!is.na(key) & bucket == key))) {
    return(FALSE)
  }
  .carried_polity_agrees(dt, code_column)
}

# Re-resolve the distinct keys the carried identity claims to describe and say
# so out loud if they disagree, rather than publishing either answer silently.
.carried_polity_agrees <- function(dt, code_column) {
  year_col <- if ("year" %in% names(dt)) "year" else NULL
  key_cols <- c(code_column, year_col)
  pairs <- unique(dt[, c(key_cols, .reporting_polity_cols()), with = FALSE])
  resolved <- .add_polity_columns_dt(
    pairs[, key_cols, with = FALSE],
    code_col = code_column,
    year_col = year_col,
    prefix = "reporting_",
    include_unmapped = TRUE
  )
  carried <- list(
    pairs$reporting_polity_code,
    pairs$reporting_polity_name,
    pairs$reporting_polity_has_geometry,
    pairs$polity_area_code
  )
  fresh <- list(
    resolved$reporting_polity_code,
    resolved$reporting_polity_name,
    resolved$reporting_has_geometry,
    resolved$reporting_polity_area_code
  )
  if (
    all(purrr::map2_lgl(
      carried,
      fresh,
      \(x, y) isTRUE(all.equal(x, y, check.attributes = FALSE))
    ))
  ) {
    return(TRUE)
  }
  # A carried NA where the resolution has an answer is an INCOMPLETE carry, not
  # a contradiction -- `bind_rows()` filling in rows the fold never saw is the
  # ordinary way to get one -- so it just re-resolves. Two different non-NA
  # answers for one key cannot both be right, and that is worth saying out loud.
  if (
    any(purrr::map2_lgl(
      carried,
      fresh,
      \(x, y) any(!is.na(x) & !is.na(y) & x != y)
    ))
  ) {
    cli::cli_warn(c(
      "A carried reporting polity contradicts re-resolving
       {.field {code_column}}.",
      "i" = "Re-resolving, which is what this helper has always published.",
      "i" = "Something re-keyed the frame after {.fun .aggregate_to_polities}
             without dropping the polity columns it emits."
    ))
  }
  FALSE
}

.add_reporting_polity_columns <- function(
  table,
  code_column = "area_code",
  mapping_status = NULL
) {
  if (
    !rlang::has_name(table, code_column) &&
      rlang::has_name(table, "polity_code")
  ) {
    return(.attach_polity_code_metadata(table, role = "reporting"))
  }
  mode <- .polity_status_mode(mapping_status)
  dt <- data.table::setDT(as.list(table))
  if (.carried_reporting_polity(dt, code_column, mode)) {
    stale <- intersect(.polity_status_cols("reporting_"), names(dt))
    if (length(stale) > 0L) {
      dt[, (stale) := NULL]
    }
    return(.order_reporting_polity_cols(dt, code_column, character(0)))
  }
  .resolve_role_polity_cols(dt, code_column, "reporting", mode)
}

# Shared resolver for reporting and partner polity columns.
.resolve_role_polity_cols <- function(dt, code_column, role, mode) {
  prefix <- paste0(role, "_")
  is_reporting <- identical(role, "reporting")
  drop_existing <- intersect(
    c(
      if (is_reporting) "polity_area_code",
      paste0(prefix, c("polity_code", "polity_name", "polity_has_geometry")),
      .polity_status_cols(prefix)
    ),
    names(dt)
  )
  if (length(drop_existing) > 0L) {
    dt[, (drop_existing) := NULL]
  }

  year_col <- if ("year" %in% names(dt)) "year" else NULL
  out <- .add_polity_columns_dt(
    dt,
    code_col = code_column,
    year_col = year_col,
    prefix = prefix,
    include_unmapped = TRUE,
    backcast_polity = .backcast_polity_mode()
  )
  raw_geom <- paste0(prefix, "has_geometry")
  if (raw_geom %in% names(out)) {
    data.table::setnames(out, raw_geom, paste0(prefix, "polity_has_geometry"))
  }
  if (is_reporting) {
    out[, polity_area_code := reporting_polity_area_code]
  }
  kept <- .keep_polity_status_col(out, prefix, mode)
  drop_meta <- paste0(
    prefix,
    c(
      "area_name",
      "area_iso3c",
      if (is_reporting) "polity_area_code",
      "polity_start_year",
      "polity_end_year",
      "mapping_status"
    )
  )
  out[, setdiff(drop_meta, kept) := NULL]

  if (is_reporting) {
    return(.order_reporting_polity_cols(out, code_column, kept))
  }
  leading_cols <- c(
    "year",
    code_column,
    paste0(
      prefix,
      c(
        "polity_area_code",
        "polity_code",
        "polity_name",
        "polity_has_geometry"
      )
    ),
    kept
  )
  data.table::setcolorder(
    out,
    c(intersect(leading_cols, names(out)), setdiff(names(out), leading_cols))
  )
  data.table::setDF(out)
  attr(out, ".internal.selfref") <- NULL
  tibble::as_tibble(out)
}

# The published column order and type of a reporting-annotated table. Shared by
# the resolving path and the carried one so the two cannot drift apart in
# anything but where the values came from.
.order_reporting_polity_cols <- function(out, code_column, kept) {
  leading_cols <- c(
    "year",
    code_column,
    "polity_area_code",
    "reporting_polity_code",
    "reporting_polity_name",
    "reporting_polity_has_geometry",
    kept
  )
  data.table::setcolorder(
    out,
    c(intersect(leading_cols, names(out)), setdiff(names(out), leading_cols))
  )
  data.table::setDF(out)
  attr(out, ".internal.selfref") <- NULL
  tibble::as_tibble(out)
}

# Attach the reporting-polity columns only to a frame that still carries the
# area key. A few outputs have no `area_code` to resolve a polity from -- the
# IMAGE-region aggregate is keyed by region, and `calculate_n_surplus()` accepts
# any balance the caller hands it -- and aborting there would be a regression
# rather than a caught error.
.add_polity_columns_if_keyed <- function(table, code_column = "area_code") {
  if (
    !rlang::has_name(table, code_column) &&
      !rlang::has_name(table, "polity_code")
  ) {
    return(table)
  }
  .add_reporting_polity_columns(table, code_column = code_column)
}

.add_partner_polity_columns <- function(
  table,
  code_column = "area_code_partner",
  mapping_status = NULL
) {
  if (
    !rlang::has_name(table, code_column) &&
      rlang::has_name(table, "partner_polity_code")
  ) {
    return(.attach_polity_code_metadata(
      table,
      role = "partner",
      polity_col = "partner_polity_code"
    ))
  }
  mode <- .polity_status_mode(mapping_status)
  dt <- data.table::as.data.table(table)
  .resolve_role_polity_cols(dt, code_column, "partner", mode)
}

# Detect the active primary territorial key column for dual-mode core modules
# (whep#1674): preserves `area_col` for legacy callers and uses `polity_col`
# natively when `area_col` is absent.
.geo_key_col <- function(
  df,
  area_col = "area_code",
  polity_col = "polity_code"
) {
  if (rlang::has_name(df, area_col)) {
    return(area_col)
  }
  if (rlang::has_name(df, polity_col)) {
    return(polity_col)
  }
  area_col
}

# Attach reporting/partner polity metadata onto a native `polity_code`-keyed
# table without requiring or synthesising `area_code`.
.attach_polity_code_metadata <- function(
  table,
  role = c("reporting", "partner"),
  polity_col = NULL
) {
  role <- rlang::arg_match(role)
  polity_col <- polity_col %||%
    if (identical(role, "reporting")) "polity_code" else "partner_polity_code"
  prefix <- paste0(role, "_")
  out <- tibble::as_tibble(table)
  codes <- as.character(out[[polity_col]])

  pr <- whep::polity_regions
  pr_idx <- match(codes, pr$polity_code)
  cw <- whep::polity_area_crosswalk
  cw_idx <- match(codes, as.character(cw$polity_code))

  code_out <- paste0(prefix, "polity_code")
  name_out <- paste0(prefix, "polity_name")
  geom_out <- paste0(prefix, "polity_has_geometry")
  if (!rlang::has_name(out, code_out)) {
    out[[code_out]] <- codes
  }
  if (!rlang::has_name(out, name_out)) {
    out[[name_out]] <- as.character(pr$polity_name[pr_idx])
  }
  if (!rlang::has_name(out, geom_out)) {
    out[[geom_out]] <- as.logical(cw$has_geometry[cw_idx])
  }

  leading <- intersect(
    c("year", polity_col, code_out, name_out, geom_out),
    names(out)
  )
  dplyr::select(out, dplyr::all_of(leading), dplyr::everything())
}

.reporting_polity_cols <- function() {
  c(
    "polity_area_code",
    "reporting_polity_code",
    "reporting_polity_name",
    "reporting_polity_has_geometry"
  )
}

.add_label_polity_cols <- function(labels, year = NULL) {
  out <- tibble::as_tibble(labels)
  if (!"area_code" %in% names(out)) {
    cli::cli_abort("{.arg labels} must include {.field area_code}.")
  }

  if (all(.reporting_polity_cols() %in% names(out))) {
    return(out)
  }

  added_year <- FALSE
  if (!is.null(year) && !"year" %in% names(out)) {
    out <- dplyr::mutate(out, year = as.integer(year))
    added_year <- TRUE
  }

  out <- .add_reporting_polity_columns(out)
  if (added_year) {
    out <- dplyr::select(out, -year)
  }
  out
}

.label_reporting_polity_lookup <- function(labels) {
  .add_label_polity_cols(labels) |>
    dplyr::select(dplyr::any_of(c("area_code", .reporting_polity_cols()))) |>
    dplyr::distinct(.data$area_code, .keep_all = TRUE)
}

.bind_area_label_sources <- function(...) {
  sources <- list(...)
  sources <- purrr::keep(
    sources,
    ~ is.data.frame(.x) && "area_code" %in% names(.x)
  )
  if (length(sources) == 0L) {
    return(tibble::tibble(area_code = integer(0)))
  }

  sources |>
    purrr::map(.add_label_polity_cols) |>
    dplyr::bind_rows() |>
    dplyr::select(dplyr::any_of(c("area_code", .reporting_polity_cols()))) |>
    dplyr::distinct(.data$area_code, .keep_all = TRUE)
}

.add_role_polity_from_labels <- function(
  table,
  labels,
  role,
  code_column = paste0(role, "_area")
) {
  out <- if (tibble::is_tibble(table)) table else tibble::as_tibble(table)
  if (!code_column %in% names(out)) {
    cli::cli_abort(
      "Column {.field {code_column}} is required for polity mapping."
    )
  }

  role_cols <- paste0(
    role,
    c("_polity_code", "_polity_name", "_polity_has_geometry")
  )
  lookup <- .label_reporting_polity_lookup(labels)
  cols <- as.list(out)
  existing <- intersect(role_cols, names(cols))
  if (length(existing) > 0L) {
    cols[existing] <- NULL
  }

  key_vec <- cols[[code_column]]
  lkp_key <- lookup[["area_code"]]
  idx <- if (is.character(key_vec) && is.character(lkp_key)) {
    data.table::chmatch(key_vec, lkp_key)
  } else {
    match(key_vec, lkp_key)
  }
  added <- stats::setNames(
    list(
      lookup[["reporting_polity_code"]][idx],
      lookup[["reporting_polity_name"]][idx],
      lookup[["reporting_polity_has_geometry"]][idx]
    ),
    role_cols
  )

  pos <- match(code_column, names(cols))
  n_cols <- length(cols)
  new_cols <- c(
    cols[seq_len(pos)],
    added,
    if (pos < n_cols) cols[seq.int(pos + 1L, n_cols)] else list()
  )
  tibble::new_tibble(new_cols, nrow = nrow(out))
}

# Boundary-1 territorial key normaliser (whep#1674).
#
# Ensures a table entering an internal pipeline carries a populated character
# `polity_col`: trusts an existing populated key untouched, promotes
# `reporting_polity_code` when present, or resolves `(area_col, year_col)` once
# via `add_polity_code()`. Aborts cleanly when no territorial key is available.
.ensure_polity_key <- function(
  df,
  year_col = "year",
  polity_col = "polity_code",
  area_col = "area_code"
) {
  if (!is.data.frame(df)) {
    cli::cli_abort("{.arg df} must be a data frame.")
  }
  if (!rlang::is_string(polity_col)) {
    cli::cli_abort("{.arg polity_col} must be a single column name.")
  }
  if (.has_populated_polity_key(df, polity_col)) {
    .validate_polity_key_vec(df[[polity_col]], polity_col)
    if (!anyNA(df[[polity_col]])) {
      return(df)
    }
    return(.fill_missing_polity_key(df, year_col, polity_col, area_col))
  }
  if (.has_populated_polity_key(df, "reporting_polity_code")) {
    .validate_polity_key_vec(
      df[["reporting_polity_code"]],
      "reporting_polity_code"
    )
    out <- tibble::as_tibble(df)
    out[[polity_col]] <- out[["reporting_polity_code"]]
    if (!anyNA(out[[polity_col]])) {
      return(out)
    }
    return(.fill_missing_polity_key(
      out,
      year_col,
      polity_col,
      area_col,
      try_reporting = FALSE
    ))
  }
  has_area_year <- !is.null(area_col) &&
    !is.null(year_col) &&
    rlang::has_name(df, area_col) &&
    rlang::has_name(df, year_col)
  if (has_area_year) {
    out <- tibble::as_tibble(df)
    if (nrow(out) == 0L) {
      out[[polity_col]] <- character(0L)
      return(out)
    }
    key_tbl <- tibble::tibble(
      ..whep_area = out[[area_col]],
      ..whep_year = out[[year_col]]
    )
    resolved <- add_polity_code(
      key_tbl,
      code_column = "..whep_area",
      year_column = "..whep_year",
      polity_code_column = polity_col
    )
    out[[polity_col]] <- resolved[[polity_col]]
    return(out)
  }
  .abort_missing_polity_key(df, year_col, polity_col, area_col)
}

.fill_missing_polity_key <- function(
  df,
  year_col,
  polity_col,
  area_col,
  try_reporting = TRUE
) {
  miss <- is.na(df[[polity_col]])
  if (!any(miss)) {
    return(df)
  }
  out <- tibble::as_tibble(df)
  if (
    try_reporting &&
      polity_col != "reporting_polity_code" &&
      rlang::has_name(out, "reporting_polity_code")
  ) {
    rep_vals <- out[["reporting_polity_code"]]
    if (is.character(rep_vals)) {
      .validate_polity_key_vec(rep_vals, "reporting_polity_code")
      out[[polity_col]][miss] <- rep_vals[miss]
      miss <- is.na(out[[polity_col]])
      if (!any(miss)) {
        return(out)
      }
    }
  }
  has_area_year <- !is.null(area_col) &&
    !is.null(year_col) &&
    rlang::has_name(out, area_col) &&
    rlang::has_name(out, year_col)
  if (!has_area_year) {
    return(out)
  }
  key_tbl <- tibble::tibble(
    ..whep_area = out[[area_col]][miss],
    ..whep_year = out[[year_col]][miss]
  )
  resolved <- add_polity_code(
    key_tbl,
    code_column = "..whep_area",
    year_column = "..whep_year",
    polity_code_column = polity_col
  )
  out[[polity_col]][miss] <- resolved[[polity_col]]
  out
}

.has_populated_polity_key <- function(df, col) {
  if (is.null(col) || !rlang::has_name(df, col)) {
    return(FALSE)
  }
  if (nrow(df) == 0L) {
    return(TRUE)
  }
  !all(is.na(df[[col]]))
}

.validate_polity_key_vec <- function(x, col) {
  if (!is.character(x)) {
    cli::cli_abort(
      c(
        "Polity key column {.field {col}} must be a character vector.",
        "x" = "Got {.cls {class(x)}}."
      ),
      class = "whep_invalid_polity_key"
    )
  }
  non_na <- x[!is.na(x)]
  if (any(!nzchar(trimws(non_na)))) {
    cli::cli_abort(
      "Polity key column {.field {col}} must not contain empty strings.",
      class = "whep_invalid_polity_key"
    )
  }
  invisible(x)
}

.abort_missing_polity_key <- function(df, year_col, polity_col, area_col) {
  fallback_cols <- c(area_col, year_col)
  missing_fallback <- fallback_cols[!rlang::has_name(df, fallback_cols)]
  area_label <- area_col %||% "area_code"
  year_label <- year_col %||% "year"
  polity_note <- if (rlang::has_name(df, polity_col)) {
    "Column {.field {polity_col}} is present but all {.val NA}."
  } else {
    "Column {.field {polity_col}} (and {.field reporting_polity_code}) is absent."
  }
  fallback_note <- if (length(missing_fallback) > 0L) {
    "Fallback key column{?s} {.field {missing_fallback}} {?is/are} missing."
  } else {
    "Provide a non-NULL {.arg area_col} and {.arg year_col} to resolve."
  }
  cli::cli_abort(
    c(
      "Cannot determine polity key {.field {polity_col}} for {.arg df}.",
      "x" = polity_note,
      "x" = fallback_note,
      "i" = "Supply {.field {polity_col}}, {.field reporting_polity_code}, or
             both {.field {area_label}} and {.field {year_label}}."
    ),
    class = "whep_missing_polity_key"
  )
}
