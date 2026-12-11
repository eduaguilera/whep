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

# Which stand-in a row gets when NO mapped period covers its (anchored) year.
#
# `"forward"` (default) prefers a period that has NOT STARTED yet over one that
# has already ENDED; `"nearest"` is the pre-#705 behaviour, pure year distance.
# Both then break ties on distance and on the earlier start.
#
# Distance alone splits one reporting area's series between two entities at the
# year the arithmetic happens to flip, with nothing in the data marking the
# break. FAOSTAT area 178 Eritrea resolved 1850-1972 to `ERI-1889-1952`, the
# Italian colonial administration, and 1973-1992 to `ERI-1993-2025` -- 1973 is
# simply where 1993 gets nearer than 1952. Area 273 Montenegro split at 1961
# between `MNE-1913-1918` and `MNE-2006-2025`, and that one turned on a SINGLE
# year: 1961 - 1918 + 1 = 44 against 2006 - 1961 = 45.
#
# Preferring the not-yet-started period keeps each area on one entity and keeps
# the back-cast anchor's own intent, which is to map pre-anchor data to the
# 1961 territory "instead of a larger historical-extent period". When no period
# covers 1961 the nearest one behind it is exactly such a historical-extent
# period. It also makes the two areas consistent with the other 22 that have no
# period at the anchor -- the post-Soviet and post-Yugoslav areas, whose only
# period starts in 1991/1992 and which therefore already resolve forward.
#
# Measured over the whole crosswalk x 1850-2025: 235 of 46,640 (area, year)
# pairs change, all of them areas 178 and 273. See whep#705.
.polity_stand_in_mode <- function() {
  valid <- c("forward", "nearest")
  mode <- getOption("whep.polity_stand_in", "forward")
  if (!rlang::is_string(mode) || !mode %in% valid) {
    cli::cli_abort(c(
      "{.code options(whep.polity_stand_in)} must be one of {.val {valid}}.",
      "x" = "It is {.val {mode}}."
    ))
  }
  mode
}

# Which territory a pre-anchor row is labelled with (whep#748).
#
# A pre-1961 row is a reconstruction with two territorial references. Its LEVEL
# is the area's reported value at `backcast_anchor`, walked backwards by
# `fill_proxy_growth()`, so it describes the anchor year's territory. Its
# year-on-year MOVEMENT is a ratio of LUH2 land from the `luh2-areas` pin,
# which is keyed on present-day ISO3, so it describes today's territory. Where
# a territory changed after the anchor no single polity is right for both, and
# `polity_anchor_drift()` reports where they differ.
#
# - `"anchor"` (default): the polity live at `backcast_anchor`, which names the
#   territory of the level. What WHEP has always published.
# - `"present_day"`: the polity live at `.backcast_reference_year()`, which
#   names the territory of the movement. An area with no polity live in that
#   year keeps its anchor polity rather than a stand-in, because there is then
#   no present-day territory to name. It changes no value of the table it
#   labels and no `polity_area_code` bucket: over the crosswalk's 1850-1960
#   grid it relabels 5,106 `(area, year)` pairs of 46 areas, exactly the pairs
#   `polity_anchor_drift()` reports with a reference polity live in 2023. A
#   consumer that joins on `reporting_polity_code` follows the label.
#
# Which one a published row should carry has defensible alternatives and is the
# maintainer's call, so both are implemented and the default is today's.
# `mode` lets an exported resolver take an explicit argument; without one, one
# switch, `options(whep.backcast_polity = )`, covers every call site, as with
# `whep.polity_mapping_status`.
.backcast_polity_mode <- function(mode = NULL) {
  valid <- c("anchor", "present_day")
  if (!is.null(mode)) {
    return(rlang::arg_match(mode, valid))
  }
  mode <- getOption("whep.backcast_polity", "anchor")
  if (!rlang::is_string(mode) || !mode %in% valid) {
    cli::cli_abort(c(
      "{.code options(whep.backcast_polity)} must be one of {.val {valid}}.",
      "x" = "It is {.val {mode}}."
    ))
  }
  mode
}

# The year whose territory `"present_day"` names: the default `end_year` of
# `build_primary_production()` and the default `reference_year` of
# `polity_anchor_drift()`, so the convention relabels exactly the territory the
# diagnostic measures against. On the shipped crosswalk every reference year
# from 2014 to 2024 gives the same answer, so the choice is not load-bearing.
.backcast_reference_year <- function() {
  2023L
}

# Re-resolve the pre-anchor rows of `dt` at the reference year, and keep the
# answer only where the area has a polity live in that year.
#
# The rows are resolved again rather than deduplicated by area and joined back,
# because that join would be keyed on `area_code` with no year, the year-blind
# territorial key `.territorial_joins()` exists to catch.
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
    year = .backcast_reference_year()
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

.order_stand_in_matches <- function(matches, rowid_col) {
  keys <- if (identical(.polity_stand_in_mode(), "forward")) {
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

.add_polity_columns_dt <- function(
  data,
  code_col = "area_code",
  year_col = "year",
  prefix = "",
  include_unmapped = FALSE,
  backcast_anchor = 1961L,
  backcast_polity = "anchor"
) {
  if (!data.table::is.data.table(data)) {
    data.table::setDT(data)
  }
  dt <- data.table::copy(data)

  if (!code_col %in% names(dt)) {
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
  old_cols <- intersect(mapped_cols, names(dt))
  if (length(old_cols) > 0) {
    dt[, (old_cols) := NULL]
  }

  rowid_col <- "..whep_polity_rowid"
  dt[, (rowid_col) := .I]

  if (!is.null(year_col) && year_col %in% names(dt)) {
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
  out <- merge(dt, map, by = rowid_col, all.x = TRUE, sort = FALSE)
  data.table::setorderv(out, rowid_col)
  out[, (rowid_col) := NULL]
  out
}

# The out-of-span signal on published output: available, and OFF by default.
#
# `add_polity_code()` says a nearest-period stand-in "is attributed to a polity
# that did not exist in that year, so treat it as a coverage gap", and reports it
# as `mapping_status == "out_of_span"`. The reporting-column boundary below then
# deleted that column, so the documented uncertainty was visible in the resolver
# and invisible in every built dataset (whep#545).
#
# Which of the two repairs to adopt is an owner decision, not a bug fix, because
# either changes the schema of ~100 exported outputs and some consumers assert
# exact column sets. So both are implemented and neither is imposed: the default
# leaves every published schema exactly where it is, and
# `options(whep.polity_mapping_status = )` selects
#
# - `"none"` (default): today's behaviour, no extra column.
# - `"flag"`: one logical `reporting_polity_out_of_span` /
#   `partner_polity_out_of_span`, the only part of the status a consumer can act
#   on, leaving `"matched"`/`"manual"` provenance to `polity_area_crosswalk`.
#   It stays STRICTLY `"out_of_span"`: whep#763 added `"backcast_anchor"` to the
#   vocabulary, and folding it into a column named after the other class would
#   move the values of an already-published (if opt-in) column while making
#   the two indistinguishable again, which is the defect that issue is about.
#   `"status"` and `polity_coverage_gaps()` both carry the new class.
# - `"status"`: the full `reporting_mapping_status` / `partner_mapping_status`,
#   which loses no information.
#
# One switch covers every call site, as with `whep.unfold_rest_of_world`, because
# ~100 outputs disagreeing about whether they carry the column would be worse
# than none of them carrying it. `polity_coverage_gaps()` answers the same
# question for an already-built table without any schema change at all, and is
# what a consumer should reach for first.
.polity_status_mode <- function(mode = NULL) {
  valid <- c("none", "flag", "status")
  if (!is.null(mode)) {
    return(rlang::arg_match(mode, valid))
  }
  # A mistyped option would otherwise be reported as a bad `mode` argument the
  # caller never passed, and silently ignoring it would leave the signal off in
  # exactly the run that asked for it.
  mode <- getOption("whep.polity_mapping_status", "none")
  if (!rlang::is_string(mode) || !mode %in% valid) {
    cli::cli_abort(c(
      "{.code options(whep.polity_mapping_status)} must be one of
       {.val {valid}}.",
      "x" = "It is {.val {mode}}."
    ))
  }
  mode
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
  if (all(purrr::map2_lgl(carried, fresh, .polity_values_equal))) {
    return(TRUE)
  }
  # A carried NA where the resolution has an answer is an INCOMPLETE carry, not
  # a contradiction -- `bind_rows()` filling in rows the fold never saw is the
  # ordinary way to get one -- so it just re-resolves. Two different non-NA
  # answers for one key cannot both be right, and that is worth saying out loud.
  if (any(purrr::map2_lgl(carried, fresh, .polity_values_contradict))) {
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

.polity_values_equal <- function(x, y) {
  isTRUE(all.equal(x, y, check.attributes = FALSE))
}

.polity_values_contradict <- function(x, y) {
  both <- !is.na(x) & !is.na(y)
  any(both & x != y)
}

.add_reporting_polity_columns <- function(
  table,
  code_column = "area_code",
  mapping_status = NULL
) {
  mode <- .polity_status_mode(mapping_status)
  dt <- data.table::as.data.table(table)
  if (.carried_reporting_polity(dt, code_column, mode)) {
    # A copy, because `as.data.table()` hands back the caller's own data.table
    # when it is given one, and the resolving path below never reorders the
    # input's columns by reference.
    out <- data.table::copy(dt)
    # The identity is kept, but a status column from an earlier run under a
    # different `whep.polity_mapping_status` is not: the carried path only runs
    # in `"none"` mode, where that column is exactly what the resolving path
    # drops, and leaving it would publish a status no longer tracking anything.
    stale <- intersect(.polity_status_cols("reporting_"), names(out))
    if (length(stale) > 0L) {
      out[, (stale) := NULL]
    }
    return(.order_reporting_polity_cols(out, code_column, character(0)))
  }
  drop_existing <- intersect(
    c(
      "polity_area_code",
      "reporting_polity_code",
      "reporting_polity_name",
      "reporting_polity_has_geometry",
      .polity_status_cols("reporting_")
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
    prefix = "reporting_",
    include_unmapped = TRUE,
    backcast_polity = .backcast_polity_mode()
  )
  if ("reporting_has_geometry" %in% names(out)) {
    data.table::setnames(
      out,
      "reporting_has_geometry",
      "reporting_polity_has_geometry"
    )
  }
  out[, polity_area_code := reporting_polity_area_code]
  kept <- .keep_polity_status_col(out, "reporting_", mode)
  out[,
    setdiff(
      c(
        "reporting_area_name",
        "reporting_area_iso3c",
        "reporting_polity_area_code",
        "reporting_polity_start_year",
        "reporting_polity_end_year",
        "reporting_mapping_status"
      ),
      kept
    ) := NULL
  ]

  .order_reporting_polity_cols(out, code_column, kept)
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
  out <- tibble::as_tibble(out)
  # data.table's over-allocation pointer survives the tibble conversion, which
  # makes an otherwise unchanged output compare unequal to a plain tibble and
  # can trigger data.table's shallow-copy warning downstream.
  attr(out, ".internal.selfref") <- NULL
  out
}

# Attach the reporting-polity columns only to a frame that still carries the
# area key. A few outputs have no `area_code` to resolve a polity from -- the
# IMAGE-region aggregate is keyed by region, and `calculate_n_surplus()` accepts
# any balance the caller hands it -- and aborting there would be a regression
# rather than a caught error.
.add_polity_columns_if_keyed <- function(table, code_column = "area_code") {
  if (!rlang::has_name(table, code_column)) {
    return(table)
  }
  .add_reporting_polity_columns(table, code_column = code_column)
}

.add_partner_polity_columns <- function(
  table,
  code_column = "area_code_partner",
  mapping_status = NULL
) {
  mode <- .polity_status_mode(mapping_status)
  dt <- data.table::as.data.table(table)
  drop_existing <- intersect(
    c(
      "partner_polity_code",
      "partner_polity_name",
      "partner_polity_has_geometry",
      .polity_status_cols("partner_")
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
    prefix = "partner_",
    include_unmapped = TRUE,
    backcast_polity = .backcast_polity_mode()
  )
  if ("partner_has_geometry" %in% names(out)) {
    data.table::setnames(
      out,
      "partner_has_geometry",
      "partner_polity_has_geometry"
    )
  }
  # Keep `partner_polity_area_code` so FABIO-collapsed partners are
  # canonicalized symmetrically with the reporting side's `polity_area_code`.
  kept <- .keep_polity_status_col(out, "partner_", mode)
  out[,
    setdiff(
      c(
        "partner_area_name",
        "partner_area_iso3c",
        "partner_polity_start_year",
        "partner_polity_end_year",
        "partner_mapping_status"
      ),
      kept
    ) := NULL
  ]

  leading_cols <- c(
    "year",
    code_column,
    "partner_polity_area_code",
    "partner_polity_code",
    "partner_polity_name",
    "partner_polity_has_geometry",
    kept
  )
  data.table::setcolorder(
    out,
    c(intersect(leading_cols, names(out)), setdiff(names(out), leading_cols))
  )
  tibble::as_tibble(out)
}

.reporting_polity_cols <- function() {
  c(
    "polity_area_code",
    "reporting_polity_code",
    "reporting_polity_name",
    "reporting_polity_has_geometry"
  )
}

.role_polity_cols <- function(role) {
  paste0(
    role,
    c(
      "_polity_code",
      "_polity_name",
      "_polity_has_geometry"
    )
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
  out <- tibble::as_tibble(table)
  if (!code_column %in% names(out)) {
    cli::cli_abort(
      "Column {.field {code_column}} is required for polity mapping."
    )
  }

  role_cols <- .role_polity_cols(role)
  out <- dplyr::select(out, -dplyr::any_of(role_cols))
  lookup <- .label_reporting_polity_lookup(labels) |>
    dplyr::transmute(
      "{code_column}" := .data$area_code,
      "{role_cols[[1]]}" := .data$reporting_polity_code,
      "{role_cols[[2]]}" := .data$reporting_polity_name,
      "{role_cols[[3]]}" := .data$reporting_polity_has_geometry
    )

  out |>
    dplyr::left_join(lookup, by = code_column) |>
    dplyr::relocate(
      dplyr::all_of(role_cols),
      .after = dplyr::all_of(code_column)
    )
}
