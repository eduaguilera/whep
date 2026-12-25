#' Find rows attributed to a polity not live in the row's year
#'
#' @description
#' [add_polity_code()] reports these rows in `mapping_status`, but WHEP's
#' published outputs do not carry that column: `reporting_polity_code` and
#' `reporting_polity_name` say which polity a row was attributed to, and nothing
#' says the polity did not exist in that row's year. This answers that question
#' for a table that has already been built, so a consumer joining on
#' `reporting_polity_code` can tell a real period hit from the two kinds of
#' substitute without re-deriving the crosswalk.
#'
#' Neither kind is an error and no row is dropped. It means the polygon,
#' population and period of the returned polity describe a different year than
#' the value does, so `gap_kind` names which kind a row is:
#'
#' - `"backcast_anchor"`: the row is before `backcast_anchor` and its polity was
#'   resolved at the anchor year, which is WHEP's own back-cast convention --
#'   pre-1961 series are reconstructions on the anchor year's territory, so a
#'   Soviet republic's 1900 land is booked to the republic that reports it
#'   today. The polity was matched at the anchor and simply had not begun by the
#'   row's own year.
#' - `"polity_not_started"`: no mapped period covered even the anchored year and
#'   the stand-in taken begins after it.
#' - `"polity_ended"`: the polity had ended, so the value covers a territory
#'   that entity no longer describes. This is the harder case: FAOSTAT area 51
#'   "Czechoslovakia" resolves to `F51-1947-1993` whatever year it is asked
#'   for, because nothing later is mapped to that area. Bucket 206 used to be
#'   the headline instance -- areas 276 Sudan and 277 South Sudan fold into it
#'   and its label `SUD-1956-2011` had ended at the secession (whep#414) -- and
#'   is no longer one: upstream minted `F206-2011-2025`, live over exactly the
#'   years the bucket sums both, and whep#860 wired it on.
#'
#' `gap_kind` is not derivable from the returned columns, which is why it is
#' returned rather than left to the caller. `"backcast_anchor"` is not visible
#' in the years at all -- the resolver matched a real period, at the anchor --
#' and the direction of the other two is read at the year the resolver actually
#' matched on, which the back-cast anchor floors at `backcast_anchor`, so a
#' pre-anchor row is classified as the anchor year it was resolved as rather
#' than as the year it carries.
#'
#' Measured on a real full-range `get_primary_production()`: 2,301 `(area,
#' year)` pairs / 7,247 rows are stand-ins, and the back-cast class adds 9,544
#' pairs the floor previously hid from this function entirely (whep#763).
#'
#' The resolution here is the same one the builds use, including the back-cast
#' anchor, so it reports what the table actually got rather than a second
#' reading of the crosswalk. The area column may hold either a FAOSTAT
#' `area_code` or the `polity_area_code` bucket that published outputs are keyed
#' by; both resolve through the same lookup.
#'
#' @param table A data frame carrying an area-code column, and a year column if
#'   the resolution is to be year-aware.
#' @param code_column Name of the column holding numeric area codes.
#' @param year_column Name of the column holding years. Set to `NULL`, or leave
#'   it absent from `table`, to use the current/default mapping, which has no
#'   gaps by construction.
#' @param backcast_anchor First year of reported (non-back-cast) FAOSTAT data;
#'   passed to the same resolution [add_polity_code()] documents. The
#'   territory a pre-anchor row is resolved to follows
#'   `options(whep.backcast_polity = )`, as the builds' labels do.
#'
#' @returns A tibble with one row per reported `(area_code, year)`, ordered by
#'   area code and year, carrying `area_code`, `year`, `polity_code`,
#'   `polity_name`, `polity_start_year`, `polity_end_year`, `gap_kind`
#'   (`"backcast_anchor"`, `"polity_not_started"` or `"polity_ended"`) and
#'   `n_rows`, the number of rows of `table` that pair carries. Zero rows means
#'   every row of `table` landed inside its polity's period, which is the
#'   intended state.
#'
#' @seealso [add_polity_code()] for the resolution itself,
#'   [polity_mapping_provenance()] for which authority a resolved identity
#'   rests on, and [polity_anchor_drift()] for the narrower question of whether
#'   a back-cast row's label describes the same territory its growth proxy was
#'   measured on.
#' @export
#' @examples
#' # FAOSTAT area 51 "Czechoslovakia" is the live case: `F51-1947-1993` ended in
#' # 1993 and nothing later is mapped to the area, so a post-1993 row is a
#' # stand-in. Area 238's 1850 row is the back-cast case: `ETH-1952-1993` labels
#' # it because that is the polity live at the anchor, 102 years later.
#' polity_coverage_gaps(
#'   tibble::tibble(
#'     area_code = c(51L, 51L, 238L),
#'     year = c(1990L, 2015L, 1850L),
#'     value = 1
#'   )
#' )
polity_coverage_gaps <- function(
  table,
  code_column = "area_code",
  year_column = "year",
  backcast_anchor = 1961L
) {
  dt <- data.table::as.data.table(table)
  if (!rlang::has_name(dt, code_column)) {
    cli::cli_abort(
      "Column {.field {code_column}} is required for {.arg table}."
    )
  }
  year_col <- if (!is.null(year_column) && rlang::has_name(dt, year_column)) {
    year_column
  } else {
    NULL
  }

  if (!is.null(year_col)) {
    counts <- dt[, list(n_rows = .N), by = c(code_column, year_col)]
    resolved <- .add_polity_columns_dt(
      counts[, c(code_column, year_col), with = FALSE],
      code_col = code_column,
      year_col = year_col,
      include_unmapped = TRUE,
      backcast_anchor = backcast_anchor,
      backcast_polity = .backcast_polity_mode()
    )
    data.table::set(resolved, j = "n_rows", value = counts[["n_rows"]])
    data.table::setnames(resolved, code_column, "area_code")
    if (year_col != "year") {
      data.table::setnames(resolved, year_col, "year")
    }
    gaps <- resolved[
      !is.na(mapping_status) & mapping_status %in% .polity_gap_statuses()
    ]
    if (nrow(gaps) > 0L) {
      gaps <- gaps[,
        lapply(.SD, sum),
        by = c(
          "area_code",
          "year",
          "polity_code",
          "polity_name",
          "polity_start_year",
          "polity_end_year",
          "mapping_status"
        ),
        .SDcols = "n_rows"
      ]
      data.table::setorderv(gaps, c("area_code", "year"))
    }
    gap_kind <- .polity_gap_kind(
      gaps[["year"]],
      gaps[["polity_start_year"]],
      backcast_anchor,
      gaps[["mapping_status"]]
    )
    out <- tibble::new_tibble(
      list(
        area_code = gaps[["area_code"]],
        year = gaps[["year"]],
        polity_code = gaps[["polity_code"]],
        polity_name = gaps[["polity_name"]],
        polity_start_year = gaps[["polity_start_year"]],
        polity_end_year = gaps[["polity_end_year"]],
        gap_kind = gap_kind,
        n_rows = as.integer(gaps[["n_rows"]])
      ),
      nrow = nrow(gaps)
    )
    return(whep_carry_access(out, table))
  }

  resolved <- .add_polity_columns_dt(
    dt[, c(code_column, year_col), with = FALSE],
    code_col = code_column,
    year_col = year_col,
    include_unmapped = TRUE,
    backcast_anchor = backcast_anchor,
    backcast_polity = .backcast_polity_mode()
  )
  data.table::setnames(resolved, code_column, "area_code")
  resolved[, year := NA_integer_]

  resolved[
    !is.na(mapping_status) & mapping_status %in% .polity_gap_statuses(),
    .(n_rows = .N),
    by = .(
      area_code,
      year,
      polity_code,
      polity_name,
      polity_start_year,
      polity_end_year,
      mapping_status
    )
  ] |>
    tibble::as_tibble() |>
    dplyr::mutate(
      gap_kind = .polity_gap_kind(
        .data$year,
        .data$polity_start_year,
        backcast_anchor,
        .data$mapping_status
      ),
      .before = "n_rows"
    ) |>
    dplyr::select(-"mapping_status") |>
    dplyr::arrange(.data$area_code, .data$year) |>
    whep_carry_access(table)
}

# Polity helpers ---------------------------------------------------------------

.polity_crosswalk <- function(include_unmapped = TRUE) {
  out <- data.table::as.data.table(polity_area_crosswalk)
  if (!include_unmapped) {
    out <- out[!is.na(polity_code)]
  }
  data.table::copy(out)
}

.current_area_lookup <- function(include_unmapped = TRUE) {
  out <- .polity_crosswalk(include_unmapped = include_unmapped)
  out <- out[!is.na(area_code)]
  # A period is "open" when it runs to the latest end year present in the
  # crosswalk (the open-period sentinel). Derive it from the data rather than
  # hardcoding a literal year, so it tracks future data extensions.
  open_end_year <- max(out$polity_end_year, na.rm = TRUE)
  out[,
    `:=`(
      has_polity = !is.na(polity_code),
      is_current = !is.na(polity_end_year) & polity_end_year >= open_end_year
    )
  ]
  data.table::setorderv(
    out,
    c(
      "area_code",
      "has_polity",
      "is_current",
      "polity_end_year",
      "polity_start_year"
    ),
    order = c(1L, -1L, -1L, -1L, -1L),
    na.last = TRUE
  )
  out <- unique(out, by = "area_code")
  out[, c("has_polity", "is_current") := NULL]
  out
}

# Crown dependencies and overseas territories (JEY, GGY, IMN, ALA, BLM, SXM)
# sit in the crosswalk with a polity but with no FAOSTAT `area_code`, so
# `.current_area_lookup()`'s `!is.na(area_code)` filter cannot see them and any
# source keyed by ISO3 silently loses their rows. This returns, for each such
# ISO3, the ISO3 of the reporting territory that answers for it: its sovereign.
#
# TWO ROUTES, AND THE SECOND IS NOT A NICETY. `.sovereign_by_polity()` asks
# which reporting area SHARES the dependency's `polity_code`. That is the
# tighter relation, but it holds only while the dependency has no polity of its
# own -- and giving it one is an upstream IMPROVEMENT, not a regression. The
# 2026-08-25 whep-polities re-sync did exactly that for Sint Maarten
# (`SXM-2010-2025`, one of the three successors it also gave `ANT-1961-2010`),
# so no reporting area shares its polity any more, the join dropped it, and its
# LUH2 land went from counted under `NLD` to counted nowhere.
#
# `.sovereign_by_prefix()` reads `legacy_polity_prefix` instead, which the
# crosswalk publishes on every row and which names the sovereign (FRA, GBR, FIN,
# NLD) whether or not the dependency has a polity of its own. It fires ONLY
# where the polity route found nothing, so it cannot move an answer that route
# already gives: on this snapshot the two agree on all five the polity route
# still resolves, and the fallback recovers the sixth. The prefix is an
# ISO3-like stem and NOT a polity code (#711), which is why it is joined to
# `area_iso3c` -- the same bridge `.read_fodder_euadb()` uses -- and never to
# `polities`.
.dependency_sovereign_iso3 <- function() {
  buckets <- .current_area_lookup(include_unmapped = FALSE)[!is.na(area_iso3c)]
  out <- merge(
    .dependency_periods(),
    .sovereign_by_polity(buckets),
    by = "polity_code",
    all.x = TRUE,
    sort = FALSE
  )
  out <- merge(
    out,
    .sovereign_by_prefix(buckets),
    by = "legacy_polity_prefix",
    all.x = TRUE,
    sort = FALSE
  )
  out[, sovereign_iso3c := data.table::fcoalesce(sovereign_iso3c, prefix_iso3c)]
  # A self-map would silently do nothing, and a dependency neither route
  # resolves has to stay out: `.attribute_dependency_land()` relabels rows to
  # whatever this names, so an `NA` here would erase them rather than move them.
  out <- out[
    !is.na(sovereign_iso3c) & sovereign_iso3c != iso3c,
    .(iso3c, sovereign_iso3c)
  ]
  data.table::setorderv(out, "iso3c")
  out
}

# One row per bucket-less territory: the most recent polity period, which is how
# `.current_area_lookup()` picks a code's current polity.
.dependency_periods <- function() {
  out <- .polity_crosswalk(include_unmapped = FALSE)[
    is.na(area_code) & !is.na(area_iso3c),
    .(
      iso3c = area_iso3c,
      polity_code,
      legacy_polity_prefix,
      polity_start_year,
      polity_end_year
    )
  ]
  data.table::setorderv(
    out,
    c("iso3c", "polity_end_year", "polity_start_year"),
    order = c(1L, -1L, -1L),
    na.last = TRUE
  )
  unique(out, by = "iso3c")
}

# The reporting ISO3 that answers for each polity, one row per polity. Kept
# deterministic where one polity spans several buckets (ROW, and the
# Sudan/Ethiopia splits) by taking the lowest area code.
.sovereign_by_polity <- function(buckets) {
  out <- buckets[, .(polity_code, sovereign_iso3c = area_iso3c, area_code)]
  data.table::setorderv(out, c("polity_code", "area_code"))
  out <- unique(out, by = "polity_code")
  out[, area_code := NULL]
  out
}

# The same lookup keyed on the vendored ISO3-like stem rather than on the
# polity, so a dependency that upstream has given its own polity can still name
# the territory that reports for it.
.sovereign_by_prefix <- function(buckets) {
  out <- buckets[
    !is.na(legacy_polity_prefix),
    .(legacy_polity_prefix, prefix_iso3c = area_iso3c, area_code)
  ]
  data.table::setorderv(out, c("legacy_polity_prefix", "area_code"))
  out <- unique(out, by = "legacy_polity_prefix")
  out[, area_code := NULL]
  out
}

# Exclusive upper bound of the years a crosswalk period covers, i.e. the period
# runs `polity_start_year:(polity_end_year - 1)`.
#
# `polity_end_year` is EXCLUSIVE. That is what `whep-polities` publishes -- a
# successor's `start_year` equals its predecessor's `end_year` (F51-1947-1993
# hands over to CZE-1993-2025 and SVK-1993-2025; SUD-1956-2011 to SDN-2011-2025
# and SSD-2011-2025), and 240 of the 245 FAOSTAT-map rows in the crosswalk carry
# `polity_end_year == map_year_end + 1L` against an inclusive `map_year_end`.
# It is also what `.area_year_polity_conflicts()`, `.polity_area_years()`,
# `resolve_polity_label()` and the crosswalk build already compute with.
#
# `map_year_end` is the last year upstream declares the reporting area reports
# under this period, inclusive, and the map is the authority on reporting years.
# In the four rows where it reaches past the territorial span it wins, so a
# reported year is never dropped for being one past a polity's end: four areas
# whose last reported year equals `polity_end_year` (15 Belgium-Luxembourg 1999,
# 151 Netherlands Antilles 2010, 206 Sudan (former) 2011, 228 USSR 1991) keep it,
# while the areas whose map span stops earlier (51 Czechoslovakia 1993, 186
# Serbia and Montenegro 2006, 248 Yugoslav SFR 1992) no longer answer for a year
# their polity had already ended in.
.polity_join_end_year <- function(polity_end_year, map_year_end, is_open) {
  territorial <- data.table::fifelse(
    is.na(polity_end_year),
    Inf,
    as.numeric(polity_end_year)
  )
  # EXCLUSIVE AT A SUCCESSION, INCLUSIVE AT THE OPEN END.
  #
  # A boundary between two epochs belongs to the successor, which is what the
  # exclusive reading buys. But a still-open interval has nothing after it, so
  # there is no double-count to prevent and excluding its terminal year simply
  # deletes a year. Measured on the shipped snapshot: 228 live polities end at
  # 2025 and a strictly exclusive rule left NONE of them covering 2025, so every
  # current-year row degraded from `matched` to `out_of_span` -- resolved only by
  # the nearest-period fallback, which is the pathology this epic removes.
  #
  # Openness is detected by ABSENCE OF A SUCCESSOR, not by comparing the end year
  # to the table maximum. The year test re-introduces the double-count for any
  # polity whose last interval ends at the maximum AND has a successor, and the
  # maximum itself moves (#530 took the table from 740 rows to 749). Measured:
  # 242 live polities are open, 228 of them end at 2025, and ZERO live polities
  # ending at 2025 are succeeded -- so the two agree today and the successor
  # test is the one that keeps agreeing.
  # `fifelse()` will not recycle its test, so a scalar `is_open` (which is what a
  # caller testing one period naturally passes) has to be widened here.
  is_open <- rep_len(as.logical(is_open), length(territorial))
  territorial <- data.table::fifelse(is_open, territorial + 1, territorial)
  reported <- data.table::fifelse(
    is.na(map_year_end),
    -Inf,
    as.numeric(map_year_end) + 1
  )
  pmax(territorial, reported)
}

# The year upstream's FAOSTAT map hands an area from this row to a later one,
# `Inf` where it hands over nothing. The resolver and both conflict detectors
# cap a row's span here.
#
# A hand-over normally coincides with the polity's own end, and then this
# changes nothing. It does not when upstream routes an area to a part of a
# polity that is still alive: whep-polities d45990a3 maps FAOSTAT Cyprus (50)
# to `CYP-1879-2025` over 1961-1974 and to `CYP-RA-1975-2025`, the
# government-controlled area, from 1975, and Serbia and Montenegro (186) to
# `SCG-XK-1999-2006` from 1999. The parent's territorial span still covers
# those years, so without the cap both rows answered and the
# `polity_start_year DESC` order in `add_polity_code()` decided. The map is the
# authority on reporting years (see `.polity_join_end_year()`), so its
# hand-over is the boundary. Rows without a map span (pre-1961 periods) hand
# over nothing.
.polity_map_handover <- function(area_code, map_year_start, map_year_end) {
  n <- length(area_code)
  if (n == 0L) {
    return(numeric(0L))
  }
  out <- rep(Inf, n)
  start <- as.numeric(map_year_start)
  end <- as.numeric(map_year_end)
  valid <- which(!is.na(area_code))
  if (length(valid) <= 1L) {
    return(out)
  }
  ac_v <- area_code[valid]
  dup <- duplicated(ac_v) | duplicated(ac_v, fromLast = TRUE)
  if (!any(dup)) {
    return(out)
  }
  grps <- split(valid[dup], ac_v[dup])
  for (idx in grps) {
    st <- start[idx]
    en <- end[idx]
    has_st <- !is.na(st)
    if (!any(has_st)) {
      next
    }
    st_ok <- st[has_st]
    for (k in seq_along(idx)) {
      ek <- en[k]
      if (!is.na(ek)) {
        later <- st_ok[ek < st_ok]
        if (length(later) > 0L) {
          out[idx[k]] <- min(later)
        }
      }
    }
  }
  out
}

# The first year a crosswalk row answers for, which is the polity's own start
# unless the row itself declares a later one.
#
# `applies_from_year` is `NA` on every row that answers for a REPORTING AREA,
# and the lower bound stays the territorial start there deliberately: a row
# that exists must resolve, so area 276 answers `SDN-2011-2025` from 2011 even
# though upstream begins reporting it in 2012. Narrowing every row to its
# `map_year_start` instead would send every pre-1961 period of a mapped area to
# the nearest-period fallback, which is what `.resolve_hist_trade_polities()`
# relies on NOT happening.
#
# A BUCKET-AGGREGATE ROW IS THE EXCEPTION, and it has to be. `F206-2011-2025`
# begins in 2011 because that is when `SUD-1956-2011` ends, but bucket 206 at
# 2011 is still FAOSTAT area 206 reporting alone and upstream's map decides that
# year; the bucket only becomes a two-territory sum in 2012, when areas 276 and
# 277 take over. Without this floor both rows match 2011, and the pick would
# fall to the `polity_start_year DESC` ordering below -- which fires on nothing
# in the shipped crosswalk (measured: zero `(area_code, year)` pairs match two
# rows, in all three Rest-of-World modes), so depending on it would decide a
# published label by a convention nothing has ever exercised.
.polity_join_start_year <- function(polity_start_year, applies_from_year) {
  territorial <- data.table::fifelse(
    is.na(polity_start_year),
    -Inf,
    as.numeric(polity_start_year)
  )
  declared <- data.table::fifelse(
    is.na(applies_from_year),
    -Inf,
    as.numeric(applies_from_year)
  )
  pmax(territorial, declared)
}

# Which polity codes upstream declares nothing succeeds. Read from `polities`
# rather than the crosswalk because succession is a fact about the polity, and
# the crosswalk does not carry the relation.
#
# READ IN BOTH DIRECTIONS, because upstream fills the two sides of that relation
# independently. `AGO-1975-2025` names `ANG-1905-1975` as its predecessor while
# `ANG-1905-1975` names no successor, so the forward column alone calls colonial
# Angola open, `.polity_join_end_year()` widens it into 1975 -- the year
# `AGO-1975-2025` starts -- and FAOSTAT area 7 gets two candidates for 1975,
# decided by row order (#683). Reading `predecessor` as well is not a second
# authority on succession, which is what the paragraph above argues against: it
# is the same upstream record, read symmetrically.
.open_polity_codes <- function(periods = polities) {
  succ <- periods$successor
  open <- is.na(succ) | !nzchar(trimws(succ))
  setdiff(
    unique(periods$polity_code[open]),
    .handed_over_polity_codes(periods)
  )
}

# Periods some other period is recorded as taking over from, AT THEIR END YEAR.
#
# THE YEAR TEST IS LOAD-BEARING, because `predecessor` records two different
# relations. One is a hand-over, where the predecessor stops: `AGO-1975-2025`
# from `ANG-1905-1975`, `BMU-1968-2025` from `BMU-1684-1968`, `REU-1946-2025`
# from `REU-1816-1946`. The other is a partial derivation, where a piece was
# carved out and the predecessor went on existing: `TRS-1947-1954` names
# `ITA-1919-2025`, `SYC-1903-2025` names `MUS-1800-2025`, `SWE-1905-2025` names
# `NOR-1800-2025`. Only the first ends the period, and requiring the successor
# to BEGIN where the predecessor ENDS (`polity_end_year` is exclusive, #577) is
# what separates them.
#
# Measured on the shipped snapshot: 8 codes are named as somebody's predecessor
# while recording no successor of their own, and exactly 3 begin-at-end --
# `ANG-1905-1975`, `BMU-1684-1968`, `REU-1816-1946`, all genuine hand-overs.
# Dropping the year test closes the other 5 as well, and 5 FAOSTAT areas then
# lose 2025 to the nearest-period fallback: the exact regression the widening
# exists to prevent.
#
# The `inner_join()` below is keyed on `polity_code` with no `year`, so it is
# registered in `.territorial_join_baseline()`. It is written as a join, and the
# renaming spelled in `by =` rather than in an upstream `select()`, so the audit
# in `R/join_audit.R` can see it: hiding it would be the debt that gate exists
# to stop.
.handed_over_polity_codes <- function(periods = polities) {
  # Column by column rather than `as.data.frame()`: `polities` is an `sf`
  # object, and materialising it whole to drop the geometry costs more than
  # everything else here put together, on a helper the resolver calls once per
  # lookup build.
  p <- tibble::tibble(
    polity_code = periods$polity_code,
    start_year = periods$start_year,
    end_year = periods$end_year,
    predecessor = periods$predecessor
  )
  named <- p |>
    dplyr::select("polity_code", "start_year", "predecessor") |>
    dplyr::filter(!is.na(.data$predecessor), nzchar(.data$predecessor)) |>
    tidyr::separate_longer_delim("predecessor", delim = ";") |>
    dplyr::mutate(predecessor = stringr::str_trim(.data$predecessor)) |>
    dplyr::filter(nzchar(.data$predecessor))

  named |>
    dplyr::inner_join(
      dplyr::select(p, "polity_code", "end_year"),
      by = c("predecessor" = "polity_code")
    ) |>
    dplyr::filter(.data$end_year == .data$start_year) |>
    dplyr::pull("predecessor") |>
    unique()
}

# The two resolutions that attribute a row to a polity not live in its year:
# the nearest-period stand-in, and the back-cast anchor. Named once, because
# `.polity_validity_gaps()` selects on the classes and a literal there would
# silently stop tracking this one.
.polity_gap_statuses <- function() {
  c("out_of_span", "backcast_anchor")
}

# Which class of gap a reported row is.
#
# `"backcast_anchor"` is read off the status rather than off the years, and has
# to be: the whole point of that class is that the resolver matched a real
# period AT THE ANCHOR, so no comparison the caller can write on the returned
# columns separates it from a row that matched at its own year. Its direction
# is not in question -- a period covering the anchor that does not cover an
# earlier row's year can only start after it -- so naming the direction again
# would say nothing, while naming the CAUSE distinguishes WHEP's own back-cast
# convention from a hole in the crosswalk.
#
# For the stand-ins the direction is the question, and the comparison is
# against the year the resolver matched on, not the row's year:
# `.add_polity_columns_dt()` floors the lookup year at `backcast_anchor`, so a
# pre-anchor row is matched as the anchor year and could land on a polity that
# had already ENDED by then, which comparing the raw year would call
# `"polity_not_started"`. The two answers used to differ for 165 rows of a real
# `get_primary_production()`, areas 178 and 273; whep#705 made the stand-in
# prefer a not-yet-started period, so on the
# shipped snapshot they now agree for every (area, year) pair of the crosswalk.
# Keep the matched year anyway -- it is what the resolver decided on, and a
# future crosswalk with an area whose only periods all lie behind the anchor
# brings the divergence back.
#
# A polity with no published start year cannot be one this row precedes, so it
# is reported as ended: `mapping_status == "out_of_span"` already established
# that the row is outside the period in one direction or the other.
.polity_gap_kind <- function(
  year,
  polity_start_year,
  backcast_anchor,
  mapping_status = NA_character_
) {
  match_year <- pmax(as.numeric(year), as.numeric(backcast_anchor))
  not_started <- !is.na(polity_start_year) &
    !is.na(match_year) &
    match_year < polity_start_year
  # `%in%` rather than `==`, so a missing status is FALSE instead of NA, and
  # `rep_len()` so the default scalar widens to the vector `fcase()` needs.
  anchored <- rep_len(
    mapping_status %in% "backcast_anchor",
    length(not_started)
  )
  data.table::fcase(
    anchored    , "backcast_anchor"    ,
    not_started , "polity_not_started" ,
    default = "polity_ended"
  )
}

# ---- ISO3 -> numeric area_code -----------------------------------------
#
# The canonical iso3c -> area_code lookup. It maps to `polity_area_code`, NOT
# to `code`: two ISO3 codes carry a historical predecessor as a second `code`
# (ETH is both 238 Ethiopia and 62 Ethiopia PDR; SDN is both 276 Sudan and 206
# Sudan (former)), so a `code` lookup returns two rows for them. Both members
# of each pair already share one `polity_area_code` (238 and 206), which is
# also the code the commodity balances actually carry, so mapping there is
# unique by construction rather than by picking a winner: 257 iso3c, 257 rows.
#
# "By construction" only holds while the fold does. Promoting area 276 out of
# bucket 206 (`options(whep.unfold_predecessor_bucket = "all")`, whep#680)
# gives SDN two codes -- 206 from the retired "Sudan (former)" row and 276 from
# the live one -- so uniqueness is re-established by `.iso3_year_area_bridge()`
# via `.iso3_bridge_resolve_live()`, preferring the latest-reporting code.
.iso3c_area_code_lookup <- function() {
  .iso3_year_area_bridge(
    years = NULL,
    code_col = "polity_area_code",
    include_unmapped = TRUE
  )
}

# Unified year-aware (or live-year) ISO3 -> numeric area code bridge (whep#680).
#
# Resolves 3-letter ISO3 codes from `polity_area_crosswalk` (via
# `.polity_crosswalk()`, so both unfold switches apply from one source) to
# `polity_area_code` (the aggregation bucket, default) or raw FAOSTAT
# `area_code`.
#
# - `years = NULL`: one row per `iso3c` (`iso3c`, `area_code`), preferring the
#   latest-reporting code when an ISO3 maps to both a retired predecessor and
#   its live successor (e.g. SDN -> 206 and 276 under un-fold).
# - `years = <integer>`: one row per `(iso3c, year)` (`iso3c`, `year`,
#   `area_code`), selecting in each year the earliest-ending code still
#   reporting then (SDN -> 206 <=2011 / 276 >=2012; ETH -> 62 <=1992 /
#   238 >=1993), or the latest-ending code once every candidate has ended.
# - `collapse_pre_split = TRUE` (with `years`): for any active code-reuse split
#   derived from `whep::polities` + the crosswalk (e.g. 206 <=2011 -> 276 SDN +
#   277 SSD; 62 <=1992 -> 238 ETH + 178 ERI), maps the sibling successor ISO3
#   (`SSD` <=2011 -> 206; `ERI` <=1992 -> 62) onto the predecessor code so
#   pre-split territory sums are conserved.
.iso3_year_area_bridge <- function(
  years = NULL,
  crosswalk = NULL,
  code_col = c("polity_area_code", "area_code"),
  include_unmapped = FALSE,
  prefer_canonical = FALSE,
  collapse_pre_split = FALSE
) {
  code_col <- rlang::arg_match(code_col)
  cw <- if (is.null(crosswalk)) {
    tibble::as_tibble(.polity_crosswalk(include_unmapped = include_unmapped))
  } else {
    out <- tibble::as_tibble(crosswalk)
    if (!include_unmapped && rlang::has_name(out, "polity_code")) {
      out <- out[!is.na(out$polity_code), , drop = FALSE]
    }
    out
  }
  cand <- .iso3_bridge_candidates(cw, code_col)
  if (isTRUE(prefer_canonical) && identical(code_col, "area_code")) {
    cand <- .iso3_bridge_filter_canon(cand)
  }
  if (is.null(years)) {
    return(.iso3_bridge_resolve_live(cand))
  }
  yr_vec <- sort(unique(as.integer(years[!is.na(years)])))
  if (length(yr_vec) == 0L || nrow(cand) == 0L) {
    return(tibble::tibble(
      iso3c = character(0),
      year = integer(0),
      area_code = integer(0)
    ))
  }
  out <- .iso3_bridge_resolve_years(cand, yr_vec)
  if (isTRUE(collapse_pre_split)) {
    out <- .apply_pre_split_collapse(out, cand)
  }
  out
}

# Candidate `(iso3c, area_code)` pairs with canonical flag and last reporting
# year. Uses base indexing so the crosswalk reduction stays out of the
# year-free territorial join/grouping audit.
.iso3_bridge_candidates <- function(cw, code_col) {
  empty <- tibble::tibble(
    iso3c = character(0),
    area_code = integer(0),
    is_canonical = logical(0),
    last_year = numeric(0)
  )
  if (nrow(cw) == 0L || !all(c("area_iso3c", code_col) %in% names(cw))) {
    return(empty)
  }
  iso <- as.character(cw$area_iso3c)
  target <- as.integer(cw[[code_col]])
  keep <- !is.na(iso) & nchar(iso) == 3L & !is.na(target)
  if (!any(keep)) {
    return(empty)
  }
  has_both <- all(c("area_code", "polity_area_code") %in% names(cw))
  raw_canon <- if (has_both) {
    !is.na(cw$area_code[keep]) &
      !is.na(cw$polity_area_code[keep]) &
      as.integer(cw$area_code[keep]) == as.integer(cw$polity_area_code[keep])
  } else {
    rep(FALSE, sum(keep))
  }
  key <- paste(iso[keep], target[keep], sep = "\r")
  canon_by_key <- tapply(raw_canon, key, any)
  first <- !duplicated(key)
  u_iso <- iso[keep][first]
  u_target <- target[keep][first]
  u_key <- key[first]
  last_map <- .iso3_bridge_last_years(cw, code_col)
  tibble::tibble(
    iso3c = u_iso,
    area_code = u_target,
    is_canonical = unname(as.logical(canon_by_key[u_key])),
    last_year = unname(as.numeric(last_map[as.character(u_target)]))
  )
}

# Named numeric vector of last reporting year per target code, preferring
# `cw$map_year_end` where populated and falling back to the shipped FAOSTAT map
# windows so deduplicated lookups (like `.current_area_lookup()`) still know
# each area's last reporting year.
.iso3_bridge_last_years <- function(cw, code_col) {
  shipped <- .area_last_reporting_year()
  out <- stats::setNames(
    as.numeric(shipped$last_year),
    as.character(shipped$area_code)
  )
  if (!rlang::has_name(cw, "map_year_end")) {
    return(out)
  }
  codes <- as.integer(cw[[code_col]])
  ends <- as.numeric(cw$map_year_end)
  ok <- !is.na(codes) & !is.na(ends)
  if (!any(ok)) {
    return(out)
  }
  cw_max <- tapply(ends[ok], as.character(codes[ok]), max)
  out[names(cw_max)] <- as.numeric(cw_max)
  out
}

# Keep canonical reporting areas (`area_code == polity_area_code`) for any ISO3
# that has at least one; keep all candidates for ISO3s that have none.
.iso3_bridge_filter_canon <- function(cand) {
  if (nrow(cand) == 0L) {
    return(cand)
  }
  has_canon <- tapply(cand$is_canonical, cand$iso3c, any)
  keep <- ifelse(has_canon[cand$iso3c], cand$is_canonical, TRUE)
  cand[keep, , drop = FALSE]
}

# Resolve each ISO3 to a single live/latest-reporting code, aborting on ties.
.iso3_bridge_resolve_live <- function(cand) {
  if (nrow(cand) == 0L) {
    return(tibble::tibble(iso3c = character(0), area_code = integer(0)))
  }
  dup_iso <- unique(cand$iso3c[duplicated(cand$iso3c)])
  if (length(dup_iso) == 0L) {
    return(cand[, c("iso3c", "area_code"), drop = FALSE])
  }
  tied <- cand[cand$iso3c %in% dup_iso, , drop = FALSE]
  ly <- ifelse(is.na(tied$last_year), -Inf, tied$last_year)
  max_ly <- stats::ave(ly, tied$iso3c, FUN = max)
  ranked <- tied[ly == max_ly, , drop = FALSE]
  unresolved <- sort(unique(ranked$iso3c[duplicated(ranked$iso3c)]))
  if (length(unresolved) > 0L) {
    cli::cli_abort(
      c(
        "Cannot map {length(unresolved)} ISO3 code{?s} to one FAOSTAT area.",
        x = "More than one area reports to the same year: {.val {unresolved}}."
      ),
      class = "whep_ambiguous_iso3_area"
    )
  }
  dplyr::bind_rows(
    cand[!cand$iso3c %in% dup_iso, c("iso3c", "area_code"), drop = FALSE],
    ranked[, c("iso3c", "area_code"), drop = FALSE]
  )
}

# Resolve each `(iso3c, year)` to one area code: among candidates still
# reporting in `year` (`coalesce(last_year, Inf) >= year`), pick the one that
# stops earliest; once all have ended, pick the one that stopped latest.
.iso3_bridge_resolve_years <- function(cand, yr_vec) {
  n_yr <- length(yr_vec)
  dup_iso <- unique(cand$iso3c[duplicated(cand$iso3c)])
  single <- cand[!cand$iso3c %in% dup_iso, , drop = FALSE]
  out_single <- tibble::tibble(
    iso3c = rep(single$iso3c, each = n_yr),
    year = rep(yr_vec, times = nrow(single)),
    area_code = rep(single$area_code, each = n_yr)
  )
  if (length(dup_iso) == 0L) {
    return(out_single)
  }
  multi <- cand[cand$iso3c %in% dup_iso, , drop = FALSE]
  multi$eff_last <- ifelse(is.na(multi$last_year), Inf, multi$last_year)
  same_last <- duplicated(paste(multi$iso3c, multi$eff_last, sep = "\r"))
  if (any(same_last)) {
    bad <- sort(unique(multi$iso3c[same_last]))
    cli::cli_abort(
      c(
        "Cannot map {length(bad)} ISO3 code{?s} to one FAOSTAT area.",
        x = "More than one area reports to the same year: {.val {bad}}."
      ),
      class = "whep_ambiguous_iso3_area"
    )
  }
  resolved <- lapply(split(multi, multi$iso3c), function(sub_df) {
    ord_asc <- order(sub_df$eff_last, sub_df$area_code)
    sub_df <- sub_df[ord_asc, , drop = FALSE]
    slot <- pmin(
      findInterval(yr_vec, sub_df$eff_last, left.open = TRUE) + 1L,
      nrow(sub_df)
    )
    tibble::tibble(
      iso3c = rep(sub_df$iso3c[[1L]], n_yr),
      year = yr_vec,
      area_code = sub_df$area_code[slot]
    )
  })
  dplyr::bind_rows(out_single, dplyr::bind_rows(resolved))
}

# Derive retired predecessor -> successor FAOSTAT area splits symmetrically
# from `whep::polities` (`successor` and `predecessor` columns) and
# `whep::polity_area_crosswalk`. Returns one row per `(pred_area, succ_area)`
# where `pred_area` stopped reporting before the vocabulary horizon and
# `succ_area` starts reporting after `pred_area` ended.
.predecessor_successor_areas <- function(
  crosswalk = whep::polity_area_crosswalk,
  periods = whep::polities
) {
  empty <- tibble::tibble(
    pred_area = integer(0),
    pred_iso3 = character(0),
    pred_last = integer(0),
    succ_area = integer(0),
    succ_iso3 = character(0),
    succ_first = integer(0)
  )
  cw <- tibble::as_tibble(crosswalk)
  needed <- c("area_code", "polity_code", "map_year_start", "map_year_end")
  if (nrow(cw) == 0L || !all(needed %in% names(cw))) {
    return(empty)
  }
  ok_map <- !is.na(cw$area_code) &
    !is.na(cw$polity_code) &
    !is.na(cw$map_year_start) &
    !is.na(cw$map_year_end)
  if (!any(ok_map)) {
    return(empty)
  }
  cw_m <- cw[ok_map, , drop = FALSE]
  area_chr <- as.character(as.integer(cw_m$area_code))
  area_first <- tapply(as.integer(cw_m$map_year_start), area_chr, min)
  area_last <- tapply(as.integer(cw_m$map_year_end), area_chr, max)
  horizon <- max(as.integer(area_last), na.rm = TRUE)

  iso_vec <- if (rlang::has_name(cw_m, "area_iso3c")) {
    as.character(cw_m$area_iso3c)
  } else {
    rep(NA_character_, nrow(cw_m))
  }
  pol_area <- unique(tibble::tibble(
    polity_code = as.character(cw_m$polity_code),
    area_code = as.integer(cw_m$area_code),
    iso3c = iso_vec
  ))

  p_code <- as.character(periods$polity_code)
  fwd_raw <- stringr::str_split(as.character(periods$successor), ";\\s*")
  rev_raw <- stringr::str_split(as.character(periods$predecessor), ";\\s*")
  fwd_ok <- lengths(fwd_raw) > 0L
  rev_ok <- lengths(rev_raw) > 0L
  pred_e <- c(
    rep(p_code[fwd_ok], lengths(fwd_raw[fwd_ok])),
    unlist(rev_raw[rev_ok], use.names = FALSE)
  )
  succ_e <- c(
    unlist(fwd_raw[fwd_ok], use.names = FALSE),
    rep(p_code[rev_ok], lengths(rev_raw[rev_ok]))
  )
  valid_e <- !is.na(pred_e) & nzchar(pred_e) & !is.na(succ_e) & nzchar(succ_e)
  edges <- unique(tibble::tibble(
    pred = pred_e[valid_e],
    succ = succ_e[valid_e]
  ))
  if (nrow(edges) == 0L) {
    return(empty)
  }

  pred_by_pol <- split(seq_len(nrow(pol_area)), pol_area$polity_code)
  pol_keys <- names(pred_by_pol)
  p_id <- match(edges$pred, pol_keys)
  s_id <- match(edges$succ, pol_keys)
  both <- which(!is.na(p_id) & !is.na(s_id))
  if (length(both) == 0L) {
    return(empty)
  }
  p_lists <- pred_by_pol[p_id[both]]
  s_lists <- pred_by_pol[s_id[both]]
  p_lens <- lengths(p_lists)
  s_lens <- lengths(s_lists)
  p_idx <- unlist(
    mapply(rep, p_lists, each = s_lens, SIMPLIFY = FALSE),
    use.names = FALSE
  )
  s_idx <- unlist(
    mapply(rep, s_lists, times = p_lens, SIMPLIFY = FALSE),
    use.names = FALSE
  )
  pa <- pol_area$area_code[p_idx]
  sa <- pol_area$area_code[s_idx]
  pl <- as.integer(area_last[as.character(pa)])
  sf <- as.integer(area_first[as.character(sa)])
  keep <- pa != sa & pl < horizon & sf > pl
  if (!any(keep)) {
    return(empty)
  }
  unique(tibble::tibble(
    pred_area = pa[keep],
    pred_iso3 = pol_area$iso3c[p_idx[keep]],
    pred_last = pl[keep],
    succ_area = sa[keep],
    succ_iso3 = pol_area$iso3c[s_idx[keep]],
    succ_first = sf[keep]
  ))
}

# For any code-reuse split where the predecessor is active as its own key in
# `cand` (e.g. SDN -> 206 <=2011 / 276 >=2012, or ETH -> 62 <=1992 / 238
# >=1993), collapse sibling successor ISO3s (`SSD` <=2011 -> 206; `ERI` <=1992
# -> 62) onto the predecessor code for years up to `pred_last`.
.apply_pre_split_collapse <- function(out, cand) {
  splits <- .predecessor_successor_areas()
  if (nrow(splits) == 0L) {
    return(out)
  }
  reuse_preds <- unique(splits$pred_area[
    !is.na(splits$pred_iso3) &
      !is.na(splits$succ_iso3) &
      splits$pred_iso3 == splits$succ_iso3
  ])
  if (length(reuse_preds) == 0L) {
    return(out)
  }
  siblings <- splits[
    splits$pred_area %in%
      reuse_preds &
      !is.na(splits$succ_iso3) &
      splits$succ_iso3 != splits$pred_iso3,
    ,
    drop = FALSE
  ]
  if (nrow(siblings) == 0L) {
    return(out)
  }
  active <- vapply(
    seq_len(nrow(siblings)),
    function(i) {
      p_cands <- cand$area_code[cand$iso3c == siblings$pred_iso3[[i]]]
      length(unique(p_cands)) > 1L && siblings$pred_area[[i]] %in% p_cands
    },
    logical(1)
  )
  siblings <- siblings[active, , drop = FALSE]
  if (nrow(siblings) == 0L) {
    return(out)
  }
  idx <- match(out$iso3c, siblings$succ_iso3)
  hit <- !is.na(idx) & out$year <= siblings$pred_last[idx]
  if (any(hit)) {
    out$area_code[hit] <- as.integer(siblings$pred_area[idx[hit]])
  }
  out
}

# The last year the upstream FAOSTAT area map reports each area, one row per
# area. Read off the shipped crosswalk rather than the unfolded one: it is a
# property of the area's reporting window, not of the fold applied to it.
.area_last_reporting_year <- function() {
  whep::polity_area_crosswalk |>
    dplyr::filter(!is.na(.data$area_code), !is.na(.data$map_year_end)) |>
    dplyr::summarise(
      last_year = max(.data$map_year_end),
      .by = "area_code"
    ) |>
    dplyr::mutate(area_code = as.integer(.data$area_code))
}

# Resolve a character vector of ISO3 codes to numeric area codes, preserving
# length and order. Unknown codes come back NA; the caller decides whether that
# is fatal, since some callers legitimately carry non-country aggregates.
.iso3c_to_area_code <- function(iso3c) {
  lookup <- .iso3c_area_code_lookup()
  lookup$area_code[match(as.character(iso3c), lookup$iso3c)]
}

# Year-aware vector wrapper around `.iso3_year_area_bridge()`. Preserves length
# and order, returning NA for unknown ISO3 codes or missing years.
.iso3c_year_to_area_code <- function(
  iso3c,
  year,
  crosswalk = NULL,
  collapse_pre_split = FALSE
) {
  n <- length(iso3c)
  if (n == 0L) {
    return(integer(0))
  }
  yr_int <- as.integer(year)
  bridge <- .iso3_year_area_bridge(
    years = yr_int,
    crosswalk = crosswalk,
    code_col = "polity_area_code",
    include_unmapped = TRUE,
    collapse_pre_split = collapse_pre_split
  )
  if (nrow(bridge) == 0L) {
    return(rep(NA_integer_, n))
  }
  br_dt <- data.table::data.table(
    iso3c = bridge$iso3c,
    year = bridge$year,
    area_code = bridge$area_code
  )
  in_dt <- data.table::data.table(
    iso3c = as.character(iso3c),
    year = yr_int
  )
  br_dt[in_dt, on = c("iso3c", "year")][["area_code"]]
}

# Canonical region-attribute lookup (whep#1674) -------------------------------

.region_attribute_cols <- function() {
  c(
    "iso3c",
    "continent",
    "region",
    "region_krausmann",
    "region_hanpp",
    "region_un_sub",
    "adb_region",
    "eu27",
    "food_loss_region",
    "gleam_region",
    "emep_core"
  )
}

.validate_region_cols <- function(cols) {
  valid <- .region_attribute_cols()
  if (is.null(cols)) {
    return(valid)
  }
  if (length(cols) == 0L) {
    cli::cli_abort("{.arg cols} must name at least one region attribute.")
  }
  unique(rlang::arg_match(cols, valid, multiple = TRUE))
}

# Region-attribute lookup keyed on integer `area_code`, backed directly by
# `whep::polity_regions` via `.current_area_lookup()`.
#
# FAOSTAT area 351 (China aggregate: Mainland + Hong Kong + Macao + Taiwan) has
# no single polygon in `polities` (`mapping_status == "unmapped"` in the
# crosswalk), so it inherits its regional groupings from China
# (`CHN-1950-2025`) while keeping `iso3c = NA` and `region_un_sub = NA` as a
# multi-territory aggregate.
.area_region_attributes <- function(cols = NULL) {
  cols <- .validate_region_cols(cols)
  pr <- whep::polity_regions
  latest <- .current_area_lookup(include_unmapped = FALSE)
  idx <- match(latest$polity_code, pr$polity_code)
  chn_idx <- match("CHN-1950-2025", pr$polity_code)

  area_codes <- c(as.integer(latest$area_code), 351L)
  attr_list <- purrr::map(
    rlang::set_names(cols),
    function(col) {
      if (identical(col, "iso3c")) {
        c(
          dplyr::coalesce(as.character(latest$area_iso3c), pr$iso3c[idx]),
          NA_character_
        )
      } else if (identical(col, "region_un_sub")) {
        c(pr[[col]][idx], NA_character_)
      } else {
        c(pr[[col]][idx], pr[[col]][chn_idx])
      }
    }
  )
  tibble::as_tibble(c(list(area_code = area_codes), attr_list))
}

# Region-attribute lookup keyed on `polity_code` (or `reporting_polity_code`),
# backed directly by `whep::polity_regions`.
.polity_region_attributes <- function(
  cols = NULL,
  key = c("reporting_polity_code", "polity_code")
) {
  key <- rlang::arg_match(key)
  cols <- .validate_region_cols(cols)
  out <- whep::polity_regions[, c("polity_code", cols), drop = FALSE]
  names(out)[[1L]] <- key
  out
}
