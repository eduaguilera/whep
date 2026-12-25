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
  year_col <- if (!is.null(year_column) && year_column %in% names(table)) {
    year_column
  } else {
    NULL
  }
  out <- .add_polity_columns_dt(
    table,
    code_col = code_column,
    year_col = year_col,
    include_unmapped = TRUE,
    backcast_anchor = backcast_anchor,
    backcast_polity = backcast_polity,
    polity_code_col = polity_code_column
  )

  .polity_carry_attrs(
    tibble::new_tibble(as.list(out), nrow = nrow(out)),
    table
  )
}

.polity_resolve_cache <- new.env(parent = emptyenv())

.polity_carry_attrs <- function(out, src, ...) {
  src_attrs <- attributes(src)
  if (!is.null(src_attrs)) {
    nms <- names(src_attrs)
    if (
      length(nms) > 3L ||
        !all(nms %in% c("names", "row.names", "class"))
    ) {
      skip <- c(
        "names",
        "row.names",
        "class",
        ".internal.selfref",
        "sorted",
        "index",
        "groups"
      )
      for (nm in nms[!nms %in% skip]) {
        attr(out, nm) <- src_attrs[[nm]]
      }
    }
  }
  whep_carry_access(out, src, ...)
}

.polity_copy_cols <- function(table) {
  if (data.table::is.data.table(table)) {
    as.list(data.table::copy(table))
  } else {
    as.list(table)
  }
}

.polity_cw_fingerprint <- function(cw) {
  check_cols <- c(
    "area_code",
    "area_name",
    "area_iso3c",
    "polity_area_code",
    "polity_code",
    "polity_name",
    "polity_start_year",
    "polity_end_year",
    "mapping_status",
    "has_geometry",
    "polity_type",
    "map_year_start",
    "map_year_end",
    "applies_from_year"
  )
  present <- intersect(check_cols, names(cw))
  list(
    nrow = nrow(cw),
    cols = present,
    vals = as.list(cw)[present]
  )
}

.polity_periods_fingerprint <- function(periods = polities) {
  list(
    polity_code = periods$polity_code,
    successor = periods$successor,
    predecessor = periods$predecessor,
    start_year = periods$start_year,
    end_year = periods$end_year
  )
}

.polity_year_lookup_cache <- function(include_unmapped, base_cols) {
  cw <- .polity_crosswalk(include_unmapped = include_unmapped)
  key <- if (include_unmapped) "year_inc" else "year_exc"
  cw_fp <- .polity_cw_fingerprint(cw)
  pol_fp <- .polity_periods_fingerprint(polities)
  open_body <- body(.open_polity_codes)
  open_env <- environment(.open_polity_codes)

  cached <- .polity_resolve_cache[[key]]
  if (
    !is.null(cached) &&
      identical(cached$cw_fp, cw_fp) &&
      identical(cached$pol_fp, pol_fp) &&
      identical(cached$open_body, open_body) &&
      identical(cached$open_env, open_env)
  ) {
    return(cached)
  }

  lookup <- cw[!is.na(area_code)]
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
  open_codes <- .open_polity_codes()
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
          polity_code %in% open_codes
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

  entry <- list(
    cw_fp = cw_fp,
    pol_fp = pol_fp,
    open_body = open_body,
    open_env = open_env,
    lookup = lookup,
    resolved = new.env(parent = emptyenv())
  )
  .polity_resolve_cache[[key]] <- entry
  entry
}

.polity_current_lookup_cache <- function(include_unmapped, base_cols) {
  cw <- .polity_crosswalk(include_unmapped = include_unmapped)
  key <- if (include_unmapped) "curr_inc" else "curr_exc"
  cw_fp <- .polity_cw_fingerprint(cw)
  cached <- .polity_resolve_cache[[key]]
  if (!is.null(cached) && identical(cached$cw_fp, cw_fp)) {
    return(cached)
  }
  out <- cw[!is.na(area_code)]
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
  out <- out[, c("area_code", base_cols), with = FALSE]
  entry <- list(
    cw_fp = cw_fp,
    lookup = out,
    area_keys = as.integer(out$area_code),
    vals = as.list(out)[base_cols]
  )
  .polity_resolve_cache[[key]] <- entry
  entry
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
  if (n == 0L || !is.numeric(area_code)) {
    return(NULL)
  }
  has_na_a <- anyNA(area_code)
  if (is.integer(area_code)) {
    if (!has_na_a || !all(is.na(area_code))) {
      rng_a <- range(area_code, na.rm = TRUE)
      if (rng_a[1L] < 0L || rng_a[2L] >= 100000L) {
        return(NULL)
      }
    }
    a_int <- area_code
  } else {
    if (!has_na_a || !all(is.na(area_code))) {
      ok_a <- if (has_na_a) area_code[!is.na(area_code)] else area_code
      if (
        any(!is.finite(ok_a) | ok_a < 0 | ok_a >= 100000 | ok_a != trunc(ok_a))
      ) {
        return(NULL)
      }
    }
    a_int <- as.integer(area_code)
  }
  if (is.null(year)) {
    if (has_na_a) {
      a_int[is.na(area_code)] <- -1L
    }
    return(a_int)
  }
  if (!is.numeric(year)) {
    return(NULL)
  }
  has_na_y <- anyNA(year)
  if (is.integer(year)) {
    if (!has_na_y || !all(is.na(year))) {
      rng_y <- range(year, na.rm = TRUE)
      if (rng_y[1L] < 0L || rng_y[2L] >= 10000L) {
        return(NULL)
      }
    }
    y_int <- year
  } else {
    if (!has_na_y || !all(is.na(year))) {
      ok_y <- if (has_na_y) year[!is.na(year)] else year
      if (
        any(!is.finite(ok_y) | ok_y < 0 | ok_y >= 10000 | ok_y != trunc(ok_y))
      ) {
        return(NULL)
      }
    }
    y_int <- as.integer(year)
  }
  res <- a_int * 10000L + y_int
  if (has_na_y) {
    na_y <- is.na(year)
    only_y_na <- if (has_na_a) !is.na(area_code) & na_y else na_y
    if (any(only_y_na)) {
      res[only_y_na] <- -(a_int[only_y_na] + 2L)
    }
  }
  if (has_na_a) {
    res[is.na(area_code)] <- -1L
  }
  res
}

.add_polity_columns_dt <- function(
  data,
  code_col = "area_code",
  year_col = "year",
  prefix = "",
  include_unmapped = FALSE,
  backcast_anchor = 1961L,
  backcast_polity = "anchor",
  keep_cols = NULL,
  copy_input = TRUE,
  polity_code_col = NULL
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
  out_base <- if (is.null(keep_cols)) base_cols else keep_cols
  mapped_cols <- paste0(prefix, out_base)
  if (!is.null(polity_code_col)) {
    mapped_cols[out_base == "polity_code"] <- polity_code_col
  }
  out <- if (copy_input) {
    data.table::setDT(.polity_copy_cols(data))
  } else {
    data
  }
  old_cols <- intersect(mapped_cols, names(out))
  if (length(old_cols) > 0L) {
    out[, (old_cols) := NULL]
  }

  has_year <- !is.null(year_col) && year_col %in% names(out)
  key_cols <- if (has_year) c(code_col, year_col) else code_col

  if (nrow(out) == 0L) {
    empty_lkp <- if (has_year) {
      .polity_year_lookup_cache(include_unmapped, base_cols)$lookup
    } else {
      .polity_current_lookup_cache(include_unmapped, base_cols)$lookup
    }
    for (k in seq_along(out_base)) {
      data.table::set(
        out,
        j = mapped_cols[[k]],
        value = empty_lkp[[out_base[[k]]]][0L]
      )
    }
    return(out)
  }

  out_packed <- .pack_area_year(
    out[[code_col]],
    if (has_year) out[[year_col]] else NULL
  )
  fast_packed <- !is.null(out_packed)

  if (fast_packed && !has_year) {
    curr <- .polity_current_lookup_cache(include_unmapped, base_cols)
    idx <- match(as.integer(out[[code_col]]), curr$area_keys)
    for (k in seq_along(out_base)) {
      data.table::set(
        out,
        j = mapped_cols[[k]],
        value = curr$vals[[out_base[[k]]]][idx]
      )
    }
    return(out)
  }

  lkp_entry <- NULL
  can_cache <- FALSE
  slot_key <- NULL
  slot <- NULL
  cache_idx <- NULL
  miss_rows <- NULL
  miss_packed <- NULL

  if (fast_packed && has_year) {
    lkp_entry <- .polity_year_lookup_cache(include_unmapped, base_cols)
    stand_in <- getOption("whep.polity_stand_in", "forward")
    can_cache <- rlang::is_string(stand_in) &&
      stand_in %in% c("forward", "nearest") &&
      length(backcast_anchor) == 1L &&
      !is.na(backcast_anchor)
    if (can_cache) {
      slot_key <- paste(
        format(backcast_anchor),
        backcast_polity,
        stand_in,
        sep = "|"
      )
      slot <- lkp_entry$resolved[[slot_key]]
      if (!is.null(slot)) {
        cache_idx <- match(out_packed, slot$keys)
        if (!anyNA(cache_idx)) {
          for (k in seq_along(out_base)) {
            data.table::set(
              out,
              j = mapped_cols[[k]],
              value = slot$vals[[out_base[[k]]]][cache_idx]
            )
          }
          return(out)
        }
        miss_rows <- which(is.na(cache_idx))
        miss_packed <- out_packed[miss_rows]
      }
    }
  }

  if (!is.null(miss_rows)) {
    keep_u <- !duplicated(miss_packed)
    u_packed <- miss_packed[keep_u]
    sel_rows <- miss_rows[keep_u]
    dt <- data.table::setDT(stats::setNames(
      lapply(key_cols, \(col) out[[col]][sel_rows]),
      key_cols
    ))
  } else if (fast_packed) {
    keep_u <- !duplicated(out_packed)
    u_packed <- out_packed[keep_u]
    dt <- data.table::setDT(stats::setNames(
      lapply(key_cols, \(col) out[[col]][keep_u]),
      key_cols
    ))
  } else {
    dt <- unique(out[, key_cols, with = FALSE])
  }
  rowid_col <- "..whep_polity_rowid"
  dt[, (rowid_col) := .I]

  if (has_year) {
    lookup <- if (!is.null(lkp_entry)) {
      lkp_entry$lookup
    } else {
      .polity_year_lookup_cache(include_unmapped, base_cols)$lookup
    }
    # WHEP's pre-1962 series are NOT reported under their data-year borders:
    # they are back-cast from the first reported FAOSTAT year (~1961) onto that
    # year's territory. Floor the polity-lookup year at the anchor so
    # pre-anchor data maps to the entity active in 1961; `backcast_polity =
    # "present_day"` relabels pre-anchor rows with that territory below.
    yr_num <- as.numeric(dt[[year_col]])
    anc_num <- as.numeric(backcast_anchor)
    if (is.na(anc_num)) {
      yr_num[] <- NA_real_
    } else if (anc_num > -Inf) {
      below <- !is.na(yr_num) & yr_num < anc_num
      if (any(below)) {
        yr_num[below] <- anc_num
      }
    }
    join_data <- data.table::setDT(list(
      ..whep_polity_rowid = dt[[rowid_col]],
      area_code = dt[[code_col]],
      year = yr_num
    ))
    matches <- lookup[
      join_data,
      on = .(
        area_code,
        join_start_year <= year,
        join_end_year > year
      ),
      allow.cartesian = TRUE
    ]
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
      fallback_matches <- fallback_matches[
        !is.na(polity_code) & get("lookup_polity_type") != "aggregate"
      ]
      if (nrow(fallback_matches) > 0L) {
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
        fallback_map[, mapping_status := "out_of_span"]
        fb_pos <- match(fallback_map[[rowid_col]], map[[rowid_col]])
        for (col in base_cols) {
          data.table::set(
            map,
            i = fb_pos,
            j = col,
            value = fallback_map[[col]]
          )
        }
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
      data.table::setDT(list(
        ..whep_polity_rowid = dt[[rowid_col]],
        data_year = as.numeric(dt[[year_col]])
      )),
      rowid_col
    )
  } else {
    lookup <- .polity_current_lookup_cache(include_unmapped, base_cols)$lookup
    join_data <- dt[,
      .(
        ..whep_polity_rowid = get(rowid_col),
        area_code = get(code_col)
      )
    ]
    map <- lookup[join_data, on = "area_code"]
    map <- map[, c("..whep_polity_rowid", base_cols), with = FALSE]
  }

  if (fast_packed) {
    m_ord <- match(seq_len(nrow(dt)), map[[rowid_col]])
    if (can_cache && !is.null(lkp_entry)) {
      new_vals <- stats::setNames(
        lapply(base_cols, \(col) map[[col]][m_ord]),
        base_cols
      )
      if (!is.null(slot)) {
        if (length(slot$keys) + length(u_packed) <= 200000L) {
          n_old <- length(slot$keys)
          slot$keys <- c(slot$keys, u_packed)
          for (col in base_cols) {
            slot$vals[[col]] <- c(slot$vals[[col]], new_vals[[col]])
          }
          lkp_entry$resolved[[slot_key]] <- slot
          cache_idx[miss_rows] <- n_old + match(miss_packed, u_packed)
          for (k in seq_along(out_base)) {
            data.table::set(
              out,
              j = mapped_cols[[k]],
              value = slot$vals[[out_base[[k]]]][cache_idx]
            )
          }
          return(out)
        }
        m_hit <- match(miss_packed, u_packed)
        for (k in seq_along(out_base)) {
          col <- out_base[[k]]
          v <- slot$vals[[col]][cache_idx]
          v[miss_rows] <- new_vals[[col]][m_hit]
          data.table::set(out, j = mapped_cols[[k]], value = v)
        }
        return(out)
      }
      if (length(u_packed) <= 200000L) {
        lkp_entry$resolved[[slot_key]] <- list(keys = u_packed, vals = new_vals)
      }
      idx <- match(out_packed, u_packed)
      for (k in seq_along(out_base)) {
        data.table::set(
          out,
          j = mapped_cols[[k]],
          value = new_vals[[out_base[[k]]]][idx]
        )
      }
      return(out)
    }
    idx <- match(out_packed, u_packed)
    for (k in seq_along(out_base)) {
      data.table::set(
        out,
        j = mapped_cols[[k]],
        value = map[[out_base[[k]]]][m_ord][idx]
      )
    }
    return(out)
  }

  map <- map[, c(rowid_col, out_base), with = FALSE]
  data.table::setnames(map, out_base, mapped_cols)
  u_out <- merge(dt, map, by = rowid_col, all.x = TRUE, sort = FALSE)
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

.add_reporting_polity_columns <- function(
  table,
  code_column = "area_code",
  mapping_status = NULL
) {
  if (
    !rlang::has_name(table, code_column) &&
      rlang::has_name(table, "polity_code")
  ) {
    return(.attach_polity_code_metadata(
      table,
      role = "reporting",
      mapping_status = mapping_status
    ))
  }
  mode <- .polity_status_mode(mapping_status)
  dt <- data.table::setDT(.polity_copy_cols(table))
  out <- .resolve_role_polity_cols(dt, code_column, "reporting", mode)
  .polity_carry_attrs(out, table)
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
  need_cols <- c(
    "polity_area_code",
    "polity_code",
    "polity_name",
    "has_geometry",
    if (!identical(mode, "none")) "mapping_status"
  )
  out <- .add_polity_columns_dt(
    dt,
    code_col = code_column,
    year_col = year_col,
    prefix = prefix,
    include_unmapped = TRUE,
    backcast_polity = .backcast_polity_mode(),
    keep_cols = need_cols,
    copy_input = FALSE
  )
  raw_geom <- paste0(prefix, "has_geometry")
  if (raw_geom %in% names(out)) {
    data.table::setnames(out, raw_geom, paste0(prefix, "polity_has_geometry"))
  }
  if (is_reporting) {
    data.table::setnames(out, "reporting_polity_area_code", "polity_area_code")
  }
  kept <- .keep_polity_status_col(out, prefix, mode)
  status_col <- paste0(prefix, "mapping_status")
  if (status_col %in% names(out) && !status_col %in% kept) {
    out[, (status_col) := NULL]
  }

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
  tibble::new_tibble(as.list(out), nrow = nrow(out))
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
  tibble::new_tibble(as.list(out), nrow = nrow(out))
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
      polity_col = "partner_polity_code",
      mapping_status = mapping_status
    ))
  }
  mode <- .polity_status_mode(mapping_status)
  dt <- data.table::setDT(.polity_copy_cols(table))
  out <- .resolve_role_polity_cols(dt, code_column, "partner", mode)
  .polity_carry_attrs(out, table)
}

# Attach reporting/partner polity metadata onto a native `polity_code`-keyed
# table without requiring or synthesising `area_code`.
.attach_polity_code_metadata <- function(
  table,
  role = c("reporting", "partner"),
  polity_col = NULL,
  mapping_status = NULL
) {
  role <- rlang::arg_match(role)
  mode <- .polity_status_mode(mapping_status)
  polity_col <- polity_col %||%
    if (identical(role, "reporting")) "polity_code" else "partner_polity_code"
  prefix <- paste0(role, "_")
  cols <- .polity_copy_cols(table)
  n_out <- nrow(table)
  code_out <- paste0(prefix, "polity_code")
  status_cols <- .polity_status_cols(prefix)
  if (
    identical(mode, "none") &&
      is.null(mapping_status) &&
      !code_out %in% names(cols)
  ) {
    status_cols <- setdiff(status_cols, paste0(prefix, "polity_out_of_span"))
  }
  drop_status <- intersect(status_cols, names(cols))
  if (length(drop_status) > 0L) {
    cols[drop_status] <- NULL
  }
  raw_codes <- cols[[polity_col]]
  codes <- if (is.character(raw_codes)) raw_codes else as.character(raw_codes)

  pr <- whep::polity_regions
  pr_codes <- if (is.character(pr$polity_code)) {
    pr$polity_code
  } else {
    as.character(pr$polity_code)
  }
  pr_idx <- data.table::chmatch(codes, pr_codes)
  pol <- whep::polities
  pol_codes <- if (is.character(pol$polity_code)) {
    pol$polity_code
  } else {
    as.character(pol$polity_code)
  }
  pol_idx <- data.table::chmatch(codes, pol_codes)

  name_out <- paste0(prefix, "polity_name")
  geom_out <- paste0(prefix, "polity_has_geometry")
  if (!code_out %in% names(cols)) {
    cols[[code_out]] <- codes
  }
  if (!name_out %in% names(cols)) {
    cols[[name_out]] <- as.character(pr$polity_name[pr_idx])
  }
  if (!geom_out %in% names(cols)) {
    cols[[geom_out]] <- as.logical(pol$has_geometry[pol_idx])
  }

  kept_status <- character(0)
  if (!identical(mode, "none")) {
    known <- !is.na(pol_idx)
    out_of_span <- rep.int(FALSE, n_out)
    if ("year" %in% names(cols) && n_out > 0L) {
      yrs <- as.numeric(cols[["year"]])
      sy <- pol$start_year[pol_idx]
      ey <- pol$end_year[pol_idx]
      out_of_span <- known &
        !is.na(yrs) &
        ((!is.na(sy) & yrs < sy) | (!is.na(ey) & yrs > ey))
    }
    if (identical(mode, "flag")) {
      kept_status <- paste0(prefix, "polity_out_of_span")
      cols[[kept_status]] <- out_of_span
    } else {
      kept_status <- paste0(prefix, "mapping_status")
      status_v <- rep.int("matched", n_out)
      if (any(out_of_span)) {
        status_v[out_of_span] <- "out_of_span"
      }
      if (any(!known)) {
        status_v[!known] <- "unmapped"
      }
      cols[[kept_status]] <- status_v
    }
  }

  leading <- intersect(
    c("year", polity_col, code_out, name_out, geom_out, kept_status),
    names(cols)
  )
  col_order <- c(leading, setdiff(names(cols), leading))
  out <- tibble::new_tibble(cols[col_order], nrow = n_out)
  .polity_carry_attrs(out, table)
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

.add_role_polity_from_labels <- function(
  table,
  labels,
  role,
  code_column = paste0(role, "_area")
) {
  if (!code_column %in% names(table)) {
    cli::cli_abort(
      "Column {.field {code_column}} is required for polity mapping."
    )
  }

  role_cols <- paste0(
    role,
    c("_polity_code", "_polity_name", "_polity_has_geometry")
  )
  lookup <- .label_reporting_polity_lookup(labels)
  cols <- .polity_copy_cols(table)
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
  .polity_carry_attrs(
    tibble::new_tibble(new_cols, nrow = nrow(table)),
    table,
    labels
  )
}

.resolve_polity_code_only <- function(area_vec, year_vec) {
  key_dt <- data.table::setDT(list(
    ..whep_area = area_vec,
    ..whep_year = year_vec
  ))
  res <- .add_polity_columns_dt(
    key_dt,
    code_col = "..whep_area",
    year_col = "..whep_year",
    include_unmapped = TRUE,
    backcast_anchor = 1961L,
    backcast_polity = .backcast_polity_mode(),
    keep_cols = "polity_code",
    copy_input = FALSE
  )
  res[["polity_code"]]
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
    cols <- .polity_copy_cols(df)
    cols[[polity_col]] <- cols[["reporting_polity_code"]]
    out <- .polity_carry_attrs(tibble::new_tibble(cols, nrow = nrow(df)), df)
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
    cols <- .polity_copy_cols(df)
    if (nrow(df) == 0L) {
      cols[[polity_col]] <- character(0L)
      return(.polity_carry_attrs(tibble::new_tibble(cols, nrow = 0L), df))
    }
    cols[[polity_col]] <- .resolve_polity_code_only(
      cols[[area_col]],
      cols[[year_col]]
    )
    return(.polity_carry_attrs(tibble::new_tibble(cols, nrow = nrow(df)), df))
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
  cols <- .polity_copy_cols(df)
  p_vec <- cols[[polity_col]]
  if (
    try_reporting &&
      polity_col != "reporting_polity_code" &&
      "reporting_polity_code" %in% names(cols)
  ) {
    rep_vals <- cols[["reporting_polity_code"]]
    if (is.character(rep_vals)) {
      .validate_polity_key_vec(rep_vals, "reporting_polity_code")
      p_vec[miss] <- rep_vals[miss]
      cols[[polity_col]] <- p_vec
      miss <- is.na(p_vec)
      if (!any(miss)) {
        return(.polity_carry_attrs(
          tibble::new_tibble(cols, nrow = nrow(df)),
          df
        ))
      }
    }
  }
  has_area_year <- !is.null(area_col) &&
    !is.null(year_col) &&
    area_col %in% names(cols) &&
    year_col %in% names(cols)
  if (!has_area_year) {
    return(.polity_carry_attrs(tibble::new_tibble(cols, nrow = nrow(df)), df))
  }
  p_vec[miss] <- .resolve_polity_code_only(
    cols[[area_col]][miss],
    cols[[year_col]][miss]
  )
  cols[[polity_col]] <- p_vec
  .polity_carry_attrs(tibble::new_tibble(cols, nrow = nrow(df)), df)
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
  u <- unique(x)
  u <- u[!is.na(u)]
  if (length(u) > 0L && any(!nzchar(trimws(u)))) {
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
