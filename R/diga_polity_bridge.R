# Territory-to-polity resolver bridging dig-a historical crop exports onto
# WHEP's `resolve_polity_label()` registry.
#
# Pure mechanical lookup wrapper: infers publication source namespaces (e.g.
# `iia-*` -> `"iia"`, `fao-crops-1949*` -> `"fao1952"`), distinguishes known
# non-polity aggregates and yearbook totals from unresolved territories, and
# resolves multi-year ranges strictly when every year in `year_start:year_end`
# agrees on a single live polity (`back_cast = FALSE`). Never drops input rows.

#' Resolve dig-a territory labels to WHEP polity codes
#'
#' @description
#' Connects tidy tibbles returned by [read_diga_crop_export()] or
#' [read_diga_exports_dir()] (as well as raw `dig-a` CSV exports or generic
#' territory tables) to [resolve_polity_label()], populating `polity_code` and
#' `polity_resolution_status` while preserving every input row.
#'
#' Resolution is strictly deterministic and observation-only
#' (`back_cast = FALSE`): no fuzzy string matching, no guessing across
#' territorial boundary transitions, and no silent row dropping. Rows that do
#' not resolve to a single live polity keep `polity_code = NA_character_`.
#'
#' @details
#' For each row slated for resolution (all rows when `overwrite = TRUE` or when
#' `polity_code` is absent; only rows with missing/blank `polity_code` when
#' `overwrite = FALSE`), `resolve_diga_polities()` applies four steps:
#'
#' 1. **Footnote cleanup**: leading and trailing yearbook footnote markers
#'    (e.g. `"1)"`, `"a)"`) are stripped via the same helper used by
#'    [read_diga_crop_export()], keeping parenthesised territorial qualifiers
#'    such as `"Taiwan (Formosa)"` or `"China (22 provinces)"` intact.
#' 2. **Non-polity aggregate detection**: continent headings, world/hemisphere
#'    totals, and regional aggregates from [polity_aggregate_drop_list()] plus
#'    historical yearbook total headings (such as `"Totals"`, `"General
#'    totals"`, `"NORTH. HEMIS. -- Totals"`, `"WORLD TOTAL (excl. U.S.S.R.)"`,
#'    `"N. & CENT. AMERICA"`, and `"AFRICA (concluded)"`) are classified as
#'    `polity_resolution_status == "non_polity_aggregate"` with
#'    `polity_code = NA_character_` without entering country resolution.
#' 3. **Source namespace inference**: when `source = NULL`, per-row publication
#'    identifiers are read from the first present column among `source_slug`,
#'    `source_book`, and `source` (or the `<slug>/...` prefix of `ref` /
#'    `_ref`). Known [polity_label_aliases] namespaces pass through verbatim;
#'    `iia-*` slugs map to `"iia"`, `fao-crops-1949*` / `fao-1952*` slugs map
#'    to `"fao1952"`, and unrecognised or missing slugs fall back to unscoped
#'    resolution (`NULL`).
#' 4. **Year- and range-aware resolution**:
#'    - Rows with a scalar integer `year` resolve at that year via
#'      [resolve_polity_label()] with `back_cast = FALSE`.
#'    - Rows whose scalar `year` is `NA` but carry a complete `year_start` to
#'      `year_end` span (such as split agricultural seasons `"1933-34"` or
#'      pre-war averages `"1934-38"`) are evaluated at every year in
#'      `year_start:year_end`. A `polity_code` is assigned **only** when every
#'      year in the span resolves to the exact same non-`NA` live polity; ranges
#'      spanning a territorial change or partial alias coverage remain
#'      `NA_character_` (`"unmapped"`).
#'    - Rows with neither a scalar year nor a complete range (or when
#'      `year_col = NULL`) use yearless [resolve_polity_label()], which resolves
#'      only unambiguous single-period polities and year-unbounded aliases.
#'
#' Every row receives one of four `polity_resolution_status` values:
#'
#' - `"preserved"`: `overwrite = FALSE` and an existing non-`NA` `polity_code`
#'   was kept unchanged.
#' - `"resolved"`: resolved to a single live WHEP `polity_code`.
#' - `"non_polity_aggregate"`: recognised continent, world/hemisphere total, or
#'   macro-regional heading (`polity_code` is `NA_character_`).
#' - `"unmapped"`: blank/missing label, unrecognised territory or sub-row, or
#'   multi-year range crossing a boundary transition (`polity_code` is
#'   `NA_character_`).
#'
#' When starting from [read_diga_crop_export()] or [read_diga_exports_dir()] on
#' tables containing `split_year` or `multi_year` periods (where scalar `year`
#' is `NA_integer_`), pass `resolve_polity = FALSE` upstream or set
#' `overwrite = TRUE` so range-aware and source-scoped resolution applies to
#' every row rather than preserving yearless upstream matches.
#'
#' @param data A data frame or tibble containing territory labels (typically
#'   output from [read_diga_crop_export()] or [read_diga_exports_dir()], or a
#'   raw `dig-a` CSV table).
#' @param source Optional character vector (length `1` or `nrow(data)`) giving
#'   the [polity_label_aliases] source namespace(s) forwarded verbatim to
#'   [resolve_polity_label()] (e.g. `"iia"`, `"fao1952"`). When `NULL`
#'   (default), inferred per row from `source_slug`, `source_book`, `source`,
#'   or the `ref`/`_ref` prefix, falling back to unscoped resolution.
#' @param territory_col Optional character scalar naming the territory label
#'   column in `data`. When `NULL` (default), resolves unambiguously among
#'   `"territory"`, `"country"`, `"area"`, `"line_en"`, and `"label"`, aborting
#'   if none or more than one is present.
#' @param year_col Optional character scalar naming the year or period column
#'   in `data`, defaulting to `"year"`. Accepts integer/whole-number years or
#'   character period strings parsed via the `dig-a` period parser (e.g.
#'   `"1938"`, `"1933-34"`, `"1934-38"`). When left at the default `"year"` and
#'   `"year"` is absent from `data`, uses `year_start`/`year_end` or `period`
#'   when present, or yearless resolution otherwise; an explicitly supplied
#'   missing column aborts. Set `year_col = NULL` to force yearless
#'   resolution.
#' @param overwrite Logical scalar. If `FALSE` (default), existing non-`NA`
#'   values in `data$polity_code` are preserved (`"preserved"`) and only `NA`
#'   (or blank) rows are resolved. If `TRUE`, every row is re-resolved.
#'
#' @return A tibble with the same number of rows as `data`, carrying
#'   `polity_code` (`character`) and `polity_resolution_status` (`character`).
#'   When `polity_code` is absent from `data`, `polity_code` and
#'   `polity_resolution_status` are prepended as the first two columns; when
#'   `polity_code` already exists, it is updated in place with
#'   `polity_resolution_status` positioned immediately after it.
#'
#' @seealso [read_diga_crop_export()], [read_diga_exports_dir()],
#'   [map_diga_crops_to_items()], [resolve_polity_label()],
#'   [polity_aggregate_drop_list()], [whep_polity_columns].
#' @export
#'
#' @examples
#' obs <- tibble::tribble(
#'   ~territory,                     ~year, ~year_start, ~year_end, ~source_slug,
#'   "Albania",                      1938L, 1938L,       1938L,     "iia-1938-39",
#'   "Germany 1)",                   NA,    1928L,       1932L,     "iia-1938-39",
#'   "Germany",                      NA,    1934L,       1938L,     "fao-crops-1949",
#'   "U. of S. Africa",              1948L, 1948L,       1948L,     "fao-crops-1949",
#'   "WORLD TOTAL (excl. U.S.S.R.)", 1948L, 1948L,       1948L,     "fao-crops-1949"
#' )
#' resolve_diga_polities(obs)
resolve_diga_polities <- function(
  data,
  source = NULL,
  territory_col = NULL,
  year_col = "year",
  overwrite = FALSE
) {
  .dpb_validate_data(data)
  .dpb_validate_flag(overwrite, "overwrite")
  t_col <- .dpb_resolve_territory_col(data, territory_col)
  yr <- .dpb_resolve_years(
    data = data,
    year_col = year_col,
    year_explicit = !missing(year_col)
  )
  src_vec <- .dpb_resolve_source(data, source)
  existing <- .dpb_extract_existing(data)

  n <- nrow(data)
  if (n == 0L) {
    return(.dpb_assemble_output(data, character(0L), character(0L)))
  }

  pol_out <- rep(NA_character_, n)
  status_out <- rep("unmapped", n)

  preserved <- !isTRUE(overwrite) & !is.na(existing)
  if (any(preserved)) {
    pol_out[preserved] <- existing[preserved]
    status_out[preserved] <- "preserved"
  }

  todo <- which(!preserved)
  if (length(todo) > 0L) {
    lbl_todo <- .diga_clean_territory(data[[t_col]][todo])
    is_agg <- .dpb_is_non_polity_agg(lbl_todo)
    if (any(is_agg)) {
      status_out[todo[is_agg]] <- "non_polity_aggregate"
    }

    cand_pos <- which(!is_agg & !is.na(lbl_todo) & nzchar(lbl_todo))
    if (length(cand_pos) > 0L) {
      cand_idx <- todo[cand_pos]
      resolved <- .dpb_resolve_candidates(
        lbl = lbl_todo[cand_pos],
        src = src_vec[cand_idx],
        year = yr$year[cand_idx],
        y_start = yr$year_start[cand_idx],
        y_end = yr$year_end[cand_idx]
      )
      hit <- !is.na(resolved)
      if (any(hit)) {
        pol_out[cand_idx[hit]] <- resolved[hit]
        status_out[cand_idx[hit]] <- "resolved"
      }
    }
  }

  .dpb_assemble_output(data, pol_out, status_out)
}

# -- Private validation helpers ------------------------------------------------

.dpb_validate_data <- function(data) {
  if (!is.data.frame(data)) {
    cli::cli_abort(
      "{.arg data} must be a data frame or tibble.",
      class = "whep_diga_polity_invalid_data"
    )
  }
  invisible(data)
}

.dpb_validate_flag <- function(x, arg) {
  if (!is.logical(x) || length(x) != 1L || is.na(x)) {
    cli::cli_abort(
      "{.arg {arg}} must be {.val TRUE} or {.val FALSE}.",
      class = "whep_diga_polity_invalid_arg"
    )
  }
  invisible(x)
}

.dpb_resolve_territory_col <- function(data, territory_col) {
  candidates <- c("territory", "country", "area", "line_en", "label")
  if (is.null(territory_col)) {
    present <- candidates[rlang::has_name(data, candidates)]
    if (length(present) > 1L) {
      cli::cli_abort(
        c(
          paste(
            "{.arg data} contains multiple candidate territory columns:",
            "{.field {present}}."
          ),
          i = "Specify {.arg territory_col} explicitly to disambiguate."
        ),
        class = "whep_diga_polity_ambiguous_col"
      )
    }
    if (length(present) == 0L) {
      cli::cli_abort(
        c(
          paste(
            "{.arg data} must contain one of {.field {candidates}} when",
            "{.arg territory_col} is {.val NULL}."
          ),
          i = "Pass {.arg territory_col} explicitly for custom column names.",
          x = "Available columns: {.field {names(data)}}."
        ),
        class = "whep_diga_polity_missing_col"
      )
    }
    col <- present[[1L]]
  } else {
    if (
      !is.character(territory_col) ||
        length(territory_col) != 1L ||
        is.na(territory_col) ||
        !nzchar(territory_col)
    ) {
      cli::cli_abort(
        paste(
          "{.arg territory_col} must be a non-empty character scalar or",
          "{.val NULL}."
        ),
        class = "whep_diga_polity_invalid_arg"
      )
    }
    if (!rlang::has_name(data, territory_col)) {
      cli::cli_abort(
        c(
          "Column {.field {territory_col}} not found in {.arg data}.",
          x = "Available columns: {.field {names(data)}}."
        ),
        class = "whep_diga_polity_missing_col"
      )
    }
    col <- territory_col
  }

  vals <- data[[col]]
  is_text <- is.character(vals) ||
    is.factor(vals) ||
    (is.logical(vals) && all(is.na(vals)))
  if (!is_text) {
    cli::cli_abort(
      c(
        paste(
          "Territory column {.field {col}} must contain text labels, not",
          "{.obj_type_friendly {vals}}."
        ),
        i = "Use {.fn add_polity_code} to resolve numeric FAOSTAT area codes."
      ),
      class = "whep_diga_polity_invalid_col"
    )
  }
  col
}

.dpb_extract_existing <- function(data) {
  n <- nrow(data)
  if (!rlang::has_name(data, "polity_code")) {
    return(rep(NA_character_, n))
  }
  vals <- data[["polity_code"]]
  if (is.logical(vals) && all(is.na(vals))) {
    return(rep(NA_character_, n))
  }
  if (!is.character(vals)) {
    cli::cli_abort(
      paste(
        "Existing {.field polity_code} column must be a character vector, not",
        "{.obj_type_friendly {vals}}."
      ),
      class = "whep_diga_polity_invalid_col"
    )
  }
  .diga_clean_str(vals)
}

# -- Year & multi-year range extraction ----------------------------------------

.dpb_resolve_years <- function(data, year_col, year_explicit) {
  n <- nrow(data)
  empty <- list(
    year = rep(NA_integer_, n),
    year_start = rep(NA_integer_, n),
    year_end = rep(NA_integer_, n)
  )
  if (is.null(year_col)) {
    return(empty)
  }
  if (
    !is.character(year_col) ||
      length(year_col) != 1L ||
      is.na(year_col) ||
      !nzchar(year_col)
  ) {
    cli::cli_abort(
      "{.arg year_col} must be a non-empty character scalar or {.val NULL}.",
      class = "whep_diga_polity_invalid_arg"
    )
  }

  has_range_cols <- rlang::has_name(data, "year_start") &&
    rlang::has_name(data, "year_end")
  ys_col <- if (has_range_cols) {
    .dpb_coerce_int_year(data[["year_start"]], "year_start")
  } else {
    rep(NA_integer_, n)
  }
  ye_col <- if (has_range_cols) {
    .dpb_coerce_int_year(data[["year_end"]], "year_end")
  } else {
    rep(NA_integer_, n)
  }

  if (rlang::has_name(data, year_col)) {
    raw_yr <- data[[year_col]]
    if (is.character(raw_yr) || is.factor(raw_yr)) {
      per <- .diga_parse_period(raw_yr)
      yr_out <- per$year
      ys_out <- dplyr::coalesce(per$year_start, ys_col)
      ye_out <- dplyr::coalesce(per$year_end, ye_col)
    } else {
      yr_out <- .dpb_coerce_int_year(raw_yr, year_col)
      ys_out <- ys_col
      ye_out <- ye_col
    }
  } else if (year_explicit) {
    cli::cli_abort(
      c(
        "Column {.field {year_col}} not found in {.arg data}.",
        x = "Available columns: {.field {names(data)}}."
      ),
      class = "whep_diga_polity_missing_col"
    )
  } else if (has_range_cols) {
    yr_out <- dplyr::if_else(
      !is.na(ys_col) & !is.na(ye_col) & ys_col == ye_col,
      ys_col,
      NA_integer_
    )
    ys_out <- ys_col
    ye_out <- ye_col
  } else if (
    rlang::has_name(data, "period") &&
      (is.character(data[["period"]]) || is.factor(data[["period"]]))
  ) {
    per <- .diga_parse_period(data[["period"]])
    yr_out <- per$year
    ys_out <- per$year_start
    ye_out <- per$year_end
  } else {
    return(empty)
  }

  bad_rng <- !is.na(ys_out) & !is.na(ye_out) & ys_out > ye_out
  if (any(bad_rng)) {
    cli::cli_abort(
      paste(
        "Found {sum(bad_rng)} row{?s} with {.field year_start} greater than",
        "{.field year_end}."
      ),
      class = "whep_diga_polity_invalid_year"
    )
  }

  list(year = yr_out, year_start = ys_out, year_end = ye_out)
}

.dpb_coerce_int_year <- function(x, col) {
  if (is.integer(x)) {
    return(x)
  }
  if (is.logical(x) && all(is.na(x))) {
    return(rep(NA_integer_, length(x)))
  }
  if (!is.numeric(x)) {
    cli::cli_abort(
      paste(
        "Year column {.field {col}} must contain integer years, not",
        "{.obj_type_friendly {x}}."
      ),
      class = "whep_diga_polity_invalid_year"
    )
  }
  bad <- !is.na(x) & (!is.finite(x) | x != trunc(x))
  if (any(bad)) {
    bad_vals <- unique(x[bad])
    cli::cli_abort(
      c(
        "Year column {.field {col}} must contain finite whole-number years.",
        x = "{cli::qty(length(bad_vals))}Invalid value{?s}: {.val {bad_vals}}."
      ),
      class = "whep_diga_polity_invalid_year"
    )
  }
  as.integer(x)
}

# -- Source namespace resolution -----------------------------------------------

.dpb_resolve_source <- function(data, source) {
  n <- nrow(data)
  if (!is.null(source)) {
    if (!is.character(source)) {
      cli::cli_abort(
        "{.arg source} must be a character vector or {.val NULL}.",
        class = "whep_diga_polity_invalid_arg"
      )
    }
    if (length(source) == 1L) {
      if (is.na(source) || !nzchar(trimws(source))) {
        cli::cli_abort(
          paste(
            "Scalar {.arg source} must be a non-empty string; pass",
            "{.val NULL} for auto-inferred or unscoped resolution."
          ),
          class = "whep_diga_polity_invalid_arg"
        )
      }
      return(rep(trimws(source), n))
    }
    if (length(source) != n) {
      cli::cli_abort(
        paste(
          "{.arg source} must have length 1 or match {.code nrow(data)}",
          "({n}), not {length(source)}."
        ),
        class = "whep_diga_polity_invalid_arg"
      )
    }
    return(.diga_clean_str(source))
  }

  src_col <- .diga_first_present(
    data,
    c("source_slug", "source_book", "source")
  )
  if (!is.null(src_col)) {
    return(.dpb_infer_source_ns(data[[src_col]]))
  }

  ref_col <- .diga_first_present(data, c("ref", "_ref"))
  if (!is.null(ref_col)) {
    refs <- .diga_clean_str(data[[ref_col]])
    slugs <- dplyr::if_else(
      !is.na(refs) & stringr::str_detect(refs, "/"),
      stringr::str_extract(refs, "^[^/]+"),
      NA_character_
    )
    return(.dpb_infer_source_ns(slugs))
  }

  rep(NA_character_, n)
}

.dpb_known_alias_sources <- function() {
  raw <- as.character(whep::polity_label_aliases[["source"]])
  unique(raw[!is.na(raw) & nzchar(raw)])
}

.dpb_infer_source_ns <- function(raw_src) {
  n <- length(raw_src)
  if (n == 0L) {
    return(character(0L))
  }
  clean <- .diga_clean_str(raw_src)
  low <- tolower(clean)

  known <- .dpb_known_alias_sources()
  known_low <- tolower(known)
  exact_idx <- match(low, known_low)

  out <- rep(NA_character_, n)
  has_exact <- !is.na(exact_idx)
  if (any(has_exact)) {
    out[has_exact] <- known[exact_idx[has_exact]]
  }

  rem <- !has_exact & !is.na(low)
  if (any(rem)) {
    rem_low <- low[rem]
    mapped <- dplyr::case_when(
      stringr::str_detect(rem_low, "^iia(?:[-_].*)?$") ~ "iia",
      stringr::str_detect(
        rem_low,
        "^fao-crops-1949(?:[-_].*)?$|^fao-1952(?:[-_].*)?$"
      ) ~ "fao1952",
      .default = NA_character_
    )
    out[rem] <- mapped
  }
  out
}

# -- Non-polity aggregate detection & polity resolution ------------------------

.dpb_is_non_polity_agg <- function(x) {
  n <- length(x)
  if (n == 0L) {
    return(logical(0L))
  }
  drops <- polity_aggregate_drop_list()
  drops <- drops[drops[["reason"]] != "missing_or_blank", , drop = FALSE]
  drop_keys <- unique(.norm_polity_label(drops[["label"]]))
  drop_keys <- drop_keys[!is.na(drop_keys) & nzchar(drop_keys)]

  s <- .diga_clean_str(x)
  nk <- .norm_polity_label(s)
  non_empty <- !is.na(s) & nzchar(s) & !is.na(nk) & nzchar(nk)

  in_drop <- non_empty & (nk %in% drop_keys)

  # Anchored historical-yearbook total, hemisphere, and continuation headings.
  # Narrowly scoped so country sub-rows (e.g. "Total area", "» : total crop")
  # stay "unmapped" rather than being misclassified as macro aggregates.
  yb_rx <- paste0(
    "^(?:",
    "totals?(?:\\s*(?:[$\u00a7\u2020*:.)]+|\\((?:excl|incl)[^)]*\\)))*$|",
    "totaux(?:\\s*(?:[$\u00a7\u2020*:.)]+|\\((?:excl|incl)[^)]*\\)))*$|",
    "general\\s+totals?(?:\\b|$)|",
    "grand\\s+totals?(?:\\b|$)|",
    "world\\s+totals?(?:\\b|$)|",
    "total\\s+mondial(?:\\b|$)|",
    "(?:north|south)(?:ern)?\\.?\\s*hemis(?:phere)?\\b|",
    "n\\.?\\s*(?:&|and)\\s*cent\\.?\\s*america\\b|",
    "north\\s*(?:&|and)\\s*cent(?:ral)?\\.?\\s*america\\b|",
    "(?:excl(?:uding)?|incl(?:uding)?)\\.?\\s+(?:the\\s+)?",
    "u\\.?\\s*s\\.?\\s*s\\.?\\s*r\\.?$|",
    "(?:africa|asia|europe|americas?|north\\s+america|south\\s+america|",
    "central\\s+america|oceania)\\s*\\(",
    "(?:cont(?:inued)?|concl(?:uded)?)\\.?\\)$",
    ")"
  )
  in_yb <- non_empty &
    stringr::str_detect(s, stringr::regex(yb_rx, ignore_case = TRUE))
  in_drop | in_yb
}

.dpb_resolve_candidates <- function(lbl, src, year, y_start, y_end) {
  key_df <- vctrs::data_frame(
    lbl = lbl,
    src = src,
    year = year,
    y_start = y_start,
    y_end = y_end
  )
  grp <- vctrs::vec_group_id(key_df)
  u_loc <- vctrs::vec_unique_loc(key_df)

  u_lbl <- lbl[u_loc]
  u_src <- src[u_loc]
  u_yr <- year[u_loc]
  u_ys <- y_start[u_loc]
  u_ye <- y_end[u_loc]

  u_pol <- rep(NA_character_, length(u_loc))

  # 1. Single calendar year rows.
  is_single <- !is.na(u_yr)
  if (any(is_single)) {
    src_s <- u_src[is_single]
    u_pol[is_single] <- resolve_polity_label(
      label = u_lbl[is_single],
      source = if (all(is.na(src_s))) NULL else src_s,
      year = u_yr[is_single],
      back_cast = FALSE
    )
  }

  # 2. Multi-year and split-year ranges (year is NA, complete year_start..end).
  is_range <- !is_single & !is.na(u_ys) & !is.na(u_ye)
  if (any(is_range)) {
    u_pol[is_range] <- .dpb_resolve_ranges(
      lbl = u_lbl[is_range],
      src = u_src[is_range],
      y_start = u_ys[is_range],
      y_end = u_ye[is_range]
    )
  }

  # 3. Yearless rows (neither scalar year nor complete range).
  is_yearless <- !is_single & !is_range
  if (any(is_yearless)) {
    src_y <- u_src[is_yearless]
    u_pol[is_yearless] <- resolve_polity_label(
      label = u_lbl[is_yearless],
      source = if (all(is.na(src_y))) NULL else src_y,
      year = NULL,
      back_cast = FALSE
    )
  }

  u_pol[grp]
}

.dpb_resolve_ranges <- function(lbl, src, y_start, y_end) {
  n <- length(lbl)
  out <- rep(NA_character_, n)
  if (n == 0L) {
    return(out)
  }

  lens <- y_end - y_start + 1L
  exp_id <- rep.int(seq_len(n), lens)
  exp_yr <- unlist(Map(seq.int, y_start, y_end), use.names = FALSE)
  exp_lbl <- lbl[exp_id]
  exp_src <- if (all(is.na(src))) NULL else src[exp_id]

  exp_pol <- resolve_polity_label(
    label = exp_lbl,
    source = exp_src,
    year = exp_yr,
    back_cast = FALSE
  )

  # Unanimous polity invariant: assign a code only when every year in
  # year_start:year_end resolves to the exact same non-NA polity_code.
  first_pos <- match(seq_len(n), exp_id)
  first_code <- exp_pol[first_pos]
  mismatch <- is.na(exp_pol) |
    is.na(first_code[exp_id]) |
    exp_pol != first_code[exp_id]
  ok <- rep(TRUE, n)
  if (any(mismatch)) {
    ok[unique(exp_id[mismatch])] <- FALSE
  }
  out[ok] <- first_code[ok]
  out
}

.dpb_assemble_output <- function(data, pol_out, status_out) {
  out <- tibble::as_tibble(data)
  had_pol <- rlang::has_name(out, "polity_code")
  had_stat <- rlang::has_name(out, "polity_resolution_status")

  out[["polity_code"]] <- pol_out
  out[["polity_resolution_status"]] <- status_out

  if (!had_pol) {
    other <- setdiff(names(out), c("polity_code", "polity_resolution_status"))
    out <- out[c("polity_code", "polity_resolution_status", other)]
  } else if (!had_stat) {
    nms <- setdiff(names(out), "polity_resolution_status")
    pos <- match("polity_code", nms)
    before <- nms[seq_len(pos)]
    after <- if (pos < length(nms)) {
      nms[seq.int(pos + 1L, length(nms))]
    } else {
      character(0L)
    }
    out <- out[c(before, "polity_resolution_status", after)]
  }

  whep_carry_access(out, data)
}
