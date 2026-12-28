# Year-validity of a year-less cell -> polity crosswalk -----------------------
#
# `data$cell_polity` is a present-day rasterization with NO year dimension
# (whep#460, whep#579), while polity validity IS year-scoped. So a cell carrying
# `area_code` 52 (Azerbaijan) is labelled that in 1901 as readily as in 2009,
# and `.add_reporting_polity_columns()` then resolves 1901 to the nearest
# period, `AZE-1991-2025`, a state that did not exist. That substitution is
# already recorded as `mapping_status == "out_of_span"` inside
# `.add_polity_columns_dt()`, but the column is dropped from published outputs,
# so without these helpers it is silent.
#
# MEASURED on the real 58,795-cell `spatialize-country-grid` (178 area codes):
# 3,181 of 30,438 (area_code, year) pairs over 1850-2020, 22 of 178 area codes,
# 15,100 of 58,795 cells -- the post-Soviet and post-Yugoslav successors, plus
# Sudan and South Sudan. Even a modern-only module is exposed: over 2000-2020
# it is still 34 pairs over codes 272, 273, 276 and 277.
#
# The rows are usually not wrong about the physics; the cells are real
# territory and the quantity is per cell. Only the polity NAME is anachronistic.
# Dropping them therefore deletes valid data, which is why `"keep"` is the
# default everywhere this is offered (whep#462, whep#675).

# Every entry point spells the argument the same way --
# `polity_validity = c("keep", "flag", "drop")`, default `"keep"` -- and routes
# through one of the two helpers below, so the ~8 of them cannot drift apart.
#
# Report -- and, per `polity_validity`, drop or flag -- the rows whose
# (area_code, year) resolves to a polity that did not exist in that year, then
# attach the reporting-polity columns. For consumers whose tail already is
# `.add_reporting_polity_columns()`; the flag comes from the resolver's own
# `mapping_status`, exactly as whep#674 shipped it.
.resolve_polity_validity <- function(table, polity_validity) {
  if (!is.data.frame(table)) {
    cli::cli_abort("{.arg table} must be a data frame.")
  }
  polity_validity <- rlang::arg_match(
    polity_validity,
    c("keep", "flag", "drop")
  )
  status <- if (polity_validity == "flag") "flag" else NULL
  .apply_polity_validity(table, polity_validity) |>
    .add_reporting_polity_columns(mapping_status = status)
}

# The same three modes for a table that carries no reporting-polity columns:
# there is no `mapping_status` to derive the flag from, so `attach_flag = TRUE`
# attaches it here from the same gap set instead. The column name and the
# warning are identical either way -- that is the whole point of one helper.
.apply_polity_validity <- function(
  table,
  polity_validity,
  attach_flag = FALSE
) {
  if (!is.data.frame(table)) {
    cli::cli_abort("{.arg table} must be a data frame.")
  }
  polity_validity <- rlang::arg_match(
    polity_validity,
    c("keep", "flag", "drop")
  )
  if (!rlang::is_bool(attach_flag)) {
    cli::cli_abort("{.arg attach_flag} must be {.val TRUE} or {.val FALSE}.")
  }
  gaps <- .polity_validity_gaps(table)
  .warn_polity_validity(table, gaps, polity_validity)
  if (polity_validity == "drop" && nrow(gaps) > 0L) {
    return(.pv_drop_gaps(table, gaps))
  }
  if (polity_validity == "flag" && attach_flag) {
    return(.mark_polity_validity(table, gaps))
  }
  table
}

.pv_drop_gaps <- function(table, gaps) {
  key_col <- .pv_key_col(table, gaps)
  if (is.null(key_col)) {
    return(table)
  }
  gap_keys <- dplyr::distinct(dplyr::select(
    gaps,
    dplyr::all_of(c(key_col, "year"))
  ))
  is_gap <- .pv_match_rows(table, gap_keys, key_col)
  if (data.table::is.data.table(table)) {
    out <- data.table::copy(table[!is_gap])
    return(whep_carry_access(out, table))
  }
  if (identical(key_col, "area_code")) {
    return(
      dplyr::anti_join(table, gap_keys, by = c("area_code", "year")) |>
        whep_carry_access(table)
    )
  }
  whep_carry_access(table[!is_gap, , drop = FALSE], table)
}

# Half-open [start_year, end_year) span check for native `polity_code` keys:
# exclusive `end_year` at successions, inclusive at the open end
# (`.open_polity_codes()` + `.polity_join_end_year()`), matching
# `.grass_polity_validity()`. Unknown polity codes and missing years return
# `FALSE`.
.native_polity_out_of_span <- function(polity_code, year) {
  n <- length(polity_code)
  if (n == 0L) {
    return(logical(0L))
  }
  pol <- whep::polities
  codes <- if (is.character(polity_code)) {
    polity_code
  } else {
    as.character(polity_code)
  }
  idx <- data.table::chmatch(codes, as.character(pol$polity_code))
  open <- codes %in% .open_polity_codes()
  starts <- as.numeric(pol$start_year[idx])
  end_yr <- .polity_join_end_year(pol$end_year[idx], NA_integer_, open)
  yr <- as.numeric(year)
  !is.na(idx) &
    !is.na(yr) &
    ((!is.na(starts) & yr < starts) | yr >= end_yr)
}

.pv_key_col <- function(table, gaps = NULL) {
  if (!"year" %in% names(table)) {
    return(NULL)
  }
  if (!is.null(gaps)) {
    if ("area_code" %in% names(table) && "area_code" %in% names(gaps)) {
      return("area_code")
    }
    if ("polity_code" %in% names(table) && "polity_code" %in% names(gaps)) {
      return("polity_code")
    }
    return(NULL)
  }
  if ("area_code" %in% names(table)) {
    return("area_code")
  }
  if ("polity_code" %in% names(table)) {
    return("polity_code")
  }
  NULL
}

.pv_match_rows <- function(table, gap_keys, key_col) {
  key_vals <- .subset2(table, key_col)
  gap_vals <- .subset2(gap_keys, key_col)
  if (identical(key_col, "polity_code")) {
    key_vals <- as.character(key_vals)
    gap_vals <- as.character(gap_vals)
  }
  vctrs::vec_in(
    tibble::new_tibble(
      list(.k = key_vals, year = .subset2(table, "year")),
      nrow = nrow(table)
    ),
    tibble::new_tibble(
      list(.k = gap_vals, year = .subset2(gap_keys, "year")),
      nrow = nrow(gap_keys)
    )
  )
}

.pv_check_key_col <- function(x, col) {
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

.pv_check_polity_col <- function(x) {
  if (is.logical(x) && all(is.na(x))) {
    return(rep.int(NA_character_, length(x)))
  }
  if (!is.character(x) && !is.factor(x)) {
    cli::cli_abort(
      "Column {.field polity_code} must be character, not {.cls {class(x)}}."
    )
  }
  as.character(x)
}

.pv_native_gaps <- function(table) {
  pol_col <- .pv_check_polity_col(.subset2(table, "polity_code"))
  year_col <- .pv_check_key_col(.subset2(table, "year"), "year")
  if (nrow(table) == 0L) {
    empty <- tibble::tibble(polity_code = character(0), year = integer(0))
    return(whep_carry_access(empty, table))
  }
  p_dt <- unique(data.table::data.table(
    polity_code = pol_col,
    year = year_col
  ))
  oos <- .native_polity_out_of_span(p_dt$polity_code, p_dt$year)
  p_dt <- p_dt[oos]
  data.table::setorderv(p_dt, c("polity_code", "year"), na.last = TRUE)
  out <- tibble::new_tibble(
    .subset(p_dt, seq_along(p_dt)),
    nrow = nrow(p_dt)
  )
  whep_carry_access(out, table)
}

# The (area_code, year) pairs of `table` whose polity is a nearest-period
# stand-in. Resolved on the DISTINCT pairs, not the rows: a gridded table is
# millions of rows over at most a few thousand pairs, and
# `polity_coverage_gaps()` resolves whatever it is handed. Using the exported
# diagnostic rather than a second hand-rolled lookup is what guarantees the
# report describes the rows `.add_reporting_polity_columns()` really substituted.
#
# SCOPED TO THE STAND-INS, deliberately. whep#763 made the diagnostic also
# report the back-cast anchor class -- a pre-anchor row labelled with the polity
# live in the anchor year -- which is 12,208 `(area, year)` cells against the
# 2,301 stand-in pairs of a real `get_primary_production()`. Those two are not
# the same defect and must not share a fate: `polity_validity = "drop"` deleting
# every pre-1961 row of the 140 areas whose anchor polity starts later is a
# modelling decision about the back-cast convention itself (whep#748), not the
# year-less cell crosswalk this argument exists for. Widening it here would move
# published values under `"drop"` and `"flag"`, which whep#763 explicitly does
# not do.
.polity_validity_gaps <- function(table) {
  if (!is.data.frame(table)) {
    cli::cli_abort("{.arg table} must be a data frame.")
  }
  key_col <- .pv_key_col(table)
  if (is.null(key_col)) {
    empty <- tibble::tibble(area_code = integer(0), year = integer(0))
    return(whep_carry_access(empty, table))
  }
  if (identical(key_col, "polity_code")) {
    return(.pv_native_gaps(table))
  }
  area_col <- .pv_check_key_col(.subset2(table, "area_code"), "area_code")
  year_col <- .pv_check_key_col(.subset2(table, "year"), "year")
  if (nrow(table) == 0L) {
    empty <- tibble::tibble(area_code = integer(0), year = integer(0))
    return(whep_carry_access(empty, table))
  }
  packed <- .pack_area_year(area_col, year_col)
  if (!is.null(packed)) {
    keep <- !duplicated(packed)
    pairs <- tibble::tibble(
      area_code = area_col[keep],
      year = year_col[keep]
    )
  } else {
    p_dt <- unique(data.table::data.table(
      area_code = area_col,
      year = year_col
    ))
    pairs <- tibble::new_tibble(
      .subset(p_dt, seq_along(p_dt)),
      nrow = nrow(p_dt)
    )
  }
  pairs |>
    polity_coverage_gaps() |>
    dplyr::filter(.data$gap_kind != "backcast_anchor") |>
    dplyr::select("area_code", "year") |>
    whep_carry_access(table)
}

# The per-row logical `"flag"` promises, for a table with no polity tail.
.mark_polity_validity <- function(table, gaps) {
  if (!is.data.frame(table)) {
    cli::cli_abort("{.arg table} must be a data frame.")
  }
  key_col <- .pv_key_col(table, gaps)
  if (is.null(key_col) || nrow(gaps) == 0L) {
    flag <- rep.int(FALSE, nrow(table))
  } else {
    gap_keys <- dplyr::distinct(dplyr::select(
      gaps,
      dplyr::all_of(c(key_col, "year"))
    ))
    flag <- .pv_match_rows(table, gap_keys, key_col)
  }
  if (data.table::is.data.table(table)) {
    out <- data.table::copy(table)
    data.table::set(out, j = "reporting_polity_out_of_span", value = flag)
    return(whep_carry_access(out, table))
  }
  out <- table
  out[["reporting_polity_out_of_span"]] <- flag
  whep_carry_access(out, table)
}

# Name what the stand-ins are. The message says whether the rows were kept,
# flagged or dropped, so a log line is self-explanatory about which of the
# three ran.
.warn_polity_validity <- function(table, gaps, polity_validity) {
  if (nrow(gaps) == 0L) {
    return(invisible(NULL))
  }
  key_col <- .pv_key_col(table, gaps)
  if (identical(key_col, "polity_code")) {
    gap_keys <- dplyr::distinct(dplyr::select(gaps, "polity_code", "year"))
    n_rows <- sum(.pv_match_rows(table, gap_keys, "polity_code"))
  } else {
    t_key <- .pack_area_year(table$area_code, table$year)
    g_key <- .pack_area_year(gaps$area_code, gaps$year)
    if (!is.null(t_key) && !is.null(g_key)) {
      n_rows <- sum(t_key %in% unique(g_key))
    } else {
      dt <- data.table::data.table(
        area_code = table$area_code,
        year = table$year
      )
      g_dt <- unique(data.table::data.table(
        area_code = gaps$area_code,
        year = gaps$year
      ))
      n_rows <- dt[g_dt, on = c("area_code", "year"), nomatch = NULL, .N]
    }
  }
  .emit_polity_validity(list(
    gaps = gaps,
    n_rows = n_rows,
    polity_validity = polity_validity
  ))
}

# The warning itself, from its summary. It is raised with class `whep_report`
# and the summary attached, so a builder that runs one table in several blocks
# of years (`build_carbon_balance()`) can gather the blocks' warnings and raise
# one for the whole table; see `.combine_polity_validity()`.
.emit_polity_validity <- function(summary) {
  gaps <- summary$gaps
  if (nrow(gaps) == 0L) {
    return(invisible(NULL))
  }
  polity_validity <- rlang::arg_match0(
    summary$polity_validity,
    c("keep", "flag", "drop"),
    arg_nm = "polity_validity"
  )
  n_rows <- summary$n_rows
  is_native <- !"area_code" %in% names(gaps) && "polity_code" %in% names(gaps)
  fate <- c(
    keep = "kept as-is",
    flag = "kept and flagged in reporting_polity_out_of_span",
    drop = "dropped"
  )[[polity_validity]]
  yrs <- gaps$year
  fin_yrs <- yrs[is.finite(yrs)]
  year_span <- if (length(fin_yrs) == 0L) {
    "years missing/non-finite"
  } else if (length(fin_yrs) < length(yrs)) {
    paste0(
      "years ",
      min(fin_yrs),
      "-",
      max(fin_yrs),
      ", plus missing/non-finite"
    )
  } else {
    paste0("years ", min(fin_yrs), "-", max(fin_yrs))
  }
  if (is_native) {
    codes <- sort(unique(as.character(gaps$polity_code)), na.last = TRUE)
    cli::cli_warn(
      c(
        "!" = "{n_rows} row{?s} over {length(codes)} polit{?y/ies} name a
          polity that did not exist in that row's year ({year_span}); they are
          {fate}.",
        i = "Polity codes: {.val {codes}}.",
        i = "{.code polity_validity = \"drop\"} removes them."
      ),
      class = "whep_report",
      report_kind = "polity_validity",
      report_summary = summary
    )
    return(invisible(NULL))
  }
  codes <- sort(unique(gaps$area_code), na.last = TRUE)
  cli::cli_warn(
    c(
      "!" = "{n_rows} row{?s} over {length(codes)} area code{?s} resolve to a
        polity that did not exist in that row's year ({year_span}); they are
        {fate}.",
      i = "The cell-polity crosswalk has no year dimension, so an early cell
        carries its present-day territory. Area codes: {codes}.",
      i = "{.fn polity_coverage_gaps} names the polity each one landed on;
        {.code polity_validity = \"drop\"} removes them."
    ),
    class = "whep_report",
    report_kind = "polity_validity",
    report_summary = summary
  )
  invisible(NULL)
}

# The warnings of several blocks of one table as the one warning the whole
# table raises. A gap is an (area_code, year) or (polity_code, year) pair and
# the blocks split the years, so the gaps unite and the row counts add.
.combine_polity_validity <- function(summaries) {
  if (length(summaries) == 0L) {
    return(list(
      gaps = tibble::tibble(area_code = integer(0), year = integer(0)),
      n_rows = 0L,
      polity_validity = "keep"
    ))
  }
  modes <- unique(purrr::map_chr(
    summaries,
    \(s) {
      rlang::arg_match0(
        s$polity_validity,
        c("keep", "flag", "drop"),
        arg_nm = "polity_validity"
      )
    }
  ))
  if (length(modes) > 1L) {
    cli::cli_abort(
      "Cannot combine polity validity summaries with different modes:
       {.val {modes}}."
    )
  }
  gaps <- dplyr::distinct(dplyr::bind_rows(purrr::map(summaries, "gaps")))
  has_area <- all(c("area_code", "year") %in% names(gaps))
  has_pol <- all(c("polity_code", "year") %in% names(gaps))
  if (!has_area && !has_pol) {
    gaps <- tibble::tibble(area_code = integer(0), year = integer(0))
  }
  total <- sum(purrr::map_dbl(summaries, "n_rows"))
  n_rows <- if (
    is.finite(total) &&
      total <= .Machine$integer.max &&
      total == trunc(total)
  ) {
    as.integer(total)
  } else {
    total
  }
  list(
    gaps = gaps,
    n_rows = n_rows,
    polity_validity = modes[[1L]]
  )
}
