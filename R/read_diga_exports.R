# Reader and harmonizer for dig-a historical crop export CSVs.
#
# Supports both real dig-a crop export layouts without hidden unit conversions
# or heuristic guessing:
# - "long": combined crop tables (e.g. `iia-1938-39_maize.csv`), carrying
#   `crop`, `line_en`/`line_fr`, `variable`, `unit`, `period`, `value_printed`,
#   and cell-level `ref`.
# - "wide": per-page `dig-a export` element tables (e.g.
#   `fao-crops-1949/p56_crops.csv`), carrying `_ref`, `label`, optional
#   `label_fr`/`crop`, and `<variable>_<period>` measurement columns.
#
# Provenance is preserved per dig-a R52: `source_slug`, `source_file`, and
# cell-level `diga_ref` (`ref` verbatim in long exports, `<_ref>/<column>` in
# wide exports). Values are parsed conservatively from printed strings while
# retaining `value_raw` verbatim and never converting printed units silently.

#' Read and harmonize a single dig-a crop export CSV
#'
#' @description
#' Reads a finished `dig-a` crop export CSV from a local `path` and harmonizes
#' it into a tidy `snake_case` tibble in WHEP's `polity_code`-first schema.
#' Supports both combined long-format exports (such as `iia-1938-39_*.csv`) and
#' per-page wide-format element exports produced by `dig-a export` (such as
#' `fao-crops-1949/p56_crops.csv`).
#'
#' Printed values and units are preserved faithfully without silent unit
#' conversion. Every observation keeps its `source_slug`, `source_file`, and
#' cell-level `dig-a` provenance reference (`diga_ref`, preserving `ref` or
#' constructing `<_ref>/<column>` per `dig-a` R52).
#'
#' @details
#' Number parsing from printed strings handles historical statistical yearbook
#' typography while retaining the verbatim text in `value_raw`:
#'
#' - Missing (`"..."`), nil (`"-"`, `"--"`, em-dash), and braced multi-row
#'   figures containing curly braces (`"{"` / `"}"`) map to `NA_real_` with
#'   `value_status` set to `"missing"`, `"nil"`, or `"braced"` rather than
#'   silently substituting zero or double-counting a braced total.
#' - Leading footnote keys (e.g. `"12) 7"`), provisional asterisks (`"* 10"`,
#'   `"(* 429)"`), and outer parentheses (`"(35.834)"`, `"(0.6)"`) are recorded
#'   in `footnote_keys` and `value_status` (`"reported"`, `"provisional"`, or
#'   `"parenthesized"`).
#' - European thousands dots (`"1.093"`, `"41.300"`), decimal commas (`"9,6"`,
#'   `"1.114,9"`), space thousands (`"4 800"`), and English decimal points
#'   (`"5.9"`, `"0.6"`) are parsed cleanly. Damaged or uncertain strings
#'   containing `"?"` or incomplete decimals (`"(15, )"`) stay `NA_real_` with
#'   `value_status == "uncertain"`.
#'
#' Period strings are decomposed mechanically into `period`, `year`,
#' `year_start`, `year_end`, and `period_type`:
#'
#' - Single calendar years (`"1938"`, `"1946"`) populate `year` as an integer
#'   (`period_type == "single_year"`).
#' - Split agricultural seasons (`"1933-34"`) and multi-year averages
#'   (`"1928-1932"`, `"1934-38"`, `"1928-29/1932-33"`) leave `year` as
#'   `NA_integer_` while populating `year_start` and `year_end`
#'   (`period_type` of `"split_year"` or `"multi_year"`).
#'
#' When `resolve_polity = TRUE`, cleaned territory names (with leading and
#' trailing footnote markers such as `"1)"` or `"a)"` stripped while keeping
#' parenthesised territorial qualifiers intact) are resolved year-by-year via
#' [resolve_polity_label()] with `back_cast = FALSE`. Unmatched territories,
#' aggregates, and rows without a single calendar year keep
#' `polity_code = NA_character_` and are never dropped.
#'
#' @param path Character scalar. Path to a local `dig-a` crop export CSV file.
#' @param format Character scalar selecting the input layout: `"auto"`
#'   (default) detects `"long"` vs `"wide"` from the CSV columns.
#' @param source_slug Optional character scalar naming the source publication
#'   slug (e.g. `"iia-1938-39"`, `"fao-crops-1949"`). When `NULL` (default),
#'   inferred from the `_ref`/`ref` provenance prefix or filename.
#' @param crop Optional character scalar supplying or overriding the `item`
#'   column. For wide exports lacking a `crop` column, a sibling `*_head.csv`
#'   file is consulted when `crop` is `NULL` (on single-table pages and
#'   unambiguously keyed multi-table pages such as `p100_t49.csv`); ambiguous
#'   multi-table pages keep `item = NA_character_` rather than guessing.
#' @param resolve_polity Logical scalar. If `TRUE` (default), prepends
#'   `polity_code` resolved via [resolve_polity_label()] (`back_cast = FALSE`).
#' @param polity_source Optional character scalar forwarded to
#'   [resolve_polity_label()] as `source` (e.g. `"iia"`, `"fao1952"`). Defaults
#'   to `NULL`, which applies unscoped aliases and exact live-polity matching
#'   without assuming cross-source alias equivalence.
#'
#' @return A tidy tibble with `snake_case` columns: `polity_code` (first column
#'   when `resolve_polity = TRUE`), `territory`, `territory_raw`,
#'   `territory_fr`, `region`, `item`, `period`, `year`, `year_start`,
#'   `year_end`, `period_type`, `variable`, `value`, `value_raw`,
#'   `value_status`, `unit`, `footnote_keys`, `source_slug`, `source_file`, and
#'   `diga_ref`.
#'
#' @seealso [read_diga_exports_dir()], [resolve_polity_label()].
#' @export
#'
#' @examples
#' tmp <- tempfile(fileext = ".csv")
#' writeLines(
#'   c(
#'     "crop,region,line_fr,line_en,variable,unit,period,value_printed,ref",
#'     paste0(
#'       "maize,EUROPE.,Albanie,Albania,area,1000 ha,1938,93,",
#'       "iia-1938-39/p318/crops@81/r003/c07"
#'     ),
#'     paste0(
#'       "maize,EUROPE.,Albanie,Albania,production,1000 quintals,1934,1.476,",
#'       "iia-1938-39/p318/crops@81/r003/c10"
#'     )
#'   ),
#'   tmp
#' )
#' read_diga_crop_export(tmp)
#' unlink(tmp)
read_diga_crop_export <- function(
  path,
  format = c("auto", "long", "wide"),
  source_slug = NULL,
  crop = NULL,
  resolve_polity = TRUE,
  polity_source = NULL
) {
  format <- rlang::arg_match(format)
  .diga_validate_file_path(path)
  .diga_validate_opt_chr(source_slug, "source_slug")
  .diga_validate_opt_chr(crop, "crop")
  .diga_validate_scalar_flag(resolve_polity, "resolve_polity")
  .diga_validate_opt_chr(polity_source, "polity_source")

  raw <- .diga_read_csv_raw(path)
  layout <- .diga_detect_format(raw, format = format, path = path)

  out <- if (identical(layout, "long")) {
    .diga_parse_long(raw, path = path, source_slug = source_slug, crop = crop)
  } else {
    .diga_parse_wide(raw, path = path, source_slug = source_slug, crop = crop)
  }

  .diga_finalize_tbl(
    out,
    resolve_polity = resolve_polity,
    polity_source = polity_source
  )
}

#' Read and harmonize a directory of dig-a crop export CSVs
#'
#' @description
#' Discovers crop export CSV files under a local directory `path`, excluding
#' non-data `dig-a` sidecars (`*.status.csv`, `*_head.csv`, `*_footnotes.csv`,
#' `*_fn*.csv`, `*_contents.csv`, `*_text.csv`, and `*_marks.csv`), reads each
#' file with [read_diga_crop_export()], and binds the harmonized rows into one
#' tidy tibble.
#'
#' @param path Character scalar. Path to a local directory containing `dig-a`
#'   crop export CSV files.
#' @param pattern Character scalar regular expression selecting candidate CSV
#'   files by filename. Defaults to `"\\.csv$"`.
#' @param recursive Logical scalar. If `TRUE`, search subdirectories
#'   recursively. Defaults to `FALSE`.
#' @param format Character scalar selecting the input layout: `"auto"`
#'   (default), `"long"`, or `"wide"`.
#' @param source_slug Optional character scalar overriding the inferred
#'   `source_slug` for every file in `path`. Defaults to `NULL` (inferred per
#'   file from `_ref`/`ref` or filename).
#' @param resolve_polity Logical scalar. If `TRUE` (default), resolves
#'   `polity_code` via [resolve_polity_label()] (`back_cast = FALSE`).
#' @param polity_source Optional character scalar forwarded to
#'   [resolve_polity_label()] as `source`. Defaults to `NULL`.
#'
#' @return A tidy tibble with the same `snake_case` schema returned by
#'   [read_diga_crop_export()], combining all matched files in deterministic
#'   path order.
#'
#' @seealso [read_diga_crop_export()], [resolve_polity_label()].
#' @export
#'
#' @examples
#' tmp_dir <- tempfile("diga_ex_")
#' dir.create(tmp_dir)
#' writeLines(
#'   c(
#'     "_ref,label,area_1948,prod_1948,label_fr",
#'     "fao-crops-1949/p56/crops@18/r014,Australia,3,4,Australie"
#'   ),
#'   file.path(tmp_dir, "p56_crops.csv")
#' )
#' read_diga_exports_dir(tmp_dir)
#' unlink(tmp_dir, recursive = TRUE)
read_diga_exports_dir <- function(
  path,
  pattern = "\\.csv$",
  recursive = FALSE,
  format = c("auto", "long", "wide"),
  source_slug = NULL,
  resolve_polity = TRUE,
  polity_source = NULL
) {
  format <- rlang::arg_match(format)
  .diga_validate_dir_path(path)
  .diga_validate_opt_chr(pattern, "pattern", allow_null = FALSE)
  .diga_validate_scalar_flag(recursive, "recursive")
  .diga_validate_opt_chr(source_slug, "source_slug")
  .diga_validate_scalar_flag(resolve_polity, "resolve_polity")
  .diga_validate_opt_chr(polity_source, "polity_source")

  files <- .diga_list_crop_files(
    path,
    pattern = pattern,
    recursive = recursive
  )

  parts <- purrr::map(
    files,
    \(f) {
      read_diga_crop_export(
        path = f,
        format = format,
        source_slug = source_slug,
        resolve_polity = FALSE
      )
    }
  )

  combined <- dplyr::bind_rows(parts)
  .diga_finalize_tbl(
    combined,
    resolve_polity = resolve_polity,
    polity_source = polity_source
  )
}

# -- Input validation helpers --------------------------------------------------

.diga_validate_file_path <- function(path) {
  if (
    !is.character(path) ||
      length(path) != 1L ||
      is.na(path) ||
      !nzchar(path)
  ) {
    cli::cli_abort(
      "{.arg path} must be a non-empty character scalar.",
      class = "whep_diga_invalid_path"
    )
  }
  if (!file.exists(path) || dir.exists(path)) {
    cli::cli_abort(
      "dig-a export file does not exist: {.path {path}}.",
      class = "whep_diga_missing_file"
    )
  }
  invisible(path)
}

.diga_validate_dir_path <- function(path) {
  if (
    !is.character(path) ||
      length(path) != 1L ||
      is.na(path) ||
      !nzchar(path)
  ) {
    cli::cli_abort(
      "{.arg path} must be a non-empty character scalar.",
      class = "whep_diga_invalid_path"
    )
  }
  if (!dir.exists(path)) {
    cli::cli_abort(
      "dig-a export directory does not exist: {.path {path}}.",
      class = "whep_diga_missing_dir"
    )
  }
  invisible(path)
}

.diga_validate_scalar_flag <- function(x, arg) {
  if (!is.logical(x) || length(x) != 1L || is.na(x)) {
    cli::cli_abort(
      "{.arg {arg}} must be {.val TRUE} or {.val FALSE}.",
      class = "whep_diga_invalid_arg"
    )
  }
  invisible(x)
}

.diga_validate_opt_chr <- function(x, arg, allow_null = TRUE) {
  if (is.null(x)) {
    if (allow_null) {
      return(invisible(NULL))
    }
    cli::cli_abort(
      "{.arg {arg}} must be a non-empty character scalar.",
      class = "whep_diga_invalid_arg"
    )
  }
  if (!is.character(x) || length(x) != 1L || is.na(x) || !nzchar(x)) {
    cli::cli_abort(
      "{.arg {arg}} must be a non-empty character scalar or {.val NULL}.",
      class = "whep_diga_invalid_arg"
    )
  }
  invisible(x)
}

.diga_sidecar_rx <- function() {
  paste0(
    "(?:\\.status\\.csv$|",
    "_(?:head|footnotes|fn[0-9a-zA-Z_-]*|contents|text|marks)\\.csv$)"
  )
}

.diga_list_crop_files <- function(path, pattern, recursive) {
  all_files <- sort(list.files(
    path,
    pattern = pattern,
    full.names = TRUE,
    recursive = recursive
  ))
  all_files <- all_files[!dir.exists(all_files)]

  is_sidecar <- stringr::str_detect(
    basename(all_files),
    stringr::regex(.diga_sidecar_rx(), ignore_case = TRUE)
  )
  files <- all_files[!is_sidecar]

  if (length(files) == 0L) {
    cli::cli_abort(
      paste(
        "No dig-a crop export CSV files matched {.val {pattern}} in",
        "{.path {path}}."
      ),
      class = "whep_diga_empty_dir"
    )
  }
  files
}

# -- CSV reading & format detection --------------------------------------------

.diga_read_csv_raw <- function(path) {
  raw <- readr::read_csv(
    path,
    col_types = readr::cols(.default = readr::col_character()),
    na = character(),
    trim_ws = FALSE,
    show_col_types = FALSE,
    progress = FALSE
  )
  if (ncol(raw) == 0L) {
    cli::cli_abort(
      "dig-a export CSV has no columns: {.path {path}}.",
      class = "whep_diga_missing_columns"
    )
  }
  raw
}

.diga_detect_format <- function(raw, format, path) {
  if (!identical(format, "auto")) {
    return(format)
  }
  if (rlang::has_name(raw, "variable") && rlang::has_name(raw, "period")) {
    return("long")
  }
  if (length(.diga_wide_measure_cols(names(raw))) > 0L) {
    return("wide")
  }
  cli::cli_abort(
    c(
      "Cannot recognize dig-a crop export layout for {.path {path}}.",
      i = paste(
        "Long exports require {.field variable}, {.field period},",
        "a territory column, and {.field value_printed}/{.field value}."
      ),
      i = paste(
        "Wide exports require {.field label} (or {.field territory}) and",
        "at least one {.field <measure>_<year>} column."
      ),
      i = "Found columns: {.field {names(raw)}}."
    ),
    class = "whep_diga_unknown_format"
  )
}

# -- Long format parser (e.g. iia-1938-39_*.csv) -------------------------------

.diga_parse_long <- function(raw, path, source_slug, crop) {
  req_base <- c("variable", "period")
  missing <- req_base[!rlang::has_name(raw, req_base)]
  val_col <- .diga_first_present(raw, c("value_printed", "value"))
  if (is.null(val_col)) {
    missing <- c(missing, "value_printed")
  }
  en_col <- .diga_first_present(raw, c("line_en", "territory", "label"))
  fr_col <- .diga_first_present(raw, c("line_fr", "label_fr"))
  if (is.null(en_col) && is.null(fr_col)) {
    missing <- c(missing, "line_en")
  }
  if (length(missing) > 0L) {
    cli::cli_abort(
      c(
        "Missing required long-format dig-a column{?s} in {.path {path}}:",
        x = "Missing: {.field {missing}}."
      ),
      class = "whep_diga_missing_columns"
    )
  }

  n <- nrow(raw)
  ref_col <- .diga_first_present(raw, c("ref", "_ref"))
  diga_ref <- .diga_opt_col(raw, ref_col, n)
  slug <- .diga_infer_slug(source_slug, diga_ref, path)

  if (n == 0L) {
    return(.diga_output_proto())
  }

  terr_en <- .diga_opt_col(raw, en_col, n)
  terr_fr <- .diga_opt_col(raw, fr_col, n)
  terr_raw <- dplyr::if_else(
    !is.na(terr_en) & nzchar(trimws(terr_en)),
    terr_en,
    terr_fr
  )

  item_vec <- if (!is.null(crop)) {
    rep(crop, n)
  } else {
    .diga_clean_str(.diga_opt_col(raw, "crop", n))
  }

  per <- .diga_parse_period(raw[["period"]])
  parsed <- .diga_parse_values(raw[[val_col]])

  fig_keys <- .diga_clean_str(.diga_opt_col(raw, "keys_on_figure", n))
  fn_keys <- dplyr::coalesce(fig_keys, parsed$footnote_keys)

  tibble::tibble(
    territory = .diga_clean_territory(terr_raw),
    territory_raw = .diga_clean_str(terr_raw),
    territory_fr = .diga_clean_str(terr_fr),
    region = .diga_clean_str(.diga_opt_col(raw, "region", n)),
    item = item_vec,
    period = per$period,
    year = per$year,
    year_start = per$year_start,
    year_end = per$year_end,
    period_type = per$period_type,
    variable = .diga_norm_variable(raw[["variable"]]),
    value = parsed$value,
    value_raw = parsed$value_raw,
    value_status = parsed$value_status,
    unit = .diga_clean_str(.diga_opt_col(raw, "unit", n)),
    footnote_keys = fn_keys,
    source_slug = rep(slug, n),
    source_file = rep(basename(path), n),
    diga_ref = .diga_clean_str(diga_ref)
  )
}

# -- Wide format parser (e.g. fao-crops-1949/p56_crops.csv) --------------------

.diga_parse_wide <- function(raw, path, source_slug, crop) {
  en_col <- .diga_first_present(raw, c("label", "territory", "line_en"))
  fr_col <- .diga_first_present(raw, c("label_fr", "line_fr"))
  meas_cols <- .diga_wide_measure_cols(names(raw))

  missing <- character(0L)
  if (is.null(en_col) && is.null(fr_col)) {
    missing <- c(missing, "label")
  }
  if (length(meas_cols) == 0L) {
    missing <- c(missing, "<measure>_<year>")
  }
  if (length(missing) > 0L) {
    cli::cli_abort(
      c(
        "Missing required wide-format dig-a column{?s} in {.path {path}}:",
        x = "Missing: {.field {missing}}."
      ),
      class = "whep_diga_missing_columns"
    )
  }

  n <- nrow(raw)
  ref_col <- .diga_first_present(raw, c("_ref", "ref"))
  row_refs <- .diga_opt_col(raw, ref_col, n)
  slug <- .diga_infer_slug(source_slug, row_refs, path)

  if (n == 0L) {
    return(.diga_output_proto())
  }

  col_meta <- .diga_parse_wide_cols(meas_cols)
  head_meta <- .diga_read_head_meta(path, unique(col_meta$variable))

  terr_en <- .diga_opt_col(raw, en_col, n)
  terr_fr <- .diga_opt_col(raw, fr_col, n)
  terr_raw <- dplyr::if_else(
    !is.na(terr_en) & nzchar(trimws(terr_en)),
    terr_en,
    terr_fr
  )

  row_item <- if (!is.null(crop)) {
    rep(crop, n)
  } else if (rlang::has_name(raw, "crop")) {
    .diga_clean_str(raw[["crop"]])
  } else {
    rep(head_meta$item, n)
  }

  row_tbl <- tibble::tibble(
    .diga_row_id = seq_len(n),
    .diga_row_ref = .diga_clean_str(row_refs),
    territory = .diga_clean_territory(terr_raw),
    territory_raw = .diga_clean_str(terr_raw),
    territory_fr = .diga_clean_str(terr_fr),
    region = .diga_clean_str(.diga_opt_col(raw, "region", n)),
    item = row_item
  )

  meas_tbl <- dplyr::bind_cols(
    tibble::tibble(.diga_row_id = seq_len(n)),
    dplyr::select(raw, dplyr::all_of(meas_cols))
  ) |>
    tidyr::pivot_longer(
      cols = dplyr::all_of(meas_cols),
      names_to = ".diga_raw_col",
      values_to = ".diga_val_raw"
    ) |>
    dplyr::left_join(col_meta, by = ".diga_raw_col") |>
    dplyr::left_join(row_tbl, by = ".diga_row_id")

  per <- .diga_parse_period(meas_tbl[[".diga_period"]])
  parsed <- .diga_parse_values(meas_tbl[[".diga_val_raw"]])

  unit_from_head <- if (length(head_meta$units) > 0L) {
    unname(head_meta$units[meas_tbl[["variable"]]])
  } else {
    rep(NA_character_, nrow(meas_tbl))
  }
  unit_vec <- dplyr::coalesce(meas_tbl[[".diga_unit_col"]], unit_from_head)

  diga_ref <- dplyr::if_else(
    !is.na(meas_tbl[[".diga_row_ref"]]),
    paste0(meas_tbl[[".diga_row_ref"]], "/", meas_tbl[[".diga_raw_col"]]),
    NA_character_
  )

  tibble::tibble(
    territory = meas_tbl[["territory"]],
    territory_raw = meas_tbl[["territory_raw"]],
    territory_fr = meas_tbl[["territory_fr"]],
    region = meas_tbl[["region"]],
    item = meas_tbl[["item"]],
    period = per$period,
    year = per$year,
    year_start = per$year_start,
    year_end = per$year_end,
    period_type = per$period_type,
    variable = meas_tbl[["variable"]],
    value = parsed$value,
    value_raw = parsed$value_raw,
    value_status = parsed$value_status,
    unit = .diga_clean_str(unit_vec),
    footnote_keys = parsed$footnote_keys,
    source_slug = rep(slug, nrow(meas_tbl)),
    source_file = rep(basename(path), nrow(meas_tbl)),
    diga_ref = diga_ref
  )
}

.diga_wide_measure_cols <- function(nms) {
  rx <- "^[a-z][a-z0-9]*_[0-9]{4}(?:_[0-9]{2,4})?(?:_[a-z0-9]+)?$"
  nms[stringr::str_detect(nms, rx)]
}

.diga_parse_wide_cols <- function(cols) {
  rx <- "^([a-z][a-z0-9]*)_([0-9]{4}(?:_[0-9]{2,4})?)(?:_([a-z0-9]+))?$"
  m <- stringr::str_match(cols, rx)
  raw_per <- stringr::str_replace_all(m[, 3L], "_", "-")
  unit_col <- dplyr::if_else(nzchar(m[, 4L]), m[, 4L], NA_character_)
  tibble::tibble(
    .diga_raw_col = cols,
    variable = .diga_norm_variable(m[, 2L]),
    .diga_period = raw_per,
    .diga_unit_col = unit_col
  )
}

.diga_read_head_meta <- function(path, var_order) {
  empty <- list(item = NA_character_, units = character(0L))
  fn <- basename(path)
  page_prefix <- stringr::str_extract(fn, "^p[0-9]+(?=_)")
  if (is.na(page_prefix)) {
    return(empty)
  }
  head_path <- file.path(dirname(path), paste0(page_prefix, "_head.csv"))
  if (!file.exists(head_path)) {
    return(empty)
  }

  head_df <- tryCatch(
    readr::read_csv(
      head_path,
      col_types = readr::cols(.default = readr::col_character()),
      na = character(),
      show_col_types = FALSE,
      progress = FALSE
    ),
    error = \(e) NULL
  )
  if (is.null(head_df) || !rlang::has_name(head_df, "text")) {
    return(empty)
  }

  lines <- stringr::str_squish(head_df[["text"]])
  sec <- .diga_select_head_section(lines, path = path, page = page_prefix)
  if (is.null(sec)) {
    return(empty)
  }

  list(
    item = .diga_extract_head_item(sec[[1L]]),
    units = .diga_extract_head_units(sec, var_order = var_order)
  )
}

.diga_select_head_section <- function(lines, path, page) {
  tbl_rx <- "^TABLE\\s+-?([0-9]+[A-Za-z]?)\\."
  tbl_idx <- which(stringr::str_detect(lines, tbl_rx))
  if (length(tbl_idx) == 0L) {
    return(NULL)
  }

  tbl_ids <- tolower(stringr::str_match(lines[tbl_idx], tbl_rx)[, 2L])
  pos <- if (length(tbl_idx) == 1L) {
    1L
  } else {
    file_tid <- tolower(
      stringr::str_match(
        basename(path),
        stringr::regex(
          "^p[0-9]+_t([0-9]+[a-z]?)\\.csv$",
          ignore_case = TRUE
        )
      )[, 2L]
    )
    if (!is.na(file_tid)) {
      hit <- which(tbl_ids == file_tid)
      if (length(hit) == 1L) hit else NA_integer_
    } else {
      .diga_unclaimed_table_idx(path, page = page, tbl_ids = tbl_ids)
    }
  }

  if (is.na(pos)) {
    return(NULL)
  }
  end_idx <- if (pos < length(tbl_idx)) {
    tbl_idx[pos + 1L] - 1L
  } else {
    length(lines)
  }
  lines[tbl_idx[pos]:end_idx]
}

.diga_unclaimed_table_idx <- function(path, page, tbl_ids) {
  sibs <- list.files(
    dirname(path),
    pattern = paste0("^", page, "_.*\\.csv$"),
    full.names = FALSE
  )
  is_sidecar <- stringr::str_detect(
    sibs,
    stringr::regex(.diga_sidecar_rx(), ignore_case = TRUE)
  )
  crop_sibs <- sibs[!is_sidecar]
  tid_rx <- stringr::regex(
    "^p[0-9]+_t([0-9]+[a-z]?)\\.csv$",
    ignore_case = TRUE
  )
  sib_tids <- tolower(stringr::str_match(crop_sibs, tid_rx)[, 2L])
  unkeyed <- crop_sibs[is.na(sib_tids)]
  claimed <- stats::na.omit(sib_tids)
  unclaimed <- which(!(tbl_ids %in% claimed))
  if (
    length(unkeyed) == 1L &&
      identical(unkeyed, basename(path)) &&
      length(unclaimed) == 1L
  ) {
    return(unclaimed)
  }
  NA_integer_
}

.diga_extract_head_item <- function(tbl_line) {
  item <- tbl_line |>
    stringr::str_replace(
      stringr::regex("\\s*\\|\\s*TABLEAU\\b.*$", ignore_case = TRUE),
      ""
    ) |>
    stringr::str_replace("^TABLE\\s+-?[0-9]+[A-Za-z]?\\.\\s*-\\s*", "") |>
    stringr::str_replace(
      stringr::regex(
        "\\s*\\((?:continued|concluded)\\)\\s*$",
        ignore_case = TRUE
      ),
      ""
    ) |>
    stringr::str_squish() |>
    tolower()
  if (!nzchar(item)) NA_character_ else item
}

.diga_extract_head_units <- function(sec_lines, var_order) {
  unit_lines <- sec_lines[stringr::str_detect(sec_lines, "^\\(\\s*[.:]")]
  if (length(unit_lines) == 0L || length(var_order) == 0L) {
    return(character(0L))
  }
  parts <- unlist(stringr::str_split(unit_lines, "\\|"), use.names = FALSE) |>
    stringr::str_replace_all("[()]", "") |>
    stringr::str_replace_all("^\\s*(?:[.:]\\s*)+|(?:\\s*[.:])+\\s*$", "") |>
    stringr::str_squish()
  parts <- parts[nzchar(parts)]
  if (length(parts) == 0L) {
    return(character(0L))
  }
  if (length(parts) == length(var_order)) {
    return(stats::setNames(parts, var_order))
  }
  dim_vars <- c("area", "area_planted", "area_harvested", "yield")
  if (length(parts) == 1L && !any(var_order %in% dim_vars)) {
    return(stats::setNames(rep(parts, length(var_order)), var_order))
  }
  if (
    length(parts) == 2L &&
      identical(var_order, c("area_planted", "area_harvested", "production")) &&
      stringr::str_detect(
        parts[[1L]],
        stringr::regex("hectare|ha\\b", ignore_case = TRUE)
      )
  ) {
    return(stats::setNames(c(parts[[1L]], parts[[1L]], parts[[2L]]), var_order))
  }
  character(0L)
}

# -- Normalization & parsing helpers -------------------------------------------

.diga_first_present <- function(df, candidates) {
  hit <- candidates[rlang::has_name(df, candidates)]
  if (length(hit) == 0L) NULL else hit[[1L]]
}

.diga_opt_col <- function(df, col, n) {
  if (is.null(col) || !rlang::has_name(df, col)) {
    return(rep(NA_character_, n))
  }
  as.character(df[[col]])
}

.diga_clean_str <- function(x) {
  out <- stringr::str_squish(as.character(x))
  dplyr::if_else(!is.na(out) & nzchar(out), out, NA_character_)
}

.diga_norm_variable <- function(x) {
  v <- tolower(stringr::str_squish(as.character(x)))
  v <- stringr::str_replace_all(v, "[^a-z0-9]+", "_")
  v <- stringr::str_replace_all(v, "^_|_$", "")
  mapped <- dplyr::case_when(
    v %in% c("area", "sup", "superficie") ~ "area",
    v %in% c("prod", "production") ~ "production",
    v %in% c("yield", "rend", "rendement") ~ "yield",
    v == "planted" ~ "area_planted",
    v == "harvested" ~ "area_harvested",
    !nzchar(v) ~ NA_character_,
    .default = v
  )
  mapped
}

.diga_clean_territory <- function(x) {
  s <- .diga_clean_str(x)
  lead_rx <- "^(?:(?:[a-z]|[0-9]+|\\*+|\u00a7|\u2020)\\)\\s+)+"
  trail_rx <- "(?:\\s+(?:[a-z]|[0-9]+|\\*+|\u00a7|\u2020)\\))+$"

  stripped <- s |>
    stringr::str_replace(lead_rx, "") |>
    stringr::str_replace(trail_rx, "") |>
    stringr::str_squish()

  # Keep original token when stripping leaves empty text (e.g. bare sub-row
  # markers like "b)" or "d)" in IIA tables).
  dplyr::if_else(!is.na(stripped) & nzchar(stripped), stripped, s)
}

.diga_parse_period <- function(x) {
  raw <- stringr::str_squish(as.character(x))
  # Collapse whitespace around hyphens and slashes introduced by line wraps
  # in printed table headers (e.g. "1928-\n1932" -> "1928-1932").
  norm <- raw |>
    stringr::str_replace_all("\\s*-\\s*", "-") |>
    stringr::str_replace_all("\\s*/\\s*", "/")
  norm <- dplyr::if_else(!is.na(norm) & nzchar(norm), norm, NA_character_)

  n <- length(norm)
  year <- rep(NA_integer_, n)
  year_start <- rep(NA_integer_, n)
  year_end <- rep(NA_integer_, n)
  period_type <- rep(NA_character_, n)

  # 1. Single calendar year: "1938"
  is_single <- !is.na(norm) & stringr::str_detect(norm, "^[0-9]{4}$")
  if (any(is_single)) {
    yr <- as.integer(norm[is_single])
    year[is_single] <- yr
    year_start[is_single] <- yr
    year_end[is_single] <- yr
    period_type[is_single] <- "single_year"
  }

  # 2. Range with hyphen: "1928-1932", "1934-38", "1933-34"
  is_range <- !is.na(norm) &
    !is_single &
    stringr::str_detect(norm, "^[0-9]{4}-(?:[0-9]{2}|[0-9]{4})$")
  if (any(is_range)) {
    m <- stringr::str_match(
      norm[is_range],
      "^([0-9]{4})-([0-9]{2}|[0-9]{4})$"
    )
    ys <- as.integer(m[, 2L])
    ye <- .diga_expand_end_year(ys, m[, 3L])
    year_start[is_range] <- ys
    year_end[is_range] <- ye
    period_type[is_range] <- dplyr::if_else(
      ye == ys + 1L,
      "split_year",
      "multi_year"
    )
  }

  # 3. Multi-season average with slash: "1928-29/1932-33"
  slash_rx <- paste0(
    "^[0-9]{4}(?:-(?:[0-9]{2}|[0-9]{4}))?/",
    "[0-9]{4}(?:-(?:[0-9]{2}|[0-9]{4}))?$"
  )
  slash_match_rx <- paste0(
    "^([0-9]{4})(?:-(?:[0-9]{2}|[0-9]{4}))?/",
    "([0-9]{4})(?:-([0-9]{2}|[0-9]{4}))?$"
  )
  is_slash <- !is.na(norm) &
    !is_single &
    !is_range &
    stringr::str_detect(norm, slash_rx)
  if (any(is_slash)) {
    m <- stringr::str_match(norm[is_slash], slash_match_rx)
    ys <- as.integer(m[, 2L])
    y2_base <- as.integer(m[, 3L])
    has_sub <- !is.na(m[, 4L]) & nzchar(m[, 4L])
    ye <- dplyr::if_else(
      has_sub,
      .diga_expand_end_year(y2_base, dplyr::coalesce(m[, 4L], "")),
      y2_base
    )
    year_start[is_slash] <- ys
    year_end[is_slash] <- ye
    period_type[is_slash] <- "multi_year"
  }

  list(
    period = norm,
    year = year,
    year_start = year_start,
    year_end = year_end,
    period_type = period_type
  )
}

.diga_expand_end_year <- function(start_yr, end_tok) {
  is_4 <- !is.na(end_tok) & stringr::str_detect(end_tok, "^[0-9]{4}$")
  is_2 <- !is.na(end_tok) & stringr::str_detect(end_tok, "^[0-9]{2}$")
  end_num <- suppressWarnings(as.integer(end_tok))
  start_int <- as.integer(start_yr)
  century <- (start_int %/% 100L) * 100L
  cand <- century + end_num
  cand <- dplyr::if_else(cand < start_int, cand + 100L, cand)
  dplyr::case_when(
    is_4 ~ end_num,
    is_2 ~ cand,
    .default = NA_integer_
  )
}

.diga_parse_values <- function(x) {
  raw <- stringr::str_squish(as.character(x))
  raw_out <- dplyr::if_else(!is.na(raw) & nzchar(raw), raw, NA_character_)
  n <- length(raw_out)

  val <- rep(NA_real_, n)
  status <- rep("unparsed", n)
  fn_keys <- rep(NA_character_, n)

  is_blank <- is.na(raw_out)
  status[is_blank] <- "blank"

  is_nil <- !is_blank &
    stringr::str_detect(raw_out, "^[-\u2013\u2014]+$")
  status[is_nil] <- "nil"

  is_miss <- !is_blank &
    !is_nil &
    stringr::str_detect(raw_out, "^\\.{2,}$")
  status[is_miss] <- "missing"

  is_braced <- !is_blank &
    !is_nil &
    !is_miss &
    stringr::str_detect(raw_out, "[{}]")
  status[is_braced] <- "braced"

  todo <- which(!is_blank & !is_nil & !is_miss & !is_braced)
  if (length(todo) == 0L) {
    return(list(
      value = val,
      value_raw = raw_out,
      value_status = status,
      footnote_keys = fn_keys
    ))
  }

  work <- raw_out[todo]

  # Extract leading footnote marks such as "12) 7", "5) * 1", "1, 2) 50".
  fn_rx <- "^((?:[0-9a-zA-Z]+(?:\\s*,\\s*[0-9a-zA-Z]+)*\\)\\s*)+)(.*)$"
  has_fn <- stringr::str_detect(work, fn_rx)
  if (any(has_fn)) {
    m <- stringr::str_match(work[has_fn], fn_rx)
    fn_keys[todo[has_fn]] <- stringr::str_squish(m[, 2L])
    work[has_fn] <- stringr::str_squish(m[, 3L])
  }

  # Detect provisional/unofficial asterisk before or inside parentheses
  # (e.g. "* 10", "5) * 1", "(* 429)").
  has_star <- stringr::str_detect(work, "^\\*\\s*|\\s*\\*$")
  if (any(has_star)) {
    work[has_star] <- work[has_star] |>
      stringr::str_replace("^\\*\\s*", "") |>
      stringr::str_replace("\\s*\\*$", "") |>
      stringr::str_squish()
  }

  # Detect outer parentheses such as "(35.834)", "(0.6)", or "(* 429)".
  has_paren <- stringr::str_detect(work, "^\\(.*\\)$")
  if (any(has_paren)) {
    work[has_paren] <- work[has_paren] |>
      stringr::str_replace("^\\(", "") |>
      stringr::str_replace("\\)$", "") |>
      stringr::str_squish()
    inner_star <- has_paren & stringr::str_detect(work, "^\\*\\s*|\\s*\\*$")
    if (any(inner_star)) {
      has_star[inner_star] <- TRUE
      work[inner_star] <- work[inner_star] |>
        stringr::str_replace("^\\*\\s*", "") |>
        stringr::str_replace("\\s*\\*$", "") |>
        stringr::str_squish()
    }
  }

  # Damaged print or incomplete decimal (e.g. "6??", "(15, )").
  is_unc <- stringr::str_detect(work, "\\?") |
    stringr::str_detect(work, "[0-9][.,]\\s*$")
  status[todo[is_unc]] <- "uncertain"

  num_idx <- which(!is_unc)
  if (length(num_idx) > 0L) {
    nums <- vapply(work[num_idx], .diga_parse_one_num, numeric(1L))
    ok <- !is.na(nums)
    ok_pos <- todo[num_idx[ok]]
    val[ok_pos] <- nums[ok]
    status[ok_pos] <- dplyr::case_when(
      has_star[num_idx[ok]] ~ "provisional",
      has_paren[num_idx[ok]] ~ "parenthesized",
      .default = "reported"
    )
  }

  list(
    value = val,
    value_raw = raw_out,
    value_status = status,
    footnote_keys = fn_keys
  )
}

.diga_parse_one_num <- function(s) {
  if (is.na(s) || !nzchar(s)) {
    return(NA_real_)
  }
  # Space as thousands separator: "4 800", "1 353", "12 345.6"
  if (stringr::str_detect(s, "^[0-9]{1,3}(?: [0-9]{3})+(?:[.,][0-9]+)?$")) {
    s <- stringr::str_replace_all(s, " ", "")
  }
  if (stringr::str_detect(s, " ")) {
    return(NA_real_)
  }

  has_dot <- stringr::str_detect(s, "\\.")
  has_com <- stringr::str_detect(s, ",")

  if (has_dot && has_com) {
    if (stringr::str_detect(s, "^[0-9]{1,3}(?:\\.[0-9]{3})+,[0-9]+$")) {
      clean <- s |>
        stringr::str_replace_all("\\.", "") |>
        stringr::str_replace(",", ".")
      return(as.numeric(clean))
    }
    if (stringr::str_detect(s, "^[0-9]{1,3}(?:,[0-9]{3})+\\.[0-9]+$")) {
      clean <- stringr::str_replace_all(s, ",", "")
      return(as.numeric(clean))
    }
    return(NA_real_)
  }

  if (has_com) {
    if (stringr::str_detect(s, "^[1-9][0-9]{0,2}(?:,[0-9]{3})+$")) {
      return(as.numeric(stringr::str_replace_all(s, ",", "")))
    }
    if (stringr::str_detect(s, "^[0-9]+,[0-9]+$")) {
      return(as.numeric(stringr::str_replace(s, ",", ".")))
    }
    return(NA_real_)
  }

  if (has_dot) {
    if (stringr::str_detect(s, "^[1-9][0-9]{0,2}(?:\\.[0-9]{3})+$")) {
      return(as.numeric(stringr::str_replace_all(s, "\\.", "")))
    }
    if (stringr::str_detect(s, "^[0-9]+\\.[0-9]+$")) {
      return(as.numeric(s))
    }
    return(NA_real_)
  }

  if (stringr::str_detect(s, "^[0-9]+$")) {
    return(as.numeric(s))
  }
  NA_real_
}

.diga_infer_slug <- function(source_slug, refs, path) {
  if (!is.null(source_slug)) {
    return(source_slug)
  }
  valid_refs <- refs[!is.na(refs) & stringr::str_detect(refs, "/")]
  if (length(valid_refs) > 0L) {
    slug <- stringr::str_extract(valid_refs[[1L]], "^[^/]+")
    if (!is.na(slug) && nzchar(slug)) {
      return(slug)
    }
  }
  fn <- basename(path)
  if (stringr::str_detect(fn, "^p[0-9]+_")) {
    parent <- basename(dirname(path))
    if (nzchar(parent) && !identical(parent, ".")) {
      return(parent)
    }
  }
  tools::file_path_sans_ext(fn)
}

# -- Polity resolution & schema finalization -----------------------------------

.diga_resolve_polities <- function(tbl, polity_source) {
  n <- nrow(tbl)
  if (n == 0L) {
    return(character(0L))
  }
  keys <- tibble::tibble(
    territory = tbl[["territory"]],
    year = tbl[["year"]]
  )
  uniq <- dplyr::distinct(keys)
  uniq_pol <- rep(NA_character_, nrow(uniq))

  can_try <- !is.na(uniq[["territory"]]) &
    nzchar(uniq[["territory"]]) &
    !is.na(uniq[["year"]])
  if (any(can_try)) {
    uniq_pol[can_try] <- resolve_polity_label(
      label = uniq[["territory"]][can_try],
      source = polity_source,
      year = uniq[["year"]][can_try],
      back_cast = FALSE
    )
  }

  key_str <- paste0(
    dplyr::coalesce(keys[["territory"]], "<NA>"),
    "\r",
    dplyr::coalesce(as.character(keys[["year"]]), "<NA>")
  )
  uniq_str <- paste0(
    dplyr::coalesce(uniq[["territory"]], "<NA>"),
    "\r",
    dplyr::coalesce(as.character(uniq[["year"]]), "<NA>")
  )
  uniq_pol[match(key_str, uniq_str)]
}

.diga_output_proto <- function() {
  tibble::tibble(
    territory = character(0L),
    territory_raw = character(0L),
    territory_fr = character(0L),
    region = character(0L),
    item = character(0L),
    period = character(0L),
    year = integer(0L),
    year_start = integer(0L),
    year_end = integer(0L),
    period_type = character(0L),
    variable = character(0L),
    value = numeric(0L),
    value_raw = character(0L),
    value_status = character(0L),
    unit = character(0L),
    footnote_keys = character(0L),
    source_slug = character(0L),
    source_file = character(0L),
    diga_ref = character(0L)
  )
}

.diga_finalize_tbl <- function(tbl, resolve_polity, polity_source) {
  out <- ensure_columns(tbl, .diga_output_proto())
  if (isTRUE(resolve_polity)) {
    pol_vec <- .diga_resolve_polities(out, polity_source = polity_source)
    out <- dplyr::bind_cols(tibble::tibble(polity_code = pol_vec), out)
  }
  out
}
