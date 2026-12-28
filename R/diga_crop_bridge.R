# Bridge table reader and mapper from dig-a historical crop slugs onto WHEP
# primary production and CBS item codes.
#
# Pure mechanical lookup bridge: maps each dig-a crop slug (optionally scoped
# by publication `source_slug`) to its documented `item_prod_code` and
# `item_cbs_code` from `whep::items_prod_full` while recording `mapping_type`
# ("exact", "aggregate", "unmapped") and an explicit `basis_note` without
# applying any hidden conversion factors.

#' Read the dig-a crop-to-WHEP item bridge table
#'
#' @description
#' Reads the packaged concordance table
#' `inst/extdata/harmonization/diga_crop_bridge.csv` (or a user-supplied CSV at
#' `path`) mapping `dig-a` historical crop slugs (from `iia-1938-39` and
#' `fao-crops-1949`) onto WHEP [items_prod_full] primary production
#' (`item_prod_code`) and commodity balance sheet (`item_cbs_code`) codes.
#'
#' Entries with `source_slug = NA_character_` apply across all `dig-a`
#' publications, whereas entries carrying a non-missing `source_slug` (such as
#' `"fao-crops-1949"` for Table 12 inline codes `"m"`, `"s"`, and `"t"`) are
#' scoped to that publication so ambiguous short codes never leak across books.
#'
#' The table is a pure mechanical lookup bridge: it never applies unit or basis
#' conversions (such as paddy-to-milled rice, in-shell-to-shelled groundnut,
#' dried-to-fresh fruit, or wine-to-grape equivalents). Basis distinctions and
#' partial/composite scopes are documented explicitly in `mapping_type` and
#' `basis_note`.
#'
#' @param path Optional character scalar giving a custom CSV path. When `NULL`
#'   (default), reads `inst/extdata/harmonization/diga_crop_bridge.csv` from
#'   the installed `whep` package. Custom CSVs may omit `source_slug`, in which
#'   case all rows are treated as unscoped (`NA_character_`).
#' @param source_slug Optional character scalar naming a `dig-a` publication
#'   slug (e.g. `"iia-1938-39"`, `"fao-crops-1949"`). When `NULL` (default),
#'   returns the full concordance table with unique `(diga_crop, source_slug)`
#'   keys. When supplied, resolves scoped entries for that publication together
#'   with unscoped defaults (scoped rows taking precedence), returning one
#'   unique row per `diga_crop`.
#'
#' @return A tibble with columns:
#'   - `diga_crop`: character crop slug (non-missing; unique per
#'     `(diga_crop, source_slug)`, and strictly unique when `source_slug` is
#'     supplied).
#'   - `source_slug`: character `dig-a` publication scope, or `NA_character_`
#'     for unscoped entries valid across publications.
#'   - `item_prod_code`: integer WHEP primary production item code from
#'     [items_prod_full], or `NA_integer_` when unmapped or composite with no
#'     single code.
#'   - `item_cbs_code`: integer WHEP commodity balance sheet item code from
#'     [items_prod_full], or `NA_integer_` when unmapped.
#'   - `item_prod_name`: character canonical name from [items_prod_full], or
#'     `NA_character_` when unmapped.
#'   - `mapping_type`: character mapping classification: `"exact"`,
#'     `"aggregate"`, or `"unmapped"`.
#'   - `basis_note`: character note recording the source table, physical basis,
#'     area-overlap caveats, or reason for unmapped/aggregate status.
#'
#' @seealso [map_diga_crops_to_items()], [read_diga_crop_export()],
#'   [read_diga_exports_dir()], [items_prod_full].
#' @export
#'
#' @examples
#' bridge <- read_diga_crop_bridge()
#' bridge
#'
#' fao_bridge <- read_diga_crop_bridge(source_slug = "fao-crops-1949")
#' fao_bridge
read_diga_crop_bridge <- function(path = NULL, source_slug = NULL) {
  .dcb_validate_source_slug(source_slug)
  resolved <- if (is.null(path)) {
    .dcb_default_path()
  } else {
    .dcb_validate_path(path)
  }

  raw <- readr::read_csv(
    resolved,
    col_types = readr::cols(.default = readr::col_character()),
    na = c("", "NA"),
    trim_ws = TRUE,
    show_col_types = FALSE,
    progress = FALSE
  )

  br <- .dcb_validate_bridge(raw, require_name = TRUE)
  if (is.null(source_slug)) {
    return(br)
  }
  .dcb_filter_bridge_source(br, source_slug)
}

#' Map dig-a crop slugs onto WHEP item codes
#'
#' @description
#' Joins `item_prod_code`, `item_cbs_code`, `mapping_type`, and `basis_note`
#' from the `dig-a` crop bridge onto a tibble returned by
#' [read_diga_crop_export()], [read_diga_exports_dir()], or a compatible raw
#' `dig-a` crop table.
#'
#' Publication-scoped bridge entries (such as `"m"`, `"s"`, and `"t"` for
#' `"fao-crops-1949"` Table 12) are matched first against `source_slug` (either
#' passed explicitly or read per row from `data$source_slug`), falling back to
#' unscoped bridge rows (`source_slug = NA_character_`) only when no scoped
#' entry matches. A scoped override takes precedence even when it maps a crop
#' to `"unmapped"`.
#'
#' All input rows are preserved: crops absent from `bridge`, missing crop
#' values, and explicitly unmapped slugs (such as `"mulberry"`, `"raisins"`,
#' and `"figs: production"`) retain `NA_integer_` codes and
#' `mapping_type == "unmapped"` rather than being dropped. No unit or
#' mass-basis conversions are applied. Attach human-readable item names
#' downstream with [add_item_prod_name()] or [add_item_cbs_name()].
#'
#' @param data A data frame or tibble containing a `dig-a` crop slug column
#'   (typically output from [read_diga_crop_export()] or
#'   [read_diga_exports_dir()]).
#' @param bridge Optional data frame overriding the default bridge table from
#'   [read_diga_crop_bridge()]. Must contain columns `diga_crop`,
#'   `item_prod_code`, `item_cbs_code`, `mapping_type`, and `basis_note`
#'   (optionally `source_slug`), and pass the same key-uniqueness and
#'   [items_prod_full] foreign-key checks.
#' @param crop_col Optional character scalar naming the crop-slug column in
#'   `data`. When `NULL` (default), resolves unambiguously to `"item"` (the
#'   schema returned by [read_diga_crop_export()] and
#'   [read_diga_exports_dir()]) or `"crop"` (raw `dig-a` long CSVs), aborting
#'   if neither or both columns are present.
#' @param source_slug Optional character scalar forcing a publication scope
#'   (e.g. `"fao-crops-1949"`) for every row of `data`. When `NULL` (default),
#'   uses `data$source_slug` per row when present, or unscoped matching only
#'   when `data` has no `source_slug` column.
#'
#' @return A tibble with the same number of rows as `data` and four appended
#'   columns: `item_prod_code` (`integer`), `item_cbs_code` (`integer`),
#'   `mapping_type` (`character`), and `basis_note` (`character`).
#'
#' @seealso [read_diga_crop_bridge()], [read_diga_crop_export()],
#'   [read_diga_exports_dir()], [add_item_prod_name()], [add_item_cbs_name()].
#' @export
#'
#' @examples
#' obs <- tibble::tibble(
#'   polity_code = c("ALB-1913-2025", "JPN-1895-1945"),
#'   item = c("maize", "mulberry"),
#'   year = c(1938L, 1938L),
#'   variable = c("area", "production"),
#'   value = c(93, 208)
#' )
#' map_diga_crops_to_items(obs)
map_diga_crops_to_items <- function(
  data,
  bridge = NULL,
  crop_col = NULL,
  source_slug = NULL
) {
  .dcb_validate_data(data)
  col <- .dcb_resolve_crop_col(data, crop_col)
  .dcb_assert_no_out_cols(data)
  .dcb_validate_source_slug(source_slug)

  br <- if (is.null(bridge)) {
    read_diga_crop_bridge()
  } else {
    .dcb_validate_bridge(bridge, require_name = FALSE)
  }

  br_norm <- br |>
    dplyr::mutate(
      .dcb_key = .dcb_norm_crop_key(.data$diga_crop),
      .dcb_src = .dcb_norm_crop_key(.data$source_slug)
    )

  br_scoped <- br_norm |>
    dplyr::filter(!is.na(.data$.dcb_src)) |>
    dplyr::transmute(
      .dcb_key = .data$.dcb_key,
      .dcb_src = .data$.dcb_src,
      .dcb_hit_sc = TRUE,
      .dcb_prod_sc = .data$item_prod_code,
      .dcb_cbs_sc = .data$item_cbs_code,
      .dcb_type_sc = .data$mapping_type,
      .dcb_note_sc = .data$basis_note
    )

  br_global <- br_norm |>
    dplyr::filter(is.na(.data$.dcb_src)) |>
    dplyr::transmute(
      .dcb_key = .data$.dcb_key,
      .dcb_prod_gl = .data$item_prod_code,
      .dcb_cbs_gl = .data$item_cbs_code,
      .dcb_type_gl = .data$mapping_type,
      .dcb_note_gl = .data$basis_note
    )

  src_vec <- .dcb_resolve_data_source(data, source_slug)

  tibble::as_tibble(data) |>
    dplyr::mutate(
      .dcb_key = .dcb_norm_crop_key(.data[[col]]),
      .dcb_src = src_vec
    ) |>
    dplyr::left_join(
      br_scoped,
      by = c(".dcb_key", ".dcb_src"),
      relationship = "many-to-one",
      na_matches = "never"
    ) |>
    dplyr::left_join(
      br_global,
      by = ".dcb_key",
      relationship = "many-to-one",
      na_matches = "never"
    ) |>
    dplyr::mutate(
      .dcb_use_sc = !is.na(.data$.dcb_hit_sc),
      item_prod_code = dplyr::if_else(
        .data$.dcb_use_sc,
        .data$.dcb_prod_sc,
        .data$.dcb_prod_gl
      ),
      item_cbs_code = dplyr::if_else(
        .data$.dcb_use_sc,
        .data$.dcb_cbs_sc,
        .data$.dcb_cbs_gl
      ),
      mapping_type = dplyr::coalesce(
        dplyr::if_else(
          .data$.dcb_use_sc,
          .data$.dcb_type_sc,
          .data$.dcb_type_gl
        ),
        "unmapped"
      ),
      basis_note = dplyr::if_else(
        .data$.dcb_use_sc,
        .data$.dcb_note_sc,
        .data$.dcb_note_gl
      )
    ) |>
    dplyr::select(
      -c(
        ".dcb_key",
        ".dcb_src",
        ".dcb_hit_sc",
        ".dcb_use_sc",
        ".dcb_prod_sc",
        ".dcb_cbs_sc",
        ".dcb_type_sc",
        ".dcb_note_sc",
        ".dcb_prod_gl",
        ".dcb_cbs_gl",
        ".dcb_type_gl",
        ".dcb_note_gl"
      )
    )
}

# -- Private validation and normalization helpers ------------------------------

.dcb_mapping_types <- function() {
  c("exact", "aggregate", "unmapped")
}

.dcb_default_path <- function() {
  path <- system.file(
    "extdata",
    "harmonization",
    "diga_crop_bridge.csv",
    package = "whep"
  )
  if (!nzchar(path) || !file.exists(path)) {
    cli::cli_abort(
      "Package file {.file diga_crop_bridge.csv} is missing.",
      class = "whep_diga_bridge_missing_file"
    )
  }
  path
}

.dcb_validate_path <- function(path) {
  if (
    !is.character(path) ||
      length(path) != 1L ||
      is.na(path) ||
      !nzchar(path)
  ) {
    cli::cli_abort(
      "{.arg path} must be a non-empty character scalar or {.val NULL}.",
      class = "whep_diga_bridge_invalid_path"
    )
  }
  if (!file.exists(path) || dir.exists(path)) {
    cli::cli_abort(
      "dig-a crop bridge file does not exist: {.path {path}}.",
      class = "whep_diga_bridge_missing_file"
    )
  }
  path
}

.dcb_validate_source_slug <- function(source_slug) {
  if (is.null(source_slug)) {
    return(invisible(NULL))
  }
  if (
    !is.character(source_slug) ||
      length(source_slug) != 1L ||
      is.na(source_slug) ||
      !nzchar(trimws(source_slug))
  ) {
    cli::cli_abort(
      paste(
        "{.arg source_slug} must be a non-empty character scalar or",
        "{.val NULL}."
      ),
      class = "whep_diga_bridge_invalid_arg"
    )
  }
  invisible(source_slug)
}

.dcb_filter_bridge_source <- function(br, source_slug) {
  target <- .dcb_norm_crop_key(source_slug)
  src_norm <- .dcb_norm_crop_key(br[["source_slug"]])
  crop_norm <- .dcb_norm_crop_key(br[["diga_crop"]])

  is_scoped <- !is.na(src_norm) & src_norm == target
  scoped_crops <- crop_norm[is_scoped]
  is_fallback <- is.na(src_norm) & !(crop_norm %in% scoped_crops)

  br[is_scoped | is_fallback, , drop = FALSE]
}

.dcb_resolve_data_source <- function(data, source_slug) {
  n <- nrow(data)
  if (!is.null(source_slug)) {
    return(rep(.dcb_norm_crop_key(source_slug), n))
  }
  if (rlang::has_name(data, "source_slug")) {
    return(.dcb_norm_crop_key(data[["source_slug"]]))
  }
  rep(NA_character_, n)
}

.dcb_validate_data <- function(data) {
  if (!is.data.frame(data)) {
    cli::cli_abort(
      "{.arg data} must be a data frame or tibble.",
      class = "whep_diga_bridge_invalid_data"
    )
  }
  invisible(data)
}

.dcb_resolve_crop_col <- function(data, crop_col) {
  if (is.null(crop_col)) {
    has_item <- rlang::has_name(data, "item")
    has_crop <- rlang::has_name(data, "crop")
    if (has_item && has_crop) {
      cli::cli_abort(
        c(
          "{.arg data} contains both {.field item} and {.field crop}.",
          i = "Specify {.arg crop_col} explicitly to disambiguate."
        ),
        class = "whep_diga_bridge_ambiguous_col"
      )
    }
    if (has_item) {
      return("item")
    }
    if (has_crop) {
      return("crop")
    }
    cli::cli_abort(
      c(
        "{.arg data} must contain {.field item} or {.field crop}.",
        i = "Pass {.arg crop_col} if the crop slug uses another column name.",
        x = "Available columns: {.field {names(data)}}."
      ),
      class = "whep_diga_bridge_missing_col"
    )
  }

  if (
    !is.character(crop_col) ||
      length(crop_col) != 1L ||
      is.na(crop_col) ||
      !nzchar(crop_col)
  ) {
    cli::cli_abort(
      "{.arg crop_col} must be a non-empty character scalar or {.val NULL}.",
      class = "whep_diga_bridge_invalid_arg"
    )
  }
  if (!rlang::has_name(data, crop_col)) {
    cli::cli_abort(
      c(
        "Column {.field {crop_col}} not found in {.arg data}.",
        x = "Available columns: {.field {names(data)}}."
      ),
      class = "whep_diga_bridge_missing_col"
    )
  }
  crop_col
}

.dcb_assert_no_out_cols <- function(data) {
  out_cols <- c("item_prod_code", "item_cbs_code", "mapping_type", "basis_note")
  present <- out_cols[rlang::has_name(data, out_cols)]
  if (length(present) > 0L) {
    cli::cli_abort(
      c(
        paste(
          "{.arg data} already contains bridge output",
          "{cli::qty(length(present))}column{?s}: {.field {present}}."
        ),
        i = paste(
          "Drop or rename existing columns before calling",
          "{.fn map_diga_crops_to_items}."
        )
      ),
      class = "whep_diga_bridge_col_exists"
    )
  }
  invisible(data)
}

.dcb_norm_crop_key <- function(x) {
  out <- tolower(stringr::str_squish(as.character(x)))
  dplyr::if_else(!is.na(out) & nzchar(out), out, NA_character_)
}

.dcb_parse_int_col <- function(x, col) {
  if (is.integer(x)) {
    return(x)
  }
  if (is.numeric(x)) {
    bad_num <- is.nan(x) |
      (!is.na(x) &
        (!is.finite(x) | x != trunc(x) | abs(x) > .Machine$integer.max))
    if (any(bad_num)) {
      bad_vals <- unique(x[bad_num])
      cli::cli_abort(
        c(
          "Non-integer value{?s} in bridge column {.field {col}}.",
          x = paste0(
            "{cli::qty(length(bad_vals))}Invalid value{?s}: ",
            "{.val {bad_vals}}."
          )
        ),
        class = "whep_diga_bridge_invalid_code"
      )
    }
    return(as.integer(x))
  }
  chr <- stringr::str_squish(as.character(x))
  chr <- dplyr::if_else(!is.na(chr) & nzchar(chr), chr, NA_character_)
  parsed <- suppressWarnings(as.integer(chr))
  bad_chr <- !is.na(chr) &
    (is.na(parsed) | !stringr::str_detect(chr, "^[0-9]+$"))
  if (any(bad_chr)) {
    bad_vals <- unique(chr[bad_chr])
    cli::cli_abort(
      c(
        "Non-integer value{?s} in bridge column {.field {col}}.",
        x = "{cli::qty(length(bad_vals))}Invalid value{?s}: {.val {bad_vals}}."
      ),
      class = "whep_diga_bridge_invalid_code"
    )
  }
  parsed
}

.dcb_validate_bridge <- function(bridge, require_name = TRUE) {
  if (!is.data.frame(bridge)) {
    cli::cli_abort(
      "{.arg bridge} must be a data frame or tibble.",
      class = "whep_diga_bridge_schema"
    )
  }
  req <- c(
    "diga_crop",
    "item_prod_code",
    "item_cbs_code",
    "mapping_type",
    "basis_note"
  )
  if (isTRUE(require_name)) {
    req <- c(req, "item_prod_name")
  }
  missing <- req[!rlang::has_name(bridge, req)]
  if (length(missing) > 0L) {
    cli::cli_abort(
      c(
        "{cli::qty(length(missing))}Missing required bridge column{?s}.",
        x = "Missing: {.field {missing}}."
      ),
      class = "whep_diga_bridge_schema"
    )
  }

  raw_crop <- stringr::str_squish(as.character(bridge[["diga_crop"]]))
  raw_crop <- dplyr::if_else(
    !is.na(raw_crop) & nzchar(raw_crop),
    raw_crop,
    NA_character_
  )
  if (anyNA(raw_crop)) {
    cli::cli_abort(
      paste(
        "Bridge column {.field diga_crop} must not contain missing",
        "or empty keys."
      ),
      class = "whep_diga_bridge_invalid_key"
    )
  }

  src_col <- if (rlang::has_name(bridge, "source_slug")) {
    s <- stringr::str_squish(as.character(bridge[["source_slug"]]))
    dplyr::if_else(!is.na(s) & nzchar(s), s, NA_character_)
  } else {
    rep(NA_character_, nrow(bridge))
  }

  norm_key <- paste0(
    .dcb_norm_crop_key(raw_crop),
    "\r",
    dplyr::coalesce(.dcb_norm_crop_key(src_col), "")
  )
  if (anyDuplicated(norm_key) > 0L) {
    dups <- unique(raw_crop[duplicated(norm_key)])
    cli::cli_abort(
      c(
        "Duplicate {.field diga_crop} keys in bridge table.",
        x = "{cli::qty(length(dups))}Duplicated key{?s}: {.val {dups}}."
      ),
      class = "whep_diga_bridge_duplicate_key"
    )
  }

  prod_code <- .dcb_parse_int_col(bridge[["item_prod_code"]], "item_prod_code")
  cbs_code <- .dcb_parse_int_col(bridge[["item_cbs_code"]], "item_cbs_code")

  mtype <- stringr::str_squish(as.character(bridge[["mapping_type"]]))
  mtype <- dplyr::if_else(!is.na(mtype) & nzchar(mtype), mtype, NA_character_)
  valid_types <- .dcb_mapping_types()
  bad_type <- unique(mtype[is.na(mtype) | !(mtype %in% valid_types)])
  if (length(bad_type) > 0L) {
    cli::cli_abort(
      c(
        "Invalid {.field mapping_type} in bridge table.",
        i = "Allowed values: {.val {valid_types}}.",
        x = "{cli::qty(length(bad_type))}Invalid value{?s}: {.val {bad_type}}."
      ),
      class = "whep_diga_bridge_invalid_type"
    )
  }

  exact_no_code <- raw_crop[mtype == "exact" & is.na(prod_code)]
  if (length(exact_no_code) > 0L) {
    cli::cli_abort(
      c(
        paste(
          "Rows with {.code mapping_type == 'exact'} require",
          "{.field item_prod_code}."
        ),
        x = paste0(
          "{cli::qty(length(exact_no_code))}Missing code for: ",
          "{.val {exact_no_code}}."
        )
      ),
      class = "whep_diga_bridge_invalid_row"
    )
  }
  unmapped_coded <- raw_crop[
    mtype == "unmapped" & (!is.na(prod_code) | !is.na(cbs_code))
  ]
  if (length(unmapped_coded) > 0L) {
    cli::cli_abort(
      c(
        paste(
          "Rows with {.code mapping_type == 'unmapped'} must have",
          "{.val NA} codes."
        ),
        x = paste0(
          "{cli::qty(length(unmapped_coded))}Coded unmapped row{?s}: ",
          "{.val {unmapped_coded}}."
        )
      ),
      class = "whep_diga_bridge_invalid_row"
    )
  }

  .dcb_validate_bridge_codes(prod_code, cbs_code)

  note <- stringr::str_squish(as.character(bridge[["basis_note"]]))
  note <- dplyr::if_else(!is.na(note) & nzchar(note), note, NA_character_)

  prod_name <- if (rlang::has_name(bridge, "item_prod_name")) {
    nm <- stringr::str_squish(as.character(bridge[["item_prod_name"]]))
    dplyr::if_else(!is.na(nm) & nzchar(nm), nm, NA_character_)
  } else {
    rep(NA_character_, nrow(bridge))
  }

  tibble::tibble(
    diga_crop = raw_crop,
    source_slug = src_col,
    item_prod_code = prod_code,
    item_cbs_code = cbs_code,
    item_prod_name = prod_name,
    mapping_type = mtype,
    basis_note = note
  )
}

.dcb_validate_bridge_codes <- function(prod_code, cbs_code) {
  valid_prod <- unique(stats::na.omit(as.character(
    whep::items_prod_full[["item_prod_code"]]
  )))
  used_prod <- unique(stats::na.omit(prod_code))
  bad_prod <- used_prod[!(as.character(used_prod) %in% valid_prod)]
  if (length(bad_prod) > 0L) {
    cli::cli_abort(
      c(
        paste(
          "Bridge contains {.field item_prod_code} values absent from",
          "{.obj items_prod_full}."
        ),
        x = "{cli::qty(length(bad_prod))}Unknown code{?s}: {.val {bad_prod}}."
      ),
      class = "whep_diga_bridge_unknown_code"
    )
  }

  valid_cbs <- unique(as.integer(stats::na.omit(
    whep::items_prod_full[["item_cbs_code"]]
  )))
  used_cbs <- unique(stats::na.omit(cbs_code))
  bad_cbs <- setdiff(used_cbs, valid_cbs)
  if (length(bad_cbs) > 0L) {
    cli::cli_abort(
      c(
        paste(
          "Bridge contains {.field item_cbs_code} values absent from",
          "{.obj items_prod_full}."
        ),
        x = "{cli::qty(length(bad_cbs))}Unknown code{?s}: {.val {bad_cbs}}."
      ),
      class = "whep_diga_bridge_unknown_code"
    )
  }

  invisible(TRUE)
}
