#' Harmonize country and region labels to WHEP polity codes
#'
#' @description
#' Harmonize raw country, region, ISO3, or polity labels in a table to
#' canonical WHEP `polity_code` strings (Policy 11). Matching is strictly
#' deterministic -- case-, accent-, and punctuation-insensitive against
#' [polities] and [polity_label_aliases] via [resolve_polity_label()] -- with
#' zero fuzzy matching (`agrep` / edit-distance guessing is never used).
#'
#' Known non-territory aggregates (continents, `"World"`, `"Annex I"`,
#' `"ANTARCTIC FISHERIES"`, international bunkers, and blank/`NA` labels) are
#' handled through an explicit, caller-extensible drop-list
#' ([polity_aggregate_drop_list()]) with logged drop counts and a structured
#' drop-log attribute (and optional CSV file), never silently mapped onto a
#' country. Non-aggregate labels that fail to resolve hit the hard `unmatched`
#' gate (`"abort"` by default).
#'
#' @details
#' Resolution proceeds in strict deterministic order for each row:
#'
#' 1. **Blank or missing labels** (`NA`, `""`, or punctuation/whitespace-only
#'    strings): classified as `"aggregate"` (`"missing_or_blank"`) when the
#'    active `drop_aggregates` table includes a blank/`NA` rule; otherwise left
#'    unmatched.
#' 2. **Caller-supplied `aliases`**: checked first (normalised with the same
#'    Latin-ASCII key as [resolve_polity_label()]), respecting optional
#'    `source`, `year_start`, and `year_end` columns. Every target code is
#'    validated against [polities] at the boundary.
#' 3. **Explicit `drop_aggregates`**: matched on the normalised label key and
#'    either dropped (`aggregates = "drop"`) or kept with `NA` polity code and
#'    provenance columns (`aggregates = "flag"`). Aggregate labels never enter
#'    country resolution.
#' 4. **Canonical live `polity_code`**: inputs already carrying a live code
#'    from [polities] (e.g. `"ESP-1800-2025"`, trimmed/uppercased) pass through
#'    idempotently.
#' 5. **Packaged WHEP registry**: delegated to [resolve_polity_label()] over
#'    [polity_label_aliases], [polities], and [polity_containment], preserving
#'    year-aware period disambiguation, source scoping, dead-polity filtering,
#'    and the exactly-one-candidate ambiguity guard.
#'
#' When `year_col` is present in `data`, each row resolves in its own year.
#' When no year column is available (or `year_col = NULL`), pass an explicit
#' `reference_year` to resolve multi-period polities against that year; with
#' `reference_year = NULL`, only unambiguous single-period polities and
#' canonical polity codes resolve so a historical boundary is never silently
#' collapsed onto the present day.
#'
#' Every non-`NA` output code is verified with [validate_polity_keys()] before
#' returning.
#'
#' @param data A data frame containing raw country or region labels.
#' @param label_col Unquoted or character column name in `data` holding the raw
#'   territory labels. Defaults to `"area"`.
#' @param year_col Unquoted or character column name in `data` holding integer
#'   years for year-aware resolution, or `NULL` for yearless resolution. If
#'   left at the default `"year"` and `data` has no `"year"` column, yearless
#'   resolution is used; an explicitly named missing column aborts.
#' @param polity_col Character string naming the output canonical polity-code
#'   column. Defaults to `"polity_code"`.
#' @param source Optional source slug (length 1 or `nrow(data)`) forwarded to
#'   [resolve_polity_label()] for source-scoped aliases in
#'   [polity_label_aliases].
#' @param unmatched Hard schema gate for non-aggregate labels that do not
#'   resolve. One of `"abort"` (default, raising condition class
#'   `whep_error_unmatched_polity` listing every offending raw label), `"warn"`
#'   (raising `whep_warn_unmatched_polity` and retaining `NA_character_`), or
#'   `"keep"` (retaining `NA_character_` quietly).
#' @param aggregates How to handle rows matching `drop_aggregates`: `"drop"`
#'   (default) removes them and logs the dropped count with class
#'   `whep_inform_polity_drops`; `"flag"` retains all rows with `NA_character_`
#'   in `polity_col` and attaches `harmonize_status` and `drop_reason` columns.
#' @param reference_year Optional single integer year used when resolving a
#'   yearless table (`year_col = NULL` or no `"year"` column in `data`). Cannot
#'   be combined with a present `year_col`.
#' @param aliases Optional caller-supplied aliases extending
#'   [polity_label_aliases]. Either a named character vector mapping raw labels
#'   to WHEP `polity_code` values (`c("Soviet Union" = "F228-1945-1991")`) or a
#'   data frame with columns `source_label` and `polity_code` (plus optional
#'   `source`, `year_start`, `year_end`).
#' @param drop_aggregates Explicit non-territory / aggregate drop-list. Accepts
#'   a data frame with `label` (and optional `reason`, `source`) such as
#'   [polity_aggregate_drop_list()], a character vector (named
#'   `c("Label" = "reason")` or unnamed), or `NULL` to disable aggregate
#'   dropping.
#' @param drop_log_path Optional file path where the run's drop-log summary
#'   (`raw_label`, `norm_label`, `reason`, `source`, `n_rows`) is written as
#'   CSV.
#'
#' @returns A tibble with `polity_col` attached (and `harmonize_status` /
#'   `drop_reason` when `aggregates = "flag"`). The attribute
#'   `"polity_drop_log"` holds a tibble summarising every dropped or flagged
#'   aggregate label and its row count.
#'
#' @seealso [polity_aggregate_drop_list()], [validate_polity_keys()],
#'   [resolve_polity_label()], [add_polity_code()].
#' @export
#'
#' @examples
#' raw <- tibble::tibble(
#'   country = c(
#'     "AFGHANISTAN",
#'     "Cote d'Ivoire",
#'     "USA",
#'     "USSR",
#'     "Africa",
#'     "ANTARCTIC FISHERIES"
#'   ),
#'   year = c(2000L, 2000L, 2000L, 1980L, 2000L, 2000L),
#'   value = seq_len(6)
#' )
#'
#' clean <- harmonize_polity_keys(raw, label_col = "country")
#' clean
#' attr(clean, "polity_drop_log")
#'
#' # Keep aggregates inline with explicit status and drop reasons:
#' harmonize_polity_keys(raw, label_col = "country", aggregates = "flag")
harmonize_polity_keys <- function(
  data,
  label_col = "area",
  year_col = "year",
  polity_col = "polity_code",
  source = NULL,
  unmatched = c("abort", "warn", "keep"),
  aggregates = c("drop", "flag"),
  reference_year = NULL,
  aliases = NULL,
  drop_aggregates = polity_aggregate_drop_list(),
  drop_log_path = NULL
) {
  if (!is.data.frame(data)) {
    cli::cli_abort("{.arg data} must be a data frame.")
  }
  unmatched <- rlang::arg_match(unmatched)
  aggregates <- rlang::arg_match(aggregates)
  .harm_check_string(polity_col, "polity_col")
  if (!is.null(drop_log_path)) {
    .harm_check_string(drop_log_path, "drop_log_path")
  }

  lbl_col <- .harm_resolve_col(data, {{ label_col }}, "label_col")
  raw_labels <- .harm_extract_labels(data[[lbl_col]], lbl_col)
  yr <- .harm_resolve_years(
    data,
    year_quo = rlang::enquo(year_col),
    year_missing = missing(year_col),
    reference_year = reference_year
  )
  n <- nrow(data)
  src <- .harm_check_source(source, n)
  live_codes <- .harm_live_polity_codes()
  custom_aliases <- .harm_parse_aliases(aliases, live_codes)
  drop_spec <- .harm_parse_drops(drop_aggregates)

  if (n == 0L) {
    return(.harm_empty_result(data, polity_col, aggregates, drop_log_path))
  }

  state <- .harm_resolve_rows(
    raw_labels = raw_labels,
    years = yr$years,
    source = src,
    live_codes = live_codes,
    custom_aliases = custom_aliases,
    drop_spec = drop_spec
  )
  drop_log <- .harm_build_drop_log(raw_labels, state)
  .harm_gate_unmatched(
    raw_labels = raw_labels,
    status = state$status,
    unmatched = unmatched,
    year_mode = yr$mode
  )
  out <- .harm_assemble_output(
    data = data,
    polity_col = polity_col,
    aggregates = aggregates,
    state = state,
    drop_log = drop_log
  )
  if (!is.null(drop_log_path)) {
    .harm_write_drop_log(drop_log, drop_log_path)
  }
  out
}

#' Return the curated aggregate and non-territory drop-list
#'
#' @description
#' Return WHEP's explicit default drop-list of non-territory labels
#' (continents, macro-regions, world totals, economic/climate country groups,
#' international bunkers, unallocated placeholders, and blank/`NA` entries)
#' used by [harmonize_polity_keys()]. None of these entries collide with any
#' live territory name, ISO3 code, or curated alias in [polities] or
#' [polity_label_aliases].
#'
#' @param extra Optional caller-supplied entries to append to the default list.
#'   Accepts `NULL` (default), a character vector (named
#'   `c("Label" = "reason")` or unnamed), or a data frame with column `label`
#'   and optional columns `reason` and `source`. When an `extra` entry shares a
#'   normalised key with a default entry, the `extra` entry overrides it.
#'
#' @returns A tibble with columns `label`, `reason`, and `source`.
#'
#' @seealso [harmonize_polity_keys()], [validate_polity_keys()].
#' @export
#'
#' @examples
#' drops <- polity_aggregate_drop_list()
#' dplyr::count(drops, reason, sort = TRUE)
#'
#' polity_aggregate_drop_list(extra = c("Custom Bloc" = "country_group")) |>
#'   tail(3)
polity_aggregate_drop_list <- function(extra = NULL) {
  base_tbl <- .harm_default_drops()
  if (is.null(extra)) {
    return(base_tbl)
  }
  add_tbl <- .harm_coerce_drop_tbl(extra, default_source = "user")
  if (nrow(add_tbl) == 0L) {
    return(base_tbl)
  }
  base_keys <- .harm_drop_key(base_tbl$label)
  add_keys <- .harm_drop_key(add_tbl$label)
  keep_base <- !base_keys %in% add_keys
  keep_add <- !duplicated(add_keys, fromLast = TRUE)
  dplyr::bind_rows(base_tbl[keep_base, ], add_tbl[keep_add, ])
}

#' Validate WHEP polity keys against the canonical format and registry
#'
#' @description
#' Hard schema gate asserting that every key in a character vector or
#' data-frame column conforms to WHEP's canonical periodized `polity_code`
#' grammar (`^[A-Z0-9]+(?:-[A-Z0-9]+)*-[0-9]{4}-[0-9]{4}$`) and, by default,
#' exists as a live polity in [polities]. Aborts with condition class
#' `whep_error_invalid_polity_key` listing every distinct offending value so
#' raw country labels, aggregates, bare ISO3 codes, or numeric codes cannot
#' enter downstream panels.
#'
#' @param x Either a data frame containing `polity_col`, or a character vector
#'   of polity codes.
#' @param polity_col Unquoted or character column name to validate when `x` is
#'   a data frame. Ignored when `x` is a vector. Defaults to `"polity_code"`.
#' @param allow_na Logical. If `FALSE` (default), `NA` and blank strings abort.
#'   If `TRUE`, `NA` values are allowed while blank strings still abort.
#' @param check_registry Logical. If `TRUE` (default), every non-`NA` code must
#'   exist among live rows of [polities].
#' @param allow_aggregate Logical. If `TRUE` (default), aggregate polities in
#'   [polities] (such as `"ROW-1850-2025"`) are accepted; if `FALSE`, any
#'   polity with `polity_type == "aggregate"` aborts.
#'
#' @returns `x`, invisibly, when every key passes validation.
#'
#' @seealso [harmonize_polity_keys()], [polities].
#' @export
#'
#' @examples
#' validate_polity_keys(c("ESP-1800-2025", "FRA-1919-2025"))
#'
#' panel <- tibble::tibble(
#'   polity_code = c("ESP-1800-2025", "USA-1959-2025"),
#'   year = c(2000L, 2000L)
#' )
#' validate_polity_keys(panel)
validate_polity_keys <- function(
  x,
  polity_col = "polity_code",
  allow_na = FALSE,
  check_registry = TRUE,
  allow_aggregate = TRUE
) {
  .harm_check_flag(allow_na, "allow_na")
  .harm_check_flag(check_registry, "check_registry")
  .harm_check_flag(allow_aggregate, "allow_aggregate")

  if (is.data.frame(x)) {
    col_name <- .harm_resolve_col(x, {{ polity_col }}, "polity_col")
    vals <- x[[col_name]]
    target <- paste0("column `", col_name, "`")
  } else {
    vals <- x
    target <- "`x`"
  }

  if (!is.character(vals)) {
    cli::cli_abort(
      c(
        "Polity keys in {target} must be a character vector, not
        {.obj_type_friendly {vals}}.",
        i = "Use {.fn add_polity_code} for numeric area codes or
        {.fn harmonize_polity_keys} for raw text labels."
      ),
      class = "whep_error_invalid_polity_key",
      invalid_keys = unique(as.character(vals))
    )
  }

  .harm_validate_key_vec(
    vals = vals,
    target = target,
    allow_na = allow_na,
    check_registry = check_registry,
    allow_aggregate = allow_aggregate
  )
  invisible(x)
}

# ---- Internal helpers -------------------------------------------------------

.harm_polity_pattern <- function() {
  "^[A-Z0-9]+(?:-[A-Z0-9]+)*-[0-9]{4}-[0-9]{4}$"
}

.harm_live_polity_codes <- function() {
  pol <- whep::polities
  alive <- .polity_is_live(.subset2(pol, "wiki_status"))
  as.character(.subset2(pol, "polity_code")[alive])
}

.harm_agg_polity_codes <- function() {
  pol <- whep::polities
  alive <- .polity_is_live(.subset2(pol, "wiki_status"))
  ptype <- .subset2(pol, "polity_type")
  is_agg <- alive & !is.na(ptype) & ptype == "aggregate"
  as.character(.subset2(pol, "polity_code")[is_agg])
}

.harm_check_string <- function(x, arg) {
  if (!rlang::is_string(x) || !nzchar(x)) {
    cli::cli_abort(
      "{.arg {arg}} must be a non-empty single character string."
    )
  }
}

.harm_check_flag <- function(x, arg) {
  if (!isTRUE(x) && !isFALSE(x)) {
    cli::cli_abort("{.arg {arg}} must be {.code TRUE} or {.code FALSE}.")
  }
}

.harm_eval_col_name <- function(quo, df, arg, allow_null = FALSE) {
  if (rlang::quo_is_null(quo)) {
    if (allow_null) {
      return(NULL)
    }
    cli::cli_abort("{.arg {arg}} must be a column name (unquoted or string).")
  }
  if (rlang::quo_is_symbol(quo)) {
    return(.harm_eval_col_symbol(quo, df, allow_null))
  }
  val <- tryCatch(
    rlang::eval_tidy(quo),
    error = function(cnd) {
      cli::cli_abort(
        "{.arg {arg}} must be a column name (unquoted or string)."
      )
    }
  )
  if (is.null(val) && allow_null) {
    return(NULL)
  }
  if (rlang::is_string(val) && nzchar(val)) {
    return(val)
  }
  cli::cli_abort("{.arg {arg}} must be a column name (unquoted or string).")
}

.harm_eval_col_symbol <- function(quo, df, allow_null) {
  sym_nm <- rlang::as_name(quo)
  if (rlang::has_name(df, sym_nm)) {
    return(sym_nm)
  }
  sentinel <- structure(list(), class = "whep_unbound_col")
  val <- tryCatch(rlang::eval_tidy(quo), error = function(e) sentinel)
  if (inherits(val, "whep_unbound_col")) {
    return(sym_nm)
  }
  if (is.null(val) && allow_null) {
    return(NULL)
  }
  if (rlang::is_string(val) && nzchar(val)) {
    return(val)
  }
  sym_nm
}

.harm_resolve_col <- function(df, col_expr, arg) {
  col_name <- .harm_eval_col_name(rlang::enquo(col_expr), df, arg)
  if (!rlang::has_name(df, col_name)) {
    cli::cli_abort(
      "Column {.field {col_name}} not found in {.arg data}.",
      class = "whep_missing_column"
    )
  }
  col_name
}

.harm_extract_labels <- function(vals, col_name) {
  if (is.character(vals) || is.factor(vals)) {
    return(as.character(vals))
  }
  if (is.logical(vals) && all(is.na(vals))) {
    return(as.character(vals))
  }
  cli::cli_abort(
    c(
      "Column {.field {col_name}} must contain text labels, not
      {.obj_type_friendly {vals}}.",
      i = "Use {.fn add_polity_code} to resolve numeric FAOSTAT area codes."
    )
  )
}

.harm_resolve_years <- function(data, year_quo, year_missing, reference_year) {
  yr_col <- NULL
  cand <- .harm_eval_col_name(year_quo, data, "year_col", allow_null = TRUE)
  if (!is.null(cand)) {
    if (rlang::has_name(data, cand)) {
      yr_col <- cand
    } else if (!year_missing) {
      cli::cli_abort(
        "Column {.field {cand}} not found in {.arg data}.",
        class = "whep_missing_column"
      )
    }
  }

  if (!is.null(yr_col) && !is.null(reference_year)) {
    cli::cli_abort(
      c(
        "{.arg reference_year} cannot be combined with a present
        {.arg year_col} ({.field {yr_col}}).",
        i = "Set {.code year_col = NULL} to override the table's year column."
      )
    )
  }

  if (!is.null(reference_year)) {
    if (
      !rlang::is_scalar_integerish(reference_year, finite = TRUE) ||
        is.na(reference_year) ||
        abs(reference_year) > .Machine$integer.max
    ) {
      cli::cli_abort(
        "{.arg reference_year} must be a single finite integer year."
      )
    }
    return(list(
      years = rep(as.integer(reference_year), nrow(data)),
      mode = "reference_year"
    ))
  }

  if (is.null(yr_col)) {
    return(list(years = NULL, mode = "yearless"))
  }
  list(years = .harm_coerce_year_col(data[[yr_col]], yr_col), mode = "column")
}

.harm_coerce_year_col <- function(raw_yr, yr_col) {
  if (is.logical(raw_yr) && all(is.na(raw_yr))) {
    return(rep(NA_integer_, length(raw_yr)))
  }
  if (!is.numeric(raw_yr)) {
    cli::cli_abort(
      "Column {.field {yr_col}} must contain integer years, not
      {.obj_type_friendly {raw_yr}}."
    )
  }
  non_na <- raw_yr[!is.na(raw_yr)]
  if (
    any(is.nan(raw_yr)) ||
      any(!is.finite(non_na)) ||
      any(abs(non_na) > .Machine$integer.max) ||
      any(non_na != trunc(non_na))
  ) {
    cli::cli_abort(
      "Column {.field {yr_col}} must contain finite whole-number years."
    )
  }
  as.integer(raw_yr)
}

.harm_check_source <- function(source, n) {
  if (is.null(source)) {
    return(NULL)
  }
  if (!is.character(source)) {
    cli::cli_abort(
      "{.arg source} must be a character vector or {.code NULL}."
    )
  }
  if (length(source) != 1L && length(source) != n) {
    cli::cli_abort(
      "{.arg source} must be length 1 or the same length as {.arg data} ({n})."
    )
  }
  source
}

.harm_parse_aliases <- function(aliases, live_codes) {
  empty <- tibble::tibble(
    norm_label = character(0),
    source = character(0),
    year_start = integer(0),
    year_end = integer(0),
    polity_code = character(0)
  )
  if (is.null(aliases)) {
    return(empty)
  }
  if (is.character(aliases)) {
    return(.harm_aliases_from_vec(aliases, live_codes))
  }
  if (is.data.frame(aliases)) {
    return(.harm_aliases_from_df(aliases, live_codes))
  }
  cli::cli_abort(
    "{.arg aliases} must be a named character vector, a data frame, or
    {.code NULL}."
  )
}

.harm_aliases_from_vec <- function(aliases, live_codes) {
  if (length(aliases) == 0L) {
    return(.harm_parse_aliases(NULL, live_codes))
  }
  nms <- names(aliases)
  if (is.null(nms) || anyNA(nms) || any(!nzchar(trimws(nms)))) {
    cli::cli_abort(
      "Character {.arg aliases} must be a named vector with non-empty raw
      labels as names and WHEP polity codes as values."
    )
  }
  vals <- unname(as.character(aliases))
  validate_polity_keys(vals, allow_na = FALSE, check_registry = TRUE)
  keys <- .norm_polity_label(nms)
  if (any(!nzchar(keys))) {
    cli::cli_abort(
      "Every name in {.arg aliases} must normalise to a non-empty label."
    )
  }
  dup <- duplicated(keys)
  if (any(dup)) {
    dup_keys <- unique(keys[dup])
    conflict <- vapply(
      dup_keys,
      function(k) length(unique(vals[keys == k])) > 1L,
      logical(1)
    )
    if (any(conflict)) {
      cli::cli_abort(
        "Conflicting entries in {.arg aliases} for normalised label{?s}:
        {.val {dup_keys[conflict]}}."
      )
    }
  }
  keep <- !dup
  tibble::tibble(
    norm_label = keys[keep],
    source = rep(NA_character_, sum(keep)),
    year_start = rep(NA_integer_, sum(keep)),
    year_end = rep(NA_integer_, sum(keep)),
    polity_code = vals[keep]
  )
}

.harm_aliases_from_df <- function(aliases, live_codes) {
  req <- c("source_label", "polity_code")
  miss <- setdiff(req, names(aliases))
  if (length(miss) > 0L) {
    cli::cli_abort(
      "Data-frame {.arg aliases} is missing required column{?s}:
      {.field {miss}}."
    )
  }
  if (nrow(aliases) == 0L) {
    return(.harm_parse_aliases(NULL, live_codes))
  }
  codes <- as.character(aliases$polity_code)
  validate_polity_keys(codes, allow_na = FALSE, check_registry = TRUE)
  keys <- .norm_polity_label(as.character(aliases$source_label))
  if (anyNA(keys) || any(!nzchar(keys))) {
    cli::cli_abort(
      "Every {.field source_label} in {.arg aliases} must be non-missing and
      non-empty."
    )
  }
  n_al <- nrow(aliases)
  src <- if ("source" %in% names(aliases)) {
    as.character(aliases$source)
  } else {
    rep(NA_character_, n_al)
  }
  ys <- if ("year_start" %in% names(aliases)) {
    as.integer(aliases$year_start)
  } else {
    rep(NA_integer_, n_al)
  }
  ye <- if ("year_end" %in% names(aliases)) {
    as.integer(aliases$year_end)
  } else {
    rep(NA_integer_, n_al)
  }
  tibble::tibble(
    norm_label = keys,
    source = src,
    year_start = ys,
    year_end = ye,
    polity_code = codes
  )
}

.harm_coerce_drop_tbl <- function(x, default_source = "user") {
  if (is.character(x)) {
    if (length(x) == 0L) {
      return(tibble::tibble(
        label = character(0),
        reason = character(0),
        source = character(0)
      ))
    }
    nms <- names(x)
    if (!is.null(nms) && any(nzchar(nms))) {
      lbls <- nms
      reasons <- unname(x)
      reasons[is.na(reasons) | !nzchar(reasons)] <- "user_aggregate"
    } else {
      lbls <- unname(x)
      reasons <- rep("user_aggregate", length(x))
    }
    return(tibble::tibble(
      label = as.character(lbls),
      reason = as.character(reasons),
      source = rep(default_source, length(lbls))
    ))
  }
  if (!is.data.frame(x)) {
    cli::cli_abort(
      "{.arg drop_aggregates} must be a data frame, a character vector, or
      {.code NULL}."
    )
  }
  if (!rlang::has_name(x, "label")) {
    cli::cli_abort(
      "Data-frame {.arg drop_aggregates} must contain a {.field label} column."
    )
  }
  n_d <- nrow(x)
  reasons <- if (rlang::has_name(x, "reason")) {
    as.character(x$reason)
  } else {
    rep("aggregate", n_d)
  }
  reasons[is.na(reasons) | !nzchar(reasons)] <- "aggregate"
  sources <- if (rlang::has_name(x, "source")) {
    as.character(x$source)
  } else {
    rep(default_source, n_d)
  }
  sources[is.na(sources) | !nzchar(sources)] <- default_source
  tibble::tibble(
    label = as.character(x$label),
    reason = reasons,
    source = sources
  )
}

.harm_drop_key <- function(labels) {
  norm <- .norm_polity_label(labels)
  is_blank <- is.na(labels) | is.na(norm) | !nzchar(norm)
  norm[is_blank] <- ""
  norm
}

.harm_parse_drops <- function(drop_aggregates) {
  empty <- list(
    table = tibble::tibble(
      norm_label = character(0),
      reason = character(0),
      source = character(0)
    ),
    match_blank_na = FALSE,
    blank_reason = NA_character_,
    blank_source = NA_character_
  )
  if (is.null(drop_aggregates)) {
    return(empty)
  }
  tbl <- .harm_coerce_drop_tbl(drop_aggregates, default_source = "user")
  if (nrow(tbl) == 0L) {
    return(empty)
  }
  norm <- .norm_polity_label(tbl$label)
  is_blank <- is.na(tbl$label) | is.na(norm) | !nzchar(norm)
  non_blank <- !is_blank
  keep <- non_blank & !duplicated(norm, fromLast = TRUE)
  blank_idx <- which(is_blank)
  list(
    table = tibble::tibble(
      norm_label = norm[keep],
      reason = tbl$reason[keep],
      source = tbl$source[keep]
    ),
    match_blank_na = length(blank_idx) > 0L,
    blank_reason = if (length(blank_idx) > 0L) {
      tbl$reason[blank_idx[length(blank_idx)]]
    } else {
      NA_character_
    },
    blank_source = if (length(blank_idx) > 0L) {
      tbl$source[blank_idx[length(blank_idx)]]
    } else {
      NA_character_
    }
  )
}

.harm_resolve_rows <- function(
  raw_labels,
  years,
  source,
  live_codes,
  custom_aliases,
  drop_spec
) {
  n <- length(raw_labels)
  norm_labels <- .norm_polity_label(raw_labels)
  is_blank <- is.na(raw_labels) | is.na(norm_labels) | !nzchar(norm_labels)
  state <- list(
    resolved = rep(NA_character_, n),
    status = rep("unmatched", n),
    norm_labels = norm_labels,
    drop_reason = rep(NA_character_, n),
    drop_source = rep(NA_character_, n)
  )
  state <- .harm_mark_blanks(state, is_blank, drop_spec)
  state <- .harm_step_aliases(state, is_blank, years, source, custom_aliases)
  state <- .harm_step_drops(state, is_blank, drop_spec)
  state <- .harm_step_canonical(state, is_blank, raw_labels, live_codes)
  .harm_step_packaged(state, is_blank, raw_labels, years, source)
}

.harm_mark_blanks <- function(state, is_blank, drop_spec) {
  if (drop_spec$match_blank_na && any(is_blank)) {
    state$status[is_blank] <- "aggregate"
    state$drop_reason[is_blank] <- drop_spec$blank_reason
    state$drop_source[is_blank] <- drop_spec$blank_source
  }
  state
}

.harm_step_aliases <- function(state, is_blank, years, source, custom_aliases) {
  rem <- which(state$status == "unmatched" & !is_blank)
  if (length(rem) == 0L || nrow(custom_aliases) == 0L) {
    return(state)
  }
  al_hit <- .harm_match_aliases(
    norm_key = state$norm_labels[rem],
    years = if (is.null(years)) NULL else years[rem],
    source = .harm_slice_source(source, rem),
    aliases = custom_aliases
  )
  ok <- !is.na(al_hit)
  if (any(ok)) {
    state$resolved[rem[ok]] <- al_hit[ok]
    state$status[rem[ok]] <- "resolved"
  }
  state
}

.harm_step_drops <- function(state, is_blank, drop_spec) {
  rem <- which(state$status == "unmatched" & !is_blank)
  if (length(rem) == 0L || nrow(drop_spec$table) == 0L) {
    return(state)
  }
  agg_idx <- match(state$norm_labels[rem], drop_spec$table$norm_label)
  ok <- !is.na(agg_idx)
  if (any(ok)) {
    hit_rows <- rem[ok]
    state$status[hit_rows] <- "aggregate"
    state$drop_reason[hit_rows] <- drop_spec$table$reason[agg_idx[ok]]
    state$drop_source[hit_rows] <- drop_spec$table$source[agg_idx[ok]]
  }
  state
}

.harm_step_canonical <- function(state, is_blank, raw_labels, live_codes) {
  rem <- which(state$status == "unmatched" & !is_blank)
  if (length(rem) == 0L) {
    return(state)
  }
  rem_raw <- raw_labels[rem]
  u_raw <- unique(rem_raw)
  u_idx <- match(toupper(trimws(u_raw)), live_codes)
  live_idx <- u_idx[match(rem_raw, u_raw)]
  ok <- !is.na(live_idx)
  if (any(ok)) {
    state$resolved[rem[ok]] <- live_codes[live_idx[ok]]
    state$status[rem[ok]] <- "resolved"
  }
  state
}

.harm_step_packaged <- function(state, is_blank, raw_labels, years, source) {
  rem <- which(state$status == "unmatched" & !is_blank)
  if (length(rem) == 0L) {
    return(state)
  }
  rem_lbl <- raw_labels[rem]
  rem_yr <- if (is.null(years)) NULL else years[rem]
  rem_src <- .harm_slice_source(source, rem)
  if (length(rem) > 64L) {
    key_df <- vctrs::data_frame(
      label = rem_lbl,
      year = if (is.null(rem_yr)) rep(NA_integer_, length(rem)) else rem_yr,
      source = if (is.null(rem_src)) {
        rep(NA_character_, length(rem))
      } else if (length(rem_src) == 1L) {
        rep(rem_src, length(rem))
      } else {
        rem_src
      }
    )
    grp <- vctrs::vec_group_id(key_df)
    u_loc <- vctrs::vec_unique_loc(key_df)
    u_hit <- resolve_polity_label(
      label = rem_lbl[u_loc],
      source = if (is.null(rem_src)) {
        NULL
      } else if (length(rem_src) == 1L) {
        rem_src
      } else {
        rem_src[u_loc]
      },
      year = if (is.null(rem_yr)) NULL else rem_yr[u_loc]
    )
    pkg_hit <- u_hit[grp]
  } else {
    pkg_hit <- resolve_polity_label(
      label = rem_lbl,
      source = rem_src,
      year = rem_yr
    )
  }
  ok <- !is.na(pkg_hit)
  if (any(ok)) {
    state$resolved[rem[ok]] <- pkg_hit[ok]
    state$status[rem[ok]] <- "resolved"
  }
  state
}

.harm_slice_source <- function(source, idx) {
  if (is.null(source)) {
    return(NULL)
  }
  if (length(source) == 1L) {
    return(source)
  }
  source[idx]
}

.harm_match_aliases <- function(norm_key, years, source, aliases) {
  n <- length(norm_key)
  yr_vec <- if (is.null(years)) rep(NA_integer_, n) else years
  src_vec <- if (is.null(source)) {
    rep(NA_character_, n)
  } else if (length(source) == 1L) {
    rep(source, n)
  } else {
    source
  }

  # Pre-sort aliases once by priority and narrowest span, then index by key.
  al_lo <- ifelse(
    is.na(aliases$year_start),
    -Inf,
    as.numeric(aliases$year_start)
  )
  al_hi <- ifelse(is.na(aliases$year_end), Inf, as.numeric(aliases$year_end))
  al_scoped <- !is.na(aliases$year_start) | !is.na(aliases$year_end)
  al_src <- as.character(aliases$source)
  al_src_scoped <- !is.na(al_src) & nzchar(al_src)
  al_ord <- order(
    -(2L * as.integer(al_scoped) + as.integer(al_src_scoped)),
    al_hi - al_lo
  )
  al_idx <- .build_key_groups(aliases$norm_label[al_ord])
  al_src <- al_src[al_ord]
  al_src_unscoped <- !al_src_scoped[al_ord]
  al_lo <- al_lo[al_ord]
  al_hi <- al_hi[al_ord]
  al_scoped <- al_scoped[al_ord]
  al_code <- as.character(aliases$polity_code)[al_ord]

  row_key <- vctrs::data_frame(key = norm_key, yr = yr_vec, src = src_vec)
  grp <- vctrs::vec_group_id(row_key)
  u_loc <- vctrs::vec_unique_loc(row_key)
  u_id <- match(norm_key[u_loc], al_idx$u)
  u_yr <- yr_vec[u_loc]
  u_src <- src_vec[u_loc]

  hits <- vapply(
    seq_along(u_loc),
    function(k) {
      id <- u_id[k]
      if (is.na(id)) {
        return(NA_character_)
      }
      hit <- al_idx$grp[[id]]
      sk <- u_src[k]
      hit <- hit[al_src_unscoped[hit] | (!is.na(sk) & al_src[hit] == sk)]
      if (length(hit) == 0L) {
        return(NA_character_)
      }
      yk <- u_yr[k]
      hit <- hit[
        !al_scoped[hit] | (!is.na(yk) & yk >= al_lo[hit] & yk <= al_hi[hit])
      ]
      if (length(hit) == 0L) NA_character_ else al_code[hit[1L]]
    },
    character(1L)
  )
  hits[grp]
}

.harm_empty_drop_log <- function() {
  tibble::tibble(
    raw_label = character(0),
    norm_label = character(0),
    reason = character(0),
    source = character(0),
    n_rows = integer(0)
  )
}

.harm_build_drop_log <- function(raw_labels, state) {
  idx <- which(state$status == "aggregate")
  if (length(idx) == 0L) {
    return(.harm_empty_drop_log())
  }
  key_df <- vctrs::data_frame(
    raw_label = raw_labels[idx],
    norm_label = state$norm_labels[idx],
    reason = state$drop_reason[idx],
    source = state$drop_source[idx]
  )
  grp <- vctrs::vec_group_id(key_df)
  u_loc <- vctrs::vec_unique_loc(key_df)
  counts <- tabulate(grp, nbins = length(u_loc))
  out <- tibble::tibble(
    raw_label = key_df$raw_label[u_loc],
    norm_label = key_df$norm_label[u_loc],
    reason = key_df$reason[u_loc],
    source = key_df$source[u_loc],
    n_rows = as.integer(counts)
  )
  ord <- order(-out$n_rows, out$norm_label, out$raw_label, na.last = TRUE)
  out[ord, , drop = FALSE]
}

.harm_gate_unmatched <- function(raw_labels, status, unmatched, year_mode) {
  miss_idx <- which(status == "unmatched")
  if (length(miss_idx) == 0L || identical(unmatched, "keep")) {
    return(invisible(NULL))
  }
  raw_miss <- raw_labels[miss_idx]
  offenders <- sort(unique(ifelse(is.na(raw_miss), "<NA>", raw_miss)))
  bullets <- c(
    "{length(miss_idx)} row{?s} across {length(offenders)} unmatched polity
    label{?s} failed harmonization.",
    x = "Unmatched label{?s}: {.val {offenders}}."
  )
  if (identical(year_mode, "yearless")) {
    bullets <- c(
      bullets,
      i = "No year column was supplied; pass {.arg year_col} or an explicit
      {.arg reference_year} to resolve multi-period polities."
    )
  }
  bullets <- c(
    bullets,
    i = "Supply explicit mappings via {.arg aliases} or classify
    non-territories via {.arg drop_aggregates}."
  )
  if (identical(unmatched, "abort")) {
    cli::cli_abort(
      bullets,
      class = "whep_error_unmatched_polity",
      unmatched_labels = offenders
    )
  }
  cli::cli_warn(
    bullets,
    class = "whep_warn_unmatched_polity",
    unmatched_labels = offenders
  )
}

.harm_assemble_output <- function(
  data,
  polity_col,
  aggregates,
  state,
  drop_log
) {
  out <- tibble::as_tibble(data)
  out[[polity_col]] <- state$resolved
  if (identical(aggregates, "drop")) {
    n_drop <- sum(state$status == "aggregate")
    if (n_drop > 0L) {
      .harm_inform_drops(n_drop, drop_log)
      out <- out[state$status != "aggregate", , drop = FALSE]
    }
  } else {
    out$harmonize_status <- state$status
    out$drop_reason <- state$drop_reason
  }
  validate_polity_keys(
    out,
    polity_col = !!polity_col,
    allow_na = TRUE,
    check_registry = TRUE
  )
  out <- whep_carry_access(out, data)
  attr(out, "polity_drop_log") <- drop_log
  out
}

.harm_inform_drops <- function(n_drop, drop_log) {
  shown <- utils::head(drop_log, 10L)
  shown_lbl <- ifelse(
    is.na(shown$raw_label),
    "<NA>",
    ifelse(!nzchar(shown$raw_label), "<blank>", shown$raw_label)
  )
  summary_txt <- paste0(shown_lbl, " [", shown$n_rows, "]", collapse = ", ")
  extra_n <- nrow(drop_log) - nrow(shown)
  if (extra_n > 0L) {
    summary_txt <- paste0(summary_txt, ", and ", extra_n, " more")
  }
  cli::cli_inform(
    c(
      i = "Dropped {n_drop} aggregate/non-territory row{?s} across
      {nrow(drop_log)} label{?s}: {summary_txt}."
    ),
    class = "whep_inform_polity_drops",
    drop_log = drop_log
  )
}

.harm_empty_result <- function(data, polity_col, aggregates, drop_log_path) {
  out <- tibble::as_tibble(data)
  out[[polity_col]] <- character(0)
  if (identical(aggregates, "flag")) {
    out$harmonize_status <- character(0)
    out$drop_reason <- character(0)
  }
  drop_log <- .harm_empty_drop_log()
  if (!is.null(drop_log_path)) {
    .harm_write_drop_log(drop_log, drop_log_path)
  }
  out <- whep_carry_access(out, data)
  attr(out, "polity_drop_log") <- drop_log
  out
}

.harm_write_drop_log <- function(drop_log, path) {
  parent <- dirname(path)
  if (nzchar(parent) && !dir.exists(parent)) {
    fs::dir_create(parent)
  }
  readr::write_csv(drop_log, path)
}

.harm_validate_key_vec <- function(
  vals,
  target,
  allow_na,
  check_registry,
  allow_aggregate
) {
  if (length(vals) == 0L) {
    return(invisible(NULL))
  }
  n_na <- sum(is.na(vals))
  if (!allow_na && n_na > 0L) {
    cli::cli_abort(
      c(
        "Polity key validation failed for {target}.",
        x = "{n_na} missing (`NA`) polity key{?s} found while
        {.code allow_na = FALSE}."
      ),
      class = "whep_error_invalid_polity_key",
      invalid_keys = NA_character_
    )
  }
  non_na <- vals[!is.na(vals)]
  if (length(non_na) == 0L) {
    return(invisible(NULL))
  }
  u_vals <- unique(non_na)
  pat <- .harm_polity_pattern()
  bad_fmt <- sort(u_vals[!grepl(pat, u_vals)])
  if (length(bad_fmt) > 0L) {
    cli::cli_abort(
      c(
        "Polity key format validation failed for {target}.",
        x = "{length(bad_fmt)} invalid key{?s}: {.val {bad_fmt}}.",
        i = "Expected canonical WHEP polity codes matching {.code {pat}}
        (e.g. {.val ESP-1800-2025})."
      ),
      class = "whep_error_invalid_polity_key",
      invalid_keys = bad_fmt
    )
  }
  if (check_registry) {
    live_codes <- .harm_live_polity_codes()
    unknown <- sort(setdiff(u_vals, live_codes))
    if (length(unknown) > 0L) {
      cli::cli_abort(
        c(
          "Polity key registry validation failed for {target}.",
          x = "{length(unknown)} code{?s} not found among live
          {.code whep::polities}: {.val {unknown}}."
        ),
        class = "whep_error_invalid_polity_key",
        invalid_keys = unknown
      )
    }
  }
  if (!allow_aggregate) {
    agg_codes <- .harm_agg_polity_codes()
    bad_agg <- sort(intersect(u_vals, agg_codes))
    if (length(bad_agg) > 0L) {
      cli::cli_abort(
        c(
          "Aggregate polity key{?s} disallowed in {target}.",
          x = "{length(bad_agg)} aggregate polity code{?s} found while
          {.code allow_aggregate = FALSE}: {.val {bad_agg}}."
        ),
        class = "whep_error_invalid_polity_key",
        invalid_keys = bad_agg
      )
    }
  }
  invisible(NULL)
}

.harm_default_drops <- function() {
  entries <- list(
    continent = c(
      "Africa",
      "Asia",
      "Europe",
      "Americas",
      "North America",
      "South America",
      "Oceania",
      "Antarctica"
    ),
    macro_region = c(
      "Northern Africa",
      "North Africa",
      "Sub-Saharan Africa",
      "Eastern Africa",
      "East Africa",
      "Middle Africa",
      "Central Africa",
      "Southern Africa",
      "Western Africa",
      "West Africa",
      "Central Asia",
      "Eastern Asia",
      "East Asia",
      "Southern Asia",
      "South Asia",
      "South-Eastern Asia",
      "South East Asia",
      "Southeast Asia",
      "Western Asia",
      "West Asia",
      "Eastern Europe",
      "Northern Europe",
      "Southern Europe",
      "Western Europe",
      "Central Europe",
      "Central and Eastern Europe",
      "Northern America",
      "Central America",
      "Latin America",
      "Latin America and the Caribbean",
      "Caribbean",
      "Australia and New Zealand",
      "Melanesia",
      "Polynesia",
      "Middle East",
      "Middle East and North Africa",
      "MENA"
    ),
    world_total = c(
      "World",
      "WLD",
      "Global",
      "Globe",
      "Total",
      "World Total",
      "Grand Total",
      "All countries",
      "All regions",
      "All areas",
      "Earth"
    ),
    country_group = c(
      "Annex I",
      "Annex I countries",
      "Annex I parties",
      "Non-Annex I",
      "Non-Annex I countries",
      "Non-Annex I parties",
      "Annex B",
      "Annex II",
      "OECD",
      "OECD countries",
      "OECD Europe",
      "OECD Americas",
      "OECD Asia Oceania",
      "Non-OECD",
      "Non-OECD countries",
      "EU",
      "EU-27",
      "EU27",
      "EU-28",
      "EU28",
      "EU-15",
      "EU15",
      "European Union",
      "European Union (27)",
      "European Union (28)",
      "European Union (15)",
      "Euro area",
      "Eurozone",
      "G7",
      "G8",
      "G20",
      "BRICS",
      "OPEC",
      "EFTA",
      "CIS",
      "ASEAN",
      "MERCOSUR",
      "LDC",
      "LDCs",
      "Least Developed Countries",
      "LLDC",
      "LLDCs",
      "Land Locked Developing Countries",
      "Landlocked Developing Countries",
      "SIDS",
      "Small Island Developing States",
      "LIFDC",
      "LIFDCs",
      "Low Income Food Deficit Countries",
      "NFIDC",
      "NFIDCs",
      "Net Food Importing Developing Countries",
      "Developing countries",
      "Developed countries",
      "Developing regions",
      "Developed regions",
      "High income",
      "Upper middle income",
      "Lower middle income",
      "Low income",
      "Middle income",
      "High-income countries",
      "Low-income countries",
      "Middle-income countries"
    ),
    bunker_non_territorial = c(
      "ANTARCTIC FISHERIES",
      "International Bunkers",
      "Bunkers",
      "Bunker Fuels",
      "International Aviation",
      "Aviation Bunkers",
      "International Marine",
      "International Marine Bunkers",
      "Marine Bunkers",
      "International Maritime",
      "International Shipping",
      "International Transport",
      "International Navigation",
      "High Seas",
      "International Waters",
      "Atlantic Ocean",
      "Pacific Ocean",
      "Indian Ocean",
      "Arctic Ocean",
      "Southern Ocean",
      "Antarctic"
    ),
    unallocated_placeholder = c(
      "Unknown",
      "Unallocated",
      "Unspecified",
      "Not specified",
      "Not elsewhere specified",
      "NES",
      "Other",
      "Other countries",
      "Other regions",
      "Other areas",
      "Others",
      "Others (adjustment)",
      "Neutral Zone",
      "Areas NES",
      "World NES"
    ),
    missing_or_blank = c("", NA_character_)
  )
  labels <- unlist(entries, use.names = FALSE)
  reasons <- rep(names(entries), lengths(entries))
  tibble::tibble(
    label = labels,
    reason = reasons,
    source = rep("whep_default", length(labels))
  )
}
