#' Check a table against a declarative schema.
#'
#' @description
#' Validate a tibble against a serializable schema and return one row of
#' diagnostics per violation. The input is never modified, so this is the
#' read-only counterpart of [ensure_columns()], which *coerces* a table to a
#' typed prototype. Use [ensure_columns()] to reach a schema and
#' `check_table_schema()` to prove a table is already there.
#'
#' The schema is plain data — nested lists of scalars and atomic vectors — so
#' it round-trips through `yaml` or `jsonlite` unchanged and can live next to
#' the artifact it describes. Project vocabularies and scientific bounds stay
#' in the caller's schema; this function hard-codes none of them.
#'
#' @section Schema representation:
#' A list with these fields, all optional except `columns`:
#'
#' - `columns`: An *ordered* list of column specifications (see below). A
#'   list, not a named list, so the declared order survives any
#'   serialization. May be empty.
#' - `key`: Character vector of column names that must jointly be unique.
#'   Every name must be declared in `columns`.
#' - `extra_columns`: `"allow"` (default) or `"forbid"` for columns the
#'   schema does not declare.
#' - `column_order`: `"ignore"` (default) or `"strict"`. Under `"strict"`
#'   the declared columns that are present must appear in the declared
#'   relative order.
#' - `allow_empty`: Whether a zero-row table is acceptable. `TRUE` by
#'   default; set `FALSE` to flag an empty result.
#'
#' Each column specification is a list with:
#'
#' - `name`: Column name. Required.
#' - `type`: One of `"logical"`, `"integer"`, `"double"`, `"character"`,
#'   `"Date"`, `"list"` or `"any"`. Required. Types are compared exactly
#'   (`vctrs::vec_is()`): an `integer` column does not satisfy `"double"`.
#'   `"any"` skips the type check.
#' - `required`: Whether the column must be present. `TRUE` by default.
#' - `allow_missing`: Whether `NA` is acceptable. `TRUE` by default.
#' - `min`, `max`: Inclusive bounds, for `"integer"`, `"double"` and
#'   `"Date"` only.
#' - `allowed`: Permitted values, i.e. a caller-owned vocabulary.
#' - `unique`: Whether values must be unique within the column. `FALSE` by
#'   default.
#' - `severity`: `"error"` (default) or `"warning"` for every diagnostic
#'   attributed to this column.
#'
#' `min`, `max`, `allowed`, `unique` and `allow_missing = FALSE` do not apply
#' to `"list"` or `"any"` columns. Unknown fields, at either level, abort
#' rather than being ignored, so a mistyped `minimum` cannot silently disable
#' a bound.
#'
#' @section Diagnostics:
#' One row per violation, ordered deterministically: table-scope rules
#' first, then each declared column in schema order (by row, then rule),
#' then undeclared columns in input order, then key duplicates. Columns:
#'
#' - `row`: Row index in `data`, `NA` for table- and column-scope rules.
#' - `column`: Column name, `NA` for table-scope rules.
#' - `rule`: One of `"empty_table"`, `"column_order"`, `"missing_column"`,
#'   `"unexpected_column"`, `"type_mismatch"`, `"missing_value"`,
#'   `"below_min"`, `"above_max"`, `"not_allowed"`, `"duplicate_value"`,
#'   `"duplicate_key"`.
#' - `value`: The offending value, formatted, `NA` where no single value is
#'   at fault.
#' - `severity`: `"error"` or `"warning"`, from the column specification.
#'   Table-scope rules are always `"error"`.
#' - `detail`: Human-readable context.
#'
#' A column whose type does not match reports `type_mismatch` and its value
#' rules are skipped, so a wrongly typed column yields one diagnostic rather
#' than one per row.
#'
#' @param data Table to validate. Not modified.
#' @param schema Declarative schema, as described above.
#'
#' @return A tibble of diagnostics, empty when `data` conforms.
#'
#' @export
#'
#' @examples
#' # A keyed long table with a vocabulary and a scientific bound.
#' schema <- list(
#'   columns = list(
#'     list(name = "year", type = "integer", min = 1961, max = 2023),
#'     list(name = "area_code", type = "integer", allow_missing = FALSE),
#'     list(
#'       name = "source",
#'       type = "character",
#'       allowed = c("FAOSTAT_prod", "LUH2")
#'     ),
#'     list(name = "value", type = "double", min = 0)
#'   ),
#'   key = c("year", "area_code")
#' )
#' data <- tibble::tibble(
#'   year = c(2000L, 2000L, 1900L),
#'   area_code = c(4L, 4L, 8L),
#'   source = c("FAOSTAT_prod", "guess", "LUH2"),
#'   value = c(1, -2, 3)
#' )
#' check_table_schema(data, schema)
#'
#' # The schema is data: it survives a YAML round trip unchanged.
#' identical(
#'   check_table_schema(data, yaml::yaml.load(yaml::as.yaml(schema))),
#'   check_table_schema(data, schema)
#' )
#'
#' # A structurally different schema: closed column set, strict order,
#' # no key, a non-empty requirement and a list column.
#' manifest_schema <- list(
#'   columns = list(
#'     list(name = "built_at", type = "Date"),
#'     list(name = "inputs", type = "list")
#'   ),
#'   extra_columns = "forbid",
#'   column_order = "strict",
#'   allow_empty = FALSE
#' )
#' check_table_schema(tibble::tibble(inputs = list()), manifest_schema)
check_table_schema <- function(data, schema) {
  .validate_schema_data(data)
  spec <- .parse_table_schema(schema)
  col_diags <- lapply(spec$columns, .schema_column_diagnostics, data = data)
  parts <- c(
    list(.schema_empty_diagnostic(data, spec)),
    list(.schema_order_diagnostic(data, spec)),
    col_diags,
    list(.schema_extra_diagnostics(data, spec)),
    list(.schema_key_diagnostics(data, spec))
  )
  .schema_rbind_diags(parts)
}

#' Assert that a table conforms to a declarative schema.
#'
#' @description
#' Build-time gate over a tabular artifact. Aborts when
#' [check_table_schema()] reports any `"error"` diagnostic and warns when it
#' reports only `"warning"` ones, so a table that has silently lost a
#' column, changed type or gained duplicate keys fails at the moment it is
#' produced instead of downstream. Returns its input, so it can sit inside a
#' pipeline without changing the value that flows through.
#'
#' @inheritParams check_table_schema
#' @param arg Name of the validated object, used in messages.
#'
#' @return Invisibly, `data`, unchanged. Called for its side effect of
#'   aborting on violation.
#'
#' @export
#'
#' @examples
#' schema <- list(
#'   columns = list(
#'     list(name = "year", type = "integer"),
#'     list(name = "value", type = "double", min = 0)
#'   ),
#'   key = "year"
#' )
#' data <- tibble::tibble(year = c(2000L, 2001L), value = c(1, 2))
#' assert_table_schema(data, schema)
assert_table_schema <- function(data, schema, arg = "data") {
  diagnostics <- check_table_schema(data, schema)
  if (nrow(diagnostics) == 0L) {
    return(invisible(data))
  }
  sev <- diagnostics$severity
  warn_idx <- which(sev == "warning")
  if (length(warn_idx) > 0L) {
    .warn_schema_diagnostics(vctrs::vec_slice(diagnostics, warn_idx), arg)
  }
  err_idx <- which(sev == "error")
  if (length(err_idx) > 0L) {
    .abort_schema_diagnostics(vctrs::vec_slice(diagnostics, err_idx), arg)
  }
  invisible(data)
}

#' Build a typed zero-row table from a declarative schema.
#'
#' @description
#' Turn the same serializable schema [check_table_schema()] validates into
#' the zero-row tibble it describes: the declared column names, in the
#' declared order, each with the declared type and no rows. The result
#' passes [check_table_schema()] by construction, because both functions
#' resolve the schema through one parser, so a prototype and the validator
#' that judges it cannot drift apart.
#'
#' This is the missing half of [ensure_columns()], which *needs* a zero-row
#' prototype tibble and cannot be handed a schema. Declare the schema once
#' as data — in a YAML file beside the artifact, say — then
#' `empty_table_from_schema()` for the prototype, [ensure_columns()] to
#' coerce a table onto it, and [assert_table_schema()] to prove the result.
#'
#' @section Types:
#' `"logical"`, `"integer"`, `"double"`, `"character"`, `"Date"` and
#' `"list"` produce a column of exactly that type. `"any"` declares that the
#' schema does not constrain the type, so there is no type to build: the
#' column is created as `logical()`, the type of a bare `NA` and the one any
#' later cast widens from. Fields other than `name` and `type` (`min`,
#' `allowed`, `key`, ...) constrain values, of which a zero-row table has
#' none, so they only have to parse.
#'
#' A schema with `allow_empty = FALSE` has no valid empty table, and is
#' rejected rather than returning one that fails its own validation.
#'
#' @inheritParams check_table_schema
#'
#' @return A zero-row tibble with one column per declared column, in
#'   declared order. A schema declaring no columns yields a 0x0 tibble.
#'
#' @export
#'
#' @examples
#' schema <- list(
#'   columns = list(
#'     list(name = "year", type = "integer", min = 1961, max = 2023),
#'     list(name = "area_code", type = "integer"),
#'     list(name = "source", type = "character"),
#'     list(name = "value", type = "double", min = 0)
#'   ),
#'   key = c("year", "area_code")
#' )
#' prototype <- empty_table_from_schema(schema)
#' prototype
#'
#' # It is a prototype: `ensure_columns()` coerces a partial table onto it.
#' ensure_columns(tibble::tibble(year = 2020L, value = 1.5), prototype)
#'
#' # And it conforms to the schema it was built from.
#' nrow(check_table_schema(prototype, schema))
empty_table_from_schema <- function(schema) {
  spec <- .parse_table_schema(schema)
  if (!spec$allow_empty) {
    .schema_abort(
      c(
        "{.arg schema} sets {.code allow_empty = FALSE}.",
        "i" = "It has no valid empty table, so none is built."
      ),
      "whep_error_schema_no_empty"
    )
  }
  spec$columns |>
    purrr::map(.schema_empty_column) |>
    purrr::set_names(purrr::map_chr(spec$columns, "name")) |>
    tibble::as_tibble()
}

# --- Schema primitives ---
#
# `.parse_table_schema()` and `.schema_type_prototype()` are the shared
# schema seam of the declarative-schema family (whep#372-#375): the typed
# empty-table constructor (#374) resolves a schema through them rather than
# re-reading the raw list, so the constructor and the validator agree on the
# supported types, the field vocabulary and the column order. They stay
# private on purpose: the parsed spec is an internal representation, and the
# public surface a caller needs is `empty_table_from_schema()` itself.

.schema_types <- c(
  "logical",
  "integer",
  "double",
  "character",
  "Date",
  "list",
  "any"
)

.schema_column_fields <- c(
  "name",
  "type",
  "required",
  "allow_missing",
  "min",
  "max",
  "allowed",
  "unique",
  "severity"
)

.schema_value_types <- c(
  "logical",
  "integer",
  "double",
  "character",
  "Date"
)

.schema_ordered_types <- c("integer", "double", "Date")

# Built once, at package build time, and handed out as a value. Every rule that
# finds nothing returns it, so a check builds it ~5 times per declared column:
# constructing a fresh tibble each time was half the cost of validating a
# clean table. Sharing it is safe because R copies a tibble on modification,
# so no caller can change the one the others receive.
.schema_diagnostics_empty <- tibble::tibble(
  row = integer(),
  column = character(),
  rule = character(),
  value = character(),
  severity = character(),
  detail = character()
)

.schema_diagnostics_prototype <- function() {
  .schema_diagnostics_empty
}

.schema_type_prototype <- function(type) {
  switch(
    type,
    logical = logical(),
    integer = integer(),
    double = double(),
    character = character(),
    Date = as.Date(character()),
    list = list(),
    any = NULL
  )
}

.schema_empty_column <- function(column) {
  if (column$type == "any") {
    return(logical())
  }
  column$prototype
}

.schema_abort <- function(message, class, env = rlang::caller_env()) {
  cli::cli_abort(
    message,
    class = c(class, "whep_error_table_schema"),
    call = env,
    .envir = env
  )
}

.validate_schema_data <- function(data) {
  if (!is.data.frame(data)) {
    .schema_abort(
      "{.arg data} must be a data frame or tibble.",
      "whep_error_schema_input"
    )
  }
  names_seen <- names(data)
  duplicates <- unique(names_seen[duplicated(names_seen)])
  if (length(duplicates) > 0) {
    .schema_abort(
      "{.arg data} has duplicate column{?s}: {.field {duplicates}}.",
      "whep_error_schema_input"
    )
  }
}

.parse_table_schema <- function(schema) {
  if (!is.list(schema) || is.data.frame(schema)) {
    .schema_abort(
      "{.arg schema} must be a list.",
      "whep_error_schema_spec"
    )
  }
  .check_schema_fields(
    schema,
    c(
      "columns",
      "key",
      "extra_columns",
      "column_order",
      "allow_empty"
    )
  )
  columns <- .parse_schema_columns(schema$columns)

  list(
    columns = columns,
    key = .parse_schema_key(schema$key, columns),
    extra_columns = .parse_schema_choice(
      schema$extra_columns,
      c("allow", "forbid"),
      "schema",
      "extra_columns"
    ),
    column_order = .parse_schema_choice(
      schema$column_order,
      c("ignore", "strict"),
      "schema",
      "column_order"
    ),
    allow_empty = .parse_schema_flag(
      schema$allow_empty,
      TRUE,
      "schema",
      "allow_empty"
    )
  )
}

.check_schema_fields <- function(x, allowed, where = "schema") {
  field_names <- names(x)
  if (length(x) > 0 && (is.null(field_names) || any(field_names == ""))) {
    .schema_abort(
      "Every field of {.field {where}} must be named.",
      "whep_error_schema_spec"
    )
  }
  unknown <- setdiff(field_names, allowed)
  if (length(unknown) > 0) {
    .schema_abort(
      c(
        "Unknown {cli::qty(length(unknown))}field{?s} in \\
         {.field {where}}: {.field {unknown}}.",
        "i" = "Supported: {.field {allowed}}."
      ),
      "whep_error_schema_spec"
    )
  }
}

.parse_schema_columns <- function(columns) {
  if (is.null(columns) || !is.list(columns) || !is.null(names(columns))) {
    .schema_abort(
      c(
        "{.field schema$columns} must be an unnamed list of columns.",
        "i" = "An unnamed list keeps the declared column order serializable."
      ),
      "whep_error_schema_spec"
    )
  }
  parsed <- purrr::imap(columns, .parse_schema_column)
  declared <- purrr::map_chr(parsed, "name")
  duplicates <- unique(declared[duplicated(declared)])
  if (length(duplicates) > 0) {
    .schema_abort(
      "{.field schema} declares {.field {duplicates}} more than once.",
      "whep_error_schema_spec"
    )
  }
  parsed
}

.parse_schema_column <- function(column, index) {
  where <- stringr::str_c("schema$columns[[", index, "]]")
  if (!is.list(column)) {
    .schema_abort(
      "{.field {where}} must be a list.",
      "whep_error_schema_spec"
    )
  }
  .check_schema_fields(column, .schema_column_fields, where)
  name <- .parse_schema_name(column$name, where)
  type <- .parse_schema_type(column$type, where)
  .check_schema_type_fields(column, type, where)

  list(
    name = name,
    type = type,
    prototype = .schema_type_prototype(type),
    required = .parse_schema_flag(column$required, TRUE, where, "required"),
    allow_missing = .parse_schema_flag(
      column$allow_missing,
      TRUE,
      where,
      "allow_missing"
    ),
    unique = .parse_schema_flag(column$unique, FALSE, where, "unique"),
    severity = .parse_schema_choice(
      column$severity,
      c("error", "warning"),
      where,
      "severity"
    ),
    min = .cast_schema_bound(column$min, type, where, "min"),
    max = .cast_schema_bound(column$max, type, where, "max"),
    allowed = .cast_schema_allowed(column$allowed, type, where)
  )
}

.parse_schema_name <- function(name, where) {
  ok <- rlang::is_string(name) && !is.na(name) && name != ""
  if (!ok) {
    .schema_abort(
      "{.field {where}$name} must be a non-empty string.",
      "whep_error_schema_spec"
    )
  }
  name
}

.parse_schema_type <- function(type, where) {
  if (is.null(type)) {
    types <- .schema_types
    .schema_abort(
      c(
        "{.field {where}} does not declare a {.field type}.",
        "i" = "Must be one of {.val {types}}."
      ),
      "whep_error_schema_spec"
    )
  }
  .parse_schema_choice(type, .schema_types, where, "type")
}

.parse_schema_choice <- function(value, values, where, field) {
  if (is.null(value)) {
    return(values[[1]])
  }
  if (!rlang::is_string(value) || !value %in% values) {
    .schema_abort(
      c(
        "{.field {where}} has an invalid {.field {field}}.",
        "i" = "Must be one of {.val {values}}."
      ),
      "whep_error_schema_spec"
    )
  }
  value
}

.parse_schema_flag <- function(value, default, where, field) {
  if (is.null(value)) {
    return(default)
  }
  if (!rlang::is_bool(value)) {
    .schema_abort(
      "{.field {where}${field}} must be {.val {TRUE}} or {.val {FALSE}}.",
      "whep_error_schema_spec"
    )
  }
  value
}

.parse_schema_key <- function(key, columns) {
  if (is.null(key)) {
    return(character())
  }
  if (!is.character(key) || anyNA(key)) {
    .schema_abort(
      "{.field schema$key} must be a character vector of column names.",
      "whep_error_schema_spec"
    )
  }
  unknown <- setdiff(key, purrr::map_chr(columns, "name"))
  if (length(unknown) > 0) {
    .schema_abort(
      "{.field schema$key} names {cli::qty(length(unknown))}undeclared \\
       column{?s}: {.field {unknown}}.",
      "whep_error_schema_spec"
    )
  }
  key
}

.check_schema_type_fields <- function(column, type, where) {
  value_only <- c("allowed", "unique")
  present <- names(column)
  bad <- character()
  if (!type %in% .schema_ordered_types) {
    bad <- c(bad, intersect(present, c("min", "max")))
  }
  if (!type %in% .schema_value_types) {
    bad <- c(bad, intersect(present, value_only))
    if (isFALSE(column$allow_missing)) {
      bad <- c(bad, "allow_missing")
    }
  }
  if (length(bad) > 0) {
    fields <- unique(bad)
    ordered <- .schema_ordered_types
    comparable <- .schema_value_types
    .schema_abort(
      c(
        "{.field {where}} sets {.field {fields}} on a {.val {type}}.",
        "i" = "Bounds need {.val {ordered}}; value rules \\
               need {.val {comparable}}."
      ),
      "whep_error_schema_spec"
    )
  }
}

.cast_schema_bound <- function(value, type, where, field) {
  if (is.null(value)) {
    return(NULL)
  }
  if (vctrs::vec_size(value) != 1L) {
    .schema_abort(
      "{.field {where}${field}} must be a single value.",
      "whep_error_schema_spec"
    )
  }
  casted <- .cast_schema_value(value, type, where, field)
  bad <- is.na(casted) ||
    (type == "Date" && !is.finite(unclass(casted)))
  if (bad) {
    .schema_abort(
      "{.field {where}${field}} must be a non-missing {.val {type}} bound.",
      "whep_error_schema_spec"
    )
  }
  casted
}

.cast_schema_allowed <- function(value, type, where) {
  if (is.null(value)) {
    return(NULL)
  }
  if (vctrs::vec_size(value) == 0L) {
    .schema_abort(
      "{.field {where}$allowed} must list at least one value.",
      "whep_error_schema_spec"
    )
  }
  .cast_schema_value(value, type, where, "allowed")
}

.cast_schema_value <- function(value, type, where, field) {
  if (type == "Date") {
    return(.cast_schema_date(value, where, field))
  }
  tryCatch(
    vctrs::vec_cast(value, .schema_type_prototype(type)),
    error = function(cnd) {
      .schema_abort(
        c(
          "{.field {where}${field}} is not a {.val {type}}.",
          "i" = "Declare it in the column's own type."
        ),
        "whep_error_schema_spec"
      )
    }
  )
}

.cast_schema_date <- function(value, where, field) {
  if (inherits(value, "Date")) {
    return(vctrs::vec_cast(value, .schema_type_prototype("Date")))
  }
  if (!is.object(value) && is.numeric(value)) {
    non_na <- value[!is.na(value)]
    bad_num <- any(is.nan(value)) ||
      any(!is.finite(non_na)) ||
      any(non_na != trunc(non_na))
    if (!bad_num) {
      return(as.Date(as.numeric(value), origin = "1970-01-01"))
    }
  }
  if (!is.object(value) && is.character(value)) {
    out <- rep(as.Date(NA), length(value))
    ok_idx <- !is.na(value)
    non_na <- value[ok_idx]
    iso_ok <- stringr::str_detect(non_na, "^[0-9]{4}-[0-9]{2}-[0-9]{2}$")
    if (all(iso_ok)) {
      parsed <- as.Date(non_na, format = "%Y-%m-%d")
      cal_ok <- !is.na(parsed) & format(parsed, "%Y-%m-%d") == non_na
      if (all(cal_ok)) {
        out[ok_idx] <- parsed
        return(out)
      }
    }
  }
  if (!is.object(value) && is.logical(value) && all(is.na(value))) {
    return(rep(as.Date(NA), length(value)))
  }
  .schema_abort(
    c(
      "{.field {where}${field}} is not a {.val Date}.",
      "i" = paste0(
        "Declare a {.cls Date}, an ISO {.val YYYY-MM-DD} string, ",
        "or integer epoch days."
      )
    ),
    "whep_error_schema_spec"
  )
}

.schema_diagnostic <- function(rule, detail, column, severity, row, value) {
  tibble::tibble(
    row = vctrs::vec_cast(row, integer()),
    column = column,
    rule = rule,
    value = value,
    severity = severity,
    detail = detail
  )
}

.schema_empty_diagnostic <- function(data, spec) {
  if (spec$allow_empty || nrow(data) > 0) {
    return(.schema_diagnostics_prototype())
  }
  .schema_diagnostic(
    rule = "empty_table",
    detail = "the schema requires at least one row",
    column = NA_character_,
    severity = "error",
    row = NA_integer_,
    value = NA_character_
  )
}

.schema_order_diagnostic <- function(data, spec) {
  declared <- purrr::map_chr(spec$columns, "name")
  present <- intersect(declared, names(data))
  actual <- intersect(names(data), declared)
  if (spec$column_order == "ignore" || identical(present, actual)) {
    return(.schema_diagnostics_prototype())
  }
  .schema_diagnostic(
    rule = "column_order",
    detail = stringr::str_c(
      "declared order ",
      stringr::str_c(present, collapse = ", "),
      "; found ",
      stringr::str_c(actual, collapse = ", ")
    ),
    column = NA_character_,
    severity = "error",
    row = NA_integer_,
    value = NA_character_
  )
}

.schema_extra_diagnostics <- function(data, spec) {
  declared <- purrr::map_chr(spec$columns, "name")
  extra <- setdiff(names(data), declared)
  if (spec$extra_columns == "allow" || length(extra) == 0) {
    return(.schema_diagnostics_prototype())
  }
  .schema_diagnostic(
    rule = "unexpected_column",
    detail = "the schema forbids undeclared columns",
    column = extra,
    severity = "error",
    row = NA_integer_,
    value = NA_character_
  )
}

.schema_column_diagnostics <- function(column, data) {
  if (!rlang::has_name(data, column$name)) {
    return(.schema_missing_diagnostic(column))
  }
  values <- .subset2(data, column$name)
  mismatch <- .schema_type_diagnostic(values, column)
  if (!is.null(mismatch) && nrow(mismatch) > 0L) {
    return(mismatch)
  }
  bounds <- .schema_bound_diags(values, column)
  found <- .schema_rbind_diags(c(
    list(.schema_missing_value_rows(values, column)),
    bounds,
    list(.schema_allowed_rows(values, column)),
    list(.schema_unique_rows(values, column))
  ))
  # Nothing to order in an empty or single-row result, and a clean column --
  # the common case -- is empty: skipping the no-op sort is most of the
  # remaining cost of a check.
  if (nrow(found) < 2L) {
    return(found)
  }
  ord <- order(found$row, found$rule, method = "radix")
  vctrs::vec_slice(found, ord)
}

.schema_rbind_diags <- function(parts) {
  non_empty <- vapply(
    parts,
    function(x) !is.null(x) && nrow(x) > 0L,
    logical(1L)
  )
  parts <- parts[non_empty]
  if (length(parts) == 0L) {
    return(.schema_diagnostics_prototype())
  }
  if (length(parts) == 1L) {
    return(parts[[1L]])
  }
  dt <- data.table::rbindlist(parts)
  tibble::new_tibble(as.list(dt), nrow = nrow(dt))
}

.schema_missing_diagnostic <- function(column) {
  if (!column$required) {
    return(NULL)
  }
  .schema_diagnostic(
    rule = "missing_column",
    detail = stringr::str_c("the schema requires a ", column$type, " column"),
    column = column$name,
    severity = column$severity,
    row = NA_integer_,
    value = NA_character_
  )
}

.schema_type_diagnostic <- function(values, column) {
  if (column$type == "any" || vctrs::vec_is(values, column$prototype)) {
    return(NULL)
  }
  .schema_diagnostic(
    rule = "type_mismatch",
    detail = stringr::str_c("declared ", column$type),
    column = column$name,
    severity = column$severity,
    row = NA_integer_,
    value = vctrs::vec_ptype_full(values)
  )
}

.schema_missing_value_rows <- function(values, column) {
  if (column$allow_missing || !anyNA(values)) {
    return(NULL)
  }
  .schema_flagged_indices(
    which(is.na(values)),
    values,
    column,
    "missing_value",
    "the column forbids missing values"
  )
}

.schema_bound_diags <- function(values, column) {
  has_min <- !is.null(column$min)
  has_max <- !is.null(column$max)
  if ((!has_min && !has_max) || length(values) == 0L) {
    return(list())
  }
  raw_vals <- if (column$type == "Date") unclass(values) else values
  out <- list()
  if (has_min) {
    v_min <- min(raw_vals)
    if (is.na(v_min)) {
      v_min <- suppressWarnings(min(raw_vals, na.rm = TRUE))
    }
    b_min <- if (column$type == "Date") unclass(column$min) else column$min
    if (v_min < b_min) {
      out[[length(out) + 1L]] <- .schema_flagged_indices(
        which(raw_vals < b_min),
        values,
        column,
        "below_min",
        stringr::str_c("min is ", .schema_format(column$min))
      )
    }
  }
  if (has_max) {
    v_max <- max(raw_vals)
    if (is.na(v_max)) {
      v_max <- suppressWarnings(max(raw_vals, na.rm = TRUE))
    }
    b_max <- if (column$type == "Date") unclass(column$max) else column$max
    if (v_max > b_max) {
      out[[length(out) + 1L]] <- .schema_flagged_indices(
        which(raw_vals > b_max),
        values,
        column,
        "above_max",
        stringr::str_c("max is ", .schema_format(column$max))
      )
    }
  }
  out
}

.schema_allowed_rows <- function(values, column) {
  if (is.null(column$allowed) || length(values) == 0L) {
    return(NULL)
  }
  if (column$type == "character") {
    allowed_ok <- c(column$allowed, NA_character_)
    hit <- data.table::chmatch(values, allowed_ok, nomatch = 0L)
    if (all(hit > 0L)) {
      return(NULL)
    }
    cand <- which(hit == 0L)
    bad <- cand[!vctrs::vec_in(values[cand], column$allowed)]
  } else {
    na_val <- vctrs::vec_cast(NA, column$prototype)
    allowed_ok <- c(column$allowed, na_val)
    hit <- match(values, allowed_ok, nomatch = 0L)
    if (all(hit > 0L)) {
      return(NULL)
    }
    cand <- which(hit == 0L)
    vals_cand <- vctrs::vec_slice(values, cand)
    bad <- cand[!is.na(vals_cand) & !vctrs::vec_in(vals_cand, column$allowed)]
  }
  if (length(bad) == 0L) {
    return(NULL)
  }
  .schema_flagged_indices(
    bad,
    values,
    column,
    "not_allowed",
    stringr::str_c(
      "allowed: ",
      stringr::str_c(.schema_format(column$allowed), collapse = ", ")
    )
  )
}

.schema_unique_rows <- function(values, column) {
  if (!column$unique || length(values) < 2L) {
    return(NULL)
  }
  has_dup <- if (
    !is.object(values) &&
      is.null(dim(values)) &&
      (is.character(values) || is.integer(values) || is.logical(values))
  ) {
    anyDuplicated(values) > 0L
  } else {
    vctrs::vec_duplicate_any(values)
  }
  if (!has_dup) {
    return(NULL)
  }
  .schema_flagged_indices(
    which(vctrs::vec_duplicate_detect(values)),
    values,
    column,
    "duplicate_value",
    "the column must be unique"
  )
}

.schema_flagged_indices <- function(rows, values, column, rule, detail) {
  if (length(rows) == 0L) {
    return(NULL)
  }
  .schema_diagnostic(
    rule = rule,
    detail = detail,
    column = column$name,
    severity = column$severity,
    row = rows,
    value = .schema_format(vctrs::vec_slice(values, rows))
  )
}

.schema_key_diagnostics <- function(data, spec) {
  key <- spec$key
  if (length(key) == 0L || !all(key %in% names(data)) || nrow(data) < 2L) {
    return(NULL)
  }
  col_list <- stats::setNames(
    lapply(key, function(col) .subset2(data, col)),
    key
  )
  keys <- tibble::new_tibble(col_list, nrow = nrow(data))
  if (!vctrs::vec_duplicate_any(keys)) {
    return(NULL)
  }
  rows <- which(vctrs::vec_duplicate_detect(keys))
  .schema_diagnostic(
    rule = "duplicate_key",
    detail = stringr::str_c(
      "key (",
      stringr::str_c(key, collapse = ", "),
      ") must be unique"
    ),
    column = NA_character_,
    severity = "error",
    row = rows,
    value = .schema_key_labels(col_list, rows)
  )
}

.schema_key_labels <- function(col_list, rows) {
  formatted <- lapply(col_list, function(col) {
    .schema_format(vctrs::vec_slice(col, rows))
  })
  if (length(formatted) == 1L) {
    return(formatted[[1L]])
  }
  do.call(paste, c(formatted, list(sep = " | ")))
}

.schema_format <- function(values) {
  values |>
    format(trim = TRUE, justify = "none") |>
    as.character() |>
    stringr::str_trunc(40)
}

.schema_rule_tally <- function(diagnostics) {
  counts <- table(diagnostics$rule)
  stringr::str_c(names(counts), " x", as.integer(counts)) |>
    stringr::str_c(collapse = ", ")
}

.schema_first_details <- function(diagnostics) {
  shown <- vctrs::vec_slice(diagnostics, seq_len(min(3L, nrow(diagnostics))))
  labels <- stringr::str_c(
    dplyr::coalesce(shown$column, "<table>"),
    ": ",
    shown$rule,
    dplyr::if_else(
      is.na(shown$row),
      "",
      stringr::str_c(" at row ", shown$row)
    ),
    " (",
    shown$detail,
    ")"
  )
  stringr::str_c("First: ", stringr::str_c(labels, collapse = "; "), ".")
}

.warn_schema_diagnostics <- function(diagnostics, arg) {
  if (nrow(diagnostics) == 0) {
    return(invisible(NULL))
  }
  n_warn <- nrow(diagnostics)
  tally <- .schema_rule_tally(diagnostics)
  detail <- .schema_first_details(diagnostics)
  cli::cli_warn(c(
    "{.arg {arg}} has {cli::qty(n_warn)}{n_warn} schema warning{?s}: {tally}.",
    "i" = "{detail}"
  ))
}

.abort_schema_diagnostics <- function(diagnostics, arg) {
  if (nrow(diagnostics) == 0) {
    return(invisible(NULL))
  }
  n_bad <- nrow(diagnostics)
  tally <- .schema_rule_tally(diagnostics)
  detail <- .schema_first_details(diagnostics)
  cli::cli_abort(
    c(
      "{.arg {arg}} does not conform to its schema.",
      "x" = "{cli::qty(n_bad)}{n_bad} violation{?s}: {tally}.",
      "i" = "{detail}"
    ),
    class = c("whep_error_schema_violation", "whep_error_table_schema"),
    call = rlang::caller_env()
  )
}

# Schema for a pipeline seam (whep#181): the columns a consumer reads, of any
# type, plus the key columns among them that must carry no NA. A key column's
# type is read off `data` itself, because a seam judges presence and
# completeness, not whether an upstream builder chose integer or double codes;
# only the NA rule needs a declared type. A NA key matters where the consumer
# discards it: `.get_io_dims()` builds its axes with `sort(unique())`, which
# drops NA, and `.tidy_to_matrix()` then filters the unmatched rows out, so a
# NA-coded row leaves the model without a message.
.seam_schema <- function(data, required, complete = character()) {
  columns <- purrr::map(required, function(name) {
    type <- if (name %in% complete) .schema_type_of(data[[name]]) else "any"
    spec <- list(name = name, type = type)
    if (type != "any") {
      spec$allow_missing <- FALSE
    }
    spec
  })
  list(columns = columns)
}

.schema_type_of <- function(x) {
  if (inherits(x, "Date")) {
    return("Date")
  }
  if (is.null(x) || is.factor(x) || !typeof(x) %in% .schema_value_types) {
    return("any")
  }
  typeof(x)
}
