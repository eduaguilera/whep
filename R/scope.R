#' Describe the scope of a footprint result.
#'
#' @description
#' Build a machine-readable scope record for a footprint: what is
#' measured, in which units, by which method, and under which
#' system boundary, allocation rule, data vintage and known
#' limitations. This is the ISO 14044 goal-and-scope made into an
#' attachable data object rather than prose, so a footprint result
#' always travels with the assumptions behind it.
#'
#' Attach it to a result with [attach_scope()] and read it back
#' with [get_scope()].
#'
#' @param stressor What is measured, e.g. `"cropland"`.
#' @param units Units of the footprint value, e.g. `"ha"`.
#' @param method Estimation method used, e.g. `"FABIO-MRIO"`. This
#'   mirrors the multi-method `method_<quantity>` columns recorded
#'   elsewhere in the package.
#' @param details Optional named list overriding any of:
#'   `boundary` (system boundary), `allocation` (allocation rule),
#'   `vintage` (data years) and `limitations` (free text).
#'
#' @return A one-row tibble with columns `stressor`, `units`,
#'   `method`, `boundary`, `allocation`, `vintage` and
#'   `limitations`.
#'
#' @export
#'
#' @examples
#' footprint_scope(
#'   stressor = "cropland",
#'   units = "ha",
#'   method = "FABIO-MRIO",
#'   details = list(vintage = "1850-2023", allocation = "mass")
#' )
footprint_scope <- function(
  stressor,
  units,
  method,
  details = list()
) {
  .validate_string1(stressor, "stressor")
  .validate_string1(units, "units")
  .validate_string1(method, "method")
  defaults <- list(
    boundary = "cradle-to-farm-gate",
    allocation = "mass",
    vintage = NA_character_,
    limitations = NA_character_
  )
  details <- .merge_scope_details(defaults, details)
  tibble::tibble(
    stressor = unname(stressor),
    units = unname(units),
    method = unname(method),
    boundary = details$boundary,
    allocation = details$allocation,
    vintage = details$vintage,
    limitations = details$limitations
  )
}

#' Attach a scope record to a result.
#'
#' @description
#' Store a scope record (from [footprint_scope()]) on an object as
#' an attribute, so the result carries its goal-and-scope with it.
#'
#' @param x Any R object, typically a footprint tibble.
#' @param scope Scope tibble from [footprint_scope()].
#'
#' @return `x`, unchanged except for an added `whep_scope`
#'   attribute.
#'
#' @export
#'
#' @examples
#' scope <- footprint_scope("cropland", "ha", "FABIO-MRIO")
#' result <- attach_scope(tibble::tibble(value = 1), scope)
#' get_scope(result)
attach_scope <- function(x, scope) {
  if (is.null(x)) {
    cli::cli_abort("{.arg x} must not be {.code NULL}.")
  }
  .validate_scope_record(scope)
  if (data.table::is.data.table(x)) {
    x <- data.table::copy(x)
  }
  attr(x, "whep_scope") <- scope
  x
}

#' Retrieve a result's scope record.
#'
#' @description
#' Return the scope record attached by [attach_scope()], or `NULL`
#' when none is present.
#'
#' @param x An object that may carry a `whep_scope` attribute.
#'
#' @return The scope tibble, or `NULL`.
#'
#' @export
#'
#' @examples
#' get_scope(tibble::tibble(value = 1))
get_scope <- function(x) {
  attr(x, "whep_scope", exact = TRUE)
}

# --- Helpers ---

.merge_scope_details <- function(defaults, details) {
  if (!is.list(details) || is.data.frame(details)) {
    cli::cli_abort("{.arg details} must be a named list.")
  }
  if (length(details) == 0L) {
    return(defaults)
  }
  nms <- names(details)
  if (is.null(nms) || anyNA(nms) || any(!nzchar(nms))) {
    cli::cli_abort("{.arg details} must be a named list.")
  }
  dups <- unique(nms[duplicated(nms)])
  if (length(dups) > 0L) {
    cli::cli_abort("Duplicate {.arg details} field{?s}: {.field {dups}}.")
  }
  unknown <- setdiff(nms, names(defaults))
  if (length(unknown) > 0L) {
    cli::cli_abort("Unknown {.arg details} field{?s}: {.field {unknown}}.")
  }
  # `utils::modifyList()` drops a field entirely when its override is
  # `NULL`, rather than keeping it set to `NULL` (`?modifyList`). A caller
  # explicitly overriding a detail with `NULL` then silently lost that
  # field from `defaults`, and `tibble()` later recycled every other
  # length-1 column down to the missing field's length-0 value, so
  # `footprint_scope()` returned a 0-row tibble instead of aborting or
  # keeping the field (whep#172). An explicit `NULL` override is treated
  # as "no value for this field", i.e. `NA`, since a scalar column cannot
  # hold `NULL` itself.
  defaults[nms] <- Map(.normalize_scope_detail, details, nms)
  defaults
}

.normalize_scope_detail <- function(value, field) {
  if (is.null(value)) {
    return(NA_character_)
  }
  if (is.list(value) || length(value) != 1L) {
    cli::cli_abort(
      "Detail {.field {field}} must be a single string or {.code NULL}."
    )
  }
  if (is.logical(value) && is.na(value)) {
    return(NA_character_)
  }
  if (!is.character(value)) {
    cli::cli_abort(
      "Detail {.field {field}} must be a single string or {.code NULL}."
    )
  }
  unname(value)
}

.validate_scope_record <- function(scope) {
  required <- c(
    "stressor",
    "units",
    "method",
    "boundary",
    "allocation",
    "vintage",
    "limitations"
  )
  if (
    !is.data.frame(scope) ||
      nrow(scope) != 1L ||
      !all(rlang::has_name(scope, required))
  ) {
    cli::cli_abort(
      "{.arg scope} must be a one-row scope record from {.fn footprint_scope}."
    )
  }
  cols <- .subset(scope, required)
  if (!all(vapply(cols, is.character, logical(1L)))) {
    cli::cli_abort("{.arg scope} columns must all be character vectors.")
  }
  .validate_string1(cols$stressor, "scope$stressor")
  .validate_string1(cols$units, "scope$units")
  .validate_string1(cols$method, "scope$method")
  invisible(NULL)
}

.validate_string1 <- function(value, arg) {
  if (
    !is.character(value) ||
      length(value) != 1L ||
      is.na(value) ||
      !nzchar(trimws(value))
  ) {
    cli::cli_abort("{.arg {arg}} must be one non-empty string.")
  }
}
