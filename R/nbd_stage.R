# Condition-capturing machinery for inst/scripts/run_nitrogen_balance.R's
# nbd_stage(). Split out from the script (rather than left at script scope)
# because the script executes its pipeline top to bottom the moment it is
# sourced -- so the only way to unit-test this without a live pin/raster
# environment is to keep the generic, reusable pieces here (whep#1288).
#
# nbd_stage() used to wrap every stage in
# suppressMessages(suppressWarnings(...)), which discarded each stage's
# reports entirely: the console never showed them and neither did the
# WHEP_NBD_OUT result, including the nitrogen-balance's own accounts of what
# it moved or dropped (.ni_report_reallocated(), .ni_warn_stranded_dropped(),
# .ni_report_unattributed() in R/n_balance_inputs.R; .warn_unclassified_feed()
# in R/feed_intake_redistribute.R). These two helpers let nbd_stage() capture
# each condition instead of suppressing it, so it can be recorded, printed and
# saved rather than lost.

# Run `expr`, muffling every warning and message it raises instead of losing
# them, and handing back what was said instead of discarding it.
#
# @param expr An expression to evaluate.
# @return A list with `value` (the result, or -- mirroring
#   `tryCatch(expr, error = function(e) e)` -- a condition of class `"error"`
#   if `expr` aborted; check with `inherits(value, "error")`),
#   `conditions`, a tibble with one row per captured warning or message, in
#   the order raised: `class` (`"warning"` or `"message"`) and `message` (its
#   text, trimmed of the trailing newline `message()` conditions carry), and
#   `warnings` / `messages`, the number of each the handlers saw.
#
# The two counts are kept apart from the capture on purpose (whep#1411): each
# handler counts its condition BEFORE trying to record it, so a capture that
# loses a condition leaves `warnings` larger than the warning rows of
# `conditions`. A reader of the balance manifest (.sjr_stage_complete(),
# R/sjos_n_run.R) treats exactly that disagreement as an incomplete capture;
# a count derived from the captured rows could never disagree with them.
.nbd_capture_conditions <- function(expr) {
  log <- new.env(parent = emptyenv())
  log$conditions <- list()
  log$counts <- c(warning = 0L, message = 0L)
  value <- withCallingHandlers(
    tryCatch(force(expr), error = function(e) e),
    warning = function(cnd) .nbd_log_condition(log, cnd, "warning"),
    message = function(cnd) .nbd_log_condition(log, cnd, "message")
  )
  list(
    value = value,
    conditions = .nbd_bind_conditions(log$conditions),
    warnings = log$counts[["warning"]],
    messages = log$counts[["message"]]
  )
}

# Count one condition, append it to `log$conditions` and muffle it, so it is
# recorded rather than printed. `log` is an environment, so the count and the
# append are visible to .nbd_capture_conditions() without a superassignment.
# The count comes first, so it stands even if recording the condition fails.
.nbd_log_condition <- function(log, cnd, class) {
  log$counts[[class]] <- log$counts[[class]] + 1L
  msg <- .nbd_condition_message(cnd)
  if (length(msg) > 0L) {
    log$conditions[[length(log$conditions) + 1L]] <- tibble::tibble(
      class = class,
      message = msg
    )
  }
  restart <- if (class == "warning") "muffleWarning" else "muffleMessage"
  if (!is.null(findRestart(restart))) {
    invokeRestart(restart)
  }
}

.nbd_condition_message <- function(cnd) {
  raw <- tryCatch(conditionMessage(cnd), error = function(e) character())
  if (is.null(raw) || length(raw) == 0L) {
    return(character())
  }
  txt <- as.character(raw)
  if (length(txt) > 1L) {
    txt <- paste(txt, collapse = "\n")
  }
  trimws(txt)
}

# dplyr::bind_rows(list()) already returns a zero-row tibble, but with no
# columns -- awkward for a caller filtering on `class`/`message` downstream,
# so the empty case gets the same two columns as the populated one.
.nbd_bind_conditions <- function(conditions) {
  if (length(conditions) == 0L) {
    return(tibble::tibble(class = character(), message = character()))
  }
  dplyr::bind_rows(conditions)
}

# Build one coverage-table row for nbd_stage(), including the conditions
# .nbd_capture_conditions() captured as a nested tibble -- so a caller reading
# the WHEP_NBD_OUT result (or `dplyr::bind_rows()` of many stages) can recover
# what each stage warned or reported, not only its status.
#
# @param label Stage label.
# @param status `"ok"`, `"FAIL"` or `"skip"`.
# @param seconds Elapsed seconds.
# @param rows Row or list length of the stage's value, or `NA_integer_`.
# @param detail Error message or skip reason, or `NA_character_`.
# @param conditions A tibble from `.nbd_capture_conditions()` (`class`,
#   `message`), or `NULL` for a stage that never ran (a skip).
# @param counts The `warnings` and `messages` counts of
#   `.nbd_capture_conditions()`, as a list. `NULL` for a stage that never ran,
#   which raised nothing, so both are zero. A stage that ran but passes no
#   counts gets `NA`: an uncounted stage, which the balance manifest's reader
#   takes as an incomplete capture rather than as a clean one.
# @return A one-row tibble: `input`, `status`, `seconds`, `rows`, `detail`,
#   `warnings`, `messages` and `conditions` (a list-column holding that
#   tibble).
.nbd_stage_row <- function(
  label,
  status,
  seconds,
  rows,
  detail,
  conditions = NULL,
  counts = NULL
) {
  if (is.null(rows) || length(rows) == 0L) {
    rows <- NA_integer_
  }
  .nbd_check_scalar(label, "label")
  .nbd_check_scalar(status, "status")
  .nbd_check_scalar(seconds, "seconds")
  .nbd_check_scalar(rows, "rows")
  has_conditions <- !is.null(conditions)
  cnd_tbl <- .nbd_stage_conditions(conditions)
  cnt <- .nbd_stage_counts(counts, has_conditions)
  out <- tibble::tibble(
    input = label,
    status = status,
    seconds = seconds,
    rows = rows,
    detail = .nbd_clean_detail(detail),
    warnings = cnt$warnings,
    messages = cnt$messages,
    conditions = list(cnd_tbl)
  )
  whep_carry_access(out, cnd_tbl)
}

.nbd_check_scalar <- function(val, arg) {
  if (length(val) != 1L) {
    cli::cli_abort(
      "{.arg {arg}} must have length 1, not {length(val)}.",
      class = "whep_nbd_stage_input_error"
    )
  }
  invisible(val)
}

.nbd_stage_conditions <- function(conditions) {
  if (is.null(conditions)) {
    return(tibble::tibble(class = character(), message = character()))
  }
  if (!is.data.frame(conditions)) {
    cli::cli_abort(
      "{.arg conditions} must be a data frame or {.code NULL}.",
      class = "whep_nbd_stage_input_error"
    )
  }
  if (data.table::is.data.table(conditions)) {
    out <- tibble::new_tibble(
      .subset(conditions, seq_along(conditions)),
      nrow = nrow(conditions)
    )
    return(whep_carry_access(out, conditions))
  }
  conditions
}

.nbd_stage_counts <- function(counts, has_conditions) {
  if (is.null(counts)) {
    if (!has_conditions) {
      return(list(warnings = 0L, messages = 0L))
    }
    return(list(warnings = NA_integer_, messages = NA_integer_))
  }
  list(
    warnings = .nbd_extract_count(counts, "warnings"),
    messages = .nbd_extract_count(counts, "messages")
  )
}

.nbd_extract_count <- function(counts, field) {
  if (is.list(counts)) {
    val <- counts[[field]]
  } else if (is.atomic(counts) && !is.null(names(counts))) {
    val <- unname(counts[field])
  } else {
    cli::cli_abort(
      "{.arg counts} must be a list or named vector.",
      class = "whep_nbd_stage_input_error"
    )
  }
  if (is.null(val) || length(val) == 0L) {
    return(NA_integer_)
  }
  if (length(val) != 1L) {
    cli::cli_abort(
      "{.field counts${field}} must have length 1, not {length(val)}.",
      class = "whep_nbd_stage_input_error"
    )
  }
  if (is.na(val)) {
    return(NA_integer_)
  }
  num <- suppressWarnings(as.numeric(val))
  if (!is.finite(num) || num < 0 || num > .Machine$integer.max) {
    return(NA_integer_)
  }
  as.integer(num)
}

.nbd_clean_detail <- function(detail) {
  if (is.null(detail) || length(detail) == 0L) {
    return(NA_character_)
  }
  txt <- as.character(detail)
  txt <- txt[!is.na(txt)]
  if (length(txt) == 0L) {
    return(NA_character_)
  }
  joined <- if (length(txt) == 1L) txt else paste(txt, collapse = " ")
  substr(gsub("\\s+", " ", joined), 1L, 1200L)
}
