# Territorial join and grouping audit ----------------------------------------
#
# A join or grouping keyed on a territory column without `year` asserts that
# the territory means one thing for all of history. `.territorial_joins()` and
# `.territorial_groupings()` walk the package namespace and emit every call
# whose key mentions a territory column. The year-free allowlists live as flat
# sorted CSVs under `inst/extdata/` (`join_audit_joins.csv` and
# `join_audit_groupings.csv`), checked by `tests/testthat/test_join_audit.R`.
#
# Reading from `inst/extdata/` keeps the allowlists sorted, diffable, and
# shipped inside the installed package for `R CMD check`, while keeping this
# script focused on the AST detectors.

.territorial_join_baseline <- function() {
  .read_join_audit_baseline("join_audit_joins.csv", "join_fn")
}

.territorial_grouping_baseline <- function() {
  .read_join_audit_baseline("join_audit_groupings.csv", "group_fn")
}

.read_join_audit_baseline <- function(filename, verb_col) {
  path <- system.file("extdata", filename, package = "whep")
  if (!nzchar(path) || !file.exists(path)) {
    cli::cli_abort(
      "Join audit baseline file {.file {filename}} is missing from extdata."
    )
  }
  col_spec <- stats::setNames(
    list(
      readr::col_character(),
      readr::col_character(),
      readr::col_character(),
      readr::col_integer(),
      readr::col_character(),
      readr::col_character()
    ),
    c("owner", verb_col, "key", "n", "class", "why")
  )
  readr::read_csv(
    path,
    col_types = do.call(readr::cols, col_spec),
    na = character(),
    show_col_types = FALSE
  ) |>
    tibble::as_tibble()
}

.territorial_key_cols <- function() {
  c(
    "area",
    "area_code",
    "area_name",
    "area_iso3c",
    "polity_area_code",
    "polity_code",
    "reporting_polity_code",
    # Not a polity code: `regions_full`'s vendored ISO3-like stem (whep#687).
    # Listed so renaming a column cannot be a way out of the audit.
    "legacy_polity_prefix",
    "grid_area_code",
    "iso3",
    "iso3c",
    "territory",
    "from_code",
    "to_code"
  )
}

# One row per join call in `ns` whose key mentions a territory column.
.territorial_joins <- function(ns = asNamespace("whep")) {
  .audit_key_calls(ns, .join_record) |>
    dplyr::rename(join_fn = "key_fn")
}

# One row per grouping call in `ns` whose key mentions a territory column. The
# verb is kept under its own name rather than the join detector's `join_fn`, so
# a baseline row cannot be moved between the two tables by accident.
.territorial_groupings <- function(ns = asNamespace("whep")) {
  .audit_key_calls(ns, .grouping_record) |>
    dplyr::rename(group_fn = "key_fn")
}

# Walk every function in `ns` with `recorder`, which returns zero or one row per
# call node. Both detectors share this and emit the same columns, so the two
# gates in `test_join_audit.R` read the same way.
.audit_key_calls <- function(ns, recorder) {
  out <- unlist(
    lapply(ls(ns, all.names = TRUE), function(nm) {
      .keys_in_object(ns, nm, recorder)
    }),
    recursive = FALSE
  )
  if (length(out) == 0L) {
    return(.empty_key_audit())
  }
  out <- dplyr::bind_rows(out)
  out |>
    dplyr::filter(.data$is_territorial) |>
    dplyr::arrange(.data$owner, .data$key_fn, .data$key) |>
    dplyr::select("owner", "key_fn", "key", "has_year", "has_label", "has_code")
}

.empty_key_audit <- function() {
  tibble::tibble(
    owner = character(),
    key_fn = character(),
    key = character(),
    has_year = logical(),
    has_label = logical(),
    has_code = logical()
  )
}

.keys_in_object <- function(ns, nm, recorder) {
  obj <- tryCatch(get(nm, envir = ns), error = function(e) NULL)
  if (!is.function(obj)) {
    return(list())
  }
  .walk_for_keys(body(obj), nm, recorder)
}

# Depth-first walk of one function body, collecting keyed calls. `lapply()` and
# `unlist()` rather than purrr here: this runs once per call node of the whole
# package, hundreds of thousands of them, where the per-call overhead shows.
.walk_for_keys <- function(e, owner, recorder) {
  if (!is.call(e)) {
    return(list())
  }
  here <- recorder(e, owner)
  kids <- unlist(
    lapply(as.list(e), function(x) {
      if (is.call(x)) .walk_for_keys(x, owner, recorder) else list()
    }),
    recursive = FALSE
  )
  c(here, kids)
}

# One record, shared by both detectors so a join key and a grouping key are
# described in the same vocabulary.
.key_record <- function(keys, owner, key_fn) {
  cols <- .territorial_key_cols()
  labels <- .territorial_label_cols()
  list(list(
    owner = owner,
    key_fn = key_fn,
    key = paste(keys, collapse = ", "),
    is_territorial = any(keys %in% cols),
    has_year = "year" %in% keys,
    has_label = any(keys %in% labels),
    has_code = any(keys %in% setdiff(cols, labels))
  ))
}

# The two columns that are a DISPLAY name rather than a key. Keying on one is
# the shape behind whep#589 and whep#563.
.territorial_label_cols <- function() {
  c("area", "area_name")
}

# A join call is `*_join()`, `merge()`, or `x[i, on = ]` (data.table).
#
# WHAT THIS DOES NOT SEE, stated so the gate is not read as stronger than it is:
# a key computed at run time. `by = key_cols` resolves to `<dynamic>` and, with
# nothing territorial written in it, is not audited. There are 55 such joins,
# nearly all of them generic helpers parameterised by their caller's key, so
# enumerating them would say nothing about territory. A literal territorial key
# is what a new join normally writes, and that is what is gated.
.join_record <- function(e, owner) {
  fname <- .call_name(e)
  key_arg <- .join_key_arg(e, fname)
  if (is.null(key_arg)) {
    return(list())
  }
  .key_record(.static_key_cols(key_arg), owner, fname)
}

# A grouping call is a dplyr verb with `.by = `, a verb whose positional
# arguments ARE the group (`distinct()`, `count()`, `group_by()`), or
# `x[, j, by = ]` (data.table).
#
# WHAT THIS DOES NOT SEE, on top of the computed keys the join detector already
# misses: the `.by` of whep's own series helpers -- `fill_linear()`,
# `fill_sum()`, `fill_proxy_growth()`, `consolidate_sources()`,
# `check_series_jumps()`, `calculate_lmdi()`, `decompose_weighted_ratio()`. They
# are left out on purpose, not overlooked. Each takes the time axis as its OWN
# argument (`time_col = year`), so its `.by` is the series identity and being
# year-free is the contract rather than a hazard: putting `year` in it would
# make every group one point long and stop the interpolation working.
.grouping_record <- function(e, owner) {
  keys <- .grouping_key_cols(e)
  if (is.null(keys)) {
    return(list())
  }
  .key_record(keys, owner, .call_name(e))
}

.call_name <- function(e) {
  fn <- e[[1L]]
  if (is.name(fn)) {
    return(as.character(fn))
  }
  if (is.call(fn) && identical(as.character(fn[[1L]]), "::")) {
    return(as.character(fn[[3L]]))
  }
  ""
}

.join_key_arg <- function(e, fname) {
  nms <- names(e)
  arg <- if (grepl("_join$", fname) || identical(fname, "merge")) {
    "by"
  } else if (identical(fname, "[")) {
    "on"
  } else {
    return(NULL)
  }
  if (is.null(nms) || !arg %in% nms) {
    return(NULL)
  }
  e[[which(nms == arg)[1L]]]
}

# dplyr verbs whose `.by = ` is a grouping key. `mutate()` and `filter()` are in
# the list beside `summarise()`: they do not collapse rows, but a window
# statistic over a year-free group reads the whole series just as a summarise
# would, which is the same hazard.
.dot_by_verbs <- function() {
  c(
    "summarise",
    "summarize",
    "mutate",
    "filter",
    "reframe",
    "count",
    "add_count",
    "tally",
    "add_tally",
    "slice",
    "slice_head",
    "slice_tail",
    "slice_min",
    "slice_max",
    "slice_sample"
  )
}

# Verbs whose positional arguments are themselves the group.
.positional_group_verbs <- function() {
  c("distinct", "count", "add_count", "group_by")
}

# Arguments of those verbs that are options rather than keys.
.non_key_args <- function() {
  c("wt", "sort", "name", ".drop", ".keep_all", ".add", ".by")
}

.grouping_key_cols <- function(e) {
  fname <- .call_name(e)
  nms <- names(e)
  has <- function(a) !is.null(nms) && a %in% nms
  if (fname %in% .dot_by_verbs() && has(".by")) {
    return(.static_key_cols(e[[which(nms == ".by")[1L]]]))
  }
  if (identical(fname, "[") && (has("by") || has("keyby"))) {
    return(.static_key_cols(e[[which(nms %in% c("by", "keyby"))[1L]]]))
  }
  if (fname %in% .positional_group_verbs()) {
    return(.positional_key_cols(e))
  }
  NULL
}

# The positional keys of `distinct(data, a, b)` and friends: every argument but
# the data and the verb's own options.
.positional_key_cols <- function(e) {
  parts <- as.list(e)[-1L]
  nms <- names(parts) %||% rep("", length(parts))
  parts <- parts[!nms %in% .non_key_args()]
  if (length(parts) < 2L) {
    return(NULL)
  }
  .static_key_cols(as.call(c(quote(c), parts[-1L])))
}

# The column names a `by = ` / `on = ` argument names, as written. `c("a", "b")`
# and `.(a, b)` resolve; `c(x = "y")` contributes both sides, so a renaming join
# is audited on both vocabularies; anything computed resolves to `<dynamic>`.
.static_key_cols <- function(arg) {
  if (is.character(arg)) {
    return(unique(c(names(arg), unname(arg))))
  }
  if (!is.call(arg)) {
    return("<dynamic>")
  }
  head_name <- .call_name(arg)
  if (!head_name %in% c("c", ".", "list", "join_by")) {
    return("<dynamic>")
  }
  parts <- as.list(arg)[-1L]
  vals <- parts |>
    purrr::map(.key_col_names) |>
    purrr::list_c()
  # `setdiff(, "")`: a partly named `c(a, iso3 = "b")` has an empty name for the
  # unnamed half, and an empty string is not a column.
  unique(setdiff(c(names(parts), vals), ""))
}

.key_col_names <- function(x) {
  if (is.character(x)) {
    return(as.character(x))
  }
  if (is.name(x)) {
    return(as.character(x))
  }
  if (is.call(x) && .call_name(x) %in% c("==", "=")) {
    return(c(.key_col_names(x[[2L]]), .key_col_names(x[[3L]])))
  }
  # `.data$area_code` names a column as plainly as `area_code` does, and
  # grouping keys are written that way far more often than join keys are. Not
  # resolving it would let `distinct(x, .data$area_code)` out of the audit.
  if (is.call(x) && identical(.call_name(x), "$")) {
    if (identical(x[[2L]], quote(.data)) && is.name(x[[3L]])) {
      return(as.character(x[[3L]]))
    }
  }
  "<dynamic>"
}
