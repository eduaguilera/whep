# Guards the packaged coefficient tables that are transcribed from a workbook
# living in ANOTHER repository, so an upstream edit cannot sit unnoticed.
#
# WHY THIS EXISTS
#
# `whep::biomass_coefs` is a transcription of `Biomass_coefs.xlsx` in
# `afsetools`. Upstream edited five below-ground columns two days after WHEP's
# copy was built, and 92 changed `BG_Biomass_kgDM_ha` cells sat there for four
# months with nothing anywhere reporting it. See #524.
#
# `test_data_raw_freshness.R` (#384) cannot catch this and says so: it proves
# each `data/*.rda` matches what its builder emits from the inputs CURRENTLY IN
# THE REPO. Here the CSV and the `.rda` agree with each other perfectly and are
# both stale against a source outside the repository. A gate that only diffs
# `.rda`-vs-`data-raw` is blind to it by construction.
#
# WHAT THIS IS, AND IS NOT
#
# It is not a claim that upstream is right and WHEP is wrong, or the reverse.
# Adopting an upstream edit is a scientific decision, and this script makes no
# decision -- it makes the drift VISIBLE, which is the thing that was missing.
# A mismatch is a prompt to look, not a fault.
#
# It lives in `validation/` rather than `tests/` because it reads a file in
# another repository. The test suite may not do that (#490).
#
# Usage:
#   Rscript validation/upstream_coefs.R            # check against the baseline
#   Rscript validation/upstream_coefs.R --record   # rewrite the baseline
#
# The upstream checkout is found via `WHEP_AFSETOOLS_DIR`, else a sibling
# `../afsetools` next to this repository. Absent either, every source is
# reported as unavailable rather than passing quietly.

if (sys.nframe() == 0L) {
  suppressPackageStartupMessages({
    devtools::load_all(".", quiet = TRUE)
    library(dplyr)
  })
}

BASELINE_PATH <- "validation/gt_upstream_coefs.json"

# Relative tolerance on a numeric cell before it counts as changed.
#
# Loose enough to absorb the xlsx -> R and CSV -> R double round trips, which
# disagree in their last bits, and tight enough that a real coefficient edit
# cannot hide. #524's own caveat is the reason this is not a string comparison:
# `as.character()` reports ~190 phantom differences here, drowning the real
# ones. `"0.56000000000000005"` and `"0.56"` are the same number.
CELL_TOL <- 1e-6

# Same three spreadsheet section headers stripped at ingestion in
# data-raw/harmonization_tables.R (#752). They cannot be removed from the
# upstream workbook without breaking its VLOOKUP column indices, so they are
# stripped here before key alignment just as data-raw/ does.
BIOMASS_COEFS_HEADERS <- c(
  "TRANSFORMED PRODUCTS",
  "AGRO-INDUSTRY BYPRODUCTS",
  "ANIMAL PRODUCTS"
)

# One entry per packaged table transcribed from an external workbook.
#
# Rows are matched by `key` after `filter_upstream` strips documented sheet
# furniture, so added or removed rows (such as WHEP's Aquatic Plants row,
# #1553) surface by row identity instead of shifting positional indices.
# `Name_biomass` alone repeats across livestock manure categories (Solid,
# Liquid, Excreta) and `Code` is NA on 286 of 419 packaged rows, so
# `(Name_biomass, Category)` is the canonical unique key.
SOURCES <- list(
  list(
    name = "biomass_coefs",
    workbook = "inst/extdata/Biomass_coefs.xlsx",
    sheet = "Coefs",
    skip = 1,
    key = c("Name_biomass", "Category"),
    filter_upstream = function(df) {
      dplyr::filter(df, !.data$Name_biomass %in% BIOMASS_COEFS_HEADERS)
    },
    packaged = function() whep::biomass_coefs
  )
)

main <- function() {
  record <- "--record" %in% commandArgs(trailingOnly = TRUE)
  observed <- lapply(SOURCES, measure_source)
  names(observed) <- vapply(SOURCES, function(s) s$name, character(1))

  if (record) {
    write_baseline(observed)
    return(invisible(NULL))
  }
  report(observed, read_baseline())
}

# ---- Locating the upstream checkout ----------------------------------------

# Never a hardcoded absolute path: the env var first, then a sibling checkout,
# then nothing. Returns NA when the workbook cannot be found, which the caller
# reports rather than treating as agreement.
upstream_path <- function(relative) {
  roots <- c(
    Sys.getenv("WHEP_AFSETOOLS_DIR", unset = NA_character_),
    file.path("..", "afsetools")
  )
  roots <- roots[!is.na(roots) & nzchar(roots)]
  for (root in roots) {
    candidate <- file.path(root, relative)
    if (file.exists(candidate)) {
      return(normalizePath(candidate, winslash = "/"))
    }
  }
  NA_character_
}

# ---- Measuring -------------------------------------------------------------

measure_source <- function(spec) {
  path <- upstream_path(spec$workbook)
  if (is.na(path)) {
    return(list(
      name = spec$name,
      unavailable = sprintf("no %s found", spec$workbook),
      md5 = NA_character_
    ))
  }
  if (!requireNamespace("readxl", quietly = TRUE)) {
    return(list(name = spec$name, unavailable = "readxl not installed"))
  }

  upstream <- readxl::read_excel(path, sheet = spec$sheet, skip = spec$skip)
  packaged <- spec$packaged()
  cmp <- compare_source_tables(upstream, packaged, spec)

  c(
    list(
      name = spec$name,
      unavailable = NULL,
      path = path,
      md5 = unname(tools::md5sum(path))
    ),
    cmp
  )
}

# Pure, offline-testable comparison between an upstream table and its packaged
# counterpart: applies any documented upstream row filter, aligns rows by
# `spec$key` (when supplied), records row-set differences and key errors, and
# counts differing cells across shared columns on the matched rows.
compare_source_tables <- function(upstream, packaged, spec = list()) {
  if (is.function(spec$filter_upstream)) {
    upstream <- spec$filter_upstream(upstream)
  }
  key <- spec$key
  aligned <- if (!is.null(key)) {
    align_by_key(upstream, packaged, key)
  } else {
    n <- min(nrow(upstream), nrow(packaged))
    list(
      key_errors = character(),
      up_idx = seq_len(n),
      pk_idx = seq_len(n),
      only_upstream_rows = character(),
      only_packaged_rows = character(),
      matched_rows = as.integer(n)
    )
  }
  changed <- if (length(aligned$key_errors) > 0L) {
    stats::setNames(integer(), character())
  } else {
    changed_columns(upstream, packaged, key = key)
  }

  list(
    upstream_rows = nrow(upstream),
    packaged_rows = nrow(packaged),
    matched_rows = aligned$matched_rows,
    only_upstream_rows = aligned$only_upstream_rows,
    only_packaged_rows = aligned$only_packaged_rows,
    key_errors = aligned$key_errors,
    only_upstream = setdiff(names(upstream), names(packaged)),
    only_packaged = setdiff(names(packaged), names(upstream)),
    changed = changed
  )
}

# Normalize key columns to character (treating blank strings as NA) so Excel
# and CSV reads compare identically regardless of column type guesses.
normalize_key_frame <- function(df, key) {
  cols <- lapply(key, function(col) {
    v <- as.character(df[[col]])
    v[!is.na(v) & !nzchar(v)] <- NA_character_
    v
  })
  names(cols) <- key
  tibble::new_tibble(cols, nrow = nrow(df))
}

# Human-readable label per row for reporting row-set drift and duplicate keys.
format_row_keys <- function(key_df) {
  n <- nrow(key_df)
  if (n == 0L) {
    return(character())
  }
  primary <- ifelse(is.na(key_df[[1L]]), "<NA>", key_df[[1L]])
  if (ncol(key_df) == 1L) {
    return(primary)
  }
  rest <- key_df[-1L]
  vapply(
    seq_len(n),
    function(i) {
      extras <- vapply(rest, function(v) v[[i]], character(1))
      keep <- !is.na(extras)
      if (!any(keep)) {
        primary[[i]]
      } else {
        sprintf("%s [%s]", primary[[i]], paste(extras[keep], collapse = " | "))
      }
    },
    character(1)
  )
}

# Match rows between upstream and packaged by canonical composite key. Missing
# key columns or duplicate keys invalidate 1-to-1 matching and are reported in
# `key_errors` rather than silently falling back to positional indices.
align_by_key <- function(upstream, packaged, key) {
  empty <- list(
    key_errors = character(),
    up_idx = integer(),
    pk_idx = integer(),
    only_upstream_rows = character(),
    only_packaged_rows = character(),
    matched_rows = 0L
  )
  errs <- character()
  miss_up <- setdiff(key, names(upstream))
  miss_pk <- setdiff(key, names(packaged))
  if (length(miss_up) > 0L) {
    errs <- c(
      errs,
      sprintf(
        "upstream missing key column(s): %s",
        paste(miss_up, collapse = ", ")
      )
    )
  }
  if (length(miss_pk) > 0L) {
    errs <- c(
      errs,
      sprintf(
        "packaged missing key column(s): %s",
        paste(miss_pk, collapse = ", ")
      )
    )
  }
  if (length(errs) > 0L) {
    empty$key_errors <- errs
    return(empty)
  }

  up_kf <- normalize_key_frame(upstream, key)
  pk_kf <- normalize_key_frame(packaged, key)
  up_labels <- format_row_keys(up_kf)
  pk_labels <- format_row_keys(pk_kf)

  up_dup <- unique(up_labels[vctrs::vec_duplicate_detect(up_kf)])
  pk_dup <- unique(pk_labels[vctrs::vec_duplicate_detect(pk_kf)])
  if (length(up_dup) > 0L) {
    errs <- c(
      errs,
      sprintf("upstream duplicate key(s): %s", paste(up_dup, collapse = ", "))
    )
  }
  if (length(pk_dup) > 0L) {
    errs <- c(
      errs,
      sprintf("packaged duplicate key(s): %s", paste(pk_dup, collapse = ", "))
    )
  }
  if (length(errs) > 0L) {
    empty$key_errors <- errs
    return(empty)
  }

  match_idx <- vctrs::vec_match(up_kf, pk_kf)
  matched <- !is.na(match_idx)
  up_idx <- which(matched)
  pk_idx <- as.integer(match_idx[matched])

  list(
    key_errors = character(),
    up_idx = up_idx,
    pk_idx = pk_idx,
    only_upstream_rows = up_labels[!matched],
    only_packaged_rows = pk_labels[setdiff(seq_len(nrow(packaged)), pk_idx)],
    matched_rows = as.integer(length(up_idx))
  )
}

# Per-column count of cells that differ, over the columns the two share.
#
# When `key` is provided, rows are aligned by `key` so added, removed, or
# reordered rows never shift subsequent cells out of alignment. Numeric cells
# compare numerically with a tolerance; anything else compares as text.
changed_columns <- function(upstream, packaged, key = NULL) {
  shared <- intersect(names(upstream), names(packaged))
  if (!is.null(key)) {
    aligned <- align_by_key(upstream, packaged, key)
    if (length(aligned$key_errors) > 0L) {
      return(stats::setNames(integer(), character()))
    }
    up_idx <- aligned$up_idx
    pk_idx <- aligned$pk_idx
  } else {
    n <- min(nrow(upstream), nrow(packaged))
    up_idx <- seq_len(n)
    pk_idx <- seq_len(n)
  }
  counts <- vapply(
    shared,
    function(column) {
      cell_differences(
        upstream[[column]][up_idx],
        packaged[[column]][pk_idx]
      )
    },
    integer(1)
  )
  counts[counts > 0L]
}

cell_differences <- function(a, b) {
  a_chr <- as.character(a)
  b_chr <- as.character(b)
  a_num <- suppressWarnings(as.numeric(a_chr))
  b_num <- suppressWarnings(as.numeric(b_chr))

  # Per CELL, not per column. `Equiv` holds a crop name in most rows and a bare
  # number in two of them, so a column-level "is this numeric" test falls
  # through to text for the whole column and then reports
  # "0.56000000000000005" against "0.56" as a difference. Those are exactly
  # the phantom differences #524's own caveat warns about, and left alone they
  # would sit in the baseline forever pretending to be real drift.
  numeric_pair <- is.finite(a_num) & is.finite(b_num)
  same_number <- numeric_pair &
    abs(a_num - b_num) <= CELL_TOL * pmax(1, abs(a_num), abs(b_num))
  same_inf <- is.infinite(a_num) &
    is.infinite(b_num) &
    sign(a_num) == sign(b_num)
  same_text <- !numeric_pair &
    !is.infinite(a_num) &
    !is.infinite(b_num) &
    !is.na(a_chr) &
    !is.na(b_chr) &
    a_chr == b_chr

  sum(!((is.na(a_chr) & is.na(b_chr)) | same_number | same_inf | same_text))
}

# ---- Baseline --------------------------------------------------------------

read_baseline <- function() {
  if (!file.exists(BASELINE_PATH)) {
    cli::cli_abort(c(
      "No baseline at {.path {BASELINE_PATH}}.",
      i = "Record one with
           {.code Rscript validation/upstream_coefs.R --record}."
    ))
  }
  jsonlite::fromJSON(BASELINE_PATH, simplifyVector = FALSE)
}

write_baseline <- function(observed) {
  payload <- list(
    note = paste(
      "Recorded state of the packaged coefficient tables against the external",
      "workbooks they are transcribed from. `changed` is the accepted",
      "difference at the time of recording, not a target of zero: WHEP may",
      "deliberately differ from upstream. Re-record only when the difference",
      "has been looked at, and say in the commit what moved and why."
    ),
    sources = lapply(observed, function(o) {
      list(
        md5 = o$md5,
        upstream_rows = o$upstream_rows,
        packaged_rows = o$packaged_rows,
        matched_rows = o$matched_rows,
        only_upstream_rows = as.list(o$only_upstream_rows),
        only_packaged_rows = as.list(o$only_packaged_rows),
        only_upstream = as.list(o$only_upstream),
        only_packaged = as.list(o$only_packaged),
        changed = as.list(o$changed)
      )
    })
  )
  jsonlite::write_json(payload, BASELINE_PATH, auto_unbox = TRUE, pretty = TRUE)
  cli::cli_alert_success(
    "Recorded {length(observed)} source{?s} to {.path {BASELINE_PATH}}."
  )
}

# ---- Reporting -------------------------------------------------------------

report <- function(observed, baseline) {
  cli::cli_h1("Packaged coefficients vs their upstream workbooks")
  rows <- lapply(
    observed,
    function(o) check_one(o, baseline$sources[[o$name]])
  )
  table <- dplyr::bind_rows(rows)
  print(as.data.frame(table), row.names = FALSE)
  emit_metric(table)

  failed <- dplyr::filter(table, .data$verdict != "ok")
  cat("\n")
  if (nrow(failed) == 0L) {
    cli::cli_alert_success(
      "All {nrow(table)} source{?s} {?matches/match} the baseline."
    )
    return(invisible(NULL))
  }
  for (i in seq_len(nrow(failed))) {
    cli::cli_alert_warning("{failed$source[[i]]}: {failed$detail[[i]]}")
  }
  cli::cli_alert_info(
    "If the change is understood, re-record with
     {.code Rscript validation/upstream_coefs.R --record}."
  )
  invisible(NULL)
}

# Same METRIC shape `stability.R`, `nourishment_axis.R` and `lpjml_pins.R`
# emit, so `validate_all.R` folds this in without parsing the table above.
emit_metric <- function(table) {
  cat(sprintf(
    "METRIC sources_checked=%d sources_ok=%d drifted=%d unavailable=%d\n",
    nrow(table),
    sum(table$verdict == "ok"),
    sum(table$verdict == "DRIFTED"),
    sum(table$verdict == "UNAVAILABLE")
  ))
}

check_one <- function(observed, expected) {
  base <- tibble::tibble(source = observed$name)

  if (!is.null(observed$unavailable)) {
    return(dplyr::mutate(
      base,
      verdict = "UNAVAILABLE",
      detail = observed$unavailable
    ))
  }
  if (is.null(expected)) {
    return(dplyr::mutate(
      base,
      verdict = "NEW",
      detail = "not in the baseline; record it"
    ))
  }

  problems <- c(
    row_problem(observed, expected),
    schema_problem(observed, expected),
    md5_problem(observed, expected),
    column_problem(observed, expected)
  )
  dplyr::mutate(
    base,
    verdict = if (length(problems) == 0L) "ok" else "DRIFTED",
    detail = if (length(problems) == 0L) {
      sprintf(
        "%d column%s differ from upstream, as recorded",
        length(observed$changed),
        if (length(observed$changed) == 1L) "" else "s"
      )
    } else {
      paste(problems, collapse = "; ")
    }
  )
}

fmt_row_count <- function(v) {
  if (length(v) == 1L && !is.na(v)) as.character(v) else "missing"
}

# Report key integrity failures (missing key columns or duplicate keys) and
# row-set or row-count drift against the recorded baseline. Differing upstream
# and packaged row counts that match the recorded baseline pass cleanly.
row_problem <- function(observed, expected = NULL) {
  out <- character()
  key_errs <- as.character(unlist(observed$key_errors))
  if (length(key_errs) > 0L) {
    out <- c(out, sprintf("KEY ERROR: %s", paste(key_errs, collapse = "; ")))
  }
  if (is.null(expected)) {
    return(out)
  }

  obs_up_rows <- as.character(unlist(observed$only_upstream_rows))
  obs_pk_rows <- as.character(unlist(observed$only_packaged_rows))
  exp_up_rows <- as.character(unlist(expected$only_upstream_rows))
  exp_pk_rows <- as.character(unlist(expected$only_packaged_rows))

  gained_up <- setdiff(obs_up_rows, exp_up_rows)
  vanished_up <- setdiff(exp_up_rows, obs_up_rows)
  gained_pk <- setdiff(obs_pk_rows, exp_pk_rows)
  vanished_pk <- setdiff(exp_pk_rows, obs_pk_rows)

  if (length(gained_up) > 0L) {
    out <- c(
      out,
      sprintf("upstream-only rows: %s", paste(gained_up, collapse = ", "))
    )
  }
  if (length(vanished_up) > 0L) {
    out <- c(
      out,
      sprintf(
        "upstream-only rows no longer absent: %s",
        paste(vanished_up, collapse = ", ")
      )
    )
  }
  if (length(gained_pk) > 0L) {
    out <- c(
      out,
      sprintf("packaged-only rows: %s", paste(gained_pk, collapse = ", "))
    )
  }
  if (length(vanished_pk) > 0L) {
    out <- c(
      out,
      sprintf(
        "packaged-only rows vanished: %s",
        paste(vanished_pk, collapse = ", ")
      )
    )
  }

  exp_up_n <- suppressWarnings(as.integer(expected$upstream_rows))
  exp_pk_n <- suppressWarnings(as.integer(expected$packaged_rows))
  obs_up_n <- suppressWarnings(as.integer(observed$upstream_rows))
  obs_pk_n <- suppressWarnings(as.integer(observed$packaged_rows))
  up_moved <- length(exp_up_n) == 1L &&
    !is.na(exp_up_n) &&
    !identical(obs_up_n, exp_up_n)
  pk_moved <- length(exp_pk_n) == 1L &&
    !is.na(exp_pk_n) &&
    !identical(obs_pk_n, exp_pk_n)
  if (up_moved || pk_moved) {
    out <- c(
      out,
      sprintf(
        "ROW COUNT: upstream %s (recorded %s), packaged %s (recorded %s)",
        fmt_row_count(obs_up_n),
        fmt_row_count(exp_up_n),
        fmt_row_count(obs_pk_n),
        fmt_row_count(exp_pk_n)
      )
    )
  }
  out
}

schema_problem <- function(observed, expected) {
  exp_up <- as.character(unlist(expected$only_upstream))
  exp_pk <- as.character(unlist(expected$only_packaged))
  obs_up <- as.character(observed$only_upstream)
  obs_pk <- as.character(observed$only_packaged)

  gained <- setdiff(obs_up, exp_up)
  vanished_up <- setdiff(exp_up, obs_up)
  lost <- setdiff(obs_pk, exp_pk)
  vanished_pk <- setdiff(exp_pk, obs_pk)
  out <- character()
  if (length(gained) > 0L) {
    out <- c(
      out,
      sprintf("upstream-only columns: %s", paste(gained, collapse = ", "))
    )
  }
  if (length(vanished_up) > 0L) {
    out <- c(
      out,
      sprintf(
        "upstream-only columns no longer absent: %s",
        paste(vanished_up, collapse = ", ")
      )
    )
  }
  if (length(lost) > 0L) {
    out <- c(
      out,
      sprintf("packaged-only columns: %s", paste(lost, collapse = ", "))
    )
  }
  if (length(vanished_pk) > 0L) {
    out <- c(
      out,
      sprintf(
        "packaged-only columns vanished: %s",
        paste(vanished_pk, collapse = ", ")
      )
    )
  }
  out
}

# The workbook's own checksum. It moves on any edit, including one that
# changes no shared column, so it is the earliest signal available.
md5_problem <- function(observed, expected) {
  if (identical(observed$md5, expected$md5)) {
    return(character())
  }
  sprintf("workbook md5 %s vs recorded %s", observed$md5, expected$md5)
}

column_problem <- function(observed, expected) {
  recorded <- unlist(expected$changed)
  seen <- observed$changed
  moved <- names(seen)[
    vapply(
      names(seen),
      function(nm) {
        rec_val <- if (nm %in% names(recorded)) {
          as.integer(recorded[[nm]])
        } else {
          NA_integer_
        }
        !identical(rec_val, as.integer(seen[[nm]]))
      },
      logical(1)
    )
  ]
  gone <- setdiff(names(recorded), names(seen))
  out <- character()
  if (length(moved) > 0L) {
    out <- c(
      out,
      sprintf(
        "columns now differing: %s",
        paste(sprintf("%s (%d cells)", moved, seen[moved]), collapse = ", ")
      )
    )
  }
  if (length(gone) > 0L) {
    out <- c(
      out,
      sprintf(
        "columns that agree again: %s",
        paste(gone, collapse = ", ")
      )
    )
  }
  out
}

if (sys.nframe() == 0L) {
  main()
}
