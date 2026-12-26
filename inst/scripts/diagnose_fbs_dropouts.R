# -----------------------------------------------------------------------
# diagnose_fbs_dropouts.R
#
# Audits FAOSTAT Food Balance Sheet vintage continuity between
# `faostat-fbs-old` (overlap 2010-2013) and `faostat-fbs-new` (2014+),
# reproducing the area coverage dropouts tracked in issue #1666 and
# screening any candidate replacement `faostat-fbs-new` release before
# upload.
#
# Checks:
#   1. Complete post-2013 dropouts (active polities present in
#      `faostat-fbs-old` 2010-2013 with zero rows in `faostat-fbs-new`
#      2014+, separated from dissolved polities such as Netherlands
#      Antilles 151 and Sudan former 206).
#   2. Mid-series tail dropouts (e.g. DPRK ending 2018, Cuba ending 2019).
#   3. Fish-only or non-fish-only item-group dropouts inside
#      `faostat-fbs-new`.
#   4. Late-start areas entering `faostat-fbs-new` after 2014 (e.g.
#      Bahrain, Qatar, Bhutan, Pacific island states starting 2019).
#   5. Optional vintage diff against a candidate replacement FBS bulk
#      (catches both restored areas and regressions such as Seychelles
#      196 disappearing from FAOSTAT's 2026-12-15 release).
#
# Usage:
#   source("inst/scripts/diagnose_fbs_dropouts.R")
#   res <- diagnose_fbs_dropouts()
#   res <- diagnose_fbs_dropouts(candidate_new_path = "path/to/fbs.csv")
# -----------------------------------------------------------------------

diagnose_fbs_dropouts <- function(
  fbs_old = NULL,
  fbs_new = NULL,
  candidate_new = NULL,
  candidate_new_path = NULL,
  overlap_years = 2010L:2013L,
  target_years = NULL
) {
  fbs_old <- fbs_old %||% whep::whep_read_file("faostat-fbs-old")
  fbs_new <- fbs_new %||% whep::whep_read_file("faostat-fbs-new")
  if (is.null(candidate_new) && !is.null(candidate_new_path)) {
    if (
      !rlang::is_string(candidate_new_path) ||
        !nzchar(candidate_new_path) ||
        !file.exists(candidate_new_path)
    ) {
      cli::cli_abort(
        "Candidate FBS file {.file {candidate_new_path}} does not exist."
      )
    }
    candidate_new <- data.table::fread(
      candidate_new_path,
      select = c(
        "Area Code",
        "Area",
        "Item Code",
        "Element Code",
        "Year",
        "Value"
      )
    )
  }

  cli::cli_h1("FAOSTAT FBS vintage dropout audit (#1666)")
  res <- whep:::.diagnose_fbs_vintage_dropouts(
    fbs_old = fbs_old,
    fbs_new = fbs_new,
    overlap_years = overlap_years,
    target_years = target_years,
    candidate_new = candidate_new
  )

  cli::cli_h2("Summary")
  print(res$summary)

  cli::cli_h2("Post-overlap dropouts and dissolved polities")
  print(res$dropouts, n = 40)

  cli::cli_h2("Late-start areas in fbs_new")
  print(res$late_starts, n = 40)

  if (nrow(res$vintage_diff) > 0L) {
    cli::cli_h2("Candidate vintage diff (added / removed areas)")
    print(res$vintage_diff, n = 40)
  }

  if (isTRUE(res$ok)) {
    cli::cli_alert_success("No active FBS vintage dropouts or regressions.")
  } else {
    cli::cli_alert_warning(
      "Active FBS vintage dropouts or candidate regressions detected."
    )
  }
  invisible(res)
}
