# -----------------------------------------------------------------------
# diagnose_int_yields.R
#
# Audits an `international-yields` pin table for pre-1962 unit-scale
# stretches, persistent step-break seams, global crop biological envelope
# violations, spike-guard false-positive inversions, and dropped >= 100
# t/ha series, reproducing the forensic census of issue #1657 and
# verifying any candidate replacement pin before upload.
#
# Checks:
#   1. Sustained pre-1962 stretches at <= 0.2x or >= 5x the series' own
#      1961-1965 anchor, separating power-of-10 and discontinuous breaks
#      (e.g. Canada maize 1840-1959 at ~1/1000x, USA groundnuts 1840-1915
#      at ~1/1000x, Canada potatoes 1901-1907, Bulgaria rye 1941-1944,
#      New Zealand barley 1840-1874 at ~1/10x) from smooth secular yield
#      growth.
#   2. Persistent step-break seams (<= 1962) where both the single-year
#      step and the 5-year before/after median shift by >= 3x.
#   3. Sustained global crop biological envelope violations (< 0.01x
#      post-1960 crop median or > post-1960 crop max), catching series whose
#      1961-1965 anchor is itself mis-scaled (e.g. UAE cantaloupes, Senegal
#      sugar cane, Tajikistan soya beans).
#   4. Spike-guard false-positive inversions where an isolated right-scale
#      point inside a depressed stretch exceeds 5x its +/-5-year median
#      (Canada maize 1952, New Zealand barley 1869, Japan sugar cane 1947).
#   5. Pre-1962 rows at >= 100 t/ha dropped by `.read_int_yields()`,
#      flagging 100x-1000x unit blow-ups (Italy olives/oranges/lemons,
#      Viet Nam sugar cane, Ireland rye) separately from mushrooms and
#      high-yield sugar cane.
#
# Usage:
#   source("inst/scripts/diagnose_int_yields.R")
#   res <- diagnose_int_yields()
# -----------------------------------------------------------------------

diagnose_int_yields <- function(
  raw = NULL,
  anchor_years = 1961L:1965L,
  thresholds = list(),
  out_dir = NULL
) {
  raw <- raw %||% whep::whep_read_file("international-yields")

  cli::cli_h1("international-yields pin scale-break audit (#1657)")
  res <- whep:::.check_int_yields_pin(
    raw,
    anchor_years = anchor_years,
    thresholds = thresholds
  )

  cli::cli_h2(
    "Sustained scale breaks ({nrow(res$scale_breaks)} stretches; {sum(res$scale_breaks$stretch_class == 'pow10_scale_break', na.rm = TRUE)} power-of-10)"
  )
  print(res$scale_breaks, n = 40)

  cli::cli_h2(
    "Persistent step-break seams <= 1962 ({nrow(res$persistent_seams)} seams)"
  )
  print(res$persistent_seams, n = 40)

  cli::cli_h2(
    "Global crop biological envelope outliers ({nrow(res$bio_outliers)} stretches)"
  )
  print(res$bio_outliers, n = 30)

  cli::cli_h2(
    "Spike-guard false-positive inversions ({nrow(res$spike_inversions)} of {nrow(res$spike_guard_audit)} hits)"
  )
  print(res$spike_guard_audit, n = 25)

  dropped_bad <- res$dropped_high_yield[
    !is.na(res$dropped_high_yield$is_scale_break) &
      res$dropped_high_yield$is_scale_break,
    ,
    drop = FALSE
  ]
  cli::cli_h2(
    "Dropped >= 100 t/ha scale-break series ({nrow(dropped_bad)} of {nrow(res$dropped_high_yield)} series)"
  )
  print(dropped_bad, n = 25)

  if (!is.null(out_dir) && !is.na(out_dir) && nzchar(out_dir)) {
    dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
    utils::write.csv(
      res$scale_breaks,
      file.path(out_dir, "scale_breaks.csv"),
      row.names = FALSE
    )
    utils::write.csv(
      res$persistent_seams,
      file.path(out_dir, "persistent_seams.csv"),
      row.names = FALSE
    )
    utils::write.csv(
      res$bio_outliers,
      file.path(out_dir, "bio_outliers.csv"),
      row.names = FALSE
    )
    utils::write.csv(
      res$spike_guard_audit,
      file.path(out_dir, "spike_guard_audit.csv"),
      row.names = FALSE
    )
    utils::write.csv(
      res$dropped_high_yield,
      file.path(out_dir, "dropped_high_yield.csv"),
      row.names = FALSE
    )
    cli::cli_alert_info("Wrote diagnostic CSVs to {.path {out_dir}}.")
  }

  if (isTRUE(res$ok)) {
    cli::cli_alert_success(
      "All international-yields scale-break checks passed."
    )
  } else {
    cli::cli_alert_warning(
      "international-yields pin failed one or more scale-break checks."
    )
  }
  invisible(res)
}
