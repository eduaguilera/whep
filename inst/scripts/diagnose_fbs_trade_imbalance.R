# diagnose_fbs_trade_imbalance.R
# ---------------------------------------------------------------------------
# Reproducible diagnostic for global import/export asymmetry in
# `faostat-fbs-new` (2010-2023), 2010-2013 overlap seams against
# `faostat-fbs-old`, and milk (2848) element-by-element absorption
# (whep#1550, whep#1583).
#
# Read-only diagnostic: changes no published CBS values.
#
# Optional environment variables:
#   WHEP_DIAG_YEARS   Year range (default "2010:2023")
#   WHEP_DIAG_OUT_DIR Directory to write CSV summaries (optional)
# ---------------------------------------------------------------------------

parse_year_spec <- function(spec) {
  if (!rlang::is_string(spec) || !nzchar(trimws(spec))) {
    cli::cli_abort("{.arg spec} must be a non-empty year range or list.")
  }
  spec <- trimws(spec)
  if (grepl(":", spec, fixed = TRUE)) {
    parts <- suppressWarnings(as.integer(trimws(strsplit(
      spec,
      ":",
      fixed = TRUE
    )[[1L]])))
    if (length(parts) != 2L || anyNA(parts) || parts[1L] > parts[2L]) {
      cli::cli_abort("Invalid year range {.val {spec}}.")
    }
    return(seq.int(parts[1L], parts[2L]))
  }
  yrs <- suppressWarnings(as.integer(trimws(strsplit(spec, ",", fixed = TRUE)[[
    1L
  ]])))
  if (length(yrs) == 0L || anyNA(yrs)) {
    cli::cli_abort("Invalid year specification {.val {spec}}.")
  }
  yrs
}

years <- parse_year_spec(Sys.getenv("WHEP_DIAG_YEARS", "2010:2023"))
overlap_years <- intersect(years, whep:::.fbs_overlap_years())
out_dir <- Sys.getenv("WHEP_DIAG_OUT_DIR", "")

cli::cli_h1("Extracting FAOSTAT FBS pins")
fbs_new <- whep:::.extract_cb("faostat-fbs-new", years = years)
fbs_old <- if (length(overlap_years) > 0L) {
  whep:::.extract_cb("faostat-fbs-old", years = overlap_years)
} else {
  NULL
}

cli::cli_h1("Scanning global FBS trade imbalances")
diag <- whep:::.diagnose_fbs_trade_imbalance(
  fbs_new = fbs_new,
  fbs_old = fbs_old,
  ratio_bounds = c(0.85, 1.15),
  excess_threshold = 1e6,
  overlap_years = overlap_years
)

flagged <- dplyr::filter(diag$items, .data$flagged)
cli::cli_alert_info(
  paste0(
    "Scanned {nrow(diag$items)} CBS item{?s} over ",
    "{min(years)}-{max(years)}: {nrow(flagged)} flagged ",
    "(pooled ratio outside [0.85, 1.15] or |mean excess| > 1 Mt)."
  )
)

top_view <- flagged |>
  dplyr::mutate(
    mean_imp_mt = round(.data$mean_import / 1e6, 2),
    mean_exp_mt = round(.data$mean_export / 1e6, 2),
    mean_exc_mt = round(.data$mean_excess / 1e6, 2),
    pooled_ratio = round(.data$pooled_ratio, 3)
  ) |>
  dplyr::select(
    dplyr::any_of(c(
      "item_cbs_code",
      "item_cbs",
      "mean_imp_mt",
      "mean_exp_mt",
      "mean_exc_mt",
      "pooled_ratio",
      "old_pooled_ratio",
      "seam_import_ratio",
      "seam_export_ratio"
    ))
  )
print(as.data.frame(utils::head(top_view, 25L)), digits = 3)

cli::cli_h1("Milk (2848) element breakdown")
milk_el <- whep:::.diagnose_fbs_item_elements(
  fbs_new = fbs_new,
  item_cbs_code = 2848L,
  fbs_old = fbs_old,
  overlap_years = overlap_years
)
if (nrow(milk_el$annual) > 0L) {
  milk_mt <- dplyr::mutate(
    milk_el$annual,
    dplyr::across(
      dplyr::where(is.numeric) &
        !dplyr::any_of(c("year", "import_export_ratio")),
      \(x) round(x / 1e6, 2)
    ),
    import_export_ratio = round(.data$import_export_ratio, 3)
  )
  print(as.data.frame(milk_mt))
}
if (!is.null(milk_el$overlap_delta) && nrow(milk_el$overlap_delta) > 0L) {
  cli::cli_h2("Milk (2848) overlap mean deltas (fbs-new minus fbs-old, Mt/yr)")
  delta_mt <- dplyr::mutate(
    milk_el$overlap_delta,
    new_mt = round(.data$new_mean / 1e6, 2),
    old_mt = round(.data$old_mean / 1e6, 2),
    delta_mt = round(.data$delta / 1e6, 2),
    new_over_old = round(.data$new_over_old, 3)
  ) |>
    dplyr::select("element", "new_mt", "old_mt", "delta_mt", "new_over_old")
  print(as.data.frame(delta_mt))
}

if (!is.na(out_dir) && nzchar(out_dir)) {
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  readr::write_csv(
    diag$items,
    file.path(out_dir, "fbs_trade_imbalance_items.csv")
  )
  readr::write_csv(
    diag$annual,
    file.path(out_dir, "fbs_trade_imbalance_annual.csv")
  )
  readr::write_csv(
    milk_el$annual,
    file.path(out_dir, "milk_2848_elements_annual.csv")
  )
  if (!is.null(milk_el$overlap_delta)) {
    readr::write_csv(
      milk_el$overlap_delta,
      file.path(out_dir, "milk_2848_overlap_deltas.csv")
    )
  }
  cli::cli_alert_success("Wrote diagnostic CSVs to {.path {out_dir}}.")
}

rm(fbs_new, fbs_old)
invisible(gc())
