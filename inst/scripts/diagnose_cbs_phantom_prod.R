# diagnose_cbs_phantom_prod.R
# Audit CBS production booked without primary production (whep#1623).
# Read-only diagnostic: builds primary production and CBS for the requested
# year span, runs whep:::.diagnose_cbs_phantom_prod() and prints the item-class,
# mechanism, item, and top-polity census.
#
# Usage:
#   Rscript inst/scripts/diagnose_cbs_phantom_prod.R [start_year] [end_year] [out_dir]

suppressPackageStartupMessages({
  if (!isNamespaceLoaded("whep")) {
    devtools::load_all(".")
  }
})

.dcp_parse_args <- function(args) {
  start_year <- if (length(args) >= 1L) {
    suppressWarnings(as.integer(args[[1L]]))
  } else {
    1961L
  }
  end_year <- if (length(args) >= 2L) {
    suppressWarnings(as.integer(args[[2L]]))
  } else {
    2023L
  }
  if (is.na(start_year) || is.na(end_year) || start_year > end_year) {
    cli::cli_abort(
      "Invalid year range: start_year={.val {start_year}}, end_year={.val {end_year}}."
    )
  }
  out_dir <- if (length(args) >= 3L) args[[3L]] else NULL
  list(start_year = start_year, end_year = end_year, out_dir = out_dir)
}

.dcp_geo_col <- function(df) {
  hits <- intersect(
    c("reporting_polity_code", "polity_code", "area_code"),
    names(df)
  )
  if (length(hits) == 0L) {
    cli::cli_abort(
      "Expected one of {.field reporting_polity_code}, {.field polity_code}, or {.field area_code}."
    )
  }
  hits[[1L]]
}

parsed_args <- .dcp_parse_args(commandArgs(trailingOnly = TRUE))
start_year <- parsed_args$start_year
end_year <- parsed_args$end_year
out_dir <- parsed_args$out_dir

cat(sprintf(
  "Building primary production and CBS for %d-%d...\n",
  start_year,
  end_year
))
primary <- whep::build_primary_production(
  start_year = start_year,
  end_year = end_year
)
cbs <- whep::build_commodity_balances(
  primary,
  start_year = start_year,
  end_year = end_year
)

diag_all <- whep:::.diagnose_cbs_phantom_prod(
  cbs = cbs,
  primary = primary,
  item_classes = "all"
)
rm(cbs, primary)
gc(verbose = FALSE)

cat("\n=== CBS zero-primary production by item class ===\n")
by_class <- diag_all |>
  dplyr::summarise(
    n_rows = dplyr::n(),
    n_items = dplyr::n_distinct(.data$item_cbs_code),
    total_mt = round(sum(.data$cbs_prod_t, na.rm = TRUE) / 1e6, 3),
    mt_1961_2009 = round(
      sum(.data$cbs_prod_t[.data$year <= 2009L], na.rm = TRUE) / 1e6,
      3
    ),
    mt_2010_2023 = round(
      sum(.data$cbs_prod_t[.data$year >= 2010L], na.rm = TRUE) / 1e6,
      3
    ),
    .by = "item_class"
  ) |>
  dplyr::arrange(dplyr::desc(.data$total_mt))
print(by_class, n = Inf)

diag_crop <- dplyr::filter(diag_all, .data$item_class == "primary_crop")
summary_crop <- whep:::.summarise_cbs_phantom_prod(diag_crop)

cat("\n=== Primary-crop phantom production by mechanism ===\n")
print(summary_crop$by_mechanism, n = Inf)

cat("\n=== Primary-crop phantom production by item (top 30) ===\n")
print(utils::head(summary_crop$by_item, 30L), n = 30L)

geo_col <- .dcp_geo_col(diag_crop)
cat("\n=== Top 20 polities by primary-crop phantom production ===\n")
top_pol <- diag_crop |>
  dplyr::summarise(
    n_rows = dplyr::n(),
    n_items = dplyr::n_distinct(.data$item_cbs_code),
    total_mt = round(sum(.data$cbs_prod_t, na.rm = TRUE) / 1e6, 4),
    .by = dplyr::all_of(geo_col)
  ) |>
  dplyr::arrange(dplyr::desc(.data$total_mt))
print(utils::head(top_pol, 20L), n = 20L)

if (!is.null(out_dir) && !is.na(out_dir) && nzchar(out_dir)) {
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  utils::write.csv(
    by_class,
    file.path(out_dir, "phantom_prod_by_class.csv"),
    row.names = FALSE
  )
  utils::write.csv(
    summary_crop$by_mechanism,
    file.path(out_dir, "phantom_prod_primary_crop_by_mechanism.csv"),
    row.names = FALSE
  )
  utils::write.csv(
    summary_crop$by_item,
    file.path(out_dir, "phantom_prod_primary_crop_by_item.csv"),
    row.names = FALSE
  )
  utils::write.csv(
    diag_crop,
    file.path(out_dir, "phantom_prod_primary_crop_rows.csv"),
    row.names = FALSE
  )
  cat(sprintf("\nWrote diagnostic CSVs to %s\n", out_dir))
}
