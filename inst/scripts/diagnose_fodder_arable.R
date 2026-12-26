# diagnose_fodder_arable.R
# Reproducible global diagnostic for whep#1828: flat-backfilled fodder area
# carried backward to 1961 by `.fill_fodder_gaps()` and compared against
# physical arable land from `get_arable_permanent_land()`.
#
# Read-only diagnostic: changes no published values.
# Usage:
#   Rscript inst/scripts/diagnose_fodder_arable.R
#   WHEP_DIAG_OUT_DIR=/tmp/fodder_diag Rscript inst/scripts/diagnose_fodder_arable.R

suppressPackageStartupMessages({
  if (!("whep" %in% loadedNamespaces())) {
    devtools::load_all(".", quiet = TRUE)
  }
  library(rlang)
})

out_dir <- Sys.getenv("WHEP_DIAG_OUT_DIR", unset = "")
years_post <- 1961L:2022L

cat("Building primary production (1961-2022)...\n")
prod <- whep::get_primary_production(years = years_post)

cat("Reading physical arable land (1961-2022)...\n")
arable <- whep::get_arable_permanent_land(years = years_post)

cat("Running .check_fodder_vs_arable()...\n")
report <- whep:::.check_fodder_vs_arable(
  production = prod,
  arable_land = arable,
  warn = FALSE
)

rm(prod)
whep::whep_clear_cache()
gc()

cat("\n=== Global summary (1961-2022, CBS 2000-2003 arable fodder) ===\n")
print(as.data.frame(report$summary))

.dfa_summarise_excess <- function(arable_excess) {
  exc <- arable_excess[
    !is.na(arable_excess$exceeds_arable) & arable_excess$exceeds_arable,
    ,
    drop = FALSE
  ]
  if (nrow(exc) == 0L) {
    return(tibble::tibble(
      polity_code = character(),
      n_years = integer(),
      n_years_with_backfill = integer(),
      first_year = integer(),
      last_year = integer(),
      max_ratio = numeric(),
      excess_mha_yr = numeric(),
      backfill_driven_mha_yr = numeric()
    ))
  }
  exc |>
    dplyr::summarise(
      n_years = dplyr::n(),
      n_years_with_backfill = sum(
        !is.na(.data$fodder_carried_back_ha) & .data$fodder_carried_back_ha > 0
      ),
      first_year = min(.data$year, na.rm = TRUE),
      last_year = max(.data$year, na.rm = TRUE),
      max_ratio = if (any(!is.na(.data$fodder_arable_ratio))) {
        round(max(.data$fodder_arable_ratio, na.rm = TRUE), 3)
      } else {
        NA_real_
      },
      excess_mha_yr = round(sum(.data$fodder_excess_ha, na.rm = TRUE) / 1e6, 3),
      backfill_driven_mha_yr = round(
        sum(
          .data$fodder_excess_ha[
            !is.na(.data$fodder_carried_back_ha) &
              .data$fodder_carried_back_ha > 0
          ],
          na.rm = TRUE
        ) /
          1e6,
        3
      ),
      .by = "polity_code"
    ) |>
    dplyr::arrange(dplyr::desc(.data$excess_mha_yr))
}

exc <- report$arable_excess[
  !is.na(report$arable_excess$exceeds_arable) &
    report$arable_excess$exceeds_arable,
  ,
  drop = FALSE
]
if (nrow(exc) > 0L) {
  cat(
    "\n=== Top 20 polities by cumulative fodder > arable excess (1961-2022) ===\n"
  )
  by_pol <- .dfa_summarise_excess(report$arable_excess)
  print(utils::head(by_pol, 20L), n = 20L)
}

if (nrow(report$flat_backfills) > 0L) {
  cat("\n=== Top 20 flat-backfilled fodder series (1961-2022) ===\n")
  top_bf <- report$flat_backfills |>
    dplyr::mutate(
      anchor_mha = round(.data$anchor_ha / 1e6, 3),
      backfilled_mha_yr = round(.data$backfilled_ha_yr / 1e6, 3)
    ) |>
    dplyr::select(
      "polity_code",
      "item_prod_code",
      "first_year",
      "anchor_year",
      "n_backfill_years",
      "anchor_mha",
      "backfilled_mha_yr",
      "detected_by"
    )
  print(utils::head(top_bf, 20L), n = 20L)
}

if (!is.na(out_dir) && nzchar(out_dir)) {
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  readr::write_csv(
    report$summary,
    file.path(out_dir, "fodder_arable_summary.csv")
  )
  readr::write_csv(
    exc,
    file.path(out_dir, "fodder_arable_excess_rows.csv")
  )
  readr::write_csv(
    report$flat_backfills,
    file.path(out_dir, "fodder_flat_backfills.csv")
  )
  cat("\nWrote diagnostic CSVs to:", out_dir, "\n")
}
