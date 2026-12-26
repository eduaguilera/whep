#!/usr/bin/env Rscript
# diagnose_spain_grafs_inputs.R
#
# Mechanical provincial coherence diagnostic for the Spain GRAFS input pin
# family (eduaguilera/whep#1621):
#   1. Cotton co-product provincial coherence (Cotton fiber vs Cottonseed)
#   2. Combined cotton area vs admin-stats-spain-provinces reference area
#   3. All-crop category-fallback clone scan (distinct crops sharing identical
#      provincial distributions)
#   4. Stale carryover flatline scan (e.g. MissingLab plateaus)
#   5. Cross-pin parity across crop_area_npp_ygpitr_no_fallow, npp_ygpit,
#      and n_balance_ygpit_all
#
# Usage:
#   Rscript inst/scripts/diagnose_spain_grafs_inputs.R

suppressPackageStartupMessages({
  if (!isNamespaceLoaded("whep")) {
    devtools::load_all(".")
  }
  library(dplyr)
})

.dsg_safe_min <- function(x) {
  x <- x[!is.na(x)]
  if (length(x) == 0L) NA_real_ else min(x)
}

.dsg_safe_max <- function(x) {
  x <- x[!is.na(x)]
  if (length(x) == 0L) NA_real_ else max(x)
}

cat("Reading Spain GRAFS input pins...\n")
crop_nf <- whep::whep_read_file("crop_area_npp_ygpitr_no_fallow") |>
  dplyr::filter(.data$Year >= 1961L, .data$Year <= 2020L)

cat("\n=== 1. Cotton co-product provincial coherence (1961-2020) ===\n")
cotton_coh <- whep:::.spain_coprod_coherence(
  crop_nf,
  crop_a = "Cotton fiber",
  crop_b = "Cottonseed"
)
cat(
  sprintf(
    "Years checked: %d | Flagged incoherent: %d | Median prod TVD: %.3f | 2020 prod TVD: %.3f\n",
    nrow(cotton_coh),
    sum(cotton_coh$flag_incoherent),
    stats::median(cotton_coh$tvd_prod, na.rm = TRUE),
    cotton_coh$tvd_prod[cotton_coh$year == 2020L][1L]
  )
)
cotton_coh |>
  dplyr::filter(
    .data$year %in% c(1961L, 1980L, 1990L, 2000L, 2010L, 2015L, 2020L)
  ) |>
  dplyr::select(
    "year",
    "prod_a_t",
    "prod_b_t",
    "tvd_prod",
    "tvd_area",
    "top_prov_a",
    "top_prov_b",
    "ratio_spread",
    "flag_incoherent"
  ) |>
  print(n = 20)

cat(
  "\n=== 2. Combined cotton area vs admin-stats-spain-provinces (1961-2020) ===\n"
)
admin_spain <- whep::whep_read_file("admin-stats-spain-provinces")
parent_area <- admin_spain |>
  dplyr::filter(
    .data$year >= 1961L,
    .data$year <= 2020L,
    .data$quantity == "area",
    .data$source_native_item_code %in% c("767", "329")
  ) |>
  dplyr::summarise(
    parent_area_ha = sum(.data$value, na.rm = TRUE),
    .by = "year"
  )
rm(admin_spain)
invisible(gc(verbose = FALSE))

area_check <- whep:::.spain_area_double_count(
  crop_nf,
  parent_area_df = parent_area
)
cat(
  sprintf(
    "Years checked: %d | Flagged double-counted (>1.35x): %d | Ratio range: %.2fx-%.2fx\n",
    nrow(area_check),
    sum(area_check$flag_double_counted, na.rm = TRUE),
    .dsg_safe_min(area_check$area_ratio),
    .dsg_safe_max(area_check$area_ratio)
  )
)
area_check |>
  dplyr::filter(
    .data$year %in% c(1961L, 1980L, 1990L, 2000L, 2010L, 2015L, 2020L)
  ) |>
  print(n = 20)

cat(
  "\n=== 3. Category-fallback clone scan (2020, area >= 500 ha, TVD <= 0.05) ===\n"
)
clones_2020 <- whep:::.spain_clone_fallback_scan(
  crop_nf,
  year_target = 2020L,
  max_tvd = 0.05,
  min_area_ha = 500
)
cat(
  "Flagged near-identical provincial crop pairs in 2020:",
  nrow(clones_2020),
  "\n"
)
print(clones_2020, n = 30)

cat("\n=== 4. Stale carryover flatline scan (1961-2020, >= 5 yr plateau) ===\n")
flatlines <- whep:::.spain_carryover_flatlines(crop_nf, min_run = 5L)
cat("Flagged crops with >= 5-year carryover plateau:", nrow(flatlines), "\n")
print(flatlines, n = 30)

cat(
  "\n=== 5. Cross-pin cotton parity (crop_nf vs npp_ygpit vs n_balance_ygpit_all) ===\n"
)
cotton_nf_slice <- dplyr::filter(
  crop_nf,
  .data$Name_biomass %in% c("Cotton fiber", "Cottonseed")
)
rm(crop_nf)
invisible(gc(verbose = FALSE))

npp_slice <- whep::whep_read_file("npp_ygpit") |>
  dplyr::filter(
    .data$Year >= 1961L,
    .data$Year <= 2020L,
    .data$Name_biomass %in% c("Cotton fiber", "Cottonseed")
  )
nbal_slice <- whep::whep_read_file("n_balance_ygpit_all") |>
  dplyr::filter(
    .data$Year >= 1961L,
    .data$Year <= 2020L,
    .data$Name_biomass %in% c("Cotton fiber", "Cottonseed")
  )

parity <- whep:::.spain_pin_family_parity(
  cotton_nf_slice,
  npp_slice,
  nbal_slice
)
cat(
  sprintf(
    "Province-crop-year cells checked: %d | Flagged mismatches: %d | Max prod diff: %.3e t | Max N diff: %.3e t N\n",
    nrow(parity),
    sum(parity$flag_mismatch, na.rm = TRUE),
    .dsg_safe_max(parity$diff_prod_t),
    .dsg_safe_max(parity$diff_prod_n)
  )
)
rm(cotton_nf_slice, npp_slice, nbal_slice)
invisible(gc(verbose = FALSE))
