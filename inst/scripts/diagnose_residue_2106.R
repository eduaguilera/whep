# diagnose_residue_2106.R
# ---------------------------------------------------------------------------
# Reproducible crop-composition diagnostic for CBS item 2106
# ("Other crop residues") under issue whep#1501.
#
# Quantifies fibrous stalks/haulms vs non-fibrous succulent leafy tops/vines
# across gross production, soil incorporation, CBS `feed`, available feed net
# of distribution loss, and CBS `other_uses` globally and in top pig-producing
# regions (China, EU-27, Brazil, USA, Viet Nam, Nigeria).
#
# Purely diagnostic: alters zero live feed-eligibility or CBS defaults.
#
# Usage:
#   Rscript inst/scripts/diagnose_residue_2106.R
#   WHEP_DIAG_YEARS="1961,1990,2010,2020" Rscript inst/scripts/diagnose_residue_2106.R
# ---------------------------------------------------------------------------

suppressPackageStartupMessages({
  if (!isNamespaceLoaded("whep")) {
    devtools::load_all(".")
  }
})

parse_diag_years <- function() {
  raw <- trimws(Sys.getenv("WHEP_DIAG_YEARS", unset = "1961,1990,2010,2020"))
  if (!nzchar(raw)) {
    cli::cli_abort("{.envvar WHEP_DIAG_YEARS} must not be empty.")
  }
  yrs <- suppressWarnings(as.integer(trimws(strsplit(raw, ",", fixed = TRUE)[[
    1L
  ]])))
  if (length(yrs) == 0L || anyNA(yrs)) {
    cli::cli_abort(
      "{.envvar WHEP_DIAG_YEARS} contains invalid year(s): {.val {raw}}."
    )
  }
  yrs
}

years <- parse_diag_years()

cli::cli_h1("Checking 2106 crop classification coverage")
classes <- whep:::.check_residue_2106_classes()
cli::cli_alert_success(
  "All {nrow(classes)} herbaceous primary-crop CBS codes routing to 2106 are
   classified ({sum(classes$residue_class == 'fibrous')} fibrous,
   {sum(classes$residue_class == 'non_fibrous')} non-fibrous)."
)

cli::cli_h1(
  "Building live primary residues for {paste(years, collapse = ', ')}"
)
residues <- whep::get_primary_residues(years = years)

by_crop <- whep:::.diagnose_residue_2106(residues, unclassified = "abort") |>
  whep::add_item_cbs_name(
    code_column = "item_cbs_code_crop",
    name_column = "item_cbs_crop"
  )

by_polity <- whep:::.residue_2106_feed_shares(residues, unclassified = "abort")

cli::cli_h1("Global 2106 fibrous vs non-fibrous summary (Mt DM)")
global_class <- by_crop |>
  dplyr::summarise(
    gross_dm_mt = sum(.data$gross_dm_t) / 1e6,
    recovered_dm_mt = sum(.data$recovered_dm_t) / 1e6,
    soil_dm_mt = sum(.data$soil_dm_t) / 1e6,
    feed_dm_mt = sum(.data$feed_dm_t) / 1e6,
    avail_feed_dm_mt = sum(.data$avail_feed_dm_t) / 1e6,
    other_uses_dm_mt = sum(.data$other_uses_dm_t) / 1e6,
    .by = c("year", "residue_class")
  ) |>
  dplyr::mutate(
    gross_tot = sum(.data$gross_dm_mt),
    feed_tot = sum(.data$feed_dm_mt),
    gross_pct = dplyr::if_else(
      .data$gross_tot > 0,
      100 * .data$gross_dm_mt / .data$gross_tot,
      NA_real_
    ),
    feed_pct = dplyr::if_else(
      .data$feed_tot > 0,
      100 * .data$feed_dm_mt / .data$feed_tot,
      NA_real_
    ),
    .by = "year"
  ) |>
  dplyr::select(-"gross_tot", -"feed_tot") |>
  dplyr::arrange(.data$year, .data$residue_class)
print(global_class, n = 20, width = 140)

cli::cli_h1("Latest year crop-by-crop breakdown (Mt DM)")
latest_yr <- max(years)
latest_crops <- by_crop |>
  dplyr::filter(.data$year == latest_yr) |>
  dplyr::transmute(
    item_cbs_code_crop = .data$item_cbs_code_crop,
    item_cbs_crop = .data$item_cbs_crop,
    residue_class = .data$residue_class,
    residue_subgroup = .data$residue_subgroup,
    gross_dm_mt = round(.data$gross_dm_t / 1e6, 2),
    gross_pct = round(100 * .data$gross_share, 2),
    feed_dm_mt = round(.data$feed_dm_t / 1e6, 2),
    feed_pct = round(100 * .data$feed_share, 2),
    soil_dm_mt = round(.data$soil_dm_t / 1e6, 2),
    other_dm_mt = round(.data$other_uses_dm_t / 1e6, 2)
  )
print(latest_crops, n = 40, width = 140)

cli::cli_h1("Top pig-producing regions ({latest_yr}, Mt DM)")
pol_raw <- unclass(whep::polities)
pol_tbl <- tibble::as_tibble(pol_raw[setdiff(names(pol_raw), "geom")])
eu27_iso3 <- c(
  "AUT",
  "BEL",
  "BGR",
  "HRV",
  "CYP",
  "CZE",
  "DNK",
  "EST",
  "FIN",
  "FRA",
  "DEU",
  "GRC",
  "HUN",
  "IRL",
  "ITA",
  "LVA",
  "LTU",
  "LUX",
  "MLT",
  "NLD",
  "POL",
  "PRT",
  "ROU",
  "SVK",
  "SVN",
  "ESP",
  "SWE"
)
eu_codes <- unique(c(
  pol_tbl$polity_code[pol_tbl$iso3_code %in% eu27_iso3],
  pol_tbl$polity_code[pol_tbl$iso3c %in% eu27_iso3],
  pol_tbl$polity_code[grepl("^(DDR|FRG|DEU|CSK|BLX|BEL)-", pol_tbl$polity_code)]
))
iso_match <- function(code) {
  unique(c(
    pol_tbl$polity_code[pol_tbl$iso3_code %in% code],
    pol_tbl$polity_code[pol_tbl$iso3c %in% code]
  ))
}

regional <- by_polity |>
  dplyr::mutate(
    pig_region = dplyr::case_when(
      .data$polity_code %in% iso_match("CHN") ~ "China",
      .data$polity_code %in% eu_codes ~ "EU-27",
      .data$polity_code %in% iso_match("BRA") ~ "Brazil",
      .data$polity_code %in% iso_match("USA") ~ "USA",
      .data$polity_code %in% c(iso_match("VNM"), "F237-1954-1975") ~ "Viet Nam",
      .data$polity_code %in% iso_match("NGA") ~ "Nigeria",
      .default = "Rest of World"
    )
  ) |>
  dplyr::summarise(
    gross_dm_mt = sum(.data$gross_dm_t) / 1e6,
    gross_non_fibrous_mt = sum(.data$gross_non_fibrous_dm_t) / 1e6,
    feed_dm_mt = sum(.data$feed_dm_t) / 1e6,
    feed_non_fibrous_mt = sum(.data$feed_non_fibrous_dm_t) / 1e6,
    avail_non_fibrous_mt = sum(.data$avail_non_fibrous_dm_t) / 1e6,
    .by = c("year", "pig_region")
  ) |>
  dplyr::mutate(
    non_fibrous_gross_pct = dplyr::if_else(
      .data$gross_dm_mt > 0,
      100 * .data$gross_non_fibrous_mt / .data$gross_dm_mt,
      NA_real_
    ),
    non_fibrous_feed_pct = dplyr::if_else(
      .data$feed_dm_mt > 0,
      100 * .data$feed_non_fibrous_mt / .data$feed_dm_mt,
      NA_real_
    )
  ) |>
  dplyr::filter(.data$year == latest_yr) |>
  dplyr::arrange(dplyr::desc(.data$feed_non_fibrous_mt))
print(regional, n = 10, width = 140)

cli::cli_alert_success("Diagnostic complete (live feed defaults untouched).")
