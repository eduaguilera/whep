# Variable registry for the validation harness + WHEP-side extractors.
#
# A "variable" is the unit of what gets validated. Each declares an ARCHETYPE
# that decides how it is checked:
#   - external   : WHEP value vs an authoritative external figure (production,
#                  area, occupation intensity). Comparator: ratio within tol.
#   - parameter  : a coefficient/weight WHEP uses vs an authoritative coefficient
#                  (cycle length, cropping intensity). Comparator: ratio within tol.
#   - internal   : WHEP's own consistency, no external source (time-series
#                  stability). Handled by stability.R.
#
# `grain` says at what level the comparison is made; `gt_sources` is the hint the
# research agent uses to find ground truth. The WHEP value for each variable is
# produced by the extractor functions below (all run from packaged data + the
# public production pin - no LPJmL inputs).

whep_variable_registry <- function() {
  tibble::tribble(
    ~name, ~archetype, ~unit, ~grain, ~tolerance_pct, ~gt_sources,
    "production", "external", "tonnes", "country_crop_year", 8,
    "USDA NASS (local) / EUROSTAT / national stats / FAOSTAT",
    "area", "external", "ha", "country_crop_year", 8,
    "USDA NASS / EUROSTAT / national stats (area harvested)",
    "occupation", "external", "ha_yr_per_t", "country_crop_year", 35,
    "ecoinvent / WFLDB / published LCA land occupation (m2*yr per kg)",
    "land_per_tonne", "external", "ha_yr_per_t", "country_crop_year", 35,
    "LCA literature (full-year basis): physical land held per kg, m2*yr per kg",
    "cycle_length", "parameter", "months", "crop", 30,
    "FAO crop calendars / GGCMI mean growing-season length",
    "cropping_intensity", "parameter", "ratio", "country_crop", 20,
    "GAEZ / SPAM harvested-to-physical (multi-cropping) ratio",
    "stability", "internal", "ratio", "timeseries", NA_real_,
    "none (WHEP's own series); see stability.R"
  )
}

# Print the registry as a manifest the workflow can parse.
emit_variable_manifest <- function() {
  cat("VARIABLES_JSON_START\n")
  cat(jsonlite::toJSON(
    whep_variable_registry(),
    dataframe = "rows",
    auto_unbox = TRUE,
    pretty = TRUE
  ))
  cat("\nVARIABLES_JSON_END\n")
}

# --- WHEP-side extractors ----------------------------------------------------

# Cycle length (months) per crop - the MIRCA2000 occupation weight WHEP uses.
extract_cycle_length <- function() {
  path <- system.file("extdata", "mirca_season.csv", package = "whep")
  if (!nzchar(path) || !file.exists(path)) {
    cli::cli_abort("Could not locate {.file extdata/mirca_season.csv} in whep.")
  }
  readr::read_csv(path, show_col_types = FALSE) |>
    dplyr::transmute(
      item_cbs_code = as.integer(.data$item_cbs_code),
      whep_value = as.numeric(.data$season_months)
    )
}

# Land occupation intensity (ha-yr per tonne) per (polity, area, item, year):
# the land-time WHEP's hectare-year extension ties up, divided by production.
extract_occupation_intensity <- function(production, years = NULL) {
  harvested <- .harvested_area_for_validation(production)
  if (nrow(harvested) == 0L) {
    return(.empty_var_tibble("occupation_ha_yr", "tonnes"))
  }
  occ <- whep::build_hayr_land_extension(harvested = harvested) |>
    dplyr::select(
      "year",
      "polity_code",
      "item_cbs_code",
      occupation_ha_yr = "impact_u"
    )
  prod_t <- .prod_tonnes_for_validation(production)
  out <- occ |>
    dplyr::inner_join(
      prod_t,
      by = c("year", "polity_code", "item_cbs_code"),
      na_matches = "never"
    ) |>
    dplyr::mutate(whep_value = .data$occupation_ha_yr / .data$tonnes) |>
    dplyr::filter(is.finite(.data$whep_value)) |>
    .attach_val_area_code()
  .filter_years(out, years)
}

# Land per tonne (ha-yr/t) per (polity, area, item, year): CROPGRIDS physical
# area (land actually held for the year) divided by production. This is the
# FULL-YEAR occupation basis, like-for-like with LCA m2*yr/kg - unlike the
# "active" hayr occupation, it charges the whole year, not just the cycle.
extract_land_per_tonne <- function(production, years = NULL) {
  harvested <- .harvested_area_for_validation(production)
  if (nrow(harvested) == 0L) {
    return(.empty_var_tibble("physical_ha", "tonnes"))
  }
  physical <- whep::build_cropgrids_land_extension(harvested = harvested) |>
    dplyr::select(
      "year",
      "polity_code",
      "item_cbs_code",
      physical_ha = "impact_u"
    )
  prod_t <- .prod_tonnes_for_validation(production)
  out <- physical |>
    dplyr::inner_join(
      prod_t,
      by = c("year", "polity_code", "item_cbs_code"),
      na_matches = "never"
    ) |>
    dplyr::mutate(whep_value = .data$physical_ha / .data$tonnes) |>
    dplyr::filter(is.finite(.data$whep_value)) |>
    .attach_val_area_code()
  .filter_years(out, years)
}

# Cropping intensity (harvested / physical) per (polity, area, item): WHEP's
# per-crop multi-cropping factor, from CROPGRIDS physical vs harvested area.
extract_cropping_intensity <- function(production, years = NULL) {
  harvested <- .harvested_area_for_validation(production)
  if (nrow(harvested) == 0L) {
    return(.empty_var_tibble("harvested_ha", "physical_ha"))
  }
  physical <- whep::build_cropgrids_land_extension(harvested = harvested) |>
    dplyr::select(
      "year",
      "polity_code",
      "item_cbs_code",
      physical_ha = "impact_u"
    )
  out <- harvested |>
    dplyr::inner_join(
      physical,
      by = c("year", "polity_code", "item_cbs_code"),
      na_matches = "never"
    ) |>
    dplyr::filter(
      is.finite(.data$physical_ha),
      .data$physical_ha > 0,
      is.finite(.data$harvested_ha)
    ) |>
    dplyr::mutate(whep_value = .data$harvested_ha / .data$physical_ha) |>
    .attach_val_area_code()
  .filter_years(out, years)
}

# --- helpers -----------------------------------------------------------------

.empty_var_tibble <- function(num_col, den_col) {
  out <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    area_code = integer(),
    item_cbs_code = integer(),
    whep_value = numeric()
  )
  out[[num_col]] <- numeric()
  out[[den_col]] <- numeric()
  out
}

.ensure_val_polity <- function(production) {
  if (rlang::has_name(production, "polity_code")) {
    return(production)
  }
  if (!rlang::has_name(production, "area_code")) {
    cli::cli_abort(
      "{.arg production} must contain {.field polity_code} or \\
       {.field area_code}."
    )
  }
  whep::add_polity_code(
    production,
    code_column = "area_code",
    year_column = "year",
    polity_code_column = "polity_code"
  )
}

.attach_val_area_code <- function(df) {
  if (rlang::has_name(df, "area_code")) {
    return(df)
  }
  lkp <- whep::polity_area_crosswalk |>
    dplyr::filter(!is.na(.data$area_code), !is.na(.data$polity_code)) |>
    dplyr::distinct(
      .data$polity_code,
      .data$area_code,
      .data$polity_area_code
    ) |>
    dplyr::mutate(n_areas = dplyr::n(), .by = "polity_code") |>
    dplyr::mutate(
      area_code = dplyr::if_else(
        .data$n_areas == 1L,
        as.integer(.data$area_code),
        as.integer(.data$polity_area_code)
      )
    ) |>
    dplyr::filter(!is.na(.data$area_code)) |>
    dplyr::distinct(.data$polity_code, .keep_all = TRUE) |>
    dplyr::select("polity_code", "area_code")
  dplyr::left_join(df, lkp, by = "polity_code", na_matches = "never")
}

.harvested_area_for_validation <- function(production) {
  production |>
    .ensure_val_polity() |>
    dplyr::filter(
      .data$unit == "ha",
      !is.na(.data$item_cbs_code),
      !is.na(.data$polity_code),
      is.finite(.data$value)
    ) |>
    dplyr::summarise(
      harvested_ha = sum(.data$value),
      .by = c("year", "polity_code", "item_cbs_code")
    )
}

.prod_tonnes_for_validation <- function(production) {
  production |>
    .ensure_val_polity() |>
    dplyr::filter(
      .data$unit == "tonnes",
      !is.na(.data$item_cbs_code),
      !is.na(.data$polity_code),
      is.finite(.data$value),
      .data$value > 0
    ) |>
    dplyr::summarise(
      tonnes = sum(.data$value),
      .by = c("year", "polity_code", "item_cbs_code")
    )
}

.filter_years <- function(x, years) {
  if (is.null(years)) {
    return(x)
  }
  yrs <- suppressWarnings(as.integer(years))
  if (any(is.na(yrs))) {
    cli::cli_abort("Non-integer year value in {.arg years}.")
  }
  dplyr::filter(x, .data$year %in% yrs)
}
