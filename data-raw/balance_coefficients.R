# Build the soil-balance coefficient datasets (Module B, Task B1).
#
# Reads the structural CSVs under inst/extdata/balances/ and saves them
# as package datasets:
#   - soc_turnover_params: per-model SOC turnover parameters (HSOC, RothC,
#     ICBM, AMG, Century) in long form.
#   - amg_h_by_input_type: AMG humification coefficient h by carbon input
#     type, with matching order and regex pattern.
#   - soil_cn_ratios: soil carbon-to-nitrogen ratios used to convert SOC
#     change to net nitrogen mineralization / sequestration.
#   - residue_humification: per-input-type fraction of carbon stabilised
#     directly into humus (HSOC effective humification fraction).

soc_turnover_params <- here::here(
  "inst",
  "extdata",
  "balances",
  "soc_turnover_params.csv"
) |>
  readr::read_csv(show_col_types = FALSE)

amg_h_by_input_type <- here::here(
  "inst",
  "extdata",
  "balances",
  "amg_h_by_input_type.csv"
) |>
  readr::read_csv(show_col_types = FALSE)

soil_cn_ratios <- here::here(
  "inst",
  "extdata",
  "balances",
  "soil_cn_ratios.csv"
) |>
  readr::read_csv(show_col_types = FALSE)

residue_humification <- here::here(
  "inst",
  "extdata",
  "balances",
  "residue_humification.csv"
) |>
  readr::read_csv(show_col_types = FALSE)

# Module B (Task B3 / T24) generic land-use monthly soil-cover curve feeding the
# RothC/HSOC cover factor (crop growth-stage canopy for cropland, perennial
# cover for grassland/natural). See R/datasets_balances.R @source for provenance.
soc_soil_cover_curve <- here::here(
  "inst",
  "extdata",
  "balances",
  "soc_soil_cover_curve.csv"
) |>
  readr::read_csv(show_col_types = FALSE) |>
  dplyr::mutate(months_from_peak = as.integer(months_from_peak))

# Module C (Task C1) nitrogen-loss coefficient datasets.
.read_balance_csv <- function(name) {
  here::here("inst", "extdata", "balances", name) |>
    readr::read_csv(show_col_types = FALSE)
}

n2o_efs_disaggregated <- .read_balance_csv("n2o_efs_disaggregated.csv")
fertiliser_n2o_modifiers <- .read_balance_csv("fertiliser_n2o_modifiers.csv")
meisinger_denitrification <- .read_balance_csv("meisinger_denitrification.csv")
drainage_ranges <- .read_balance_csv("drainage_ranges.csv")
subsoil_no3_reduction <- .read_balance_csv("subsoil_no3_reduction.csv")
manner_params <- .read_balance_csv("manner_params.csv")
n_attenuation_constants <- .read_balance_csv("n_attenuation_constants.csv")
ipcc_2019_soil_n_ef <- .read_balance_csv("ipcc_2019_soil_n_ef.csv")
fao56_root_depth <- .read_balance_csv("fao56_root_depth.csv")
# IMAGE-GNM root-zone leaching class factors: Beusen et al. (2015) Table 2
# (p. 4053) and f_landuse (p. 4052). See R/datasets_balances.R @source.
image_gnm_leaching_factors <- .read_balance_csv(
  "image_gnm_leaching_factors.csv"
)
# IMAGE-GNM surface runoff and erosion factors: Beusen et al. (2015) Table 3
# (p. 4056) and the authors' supplement code. See R/datasets_balances.R
# @source.
image_gnm_runoff_factors <- .read_balance_csv("image_gnm_runoff_factors.csv")

# Resolve an ISO3 area label to the numeric FAOSTAT area code every other
# area_code in this package uses. Aborts on an ISO3 the crosswalk does not
# know, and on one that names two areas (ETH is both 62, Ethiopia PDR, and
# 238; SDN is both 206, former Sudan, and 276), where taking whichever row
# came first would silently date the series.
.iso3_to_area_code <- function(iso3) {
  if (anyNA(iso3) || any(!nzchar(trimws(iso3)))) {
    n_bad <- sum(is.na(iso3) | !nzchar(trimws(iso3)))
    cli::cli_abort(c(
      "Cannot resolve an ISO3 area label to a FAOSTAT area code.",
      "x" = "{.arg iso3} has {n_bad} missing or blank value{?s}."
    ))
  }
  if (!exists("polity_area_crosswalk")) {
    load(here::here("data", "polity_area_crosswalk.rda"))
  }
  codes <- polity_area_crosswalk |>
    dplyr::filter(
      !is.na(.data$area_iso3c),
      .data$area_iso3c %in% iso3,
      !is.na(.data$area_code)
    ) |>
    dplyr::distinct(.data$area_iso3c, .data$area_code)

  unknown <- setdiff(iso3, codes$area_iso3c)
  if (length(unknown) > 0) {
    cli::cli_abort(c(
      "Cannot resolve an ISO3 area label to a FAOSTAT area code.",
      "x" = "Not in polity_area_crosswalk: {.val {unknown}}."
    ))
  }
  ambiguous <- unique(codes$area_iso3c[duplicated(codes$area_iso3c)])
  if (length(ambiguous) > 0) {
    cli::cli_abort(c(
      "An ISO3 area label maps to more than one FAOSTAT area code.",
      "x" = "Ambiguous: {.val {ambiguous}}.",
      "i" = "Label the source rows with the era they cover."
    ))
  }

  as.integer(codes$area_code[match(iso3, codes$area_iso3c)])
}

# Resolve an ISO3 area label plus a data year to the polity code string
# ("ESP-1800-2025") that epic whep#458 asks every territory identifier in this
# package to carry.
#
# This used to be a private copy of that resolver, and its copy of the year
# predicate read `polity_end_year` INCLUSIVELY (`to_year >= one_year`) while the
# column is exclusive at a succession everywhere else (#577). Over the shipped
# crosswalk that disagreed with the package convention on 313 (ISO3, year)
# pairs: 299 abort loudly with two candidates, and 14 resolved SILENTLY to the
# interval that had ended on that very year -- a coefficient booked to a polity
# Resolve each benchmark (iso3, year) through `whep::resolve_polity_label()`,
# aborting loudly if any row fails to resolve cleanly so a re-dated or split
# territory becomes a build error rather than shipping NA.
.iso3_year_to_polity_code <- function(iso3, year) {
  if (length(iso3) != length(year)) {
    cli::cli_abort(
      "{.arg iso3} ({length(iso3)}) and {.arg year} ({length(year)}) must have the same length."
    )
  }
  if (anyNA(iso3) || anyNA(year)) {
    n_bad <- sum(is.na(iso3) | is.na(year))
    cli::cli_abort(c(
      "Cannot resolve an ISO3 area label and year to a polity code.",
      "x" = "{n_bad} row{?s} ha{?s/ve} missing {.arg iso3} or {.arg year}."
    ))
  }
  resolved <- whep::resolve_polity_label(iso3, year = as.integer(year))
  missing <- is.na(resolved)
  if (any(missing)) {
    labels <- paste(iso3[missing], year[missing])
    cli::cli_abort(c(
      "Cannot resolve an ISO3 area label and year to a polity code.",
      "x" = "Unresolved: {.val {labels}}."
    ))
  }
  resolved
}

# Module C (Task C3) human-population nitrogen coefficient datasets.
# human_n_reference is the raw calibration benchmark series (see
# R/datasets_balances.R @source for provenance), read from the vendored
# urban_n_reference.csv under its own file name. human_kgn_cap_reference is
# the DERIVED per-capita rate; it is NOT recomputed here (see
# data-raw/build_human_kgn_cap.R for how it was built and how to regenerate
# it against real HYDE data).
#
# The vendored urban_n_reference.csv labels its area with an ISO3 string,
# while every other area_code in this package is the numeric FAOSTAT
# code -- the other half of this same derivation,
# data-raw/build_human_kgn_cap.R, filters on the numeric area code.
# One concept keyed two ways, so the series could not be joined to any
# area-keyed table without a hand conversion and the column name gave no hint
# that one was needed (whep#401). The label is resolved here rather than
# rewritten in the vendored CSV, which would diverge from its source, and
# looked up in the crosswalk rather than written as a literal 203, so a
# renamed or re-coded territory becomes a build error instead of a wrong join.
#
# That made the series joinable, and a FAOSTAT area code is still not what epic
# whep#458 asks a territory identifier to be: 203 is an aggregation bucket, the
# polity is ESP-1800-2025. polity_code is therefore ATTACHED next to area_code
# rather than replacing it (whep#495), the same attach-do-not-replace choice
# whep#424 made for the 25 area-keyed exports, so nothing keying on the numeric
# breaks. It is resolved per row against the polity active in that benchmark
# year, so a series whose span crosses a succession picks up both polities
# without this build needing to change.
human_n_reference <- .read_balance_csv("urban_n_reference.csv") |>
  dplyr::rename(human_n_gg = "urban_n_gg") |>
  dplyr::mutate(
    polity_code = .iso3_year_to_polity_code(.data$area_code, .data$year)
  ) |>
  dplyr::mutate(area_code = .iso3_to_area_code(.data$area_code)) |>
  dplyr::relocate("polity_code", .after = "area_code")
human_kgn_cap_reference <- .read_balance_csv("human_kgn_cap_reference.csv")
# The same rate per TOTAL inhabitant (calibration nitrogen over the
# calibration UN WPP total population), for build_human_n()'s default
# population_basis = "total"; also derived, also not recomputed here -- see
# the last section of the one-off regeneration script build_human_kgn_cap.R
# in this directory.
human_kgn_cap_total_reference <- .read_balance_csv(
  "human_kgn_cap_total_reference.csv"
)
# The deprecated former names of the first two tables, kept loading for one
# release with their former column names, so `whep::urban_n_reference` and
# `whep::urban_kgn_cap_reference` still return exactly what they did.
urban_n_reference <- dplyr::rename(human_n_reference, urban_n_gg = "human_n_gg")
urban_kgn_cap_reference <- dplyr::rename(
  human_kgn_cap_reference,
  urban_kgn_cap = "human_kgn_cap"
)

# Module C (Task C4) MANNER process-based ammonia-volatilisation coefficient
# datasets, complementing manner_params (see R/datasets_balances.R @source
# for provenance).
manner_rate_factor <- .read_balance_csv("manner_rate_factor.csv")
manner_rain_factor <- .read_balance_csv("manner_rain_factor.csv")
manner_incorporation_factor <- .read_balance_csv(
  "manner_incorporation_factor.csv"
)
manure_inorganic_n <- .read_balance_csv("manure_inorganic_n.csv")

# Module C (Task C4 follow-up) gross-assumption default for MANNER's
# technique/incorporation_delay_h drivers, used where real per-cell/per-era
# application-technique survey data does not exist (everywhere right now).
# See calculate_manner_nh3_default()'s @details in R/manner_model.R for the
# reasoning; this is a deliberate, permanent placeholder, not a temporary
# stopgap pending a specific dataset.
manner_default_technique_mix <- .read_balance_csv(
  "manner_default_technique_mix.csv"
)

# Module C (Task C5) nitrogen-loss coefficient datasets: IPCC 2006 Tier 1
# direct soil N2O emission factors (complementing n2o_efs_disaggregated's
# Cayuela/IPCC-2019 factors) and the soil organic matter content bins used
# by the Meisinger denitrification lookup.
n2o_efs_ipcc2006 <- .read_balance_csv("n2o_efs_ipcc2006.csv")
som_ranges <- .read_balance_csv("som_ranges.csv")

# Module B (Task B3 / T10b) soil-hydraulic property table by USDA texture
# class (Cosby et al. 1984 class averages) and the HWSD2 topsoil-texture-code
# to USDA-class-name crosswalk, feeding get_soc_climate_drivers()'s per-cell
# ICBM moisture drivers (t_field, t_wilt, porosity). See R/datasets_balances.R
# @source for provenance.
soil_hydraulic_by_texture <- .read_balance_csv("soil_hydraulic_by_texture.csv")
hwsd_texture_usda <- .read_balance_csv("hwsd_texture_usda.csv") |>
  dplyr::mutate(t_usda_tex = as.integer(t_usda_tex))

usethis::use_data(
  soc_turnover_params,
  amg_h_by_input_type,
  soil_cn_ratios,
  residue_humification,
  soc_soil_cover_curve,
  n2o_efs_disaggregated,
  fertiliser_n2o_modifiers,
  meisinger_denitrification,
  drainage_ranges,
  subsoil_no3_reduction,
  manner_params,
  n_attenuation_constants,
  ipcc_2019_soil_n_ef,
  fao56_root_depth,
  image_gnm_leaching_factors,
  image_gnm_runoff_factors,
  human_n_reference,
  human_kgn_cap_reference,
  human_kgn_cap_total_reference,
  urban_n_reference,
  urban_kgn_cap_reference,
  manner_rate_factor,
  manner_rain_factor,
  manner_incorporation_factor,
  manure_inorganic_n,
  manner_default_technique_mix,
  n2o_efs_ipcc2006,
  som_ranges,
  soil_hydraulic_by_texture,
  hwsd_texture_usda,
  overwrite = TRUE
)
