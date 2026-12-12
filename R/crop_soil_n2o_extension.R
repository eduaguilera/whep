#' Build the crop/soil N2O extension.
#'
#' @description
#' Estimate IPCC 2019 Tier 1 nitrous-oxide emissions from nitrogen applied to
#' managed soils, as a footprint extension keyed by `(year, area_code,
#' item_cbs_code)` in kilograms of carbon-dioxide equivalent (CO2e). This is the
#' soil-N2O analogue of [build_livestock_ghg_extension()] and feeds
#' [build_footprint()] / [compute_footprint()] the same way.
#'
#' Three nitrogen inputs to soil are included:
#' - **Synthetic fertiliser** (F_SN): FAOSTAT reports it only as a country total
#'   (tonnes N per `area_code` per year), so it is allocated to crops by the
#'   Coello 2025 rate-weighted, FAOSTAT-conserving crop share (default; the
#'   national total is preserved), or by harvested-area share when
#'   `synthetic_method = "area_share"`.
#' - **Applied manure** (F_ON): FAOSTAT "Manure applied to soils (N content)"
#'   country total, allocated to crops by harvested area (Coello is a
#'   synthetic-N rate basis only).
#' - **Crop residues** (F_CR): the dry matter of above-ground residues returned
#'   to soil (`value_dm` from [get_primary_residues()], net of the removed
#'   fraction) times the crop's residue nitrogen content (IPCC 2019 Table
#'   11.1a).
#'
#' Both country totals are read under raw FAOSTAT `Area Code` values and
#' harmonised to the whep polity `area_code` through [polity_area_crosswalk]
#' before they are split to crops, so reporting units that FABIO folds into one
#' bucket are summed rather than dropped (Sudan 276 + South Sudan 277 to 206,
#' Ethiopia PDR 62 to 238). The fold state is the one the rest of the pipeline
#' resolves through, so under the default
#' `options(whep.unfold_rest_of_world = "all")` the Rest-of-World members keep
#' their own code rather than being summed into bucket 999.
#' FAOSTAT rows that are not territories carry no polity and are
#' dropped: 5000 "World", the continent, region, EU-27, OECD and income-group
#' rollups, and the "China" aggregate 351, which overlaps 41/96/128/214. This
#' is a documented exception rather than a coverage gap, since a rollup has no
#' crop shares of its own and would double count its members.
#'
#' N2O is then estimated with IPCC 2019 Refinement (Vol 4, Ch 11) Tier 1
#' factors (climate-aggregated): direct `EF1 = 0.010`; indirect via
#' volatilisation `EF4 = 0.010` applied to the volatilised fraction
#' (`FracGASF = 0.11` for synthetic, `FracGASM = 0.21` for manure; crop residues
#' do not volatilise, Eq 11.9); indirect via leaching `FracLEACH = 0.24` times
#' `EF5 = 0.011`. N2O-N is converted to N2O by 44/28 and to CO2e with the chosen
#' GWP100.
#'
#' Manure deposited by grazing animals (F_PRP) is left out on purpose, not
#' pending: [build_livestock_ghg_extension()] already prices it, direct at
#' EF3PRP and indirect at FracGASM and FracLEACH-(H), and the two extensions
#' are summed in the GHG footprint, so adding it here would count it twice
#' (whep#1524). The livestock chain reports that part apart as
#' `manure_n2o_direct_pasture` and `manure_n2o_indirect_pasture` (see
#' [calculate_manure_emissions()]). Below-ground residue N is a further Tier 1
#' input not yet included.
#'
#' @param gwp 100-year global warming potential standard for N2O, `"ar6"`
#'   (default, 273), `"ar5"` (265) or `"ar4"` (298).
#' @param residue_removed_frac Fraction of above-ground crop residue removed
#'   from the field (for feed, fuel or construction) and therefore not returned
#'   to soil. Defaults to `0.45`, a global mid-range value; country-specific
#'   removal (`gleam_fracremove`) is a future refinement.
#' @param synthetic_method Synthetic-N crop allocation method, `"coello"` or
#'   `"area_share"`. When `NULL` (default), uses
#'   `data$synthetic_method %||% "coello"` for backwards compatibility.
#' @param data Optional named list of pre-loaded inputs to avoid remote reads:
#'   `primary_prod` ([get_primary_production()], for harvested area),
#'   `fertilizer` (the `faostat-fertilizer-nutrients` pin), `manure` (the
#'   `faostat-emissions-livestock` pin) and `primary_residues`
#'   ([get_primary_residues()]). Each falls back to its reader when absent.
#'   `synthetic_method` selects the synthetic-N crop split, `"coello"`
#'   (default; Coello 2025 rate-weighted, FAOSTAT-conserving) or
#'   `"area_share"`; `coello_rates` overrides the rate table (shaped like
#'   [coello_synthetic_n]), defaulting to `whep::coello_synthetic_n`.
#' @param example If `TRUE`, return a small fixture instead of reading remote
#'   data. Defaults to `FALSE`.
#'
#' @return A tibble with columns `year`, `area_code`, `item_cbs_code`,
#'   `impact_u` (soil N2O in kilograms CO2e) and `method_soil_n2o`, plus
#'   `method_synthetic`, `method_residue_n` (which residue-N source fed the
#'   row: `ipcc_2019_table_11_1a`, or `generic_default_0.008` for crops the
#'   table does not list) and the polity columns below.
#'
#' @inheritSection whep_polity_columns Polity columns
#'
#' @export
#'
#' @examples
#' build_crop_soil_n2o_extension(example = TRUE)
build_crop_soil_n2o_extension <- function(
  gwp = c("ar6", "ar5", "ar4"),
  residue_removed_frac = 0.45,
  synthetic_method = NULL,
  data = list(),
  example = FALSE
) {
  gwp <- match.arg(gwp)
  .check_removed_frac(residue_removed_frac)
  if (isTRUE(example)) {
    return(.example_soil_n2o_extension())
  }
  if (!is.null(synthetic_method)) {
    data$synthetic_method <- rlang::arg_match(
      synthetic_method,
      c("coello", "area_share")
    )
  }

  primary_prod <- if (is.null(data$primary_prod)) {
    get_primary_production()
  } else {
    data$primary_prod
  }
  fertilizer <- if (is.null(data$fertilizer)) {
    whep_read_file("faostat-fertilizer-nutrients")
  } else {
    data$fertilizer
  }
  manure <- if (is.null(data$manure)) {
    whep_read_file("faostat-emissions-livestock")
  } else {
    data$manure
  }
  primary_residues <- if (is.null(data$primary_residues)) {
    get_primary_residues()
  } else {
    data$primary_residues
  }

  is_polity <- is.data.frame(primary_prod) &&
    rlang::has_name(primary_prod, "polity_code") &&
    !rlang::has_name(primary_prod, "area_code")
  if (is_polity) {
    primary_prod <- .ensure_polity_key(primary_prod)
    primary_residues <- .ensure_polity_key(primary_residues)
    area_shares <- .crop_area_shares_polity(primary_prod)
    synth_shares <- .synth_shares_polity(
      primary_prod,
      data$synthetic_method %||% "coello",
      data$coello_rates
    )
    synthetic <- .synthetic_n_inputs(
      fertilizer,
      synth_shares,
      key_col = "polity_code"
    )
    manure_n <- .manure_n_inputs(
      manure,
      area_shares,
      key_col = "polity_code"
    )
    residue <- .residue_n_inputs(
      primary_residues,
      residue_removed_frac,
      key_col = "polity_code"
    )
    return(
      .soil_n2o_co2e(
        synthetic,
        manure_n,
        residue,
        gwp,
        key_col = "polity_code"
      ) |>
        .attach_polity_label_meta()
    )
  }

  area_shares <- .crop_area_shares(primary_prod)
  synth_shares <- .n_synthetic_crop_shares(
    primary_prod,
    data$synthetic_method %||% "coello",
    data$coello_rates
  )
  synthetic <- .synthetic_n_inputs(fertilizer, synth_shares)
  manure_n <- .manure_n_inputs(manure, area_shares)
  residue <- .residue_n_inputs(primary_residues, residue_removed_frac)
  .soil_n2o_co2e(synthetic, manure_n, residue, gwp) |>
    .add_reporting_polity_columns()
}

# Synthetic fertiliser N (tonnes N) per crop: country total split by area share.
.synthetic_n_inputs <- function(fertilizer, shares, key_col = "area_code") {
  country_n <- if (identical(key_col, "polity_code")) {
    .synthetic_n_polity(fertilizer)
  } else {
    .synthetic_n_country(fertilizer)
  }
  shares |>
    dplyr::inner_join(
      country_n,
      by = c("year", key_col)
    ) |>
    dplyr::mutate(n_t = .data$synthetic_n_t * .data$area_share) |>
    dplyr::select(
      "year",
      dplyr::all_of(key_col),
      "item_cbs_code",
      "n_t",
      "method_synthetic"
    )
}

# Applied-manure N (tonnes N) per crop: FAOSTAT country total split by area share.
.manure_n_inputs <- function(manure, shares, key_col = "area_code") {
  country_n <- if (identical(key_col, "polity_code")) {
    .manure_applied_n_polity(manure)
  } else {
    .manure_applied_n_country(manure)
  }
  shares |>
    dplyr::inner_join(
      country_n,
      by = c("year", key_col)
    ) |>
    dplyr::mutate(n_t = .data$manure_applied_n_t * .data$area_share) |>
    dplyr::select(
      "year",
      dplyr::all_of(key_col),
      "item_cbs_code",
      "n_t"
    )
}

.synthetic_n_polity <- function(fertilizer) {
  if (
    rlang::has_name(fertilizer, "polity_code") &&
      !rlang::has_name(fertilizer, "Area Code")
  ) {
    fertilizer <- .ensure_polity_key(fertilizer)
    val_col <- if (rlang::has_name(fertilizer, "synthetic_n_t")) {
      "synthetic_n_t"
    } else {
      "Value"
    }
    if (rlang::has_name(fertilizer, "Element")) {
      check_labels_supplied(
        fertilizer,
        "Element",
        "Agricultural Use",
        details = c(i = "Source: the {.val faostat-fertilizer-nutrients} pin.")
      )
      fertilizer <- dplyr::filter(
        fertilizer,
        .data$Element == "Agricultural Use"
      )
    }
    if (rlang::has_name(fertilizer, "Item")) {
      check_labels_supplied(
        fertilizer,
        "Item",
        "Nutrient nitrogen N (total)",
        details = c(i = "Source: the {.val faostat-fertilizer-nutrients} pin.")
      )
      fertilizer <- dplyr::filter(
        fertilizer,
        .data$Item == "Nutrient nitrogen N (total)"
      )
    }
    yr_col <- if (rlang::has_name(fertilizer, "year")) "year" else "Year"
    return(
      fertilizer |>
        dplyr::transmute(
          year = as.integer(.data[[yr_col]]),
          polity_code = as.character(.data$polity_code),
          synthetic_n_t = as.numeric(.data[[val_col]])
        ) |>
        dplyr::filter(!is.na(.data$synthetic_n_t), .data$synthetic_n_t >= 0) |>
        dplyr::summarise(
          synthetic_n_t = sum(.data$synthetic_n_t),
          .by = c("year", "polity_code")
        )
    )
  }
  check_labels_supplied(
    fertilizer,
    "Element",
    "Agricultural Use",
    details = c(i = "Source: the {.val faostat-fertilizer-nutrients} pin.")
  )
  check_labels_supplied(
    fertilizer,
    "Item",
    "Nutrient nitrogen N (total)",
    details = c(i = "Source: the {.val faostat-fertilizer-nutrients} pin.")
  )
  fertilizer |>
    dplyr::filter(
      .data$Element == "Agricultural Use",
      .data$Item == "Nutrient nitrogen N (total)"
    ) |>
    dplyr::transmute(
      year = as.integer(.data$Year),
      area_code = as.integer(.data[["Area Code"]]),
      synthetic_n_t = .data$Value
    ) |>
    dplyr::filter(!is.na(.data$synthetic_n_t), .data$synthetic_n_t >= 0) |>
    add_polity_code(code_column = "area_code", year_column = "year") |>
    dplyr::filter(!is.na(.data$polity_code)) |>
    dplyr::summarise(
      synthetic_n_t = sum(.data$synthetic_n_t),
      .by = c("year", "polity_code")
    )
}

.manure_applied_n_polity <- function(manure) {
  if (
    rlang::has_name(manure, "polity_code") &&
      !rlang::has_name(manure, "Area Code")
  ) {
    manure <- .ensure_polity_key(manure)
    yr_col <- if (rlang::has_name(manure, "year")) "year" else "Year"
    if (rlang::has_name(manure, "manure_applied_n_t")) {
      return(
        manure |>
          dplyr::transmute(
            year = as.integer(.data[[yr_col]]),
            polity_code = as.character(.data$polity_code),
            manure_applied_n_t = as.numeric(.data$manure_applied_n_t)
          ) |>
          dplyr::filter(
            !is.na(.data$manure_applied_n_t),
            .data$manure_applied_n_t >= 0
          ) |>
          dplyr::summarise(
            manure_applied_n_t = sum(.data$manure_applied_n_t),
            .by = c("year", "polity_code")
          )
      )
    }
    if (rlang::has_name(manure, "Element")) {
      check_labels_supplied(
        manure,
        "Element",
        "Manure applied to soils (N content)",
        details = c(i = "Source: the {.val faostat-emissions-livestock} pin.")
      )
      manure <- dplyr::filter(
        manure,
        .data$Element == "Manure applied to soils (N content)"
      )
    }
    if (rlang::has_name(manure, "Item")) {
      check_labels_supplied(
        manure,
        "Item",
        "All Animals",
        details = c(i = "Source: the {.val faostat-emissions-livestock} pin.")
      )
      manure <- dplyr::filter(manure, .data$Item == "All Animals")
    }
    return(
      manure |>
        dplyr::transmute(
          year = as.integer(.data[[yr_col]]),
          polity_code = as.character(.data$polity_code),
          manure_applied_n_t = as.numeric(.data$Value) / 1000
        ) |>
        dplyr::filter(
          !is.na(.data$manure_applied_n_t),
          .data$manure_applied_n_t >= 0
        ) |>
        dplyr::summarise(
          manure_applied_n_t = sum(.data$manure_applied_n_t),
          .by = c("year", "polity_code")
        )
    )
  }
  check_labels_supplied(
    manure,
    "Element",
    "Manure applied to soils (N content)",
    details = c(i = "Source: the {.val faostat-emissions-livestock} pin.")
  )
  check_labels_supplied(
    manure,
    "Item",
    "All Animals",
    details = c(i = "Source: the {.val faostat-emissions-livestock} pin.")
  )
  manure |>
    .faostat_tier1_only() |>
    dplyr::filter(
      .data$Item == "All Animals",
      .data$Element == "Manure applied to soils (N content)"
    ) |>
    dplyr::transmute(
      year = as.integer(.data$Year),
      area_code = as.integer(.data[["Area Code"]]),
      manure_applied_n_t = .data$Value / 1000
    ) |>
    dplyr::filter(
      !is.na(.data$manure_applied_n_t),
      .data$manure_applied_n_t >= 0
    ) |>
    add_polity_code(code_column = "area_code", year_column = "year") |>
    dplyr::filter(!is.na(.data$polity_code)) |>
    dplyr::summarise(
      manure_applied_n_t = sum(.data$manure_applied_n_t),
      .by = c("year", "polity_code")
    )
}

.crop_area_ha_polity <- function(primary_prod) {
  grass_items <- .grass_item_cbs()
  check_labels_supplied(
    primary_prod,
    "unit",
    "ha",
    details = c(
      i = "Crop area shares are read from the {.val ha} rows of
           {.fn get_primary_production}."
    )
  )
  primary_prod |>
    dplyr::filter(
      .data$unit == "ha",
      !is.na(.data$item_cbs_code),
      !.data$item_cbs_code %in% grass_items,
      .data$value > 0
    ) |>
    dplyr::summarise(
      area_ha = sum(.data$value, na.rm = TRUE),
      .by = c("year", "polity_code", "item_cbs_code")
    )
}

.crop_area_shares_polity <- function(primary_prod) {
  .crop_area_ha_polity(primary_prod) |>
    dplyr::mutate(
      area_share = .data$area_ha / sum(.data$area_ha),
      .by = c("year", "polity_code")
    ) |>
    dplyr::select("year", "polity_code", "item_cbs_code", "area_share")
}

.synth_shares_polity <- function(primary_prod, method, coello_rates = NULL) {
  if (identical(method, "area_share")) {
    return(
      .crop_area_shares_polity(primary_prod) |>
        dplyr::mutate(method_synthetic = "area_share")
    )
  }
  coello_rates <- coello_rates %||% whep::coello_synthetic_n
  if (!rlang::has_name(coello_rates, "polity_code")) {
    coello_rates <- .ensure_polity_key(coello_rates) |>
      dplyr::summarise(
        kg_n_ha = mean(.data$kg_n_ha, na.rm = TRUE),
        .by = c("year", "polity_code", "item_cbs_code")
      )
  }
  .crop_area_ha_polity(primary_prod) |>
    dplyr::left_join(
      coello_rates,
      by = c("year", "polity_code", "item_cbs_code")
    ) |>
    dplyr::mutate(
      rate_observed = is.finite(.data$kg_n_ha) & .data$kg_n_ha >= 0,
      covered = any(.data$rate_observed & .data$kg_n_ha > 0),
      mean_rate = mean(
        dplyr::if_else(.data$rate_observed, .data$kg_n_ha, NA_real_),
        na.rm = TRUE
      ),
      rate = dplyr::if_else(
        .data$rate_observed,
        .data$kg_n_ha,
        .data$mean_rate
      ),
      .by = c("year", "polity_code")
    ) |>
    dplyr::mutate(
      weight = dplyr::if_else(
        .data$covered,
        .data$rate * .data$area_ha,
        .data$area_ha
      ),
      area_share = .data$weight / sum(.data$weight),
      method_synthetic = dplyr::if_else(
        .data$covered,
        "coello",
        "area_share"
      ),
      .by = c("year", "polity_code")
    ) |>
    dplyr::select(
      "year",
      "polity_code",
      "item_cbs_code",
      "area_share",
      "method_synthetic"
    )
}

# Country-total manure N applied to soils (tonnes N) from the FAOSTAT emissions
# pin (reported in kg N as "Manure applied to soils (N content)").
#
# The Item and Element labels are the pin's vocabulary, not WHEP's contract, and
# this pin has already lost labels once: the frozen revision carries 10 Element
# labels where its predecessor carried 25. A label that has moved makes this
# filter match nothing, the stream is then dropped by a `bind_rows()` and a
# `sum(na.rm = TRUE)` in `.soil_n2o_co2e()`, and the extension ships short by
# its whole applied-manure term with nothing raised (whep#1016, whep#1034).
.manure_applied_n_country <- function(manure) {
  check_labels_supplied(
    manure,
    "Element",
    "Manure applied to soils (N content)",
    details = c(i = "Source: the {.val faostat-emissions-livestock} pin.")
  )
  check_labels_supplied(
    manure,
    "Item",
    "All Animals",
    details = c(i = "Source: the {.val faostat-emissions-livestock} pin.")
  )
  manure |>
    .faostat_tier1_only() |>
    dplyr::filter(
      .data$Item == "All Animals",
      .data$Element == "Manure applied to soils (N content)"
    ) |>
    dplyr::transmute(
      year = as.integer(.data$Year),
      area_code = as.integer(.data[["Area Code"]]),
      manure_applied_n_t = .data$Value / 1000
    ) |>
    dplyr::filter(
      !is.na(.data$manure_applied_n_t),
      .data$manure_applied_n_t >= 0
    ) |>
    .n_country_to_polity("manure_applied_n_t")
}

# Keep one FAOSTAT reporting system, then prove the key is unique.
#
# FAOSTAT publishes the livestock emissions domain under two sources, `FAO
# TIER 1` and `UNFCCC`, and reports the same country-year under both wherever a
# country submits an inventory. The pin registered before whep#1098 carried no
# `Source` column at all -- one row per (area, year), so nothing here had to
# choose -- and the bulk archive that restores the missing emission Elements
# brings the column, and the second row, back with it. Summing them is not a
# larger estimate, it is the same manure counted twice: measured on the 2026-09
# release it inflates global manure N by +6.2% (1990), +6.7% (2010) and +6.7%
# (2020), over 1,227 duplicated area-years.
#
# `FAO TIER 1` is the leg kept, matching what
# `inst/scripts/prepare_faostat_bulk.R` builds the pin from and what the
# livestock emission readers select. It is a no-op against the pre-#1098 pin:
# filtering the current bulk to it reproduces that pin's totals to -0.00% in
# all three years above, with a maximum relative difference of 8.6e-09.
#
# The uniqueness assertion is the part that does not depend on today's
# vocabulary: a third source, or a renamed one, would otherwise re-open the
# same double count silently.
.faostat_tier1_only <- function(manure) {
  if (rlang::has_name(manure, "Source")) {
    manure <- dplyr::filter(manure, .data$Source == "FAO TIER 1")
  }
  duplicated_keys <- manure |>
    dplyr::filter(
      .data$Item == "All Animals",
      .data$Element == "Manure applied to soils (N content)"
    ) |>
    dplyr::count(.data$Year, .data[["Area Code"]]) |>
    dplyr::filter(.data$n > 1L)
  if (nrow(duplicated_keys) > 0L) {
    cli::cli_abort(c(
      "FAOSTAT manure N is reported more than once for
       {nrow(duplicated_keys)} area-year{?s}.",
      x = "Summing them would count the same manure twice.",
      i = "Expected one row per {.field Area Code} and {.field Year} after
           keeping {.val FAO TIER 1}; check whether the pin gained a
           reporting source."
    ))
  }
  manure
}

# Country-total synthetic fertiliser N (tonnes N) from the FAOSTAT pin.
#
# Same shape, and this pin has already recased a label in a shipped revision:
# `Export Quantity` became `Export quantity` between two versions. Nothing in
# the synthetic-fertiliser chain would notice the equivalent happening here.
.synthetic_n_country <- function(fertilizer) {
  check_labels_supplied(
    fertilizer,
    "Element",
    "Agricultural Use",
    details = c(i = "Source: the {.val faostat-fertilizer-nutrients} pin.")
  )
  check_labels_supplied(
    fertilizer,
    "Item",
    "Nutrient nitrogen N (total)",
    details = c(i = "Source: the {.val faostat-fertilizer-nutrients} pin.")
  )
  fertilizer |>
    dplyr::filter(
      .data$Element == "Agricultural Use",
      .data$Item == "Nutrient nitrogen N (total)"
    ) |>
    dplyr::transmute(
      year = as.integer(.data$Year),
      area_code = as.integer(.data[["Area Code"]]),
      synthetic_n_t = .data$Value
    ) |>
    dplyr::filter(!is.na(.data$synthetic_n_t), .data$synthetic_n_t >= 0) |>
    .n_country_to_polity("synthetic_n_t")
}

# Re-key a raw-FAOSTAT country total onto the WHEP polity vocabulary, the
# `area_code` every other whep table speaks. The crop shares these totals are
# split by descend from get_primary_production(), which is aggregated to
# `polity_area_code` by .aggregate_to_polities(); joining a literal FAOSTAT
# `Area Code` against that either misses the join or lands on the wrong country.
# Reporting units that FABIO folds into one bucket are summed, exactly as
# .aggregate_to_polities() sums them: Sudan 276 + South Sudan 277 -> 206,
# Ethiopia PDR 62 -> 238, and the ~20 small territories that fold into "rest of
# world" -> 999. Measured on the 1961-2023 pins against a crop-share key set
# rebuilt the same way get_primary_production() builds it, this recovers 103
# country-years for each of the two totals, +0.234% of the joinable synthetic-N
# mass and +0.278% of the joinable applied-manure mass.
#
# `polity_area_code` is functionally determined by `area_code` (0 of the 550
# crosswalk rows disagree), so the bridge needs no year predicate; checked
# against the year-aware .add_polity_columns_dt() path over the real pins, the
# two agree to 0 on all 9883 synthetic and 11076 manure keys.
#
# Documented exception: the 40 aggregate/non-territory reporting codes in these
# two pins get no polity and are dropped -- 5000 "World", the 51xx-58xx
# continent, region, EU-27, OECD and income-group rollups, plus "China" 351,
# which overlaps 41/96/128/214. This costs no coverage. Those codes are absent
# from the crop shares too, so the inner join already discarded them, and there
# is no output resolution that could carry them: both of
# spatialize_country_n_to_crops()'s resolutions need a crop share. Keeping them
# would double count the members they roll up.
#
# Read through `.polity_crosswalk()`, the one place `.unfold_rest_of_world()` is
# applied (`R/polities.R`), so the bridge carries the fold state the crop shares
# it joins against carry. On the shipped `polity_area_crosswalk` the 61
# Rest-of-World members promoted by whep#628 -- Syria 212 among them -- still
# map to bucket 999, which no crop-share key uses, so their national N would be
# summed into a bucket the inner join then discards (whep#716).
.n_country_to_polity <- function(totals, value_col) {
  bridge <- .polity_crosswalk() |>
    as.data.frame() |>
    tibble::as_tibble() |>
    dplyr::filter(!is.na(.data$area_code), !is.na(.data$polity_code)) |>
    dplyr::distinct(
      area_code = as.integer(.data$area_code),
      polity_area_code = as.integer(.data$polity_area_code)
    )
  totals |>
    dplyr::inner_join(bridge, by = "area_code") |>
    dplyr::summarise(
      dplyr::across(dplyr::all_of(value_col), sum),
      .by = c(year, polity_area_code)
    ) |>
    dplyr::rename(area_code = "polity_area_code")
}

# Each crop's share of national harvested cropland area per year (grassland
# excluded), used to split the country fertiliser total across crops. A thin
# call-through to the promoted, shared implementation in
# R/n_balance_spatialize.R (Task C6), reused by build_crop_soil_n2o_extension()
# and by spatialize_country_n_to_crops().
.crop_area_shares <- function(primary_prod) {
  .n_crop_area_shares(primary_prod)
}

# Above-ground crop-residue N returned to soil (tonnes N) per crop: residue dry
# matter (net of the removed fraction) times residue N content.
#
# The dry matter is `value_dm`, not `value`. `get_primary_residues()` reports
# `value` in fresh matter, and N_AG is per kg of dry matter, so reading `value`
# here overstated residue N by the inverse of each crop's residue dry-matter
# content -- about 1.15x for cereal straw, 7.6x for tomato haulm (whep#1215).
.residue_n_inputs <- function(
  primary_residues,
  removed_frac,
  key_col = "area_code"
) {
  if (!rlang::has_name(primary_residues, "value_dm")) {
    cli::cli_abort(
      c(
        "The crop residues carry no {.field value_dm} column.",
        i = "Residue N is dry matter times N content; {.field value} is fresh
          matter. Pass the output of {.fn get_primary_residues}."
      ),
      class = "whep_residue_no_dry_matter"
    )
  }
  n_content <- .crop_residue_n_content()
  primary_residues |>
    dplyr::summarise(
      residue_dm_t = sum(.data$value_dm, na.rm = TRUE),
      .by = dplyr::all_of(c("year", key_col, "item_cbs_code_crop"))
    ) |>
    dplyr::rename(item_cbs_code = "item_cbs_code_crop") |>
    dplyr::left_join(n_content, by = "item_cbs_code") |>
    dplyr::mutate(
      # Crops with no IPCC Table 11.1a row take the generic 0.008. That is a
      # declared assumption, so the row says which source it used (whep#1034).
      n_t = .data$residue_dm_t *
        dplyr::coalesce(.data$n_ag, 0.008) *
        (1 - removed_frac),
      method_residue_n = dplyr::if_else(
        is.na(.data$n_ag),
        "generic_default_0.008",
        "ipcc_2019_table_11_1a"
      )
    ) |>
    dplyr::select(
      "year",
      dplyr::all_of(key_col),
      "item_cbs_code",
      "n_t",
      "method_residue_n"
    )
}

# Apply the IPCC 2019 Tier 1 soil-N2O factors to each N-input stream and sum to
# (year, area_code|polity_code, item_cbs_code). Synthetic fertiliser N
# volatilises and leaches; residue N only leaches (Eq 11.9), so the two get
# different factors.
.soil_n2o_co2e <- function(
  synthetic,
  manure,
  residue,
  gwp,
  key_col = "area_code"
) {
  ef <- .soil_n2o_factors()
  gwp_n2o <- .ghg_gwp_factors(gwp)[["n2o"]]
  to_co2e <- ef$n_to_n2o * 1000 * gwp_n2o
  # Synthetic fertiliser volatilises via FracGASF, organic manure via FracGASM;
  # crop residues do not volatilise (Eq 11.9). All three leach.
  factor_synthetic <- (ef$ef1 +
    ef$frac_gasf * ef$ef4 +
    ef$frac_leach * ef$ef5) *
    to_co2e
  factor_manure <- (ef$ef1 + ef$frac_gasm * ef$ef4 + ef$frac_leach * ef$ef5) *
    to_co2e
  factor_residue <- (ef$ef1 + ef$frac_leach * ef$ef5) * to_co2e

  dplyr::bind_rows(
    dplyr::mutate(
      synthetic,
      impact_u = .data$n_t * factor_synthetic,
      method_residue_n = NA_character_
    ),
    dplyr::mutate(
      manure,
      impact_u = .data$n_t * factor_manure,
      method_synthetic = NA_character_,
      method_residue_n = NA_character_
    ),
    dplyr::mutate(
      residue,
      impact_u = .data$n_t * factor_residue,
      method_synthetic = NA_character_
    )
  ) |>
    dplyr::summarise(
      impact_u = sum(.data$impact_u, na.rm = TRUE),
      method_synthetic = .collapse_method_labels(.data$method_synthetic),
      method_residue_n = .collapse_method_labels(.data$method_residue_n),
      .by = dplyr::all_of(c("year", key_col, "item_cbs_code"))
    ) |>
    dplyr::filter(.data$impact_u > 0) |>
    dplyr::mutate(method_soil_n2o = paste0("IPCC_2019_Tier1_", toupper(gwp))) |>
    dplyr::select(
      "year",
      dplyr::all_of(key_col),
      "item_cbs_code",
      "impact_u",
      "method_soil_n2o",
      "method_synthetic",
      "method_residue_n"
    )
}

# Distinct non-missing labels joined by "|", or NA when a group has none.
.collapse_method_labels <- function(labels) {
  methods <- sort(unique(labels[!is.na(labels)]))
  if (length(methods) == 0L) {
    return(NA_character_)
  }
  paste(methods, collapse = "|")
}

# IPCC 2019 Refinement (Vol 4, Ch 11) Tier 1 managed-soil N2O factors,
# climate-aggregated. Verified against Tables 11.1 and 11.3.
.soil_n2o_factors <- function() {
  list(
    ef1 = 0.010,
    frac_gasf = 0.11,
    frac_gasm = 0.21,
    frac_leach = 0.24,
    ef4 = 0.010,
    ef5 = 0.011,
    n_to_n2o = 44 / 28
  )
}

# Above-ground residue N content (kg N per kg dry matter) by crop item, from
# IPCC 2019 Table 11.1a. Crops not listed fall back to the generic 0.008.
.crop_residue_n_content <- function() {
  tibble::tribble(
    ~item_cbs_code, ~n_ag,
    2511L, 0.006, # wheat
    2513L, 0.007, # barley
    2514L, 0.006, # maize
    2515L, 0.005, # rye
    2516L, 0.007, # oats
    2517L, 0.007, # millet
    2518L, 0.007, # sorghum
    2520L, 0.006, # other cereals
    2807L, 0.007, # rice
    2546L, 0.008, # beans
    2547L, 0.008, # peas
    2549L, 0.008, # other pulses
    2555L, 0.008, # soyabeans
    2552L, 0.016, # groundnuts
    2531L, 0.019, # potatoes
    2532L, 0.019, # cassava
    2533L, 0.019 # sweet potatoes
  )
}

.check_removed_frac <- function(removed_frac) {
  if (
    !is.numeric(removed_frac) ||
      length(removed_frac) != 1L ||
      is.na(removed_frac) ||
      removed_frac < 0 ||
      removed_frac >= 1
  ) {
    cli::cli_abort("{.arg residue_removed_frac} must be in [0, 1).")
  }
}
