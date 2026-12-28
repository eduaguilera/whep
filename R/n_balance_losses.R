# Nitrogen loss cascade: ammonia volatilisation, direct soil N2O, nitrate
# leaching + denitrification, and indirect N2O (Module C, Task C5), ported
# from an earlier regional historical reconstruction.
#
# These four functions are PURE, TESTABLE row-wise transforms: they take a
# tibble x (one row per N-input record) plus explicit driver columns already
# present on x (or, for calculate_n_leaching(), a separate drainage_mm
# argument) and append new columns. None of them read any gridded raster
# themselves; wiring real gridded drivers into x is a later task's job.

#' Estimate ammonia-N volatilisation from applied nitrogen.
#'
#' @description
#' Three independent methods for the fraction of applied nitrogen
#' volatilised as ammonia. `"ipcc"` (IPCC 2019 Tier 1) needs only `fert_type`
#' and applies a single global fraction. `"manner"` (the default) dispatches
#' each row through the process-based [calculate_manner_nh3()] MANNER model
#' (Task C4), which requires far more
#' driver detail (see Details); this asymmetry in input requirements is
#' intentional, not an oversight. `"manner_default"` dispatches each row
#' through [calculate_manner_nh3_default()] instead, the same process-based
#' organic-manure model but with `technique`/`incorporation_delay_h` filled
#' in from a documented gross-assumption blend rather than required as
#' driver columns.
#'
#' @details
#' `method = "manner"` requires `x` to already carry a `manner_fertiliser`
#' column holding the exact [calculate_manner_nh3()] `fertiliser` key
#' (`"Urea"`, `"AN"`, `"CAN"`, `"AS"`, `"cattle_slurry"`, `"pig_slurry"`,
#' `"FYM"`, `"poultry_manure"` or `"urban"`) plus every driver column that
#' key's path needs: `soil_ph`, `rate_kg_ha`, `rainfall_mm`, `irrigated`,
#' `temp_c`, `temp_c_annual_mean` for the synthetic path; `rainfall_mm`,
#' `irrigated`, `windspeed_ms`, `technique`, `system`, `temp_c`,
#' `incorporation_delay_h`, `species` (unless `manner_fertiliser ==
#' "urban"`) for the organic path. This function does not infer
#' `manner_fertiliser` from `fert_type` (e.g. which synthetic sub-type
#' `"Synthetic"` maps to is not determined by `fert_type` alone) and does
#' not silently fall back to `"ipcc"` or invent driver values: a missing
#' required column aborts naming exactly which column is absent. Each row is
#' dispatched to [calculate_manner_nh3()] individually (MANNER's dispatch is
#' inherently per-row categorical, not vectorizable across the coefficient
#' joins); this row-iteration is isolated to a small private helper.
#'
#' `method = "manner_default"` requires the same `manner_fertiliser` column
#' (restricted to the organic-manure keys, since the gross default only
#' covers that path) plus `rainfall_mm`, `irrigated`, `windspeed_ms`,
#' `system`, `temp_c` and `species` (unless `manner_fertiliser == "urban"`).
#' It does NOT require `technique` or `incorporation_delay_h`: those are
#' filled in from [manner_default_technique_mix] (see
#' [calculate_manner_nh3_default()]'s Details for the gross-assumption
#' reasoning), never invented per-row.
#'
#' Where the MANNER drivers come from: nothing in the package produces the
#' non-wind MANNER drivers on any build path, so a caller supplies them. The
#' one driver with an in-package reader is `windspeed_ms`, which
#' [read_lpjml_wind()] returns as monthly 0.5-degree GSWP3-W5E5 wind speed
#' (m/s, the forcing LPJmL is driven with, from `WHEP_WIND_DIR` or the
#' registered `lpjml-wind-isimip-1901-2019` pin). Legacy calls default to
#' `wind_source = "none"` (Policy 18) and keep requiring `windspeed_ms` on `x`.
#' Passing `wind_source = "lpjml"` opts into joining LPJmL windspeed onto
#' gridded organic rows via [attach_nh3_windspeed()], recording provenance in
#' `method_windspeed` and `wind_fill_km`; synthetic rows do not read windspeed
#' and are stamped `"not_used_synthetic"`. [build_nitrogen_balance()] refuses a
#' MANNER `nh3` method before assembling anything unless
#' `data$n_balance_drivers` carries the required columns (omitting
#' `windspeed_ms` only when `methods$nh3_wind_source = "lpjml"` at grid
#' resolution). `"ipcc"` needs none of them.
#'
#' @param x A tibble with `n_input_t` (numeric, tonnes N) and `fert_type`.
#'   `method = "manner"` additionally requires `manner_fertiliser` and the
#'   driver columns listed in Details. `method = "manner_default"`
#'   additionally requires `manner_fertiliser` and the driver columns listed
#'   in Details, but NOT `technique`/`incorporation_delay_h`. When
#'   `wind_source = "lpjml"`, organic rows must carry `lon`, `lat` and `year`
#'   (plus `month` for monthly matching) instead of pre-populated
#'   `windspeed_ms`.
#' @param method `"manner"` (default, process-based, per-row), `"ipcc"`
#'   (Tier 1, global fraction) or `"manner_default"` (process-based organic
#'   path with a gross-assumption technique/incorporation-delay blend, no
#'   `technique`/`incorporation_delay_h` columns required).
#' @param wind_source How organic MANNER rows obtain `windspeed_ms`: `"none"`
#'   (default, legacy behaviour requiring `windspeed_ms` already on `x`) or
#'   `"lpjml"` (opt-in join from [read_lpjml_wind()] via
#'   [attach_nh3_windspeed()]). Ignored when `method = "ipcc"`.
#' @param wind Optional pre-loaded monthly windspeed tibble matching
#'   [read_lpjml_wind()], forwarded to [attach_nh3_windspeed()] when
#'   `wind_source = "lpjml"`. Defaults to `NULL`.
#' @param wind_options Optional named list forwarded as `options` to
#'   [attach_nh3_windspeed()] when `wind_source = "lpjml"`.
#' @param example If `TRUE`, return a small fixture instead of computing
#'   from `x`. Defaults to `FALSE`.
#' @return `x` with `nh3_n_t` and `method_nh3` appended (plus `windspeed_ms`,
#'   `method_windspeed` and `wind_fill_km` when `wind_source = "lpjml"` and
#'   `method` is a MANNER method).
#' @export
#' @examples
#' calculate_nh3(example = TRUE)
calculate_nh3 <- function(
  x,
  method = "manner",
  wind_source = c("none", "lpjml"),
  wind = NULL,
  wind_options = list(),
  example = FALSE
) {
  method <- rlang::arg_match(method, c("manner", "ipcc", "manner_default"))
  wind_source <- rlang::arg_match(wind_source)
  if (isTRUE(example)) {
    return(.example_nh3())
  }
  if (method == "ipcc") {
    return(whep_carry_access(.nh3_ipcc(x), x))
  }
  if (wind_source == "lpjml") {
    x <- .nh3w_attach_for_nh3(x, method, wind = wind, options = wind_options)
  }
  out <- if (method == "manner_default") {
    .nh3_manner_default(x)
  } else {
    .nh3_manner(x)
  }
  whep_carry_access(out, x, wind)
}

#' Estimate direct soil N2O emissions from applied nitrogen.
#'
#' @description
#' Four emission-factor regimes for direct nitrous oxide from nitrogen
#' applied to soil, `n2o_direct_n_t = n_input_t * ef`.
#'
#' `"ipcc2019"` (the default) is the IPCC 2019 Tier 1 wet/dry
#' disaggregation, keyed on each row's `moisture_regime` (`"wet"` or
#' `"dry"`), with every factor read from [ipcc_2019_soil_n_ef]:
#' * `EF1` (IPCC 2019 Refinement Vol 4 Ch 11 Table 11.1 (Updated) p. 11.13):
#'   0.016 for synthetic fertiliser and 0.006 for every other N input in wet
#'   climates, 0.005 for all N inputs in dry climates. Stamped
#'   `"ipcc2019_wet_dry"`.
#' * `EF1FR` (same table): 0.004, the aggregated flooded-rice factor. Under the
#'   default `rice_ef_regime = "all_flooded"`, every non-excreta rice row takes
#'   `EF1FR` in both moisture and both water regimes, stamped
#'   `"ipcc2019_ef1fr"`. No drainage layer exists for its continuous-flooding
#'   (0.003) versus drained (0.005) split, and no WHEP layer separates flooded
#'   rainfed lowland rice from non-flooded upland rice (nor does LPJmL's
#'   rainfed rice stand, which applies paddy water to every rainfed rice cell).
#'   Footnote 7 of Table 11.1 (Updated), p. 11.13 states: "The EF1 should be
#'   used for upland rice." Opting into `rice_ef_regime = "irrigated_flooded"`
#'   keeps `EF1FR` on irrigated rice (`water_regime == "irrigated"`, stamped
#'   `"ipcc2019_ef1fr"`) and prices rainfed rice (`water_regime == "rainfed"`)
#'   with `EF1` (0.016 wet synthetic, 0.006 wet other N, 0.005 dry), stamped
#'   `"ipcc2019_ef1_rainfed_rice"`. Because rainfed lowland rice is flooded
#'   too, `"irrigated_flooded"` is an upper-bound sensitivity for the upland
#'   rice rule rather than an exact upland split (whep#1534). Rice rows are
#'   those whose `item_cbs_code` is the CBS item of a production item classed
#'   `Crop_irrig == "Rice"` in [items_prod_full] (2807, rice and products).
#' * `EF3PRP` (same table) on excreta deposited by grazing animals, as the
#'   N-weighted blend `excreta_cpp_share * EF3PRP,CPP + (1 -
#'   excreta_cpp_share) * EF3PRP,SO`, with `EF3PRP,CPP` 0.006 wet and 0.002
#'   dry for cattle, poultry and pigs and `EF3PRP,SO` 0.003 for sheep and
#'   other animals. Excreta keep this factor on a rice row too: Equation 11.1
#'   prices urine and dung deposited by grazing animals apart from the N
#'   applied to the crop. A row labelled by species reads its share from the
#'   label: 1 on `"Excreta_cattle_monog"`, 0 on `"Excreta_other"`. Stamped
#'   `"ipcc2019_ef3prp_blend"`.
#' * Excreta labelled so only as the fallback of a manure-type split
#'   (`method_excreta_species == "fallback_label_no_species"`) is collected
#'   manure applied to the land, not grazing deposition: it takes the factor
#'   of applied manure on its row (`EF1` for other N inputs, `EF1FR` on a
#'   rice item), whatever its missing species mix. Stamped
#'   `"ipcc2019_fallback_applied_manure"`.
#'
#' `"ipcc2019_atl_med"` is the earlier IPCC 2019 Tier 1 option keyed on the
#' Atlantic/Mediterranean `climate` instead: the [n2o_efs_disaggregated]
#' table's two climate-level rows (`irrig_type == "Tier_1"` for ATL,
#' `irrig_type == "Med_average"` for MED, 0.010 and 0.005), whatever the
#' input. `"aguilera"` is a finer Mediterranean-calibrated disaggregation
#' (Cayuela et al. 2017), selectable where its `irrig_type`/`fert_type`
#' granularity is available and its regional emission factors apply:
#' `ef * mf`, `ef` from [n2o_efs_disaggregated] on `(irrig_type, climate)`,
#' `mf` from [fertiliser_n2o_modifiers] on `(fert_type, climate)`. Under the
#' default `aguilera_excreta = "species_blend"`, an `"Excreta"` row, whose
#' species are carried as a share rather than in its label, takes
#' `excreta_cpp_share * mf(Excreta_cattle_monog) + (1 - excreta_cpp_share) *
#' mf(Excreta_other)` (ATL: 0.60 / 0.30; MED: 0.20 / 0.30), stamped
#' `"aguilera_excreta_blend"`. Opting into
#' `aguilera_excreta = "excreta_other"` restores the pre-whep#1526 mapping
#' where every pooled grazing `"Excreta"` row takes `mf(Excreta_other)` (0.30
#' on both ATL and MED) regardless of `excreta_cpp_share`, stamped
#' `"aguilera_excreta_other"`. A fallback-labelled `"Excreta"` row, which is
#' collected manure applied to the land and not grazing deposition, takes
#' `mf(Solid)` (0.38 on MED, 0.60 on ATL), stamped
#' `"aguilera_fallback_applied_manure"`, under either `aguilera_excreta`
#' mode; rows already labelled by species (`"Excreta_cattle_monog"`,
#' `"Excreta_other"`) keep their own modifier.
#' `"ipcc2006"` uses the [n2o_efs_ipcc2006]
#' table (IPCC 2006 Tier 1 defaults, flat 0.010 except flooded rice 0.003),
#' keyed like `"aguilera"` on `(irrig_type, climate)` with no `mf`. Under
#' `rice_ef_regime = "irrigated_flooded"`, rainfed `"Flooded"` rows take
#' `EF1` (0.010) instead of `EF1FR` (0.003) and are stamped
#' `"ipcc2006_ef1_rainfed_rice"`.
#'
#' @details
#' `method = "ipcc2019"` aborts when `moisture_regime` is absent
#' (`whep_missing_moisture_regime`), missing on any row
#' (`whep_moisture_regime_na`, naming the count) or neither `"wet"` nor
#' `"dry"` (`whep_moisture_regime_value`): which class a row belongs to is
#' decided where the drivers are built, not here. Under
#' `rice_ef_regime = "irrigated_flooded"`, non-excreta rice rows (under
#' `"ipcc2019"`) or `"Flooded"` rows (under `"ipcc2006"`) require
#' `water_regime` (`"rainfed"` or `"irrigated"`): an absent column aborts
#' (`whep_missing_water_regime`, also `whep_absent_input`), as does a missing
#' or unknown value on any such row (`whep_water_regime_value`).
#' `rice_ef_regime` does not apply to `"ipcc2019_atl_med"` or `"aguilera"`.
#' `aguilera_excreta` applies only to `"aguilera"` (not `"ipcc2019"`,
#' `"ipcc2019_atl_med"` or `"ipcc2006"`). Moving pooled grazing excreta from
#' `"excreta_other"` (pre-whep#1526) to `"species_blend"` changed 2010 global
#' direct N2O-N under `"aguilera"` (manure and excreta on, SOM mineralisation
#' off) by +30.7 kt N2O-N (+2.3%, from 1,343.6 kt to 1,374.3 kt): +35.7 kt on
#' wet (ATL) rows (modifier 0.30 toward 0.60) and -5.0 kt on dry (MED) rows
#' (modifier 0.30 toward 0.20), all on grassland excreta (whep#1533). Under
#' `aguilera_excreta = "excreta_other"`, `excreta_cpp_share` is not required
#' on `"Excreta"` rows.
#' An excreta row carrying N
#' without an `excreta_cpp_share` aborts (`whep_excreta_share_missing`), as
#' does a share outside 0 to 1 (`whep_excreta_share_invalid`) and a share on
#' a species-labelled row that contradicts its label
#' (`whep_excreta_share_label_conflict`); a row with no excreta N emits
#' nothing whatever its mix. A `fert_type` with no direct
#' factor in Equation 11.1 (`"BNF"`, `"Deposition"`) aborts
#' (`whep_soil_n2o_fert_type`).
#'
#' **IPCC Ch. 11 / Ch. 10 boundary for grazing excreta.** `"Excreta"` rows
#' price urine and dung deposited by grazing animals under IPCC Vol. 4 Ch. 11
#' Managed Soils (`3C4`, UNFCCC CRF `3.D.1.c`, `EF3PRP`).
#' [calculate_livestock_emissions()] and [calculate_manure_emissions()] also
#' include this grazing N2O by default (exposed separately as
#' `manure_n2o_direct_pasture` and `manure_n2o_indirect_pasture`). Never sum
#' soil-balance excreta N2O with livestock manure N2O without passing
#' `options = list(pasture_n2o = "exclude")` to the livestock chain (or
#' subtracting its pasture columns; whep#1524).
#'
#' @param x A tibble with `n_input_t`. `method = "ipcc2019"` requires
#'   `fert_type` (`"Synthetic"`, `"Solid"`, `"Liquid"`, `"Human"`,
#'   `"Recycling"`, `"SOM"` or an excreta label: `"Excreta"`,
#'   `"Excreta_cattle_monog"`, `"Excreta_other"`), `item_cbs_code` and
#'   `moisture_regime`, plus `excreta_cpp_share` on `"Excreta"` rows and
#'   `water_regime` (`"rainfed"` or `"irrigated"`) on rice rows when
#'   `rice_ef_regime = "irrigated_flooded"`.
#'   `"ipcc2019_atl_med"` requires `climate`. `"aguilera"` and `"ipcc2006"`
#'   require `climate` and `irrig_type`, aguilera requires `fert_type` (and
#'   `excreta_cpp_share` on `"Excreta"` rows), and `"ipcc2006"` requires
#'   `water_regime` on `"Flooded"` rows when
#'   `rice_ef_regime = "irrigated_flooded"`.
#' @param method `"ipcc2019"` (default, IPCC 2019 Tier 1 wet/dry),
#'   `"ipcc2019_atl_med"` (IPCC 2019 Tier 1 on ATL/MED), `"aguilera"`
#'   (Mediterranean-calibrated) or `"ipcc2006"` (IPCC 2006 Tier 1).
#' @param rice_ef_regime Which rice rows take the flooded-rice factor `EF1FR`
#'   under `"ipcc2019"` and `"ipcc2006"`: `"all_flooded"` (default, every
#'   non-excreta rice row) or `"irrigated_flooded"` (irrigated rice keeps
#'   `EF1FR` while rainfed rice takes `EF1`, an upper-bound sensitivity for
#'   IPCC 2019 Table 11.1 footnote 7; requires `water_regime` on rice rows).
#' @param aguilera_excreta How pooled grazing `"Excreta"` rows are priced
#'   under `method = "aguilera"`: `"species_blend"` (default, blends
#'   `Excreta_cattle_monog` and `Excreta_other` modifiers by
#'   `excreta_cpp_share`) or `"excreta_other"` (pre-whep#1526 behaviour,
#'   applying `Excreta_other` modifiers regardless of `excreta_cpp_share`).
#' @param example If `TRUE`, return a small fixture instead of computing
#'   from `x`. Defaults to `FALSE`.
#' @return `x` with `n2o_direct_n_t` and `method_soil_n2o` appended.
#'   `method_soil_n2o` names the factor each row took: the method name, or
#'   for `"ipcc2019"` one of `"ipcc2019_wet_dry"`, `"ipcc2019_ef1fr"`,
#'   `"ipcc2019_ef1_rainfed_rice"`, `"ipcc2019_ef3prp_blend"`,
#'   `"ipcc2019_fallback_applied_manure"`, for `"ipcc2006"` `"ipcc2006"` or
#'   `"ipcc2006_ef1_rainfed_rice"`, and for `"aguilera"`
#'   `"aguilera_excreta_blend"` on species-blended excreta rows,
#'   `"aguilera_excreta_other"` on `"excreta_other"` pooled excreta rows and
#'   `"aguilera_fallback_applied_manure"` on fallback-labelled ones.
#' @source IPCC (2019) 2019 Refinement to the 2006 IPCC Guidelines for
#'   National Greenhouse Gas Inventories, Vol 4, Ch 11, Table 11.1
#'   (Updated), p. 11.13 (including footnote 7: "The EF1 should be used for
#'   upland rice.").
#' @export
#' @examples
#' calculate_soil_n2o(example = TRUE)
calculate_soil_n2o <- function(
  x,
  method = c("ipcc2019", "ipcc2019_atl_med", "aguilera", "ipcc2006"),
  rice_ef_regime = c("all_flooded", "irrigated_flooded"),
  aguilera_excreta = c("species_blend", "excreta_other"),
  example = FALSE
) {
  method <- rlang::arg_match(method)
  rice_ef_regime <- rlang::arg_match(rice_ef_regime)
  aguilera_excreta <- rlang::arg_match(aguilera_excreta)
  if (isTRUE(example)) {
    return(.example_soil_n2o())
  }
  out <- switch(
    method,
    ipcc2019 = .soil_n2o_ipcc2019(x, rice_ef_regime),
    ipcc2019_atl_med = .soil_n2o_ipcc2019_atl_med(x),
    aguilera = .soil_n2o_aguilera(x, aguilera_excreta),
    ipcc2006 = .soil_n2o_ipcc2006(x, rice_ef_regime)
  )
  whep_carry_access(out, x)
}

#' Estimate nitrate leaching, topsoil denitrification and indirect N2O.
#'
#' @description
#' Four methods for partitioning a nitrogen surplus into leached nitrate,
#' denitrified nitrogen and nitrate retained in the soil profile.
#'
#' `"meisinger_drainage"` (the default) is a transport-limited Meisinger
#' cascade. Each year the surplus `S` and the nitrate the profile retained the
#' year before, `C_in` (`retained_carried_in_n_t`), pass through it together:
#' the nitrate available for transport is
#' `A = (S + C_in) (1 - d) (1 - a_cn)`, with `d` the topsoil denitrification
#' share looked up from [meisinger_denitrification] by drainage class, soil
#' organic matter class, fertiliser class and climate, and `a_cn` the
#' carbon-to-nitrogen leaching attenuation. A transport factor `f` of the
#' annual drainage `D` sets how much of `A` leaves the root zone, and the
#' subsoil reduction `red` ([subsoil_no3_reduction]) acts on what leaves:
#' `no3_n_t = A f (1 - red)`, `retained_profile_n_t = A (1 - f)`, and
#' `denitrification_n_t = S + C_in - no3_n_t - retained_profile_n_t` (all the
#' gaseous and subsoil sinks). The retained nitrate is next year's `C_in` on
#' the same row key, so every row closes
#' `n_surplus_t + retained_carried_in_n_t = no3_n_t + denitrification_n_t +
#' retained_profile_n_t`.
#'
#' `"ipcc_fracleach"` is the IPCC 2019 Tier 1 leached fraction, keyed on
#' `moisture_regime` and `water_regime`, with every factor read from
#' [ipcc_2019_soil_n_ef]: `FracLEACH-(H)` is 0.24 on wet rows and on dry
#' irrigated rows and 0 on dry rainfed rows (IPCC 2019 Refinement Vol 4 Ch 11
#' Section 11.2.2.2 p. 11.25: 0.24 "for wet climates or in dry climate
#' regions where irrigation (other than drip irrigation) is used"), and `EF5`
#' is 0.011 (Table 11.3 (Updated) p. 11.26). All irrigation is treated as
#' non-drip, since no layer says which is drip: an upper-bound assumption for
#' dry irrigated land. On wet and dry irrigated rows the rest of the surplus
#' is booked as `denitrification_n_t`. On dry rainfed rows, where FracLEACH is
#' 0, it is booked as `retained_profile_n_t`, nitrogen left in the soil
#' profile, and `denitrification_n_t` is 0: FracLEACH says that surplus does
#' not leach, not that it denitrifies, and no method here estimates its fate.
#' That retained term is a flux of the year, not carried into the next one.
#' Each row is stamped `"ipcc_fracleach_wet"`,
#' `"ipcc_fracleach_dry_irrigated"` or
#' `"ipcc_fracleach_dry_rainfed_retained"`. Eq. 11.10 and Table 11.3 define
#' `FracLEACH-(H)` per kg of N added (`F_SN + F_ON + F_PRP + F_CR + F_SOM`),
#' so it multiplies `n_input_for_n2o_t`, the same input set that prices
#' direct N2O in [build_nitrogen_balance()], not the surplus.
#' `"fracleach_surplus"` applies the same fractions to `n_surplus_t`
#' instead, the form before whep#1535: a surplus-based deviation from the
#' IPCC definition, kept selectable for comparison, stamped
#' `"fracleach_surplus_wet"` and so on. Under both,
#' `no3_n_t + denitrification_n_t + retained_profile_n_t` equals
#' `n_surplus_t`.
#'
#' `"image_gnm"` is the root-zone leaching and denitrification of IMAGE-GNM
#' (Beusen et al. 2015, Geosci. Model Dev. 8:4045-4067,
#' doi:10.5194/gmd-8-4045-2015, eqs. 8-14, pp. 4051-4052, and Table 2,
#' p. 4053). Surface runoff first carries off `surface_runoff_n_t`, a share of
#' the year's nitrogen input (eq. 9). The budget left leaches in the share
#' `f_leach`, `no3_n_t = f_leach (n_surplus_t - surface_runoff_n_t)`
#' (eq. 10), and the rest of it denitrifies (`f_den = 1 - f_leach`), with
#' `f_leach = [1 - min(f_climate + f_text + f_drain + f_soc, 1)] f_landuse`
#' (eq. 11). The water that sets the root-zone residence time is the part of
#' the total runoff `runoff_mm` that surface runoff does not carry off
#' (eq. 5); `drainage_mm` is not read. On grassland and natural land with a
#' total runoff below 3 mm/yr no water moves the surplus, which is held as
#' inactive N in `retained_profile_n_t`. Eroded soil carries `erosion_n_t`
#' from the soil's own organic nitrogen (eq. 8), which no budget pays for.
#' See the IMAGE-GNM section under Details. IMAGE-GNM carries no nitrate from
#' year to year, so every row with water closes `max(n_surplus_t,
#' surface_runoff_n_t) = surface_runoff_n_t + no3_n_t + denitrification_n_t`,
#' and every row without it `retained_profile_n_t = max(n_surplus_t, 0)`.
#'
#' @details
#' ## Transport factor
#'
#' `transport` selects `f(D)`, with `D` the annual drainage (mm), `h` the
#' root-zone depth `root_depth_cm`, `phi` the porosity `soil_porosity` and
#' `theta_fc` the volumetric field capacity `soil_field_capacity`:
#'
#' - `"swat_mixing"` (default): the SWAT well-mixed layer,
#'   `f = 1 - exp(-D / ((1 - theta_e) phi h))` with `h` in mm and the anion
#'   exclusion fraction `theta_e = 0.5` (Neitsch et al. 2011, SWAT 2009
#'   Theoretical Documentation, TR-406, eqs. 4:2.1.2 to 4:2.1.8, pp. 269-270;
#'   `theta_e` default from the SWAT Input/Output File Documentation,
#'   Version 2012, ch. 22, p. 304). The source equation is daily; applied to
#'   nitrate present before the year drains, with no other exit, the daily
#'   shares compound exactly to this form on the year's drainage, so the
#'   annual form assumes the surplus is in the root zone before the
#'   drainage season and that lateral flow is negligible.
#' - `"swat_uniform"`: the same daily equation for a surplus that arrives in
#'   proportion to the drainage through the year, integrated exactly:
#'   `f_new = 1 - (1 - exp(-D / M)) / (D / M)`, `M = (1 - theta_e) phi h`,
#'   for the surplus, and the `"swat_mixing"` `f` for the carried pool,
#'   which is in the profile before the year drains. It bounds the input
#'   timing from the other side: on 2010 LPJmL monthly seepage, an explicit
#'   monthly iteration with equal monthly inputs gives a surplus-weighted
#'   mean within 2 percentage points of it (root zones of 30 to 150 cm).
#' - `"burns"`: Burns' displacement for a solute incorporated uniformly
#'   through the root zone, `f = (P / (P + theta_fc))^(h / 2)`, with `P` the
#'   drainage and `h` the depth, both in cm (Burns 1976, J. Agric. Sci.
#'   86:305-313, doi:10.1017/S0021859600054769).
#' - `"unlimited"`: no transport limit, `f = 1` wherever the row drains: the
#'   Meisinger cascade as it stood before transport was added, kept to
#'   measure what the transport limit changes. Nothing is retained on a
#'   drained row.
#'
#' Every constant is read from [n_attenuation_constants]. The columns a
#' transport reads must be present and non-missing on every row:
#' `"swat_mixing"` and `"swat_uniform"` read `root_depth_cm` and
#' `soil_porosity`, `"burns"` `root_depth_cm` and `soil_field_capacity`, and
#' `"unlimited"` neither.
#'
#' ## Zero drainage and deep vadose storage
#'
#' Where `D <= 0` nothing is transported (`f = 0`). The year's own available
#' nitrate `S (1 - d) (1 - a_cn)` is retained, and the carried pool `C_in`
#' is held as deep vadose storage: it is neither denitrified nor leached that
#' year and re-enters the cascade in the next year that drains (Walvoord et
#' al. 2003, Science, doi:10.1126/science.1086435; Ascott et al. 2017, Nat.
#' Commun., doi:10.1038/s41467-017-01321-w). Such rows carry the field
#' `vadose_storage`.
#'
#' ## Drainage classes
#'
#' Drainage and soil organic matter bins are matched with the source's
#' strictly-open `s_min < s < s_max` filter: a value exactly on a shared bin
#' edge, or below the lowest bin, matches no bin and aborts via the
#' unmatched-row check rather than being pulled into an adjacent bin. The
#' top drainage bin is open: drainage of 3,000 mm and above takes the
#' `Very_high` share. Meisinger's `None` class (drainage below 0.1 mm/yr) is
#' set by `none_class`: `"retention"` (default) takes the `Very_low` row's
#' share, so what does not denitrify is retained or stored; `"waterlogged"`
#' keeps the table's literal `None` rows, which denitrify the whole surplus.
#'
#' Manure/organic rows (`fert_cat == "Manure"`, i.e. every `fert_type`
#' other than `"Synthetic"`) always join the Meisinger table's
#' `tillage == "Not_specified"` row regardless of `x$tillage`. Synthetic
#' rows join on `x$tillage`, but only `"Tillage"` exists in the source's
#' synthetic block: a synthetic row with `tillage == "No_tillage"` aborts.
#' A pooled `"Excreta"` row (excreta of every species, as
#' [build_n_inputs()] emits it) reads the subsoil reduction of
#' [subsoil_no3_reduction], which gives `"Excreta_cattle_monog"` and
#' `"Excreta_other"` the same value in every class; were they to differ, the
#' row aborts (`whep_leaching_excreta_species`).
#'
#' ## Carry-over across years
#'
#' With `carry_over_by`, rows are threaded per key in year order: each row's
#' `C_in` is the `retained_profile_n_t` of its key's previous row. A key's
#' first row starts at the steady state of that year's fluxes,
#' `C_in = S r / (1 - r)`, where the share of the pool's input that stays is
#' `(1 - d) (1 - a_cn) (1 - f)`, written `r` (field
#' `initial_pool_steady_state`; under `"swat_uniform"` the surplus feeds the
#' pool with `(1 - d) (1 - a_cn) (1 - f_new)` instead, so
#' `C_in = S (1 - d) (1 - a_cn) (1 - f_new) / (1 - r)`). `initial_pool =
#' "zero"` starts every key empty instead (field `initial_pool_zero`), the
#' lower bound of a run with no legacy nitrate: in a one-year run under a
#' transport other than `"swat_uniform"` it leaches `1 - r` times what the
#' steady state does. A key whose first year does not
#' drain has no finite steady state and starts at 0 (field
#' `initial_vadose_zero`) under either. Later rows carry the field
#' `carried_pool`. When `initial_retained_pool` is supplied, each matching
#' `carry_over_by` key starts its first year of this call from that carried-in
#' pool (including zero-drainage deep vadose storage, which stays stored until
#' a later year drains) and carries the field `carried_pool`, while keys absent
#' from `initial_retained_pool` initialize from `initial_pool` as usual. A key
#' absent from a year of the run keeps its pool on the
#' key: the pool is neither moved to another key nor dropped, and re-enters
#' when the key reappears. The row whose pool waits that way, the key's last
#' row before a run year it lacks, carries the field `pool_held_absent_key`.
#' Over a run, the sum of `n_surplus_t` equals the sums of `no3_n_t` and
#' `denitrification_n_t`, plus each key's last `retained_profile_n_t`, minus
#' each key's first `retained_carried_in_n_t`. Without `carry_over_by` every
#' row is its own key's first and only year.
#'
#' `method_leaching` joins these fields with `;`: `meisinger_drainage`; the
#' transport; `none_retention` or `none_waterlogged`; the pool field; and,
#' optionally, `vadose_storage` and `pool_held_absent_key`.
#'
#' ## IMAGE-GNM
#'
#' `method = "image_gnm"` follows Beusen et al. (2015), eqs. 8-14
#' (pp. 4051-4052) and Table 2 (p. 4053). Where the paper is silent or
#' ambiguous, or disagrees with the code, it follows the authors' model code
#' published with the paper (doi:10.5194/gmd-8-4045-2015-supplement,
#' `N_model/trunk/tools/`, the code that produced their results), as noted
#' below.
#'
#' - `f_climate = f_K T_r` (eq. 12), with
#'   `f_K = 7.94e12 exp(-74830 / (R K))` (eq. 13), `R = 8.3144` J/(mol K) and
#'   `K` the mean annual temperature `temp_c_annual_mean` + 273.15 (the
#'   authors' code adds 273). `f_K` is bounded at 1, as in the authors' code
#'   (line 97); the bound binds above about 30 degC.
#' - `T_r = tawc / q_eff` years (eq. 14). `tawc` is the total available
#'   water capacity of the top 1 m, `(soil_field_capacity -
#'   soil_wilting_point)` x 1,000 mm. The source takes the top 1 m "or less
#'   if thinner"; WHEP has no soil-thickness layer, so the full 1 m is used
#'   everywhere. `q_eff` is the excess water flow of eq. 5 (p. 4049), the
#'   water that infiltrates and recharges shallow and deep groundwater, as
#'   the authors' code computes it (`n_soil_denitrification.py` lines 356,
#'   376 and 399): `q_eff = (1 - f_qsro(landuse) f_qsro) q_tot`, the total
#'   runoff less the share surface runoff carries off, with the
#'   `f_qsro(landuse)` and `f_qsro` of eq. 9 below. `q_tot` is `runoff_mm`,
#'   the year's total runoff: LPJmL's `mrunoff.nc`
#'   ([read_lpjml_hydrology()] `"runoff"`), which holds the groundwater
#'   outflow the deep seepage feeds, as the authors' `pnet`, the hydrology
#'   model's total runoff, does. Below 3 mm/yr the authors' code takes no
#'   water through the root zone (lines 341-344;
#'   `minimal_soil_infiltration = 3.0` mm/yr, `parameters_history_100.ini`
#'   line 204), so on cropland `q_tot` is 0 there; grassland and natural land
#'   below it never reach eq. 14 (see the inactive N below). Where `q_eff` is
#'   0 the authors' code takes `T_r = 100` years (`trzd()`, lines 179-182).
#' - On cropland `T_r` is at most 1 year, as in the authors' code (lines
#'   377-378: crops must have enough water, for example from irrigation).
#'   The printed sentence (p. 4052) reads as raising a `T_r` below 1 to 1 on
#'   dry agricultural land; the code lowers every cropland `T_r` above 1 to
#'   1, and the code is followed.
#' - `f_text`, `f_drain` and `f_soc` are read from
#'   [image_gnm_leaching_factors] (Table 2) on `soil_texture_class`,
#'   `soil_drainage_class` and the topsoil organic carbon
#'   `soil_organic_carbon_pct` (% by weight; each organic-carbon class holds
#'   its lower bound, as in the authors' class code). `f_landuse` is 1 on
#'   `"Cropland"` and 0.36 on `"Grassland"` and `"Natural"` (p. 4052, citing
#'   Keuskamp et al. 2012).
#' - `surface_runoff_n_t` is `N_sro,rec` of eq. 9 (p. 4052), the nitrogen
#'   surface runoff carries off from the year's inputs before the budget
#'   leaches: `f_cal f_qsro(landuse) f_qsro N_inp`, with `f_cal = 0.3` and
#'   `f_qsro(landuse)` 1 on cropland, 0.25 on grassland and 0.125 on natural
#'   vegetation (Table 3, p. 4056; the authors' code,
#'   `n_surface_runoff.py` lines 98, 114 and 128, uses the same values).
#'   `f_qsro`, the product `f_qsro(slope) f_qsro(texture)` of eqs. 3-4
#'   (p. 4049), is the column `surface_runoff_fraction`: the authors' own
#'   0.5-degree layer, which their code reads instead of computing eq. 4
#'   (see [read_image_gnm_runoff()]). `N_inp` follows the authors' code: on
#'   cropland and grassland the input net of ammonia, `n_input_std_t -
#'   nh3_n_t`, floored at 0 (`n_surface_runoff.py` lines 57-58, 96 and 112);
#'   on natural vegetation the surplus `n_surplus_t`, floored at 0 (line
#'   128). In [build_nitrogen_balance()] `n_input_std_t` is biological
#'   fixation, excreta, liquid and solid manure, synthetic fertiliser, human N
#'   applied to land and deposition: it includes human N applied to land and
#'   excludes N mineralised from soil organic matter and recycled crop
#'   residues. The authors' input is the year's N applied to or deposited on
#'   the land, manure, fertiliser, fixation and deposition (lines 57-58), the
#'   N exposed to surface runoff before it enters the soil. Human N applied to
#'   land reaches the surface as manure does, so it is kept; mineralised soil
#'   N is released inside the soil and recycled residues return N the crop
#'   took from the same soil, so neither is a fresh input at the surface.
#'   Surface runoff is a share of the input, so it can exceed the surplus;
#'   eq. 10 is then negative, and the authors' code sets the budget to 0
#'   (lines 106, 122 and 136), as here: nothing leaches or denitrifies and
#'   the row books `max(n_surplus_t, surface_runoff_n_t)`. A negative surplus
#'   (a deficit, which [build_nitrogen_balance()] never passes) is floored at
#'   a budget of 0 the same way: nothing leaches or denitrifies, and the
#'   surface runoff is still booked.
#' - Inactive N. Where the total runoff `runoff_mm` is below 3 mm/yr, the
#'   authors' code sets the grassland and natural balances to 0 before
#'   surface runoff and denitrification and books them as N no water
#'   transports (`n_nowater.py` lines 31-46, called from `N-model.py` lines
#'   210-214); cropland is left alone, "for arable land it is assumed that
#'   there is always enough water" (line 19). Here that N is
#'   `retained_profile_n_t = max(n_surplus_t, 0)`, and nothing leaches or
#'   denitrifies. Surface runoff then reads the zeroed balance: natural land
#'   runs off nothing, and grassland a share of balance + uptake, which is its
#'   uptake alone (`n_surface_runoff.py` line 96), here the input net of
#'   ammonia less the surplus, `max(0, n_input_std_t - nh3_n_t -
#'   n_surplus_t)`. That runoff is booked beside the inactive N, not taken
#'   from it. Under [build_nitrogen_balance()], whose surplus counts the N
#'   mineralised from soil organic matter as an input and soil organic
#'   matter sequestration as an output while `n_input_std_t` counts neither,
#'   this proxy (where the balance is in surplus) is the crop product, the
#'   used, bedding and burnt residue and the grazed forage, plus the
#'   sequestration less the mineralisation: uptake net of the soil organic
#'   matter terms.
#' - `erosion_n_t` is `N_sro,mem` of eq. 8 (p. 4052), the nitrogen of soil
#'   lost to erosion, computed as the authors' code does (`n_erosion.py`
#'   lines 47-55 and 88-135): an erodibility
#'   `(-1.5 + 17 / (1 + exp(2.3 - 6.1 S / 1000)))` times a texture factor
#'   (1.5 on medium and fine, 0.5 on the others), with `S` the median slope
#'   `slope_m_per_km`; a soil loss of 1,151, 99 and 29 t per km2 per unit
#'   erodibility on cropland, grassland and natural vegetation over `area_ha`;
#'   and N = soil loss x `soil_organic_carbon_pct` / C:N, with C:N 12, 14
#'   and 14 (p. 4052). `area_ha` drives it: in [build_nitrogen_balance()] it
#'   is the physical agricultural land of `ag_land_support`, or, where that
#'   cannot be derived, the crop's harvested area, which counts multi-cropped
#'   land once per crop and so overstates erosion there. The paper subtracts
#'   the whole of eq. 8 in eq. 10; the authors' code subtracts only the
#'   runoff from the recent inputs and adds the eroded N to the river load
#'   (`N-model.py` lines 233-243 and 307), so `erosion_n_t` is reported and
#'   taken from no budget.
#' - IMAGE-GNM keeps no root-zone nitrate from one year to the next:
#'   `retained_carried_in_n_t` is 0 by construction, `retained_profile_n_t`
#'   is 0 on every row with water and is not carried into the next year, and
#'   `transport`, `none_class` and `carry_over_by` do not apply.
#'
#' Two parts of the authors' code are not reproduced. Its separate water
#' capacities of dominant and suitable soils, because WHEP has one soil per
#' cell. And its `f_soc`, which it interpolates linearly from 0 at 0% to 0.3
#' at 6% organic carbon; the printed classes of Table 2 are used instead.
#'
#' `method_leaching` is `image_gnm;tawc_top_1m`, followed where they apply
#' by `runoff_below_min_infiltration` (a non-zero `runoff_mm` below 3 mm/yr
#' set to 0), `no_excess_water_residence_100yr` (`q_eff` of 0),
#' `crop_residence_cap_1yr` (a cropland `T_r` above 1 year held at 1),
#' `temperature_effect_cap_1` (an `f_K` above 1 held at 1),
#' `nowater_inactive_n` (a grassland or natural row below 3 mm/yr, whose
#' surplus is inactive N; such a row carries none of the three fields
#' before it), `negative_surplus_budget_0` (a negative `n_surplus_t`,
#' leaving a budget of 0) and `surface_runoff_exceeds_budget` (a surface
#' runoff above a non-negative surplus, leaving a budget of 0), joined with
#' `;`.
#'
#' ## Errors
#'
#' - `whep_missing_leaching_driver` (also `whep_absent_input`): a driver
#'   column the transport reads is absent or holds a missing value, or
#'   `drainage_mm` is absent or missing.
#' - `whep_leaching_driver_value`: a non-positive `root_depth_cm`, a porosity
#'   or field capacity outside (0, 1], or a drainage at or below -0.1 mm.
#' - `whep_leaching_carry_key`: `carry_over_by` names an absent column, `x`
#'   has no `year`, or a key occurs twice in one year.
#' - `whep_leaching_initial_pool`: `initial_retained_pool` is not a data frame,
#'   is passed without `carry_over_by`, lacks a key or pool column, holds
#'   duplicate keys, or carries a non-numeric, non-finite or negative pool
#'   value.
#'
#' For `method = "image_gnm"`:
#'
#' - `whep_missing_leaching_driver` (also `whep_absent_input`): a column it
#'   reads, `runoff_mm` among them, is absent or holds a missing value.
#' - `whep_leaching_driver_value`: a field capacity outside (0, 1], a
#'   wilting point outside (0, field capacity), a negative organic carbon,
#'   slope, area, input or ammonia, a non-finite temperature, a non-finite
#'   `runoff_mm` or one at or below `water_flux_floor_mm` of
#'   [n_attenuation_constants] (-0.1 mm; LPJmL's float residues just below 0
#'   pass and fall under the 3 mm/yr threshold), or a surface runoff fraction
#'   outside `[0, 1]`.
#' - `whep_gnm_runoff_supplied`: `x` already holds `surface_runoff_n_t`,
#'   which `"image_gnm"` computes; drop it rather than have it overwritten.
#' - `whep_leaching_class_value`: a texture, drainage or land-use label
#'   [image_gnm_leaching_factors] does not hold. The authors' code books an
#'   unknown texture or drainage class as 0; here it aborts, because a class
#'   that cannot be read is not a class.
#'
#' For `method = "ipcc_fracleach"`, a missing or invalid `moisture_regime`
#' aborts as in [calculate_soil_n2o()], and a dry row without a
#' `water_regime` aborts (`whep_missing_water_regime` for an absent column,
#' `whep_water_regime_value` for a missing or unknown value, naming the
#' count): dry irrigated and dry rainfed land leach 0.24 and 0 of their
#' surplus, so a dry row of unknown regime has no defensible fraction. Wet
#' rows need no `water_regime`. `"fracleach_surplus"` checks the same.
#' `transport`, `none_class`, `carry_over_by` and `initial_pool` do not apply
#' to either.
#'
#' Under `"ipcc_fracleach"` leaching is capped at `n_surplus_t`, so it never
#' exceeds the nitrogen left after crop uptake. IPCC Tier 1 has no such cap;
#' rows where it binds carry the suffix `"_capped_surplus"` on their stamp
#' (e.g. `"ipcc_fracleach_wet_capped_surplus"`). A missing
#' `n_input_for_n2o_t` column, or a missing value in it, aborts
#' (`whep_missing_n_added`, `whep_n_added_na`): read as zero it would leach
#' nothing while the partition still closed.
#'
#' @param x A tibble with `n_surplus_t`. `method = "meisinger_drainage"`
#'   requires `fert_type`, `climate`, `irrig_cat`, `land_use`, `cn_input`
#'   (may be `NA`), `tillage` (checked only for synthetic rows), `som_share`
#'   and the soil columns its `transport` reads (see Details), plus `year`
#'   with `carry_over_by`; `method = "ipcc_fracleach"` requires
#'   `moisture_regime` (`"wet"` or `"dry"`), on dry rows `water_regime`
#'   (`"rainfed"` or `"irrigated"`), and `n_input_for_n2o_t`, the N added in
#'   IPCC Eq. 11.10; `"fracleach_surplus"` requires the first two;
#'   `method = "image_gnm"` requires
#'   `n_input_std_t`, `nh3_n_t`, `area_ha`, `runoff_mm` (the year's total
#'   runoff, mm), `surface_runoff_fraction`,
#'   `slope_m_per_km` (both from [read_image_gnm_runoff()]), `land_use`
#'   (`"Cropland"`, `"Grassland"` or `"Natural"`), `temp_c_annual_mean`,
#'   `soil_field_capacity`, `soil_wilting_point`, `soil_texture_class`,
#'   `soil_drainage_class` and `soil_organic_carbon_pct`, and no
#'   `surface_runoff_n_t` (see Details).
#' @param drainage_mm A numeric vector aligned to `x`'s rows giving annual
#'   drainage (mm), or a single string naming a column of `x` to use
#'   instead. Kept as a separate argument (rather than a static `x` column)
#'   because in the full pipeline it flows in from Module A's gridded water
#'   balance. Read by `"meisinger_drainage"` only.
#' @param method `"meisinger_drainage"` (default), `"ipcc_fracleach"`,
#'   `"fracleach_surplus"` or `"image_gnm"`.
#' @param transport The transport factor of `"meisinger_drainage"`:
#'   `"swat_mixing"` (default), `"swat_uniform"`, `"burns"` or
#'   `"unlimited"`.
#' @param none_class How `"meisinger_drainage"` prices Meisinger's `None`
#'   drainage class: `"retention"` (default) or `"waterlogged"`.
#' @param carry_over_by Character vector of the columns that key a row
#'   across years (every key column but `year`), or `NULL` (default) to treat
#'   each row as a single year.
#' @param initial_pool The nitrate a key's first year of `"meisinger_drainage"`
#'   starts with: `"steady_state"` (default), the pool of that year's fluxes
#'   repeated, or `"zero"`.
#' @param initial_retained_pool Optional tibble giving the carried-in nitrate
#'   pool from a previous year for `"meisinger_drainage"`, keyed by
#'   `carry_over_by` with either `retained_profile_n_t` (preferred when both
#'   are present) or `retained_carried_in_n_t`. Matching keys start from that
#'   pool (stamped `carried_pool`) instead of `initial_pool`, while keys
#'   absent from `initial_retained_pool` initialize from `initial_pool`.
#'   Defaults to `NULL`.
#' @param example If `TRUE`, return a small fixture instead of computing
#'   from `x`. Defaults to `FALSE`.
#' @return `x` with `no3_n_t`, `denitrification_n_t`,
#'   `retained_profile_n_t`, `n2o_indirect_no3_n_t` and `method_leaching`
#'   appended, plus `retained_carried_in_n_t` under `"meisinger_drainage"`
#'   and `"image_gnm"`, and `surface_runoff_n_t` and `erosion_n_t` under
#'   `"image_gnm"`.
#' @source IPCC (2019) 2019 Refinement to the 2006 IPCC Guidelines for
#'   National Greenhouse Gas Inventories, Vol 4, Ch 11, Section 11.2.2.2,
#'   p. 11.25 (`FracLEACH-(H)`) and Table 11.3 (Updated), p. 11.26 (`EF5`).
#'   Beusen, A. H. W., Van Beek, L. P. H., Bouwman, A. F. et al. (2015).
#'   Coupling global models for hydrology and
#'   nutrient loading to simulate nitrogen and phosphorus retention in
#'   surface water - description of IMAGE-GNM and analysis of performance.
#'   Geosci. Model Dev. 8, 4045-4067. \doi{10.5194/gmd-8-4045-2015}.
#'   The transport sources are cited under Details.
#' @export
#' @examples
#' calculate_n_leaching(example = TRUE)
calculate_n_leaching <- function(
  x,
  drainage_mm = NULL,
  method = c(
    "meisinger_drainage",
    "ipcc_fracleach",
    "fracleach_surplus",
    "image_gnm"
  ),
  transport = c("swat_mixing", "swat_uniform", "burns", "unlimited"),
  none_class = c("retention", "waterlogged"),
  carry_over_by = NULL,
  initial_pool = c("steady_state", "zero"),
  initial_retained_pool = NULL,
  example = FALSE
) {
  method <- rlang::arg_match(method)
  transport <- rlang::arg_match(transport)
  none_class <- rlang::arg_match(none_class)
  initial_pool <- rlang::arg_match(initial_pool)
  if (isTRUE(example)) {
    return(.example_n_leaching())
  }
  if (method == "ipcc_fracleach") {
    return(whep_carry_access(.leaching_ipcc_fracleach(x, basis = "n_added"), x))
  }
  if (method == "fracleach_surplus") {
    return(whep_carry_access(.leaching_ipcc_fracleach(x, basis = "surplus"), x))
  }
  if (method == "image_gnm") {
    return(whep_carry_access(.leaching_image_gnm(x), x))
  }
  drainage <- if (is.character(drainage_mm) && length(drainage_mm) == 1) {
    x[[drainage_mm]]
  } else {
    drainage_mm
  }
  options <- list(
    transport = transport,
    none_class = none_class,
    initial_pool = initial_pool
  )
  out <- .leaching_meisinger(
    x,
    drainage,
    options,
    carry_over_by,
    initial_retained_pool = initial_retained_pool
  )
  whep_carry_access(out, x, initial_retained_pool)
}

#' Estimate indirect N2O from volatilised ammonia.
#'
#' @description
#' Converts the ammonia-N already volatilised ([calculate_nh3()]'s
#' `nh3_n_t`) into indirect nitrous oxide. `"ipcc2019"` (the default) is
#' the IPCC 2019 Tier 1 wet/dry `EF4`, read from [ipcc_2019_soil_n_ef] on
#' each row's `moisture_regime`: 0.014 wet and 0.005 dry (IPCC 2019
#' Refinement Vol 4 Ch 11 Table 11.3 (Updated) p. 11.26), stamped
#' `"ipcc2019_wet_dry"`. `"ipcc2019_atl_med"` is the Atlantic/Mediterranean
#' option: Atlantic rows use the flat EF4 wet factor (`ef4_nh3_to_n2o_atl`,
#' 0.014) and touch no emission-factor lookup; Mediterranean rows use the
#' disaggregated [n2o_efs_disaggregated] `ef` on `(irrig_type, climate)`
#' alone (`NH3_MgN * N2O_EF`), WITHOUT the [fertiliser_n2o_modifiers] `mf`
#' that [calculate_soil_n2o()]'s `method = "aguilera"` applies to direct
#' N2O. It is stamped `"ipcc2019_atl_med"`.
#'
#' @details
#' `method = "ipcc2019"` aborts on an absent, missing or invalid
#' `moisture_regime` exactly as [calculate_soil_n2o()] does.
#'
#' @param x A tibble with `nh3_n_t`. `method = "ipcc2019"` requires
#'   `moisture_regime` (`"wet"` or `"dry"`); `method = "ipcc2019_atl_med"`
#'   requires `climate` and, for MED rows, the `irrig_type` column
#'   [n2o_efs_disaggregated] is keyed on.
#' @param method `"ipcc2019"` (default, IPCC 2019 Tier 1 wet/dry) or
#'   `"ipcc2019_atl_med"` (ATL flat EF4, MED disaggregated by irrigation).
#' @param example If `TRUE`, return a small fixture instead of computing
#'   from `x`. Defaults to `FALSE`.
#' @return `x` with `n2o_indirect_nh3_n_t` and `method_n2o_indirect_nh3`
#'   appended.
#' @source IPCC (2019) 2019 Refinement to the 2006 IPCC Guidelines for
#'   National Greenhouse Gas Inventories, Vol 4, Ch 11, Table 11.3
#'   (Updated), p. 11.26.
#' @export
#' @examples
#' calculate_indirect_n2o_nh3(example = TRUE)
calculate_indirect_n2o_nh3 <- function(
  x,
  method = c("ipcc2019", "ipcc2019_atl_med"),
  example = FALSE
) {
  method <- rlang::arg_match(method)
  if (isTRUE(example)) {
    return(.example_indirect_n2o_nh3())
  }
  out <- if (method == "ipcc2019") {
    .indirect_nh3_ipcc2019(x)
  } else {
    .indirect_nh3_atl_med(x)
  }
  whep_carry_access(out, x)
}

# ---- Private helpers: calculate_indirect_n2o_nh3 -------------------------

.indirect_nh3_ipcc2019 <- function(x) {
  .n_check_moisture_regime(x)
  .nbl_check_cols(
    x,
    "nh3_n_t",
    "ipcc2019",
    class = "whep_indirect_n2o_columns"
  )
  tbl <- .ipcc2019_soil_ef_table()
  ef_wet <- .nblp_ipcc_ef(tbl, "EF4", "wet")
  ef_dry <- .nblp_ipcc_ef(tbl, "EF4", "dry")
  ef4 <- data.table::fifelse(x$moisture_regime == "wet", ef_wet, ef_dry)
  out <- .nbl_as_tibble(x)
  out$n2o_indirect_nh3_n_t <- out$nh3_n_t * ef4
  out$method_n2o_indirect_nh3 <- rep("ipcc2019_wet_dry", nrow(out))
  out
}

# The Atlantic/Mediterranean option, as before the wet/dry method existed.
.indirect_nh3_atl_med <- function(x) {
  .n_check_climate(x)
  .nbl_check_cols(
    x,
    "nh3_n_t",
    "ipcc2019_atl_med",
    class = "whep_indirect_n2o_columns"
  )
  out <- .nbl_as_tibble(x)
  clim <- out$climate
  med_rows <- which(clim == "MED")
  ef_med <- rep(NA_real_, nrow(out))
  if (length(med_rows) > 0L) {
    ef_med[med_rows] <- .indirect_nh3_ef_med(out[med_rows, , drop = FALSE])
  }
  ef4_atl <- .n_constant("ef4_nh3_to_n2o_atl")
  nh3 <- out$nh3_n_t
  out$n2o_indirect_nh3_n_t <- data.table::fifelse(
    clim == "ATL",
    nh3 * ef4_atl,
    nh3 * ef_med
  )
  out$method_n2o_indirect_nh3 <- rep("ipcc2019_atl_med", nrow(out))
  out
}

# ---- Private helpers: calculate_nh3 ------------------------------------

# Where each MANNER driver can come from, said wherever a missing one aborts.
# Only windspeed_ms has an in-package reader, and it is not wired into any
# builder (whep#1078): which grain, season and out-of-record rule to join it
# on are open modelling choices. Every other driver has no producer at all.
.nh3_driver_provenance <- function() {
  c(
    i = "Only {.field windspeed_ms} has a reader in whep,
         {.fn read_lpjml_wind} (monthly, 0.5-degree, via
         {.envvar WHEP_WIND_DIR} or the registered wind pin; opt-in wiring
         via {.fn attach_nh3_windspeed} or {.code wind_source = \"lpjml\"});
         no function supplies the other MANNER drivers.",
    i = "{.fn build_n_loss_drivers} supplies the wet/dry and ATL/MED
         drivers, not these.",
    i = "Supply them yourself, or use the IPCC Tier 1 method,
         {.code method = \"ipcc\"}, which needs only {.field fert_type}."
  )
}

# Entry-time form of the driver check, for a caller that would otherwise
# reach calculate_nh3() only after an expensive assembly: build_nitrogen_
# balance() used to build every input (the NPP chain, build_n_inputs()) and
# only then abort inside calculate_nh3() on the default method (whep#1078).
# `drivers` is the table the caller will join onto the loss rows. Recycling
# and SOM rows are dropped first because .nb_losses() never sends them to
# calculate_nh3(), so an NA manner_fertiliser there must not demand drivers.
.nh3_check_drivers_supplied <- function(
  method,
  drivers,
  arg = "drivers",
  wind_source = "none"
) {
  if (method == "ipcc") {
    return(invisible(NULL))
  }
  if (is.null(drivers)) {
    cli::cli_abort(
      c(
        "{.code nh3 = {.val {method}}} needs MANNER driver columns, but
         {.arg {arg}} was not supplied.",
        .nh3_driver_provenance()
      ),
      class = "whep_error_nh3_drivers_absent"
    )
  }
  if (rlang::has_name(drivers, "fert_type")) {
    drivers <- dplyr::filter(
      drivers,
      !.data$fert_type %in% c("Recycling", "SOM")
    )
  }
  require_wind <- wind_source == "none"
  if (method == "manner") {
    .nh3_manner_require_columns(drivers, arg, require_wind = require_wind)
  } else {
    .nh3_manner_default_req_cols(drivers, arg, require_wind = require_wind)
  }
  invisible(NULL)
}

# IPCC Tier 1: a single global fraction per fert_type, from
# n_attenuation_constants.
.nh3_ipcc <- function(x) {
  .nbl_check_cols(
    x,
    c("n_input_t", "fert_type"),
    "ipcc",
    class = "whep_nh3_columns"
  )
  frac_synth <- .n_constant("nh3_frac_synthetic")
  frac_org <- .n_constant("nh3_frac_organic")
  out <- .nbl_as_tibble(x)
  ft <- .human_legacy_fert_type(out$fert_type)
  .nh3_check_fert_type(ft)
  n_in <- out$n_input_t
  out$nh3_n_t <- data.table::fcase(
    ft == "Synthetic"                             ,
    n_in * frac_synth                             ,
    ft %in% c("Recycling", "SOM")                 ,
    data.table::fifelse(is.na(n_in), NA_real_, 0) ,
    default = n_in * frac_org
  )
  out$method_nh3 <- rep("ipcc", nrow(out))
  out
}

.nh3_organic_fert_types <- function() {
  c("Solid", "Liquid", "Human", .n_excreta_fert_types())
}

.nh3_check_fert_type <- function(fert_type) {
  known <- c("Synthetic", "Recycling", "SOM", .nh3_organic_fert_types())
  bad <- unique(fert_type[is.na(fert_type) | !fert_type %in% known])
  if (length(bad) > 0L) {
    cli::cli_abort(
      c(
        "No IPCC Tier 1 NH3 factor for {.field fert_type} {.val {bad}}.",
        i = "Expected one of {.val {known}}."
      ),
      class = "whep_nh3_fert_type"
    )
  }
}

# MANNER dispatch: requires manner_fertiliser plus every driver column its
# fertiliser path needs, aborting with the exact missing column rather than
# guessing a mapping or falling back silently. Read nh3_n_t directly from the
# model result: for organic fertilisers it includes the manure-specific
# inorganic-N fraction and therefore is not simply ef * n_input_t.
.nh3_manner <- function(x) {
  .nh3_manner_require_columns(x)
  .nbl_check_cols(x, "n_input_t", "manner", class = "whep_nh3_columns")
  out <- .nbl_as_tibble(x)
  out$nh3_n_t <- .nblp_manner_nh3(out)
  out$method_nh3 <- rep("manner", nrow(out))
  out
}

.nh3_manner_synthetic_cols <- c(
  "soil_ph",
  "rate_kg_ha",
  "rainfall_mm",
  "irrigated",
  "temp_c",
  "temp_c_annual_mean"
)
.nh3_manner_organic_cols <- c(
  "rainfall_mm",
  "irrigated",
  "windspeed_ms",
  "technique",
  "system",
  "temp_c",
  "incorporation_delay_h"
)

.nh3_manner_require_columns <- function(
  x,
  arg = "x",
  require_wind = TRUE
) {
  if (!rlang::has_name(x, "manner_fertiliser")) {
    cli::cli_abort(
      c(
        "{.arg {arg}} is missing required column {.field manner_fertiliser}.",
        i = paste0(
          "calculate_nh3(method = \"manner\") requires the exact ",
          "calculate_manner_nh3() fertiliser key on every row."
        ),
        .nh3_driver_provenance()
      ),
      class = "whep_error_nh3_missing_driver"
    )
  }
  synthetic <- c("Urea", "AN", "CAN", "AS")
  org_mask <- !x$manner_fertiliser %in% synthetic
  needs_species <- !all(x$manner_fertiliser %in% c(synthetic, "urban"))
  org_cols <- if (require_wind) {
    .nh3_manner_organic_cols
  } else {
    setdiff(.nh3_manner_organic_cols, "windspeed_ms")
  }
  required <- c(
    if (any(x$manner_fertiliser %in% synthetic)) {
      .nh3_manner_synthetic_cols
    },
    if (any(org_mask)) org_cols,
    if (needs_species) "species"
  )
  missing <- required[!purrr::map_lgl(required, \(col) rlang::has_name(x, col))]
  if (length(missing) > 0) {
    cli::cli_abort(
      c(
        "{.arg {arg}} is missing required MANNER driver column{?s} {.field {missing}}.",
        i = "calculate_nh3(method = \"manner\") never invents driver values.",
        .nh3_driver_provenance()
      ),
      class = "whep_error_nh3_missing_driver"
    )
  }
  if (require_wind) {
    .nh3w_check_organic_wind(x, org_mask, arg)
  }
}

# One MANNER call per row; dispatch stays isolated here rather than leaking
# a row-by-row style into the rest of this file.
.nh3_manner_row_nh3 <- function(...) {
  row <- list(...)
  synthetic <- c("Urea", "AN", "CAN", "AS")
  drivers <- if (row$manner_fertiliser %in% synthetic) {
    row[.nh3_manner_synthetic_cols]
  } else if (row$manner_fertiliser == "urban") {
    row[.nh3_manner_organic_cols]
  } else {
    c(row[.nh3_manner_organic_cols], list(species = row$species))
  }
  calculate_manner_nh3(
    n_applied_t = row$n_input_t,
    fertiliser = row$manner_fertiliser,
    drivers = drivers
  )$nh3_n_t
}

# manner_default dispatch: same organic-path driver contract as .nh3_manner
# MINUS technique/incorporation_delay_h, which calculate_manner_nh3_default()
# fills in from the gross-assumption blend instead. Reads nh3_n_t directly
# off each row's calculate_manner_nh3_default() call rather than
# re-deriving via ef * n_input_t: the blended ef already excludes the
# inorganic_n_fraction scaling (matching calculate_manner_nh3()'s organic
# path, where ef and nh3_n_t are not related by a plain n_input_t product).
.nh3_manner_default <- function(x) {
  .nh3_manner_default_req_cols(x)
  .nbl_check_cols(x, "n_input_t", "manner_default", class = "whep_nh3_columns")
  out <- .nbl_as_tibble(x)
  out$nh3_n_t <- .nblp_manner_default_nh3(out)
  out$method_nh3 <- rep("manner_default", nrow(out))
  out
}

.nh3_manner_default_cols <- c(
  "rainfall_mm",
  "irrigated",
  "windspeed_ms",
  "system",
  "temp_c"
)

.nh3_manner_default_req_cols <- function(
  x,
  arg = "x",
  require_wind = TRUE
) {
  if (!rlang::has_name(x, "manner_fertiliser")) {
    cli::cli_abort(
      c(
        "{.arg {arg}} is missing required column {.field manner_fertiliser}.",
        i = paste0(
          "calculate_nh3(method = \"manner_default\") requires the exact ",
          "calculate_manner_nh3_default() fertiliser key on every row."
        ),
        .nh3_driver_provenance()
      ),
      class = "whep_error_nh3_missing_driver"
    )
  }
  needs_species <- !all(x$manner_fertiliser == "urban")
  base_cols <- if (require_wind) {
    .nh3_manner_default_cols
  } else {
    setdiff(.nh3_manner_default_cols, "windspeed_ms")
  }
  required <- c(
    base_cols,
    if (needs_species) "species"
  )
  missing <- required[!purrr::map_lgl(required, \(col) rlang::has_name(x, col))]
  if (length(missing) > 0) {
    cli::cli_abort(
      c(
        "{.arg {arg}} is missing required MANNER driver column{?s} {.field {missing}}.",
        i = "calculate_nh3(method = \"manner_default\") never invents driver values.",
        .nh3_driver_provenance()
      ),
      class = "whep_error_nh3_missing_driver"
    )
  }
  if (require_wind) {
    .nh3w_check_organic_wind(x, rep(TRUE, nrow(x)), arg)
  }
}

# One calculate_manner_nh3_default() call per row.
.nh3_manner_default_row_nh3 <- function(...) {
  row <- list(...)
  drivers <- if (row$manner_fertiliser == "urban") {
    row[.nh3_manner_default_cols]
  } else {
    c(row[.nh3_manner_default_cols], list(species = row$species))
  }
  calculate_manner_nh3_default(
    n_applied_t = row$n_input_t,
    fertiliser = row$manner_fertiliser,
    drivers = drivers
  )$nh3_n_t
}

# ---- Private helpers: calculate_soil_n2o -------------------------------

# aguilera: full disaggregated ef * mf, exposed separately so
# calculate_indirect_n2o_nh3() can reuse the raw ef*mf product without a
# second EF join.
.soil_n2o_aguilera <- function(x, aguilera_excreta = "species_blend") {
  .nbl_check_cols(
    x,
    c("n_input_t", "fert_type", "climate", "irrig_type"),
    "aguilera",
    class = "whep_soil_n2o_columns"
  )
  out <- .nbl_as_tibble(x)
  fallback <- .n_excreta_fallback(out, out$fert_type)
  pooled <- out$fert_type %in% "Excreta" & !fallback
  excreta_stamp <- if (aguilera_excreta == "species_blend") {
    "aguilera_excreta_blend"
  } else {
    "aguilera_excreta_other"
  }
  ef_mf <- .soil_n2o_ef_mf_aguilera(out, aguilera_excreta)
  n <- nrow(out)
  out$n2o_direct_n_t <- out$n_input_t * ef_mf
  stamp <- rep("aguilera", n)
  if (any(pooled)) {
    stamp[pooled] <- excreta_stamp
  }
  if (any(fallback)) {
    stamp[fallback] <- "aguilera_fallback_applied_manure"
  }
  out$method_soil_n2o <- stamp
  out
}

# An "Excreta" row carries its species as `excreta_cpp_share` rather than in
# its label. Under "species_blend" (default) its modifier is the N-weighted
# blend of the cattle and monogastric row (the CPP animals of IPCC 2019
# Table 11.1) and the other-animal row of fertiliser_n2o_modifiers; under
# "excreta_other" (pre-whep#1526 behaviour) it takes the Excreta_other
# modifier regardless of `excreta_cpp_share`. Rows already labelled by
# species keep their own modifier. A fallback-labelled "Excreta" row carries
# no species at all and is collected manure applied to the land, not grazing
# deposition: it takes the Solid modifier of fertiliser_n2o_modifiers.
.soil_n2o_ef_mf_aguilera <- function(x, aguilera_excreta = "species_blend") {
  .nbl_check_cols(
    x,
    c("fert_type", "climate", "irrig_type"),
    "aguilera",
    class = "whep_soil_n2o_columns"
  )
  ef <- .soil_n2o_ef_disaggregated(x)
  # Any missing factor in the direct-N2O path is unsupported. The source
  # table's ATL non-Tier_1/Flooded rows deliberately carry NA, while every
  # supported MED irrigation key has a finite factor; neither case may silently
  # propagate NA.
  if (anyNA(ef)) {
    cli::cli_abort(c(
      "{.field n2o_efs_disaggregated} has no direct N2O factor for a row.",
      i = "Check irrig_type/climate against whep::n2o_efs_disaggregated."
    ))
  }
  fert_type <- .human_legacy_fert_type(x$fert_type)
  fallback <- .n_excreta_fallback(x, fert_type)
  pooled <- fert_type %in% "Excreta" & !fallback
  blended <- pooled & aguilera_excreta == "species_blend"
  share <- .n_excreta_share(x, blended, fert_type)
  clim <- x$climate
  mf <- .soil_n2o_mf(fert_type, clim)
  if (any(pooled) || any(fallback)) {
    mod <- whep::fertiliser_n2o_modifiers
    if (any(fallback)) {
      mf[fallback] <- .nblp_clim_mf(mod, "Solid", clim[fallback])
    }
    if (any(blended)) {
      c_b <- clim[blended]
      s_b <- share[blended]
      mf[blended] <- s_b *
        .nblp_clim_mf(mod, "Excreta_cattle_monog", c_b) +
        (1 - s_b) * .nblp_clim_mf(mod, "Excreta_other", c_b)
    }
    unblended_pooled <- pooled & !blended
    if (any(unblended_pooled)) {
      mf[unblended_pooled] <- .nblp_clim_mf(
        mod,
        "Excreta_other",
        clim[unblended_pooled]
      )
    }
  }
  .soil_n2o_check_mf(x, mf)
  ef * mf
}

.soil_n2o_mf <- function(fert_type, climate) {
  mod <- whep::fertiliser_n2o_modifiers
  .nblp_pair_lookup(fert_type, climate, mod$fert_type, mod$climate, mod$mf)
}

# The disaggregated (irrig_type, climate) ef, joined without any NA guard so
# both the aguilera direct-N2O path (which adds mf) and the MED indirect-NH3
# path (which uses ef alone) can share one join.
.soil_n2o_ef_disaggregated <- function(x) {
  tbl <- whep::n2o_efs_disaggregated
  .nblp_pair_lookup(
    x$irrig_type,
    x$climate,
    tbl$irrig_type,
    tbl$climate,
    tbl$ef
  )
}

# MED indirect NH3-N2O uses the disaggregated ef alone (no mf), so the ATL
# branch never touches an emission factor; ATL rows keep their NA ef here and
# it is discarded by calculate_indirect_n2o_nh3()'s ATL if_else branch.
.indirect_nh3_ef_med <- function(x) {
  if (!rlang::has_name(x, "irrig_type")) {
    cli::cli_abort(c(
      "Mediterranean rows require {.field irrig_type}.",
      i = paste0(
        "Atlantic rows use the flat EF4 and do not require this column; ",
        "Mediterranean rows are keyed by irrig_type and climate."
      )
    ))
  }
  ef <- .soil_n2o_ef_disaggregated(x)
  if (anyNA(ef)) {
    cli::cli_abort(c(
      "{.field n2o_efs_disaggregated} has no factor for a Mediterranean row.",
      i = "Check irrig_type/climate against whep::n2o_efs_disaggregated."
    ))
  }
  ef
}

# An NA mf must abort, not multiply the ef into a silent NA that a downstream
# na.rm sum would drop: a missing modifier is a real data gap
# (fertiliser_n2o_modifiers) that has to be visible.
.soil_n2o_check_mf <- function(x, mf) {
  if (anyNA(mf)) {
    bad <- unique(x$fert_type[is.na(mf)])
    cli::cli_abort(c(
      "{.field fertiliser_n2o_modifiers} has no modifier for \\
       fert_type{?s} {.val {bad}}.",
      i = paste0(
        "calculate_soil_n2o(method = \"aguilera\") never treats a missing ",
        "modifier as zero; add the {.field mf} value to ",
        "{.code whep::fertiliser_n2o_modifiers}."
      )
    ))
  }
}

# ipcc2019: the IPCC 2019 Tier 1 wet/dry factors of Table 11.1 (Updated),
# p. 11.13, read from ipcc_2019_soil_n_ef. Excreta deposited by grazing
# animals take the EF3PRP blend of their species share, flooded rice rows
# take EF1FR (all rice under "all_flooded", irrigated rice only under
# "irrigated_flooded"), and the rest take EF1 split by moisture regime
# (and, in wet climates, synthetic versus other N). Excreta labelled so only
# as the fallback of a manure-type split is collected manure applied to the
# land, so it is priced as applied manure, an "other" N input.
.soil_n2o_ipcc2019 <- function(x, rice_ef_regime = "all_flooded") {
  .n_check_moisture_regime(x)
  .soil_n2o_check_ipcc2019_cols(x)
  fert_type <- .human_legacy_fert_type(x$fert_type)
  .soil_n2o_check_fert_type(fert_type)
  fallback <- .n_excreta_fallback(x, fert_type)
  excreta <- fert_type %in% .n_excreta_fert_types() & !fallback
  rice <- !excreta & x$item_cbs_code %in% .n_rice_item_cbs_codes()
  flooded_rice <- .soil_n2o_flooded_rice(x, rice, rice_ef_regime)
  rainfed_rice <- rice & !flooded_rice
  share <- .n_excreta_share(x, excreta, fert_type)
  wet <- x$moisture_regime == "wet"
  tbl <- .ipcc2019_soil_ef_table()
  ef_dry <- .nblp_ipcc_ef(tbl, "EF1", "all_dry")
  ef_wet_other <- .nblp_ipcc_ef(tbl, "EF1", "other_wet")
  ef_wet_synth <- .nblp_ipcc_ef(tbl, "EF1", "synthetic_wet")
  ef_rice <- .nblp_ipcc_ef(tbl, "EF1FR", "aggregated")
  ef_cpp_wet <- .nblp_ipcc_ef(tbl, "EF3PRP_CPP", "wet")
  ef_cpp_dry <- .nblp_ipcc_ef(tbl, "EF3PRP_CPP", "dry")
  ef_so <- .nblp_ipcc_ef(tbl, "EF3PRP_SO", "aggregated")
  n <- nrow(x)
  ef <- rep(ef_dry, n)
  ef[wet] <- ef_wet_other
  ef[wet & fert_type == "Synthetic"] <- ef_wet_synth
  if (any(flooded_rice)) {
    ef[flooded_rice] <- ef_rice
  }
  if (any(excreta)) {
    s_ex <- share[excreta]
    cpp <- data.table::fifelse(wet[excreta], ef_cpp_wet, ef_cpp_dry)
    ef[excreta] <- s_ex * cpp + (1 - s_ex) * ef_so
  }
  method <- rep("ipcc2019_wet_dry", n)
  if (any(rainfed_rice)) {
    method[rainfed_rice] <- "ipcc2019_ef1_rainfed_rice"
  }
  if (any(flooded_rice)) {
    method[flooded_rice] <- "ipcc2019_ef1fr"
  }
  if (any(excreta)) {
    method[excreta] <- "ipcc2019_ef3prp_blend"
  }
  if (any(fallback)) {
    method[fallback] <- "ipcc2019_fallback_applied_manure"
  }
  out <- .nbl_as_tibble(x)
  out$n2o_direct_n_t <- out$n_input_t * ef
  out$method_soil_n2o <- method
  out
}

# TRUE on rice rows priced with EF1FR. Under "all_flooded" every flagged rice
# row takes EF1FR. Under "irrigated_flooded" only irrigated rice takes EF1FR
# and rainfed rice falls back to EF1 (an upper-bound sensitivity for IPCC
# 2019 Vol 4 Ch 11 Table 11.1 footnote 7, "The EF1 should be used for upland
# rice", because rainfed lowland rice is flooded too; whep#1534).
.soil_n2o_flooded_rice <- function(x, rice, rice_ef_regime) {
  if (rice_ef_regime == "all_flooded" || !any(rice)) {
    return(rice)
  }
  if (!rlang::has_name(x, "water_regime")) {
    cli::cli_abort(
      c(
        "{.arg x} has {sum(rice)} rice row{?s} but no {.field water_regime}.",
        i = "{.code rice_ef_regime = \"irrigated_flooded\"} keeps EF1FR on
             irrigated rice and prices rainfed rice with EF1; build the
             balance at grid resolution with the rainfed/irrigated split, or
             supply {.field water_regime}."
      ),
      class = c("whep_missing_water_regime", "whep_absent_input")
    )
  }
  regime <- x$water_regime
  bad <- rice & !regime %in% c("rainfed", "irrigated")
  if (any(bad)) {
    cli::cli_abort(
      c(
        "{sum(bad)} rice row{?s} of {.arg x} {?has/have} no valid
         {.field water_regime}: {.val {unique(regime[bad])}}.",
        i = "Expected {.val rainfed} or {.val irrigated}."
      ),
      class = "whep_water_regime_value"
    )
  }
  rice & regime == "irrigated"
}

.soil_n2o_check_ipcc2019_cols <- function(x) {
  missing <- setdiff(c("n_input_t", "fert_type", "item_cbs_code"), names(x))
  if (length(missing) > 0L) {
    cli::cli_abort(
      c(
        "{.arg x} is missing required column{?s} {.field {missing}}.",
        i = "{.code method = \"ipcc2019\"} needs {.field n_input_t},
             {.field fert_type} to tell synthetic from other N and excreta,
             and {.field item_cbs_code} to find rice."
      ),
      class = "whep_soil_n2o_columns"
    )
  }
}

# The inputs Equation 11.1 prices directly. BNF has no direct factor since
# the 2006 Guidelines, and atmospheric deposition is an indirect source.
.soil_n2o_check_fert_type <- function(fert_type) {
  known <- c(
    "Synthetic",
    "Solid",
    "Liquid",
    "Human",
    "Recycling",
    "SOM",
    .n_excreta_fert_types()
  )
  bad <- unique(fert_type[is.na(fert_type) | !fert_type %in% known])
  if (length(bad) > 0L) {
    cli::cli_abort(
      c(
        "No IPCC 2019 direct N2O factor for {.field fert_type}
         {.val {bad}}.",
        i = "Expected one of {.val {known}}."
      ),
      class = "whep_soil_n2o_fert_type"
    )
  }
}

# ipcc2019_atl_med: reuse n2o_efs_disaggregated's two climate-level rows
# (Tier_1 for ATL, Med_average for MED) as the single source of truth for the
# flat 0.010/0.005 factors -- the same 0.010 documented as EF1 in
# build_crop_soil_n2o_extension(), not re-hardcoded here.
.soil_n2o_ipcc2019_atl_med <- function(x) {
  .n_check_climate(x)
  .nbl_check_cols(
    x,
    "n_input_t",
    "ipcc2019_atl_med",
    class = "whep_soil_n2o_columns"
  )
  ef_atl <- .n2o_disaggregated_row("Tier_1", "ATL")
  ef_med <- .n2o_disaggregated_row("Med_average", "MED")
  out <- .nbl_as_tibble(x)
  out$n2o_direct_n_t <- out$n_input_t *
    data.table::fifelse(out$climate == "ATL", ef_atl, ef_med)
  out$method_soil_n2o <- rep("ipcc2019_atl_med", nrow(out))
  out
}

.n2o_disaggregated_row <- function(.irrig_type, .climate) {
  tbl <- whep::n2o_efs_disaggregated
  tbl$ef[tbl$irrig_type == .irrig_type & tbl$climate == .climate]
}

# ipcc2006: flat IPCC 2006 Tier 1 defaults, keyed like aguilera but with no
# mf multiplier. Under rice_ef_regime = "irrigated_flooded", rainfed Flooded
# rows look up Rainfed (0.010) instead of Flooded (0.003).
.soil_n2o_ipcc2006 <- function(x, rice_ef_regime = "all_flooded") {
  .nbl_check_cols(
    x,
    c("n_input_t", "climate", "irrig_type"),
    "ipcc2006",
    class = "whep_soil_n2o_columns"
  )
  out <- .nbl_as_tibble(x)
  irrig_type <- out$irrig_type
  flooded <- irrig_type %in% "Flooded"
  flooded_kept <- .soil_n2o_flooded_rice(out, flooded, rice_ef_regime)
  reclassified <- flooded & !flooded_kept
  if (any(reclassified)) {
    irrig_type[reclassified] <- "Rainfed"
  }
  tbl <- whep::n2o_efs_ipcc2006
  ef <- .nblp_pair_lookup(
    irrig_type,
    out$climate,
    tbl$irrig_type,
    tbl$climate,
    tbl$ef
  )
  if (anyNA(ef)) {
    cli::cli_abort(c(
      "{.field n2o_efs_ipcc2006} has no direct N2O factor for a row.",
      i = "Check irrig_type/climate against whep::n2o_efs_ipcc2006."
    ))
  }
  out$n2o_direct_n_t <- out$n_input_t * ef
  out$method_soil_n2o <- data.table::fifelse(
    reclassified,
    "ipcc2006_ef1_rainfed_rice",
    "ipcc2006"
  )
  out
}

# ---- Private helpers: calculate_n_leaching -----------------------------

# ipcc_fracleach: FracLEACH-(H) of IPCC 2019 Section 11.2.2.2 (p. 11.25) and
# EF5 of Table 11.3 (p. 11.26), read from ipcc_2019_soil_n_ef. Dry land
# leaches only where it is irrigated, and every irrigated row is taken as
# non-drip, the upper bound, because no layer says which irrigation is drip.
# basis = "n_added" is IPCC 2019 Vol 4 Ch 11 Eq. 11.10 as defined: per kg of
# N added, n_input_for_n2o_t (the Eq. 11.1 set: synthetic, organic, grazing
# excreta, crop residue, SOM mineralisation; no BNF, no deposition), the
# basis WHEP's other FracLEACH sites use too (crop_soil_n2o_extension.R,
# livestock_manure.R). It is capped at the surplus to stay inside the mass
# balance; IPCC has no cap, so the rows where it binds say so (whep#1535).
# basis = "surplus" is the earlier form, kept as "fracleach_surplus".
.leaching_ipcc_fracleach <- function(x, basis) {
  .n_check_moisture_regime(x)
  wet <- x$moisture_regime == "wet"
  dry_irrigated <- .leaching_dry_irrigated(x)
  tbl <- .ipcc2019_soil_ef_table()
  f_wet <- .nblp_ipcc_ef(tbl, "FracLEACH_H", "wet")
  f_dry_irr <- .nblp_ipcc_ef(tbl, "FracLEACH_H", "dry_irrigated_non_drip")
  f_dry <- .nblp_ipcc_ef(tbl, "FracLEACH_H", "dry")
  ef5 <- .nblp_ipcc_ef(tbl, "EF5", "aggregated")
  cls <- ifelse(wet, 1L, ifelse(dry_irrigated, 2L, 3L))
  frac_leach <- c(f_wet, f_dry_irr, f_dry)[cls]
  dry_rainfed <- cls == 3L
  # FracLEACH 0 on dry rainfed land says the surplus does not leach, not that
  # it denitrifies: no method here estimates its fate, so it is booked as
  # retained in the profile and its denitrification is 0, a term not
  # estimated rather than a measured zero. Elsewhere the non-leached surplus
  # is denitrification, as in the Meisinger cascade, and nothing is retained.
  prefix <- if (basis == "n_added") "ipcc_fracleach" else "fracleach_surplus"
  if (basis == "n_added") {
    base <- .leaching_basis_n(x, basis)
    .nbl_check_cols(
      x,
      "n_surplus_t",
      prefix,
      class = "whep_leaching_columns"
    )
  } else {
    .nbl_check_cols(
      x,
      "n_surplus_t",
      prefix,
      class = "whep_leaching_columns"
    )
    base <- x$n_surplus_t
  }
  surplus <- x$n_surplus_t
  raw_no3 <- base * frac_leach
  no3 <- pmin(raw_no3, surplus)
  capped <- raw_no3 > surplus
  stamps <- paste0(
    prefix,
    c(
      "_wet",
      "_dry_irrigated",
      "_dry_rainfed_retained",
      "_wet_capped_surplus",
      "_dry_irrigated_capped_surplus",
      "_dry_rainfed_retained_capped_surplus"
    )
  )
  method <- stamps[cls + data.table::fifelse(capped, 3L, 0L)]
  retained <- data.table::fifelse(dry_rainfed, surplus - no3, 0)
  out <- .nbl_as_tibble(x)
  out$no3_n_t <- no3
  out$denitrification_n_t <- surplus - no3 - retained
  out$retained_profile_n_t <- retained
  out$n2o_indirect_no3_n_t <- no3 * ef5
  out$method_leaching <- method
  out
}

# The N that FracLEACH-(H) multiplies. The N added is an external quantity:
# read as zero it would leach nothing while surplus = leached + denitrified
# + retained still held, so it must be supplied.
.leaching_basis_n <- function(x, basis) {
  if (basis == "surplus") {
    return(x$n_surplus_t)
  }
  if (!rlang::has_name(x, "n_input_for_n2o_t")) {
    cli::cli_abort(
      c(
        "{.arg x} has no {.field n_input_for_n2o_t}.",
        i = "{.code method = \"ipcc_fracleach\"} applies FracLEACH-(H) to
             the N added (IPCC 2019 Eq. 11.10); supply it, or use
             {.code method = \"fracleach_surplus\"}."
      ),
      class = c("whep_missing_n_added", "whep_absent_input")
    )
  }
  n_na <- sum(is.na(x$n_input_for_n2o_t))
  if (n_na > 0L) {
    cli::cli_abort(
      "{n_na} row{?s} of {.arg x} {?has/have} no {.field n_input_for_n2o_t}.",
      class = c("whep_n_added_na", "whep_absent_input")
    )
  }
  x$n_input_for_n2o_t
}

# TRUE on the dry irrigated rows. A dry row must say which water regime it
# is: the two leach 0.24 and 0 of their surplus, so no default is defensible.
.leaching_dry_irrigated <- function(x) {
  dry <- x$moisture_regime == "dry"
  if (!any(dry)) {
    return(dry)
  }
  if (!rlang::has_name(x, "water_regime")) {
    cli::cli_abort(
      c(
        "{.arg x} has {sum(dry)} dry row{?s} but no {.field water_regime}.",
        i = "IPCC 2019 leaches dry land only where it is irrigated; build
             the balance at grid resolution with the rainfed/irrigated
             split, or supply {.field water_regime}."
      ),
      class = c("whep_missing_water_regime", "whep_absent_input")
    )
  }
  regime <- x$water_regime
  bad <- dry & !regime %in% c("rainfed", "irrigated")
  if (any(bad)) {
    cli::cli_abort(
      c(
        "{sum(bad)} dry row{?s} of {.arg x} {?has/have} no valid
         {.field water_regime}: {.val {unique(regime[bad])}}.",
        i = "Expected {.val rainfed} or {.val irrigated}."
      ),
      class = "whep_water_regime_value"
    )
  }
  dry & regime == "irrigated"
}

# meisinger_drainage: the transport-limited cascade. Per row, the surplus and
# the carried-in pool lose the topsoil denitrification share and the C:N
# attenuation; the transport factor moves part of the rest out of the root
# zone, where subsoil reduction acts on it, and the remainder is retained and
# carried into the key's next year.
.leaching_meisinger <- function(
  x,
  drainage_mm,
  options,
  carry_over_by,
  initial_retained_pool = NULL
) {
  drainage_mm <- .leaching_check_drainage(drainage_mm, nrow(x))
  .leaching_check_soil(x, options$transport)
  init_pool <- .leaching_check_initial_pool(
    initial_retained_pool,
    carry_over_by
  )
  .nbl_check_cols(
    x,
    c(
      "n_surplus_t",
      "fert_type",
      "climate",
      "irrig_cat",
      "land_use",
      "cn_input",
      "tillage",
      "som_share"
    ),
    "meisinger_drainage",
    class = "whep_leaching_columns"
  )
  out <- .nbl_as_tibble(x)
  rates <- .leaching_rates(out, drainage_mm, options)
  pool <- .leaching_thread_pool(
    out,
    rates,
    carry_over_by,
    options$initial_pool,
    init_pool = init_pool
  )
  flows <- .leaching_cascade(out$n_surplus_t, pool$carried_in, rates)
  ef5 <- .n_constant("ef5_no3_to_n2o")
  out$no3_n_t <- flows$leached
  out$denitrification_n_t <- flows$denitrified
  out$retained_profile_n_t <- flows$retained
  out$retained_carried_in_n_t <- pool$carried_in
  out$n2o_indirect_no3_n_t <- flows$leached * ef5
  out$method_leaching <- .leaching_stamp(options, rates$drained, pool)
  out
}

# Synthetic rows must supply tillage == "Tillage" (the Meisinger table's
# synthetic block has no No_tillage rows); manure rows always join
# Not_specified regardless of x$tillage, so their tillage value is never
# checked.
.leaching_check_tillage <- function(x, fert_cat) {
  bad <- fert_cat == "Synthetic" & (is.na(x$tillage) | x$tillage != "Tillage")
  if (any(bad)) {
    cli::cli_abort(c(
      "Synthetic-fertiliser rows require {.code tillage == \"Tillage\"}.",
      i = paste0(
        "meisinger_denitrification has no {.val No_tillage} rows for ",
        "{.val Synthetic}; {.val No_tillage} or missing tillage is ",
        "unsupported here."
      )
    ))
  }
}

.leaching_denit_share <- function(x, fert_cat, drainage_mm, none_class) {
  tillage_join <- data.table::fifelse(
    fert_cat == "Synthetic",
    as.character(x$tillage),
    "Not_specified"
  )
  som_content <- .bin_range(
    x$som_share,
    whep::som_ranges,
    "som_content",
    "som_min",
    "som_max"
  )
  # The top drainage bin is open: drainage at or beyond its tabulated 3,000 mm
  # upper bound is still Very_high rather than an unmatched row. The other
  # bins keep the source's strictly-open edges.
  drainage_bins <- whep::drainage_ranges
  s_max <- drainage_bins$s_max
  s_max[s_max == max(s_max)] <- Inf
  drainage_bins$s_max <- s_max
  drainage_rate <- .bin_range(
    drainage_mm,
    drainage_bins,
    "drainage_rate",
    "s_min",
    "s_max"
  )
  # Meisinger's None class (drainage below 0.1 mm/yr) denitrifies the whole
  # surplus in the literal table ("waterlogged"). Under "retention" it takes
  # the Very_low row's share, so what does not denitrify is retained or
  # stored rather than booked as denitrified.
  if (none_class != "waterlogged") {
    is_none <- !is.na(drainage_rate) & drainage_rate == "None"
    if (any(is_none)) {
      drainage_rate[is_none] <- "Very_low"
    }
  }
  tbl <- whep::meisinger_denitrification
  values <- .nblp_multi_lookup(
    list(fert_cat, tillage_join, som_content, drainage_rate, x$climate),
    list(
      tbl$fert_cat,
      tbl$tillage,
      tbl$som_content,
      tbl$drainage_rate,
      tbl$climate
    ),
    tbl$denit_share
  )
  .leaching_check_na(
    values,
    "meisinger_denitrification",
    "fert_cat/tillage/som_content/drainage_rate/climate"
  )
}

# meisinger_denitrification and subsoil_no3_reduction are lookup tables with
# real coverage gaps (e.g. fert_type "Recycling" is absent from
# subsoil_no3_reduction); an unmatched row must abort, not silently
# propagate NA through no3_n_t/denitrification_n_t/n2o_indirect_no3_n_t.
.leaching_check_na <- function(values, table_name, join_desc) {
  if (anyNA(values)) {
    cli::cli_abort(c(
      "{.field {table_name}} has no matching row for {sum(is.na(values))} \\
       row{?s} of {.arg x}.",
      i = "Check the {join_desc} combination against {.code whep::{table_name}}."
    ))
  }
  values
}

# Bin a numeric vector into a labelled class via the source's strictly-open
# min < v < max filter: a value on a shared bin edge or
# outside the covered range matches no bin and returns NA (the source drops
# such rows), rather than being pulled into an adjacent or ceiling bin.
# The first matching bin in table order wins, as the per-value filter did:
# the bins are visited last to first, each overwriting the ones after it.
.bin_range <- function(values, ranges, label_col, min_col, max_col) {
  n <- length(values)
  labels <- rep(NA_character_, n)
  if (n == 0L || nrow(ranges) == 0L) {
    return(labels)
  }
  lo <- ranges[[min_col]]
  hi <- ranges[[max_col]]
  lab <- as.character(ranges[[label_col]])
  valid <- !is.na(values)
  for (i in rev(seq_len(nrow(ranges)))) {
    hit <- valid & values > lo[[i]] & values < hi[[i]]
    if (any(hit)) {
      labels[hit] <- lab[[i]]
    }
  }
  labels
}

.leaching_a_cn <- function(x) {
  min_cn <- .n_constant("a_cn_min_cn")
  max_a_cn <- .n_constant("a_cn_max")
  span_other <- .n_constant("a_cn_span_other")
  span_def <- .n_constant("a_cn_span")
  span <- data.table::fifelse(
    !is.na(x$land_use) & x$land_use == "Other",
    span_other,
    span_def
  )
  cn <- x$cn_input
  na_cn <- is.na(cn)
  if (any(na_cn)) {
    cn[na_cn] <- min_cn
  }
  pmin(max_a_cn, pmax(0, (cn - min_cn) / span))
}

.leaching_no3_red <- function(x) {
  ft <- .human_legacy_fert_type(x$fert_type) |>
    .leaching_subsoil_excreta()
  tbl <- whep::subsoil_no3_reduction
  values <- .nblp_multi_lookup(
    list(ft, x$climate, x$irrig_cat),
    list(tbl$fert_type, tbl$climate, tbl$irrig_cat),
    tbl$no3_red
  )
  .leaching_check_na(
    values,
    "subsoil_no3_reduction",
    "fert_type/climate/irrig_cat"
  )
}

# build_n_inputs() pools a cell's excreta into one "Excreta" row, its species
# mix carried beside it; subsoil_no3_reduction keys excreta by species
# (Excreta_cattle_monog, Excreta_other). Both species rows hold the same
# reduction in every climate and irrigation class, so the pooled row reads
# them; were the two ever to differ, the pooled row would have no single
# value, and it aborts instead.
.leaching_subsoil_excreta <- function(
  fert_type,
  table = whep::subsoil_no3_reduction
) {
  is_ex <- !is.na(fert_type) & fert_type == "Excreta"
  if (!any(is_ex)) {
    return(fert_type)
  }
  sp_idx <- which(
    table$fert_type %in% c("Excreta_cattle_monog", "Excreta_other")
  )
  if (length(sp_idx) == 0L) {
    cli::cli_abort(
      c(
        "{.code subsoil_no3_reduction} gives the excreta species different
         reductions, so pooled {.val Excreta} rows have no single value.",
        i = "Split the excreta rows by species before leaching."
      ),
      class = "whep_leaching_excreta_species"
    )
  }
  grp <- paste0(table$climate[sp_idx], "\r", table$irrig_cat[sp_idx])
  vals <- table$no3_red[sp_idx]
  first_val <- vals[match(grp, grp)]
  differs <- !((vals == first_val) | (is.na(vals) & is.na(first_val)))
  if (any(differs)) {
    cli::cli_abort(
      c(
        "{.code subsoil_no3_reduction} gives the excreta species different
         reductions, so pooled {.val Excreta} rows have no single value.",
        i = "Split the excreta rows by species before leaching."
      ),
      class = "whep_leaching_excreta_species"
    )
  }
  fert_type[is_ex] <- "Excreta_cattle_monog"
  fert_type
}

# ---- Private helpers: Meisinger transport and carry-over -----------------

# Drainage is the transport driver, so a row without it has no partition. A
# drainage at or below water_flux_floor_mm (-0.1 mm, assumed, unverified; see
# n_attenuation_constants) is outside the method: the lowest Meisinger bin
# (None) starts there, a test keeps the two equal. A single value applies to
# every row.
.leaching_check_drainage <- function(drainage_mm, n) {
  if (is.null(drainage_mm) || anyNA(drainage_mm)) {
    cli::cli_abort(
      c(
        "{.code meisinger_drainage} needs an annual drainage on every row.",
        i = "{.arg drainage_mm} is absent or missing on
             {sum(is.na(drainage_mm))} row{?s}; supply it as a vector aligned
             to {.arg x} or as the name of a column of {.arg x}."
      ),
      class = c("whep_missing_leaching_driver", "whep_absent_input")
    )
  }
  drainage <- vctrs::vec_recycle(drainage_mm, n, x_arg = "drainage_mm")
  floor_mm <- .n_constant("water_flux_floor_mm")
  bad_dr <- !is.finite(drainage) | drainage <= floor_mm
  if (any(bad_dr)) {
    cli::cli_abort(
      c(
        "{sum(bad_dr)} drainage value{?s} {?is/are} non-finite or at or below
         {floor_mm} mm, outside every Meisinger drainage class.",
        i = "Range: {.val {range(drainage)}} mm."
      ),
      class = "whep_leaching_driver_value"
    )
  }
  drainage
}

# A transport without its soil columns has no defensible value, so an absent
# column or a missing value aborts here instead of becoming a zero transport.
.leaching_check_soil <- function(x, transport) {
  needed <- switch(
    transport,
    swat_mixing = ,
    swat_uniform = c("root_depth_cm", "soil_porosity"),
    burns = c("root_depth_cm", "soil_field_capacity"),
    unlimited = character()
  )
  present <- needed[rlang::has_name(x, needed)]
  with_na <- present[purrr::map_lgl(present, \(col) anyNA(x[[col]]))]
  missing <- c(setdiff(needed, present), with_na)
  if (length(missing) > 0L) {
    cli::cli_abort(
      c(
        "The {.val {transport}} transport reads {.field {missing}}, absent
         from {.arg x} or missing on some row.",
        i = "Supply {.field {needed}} with the leaching drivers."
      ),
      class = c("whep_missing_leaching_driver", "whep_absent_input")
    )
  }
  bad <- needed[purrr::map_lgl(needed, \(col) {
    values <- x[[col]]
    any(switch(
      col,
      root_depth_cm = !is.finite(values) | values <= 0,
      soil_porosity = !is.finite(values) | values <= 0 | values > 1,
      soil_field_capacity = !is.finite(values) | values <= 0 | values > 1
    ))
  })]
  if (length(bad) > 0L) {
    cli::cli_abort(
      c(
        "{.field {bad}} {?holds/hold} a value outside its physical range.",
        i = "{.field root_depth_cm} must be positive and
             {.field soil_porosity} and {.field soil_field_capacity} in
             (0, 1]."
      ),
      class = "whep_leaching_driver_value"
    )
  }
  invisible(x)
}

# The per-row shares of the cascade: topsoil denitrification `denit_share`,
# C:N attenuation `a_cn`, subsoil reduction `no3_red`, transport factor
# `transport`, and whether the row drains at all.
.leaching_rates <- function(x, drainage_mm, options) {
  drained <- drainage_mm > 0
  c(
    .leaching_rates_meisinger(x, drainage_mm, options),
    list(
      drained = drained,
      a_cn = .leaching_a_cn(x),
      no3_red = .leaching_no3_red(x)
    )
  )
}

.leaching_rates_meisinger <- function(x, drainage_mm, options) {
  fert_cat <- data.table::fifelse(
    !is.na(x$fert_type) & x$fert_type == "Synthetic",
    "Synthetic",
    "Manure"
  )
  .leaching_check_tillage(x, fert_cat)
  c(
    list(
      denit_share = .leaching_denit_share(
        x,
        fert_cat,
        drainage_mm,
        options$none_class
      )
    ),
    .leaching_transport(x, drainage_mm, options$transport)
  )
}

# The transport factors of a row: `transport` for the nitrate already in the
# profile when the year drains (the carried pool), `transport_new` for the
# year's surplus. They differ only under "swat_uniform", where the surplus
# arrives with the drainage instead of before it.
.leaching_transport <- function(x, drainage_mm, transport) {
  pulse <- switch(
    transport,
    swat_mixing = ,
    swat_uniform = .leaching_f_swat(
      drainage_mm,
      x$soil_porosity,
      x$root_depth_cm
    ),
    burns = .leaching_f_burns(
      drainage_mm,
      x$soil_field_capacity,
      x$root_depth_cm
    ),
    unlimited = data.table::fifelse(drainage_mm > 0, 1, 0)
  )
  new <- if (transport == "swat_uniform") {
    .leaching_f_swat_uniform(drainage_mm, x$soil_porosity, x$root_depth_cm)
  } else {
    pulse
  }
  list(transport = pulse, transport_new = new)
}

# SWAT 2009 well-mixed layer (Neitsch et al. 2011, TR-406, eqs. 4:2.1.2 to
# 4:2.1.8, pp. 269-270): the percolate mixes with the mobile water, the
# (1 - theta_e) share of the layer's saturated water content (porosity x
# depth, mm), and carries 1 - exp(-percolate / mobile water) of its nitrate.
# theta_e is the ANION_EXCL default 0.5 (SWAT Input/Output File
# Documentation, Version 2012, ch. 22, p. 304). No drainage, no transport.
# The source equation is daily; for nitrate present before the year drains
# and no other exit, the daily shares compound exactly to this form on the
# year's total drainage (tested in test_n_balance_losses.R).
.leaching_f_swat <- function(drainage_mm, soil_porosity, root_depth_cm) {
  mobile_mm <- .leaching_mobile_mm(soil_porosity, root_depth_cm)
  data.table::fifelse(drainage_mm > 0, 1 - exp(-drainage_mm / mobile_mm), 0)
}

# The same daily SWAT equation for nitrate that arrives in proportion to the
# drainage instead of before it: the pool p obeys dp/dD = 1/D - p/M, so the
# year's leached share is 1 - (1 - exp(-D/M)) / (D/M). This is the source
# equation integrated under a stated input timing, not a new coefficient.
# expm1() keeps small D/M exact; D/M below 1e-8 leaches D/(2M) to first
# order, which also avoids 0 / 0.
.leaching_f_swat_uniform <- function(
  drainage_mm,
  soil_porosity,
  root_depth_cm
) {
  ratio <- pmax(drainage_mm, 0) /
    .leaching_mobile_mm(soil_porosity, root_depth_cm)
  data.table::fcase(
    drainage_mm <= 0 ,
                   0 ,
    ratio < 1e-8     ,
    ratio / 2        ,
    default = 1 + expm1(-ratio) / ratio
  )
}

.leaching_mobile_mm <- function(soil_porosity, root_depth_cm) {
  theta_e <- .n_constant("swat_anion_exclusion")
  (1 - theta_e) * soil_porosity * root_depth_cm * 10
}

# Burns (1976, J. Agric. Sci. 86:305-313, doi:10.1017/S0021859600054769),
# solute incorporated uniformly through the root zone: the share displaced
# below depth h (cm) by P cm of drainage through soil of volumetric field
# capacity theta_fc is (P / (P + theta_fc))^(h / 2). No drainage, no
# transport.
.leaching_f_burns <- function(drainage_mm, soil_field_capacity, root_depth_cm) {
  drainage_cm <- drainage_mm / 10
  displaced <- (drainage_cm /
    (drainage_cm + soil_field_capacity))^(root_depth_cm / 2)
  data.table::fifelse(drainage_mm > 0, displaced, 0)
}

# One year of the cascade. Where the row drains, the carried pool joins the
# surplus; where it does not, the pool is held as deep vadose storage
# (Walvoord et al. 2003, doi:10.1126/science.1086435; Ascott et al. 2017,
# doi:10.1038/s41467-017-01321-w): neither denitrified nor leached that year,
# it stays retained. Denitrification is the residual of every sink.
.leaching_cascade <- function(surplus, carried_in, rates) {
  kept <- (1 - rates$denit_share) * (1 - rates$a_cn)
  new <- surplus * kept
  drained <- rates$drained
  pool <- data.table::fifelse(drained, carried_in, 0) * kept
  moved <- new * rates$transport_new + pool * rates$transport
  leached <- moved * (1 - rates$no3_red)
  held <- data.table::fifelse(drained, 0, carried_in)
  retained <- new + pool - moved + held
  list(
    leached = leached,
    retained = retained,
    denitrified = surplus + carried_in - leached - retained
  )
}

# The pool a key starts with: the steady state of its first year's fluxes,
# pool = S k (1 - f_new) / (1 - k (1 - f)), with k = (1 - d) (1 - a_cn) the
# share that escapes the year's sinks, f_new the surplus's transport and f
# the pool's (equal except under "swat_uniform", when this is S r / (1 - r)
# with r = k (1 - f)). Every meisinger_denitrification share is at least
# 0.02, so k (1 - f) < 1 on a drained row. A store with no exit (no
# drainage) has no finite steady state and starts at 0, as does every key
# under initial_pool = "zero".
.leaching_steady_pool <- function(surplus, rates, initial_pool) {
  if (initial_pool != "steady_state") {
    return(numeric(length(surplus)))
  }
  kept <- (1 - rates$denit_share) * (1 - rates$a_cn)
  steady <- surplus *
    kept *
    (1 - rates$transport_new) /
    (1 - kept * (1 - rates$transport))
  data.table::fifelse(rates$drained, steady, 0)
}

# Validate an externally supplied initial retained-nitrate pool at Boundary 1:
# data frame keyed uniquely by carry_over_by with finite non-negative values in
# retained_profile_n_t (preferred when both exist) or retained_carried_in_n_t.
.leaching_check_initial_pool <- function(initial_retained_pool, carry_over_by) {
  if (is.null(initial_retained_pool)) {
    return(NULL)
  }
  if (!is.data.frame(initial_retained_pool)) {
    cli::cli_abort(
      "{.arg initial_retained_pool} must be a data frame or tibble, not
       {.obj_type_friendly {initial_retained_pool}}.",
      class = "whep_leaching_initial_pool"
    )
  }
  if (!is.character(carry_over_by) || length(carry_over_by) == 0L) {
    cli::cli_abort(
      c(
        "{.arg initial_retained_pool} requires {.arg carry_over_by}.",
        i = "Supply {.arg carry_over_by} naming the key columns that match
             {.arg initial_retained_pool} to {.arg x}."
      ),
      class = "whep_leaching_initial_pool"
    )
  }
  missing_keys <- setdiff(carry_over_by, names(initial_retained_pool))
  if (length(missing_keys) > 0L) {
    cli::cli_abort(
      c(
        "{.arg initial_retained_pool} is missing key column{?s}
         {.field {missing_keys}}.",
        i = "It must carry every column of {.arg carry_over_by}:
             {.field {carry_over_by}}."
      ),
      class = "whep_leaching_initial_pool"
    )
  }
  val_col <- .leaching_initial_pool_col(initial_retained_pool)
  values <- initial_retained_pool[[val_col]]
  if (!is.numeric(values)) {
    cli::cli_abort(
      "{.field {val_col}} in {.arg initial_retained_pool} must be numeric, not
       {.obj_type_friendly {values}}.",
      class = "whep_leaching_initial_pool"
    )
  }
  if (any(!is.finite(values)) || any(values < 0)) {
    cli::cli_abort(
      c(
        "{.field {val_col}} in {.arg initial_retained_pool} must hold finite
         non-negative numeric values.",
        x = "{sum(!is.finite(values))} non-finite and
             {sum(is.finite(values) & values < 0)} negative value{?s}."
      ),
      class = "whep_leaching_initial_pool"
    )
  }
  pool <- .nbl_as_tibble(initial_retained_pool)
  keys <- pool[carry_over_by]
  if (vctrs::vec_duplicate_any(keys)) {
    cli::cli_abort(
      c(
        "{.arg initial_retained_pool} must hold at most one row per
         {.field {carry_over_by}} key.",
        x = "{sum(vctrs::vec_duplicate_detect(keys))} row{?s} share a key."
      ),
      class = "whep_leaching_initial_pool"
    )
  }
  .nbl_as_tibble(keys) |>
    dplyr::mutate(retained_profile_n_t = as.double(values))
}

.leaching_initial_pool_col <- function(pool) {
  if (rlang::has_name(pool, "retained_profile_n_t")) {
    return("retained_profile_n_t")
  }
  if (rlang::has_name(pool, "retained_carried_in_n_t")) {
    return("retained_carried_in_n_t")
  }
  cli::cli_abort(
    c(
      "{.arg initial_retained_pool} must carry {.field retained_profile_n_t}
       or {.field retained_carried_in_n_t}.",
      i = "Found columns: {.field {names(pool)}}."
    ),
    class = "whep_leaching_initial_pool"
  )
}

# Seed state$pool per key_id from a validated initial_retained_pool table.
.leaching_seed_pool <- function(x, carry_over_by, key_id, init_pool) {
  n_keys <- max(key_id, 0L)
  seeded <- rep(NA_real_, n_keys)
  if (is.null(init_pool) || n_keys == 0L || nrow(init_pool) == 0L) {
    return(seeded)
  }
  first_idx <- match(seq_len(n_keys), key_id)
  x_keys <- .nbl_as_tibble(x)[carry_over_by]
  hit <- tryCatch(
    vctrs::vec_match(
      vctrs::vec_slice(x_keys, first_idx),
      init_pool[carry_over_by]
    ),
    vctrs_error_incompatible_type = function(e) {
      cli::cli_abort(
        c(
          "{.arg initial_retained_pool} key columns are incompatible with
           {.arg x}.",
          x = conditionMessage(e)
        ),
        class = "whep_leaching_initial_pool"
      )
    }
  )
  matched <- !is.na(hit)
  if (any(matched)) {
    seeded[matched] <- init_pool$retained_profile_n_t[hit[matched]]
  }
  seeded
}

# Each row's carried-in pool, its pool field and whether its pool waits on an
# absent key. Without `carry_over_by` every row is a first year.
.leaching_thread_pool <- function(
  x,
  rates,
  carry_over_by,
  initial_pool,
  init_pool = NULL
) {
  steady <- .leaching_steady_pool(x$n_surplus_t, rates, initial_pool)
  n <- nrow(x)
  if (is.null(carry_over_by)) {
    return(list(
      carried_in = steady,
      field = .leaching_pool_field(rep(TRUE, n), rates$drained, initial_pool),
      held = rep(FALSE, n)
    ))
  }
  key_id <- .leaching_carry_key(x, carry_over_by)
  if (n == 0L) {
    return(list(
      carried_in = double(),
      field = character(),
      held = logical()
    ))
  }
  init_vec <- .leaching_seed_pool(x, carry_over_by, key_id, init_pool)
  years <- sort(unique(x$year))
  if (length(years) == 1L) {
    pooled <- init_vec[key_id]
    first <- is.na(pooled)
    carried_in <- data.table::fifelse(first, steady, pooled)
    return(list(
      carried_in = carried_in,
      field = .leaching_pool_field(first, rates$drained, initial_pool),
      held = rep(FALSE, n)
    ))
  }
  kept <- (1 - rates$denit_share) * (1 - rates$a_cn)
  surplus <- x$n_surplus_t
  drained <- rates$drained
  tr <- rates$transport
  tr_new <- rates$transport_new
  new_all <- surplus * kept
  pool <- init_vec
  carried_in <- rep(NA_real_, n)
  first <- rep(FALSE, n)
  yr_idx <- match(x$year, years)
  by_year <- split(seq_len(n), yr_idx)
  for (rows in by_year) {
    ids <- key_id[rows]
    pooled <- pool[ids]
    is_first <- is.na(pooled)
    c_in <- data.table::fifelse(is_first, steady[rows], pooled)
    dr <- drained[rows]
    p_cur <- data.table::fifelse(dr, c_in, 0) * kept[rows]
    n_cur <- new_all[rows]
    moved <- n_cur * tr_new[rows] + p_cur * tr[rows]
    held <- data.table::fifelse(dr, 0, c_in)
    pool[ids] <- n_cur + p_cur - moved + held
    carried_in[rows] <- c_in
    first[rows] <- is_first
  }
  list(
    carried_in = carried_in,
    field = .leaching_pool_field(first, drained, initial_pool),
    held = .leaching_held_rows(key_id, x$year)
  )
}

# The key of every row across years, refusing a key that is absent, has a
# missing year, or occurs twice in one year (two rows would race for one
# pool).
.leaching_carry_key <- function(x, carry_over_by) {
  invalid_arg <- !is.character(carry_over_by) ||
    length(carry_over_by) == 0L ||
    anyNA(carry_over_by)
  needed <- if (invalid_arg) "year" else c(carry_over_by, "year")
  absent <- needed[!rlang::has_name(x, needed)]
  if (invalid_arg || length(absent) > 0L) {
    cli::cli_abort(
      c(
        "{.arg carry_over_by} must be a non-empty character vector naming
         columns of {.arg x}, which must also carry {.field year}.",
        x = if (length(absent) > 0L) "Absent: {.field {absent}}."
      ),
      class = "whep_leaching_carry_key"
    )
  }
  n <- nrow(x)
  if (n == 0L) {
    return(integer())
  }
  kdt <- data.table::setDT(as.list(x)[carry_over_by])
  key_id <- data.table::frankv(
    kdt,
    cols = carry_over_by,
    ties.method = "dense",
    na.last = TRUE
  )
  yr <- x$year
  has_na_yr <- anyNA(yr)
  has_dup <- FALSE
  if (!has_na_yr) {
    u_yr <- unique(yr)
    stride <- as.double(length(u_yr) + 1L)
    if (as.double(max(key_id)) * stride < 4.5e15) {
      has_dup <- anyDuplicated(as.double(key_id) * stride + match(yr, u_yr)) >
        0L
    } else {
      has_dup <- vctrs::vec_duplicate_any(
        tibble::tibble(key_id = key_id, year = yr)
      )
    }
  }
  if (has_na_yr || has_dup) {
    key_year <- tibble::tibble(key_id = key_id, year = yr)
    cli::cli_abort(
      c(
        "Each {.field {carry_over_by}} key needs one row per {.field year},
         with no missing year.",
        x = "{sum(vctrs::vec_duplicate_detect(key_year))} row{?s} share a
             key and a year; {sum(is.na(yr))} {?has/have} no year."
      ),
      class = "whep_leaching_carry_key"
    )
  }
  key_id
}

# TRUE on a key's row when the next year of the run lacks that key: its pool
# waits on the key instead of entering a cascade that year.
.leaching_held_rows <- function(key_id, year) {
  years <- sort(unique(year))
  ny <- length(years)
  if (ny <= 1L || length(key_id) == 0L) {
    return(rep(FALSE, length(key_id)))
  }
  yr_idx <- match(year, years)
  has_next <- yr_idx < ny
  stride <- as.double(ny + 2L)
  if (as.double(max(key_id)) * stride < 4.5e15) {
    cur <- as.double(key_id) * stride + yr_idx
    nxt <- as.double(key_id) * stride + (yr_idx + 1L)
    present <- !is.na(match(nxt, cur))
    return(has_next & !present)
  }
  next_year <- years[yr_idx + 1L]
  present <- vctrs::vec_in(
    tibble::tibble(key_id = key_id, year = next_year),
    tibble::tibble(key_id = key_id, year = year)
  )
  !is.na(next_year) & !present
}

.leaching_pool_field <- function(first, drained, initial_pool) {
  init_lbl <- paste0("initial_pool_", initial_pool)
  data.table::fifelse(
    !first,
    "carried_pool",
    data.table::fifelse(!drained, "initial_vadose_zero", init_lbl)
  )
}

# method_leaching fields joined by ";": method, transport, None-class rule,
# pool field, then the optional vadose_storage and pool_held_absent_key.
.leaching_stamp <- function(options, drained, pool) {
  if (length(drained) == 0L) {
    return(character())
  }
  base <- paste(
    c(
      "meisinger_drainage",
      options$transport,
      paste0("none_", options$none_class)
    ),
    collapse = ";"
  )
  u_f <- unique(pool$field)
  f_idx <- match(pool$field, u_f)
  bits <- data.table::fifelse(drained, 0L, 1L) +
    data.table::fifelse(pool$held, 2L, 0L)
  suffixes <- c(
    "",
    ";vadose_storage",
    ";pool_held_absent_key",
    ";vadose_storage;pool_held_absent_key"
  )
  tbl <- as.vector(outer(paste0(base, ";", u_f), suffixes, paste0))
  tbl[bits * length(u_f) + f_idx]
}

# ---- Private helpers: IMAGE-GNM root-zone leaching -----------------------

# image_gnm: Beusen et al. (2015), Geosci. Model Dev. 8:4045-4067, eqs. 8-14
# (pp. 4051-4052) and Table 2 (p. 4053). Surface runoff carries off a share of
# the year's inputs (eq. 9); the budget left leaches in the share f_leach
# (eq. 10) and the rest denitrifies (f_den = 1 - f_leach). Eroded soil N
# (eq. 8) is reported but, as in the authors' code, taken from no budget.
# Grassland and natural land without water hold their surplus as inactive N
# (.gnm_nowater()), booked as retained_profile_n_t. IMAGE-GNM keeps no
# root-zone nitrate from one year to the next, so the carried-in pool is a
# structural zero of the method, not an estimate.
.leaching_image_gnm <- function(x) {
  .gnm_check_drivers(x)
  n <- nrow(x)
  factors <- .gnm_factors(x)
  nowater <- .gnm_nowater(x)
  runoff <- .gnm_surface_runoff(x, nowater)
  surplus <- x$n_surplus_t
  # Eq. 10 with a runoff above the surplus, or with a negative surplus, is
  # negative; the authors' code floors the remaining balance at 0
  # (n_surface_runoff.py lines 106, 122 and 136): nothing leaches or
  # denitrifies, and the row books max(surplus, runoff). A row without water
  # has no budget left: its surplus, floored at 0 the same way, is inactive.
  budget <- data.table::fifelse(nowater, 0, pmax(0, surplus - runoff))
  leached <- factors$f_leach * budget
  denitrified <- (1 - factors$f_leach) * budget
  inactive <- data.table::fifelse(nowater, pmax(0, surplus), 0)
  ef5 <- .n_constant("ef5_no3_to_n2o")
  out <- .nbl_as_tibble(x)
  out$surface_runoff_n_t <- runoff
  out$erosion_n_t <- .gnm_erosion(x)
  out$no3_n_t <- leached
  out$denitrification_n_t <- denitrified
  out$retained_profile_n_t <- inactive
  out$retained_carried_in_n_t <- rep(0, n)
  out$n2o_indirect_no3_n_t <- leached * ef5
  out$method_leaching <- .gnm_row_stamp(factors, nowater, surplus, runoff)
  out
}

# The authors' n_nowater.py (lines 31-46), which N-model.py runs before
# surface runoff and denitrification (lines 210-214): where the net
# precipitation is below minimal_soil_infiltration (3 mm/yr), the grassland
# and natural balances are set to 0 and booked as inactive N, because no
# water transports them. Cropland is left alone: "for arable land it is
# assumed that there is always enough water" (line 19). The test is on the
# total runoff before .gnm_excess_water() sets it to 0.
.gnm_nowater <- function(x) {
  x$land_use != "Cropland" &
    x$runoff_mm < .n_constant("image_gnm_min_runoff_mm")
}

# method_leaching per row: the eq. 11-14 fields of .gnm_factors() on rows
# that reach the root zone, nowater_inactive_n on rows that do not, then the
# floors of the budget. A row without water has no budget for its runoff to
# exceed.
.gnm_row_stamp <- function(factors, nowater, surplus, runoff) {
  n <- length(nowater)
  if (n == 0L) {
    return(character())
  }
  base_code <- data.table::fifelse(
    nowater,
    factors$nowater_code,
    factors$stamp_code
  )
  neg <- surplus < 0
  exc <- !nowater & runoff > pmax(surplus, 0)
  tail_code <- data.table::fifelse(neg, 1L, 0L) +
    data.table::fifelse(exc, 2L, 0L)
  base_tbl <- factors$stamp_tbl
  tail_tbl <- c(
    "",
    ";negative_surplus_budget_0",
    ";surface_runoff_exceeds_budget",
    ";negative_surplus_budget_0;surface_runoff_exceeds_budget"
  )
  full_tbl <- as.vector(outer(base_tbl, tail_tbl, paste0))
  full_tbl[tail_code * length(base_tbl) + base_code]
}

# Beusen et al. (2015) eq. 9 (p. 4052): N_sro,rec = f_cal f_qsro N_inp, with
# f_qsro = f_qsro(slope) f_qsro(texture) f_qsro(landuse) (eq. 3, p. 4049).
# The slope and texture product is the authors' 0.5-degree layer
# (surface_runoff_fraction); the land-use factor is Table 3's (p. 4056).
# N_inp as the authors' code takes it (n_surface_runoff.py): the input net
# of ammonia on crops and grassland, floored at 0 (lines 57-58, 96 and 112),
# and the balance on natural vegetation, floored at 0 (line 128). The code
# reads that input as balance + uptake (line 96), and n_nowater.py has set
# the balance of a dry grassland or natural row to 0 first, so there
# grassland runs off a share of its uptake alone, the input net of ammonia
# less the surplus (the balance this method reads), and natural land runs
# off nothing.
.gnm_surface_runoff <- function(x, nowater) {
  natural <- x$land_use == "Natural"
  n_net <- x$n_input_std_t - x$nh3_n_t
  surplus <- x$n_surplus_t
  n_inp <- data.table::fcase(
    nowater & natural        ,
                           0 ,
    nowater                  ,
    pmax(0, n_net - surplus) ,
    natural                  ,
    pmax(0, surplus)         ,
    default = pmax(0, n_net)
  )
  .n_constant("image_gnm_runoff_calibration") *
    .gnm_runoff_factor(x$land_use, "runoff_land_use") *
    x$surface_runoff_fraction *
    n_inp
}

# N_sro,mem of eq. 8 (p. 4052), the N of eroded soil, as the authors' code
# computes it (n_erosion.py): erodibility = slope factor x texture factor
# (lines 47-55), soil loss = erodibility x the land use's loss per km2 x the
# area (lines 88-116), and N = topsoil organic carbon x soil loss / C:N
# (lines 120-135). area_ha / 100 is the area in km2; the soil loss is in
# tonnes, so N is in tonnes.
.gnm_erosion <- function(x) {
  soil_loss_t <- .gnm_erodibility(x) *
    .gnm_runoff_factor(x$land_use, "soil_loss") *
    x$area_ha /
    100
  soil_loss_t *
    x$soil_organic_carbon_pct /
    100 /
    .gnm_runoff_factor(x$land_use, "erosion_cn")
}

# The authors' erodibility (n_erosion.py lines 47-55): the slope factor
# a + b / (1 + exp(c - d S / 1000)) of the median slope S in m/km (S / 1000
# in m/m), times the texture factor of texture_erosion.vat.
.gnm_erodibility <- function(x) {
  slope_m_per_m <- x$slope_m_per_km / 1000
  slope_factor <- .n_constant("image_gnm_erosion_slope_offset") +
    .n_constant("image_gnm_erosion_slope_range") /
      (1 +
        exp(
          .n_constant("image_gnm_erosion_slope_intercept") -
            .n_constant("image_gnm_erosion_slope_rate") * slope_m_per_m
        ))
  slope_factor *
    .gnm_runoff_factor(x$soil_texture_class, "erosion_texture")
}

# One factor of image_gnm_runoff_factors per label. A label the table does
# not hold aborts rather than take a factor the source never gave it (the
# authors' texture_erosion.vat gives its undefined class 0 a factor of 1,
# which would read as a measured soil).
.gnm_runoff_factor <- function(labels, factor) {
  tbl <- whep::image_gnm_runoff_factors
  idx <- which(tbl$factor == factor)
  cls <- tbl$class[idx]
  vals <- tbl$value[idx]
  hit <- match(labels, cls)
  if (anyNA(hit)) {
    cli::cli_abort(
      c(
        "{sum(is.na(hit))} row{?s} carr{?ies/y} a {factor} class that
         {.code image_gnm_runoff_factors} does not hold:
         {.val {unique(labels[is.na(hit)])}}.",
        i = "Expected one of {.val {cls}}."
      ),
      class = "whep_leaching_class_value"
    )
  }
  vals[hit]
}

# Eqs. 11-14 per row: f_leach = [1 - min(f_climate + f_text + f_drain +
# f_soc, 1)] f_landuse, f_climate = f_K T_r, with the stamp fields of the
# bounds that held a factor. Two bounds come from the authors' model code
# (N_model/trunk/tools/n_soil_denitrification.py), which governs where the
# paper is silent or ambiguous: f_K at most 1 (line 97) and, on cropland,
# T_r at most 1 year (lines 377-378, "the residence time of the water is
# maximal 1 year (for example irrigation)"); the printed sentence (p. 4052)
# reads as a floor of 1 year on dry agricultural land instead.
.gnm_factors <- function(x) {
  f_landuse <- .gnm_class_factor(x$land_use, "land_use")
  cropland <- x$land_use == "Cropland"
  f_k_eq13 <- .gnm_f_k(x$temp_c_annual_mean)
  f_k <- pmin(f_k_eq13, .n_constant("image_gnm_max_temperature_effect"))
  water <- .gnm_excess_water(x)
  residence <- .gnm_residence_years(x, water$q_eff)
  crop_cap <- .n_constant("image_gnm_crop_max_residence_yr")
  t_r <- data.table::fifelse(cropland, pmin(residence, crop_cap), residence)
  f_climate <- f_k * t_r
  f_sum <- f_climate +
    .gnm_class_factor(x$soil_texture_class, "texture") +
    .gnm_class_factor(x$soil_drainage_class, "drainage") +
    .gnm_soc_factor(x$soil_organic_carbon_pct)
  b0 <- data.table::fifelse(water$cut, 1L, 0L)
  b1 <- data.table::fifelse(water$q_eff == 0, 2L, 0L)
  b2 <- data.table::fifelse(cropland & residence > crop_cap, 4L, 0L)
  b3 <- data.table::fifelse(f_k_eq13 > f_k, 8L, 0L)
  stamp_tbl <- .nblp_gnm_stamp_tbl()
  list(
    f_leach = (1 - pmin(f_sum, 1)) * f_landuse,
    stamp_code = 1L + b0 + b1 + b2 + b3,
    nowater_code = 17L + b0,
    stamp_tbl = stamp_tbl
  )
}

# Beusen et al. (2015) eq. 5 (p. 4049): the excess water flow is the total
# runoff surface runoff does not carry off. As the authors' code computes it
# (n_soil_denitrification.py lines 356, 376 and 399), q_eff = (1 -
# f_qsro(landuse) f_qsro) q_tot, with the land-use factor of eq. 3 that also
# scales eq. 9 (image_gnm_runoff_factors, "runoff_land_use"). q_tot is the
# year's total runoff runoff_mm (LPJmL mrunoff.nc, which holds the
# groundwater outflow the deep seepage feeds, as the authors' pnet, the
# hydrology model's total runoff, does). Below 3 mm/yr the authors' code
# takes no water through the root zone (lines 341-344,
# minimal_soil_infiltration = 3.0 mm/yr in parameters_history_100.ini line
# 204), so q_tot is 0 there; this reaches cropland only, because grassland
# and natural rows below it are inactive (.gnm_nowater()). `cut` marks the
# rows the rule changed (a non-zero runoff below the threshold, including
# LPJmL's float residues just below 0).
.gnm_excess_water <- function(x) {
  q_tot <- x$runoff_mm
  below <- q_tot < .n_constant("image_gnm_min_runoff_mm")
  q_use <- data.table::fifelse(below, 0, q_tot)
  split <- .gnm_runoff_factor(x$land_use, "runoff_land_use") *
    x$surface_runoff_fraction
  list(q_eff = (1 - split) * q_use, cut = below & q_tot != 0)
}

# Beusen et al. (2015) eq. 13: the Arrhenius temperature effect on root-zone
# denitrification, per year of residence, with the mean annual temperature in
# kelvin (Celsius + 273.15; the authors' code adds 273). Unbounded here; the
# caller applies the bound at 1.
.gnm_f_k <- function(temp_c) {
  .n_constant("beusen_arrhenius_factor") *
    exp(
      -.n_constant("beusen_activation_energy") /
        (.n_constant("molar_gas_constant") * (temp_c + 273.15))
    )
}

# Beusen et al. (2015) eq. 14: T_r = tawc / q_eff years. tawc is the total
# available water capacity (field capacity - wilting point) of the top 1 m,
# in mm; the source takes the top 1 m "or less if thinner", and WHEP has no
# soil-thickness layer, so the full 1 m is used. q_eff is the excess water
# flow of eq. 5 (.gnm_excess_water()). Eq. 14 is undefined without excess
# water; the authors' code takes 100 years there (trzd(),
# n_soil_denitrification.py lines 179-182).
.gnm_residence_years <- function(x, q_eff) {
  tawc_mm <- (x$soil_field_capacity - x$soil_wilting_point) *
    .n_constant("image_gnm_tawc_depth_m") *
    1000
  data.table::fifelse(
    q_eff > 0,
    tawc_mm / q_eff,
    .n_constant("image_gnm_no_drainage_residence_yr")
  )
}

# The Table 2 texture or drainage factor, or f_landuse, of each label, from
# image_gnm_leaching_factors. A label the table does not hold aborts: the
# authors' code books an unknown texture or drainage class as 0, which would
# read as a measured coarse or well-drained soil.
.gnm_class_factor <- function(labels, factor) {
  tbl <- whep::image_gnm_leaching_factors
  idx <- which(tbl$factor == factor)
  cls <- tbl$class[idx]
  vals <- tbl$value[idx]
  hit <- match(labels, cls)
  if (anyNA(hit)) {
    cli::cli_abort(
      c(
        "{sum(is.na(hit))} row{?s} carr{?ies/y} a {factor} class that
         {.code image_gnm_leaching_factors} does not hold:
         {.val {unique(labels[is.na(hit)])}}.",
        i = "Expected one of {.val {cls}}."
      ),
      class = "whep_leaching_class_value"
    )
  }
  vals[hit]
}

# Table 2's soil organic carbon factor. Each class holds its lower bound
# (1-3% starts at 1), as in the authors' class code (n_soil_denitrification.py
# lines 111-118: oc < 1, oc < 3, oc < 6, else). Negative values are refused
# before this point.
.gnm_soc_factor <- function(soc_pct) {
  tbl <- whep::image_gnm_leaching_factors
  idx <- which(tbl$factor == "soc")
  tbl$value[idx][findInterval(soc_pct, tbl$soc_min_pct[idx])]
}

# An absent or missing driver has no defensible value, so it aborts here
# rather than becoming a zero factor; then every value must be physical.
.gnm_check_drivers <- function(x) {
  if (rlang::has_name(x, "surface_runoff_n_t")) {
    cli::cli_abort(
      c(
        "{.code image_gnm} computes {.field surface_runoff_n_t} (eq. 9), but
         {.arg x} already holds it.",
        i = "Drop it, and supply {.field surface_runoff_fraction} from
             {.fn read_image_gnm_runoff} instead."
      ),
      class = "whep_gnm_runoff_supplied"
    )
  }
  # The balance's own terms plus the external drivers; drainage_mm is absent
  # because eq. 14 reads the eq. 5 split of total runoff.
  needed <- c(
    "n_surplus_t",
    "n_input_std_t",
    "nh3_n_t",
    "area_ha",
    "runoff_mm",
    "surface_runoff_fraction",
    "slope_m_per_km",
    "land_use",
    "temp_c_annual_mean",
    "soil_field_capacity",
    "soil_wilting_point",
    "soil_texture_class",
    "soil_drainage_class",
    "soil_organic_carbon_pct"
  )
  present <- needed[rlang::has_name(x, needed)]
  with_na <- present[purrr::map_lgl(present, \(col) anyNA(x[[col]]))]
  missing <- c(setdiff(needed, present), with_na)
  if (length(missing) > 0L) {
    cli::cli_abort(
      c(
        "{.code image_gnm} reads {.field {missing}}, absent from {.arg x} or
         missing on some row.",
        i = "Supply {.field {needed}}."
      ),
      class = c("whep_missing_leaching_driver", "whep_absent_input")
    )
  }
  .gnm_check_values(x)
}

# The surplus may be negative: the authors' code floors the budget at 0
# (.leaching_image_gnm()). The total runoff may sit a float residue below 0,
# as LPJmL's does (about -1e-13 mm/yr on a few dozen cells a year); the
# shared water_flux_floor_mm of Meisinger's drainage check (-0.1 mm, assumed,
# unverified) refuses anything at or below it, and the 3 mm/yr threshold of
# .gnm_excess_water() and .gnm_nowater() handles the residue.
.gnm_check_values <- function(x) {
  capacity <- x$soil_field_capacity
  wilting <- x$soil_wilting_point
  fraction <- x$surface_runoff_fraction
  floor_mm <- .n_constant("water_flux_floor_mm")
  non_negative <- c(
    "soil_organic_carbon_pct",
    "slope_m_per_km",
    "area_ha",
    "n_input_std_t",
    "nh3_n_t"
  )
  bad <- c(
    n_surplus_t = any(!is.finite(x$n_surplus_t)),
    soil_field_capacity = any(
      !is.finite(capacity) | capacity <= 0 | capacity > 1
    ),
    soil_wilting_point = any(
      !is.finite(wilting) | wilting <= 0 | wilting >= capacity
    ),
    purrr::map_lgl(rlang::set_names(non_negative), \(col) {
      vals <- x[[col]]
      any(!is.finite(vals) | vals < 0)
    }),
    temp_c_annual_mean = any(
      !is.finite(x$temp_c_annual_mean) | x$temp_c_annual_mean <= -273.15
    ),
    runoff_mm = any(x$runoff_mm <= floor_mm | !is.finite(x$runoff_mm)),
    surface_runoff_fraction = any(
      !is.finite(fraction) | fraction < 0 | fraction > 1
    )
  )
  if (any(bad)) {
    cli::cli_abort(
      c(
        "{.field {names(bad)[bad]}} {?holds/hold} a value outside its
         physical range.",
        i = "Field capacity in (0, 1], wilting point in (0, field capacity),
             non-negative organic carbon, slope, area, input and ammonia, a
             finite temperature, a finite total runoff above {floor_mm} mm,
             and a surface runoff fraction in [0, 1]."
      ),
      class = "whep_leaching_driver_value"
    )
  }
  invisible(x)
}

# ---- Private helpers: shared ---------------------------------------------

.nbl_as_tibble <- function(x) {
  if (!is.data.frame(x)) {
    return(tibble::as_tibble(x) |> whep_carry_access(x))
  }
  tibble::new_tibble(.subset(x, seq_along(x)), nrow = nrow(x)) |>
    whep_carry_access(x)
}

.nbl_check_cols <- function(x, cols, method, arg = "x", class = NULL) {
  missing <- setdiff(cols, names(x))
  if (length(missing) > 0L) {
    cli::cli_abort(
      c(
        "{.arg {arg}} is missing required column{?s} {.field {missing}}.",
        i = "Required by {.val {method}}."
      ),
      class = class
    )
  }
  invisible(x)
}

.n_constant <- function(name) {
  tbl <- whep::n_attenuation_constants
  tbl$value[tbl$constant == name]
}

# Takes the whole table: a missing column must abort here, not pass as
# unique(NULL) and resurface in if_else() as "object 'climate' not found".
.n_check_climate <- function(x) {
  if (!rlang::has_name(x, "climate")) {
    cli::cli_abort(
      c(
        "{.arg x} is missing required column {.field climate}.",
        i = "Expected {.val ATL} or {.val MED} on every row."
      ),
      class = "whep_missing_climate"
    )
  }
  climate <- x$climate
  valid <- c("ATL", "MED")
  bad <- unique(climate[is.na(climate) | !climate %in% valid])
  if (length(bad) > 0L) {
    cli::cli_abort(c(
      "Unexpected or missing {.field climate} value{?s}: {.val {bad}}.",
      i = "Expected {.val ATL} or {.val MED}."
    ))
  }
  invisible(NULL)
}

# One IPCC 2019 Tier 1 factor from ipcc_2019_soil_n_ef, by its parameter and
# disaggregation. A lookup that does not return exactly one value is a broken
# table, never a factor to guess.
.ipcc2019_soil_ef <- function(parameter, disaggregation) {
  table <- .ipcc2019_soil_ef_table()
  value <- table$value[
    table$parameter == parameter & table$disaggregation == disaggregation
  ]
  if (length(value) != 1L || is.na(value)) {
    cli::cli_abort(
      "{.code ipcc_2019_soil_n_ef} has {length(value)} value{?s} for
       {.val {parameter}} / {.val {disaggregation}}; expected one.",
      class = "whep_ipcc2019_ef_lookup"
    )
  }
  value
}

# The factor table every IPCC 2019 Tier 1 lookup reads, one binding so a test
# can hand the lookup a broken table.
.ipcc2019_soil_ef_table <- function() {
  whep::ipcc_2019_soil_n_ef
}

# The wet/dry class every IPCC 2019 wet/dry factor is keyed on. Its absence,
# on the table or on a row, is refused rather than filled: which class a row
# belongs to is decided where the drivers are built (build_cell_moisture_
# regime()), and a default here would price the row as though it had been.
.n_check_moisture_regime <- function(x) {
  if (!rlang::has_name(x, "moisture_regime")) {
    cli::cli_abort(
      c(
        "{.arg x} is missing required column {.field moisture_regime}.",
        i = "The IPCC 2019 wet/dry factors need {.val wet} or {.val dry} on
             every row; {.fn build_cell_moisture_regime} classifies cells.",
        i = "The Atlantic/Mediterranean option, {.val ipcc2019_atl_med},
             reads {.field climate} instead."
      ),
      class = c("whep_missing_moisture_regime", "whep_absent_input")
    )
  }
  regime <- x$moisture_regime
  missing <- is.na(regime)
  if (any(missing)) {
    cli::cli_abort(
      c(
        "{sum(missing)} row{?s} of {.arg x} {?has/have} no
         {.field moisture_regime}.",
        i = "Each row needs {.val wet} or {.val dry}; the driver builder
             decides how a cell without a class is filled."
      ),
      class = c("whep_moisture_regime_na", "whep_absent_input")
    )
  }
  bad <- setdiff(unique(regime), c("wet", "dry"))
  if (length(bad) > 0L) {
    cli::cli_abort(
      c(
        "Unexpected {.field moisture_regime} value{?s}: {.val {bad}}.",
        i = "Expected {.val wet} or {.val dry}."
      ),
      class = "whep_moisture_regime_value"
    )
  }
  invisible(NULL)
}

# fert_type labels of excreta deposited by grazing animals: the balance's own
# "Excreta" (species carried as excreta_cpp_share) and the two species labels
# of fertiliser_n2o_modifiers.
.n_excreta_fert_types <- function() {
  c("Excreta", "Excreta_cattle_monog", "Excreta_other")
}

# CBS items of the production items classed as rice in items_prod_full's
# irrigation class (`Crop_irrig == "Rice"`): item 27 "Rice", whose CBS item
# is 2807 "Rice and products", the code the balance key carries. The label
# is asserted first, so a renamed class cannot silently empty the rice rule.
.n_rice_item_cbs_codes <- function() {
  items <- whep::items_prod_full
  check_labels_supplied(items, "Crop_irrig", "Rice")
  items$item_cbs_code[items$Crop_irrig %in% "Rice"] |>
    stats::na.omit() |>
    unique() |>
    as.integer()
}

# TRUE on the excreta rows labelled excreta only as the fallback of a
# manure-type split (`method_excreta_species == "fallback_label_no_species"`,
# R/excreta_species_mix.R): collected manure with no type and no species,
# which is not grazing deposition.
.n_excreta_fallback <- function(x, fert_type) {
  if (!rlang::has_name(x, "method_excreta_species")) {
    return(logical(nrow(x)))
  }
  stamp <- x$method_excreta_species
  if (all(is.na(stamp))) {
    return(logical(nrow(x)))
  }
  fert_type %in% .n_excreta_fert_types() & .excreta_is_fallback(stamp)
}

# `excreta_cpp_share` on the rows flagged `excreta`, the share of their N
# deposited by cattle, poultry and pigs (R/excreta_species_mix.R). A row
# labelled by species (`fert_type`) takes the share its label states, and a
# supplied share that contradicts the label aborts. A row with excreta N and
# no share has no defensible factor and aborts; so does a share outside
# [0, 1]. A row with no excreta N emits nothing whatever its mix, so its share
# is structurally irrelevant and set to 0 to keep the product finite. Rows not
# flagged keep NA.
.n_excreta_share <- function(x, excreta, fert_type) {
  if (!any(excreta)) {
    return(rep(NA_real_, nrow(x)))
  }
  share <- if (rlang::has_name(x, "excreta_cpp_share")) {
    as.double(x$excreta_cpp_share)
  } else {
    rep(NA_real_, nrow(x))
  }
  share <- .n_excreta_label_share(share, excreta, fert_type)
  no_n <- excreta & !is.na(x$n_input_t) & x$n_input_t == 0
  unknown <- excreta & !no_n & is.na(share)
  if (any(unknown)) {
    .abort_excreta_share_missing(x, unknown)
  }
  invalid <- excreta & !is.na(share) & (share < 0 | share > 1)
  if (any(invalid)) {
    cli::cli_abort(
      "{sum(invalid)} excreta row{?s} carr{?ies/y} an
       {.field excreta_cpp_share} outside 0 to 1:
       {.val {unique(share[invalid])}}.",
      class = "whep_excreta_share_invalid"
    )
  }
  zero_fill <- no_n & is.na(share)
  if (any(zero_fill)) {
    share[zero_fill] <- 0
  }
  share
}

# The CPP share a species label states: all of an "Excreta_cattle_monog"
# row's N comes from cattle, poultry and pigs (EF3PRP,CPP) and none of an
# "Excreta_other" row's. Rows flagged `excreta` with a species label take it;
# a supplied share that says otherwise is a contradiction with no defensible
# resolution, so it aborts.
.n_excreta_label_share <- function(share, excreta, fert_type) {
  is_cpp <- excreta & !is.na(fert_type) & fert_type == "Excreta_cattle_monog"
  is_oth <- excreta & !is.na(fert_type) & fert_type == "Excreta_other"
  labelled <- is_cpp | is_oth
  if (!any(labelled)) {
    return(share)
  }
  label <- rep(NA_real_, length(share))
  label[is_cpp] <- 1
  label[is_oth] <- 0
  conflict <- labelled &
    !is.na(share) &
    abs(share - label) > sqrt(.Machine$double.eps)
  if (any(conflict)) {
    cli::cli_abort(
      c(
        "{sum(conflict)} excreta row{?s} carr{?ies/y} an
         {.field excreta_cpp_share} that contradicts {?its/their} species
         label: {.val {unique(fert_type[conflict])}}.",
        i = "{.val Excreta_cattle_monog} states a share of 1 and
             {.val Excreta_other} a share of 0."
      ),
      class = "whep_excreta_share_label_conflict"
    )
  }
  share[labelled] <- label[labelled]
  share
}

.abort_excreta_share_missing <- function(x, unknown) {
  reasons <- if (rlang::has_name(x, "method_excreta_species")) {
    unique(stats::na.omit(x$method_excreta_species[unknown]))
  } else {
    character()
  }
  cli::cli_abort(
    c(
      "{sum(unknown)} excreta row{?s} carr{?ies/y} N but no
       {.field excreta_cpp_share} ({signif(sum(x$n_input_t[unknown]), 6)} t
       N).",
      x = "IPCC 2019 prices grazing excreta by species (EF3PRP,CPP versus
           EF3PRP,SO), so a row without the mix has no defensible factor.",
      i = if (length(reasons) > 0L) {
        "{.field method_excreta_species}: {.val {reasons}}."
      },
      i = "{.fn build_n_inputs} carries the share on its excreta rows."
    ),
    class = c("whep_excreta_share_missing", "whep_absent_input")
  )
}

# ---- Vectorized lookup and MANNER helpers (.nblp_*) ----------------------

.nblp_ipcc_ef <- function(table, parameter, disaggregation) {
  value <- table$value[
    table$parameter == parameter & table$disaggregation == disaggregation
  ]
  if (length(value) != 1L || is.na(value)) {
    cli::cli_abort(
      "{.code ipcc_2019_soil_n_ef} has {length(value)} value{?s} for
       {.val {parameter}} / {.val {disaggregation}}; expected one.",
      class = "whep_ipcc2019_ef_lookup"
    )
  }
  value
}

.nblp_pair_lookup <- function(k1, k2, tbl_k1, tbl_k2, tbl_val) {
  n <- length(k1)
  if (n == 0L) {
    return(double())
  }
  u1 <- unique(tbl_k1)
  u2 <- unique(tbl_k2)
  n1 <- length(u1)
  lut <- rep(NA_real_, n1 * length(u2))
  t1 <- match(tbl_k1, u1)
  t2 <- match(tbl_k2, u2)
  lut[(t2 - 1L) * n1 + t1] <- tbl_val
  i1 <- match(k1, u1)
  i2 <- match(k2, u2)
  lut[(i2 - 1L) * n1 + i1]
}

.nblp_clim_mf <- function(mod, fert_name, climate) {
  idx <- which(mod$fert_type == fert_name)
  mod$mf[idx][match(climate, mod$climate[idx])]
}

.nblp_multi_lookup <- function(keys, tbl_keys, tbl_val) {
  n <- length(keys[[1L]])
  if (n == 0L) {
    return(double())
  }
  m <- length(keys)
  u_list <- lapply(tbl_keys, unique)
  sizes <- lengths(u_list)
  strides <- c(1L, cumprod(sizes[-m]))
  t_idx <- rep(1L, length(tbl_val))
  q_idx <- rep(1L, n)
  for (j in seq_len(m)) {
    t_m <- match(tbl_keys[[j]], u_list[[j]])
    q_m <- match(keys[[j]], u_list[[j]])
    t_idx <- t_idx + (t_m - 1L) * strides[[j]]
    q_idx <- q_idx + (q_m - 1L) * strides[[j]]
  }
  lut <- rep(NA_real_, prod(sizes))
  lut[t_idx] <- tbl_val
  lut[q_idx]
}

.nblp_gnm_stamp_tbl <- function() {
  bits <- seq.int(0L, 15L)
  base_16 <- paste0(
    "image_gnm;tawc_top_1m",
    ifelse(bitwAnd(bits, 1L) != 0L, ";runoff_below_min_infiltration", ""),
    ifelse(bitwAnd(bits, 2L) != 0L, ";no_excess_water_residence_100yr", ""),
    ifelse(bitwAnd(bits, 4L) != 0L, ";crop_residence_cap_1yr", ""),
    ifelse(bitwAnd(bits, 8L) != 0L, ";temperature_effect_cap_1", "")
  )
  nowater_2 <- paste0(base_16[1:2], ";nowater_inactive_n")
  c(base_16, nowater_2)
}

.nblp_manner_nh3 <- function(x) {
  n <- nrow(x)
  if (n == 0L) {
    return(double())
  }
  fert <- x$manner_fertiliser
  synth_keys <- c("Urea", "AN", "CAN", "AS")
  org_keys <- c("cattle_slurry", "pig_slurry", "FYM", "poultry_manure", "urban")
  is_synth <- fert %in% synth_keys
  is_org <- fert %in% org_keys
  bad <- !(is_synth | is_org)
  if (any(bad)) {
    i <- which(bad)[[1L]]
    calculate_manner_nh3(
      n_applied_t = x$n_input_t[[i]],
      fertiliser = fert[[i]],
      drivers = list()
    )
  }
  out <- rep(NA_real_, n)
  if (any(is_synth)) {
    s_idx <- which(is_synth)
    out[s_idx] <- .nblp_manner_synth_nh3(x, s_idx)
  }
  if (any(is_org)) {
    o_idx <- which(is_org)
    base <- .nblp_manner_org_base(x, o_idx)
    mp <- whep::manner_params
    mp_t <- mp[mp$category == "technique", , drop = FALSE]
    tech_f <- mp_t$factor[match(x$technique[o_idx], mp_t$key)]
    inc_f <- .nblp_manner_incorp(
      base$manure_key,
      x$incorporation_delay_h[o_idx]
    )
    if (anyNA(tech_f) || anyNA(inc_f) || anyNA(base$inorg_f)) {
      out[o_idx] <- purrr::pmap_dbl(
        x[o_idx, , drop = FALSE],
        .nh3_manner_row_nh3
      )
    } else {
      ef_raw <- base$rain_wet *
        base$ag *
        tech_f *
        base$wind_f *
        base$sys_f *
        inc_f
      ef <- data.table::fifelse(base$manure_key == "FYM", ef_raw * 0.4, ef_raw)
      out[o_idx] <- ef * x$n_input_t[o_idx] * base$inorg_f
    }
  }
  out
}

.nblp_manner_default_nh3 <- function(x) {
  n <- nrow(x)
  if (n == 0L) {
    return(double())
  }
  fert <- x$manner_fertiliser
  org_keys <- c("cattle_slurry", "pig_slurry", "FYM", "poultry_manure", "urban")
  bad <- !fert %in% org_keys
  if (any(bad)) {
    i <- which(bad)[[1L]]
    calculate_manner_nh3_default(
      n_applied_t = x$n_input_t[[i]],
      fertiliser = fert[[i]],
      drivers = list()
    )
  }
  idx <- seq_len(n)
  base <- .nblp_manner_org_base(x, idx)
  if (anyNA(base$inorg_f)) {
    return(purrr::pmap_dbl(x, .nh3_manner_default_row_nh3))
  }
  mp <- whep::manner_params
  mp_t <- mp[mp$category == "technique", , drop = FALSE]
  mix <- whep::manner_default_technique_mix
  n_in <- x$n_input_t
  is_fym <- base$manure_key == "FYM"
  nh3_acc <- numeric(n)
  for (k in seq_len(nrow(mix))) {
    tech_k <- mp_t$factor[match(mix$technique[[k]], mp_t$key)]
    inc_k <- .nblp_manner_incorp(
      base$manure_key,
      rep(mix$incorporation_delay_h[[k]], n)
    )
    ef_raw <- base$rain_wet *
      base$ag *
      tech_k *
      base$wind_f *
      base$sys_f *
      inc_k
    ef <- data.table::fifelse(is_fym, ef_raw * 0.4, ef_raw)
    nh3_acc <- nh3_acc + (ef * n_in * base$inorg_f) * mix$share[[k]]
  }
  nh3_acc
}

.nblp_manner_synth_nh3 <- function(x, idx) {
  if (length(idx) == 0L) {
    return(double())
  }
  soil_ph <- x$soil_ph[idx]
  rate <- x$rate_kg_ha[idx]
  rain <- x$rainfall_mm[idx]
  irr <- x$irrigated[idx]
  tc <- x$temp_c[idx]
  tca <- x$temp_c_annual_mean[idx]
  if (!is.numeric(soil_ph) || any(!is.finite(soil_ph))) {
    bad_i <- if (!is.numeric(soil_ph)) 1L else which(!is.finite(soil_ph))[[1L]]
    .manner_ph_class(soil_ph[[bad_i]])
  }
  if (anyNA(rate) || anyNA(rain)) {
    return(purrr::pmap_dbl(x[idx, , drop = FALSE], .nh3_manner_row_nh3))
  }
  fert <- x$manner_fertiliser[idx]
  ph_class <- data.table::fifelse(soil_ph <= 7, "pH<7", "other pH")
  mp <- whep::manner_params
  mp_ph <- mp[mp$category == "ph", , drop = FALSE]
  mp_max <- mp[mp$category == "max_nh3", , drop = FALSE]
  incorp_f <- mp$factor[
    mp$category == "incorporation" & mp$key == "TallerCrop"
  ]
  ph_f <- .nblp_pair_lookup(
    fert,
    ph_class,
    mp_ph$key,
    mp_ph$sub_key,
    mp_ph$factor
  )
  soil_type <- data.table::fifelse(
    ph_class == "other pH",
    "calcareous",
    "non-calcareous"
  )
  rate_bin <- .manner_rate_bin(rate)
  mrf <- whep::manner_rate_factor
  rate_f <- .nblp_multi_lookup(
    list(fert, soil_type, rate_bin),
    list(mrf$fertiliser, mrf$soil_type, mrf$rate_bin),
    mrf$factor
  )
  max_nh3 <- mp_max$factor[match(fert, mp_max$key)]
  rain_cls <- .nblp_manner_rain_class(rain, irr)
  mrn <- whep::manner_rain_factor
  rain_f <- .nblp_multi_lookup(
    list(fert, ph_class, rain_cls),
    list(mrn$fertiliser, mrn$ph_class, mrn$rainfall_class),
    mrn$factor
  )
  is_abs <- fert == "Urea" | (fert == "AS" & ph_class == "other pH")
  temp_raw <- data.table::fifelse(
    is_abs,
    exp(0.1386 * (tc - 8.4)) / 3,
    exp(0.2197225 * (tc - tca)) / 3
  )
  temp_f <- pmin(1, temp_raw)
  ef <- ph_f * rate_f * max_nh3 * incorp_f * rain_f * temp_f
  ef * x$n_input_t[idx]
}

.nblp_manner_org_base <- function(x, idx) {
  fert <- x$manner_fertiliser[idx]
  sys <- x$system[idx]
  bad_sys <- is.na(sys) | !sys %in% c("Arable", "Grassland")
  if (any(bad_sys)) {
    .manner_system_factor(sys[which(bad_sys)[[1L]]])
  }
  manure_key <- data.table::fifelse(fert == "urban", "FYM", fert)
  rain <- x$rainfall_mm[idx]
  irr <- x$irrigated[idx]
  ae <- .manner_climate_factor_ae(rain, x$temp_c[idx])
  m_coef <- c(
    cattle_slurry = 0.324,
    pig_slurry = 0.255,
    FYM = 0.683,
    poultry_manure = 0.523
  )
  dm_fac <- c(
    cattle_slurry = ((8.3 * 6) + 50.2) / 100,
    pig_slurry = ((8.3 * 5) + 50.2) / 100,
    FYM = ((8.3 * 6) + 50.2) / 100,
    poultry_manure = ((8.3 * 6) + 50.2) / 100
  )
  ag <- ae * unname(m_coef[manure_key]) * unname(dm_fac[manure_key])
  mp <- whep::manner_params
  mp_rw <- mp[mp$category == "rainfall_wet", , drop = FALSE]
  mp_ws <- mp[mp$category == "windspeed", , drop = FALSE]
  rain_cls <- .nblp_manner_rain_class(rain, irr)
  rain_wet <- mp_rw$factor[match(rain_cls, mp_rw$key)]
  wind_cls <- .manner_windspeed_class(x$windspeed_ms[idx])
  wind_f <- mp_ws$factor[match(wind_cls, mp_ws$key)]
  sys_f <- data.table::fifelse(sys == "Arable", 0.85, 1.15)
  sp <- if (rlang::has_name(x, "species")) {
    x$species[idx]
  } else {
    rep(NA_character_, length(idx))
  }
  inorg_f <- .nblp_manner_inorg_frac(fert, sp)
  list(
    manure_key = manure_key,
    ag = ag,
    rain_wet = rain_wet,
    wind_f = wind_f,
    sys_f = sys_f,
    inorg_f = inorg_f
  )
}

.nblp_manner_rain_class <- function(rainfall_mm, irrigated) {
  is_irr <- !is.na(irrigated) & as.logical(irrigated)
  days_rain <- data.table::fifelse(is_irr, 30, pmin(rainfall_mm / 100 * 15, 15))
  wetness <- data.table::fcase(
    days_rain > 11 ,
    "wet"          ,
    days_rain > 5  ,
    "moderate"     ,
    default = "dry"
  )
  rain_level <- data.table::fcase(
    rainfall_mm > 110 ,
    "heavyrain"       ,
    rainfall_mm > 50  ,
    "lightrain"       ,
    default = "norain"
  )
  paste0(rain_level, wetness)
}

.nblp_manner_validate_delay <- function(delay_h) {
  if (length(delay_h) == 0L) {
    return(invisible(NULL))
  }
  if (!is.numeric(delay_h) && !is.logical(delay_h)) {
    .manner_inc_from_entry(list(no_inc = NA_real_), delay_h[[1L]])
  }
  bad <- if (is.logical(delay_h)) {
    !is.na(delay_h)
  } else {
    is.nan(delay_h) | (!is.na(delay_h) & delay_h < 0)
  }
  if (any(bad)) {
    .manner_inc_from_entry(
      list(no_inc = NA_real_),
      delay_h[[which(bad)[[1L]]]]
    )
  }
  invisible(NULL)
}

.nblp_manner_incorp <- function(manure_key, delay_h) {
  .nblp_manner_validate_delay(delay_h)
  n <- length(manure_key)
  out <- rep(NA_real_, n)
  tbl <- whep::manner_incorporation_factor
  for (mk in unique(manure_key)) {
    rows <- which(manure_key == mk)
    sub <- tbl[tbl$manure_type == mk, , drop = FALSE]
    no_inc <- sub$factor[sub$delay_bin == "No incorporation"][[1L]]
    fin <- sub[!is.na(sub$delay_hours), , drop = FALSE]
    ord <- order(fin$delay_hours)
    dh <- fin$delay_hours[ord]
    fac <- fin$factor[ord]
    d <- delay_h[rows]
    is_none <- is.na(d) | is.infinite(d)
    res <- rep(no_inc, length(rows))
    if (any(!is_none)) {
      pos <- findInterval(d[!is_none], dh, left.open = TRUE) + 1L
      pos[pos > length(dh)] <- length(dh)
      res[!is_none] <- fac[pos]
    }
    out[rows] <- res
  }
  out
}

.nblp_manner_inorg_frac <- function(fert, species) {
  n <- length(fert)
  out <- rep(0.5, n)
  non_urban <- fert != "urban"
  if (!any(non_urban)) {
    return(out)
  }
  f_nu <- fert[non_urban]
  stream_map <- c(
    cattle_slurry = "Liquid",
    pig_slurry = "Liquid",
    FYM = "Solid",
    poultry_manure = "Solid"
  )
  def_sp <- c(
    cattle_slurry = "Cattle",
    pig_slurry = "Pigs",
    FYM = "Cattle",
    poultry_manure = "Poultry"
  )
  sp_nu <- as.character(species[non_urban])
  na_sp <- is.na(sp_nu)
  if (any(na_sp)) {
    sp_nu[na_sp] <- unname(def_sp[f_nu[na_sp]])
  }
  stream_nu <- unname(stream_map[f_nu])
  tbl <- whep::manure_inorganic_n
  vals <- .nblp_pair_lookup(
    sp_nu,
    stream_nu,
    tbl$species,
    tbl$manure_stream,
    tbl$inorganic_n_fraction
  )
  if (anyNA(vals)) {
    bad <- which(is.na(vals))
    pairs <- unique(paste0(sp_nu[bad], " / ", stream_nu[bad]))
    cli::cli_abort(
      c(
        "{.code whep::manure_inorganic_n} has no inorganic-N fraction for
         (species, manure_stream) pair{?s} {.val {pairs}}.",
        i = "Supply a {.field species} with a matching stream in
             {.code whep::manure_inorganic_n}."
      ),
      class = "whep_error_nh3_species_stream"
    )
  }
  out[non_urban] <- vals
  out
}
