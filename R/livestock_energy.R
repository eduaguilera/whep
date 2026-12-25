#' Estimate energy demand (Gross Energy) - Tier 2
#'
#' @description
#' Calculate gross energy (GE) intake per IPCC 2019 Tier 2 equations
#' (Vol 4, Ch 10). Estimates net energy components for maintenance,
#' activity, lactation, work, pregnancy, growth, and wool, then
#' derives total gross energy using the REM/REG ratio approach from
#' IPCC Eq 10.16.
#'
#' All coefficients come from internal package data.
#'
#' Default weight gain and pregnancy fraction follow the cohort's life stage:
#' mature cohorts (`"Adult Female"`, `"Adult Male"`, `"Adult"`, `"Sows"`,
#' `"Boars"`, `"Layers"`) gain no weight, and only mature-female cohorts take
#' the species pregnancy fraction (IPCC 2019 Vol 4 Ch 10, pp. 10.18 and
#' 10.28). Beef breeding cows (`"Adult Female"` of non-dairy cattle) take the
#' "Pregnant, %" of the IPCC 2019 Table 10A.2 "Mature Females" row for their
#' IPCC region, resolved from `polity_code` or `iso3`. A cohort of `NA` or
#' `"All"` is a whole-herd row and keeps both species defaults. Any other
#' cohort label aborts. Values the caller supplies are kept.
#'
#' @param data A dataframe with columns `species`, `cohort`, `heads`,
#'   and optionally `polity_code` or `iso3`. Optional production columns: `weight`,
#'   `milk_yield_kg_day`, `fat_percent`, `weight_gain_kg_day`,
#'   `work_hours_day`, `work_coef`, `cfi`, `pregnant_fraction`,
#'   `temperature_c`, `diet_quality`, `grazing_distance_km`, `system`.
#'   `work_coef` overrides the joined IPCC work coefficient (`cw`, 0 by
#'   default for every species) for rows that need draught/work energy
#'   (IPCC Eq 10.11) without changing the global default. `cfi` overrides
#'   the joined maintenance coefficient (`cfi_mj_day_kg075`, IPCC Eq 10.3)
#'   for rows whose herd-average maintenance requirement is known from a
#'   national inventory (e.g. a housed dairy herd calibrated to a
#'   Zootecnicas/NIR Cfi), without changing the global default.
#' @param method Method for calculation (default `"ipcc2019"`).
#' @param lactation_method How net energy for lactation (NEl) is derived
#'   from milk yield. One of:
#'   - `"milk_composition"` (default): the NRC (2001) milk-energy equation,
#'     `NEl = Milk * (0.389 * Fat + 0.229 * Protein + 0.165 * Lactose)`
#'     (MJ/kg: the published Mcal/kg coefficients 0.0929, 0.0547 and 0.0395
#'     times 4.184), for rows with a positive protein and lactose content.
#'     Rows without that composition use the `"ipcc2019"` equations.
#'   - `"ipcc2019"`: IPCC 2019 Refinement Vol 4 Ch 10. Eq 10.8,
#'     `NEl = Milk * (1.47 + 0.40 * Fat)`, for cattle, buffalo and other
#'     species; Eq 10.9, `NEl = Milk * EVmilk`, for sheep and goats with the
#'     default `EVmilk` of 4.6 MJ/kg for sheep (7% fat; AFRC 1993, 1995) and
#'     3 MJ/kg for goats (3.8% fat; AFRC 1998). The defaults ignore
#'     `fat_percent`.
#'
#'   The equation used for each row is recorded in `method_lactation`
#'   (`"nrc2001_milk_composition"`, `"ipcc2019_eq10_8"`,
#'   `"ipcc2019_eq10_9_default_ev"`, or `"none"` when there is no milk).
#'
#' @return Dataframe with added `gross_energy` (MJ/day), intermediate
#'   net energy components, `cohort_life_stage` (`"mature_female"`,
#'   `"mature"`, `"growing"`, or `NA` for a whole-herd row), and
#'   `method_energy`, `method_lactation` and `method_pregnancy` tracking
#'   columns. `method_pregnancy` is `"supplied"`, `"species_default"`,
#'   `"species_default_whole_herd"`, `"not_mature_female"`,
#'   `"ipcc2019_t10a2"` (a beef cow at its region's published rate),
#'   `"ipcc2019_t10a2_neighbour_assumed"` (Western Europe, which the table
#'   omits, at the 80% North America and Eastern Europe report) or
#'   `"ipcc2019_t10a2_mean_assumed"` (no resolvable region: the mean of the
#'   published regions).
#' @export
#'
#' @examples
#' tibble::tibble(
#'   species = "Dairy Cattle", cohort = "Adult Female",
#'   heads = 100, weight = 600, diet_quality = "High",
#'   milk_yield_kg_day = 20
#' ) |>
#'   estimate_energy_demand() |>
#'   dplyr::select(species, cohort, heads, ne_maintenance,
#'     ne_activity, ne_lactation, ne_growth, gross_energy)
estimate_energy_demand <- function(
  data,
  method = "ipcc2019",
  lactation_method = c("milk_composition", "ipcc2019")
) {
  lactation_method <- rlang::arg_match(lactation_method)
  data <- data |>
    .as_livestock_tibble() |>
    dplyr::mutate(
      species_gen = .get_general_species(species),
      subcategory = .get_subcategory(species),
      method_energy = "IPCC_2019_Tier2"
    )

  data <- .join_weights(data)
  data <- .join_energy_coefs(data)
  data <- .ensure_production_cols(data)

  data <- .join_production_defaults(data)
  data <- .set_activity_coef(data)
  data <- .join_feed_characteristics(data)
  data <- .join_temperature_adjustment(data)

  data <- data |>
    .calc_energy_maintenance() |>
    .calc_energy_activity() |>
    .calc_energy_lactation(lactation_method) |>
    .calc_energy_wool() |>
    .calc_energy_work() |>
    .calc_energy_pregnancy() |>
    .calc_energy_growth()

  data <- data |>
    dplyr::mutate(
      ne_total_maintenance = ne_maintenance +
        ne_activity +
        ne_lactation +
        ne_work +
        ne_pregnancy,
      ne_total_growth = ne_growth + ne_wool
    )

  .estimate_gross_energy(data)
}

#' NEm: IPCC Eq 10.3.
#'
#' A caller-supplied `cfi` overrides the species/subcategory
#' `cfi_mj_day_kg075` joined from `ipcc_tier2_energy_coefs`. Pass it when a
#' herd-average maintenance coefficient is known from a national inventory
#' (e.g. a housed dairy herd whose Zootecnicas/NIR Cfi differs from the
#' generic IPCC default) so the override applies per row without changing
#' the global default.
#' @noRd
.calc_energy_maintenance <- function(data) {
  data |>
    dplyr::mutate(
      ne_maintenance = dplyr::coalesce(cfi, cfi_mj_day_kg075) *
        weight^0.75 *
        (1 + temp_adjustment)
    )
}

#' NEa: IPCC Eq 10.4 (cattle/buffalo) and Eq 10.5 (sheep/goats).
#'
#' IPCC 2019 Vol4 Ch10 uses two activity forms with different Ca units:
#' cattle/buffalo (Eq 10.4) `NEa = Ca * NEm` with Ca dimensionless; sheep/goats
#' (Eq 10.5) `NEa = Ca * BW` with Ca in MJ day^-1 kg^-1. The species-specific
#' Ca values already live in `ipcc_tier2_energy_coefs` (`ca_pasture`); only the
#' multiplicand differs by species. Earlier code applied the cattle form
#' (`Ca * NEm`) to all species, understating sheep/goat activity energy.
#' @noRd
.calc_energy_activity <- function(data) {
  walking_cost <- grazing_energy_coefs$value_mj_kg_km[
    grazing_energy_coefs$parameter == "walking_energy_cost"
  ]
  data |>
    dplyr::mutate(
      ne_activity = dplyr::if_else(
        species_gen %in% c("Sheep", "Goats"),
        activity_coef * weight,
        activity_coef * ne_maintenance
      ) +
        walking_cost * weight * grazing_distance_km
    )
}

#' NEl: NRC (2001) milk composition, or IPCC 2019 Eq 10.8/10.9.
#'
#' IPCC 2019 Refinement Vol 4 Ch 10: Eq 10.8 (cattle and buffalo) uses the
#' milk fat content; Eq 10.9 (sheep and goats) multiplies milk by `EVmilk`,
#' with defaults of 4.6 MJ/kg for sheep (7% fat) and 3 MJ/kg for goats (3.8%
#' fat). The 2006 Guidelines gave only the sheep value, which goats used to
#' share here (whep#217). The NRC (2001) composition equation is
#' `0.0929 Fat + 0.0547 CP + 0.0395 Lactose` in Mcal/kg (Linn, "Energy in the
#' 2001 Dairy NRC: Understanding the System"), converted to MJ/kg at
#' 4.184 MJ/Mcal and rounded to three decimals.
#' @noRd
.calc_energy_lactation <- function(data, lactation_method) {
  data |>
    dplyr::mutate(
      method_lactation = .lactation_equation(
        milk_yield_kg_day,
        protein_percent,
        lactose_percent,
        species_gen,
        lactation_method
      ),
      ne_lactation = dplyr::case_when(
        method_lactation == "none" ~ 0,
        method_lactation == "nrc2001_milk_composition" ~
          milk_yield_kg_day *
          (0.389 *
            fat_percent +
            0.229 * protein_percent +
            0.165 * lactose_percent),
        method_lactation == "ipcc2019_eq10_9_default_ev" ~
          milk_yield_kg_day *
          dplyr::if_else(species_gen == "Sheep", 4.6, 3.0),
        TRUE ~ milk_yield_kg_day * (1.47 + 0.40 * fat_percent)
      )
    )
}

#' Pick the NEl equation for each row.
#' @noRd
.lactation_equation <- function(milk, protein, lactose, species_gen, method) {
  has_composition <- dplyr::coalesce(protein > 0 & lactose > 0, FALSE)
  dplyr::case_when(
    is.na(milk) | milk == 0 ~ "none",
    method == "milk_composition" & has_composition ~
      "nrc2001_milk_composition",
    species_gen %in% c("Sheep", "Goats") ~ "ipcc2019_eq10_9_default_ev",
    TRUE ~ "ipcc2019_eq10_8"
  )
}

#' NEwool: IPCC Eq 10.12.
#' @noRd
.calc_energy_wool <- function(data) {
  ev_wool <- livestock_constants$ev_wool_mj_kg
  data |>
    dplyr::mutate(
      ne_wool = dplyr::if_else(
        species_gen == "Sheep",
        dplyr::coalesce(wool_production_kg_yr, 0) /
          365 *
          ev_wool,
        0
      )
    )
}

#' NEwork: IPCC Eq 10.11.
#'
#' A caller-supplied `work_coef` overrides the species/subcategory `cw`
#' joined from `ipcc_tier2_energy_coefs`, which is 0 for every species by
#' default (a world-inventory model should not add work energy to all
#' cattle). Pass `work_coef` for known draught animals (e.g. working oxen)
#' alongside `work_hours_day`.
#' @noRd
.calc_energy_work <- function(data) {
  data <- data |>
    dplyr::mutate(
      cw_effective = dplyr::coalesce(work_coef, cw, 0),
      ne_work = cw_effective * ne_maintenance * work_hours_day
    )
  .warn_inert_work_hours(data)
  data |>
    dplyr::select(-dplyr::any_of(c("cw_effective", "work_hours_set_by_caller")))
}

# whep ships `cw` = 0 for every species, so draft work is opt-in per call via
# `work_coef`. That is deliberate -- IPCC Eq 10.11 defines the term for cattle
# and buffalo only, and switching it on globally would move enteric CH4
# everywhere -- but returning `ne_work` = 0 without a word to someone who
# explicitly passed working hours is the surprise reported in #210. Say so.
#
# Only hours the caller set are worth warning about: `.join_production_defaults()`
# fills the rest from `livestock_production_defaults`, where several species
# carry a non-zero default, and warning about those would fire on ordinary runs.
.warn_inert_work_hours <- function(data) {
  if (!rlang::has_name(data, "work_hours_set_by_caller")) {
    return(invisible(NULL))
  }
  inert <- data$work_hours_set_by_caller &
    !is.na(data$work_hours_day) &
    data$work_hours_day > 0 &
    data$cw_effective == 0
  n_inert <- sum(inert, na.rm = TRUE)
  if (n_inert == 0L) {
    return(invisible(NULL))
  }
  cli::cli_warn(c(
    "{n_inert} row{?s} set {.arg work_hours_day} but have no work
     coefficient, so {.field ne_work} is 0 for {cli::qty(n_inert)}{?it/them}.",
    i = "{.pkg whep} ships {.field cw} = 0 for every species: draft work is
         opt-in, not a global default.",
    i = "Pass {.arg work_coef} to activate it -- IPCC Eq 10.11 gives 0.10 for
         cattle and buffalo, and defines the term for those only."
  ))
  invisible(NULL)
}

#' NEp: IPCC Eq 10.13.
#' @noRd
.calc_energy_pregnancy <- function(data) {
  data |>
    dplyr::mutate(ne_pregnancy = cp * ne_maintenance * pregnant_fraction)
}

#' NEg: IPCC Eq 10.6.
#' @noRd
.calc_energy_growth <- function(data) {
  data |>
    dplyr::mutate(
      ne_growth = weight_gain_kg_day * energy_content_gain_mj_kg
    )
}

#' GE from NE components: IPCC Eq 10.16.
#' @noRd
.estimate_gross_energy <- function(data) {
  default_de <- livestock_constants$default_de_percent
  if (!rlang::has_name(data, "de_percent")) {
    data <- data |>
      dplyr::mutate(de_percent = default_de)
  }

  data |>
    dplyr::mutate(
      # The diet join can leave de_percent NA for rows whose diet_quality did
      # not match; fall back to the default so the energy balance still solves
      # instead of propagating NA into gross_energy (and thus all Tier 2
      # emissions).
      de_percent = dplyr::coalesce(de_percent, default_de),
      rem = .calc_rem(de_percent),
      reg = .calc_reg(de_percent),
      gross_energy = (ne_total_maintenance / rem + ne_total_growth / reg) /
        (de_percent / 100)
    )
}

# Private helpers ----

#' Detect dairy animals without matching the "non-dairy" label.
#'
#' A naive case-insensitive match on "dairy" also matches "non-dairy" (e.g. the
#' `item_cbs` name "Cattle, non-dairy"), which would misclassify beef cattle as
#' dairy and assign them the much larger dairy emission factors. This excludes
#' the "non-dairy" / "non dairy" forms.
#' @noRd
.is_dairy <- function(species) {
  if (length(species) == 0L) {
    return(logical())
  }
  u <- unique(species)
  hit <- stringr::str_detect(u, "(?i)dairy") &
    !stringr::str_detect(u, "(?i)non[- ]?dairy")
  hit[match(species, u)]
}

#' Detect the breeding half of the swine herd from its species label.
#'
#' FAOSTAT publishes swine as two disjoint stock items -- 1049 `"Swine,
#' market"` and 1051 `"Swine, breeding"` -- whose sum is item 1048 `"Swine"`
#' exactly (measured on the `faostat-emissions-livestock` pin at every
#' area-year: `1048 - (1049 + 1051)` never exceeds one head). `animals_codes`
#' carries 1051 under the `item_cbs` name `"Hogs"`, which is what
#' [prepare_livestock_emissions()] puts in `species`, so a breeding sow arrives
#' spelled `"Hogs"` and never `"breeding"`. Both spellings are matched so the
#' distinction survives whichever label a caller supplies; without it the
#' breeding herd silently takes the market-swine parameters, which is the
#' error separating the two items exists to avoid (whep#1107).
#' @noRd
.is_breeding_swine <- function(species) {
  if (length(species) == 0L) {
    return(logical())
  }
  u <- unique(species)
  hit <- stringr::str_detect(u, "(?i)hog|breeding")
  hit[match(species, u)]
}

#' TRUE when a species string names non-camel camelids (e.g. "Camelids, other").
#' @noRd
.is_other_camelid <- function(s) {
  stringr::str_detect(s, "(?i)camelid")
}

#' Map species string to general category.
#'
#' `camelid_mapping = "legacy_camels"` (default) preserves the historical regex
#' behaviour that collapses `"Camelids, other"` onto `"Camels"` (Policy 18).
#' `"distinct"` keeps non-camel camelids as `"Camelids, other"` so downstream
#' lookups do not silently borrow camel coefficients (whep#1935).
#' @noRd
.get_general_species <- function(
  s,
  camelid_mapping = c("legacy_camels", "distinct")
) {
  camelid_mapping <- rlang::arg_match(camelid_mapping)
  if (length(s) == 0L) {
    return(character())
  }
  u <- unique(s)
  mapped <- dplyr::case_when(
    stringr::str_detect(u, "(?i)Cattle") ~ "Cattle",
    stringr::str_detect(u, "(?i)Buffalo") ~ "Buffalo",
    stringr::str_detect(u, "(?i)Sheep") ~ "Sheep",
    stringr::str_detect(u, "(?i)Goat") ~ "Goats",
    stringr::str_detect(u, "(?i)Pig|Swine|Hog") ~ "Swine",
    stringr::str_detect(
      u,
      "(?i)Poultry|Chicken|Hen|Duck|Geese|Goose|Turkey"
    ) ~
      "Poultry",
    stringr::str_detect(u, "(?i)Horse") ~ "Horses",
    camelid_mapping == "distinct" & .is_other_camelid(u) ~ "Camelids, other",
    stringr::str_detect(u, "(?i)Camel") ~ "Camels",
    stringr::str_detect(u, "(?i)Mule|Ass|Donkey") ~ "Mules and Asses",
    TRUE ~ u
  )
  mapped[match(s, u)]
}

#' Determine subcategory (Dairy vs Non-Dairy).
#' @noRd
.get_subcategory <- function(s) {
  if (length(s) == 0L) {
    return(character())
  }
  u <- unique(s)
  mapped <- dplyr::case_when(
    .is_dairy(u) ~ "Dairy",
    stringr::str_detect(u, "(?i)Cattle|Buffalo") ~ "Non-Dairy",
    TRUE ~ "All"
  )
  mapped[match(s, u)]
}

#' Join animal weights with regional fallback.
#' @noRd
.join_weights <- function(data) {
  if (!rlang::has_name(data, "weight")) {
    data$weight <- NA_real_
  }

  global_wts <- gleam_animal_weights |>
    dplyr::filter(region == "Global") |>
    dplyr::summarise(
      weight_kg_global = mean(weight_kg, na.rm = TRUE),
      .by = c(species, cohort)
    )

  if (.has_gleam_region_key(data)) {
    data$gleam_region <- .gleam_region_of(.energy_region_frame(data))
    data <- data |>
      dplyr::left_join(
        gleam_animal_weights |>
          dplyr::summarise(
            weight_kg = mean(weight_kg, na.rm = TRUE),
            .by = c(region, species, cohort)
          ),
        by = c(
          "gleam_region" = "region",
          "species_gen" = "species",
          "cohort"
        )
      ) |>
      dplyr::left_join(
        global_wts,
        by = c("species_gen" = "species", "cohort")
      ) |>
      dplyr::mutate(
        weight = dplyr::coalesce(
          weight,
          weight_kg,
          weight_kg_global
        )
      ) |>
      dplyr::select(
        -dplyr::any_of(c("weight_kg", "weight_kg_global"))
      )
  } else {
    data <- data |>
      dplyr::left_join(
        global_wts,
        by = c("species_gen" = "species", "cohort")
      ) |>
      dplyr::mutate(
        weight = dplyr::coalesce(weight, weight_kg_global)
      ) |>
      dplyr::select(-dplyr::any_of("weight_kg_global"))
  }
  data
}

#' Resolve territorial keys onto native `polity_code` at Boundary 1 for
#' regional GLEAM/IPCC lookups without mutating the caller's output schema.
#' @noRd
.energy_region_frame <- function(data) {
  if (
    .has_populated_polity_key(data, "polity_code") ||
      .has_populated_polity_key(data, "reporting_polity_code")
  ) {
    return(.ensure_polity_key(data))
  }
  if (rlang::has_name(data, "year") && .has_gleam_region_key(data)) {
    resolved <- tryCatch(
      .ensure_polity_key(data),
      error = function(e) NULL
    )
    if (!is.null(resolved)) {
      return(resolved)
    }
  }
  data
}

#' Join energy coefficients by species and subcategory.
#' @noRd
.join_energy_coefs <- function(data) {
  data |>
    dplyr::left_join(
      ipcc_tier2_energy_coefs,
      by = c("species_gen" = "category", "subcategory")
    )
}

#' Ensure all optional production columns exist as NA.
#'
#' The single-bracket assignment below is what `[<-.data.table` refuses, for any
#' `missing` including none at all, so this helper is only ever handed the
#' tibble `estimate_energy_demand()` converts its input to (whep#1136).
#' @noRd
.ensure_production_cols <- function(data) {
  optional <- c(
    "milk_yield_kg_day",
    "fat_percent",
    "protein_percent",
    "lactose_percent",
    "weight_gain_kg_day",
    "work_hours_day",
    "work_coef",
    "cfi",
    "pregnant_fraction",
    "wool_production_kg_yr"
  )
  missing <- setdiff(optional, names(data))
  data[missing] <- NA_real_
  data
}

#' Join production defaults and fill missing values.
#'
#' `livestock_production_defaults` holds one growth rate and one pregnancy
#' rate per species, but the energy balance is solved per GLEAM cohort. Both
#' defaults are therefore filled by the cohort's life stage
#' ([.cohort_life_stages()]), following IPCC 2019 Refinement Vol 4 Ch 10:
#' weight gain "may be assumed to be zero for mature animals" and the share of
#' females giving birth "is only relevant for mature females" (p. 10.18), and
#' NEp is weighted by "the portion of the mature females that actually go
#' through gestation in a year" (p. 10.28). So a mature cohort takes a gain of
#' zero, and only a mature-female cohort takes the species pregnancy rate.
#' Before whep#1440 every cohort took both, so breeding cows and bulls grew
#' 0.5 kg/day for life and bulls and calves were 90% pregnant in dairy herds.
#' Beef breeding cows take the regional IPCC rate instead of the species
#' default of zero ([.beef_cow_pregnancy()]). A row with no cohort (or the
#' whole-herd `"All"`) keeps the species default. A value the caller supplied
#' is always kept. `method_pregnancy` records which rule set each row.
#' @noRd
.join_production_defaults <- function(data) {
  defaults <- livestock_production_defaults |>
    dplyr::rename(species_match = category)

  # Map species to defaults key (e.g. "Beef Cattle" -> "Other Cattle")
  data <- data |>
    dplyr::mutate(
      defaults_key = dplyr::case_when(
        .is_dairy(species) & species_gen == "Cattle" ~ "Dairy Cattle",
        species_gen == "Cattle" ~ "Other Cattle",
        TRUE ~ species_gen
      )
    ) |>
    .add_cohort_life_stage()

  data |>
    dplyr::left_join(
      defaults,
      by = c("defaults_key" = "species_match"),
      suffix = c("", "_default")
    ) |>
    .fill_pregnancy_default() |>
    dplyr::select(-defaults_key) |>
    # Remember whether the caller set the working hours themselves, before the
    # coalesce below makes that indistinguishable from the species default.
    # `.calc_energy_work()` warns only about hours the caller asked for (#210).
    dplyr::mutate(work_hours_set_by_caller = !is.na(work_hours_day)) |>
    dplyr::mutate(
      milk_yield_kg_day = dplyr::coalesce(
        milk_yield_kg_day,
        0
      ),
      fat_percent = dplyr::coalesce(
        fat_percent,
        fat_percent_default
      ),
      protein_percent = dplyr::coalesce(
        protein_percent,
        protein_percent_default
      ),
      lactose_percent = dplyr::coalesce(
        lactose_percent,
        lactose_percent_default
      ),
      weight_gain_kg_day = dplyr::coalesce(
        weight_gain_kg_day,
        dplyr::if_else(
          .is_mature_stage(cohort_life_stage),
          0,
          weight_gain_kg_day_default
        ),
        0
      ),
      work_hours_day = dplyr::coalesce(
        work_hours_day,
        work_hours_day_default,
        0
      ),
      pregnant_fraction = dplyr::coalesce(
        pregnant_fraction,
        pregnant_fraction_default,
        0
      )
    ) |>
    dplyr::select(-dplyr::ends_with("_default"))
}

#' Pregnancy default by life stage, recorded in `method_pregnancy`.
#'
#' Runs after the species defaults are joined and before the caller's values
#' are coalesced over them, so it only decides what an unsupplied row takes:
#' a mature female the species rate, or for beef cows the regional IPCC rate;
#' any other cohort none; a whole-herd row the species rate.
#' @noRd
.fill_pregnancy_default <- function(data) {
  beef_cow <- data$defaults_key == "Other Cattle" &
    data$cohort_life_stage %in% "mature_female"
  beef <- .beef_cow_pregnancy(data[beef_cow, ])
  data$pregnant_fraction_default[beef_cow] <- beef$pregnant_fraction
  not_female <- !is.na(data$cohort_life_stage) &
    data$cohort_life_stage != "mature_female"
  data$pregnant_fraction_default[not_female] <- 0
  method <- dplyr::case_when(
    not_female ~ "not_mature_female",
    is.na(data$cohort_life_stage) ~ "species_default_whole_herd",
    TRUE ~ "species_default"
  )
  method[beef_cow] <- beef$method_pregnancy
  method[!is.na(data$pregnant_fraction)] <- "supplied"
  data$method_pregnancy <- method
  data
}

#' Share of beef breeding cows giving birth in a year, by IPCC region.
#'
#' IPCC 2019 Refinement Vol 4 Ch 10, Annex 10A.1, Table 10A.2 ("Data for
#' estimating Tier 1 enteric fermentation CH4 emission factors ... for Other
#' cattle"), column "Pregnant, %" of the "Mature Females" rows, pp.
#' 10.106-10.108. Asia and Africa publish two mature-female rows (stall fed
#' and grazing); each takes their mean weighted by the table's own "Day
#' weighted population mix, %" column: Asia (50 x 27 + 65 x 9) / 36, Africa
#' (62 x 17 + 54 x 11) / 28. The livestock_production_defaults "Other Cattle"
#' rate of 0 left every beef cow never pregnant (whep#1440).
#'
#' Two rows are assumed, unverified, and stamped so:
#' * Western Europe: the table has no mature-female row for it. It takes the
#'   80 percent that North America and Eastern Europe both report.
#' * A row whose IPCC region cannot be resolved takes the unweighted mean of
#'   the eight published regions.
#' @noRd
.beef_cow_pregnancy <- function(data) {
  rates <- tibble::tribble(
    ~ipcc_region,          ~rate,                         ~assumed,
    "North America",       0.80,                          FALSE,
    "Western Europe",      0.80,                          TRUE,
    "Eastern Europe",      0.80,                          FALSE,
    "Oceania",             0.81,                          FALSE,
    "Latin America",       0.63,                          FALSE,
    "Asia",                (50 * 27 + 65 * 9) / 36 / 100, FALSE,
    "Africa",              (62 * 17 + 54 * 11) / 28 / 100, FALSE,
    "Middle East",         0.51,                          FALSE,
    "Indian Subcontinent", 0.40,                          FALSE
  )
  region <- rep(NA_character_, nrow(data))
  if (nrow(data) > 0 && .has_gleam_region_key(data)) {
    region <- .add_ipcc_region(.energy_region_frame(data))$region
  }
  row <- match(region, rates$ipcc_region)
  global <- mean(rates$rate[!rates$assumed])
  tibble::tibble(
    pregnant_fraction = dplyr::coalesce(rates$rate[row], global),
    method_pregnancy = dplyr::case_when(
      is.na(row) ~ "ipcc2019_t10a2_mean_assumed",
      rates$assumed[row] ~ "ipcc2019_t10a2_neighbour_assumed",
      TRUE ~ "ipcc2019_t10a2"
    )
  )
}

#' Life stage of each GLEAM cohort.
#'
#' Read from the cohort descriptions in `gleam_livestock_categories`:
#' `"Adult Female"` is milking cows, breeding cows, milking buffalo, milking
#' and breeding ewes and goats; `"Sows"` breeding sows; `"Layers"` laying
#' hens. `"Adult Male"` is bulls, `"Boars"` breeding boars, and `"Adult"` the
#' draft buffalo, booked as mature non-breeding animals because IPCC 2019
#' Table 10A.4 assumes draft bullocks are castrates. Replacement, surplus and
#' fattening animals and broilers are growing.
#'
#' `"mature_female"` takes the species pregnancy rate and no growth,
#' `"mature"` neither, `"growing"` the species growth rate and no pregnancy.
#' @noRd
.cohort_life_stages <- function() {
  tibble::tribble(
    ~cohort,              ~cohort_life_stage,
    "Adult Female",       "mature_female",
    "Sows",               "mature_female",
    "Layers",             "mature_female",
    "Adult Male",         "mature",
    "Boars",              "mature",
    "Adult",              "mature",
    "Replacement Female", "growing",
    "Replacement Male",   "growing",
    "Replacement",        "growing",
    "Surplus Female",     "growing",
    "Surplus Male",       "growing",
    "Fattening",          "growing",
    "Broilers",           "growing"
  )
}

#' TRUE for a mature life stage; FALSE for growing or unknown.
#' @noRd
.is_mature_stage <- function(stage) {
  stage %in% c("mature_female", "mature")
}

#' Attach `cohort_life_stage`, refusing a cohort label it cannot place.
#'
#' A missing cohort and the whole-herd `"All"` stay `NA`, so they keep the
#' species defaults. Any other label outside [.cohort_life_stages()] is a
#' vocabulary the growth and pregnancy rules cannot read, and silently
#' treating it as growing or mature would move the energy balance either way.
#' @noRd
.add_cohort_life_stage <- function(data) {
  stages <- .cohort_life_stages()
  if (!rlang::has_name(data, "cohort")) {
    return(dplyr::mutate(data, cohort_life_stage = NA_character_))
  }
  labels <- unique(data$cohort[!is.na(data$cohort) & data$cohort != "All"])
  unknown <- setdiff(labels, stages$cohort)
  if (length(unknown) > 0) {
    cli::cli_abort(
      c(
        "Unknown livestock {cli::qty(length(unknown))}cohort{?s}:
         {.val {unknown}}.",
        i = "Known cohorts are the GLEAM ones: {.val {stages$cohort}}, or
             {.val All} for a whole-herd row."
      ),
      class = "whep_unknown_cohort"
    )
  }
  data |>
    dplyr::mutate(
      cohort_life_stage = stages$cohort_life_stage[
        match(.data$cohort, stages$cohort)
      ]
    )
}

#' Set activity coefficient based on production system.
#' @noRd
.set_activity_coef <- function(data) {
  if (!rlang::has_name(data, "system")) {
    data <- data |> dplyr::mutate(activity_coef = ca_pasture)
  } else {
    data <- data |>
      dplyr::mutate(
        activity_coef = dplyr::if_else(
          system == "Feedlot",
          ca_feedlot,
          ca_pasture
        )
      )
  }
  if (!rlang::has_name(data, "grazing_distance_km")) {
    data <- data |> dplyr::mutate(grazing_distance_km = 0)
  }
  data
}

#' Join feed characteristics by diet quality.
#' @noRd
.join_feed_characteristics <- function(data) {
  if (!rlang::has_name(data, "diet_quality")) {
    cli::cli_warn(
      "{.arg diet_quality} not provided. Using default DE%."
    )
    data <- data |>
      dplyr::mutate(
        diet_quality = NA_character_,
        method_energy = paste0(
          method_energy,
          "; diet_quality_MISSING"
        )
      )
  }
  has_de <- rlang::has_name(data, "de_percent")

  data <- data |>
    dplyr::left_join(
      feed_characteristics |>
        dplyr::select(
          diet_quality,
          de_percent,
          ndf_percent
        ),
      by = "diet_quality",
      suffix = c("", "_feed")
    )

  if (has_de) {
    data <- data |>
      dplyr::mutate(
        de_percent = dplyr::coalesce(
          de_percent,
          de_percent_feed
        )
      ) |>
      dplyr::select(-de_percent_feed)
  }

  data
}

#' Join temperature adjustment factors.
#'
#' This used to be a `cross_join()` plus a `filter()` on the bin bounds, which
#' silently DROPPED any row whose temperature was `NA`: the bins span
#' `-Inf..Inf`, so only `NA` could fail every one of them, and the row left with
#' it -- taking its animals out of the energy balance without a warning. The bin
#' lookup is now a `findInterval()` that cannot drop a row at all, and a row
#' with no temperature keeps its animals under a declared assumption rather than
#' being refused: see [.assume_missing_temperature()].
#' @noRd
.join_temperature_adjustment <- function(data) {
  data |>
    .assume_missing_temperature() |>
    dplyr::mutate(temp_adjustment = .temp_adjustment_of(temperature_c))
}

#' Declare the temperature assumed for a row that carries none.
#'
#' An absent column has always assumed 15 degrees and stamped it; a hole inside
#' a supplied column is the same absence and takes the same assumption, rather
#' than refusing a row while a wholly absent column is accepted. The assumed
#' value sits inside the thermoneutral bin of `temperature_adjustment`
#' (5-25 degrees), so it adds no cold- or heat-stress term to maintenance
#' energy: it is the least-committal choice, not a measurement.
#' @noRd
.assume_missing_temperature <- function(data) {
  if (!rlang::has_name(data, "temperature_c")) {
    return(
      data |>
        dplyr::mutate(temperature_c = .assumed_temperature_c()) |>
        .stamp_assumption("method_energy", "temp_assumed_15C", TRUE)
    )
  }
  gap <- is.na(data$temperature_c)
  if (!any(gap)) {
    return(data)
  }
  assumed <- .assumed_temperature_c()
  cli::cli_warn(c(
    "!" = "{sum(gap)} row{?s} {?has/have} no {.field temperature_c}.",
    i = "Assumed {assumed} degrees, which is thermoneutral, and stamped it in
         {.field method_energy}.",
    i = "Resolve it upstream, e.g. from {.fun build_cell_climate_zone}."
  ))
  data$temperature_c[gap] <- assumed
  .stamp_assumption(data, "method_energy", "temp_assumed_15C", gap)
}

#' The air temperature assumed when a row carries none.
#' @noRd
.assumed_temperature_c <- function() {
  15
}

#' Cold/thermoneutral/heat adjustment factor for each temperature.
#'
#' `temperature_adjustment` bins are half-open (`temp_min <= t < temp_max`) and
#' contiguous, so the lower bounds alone define them.
#' @noRd
.temp_adjustment_of <- function(temperature_c) {
  bins <- temperature_adjustment |>
    dplyr::arrange(temp_min)
  bins$adjustment_factor[findInterval(temperature_c, bins$temp_min)]
}

#' REM: ratio NE-maintenance to DE consumed.
#' IPCC 2006 Eq 10.14.
#' @noRd
.calc_rem <- function(de_pct) {
  rem <- 1.123 - (4.092e-3 * de_pct) + (1.126e-5 * de_pct^2) - (25.4 / de_pct)
  pmax(0.3, pmin(0.8, rem))
}

#' REG: ratio NE-growth to DE consumed.
#' IPCC 2006 Eq 10.15.
#' @noRd
.calc_reg <- function(de_pct) {
  reg <- 1.164 - (5.160e-3 * de_pct) + (1.308e-5 * de_pct^2) - (37.4 / de_pct)
  pmax(0.2, pmin(0.6, reg))
}
