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
  method <- rlang::arg_match(method, values = "ipcc2019")
  lactation_method <- rlang::arg_match(lactation_method)
  orig_data <- data
  data <- .lve_as_tibble(data)
  data <- .validate_energy_inputs(data)
  data$species_gen <- .get_general_species(data$species)
  data$subcategory <- .get_subcategory(data$species)
  data$method_energy <- rep("IPCC_2019_Tier2", nrow(data))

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

  data$ne_total_maintenance <- data$ne_maintenance +
    data$ne_activity +
    data$ne_lactation +
    data$ne_work +
    data$ne_pregnancy
  data$ne_total_growth <- data$ne_growth + data$ne_wool

  out <- .estimate_gross_energy(data)
  whep_carry_access(out, orig_data)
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
  cfi_eff <- data$cfi
  na_cfi <- is.na(cfi_eff)
  if (any(na_cfi)) {
    cfi_eff[na_cfi] <- data$cfi_mj_day_kg075[na_cfi]
  }
  data$ne_maintenance <- cfi_eff * data$weight^0.75 * (1 + data$temp_adjustment)
  data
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
  is_sg <- !is.na(data$species_gen) & data$species_gen %in% c("Sheep", "Goats")
  base_act <- data.table::fifelse(
    is_sg,
    data$activity_coef * data$weight,
    data$activity_coef * data$ne_maintenance
  )
  data$ne_activity <- base_act +
    walking_cost * data$weight * data$grazing_distance_km
  data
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
  milk <- data$milk_yield_kg_day
  ml <- .lactation_equation(
    milk,
    data$protein_percent,
    data$lactose_percent,
    data$species_gen,
    lactation_method
  )
  ne_lac <- numeric(nrow(data))
  idx_nrc <- which(ml == "nrc2001_milk_composition")
  if (length(idx_nrc) > 0L) {
    ne_lac[idx_nrc] <- milk[idx_nrc] *
      (0.389 *
        data$fat_percent[idx_nrc] +
        0.229 * data$protein_percent[idx_nrc] +
        0.165 * data$lactose_percent[idx_nrc])
  }
  idx_ev <- which(ml == "ipcc2019_eq10_9_default_ev")
  if (length(idx_ev) > 0L) {
    ev <- dplyr::if_else(data$species_gen[idx_ev] == "Sheep", 4.6, 3.0)
    ne_lac[idx_ev] <- milk[idx_ev] * ev
  }
  idx_10_8 <- which(ml == "ipcc2019_eq10_8")
  if (length(idx_10_8) > 0L) {
    ne_lac[idx_10_8] <- milk[idx_10_8] *
      (1.47 + 0.40 * data$fat_percent[idx_10_8])
  }
  data$method_lactation <- ml
  data$ne_lactation <- ne_lac
  data
}

#' Pick the NEl equation for each row.
#' @noRd
.lactation_equation <- function(milk, protein, lactose, species_gen, method) {
  n <- length(milk)
  out <- rep("none", n)
  pos <- which(!is.na(milk) & milk > 0)
  if (length(pos) == 0L) {
    return(out)
  }
  eq <- rep("ipcc2019_eq10_8", length(pos))
  sg <- species_gen[pos]
  eq[!is.na(sg) & sg %in% c("Sheep", "Goats")] <- "ipcc2019_eq10_9_default_ev"
  if (identical(method, "milk_composition")) {
    pr <- protein[pos]
    la <- lactose[pos]
    has_comp <- !is.na(pr) & !is.na(la) & pr > 0 & la > 0
    eq[has_comp] <- "nrc2001_milk_composition"
  }
  out[pos] <- eq
  out
}

#' NEwool: IPCC Eq 10.12.
#' @noRd
.calc_energy_wool <- function(data) {
  ev_wool <- livestock_constants$ev_wool_mj_kg
  ne_wool <- numeric(nrow(data))
  is_sheep <- which(!is.na(data$species_gen) & data$species_gen == "Sheep")
  if (length(is_sheep) > 0L) {
    wool <- data$wool_production_kg_yr[is_sheep]
    wool[is.na(wool)] <- 0
    ne_wool[is_sheep] <- wool / 365 * ev_wool
  }
  data$ne_wool <- ne_wool
  data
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
  cw_eff <- data$work_coef
  na_cw <- is.na(cw_eff)
  if (any(na_cw)) {
    cw_eff[na_cw] <- data$cw[na_cw]
  }
  cw_eff[is.na(cw_eff)] <- 0
  data$ne_work <- cw_eff * data$ne_maintenance * data$work_hours_day
  if (rlang::has_name(data, "work_hours_set_by_caller")) {
    .warn_inert_work_hours(data, cw_eff)
    data$work_hours_set_by_caller <- NULL
  }
  data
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
.warn_inert_work_hours <- function(data, cw_effective = data$cw_effective) {
  if (!rlang::has_name(data, "work_hours_set_by_caller")) {
    return(invisible(NULL))
  }
  set_by <- data$work_hours_set_by_caller
  if (!any(set_by, na.rm = TRUE)) {
    return(invisible(NULL))
  }
  inert <- set_by &
    !is.na(data$work_hours_day) &
    data$work_hours_day > 0 &
    cw_effective == 0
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
  data$ne_pregnancy <- data$cp * data$ne_maintenance * data$pregnant_fraction
  data
}

#' NEg: IPCC Eq 10.6.
#' @noRd
.calc_energy_growth <- function(data) {
  data$ne_growth <- data$weight_gain_kg_day * data$energy_content_gain_mj_kg
  data
}

#' GE from NE components: IPCC Eq 10.16.
#' @noRd
.estimate_gross_energy <- function(data) {
  default_de <- livestock_constants$default_de_percent
  if (!rlang::has_name(data, "de_percent")) {
    de <- rep(default_de, nrow(data))
  } else {
    de <- .validate_de_pct(data$de_percent)
    na_de <- is.na(de)
    if (any(na_de)) {
      de[na_de] <- default_de
    }
  }
  rem <- .calc_rem(de)
  reg <- .calc_reg(de)
  data$de_percent <- de
  data$rem <- rem
  data$reg <- reg
  data$gross_energy <- (data$ne_total_maintenance /
    rem +
    data$ne_total_growth / reg) /
    (de / 100)
  data
}

# Private helpers ----

#' Normalize input frame to an ungrouped tibble, preserving access provenance.
#' @noRd
.lve_as_tibble <- function(data) {
  if (!is.data.frame(data)) {
    cli::cli_abort(
      "{.arg data} must be a data frame, not {.obj_type_friendly {data}}.",
      class = "whep_invalid_input"
    )
  }
  nms <- names(data)
  if (!is.null(nms) && anyDuplicated(nms) > 0L) {
    dups <- unique(nms[duplicated(nms)])
    cli::cli_abort(
      "Column name{?s} must not be duplicated: {.val {dups}}.",
      class = "whep_invalid_input"
    )
  }
  if (
    tibble::is_tibble(data) &&
      !dplyr::is_grouped_df(data) &&
      is.null(attr(data, ".internal.selfref", exact = TRUE)) &&
      is.null(attr(data, "sorted", exact = TRUE))
  ) {
    return(whep_carry_access(data))
  }
  src <- if (data.table::is.data.table(data)) {
    data.table::copy(data)
  } else {
    data
  }
  cols <- .subset(src, seq_along(src))
  names(cols) <- if (is.null(nms)) character(length(cols)) else nms
  out <- tibble::new_tibble(cols, nrow = nrow(src))
  whep_carry_access(out, data)
}

#' Validate required columns, types, finiteness, and physical bounds.
#' @noRd
.validate_energy_inputs <- function(data) {
  if (!rlang::has_name(data, "species")) {
    cli::cli_abort(
      "Missing required column {.field species}.",
      class = "whep_missing_column"
    )
  }
  sp <- data$species
  valid_sp <- is.character(sp) ||
    is.factor(sp) ||
    (is.logical(sp) && all(is.na(sp)))
  if (!valid_sp) {
    cli::cli_abort(
      "Column {.field species} must be character, not
       {.obj_type_friendly {sp}}.",
      class = "whep_invalid_input"
    )
  }

  bounds <- list(
    weight = c(0, Inf),
    cfi = c(0, Inf),
    milk_yield_kg_day = c(0, Inf),
    fat_percent = c(0, 100),
    protein_percent = c(0, 100),
    lactose_percent = c(0, 100),
    weight_gain_kg_day = c(0, Inf),
    work_hours_day = c(0, 24),
    work_coef = c(0, Inf),
    pregnant_fraction = c(0, 1),
    wool_production_kg_yr = c(0, Inf),
    grazing_distance_km = c(0, Inf),
    ndf_percent = c(0, 100),
    de_percent = c(0, 100),
    temperature_c = c(-Inf, Inf)
  )

  present <- intersect(names(bounds), names(data))
  for (col in present) {
    val <- .validate_energy_num_col(
      data[[col]],
      col = col,
      lower = bounds[[col]][[1L]],
      upper = bounds[[col]][[2L]],
      strict_lower = identical(col, "de_percent")
    )
    if (is.logical(data[[col]])) {
      data[[col]] <- val
    }
  }
  data
}

#' Validate one numeric energy input column for type, finiteness, and range.
#' @noRd
.validate_energy_num_col <- function(
  x,
  col,
  lower,
  upper,
  strict_lower = FALSE
) {
  if (is.logical(x) && all(is.na(x))) {
    return(as.numeric(x))
  }
  if (!is.numeric(x)) {
    cli::cli_abort(
      "Column {.field {col}} must be numeric, not {.obj_type_friendly {x}}.",
      class = "whep_invalid_energy_input"
    )
  }
  if (any(is.nan(x)) || any(is.infinite(x))) {
    cli::cli_abort(
      "Column {.field {col}} must not contain {.val NaN} or infinite values.",
      class = "whep_invalid_energy_input"
    )
  }
  fin <- !is.na(x)
  if (!any(fin)) {
    return(x)
  }
  rng <- range(x[fin])
  too_low <- if (strict_lower) rng[[1L]] <= lower else rng[[1L]] < lower
  too_high <- rng[[2L]] > upper
  if (too_low || too_high) {
    op <- if (strict_lower) ">" else ">="
    range_txt <- if (is.finite(upper)) {
      paste0(op, " ", lower, " and <= ", upper)
    } else {
      paste0(op, " ", lower)
    }
    cli::cli_abort(
      "Column {.field {col}} has out-of-range value{?s}
       (must be {range_txt}).",
      class = "whep_invalid_energy_input"
    )
  }
  x
}

#' Validate digestible energy percentage vector against (0, 100].
#' @noRd
.validate_de_pct <- function(de_pct) {
  .validate_energy_num_col(
    de_pct,
    col = "de_percent",
    lower = 0,
    upper = 100,
    strict_lower = TRUE
  )
}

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
    !stringr::str_detect(u, "(?i)non[-_ ]?dairy")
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
  if (length(s) == 0L) {
    return(logical())
  }
  u <- unique(s)
  hit <- stringr::str_detect(u, "(?i)\\bcamelids?(_other)?\\b")
  hit[match(s, u)]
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
  other_camelid <- .is_other_camelid(u)
  mapped <- dplyr::case_when(
    stringr::str_detect(u, "(?i)\\bcattle\\b") ~ "Cattle",
    stringr::str_detect(u, "(?i)\\bbuffalo(e?s)?\\b") ~ "Buffalo",
    stringr::str_detect(u, "(?i)\\bsheep\\b") ~ "Sheep",
    stringr::str_detect(u, "(?i)\\bgoats?\\b") ~ "Goats",
    stringr::str_detect(u, "(?i)\\b(pigs?|pigmeat|swine|hogs?)\\b") ~ "Swine",
    stringr::str_detect(
      u,
      "(?i)\\b(poultry|chickens?|hens?|ducks?|geese|goose|turkeys?)\\b"
    ) ~
      "Poultry",
    stringr::str_detect(u, "(?i)\\bhorses?\\b") ~ "Horses",
    camelid_mapping == "distinct" & other_camelid ~ "Camelids, other",
    stringr::str_detect(u, "(?i)\\bcamels?\\b") | other_camelid ~ "Camels",
    stringr::str_detect(
      u,
      "(?i)\\b(mules?|ass(es)?|donkeys?|donkeys?_mules?)\\b"
    ) ~
      "Mules and Asses",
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
  is_cb <- stringr::str_detect(u, "(?i)Cattle|Buffalo")
  mapped <- dplyr::case_when(
    is_cb & .is_dairy(u) ~ "Dairy",
    is_cb ~ "Non-Dairy",
    TRUE ~ "All"
  )
  mapped[match(s, u)]
}

#' Join animal weights with regional fallback.
#' @noRd
.join_weights <- function(data) {
  if (!rlang::has_name(data, "weight")) {
    data$weight <- rep(NA_real_, nrow(data))
  }
  has_reg <- .has_gleam_region_key(data)
  if (has_reg) {
    data$gleam_region <- .gleam_region_of(.energy_region_frame(data))
  }
  miss <- which(is.na(data$weight))
  if (length(miss) == 0L) {
    return(data)
  }

  reg_wts <- gleam_animal_weights |>
    dplyr::summarise(
      weight_kg = mean(.data$weight_kg, na.rm = TRUE),
      .by = c("region", "species", "cohort")
    )
  global_wts <- reg_wts[reg_wts$region == "Global", , drop = FALSE]

  filled <- rep(NA_real_, length(miss))
  sp_m <- data$species_gen[miss]
  co_m <- if (rlang::has_name(data, "cohort")) {
    data$cohort[miss]
  } else {
    rep(NA_character_, length(miss))
  }
  if (has_reg) {
    key_df <- tibble::new_tibble(
      list(
        region = data$gleam_region[miss],
        species = sp_m,
        cohort = co_m
      ),
      nrow = length(miss)
    )
    km <- .lve_key_index(key_df, c("region", "species", "cohort"))
    k <- km$keys
    ok_k <- !is.na(k$region) & !is.na(k$species) & !is.na(k$cohort)
    reg_hit <- rep(NA_real_, nrow(k))
    if (any(ok_k)) {
      reg_hit[ok_k] <- reg_wts$weight_kg[match(
        paste(k$region[ok_k], k$species[ok_k], k$cohort[ok_k], sep = "\r"),
        paste(reg_wts$region, reg_wts$species, reg_wts$cohort, sep = "\r")
      )]
    }
    filled <- reg_hit[km$idx]
  }
  still <- is.na(filled)
  if (any(still)) {
    filled[still] <- .lve_map_pair(
      sp_m[still],
      co_m[still],
      function(sp, co) {
        ok_g <- !is.na(sp) & !is.na(co)
        out <- rep(NA_real_, length(sp))
        if (any(ok_g)) {
          out[ok_g] <- global_wts$weight_kg[match(
            paste(sp[ok_g], co[ok_g], sep = "\r"),
            paste(global_wts$species, global_wts$cohort, sep = "\r")
          )]
        }
        out
      }
    )
  }
  data$weight[miss] <- filled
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
    return(data)
  }
  if (rlang::has_name(data, "year") && .has_gleam_region_key(data)) {
    key_cols <- intersect(
      c("polity_code", "reporting_polity_code", "area_code", "year", "iso3"),
      names(data)
    )
    km <- .lve_key_index(data, key_cols)
    resolved <- tryCatch(
      .ensure_polity_key(km$keys),
      error = function(e) NULL
    )
    if (!is.null(resolved)) {
      return(vctrs::vec_slice(resolved, km$idx))
    }
  }
  data
}

#' Join energy coefficients by species and subcategory.
#' @noRd
.join_energy_coefs <- function(data) {
  coefs <- ipcc_tier2_energy_coefs
  idx <- .lve_map_pair(
    data$species_gen,
    data$subcategory,
    function(sg, sub) {
      ok_c <- !is.na(sg) & !is.na(sub)
      out <- rep(NA_integer_, length(sg))
      if (any(ok_c)) {
        out[ok_c] <- match(
          paste(sg[ok_c], sub[ok_c], sep = "\r"),
          paste(coefs$category, coefs$subcategory, sep = "\r")
        )
      }
      out
    }
  )
  data$cfi_mj_day_kg075 <- coefs$cfi_mj_day_kg075[idx]
  data$ca_pasture <- coefs$ca_pasture[idx]
  data$ca_feedlot <- coefs$ca_feedlot[idx]
  data$cp <- coefs$cp[idx]
  data$cw <- coefs$cw[idx]
  data$energy_content_gain_mj_kg <- coefs$energy_content_gain_mj_kg[idx]
  data
}

#' Ensure all optional production columns exist as NA.
#'
#' Normalizes to a plain tibble first so direct calls with a `data.table`
#' do not crash on `[<-.data.table` or mutate the caller's table (whep#1136).
#' @noRd
.ensure_production_cols <- function(data) {
  data <- .lve_as_tibble(data)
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
  if (length(missing) > 0L) {
    data[missing] <- NA_real_
  }
  data
}

#' Join production defaults and fill missing values.
#'
#' `livestock_production_defaults` holds one growth rate and one pregnancy
#' rate per species, but the energy balance is solved per GLEAM cohort. Both
#' defaults are therefore filled by the cohort's life stage
#' (`.cohort_life_stages()`), following IPCC 2019 Refinement Vol 4 Ch 10:
#' weight gain "may be assumed to be zero for mature animals" and the share of
#' females giving birth "is only relevant for mature females" (p. 10.18), and
#' NEp is weighted by "the portion of the mature females that actually go
#' through gestation in a year" (p. 10.28). So a mature cohort takes a gain of
#' zero, and only a mature-female cohort takes the species pregnancy rate.
#' Before whep#1440 every cohort took both, so breeding cows and bulls grew
#' 0.5 kg/day for life and bulls and calves were 90% pregnant in dairy herds.
#' Beef breeding cows take the regional IPCC rate instead of the species
#' default of zero (`.beef_cow_pregnancy()`). A row with no cohort (or the
#' whole-herd `"All"`) keeps the species default. A value the caller supplied
#' is always kept. `method_pregnancy` records which rule set each row.
#' @noRd
.join_production_defaults <- function(data) {
  defaults <- livestock_production_defaults
  defaults_key <- .lve_map_pair(
    data$species,
    data$species_gen,
    function(sp, sg) {
      dplyr::case_when(
        .is_dairy(sp) & sg == "Cattle" ~ "Dairy Cattle",
        sg == "Cattle" ~ "Other Cattle",
        TRUE ~ sg
      )
    }
  )
  data <- .add_cohort_life_stage(data)
  def_idx <- match(defaults_key, defaults$category)

  preg_def <- defaults$pregnant_fraction[def_idx]
  preg <- .lve_pregnancy_default(data, defaults_key, preg_def)
  data$method_pregnancy <- preg$method_pregnancy

  # Remember whether the caller set the working hours themselves, before the
  # coalesce below makes that indistinguishable from the species default.
  # `.calc_energy_work()` warns only about hours the caller asked for (#210).
  data$work_hours_set_by_caller <- !is.na(data$work_hours_day)

  milk <- data$milk_yield_kg_day
  milk[is.na(milk)] <- 0
  data$milk_yield_kg_day <- milk

  data$fat_percent <- .lve_fill_na(
    data$fat_percent,
    defaults$fat_percent[def_idx]
  )
  data$protein_percent <- .lve_fill_na(
    data$protein_percent,
    defaults$protein_percent[def_idx]
  )
  data$lactose_percent <- .lve_fill_na(
    data$lactose_percent,
    defaults$lactose_percent[def_idx]
  )

  wg_def <- defaults$weight_gain_kg_day[def_idx]
  wg_def[.is_mature_stage(data$cohort_life_stage)] <- 0
  wg_def[is.na(wg_def)] <- 0
  data$weight_gain_kg_day <- .lve_fill_na(data$weight_gain_kg_day, wg_def)

  wh_def <- defaults$work_hours_day[def_idx]
  wh_def[is.na(wh_def)] <- 0
  data$work_hours_day <- .lve_fill_na(data$work_hours_day, wh_def)

  pf_def <- preg$pregnant_fraction_default
  pf_def[is.na(pf_def)] <- 0
  data$pregnant_fraction <- .lve_fill_na(data$pregnant_fraction, pf_def)
  data
}

#' Replace `NA` entries of `x` with `fallback`.
#' @noRd
.lve_fill_na <- function(x, fallback) {
  if (is.logical(x) && is.numeric(fallback)) {
    x <- as.numeric(x)
  }
  miss <- is.na(x)
  if (any(miss)) {
    x[miss] <- fallback[miss]
  }
  x
}

#' Pregnancy default by life stage, recorded in `method_pregnancy`.
#' @noRd
.lve_pregnancy_default <- function(data, defaults_key, preg_def) {
  stage <- data$cohort_life_stage
  beef_cow <- !is.na(defaults_key) &
    defaults_key == "Other Cattle" &
    !is.na(stage) &
    stage == "mature_female"
  not_female <- !is.na(stage) & stage != "mature_female"
  preg_def[not_female] <- 0
  method <- rep("species_default", nrow(data))
  method[is.na(stage)] <- "species_default_whole_herd"
  method[not_female] <- "not_mature_female"
  if (any(beef_cow)) {
    beef <- .beef_cow_pregnancy(vctrs::vec_slice(data, which(beef_cow)))
    preg_def[beef_cow] <- beef$pregnant_fraction
    method[beef_cow] <- beef$method_pregnancy
  }
  method[!is.na(data$pregnant_fraction)] <- "supplied"
  list(pregnant_fraction_default = preg_def, method_pregnancy = method)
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
  if (nrow(data) > 0L) {
    if (rlang::has_name(data, "gleam_region")) {
      region <- .lve_gleam_to_ipcc_region(data$gleam_region)
    } else if (.has_gleam_region_key(data)) {
      region <- .lve_ipcc_region_of(.energy_region_frame(data))
    }
  }
  row <- match(region, rates$ipcc_region)
  global <- mean(rates$rate[!rates$assumed])
  pf <- rates$rate[row]
  pf[is.na(pf)] <- global
  mp <- rep("ipcc2019_t10a2", nrow(data))
  mp[is.na(row)] <- "ipcc2019_t10a2_mean_assumed"
  mp[!is.na(row) & rates$assumed[row]] <- "ipcc2019_t10a2_neighbour_assumed"
  tibble::new_tibble(
    list(pregnant_fraction = pf, method_pregnancy = mp),
    nrow = nrow(data)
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
#' species defaults. Any other label outside `.cohort_life_stages()` is a
#' vocabulary the growth and pregnancy rules cannot read, and silently
#' treating it as growing or mature would move the energy balance either way.
#' @noRd
.add_cohort_life_stage <- function(data) {
  stages <- .cohort_life_stages()
  if (!rlang::has_name(data, "cohort")) {
    data$cohort_life_stage <- rep(NA_character_, nrow(data))
    return(data)
  }
  u_cohorts <- unique(data$cohort)
  labels <- u_cohorts[!is.na(u_cohorts) & u_cohorts != "All"]
  unknown <- setdiff(labels, stages$cohort)
  if (length(unknown) > 0L) {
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
  data$cohort_life_stage <- stages$cohort_life_stage[
    match(data$cohort, stages$cohort)
  ]
  data
}

#' Set activity coefficient based on production system.
#' @noRd
.set_activity_coef <- function(data) {
  if (!rlang::has_name(data, "system")) {
    data$activity_coef <- data$ca_pasture
  } else {
    sys <- data$system
    data$activity_coef <- data.table::fifelse(
      sys == "Feedlot",
      data$ca_feedlot,
      data$ca_pasture,
      na = NA_real_
    )
  }
  if (!rlang::has_name(data, "grazing_distance_km")) {
    data$grazing_distance_km <- rep(0, nrow(data))
  }
  data
}

#' Join feed characteristics by diet quality.
#' @noRd
.join_feed_characteristics <- function(data) {
  if (!rlang::has_name(data, "diet_quality")) {
    if (nrow(data) > 0L) {
      cli::cli_warn(
        "{.arg diet_quality} not provided. Using default DE%."
      )
    }
    data$diet_quality <- rep(NA_character_, nrow(data))
    data <- .stamp_assumption(
      data,
      "method_energy",
      "diet_quality_MISSING",
      TRUE
    )
  }
  idx <- match(data$diet_quality, feed_characteristics$diet_quality)
  de_feed <- feed_characteristics$de_percent[idx]
  if (rlang::has_name(data, "de_percent")) {
    data$de_percent <- .lve_fill_na(data$de_percent, de_feed)
  } else {
    data$de_percent <- de_feed
  }
  ndf_feed <- feed_characteristics$ndf_percent[idx]
  if (rlang::has_name(data, "ndf_percent")) {
    data$ndf_percent <- .lve_fill_na(data$ndf_percent, ndf_feed)
  } else {
    data$ndf_percent <- ndf_feed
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
#' being refused: see `.assume_missing_temperature()`.
#' @noRd
.join_temperature_adjustment <- function(data) {
  data <- .assume_missing_temperature(data)
  data$temp_adjustment <- .temp_adjustment_of(data$temperature_c)
  data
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
    data$temperature_c <- rep(.assumed_temperature_c(), nrow(data))
    return(.stamp_assumption(data, "method_energy", "temp_assumed_15C", TRUE))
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
  ord <- order(temperature_adjustment$temp_min)
  temperature_adjustment$adjustment_factor[ord][
    findInterval(temperature_c, temperature_adjustment$temp_min[ord])
  ]
}

#' REM: ratio NE-maintenance to DE consumed.
#' IPCC 2006 Eq 10.14.
#' @noRd
.calc_rem <- function(de_pct) {
  de_pct <- .validate_de_pct(de_pct)
  rem <- 1.123 - (4.092e-3 * de_pct) + (1.126e-5 * de_pct^2) - (25.4 / de_pct)
  pmax(0.3, pmin(0.8, rem))
}

#' REG: ratio NE-growth to DE consumed.
#' IPCC 2006 Eq 10.15.
#' @noRd
.calc_reg <- function(de_pct) {
  de_pct <- .validate_de_pct(de_pct)
  reg <- 1.164 - (5.160e-3 * de_pct) + (1.308e-5 * de_pct^2) - (37.4 / de_pct)
  pmax(0.2, pmin(0.6, reg))
}
