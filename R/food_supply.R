# Per-capita food supply for the SJOS-N nourishment "just" axis (Module 3,
# Task 3.1). Protein is the SJOS-N nourishment axis; dietary energy is carried
# as a secondary cross-check only. The default "whep_native" method builds the
# supply from the WHEP commodity-balance food element (tonnes) and the
# whep::biomass_coefs nutrition coefficients, divided by national population.
# The "faostat_fbs" method instead consumes FAOSTAT Food Balance Sheet
# per-capita supply directly (the nourishment cross-check / sensitivity of
# locked plan decision 7).
#
# Wiring (#413): with no `data$fbs_supply` injected, "faostat_fbs" reads the
# per-capita elements from the same two FBS pins `build_commodity_balances()`
# and `read_fbs_population()` read -- item 2901 Grand Total, elements 664
# (kcal/capita/day) and 674 (protein g/capita/day), and item 2501 / element 511
# population. `R/read_raw_inputs.R`'s `cb_elements` allow-list still drops them
# from the CBS extraction; this reader goes to the raw pins instead, so the CBS
# build is untouched. The FAOSTAT-area -> bucket resolution, the aggregate
# exclusion (area 351 China, #939) and the new-over-old vintage rule are those
# of `read_fbs_population()`, not a new mapping.

#' Build per-capita food supply for the nourishment axis.
#'
#' @description
#' Assembles per-capita protein and dietary-energy supply, the state variable
#' for the SJOS-N nourishment ("just") axis. Protein is the SJOS-N nourishment
#' axis; dietary energy is a secondary cross-check. The default `"whep_native"`
#' method multiplies the WHEP commodity-balance food element (tonnes fresh
#' matter, per `year`, `polity_code`, `item_cbs_code`) by the per-item nutrition
#' coefficients in `whep::biomass_coefs` and divides by national population.
#' Protein per kilogram fresh matter is nitrogen times 6.25
#' (nitrogen-to-protein factor), on the basis selected by `protein_basis`.
#' The nitrogen density is `N_kgN_kgFM` where available, otherwise
#' `Product_kgN_kgDM * Product_kgDM_kgFM`. `Edible_N_kgFM` is not read: it is
#' empty in every coefficient row, upstream as well as in the packaged data, so
#' the edible basis is derived from `Edible_portion` instead of stored
#' redundantly. `N_kgN_kgFM` must be a **food-composition** density for this to
#' mean anything, because `food_t` for a processed FBS item is the primary
#' equivalent of the products actually eaten: a whole-grain nitrogen density on
#' that mass counts milling offal as food. Five cereal rows carried the
#' agronomic value instead, and others a bare literal; [biomass_coefs] names
#' both sets and what became of each (#1096: `Olive`, `Rye` and `Honey` now
#' follow their food-composition rows, `Maize` and `Oats` carry FAOSTAT's
#' FBS density, `Rice` is unchanged).
#' `Wheat` was the largest, at 1.27x FAOSTAT FBS world
#' protein until #796, and now ships on the **flour basis**, 93 g of protein
#' per kg, sourced and measured in [biomass_coefs].
#'
#' Four additional CBS-reachable food rows still ship the source workbook's
#' agronomic `Product_kgN_kgDM * Product_kgDM_kgFM` formula in `N_kgN_kgFM`
#' (#1096): `Barley` (item 2513, 103.0 g protein per kg against 75.3 g per kg
#' in the 2010 FAOSTAT FBS World row), `Millet` (2517, 84.9 against 82.6),
#' `Canary grass` (2520 `Cereals, Other`, 100.1 against 98.0), and `Rape`
#' (2558, 181.9 against 145.7 over countries reporting both food and protein,
#' or 57.0 on the World row because India reports food with zero protein).
#' Thirty CBS-reachable non-food rows (oilseed cakes, brans, whey, straw,
#' grass, wood, wool) have `N_kgN_kgFM = NA` and silently coalesce to
#' `Product_kgN_kgDM * Product_kgDM_kgFM` if ever supplied with positive
#' `food_t`, and twelve CBS-reachable food rows carry `N_kgN_kgFM = 0`
#' (refined sugars, vegetable oils, animal fats, alcoholic beverages).
#' `N_kgN_kgFM` is also read by [create_n_prov_destiny()], which protects
#' `Wheat`, `Rye`, `Maize`, and `Oats` back onto agronomic product nitrogen
#' for non-food flows. Full food-versus-harvested-product contracts and
#' nutrition-block provenance remain open under #1096.
#'
#' Energy per kilogram
#' fresh matter follows `GE_product_edible_portion_MJ_kgFM`, then
#' `GE_product_MJ_kgFM` (MJ per kg fresh matter), converted to kilocalories via
#' `MJ / 0.004184`. The energy term is GROSS (combustion) energy, not Atwater
#' metabolisable energy, and so is only a secondary cross-check for SJOS-N;
#' Atwater factors could refine it (O-B). Food items with no protein
#' coefficient after the coalesce chain are excluded with a warning naming the
#' count and a few examples (the residual gap-fill, O-B), never silently
#' dropped.
#'
#' An FBS item that covers several species reaches `biomass_coefs` through
#' one representative `Name_biomass` in [items_full]. For FBS 2551 `Nuts and
#' products`, ten species reached through `Almonds`, that one row is not
#' representative: on FAO's own food-composition factors for the FBS, protein
#' per 100 g of nut in shell runs from 1.8 g (chestnuts) to 10.3 g
#' (pistachios), and almonds sit near the top at 8.0 (FAO, *Food balance
#' sheets: a handbook*, Rome, 2001, Annex I, PDF page 65,
#' <https://www.fao.org/4/x9892e/x9892e00.pdf>). With
#' `basket = "fao_composition"` (default) the protein density of 2551 is those
#' ten factors weighted by 2010 world production of each species (FAOSTAT
#' production, element 5510, area 351 excluded), 64.7 g per kg against 80 for
#' almonds alone (#1453). It replaces the protein term only, and only on the
#' `"edible_portion"` basis, whose meaning (edible protein per kg of commodity)
#' is what FAO's in-shell factor is. Energy keeps the representative row: FAO's
#' factor is dietary energy, not the gross energy this function carries.
#' Against the pre-2014 FBS, which FAO built from these same factors on what
#' each country actually ate, the basket gives 0.98x 2010 world nut protein over
#' 130 countries, against 1.21x for almonds alone. The world basket moves
#' little over time (61 g/kg on 1961 production, 66 on 2024).
#' `"representative_species"` keeps the single-species coefficient, for
#' continuity and sensitivity analysis.
#'
#' The `"faostat_fbs"` method is FAOSTAT's own per-capita supply, the
#' independent benchmark for the default. With `data$fbs_supply` injected it is
#' returned unchanged. Otherwise it is read from the `faostat-fbs-old`
#' (1961-2013) and `faostat-fbs-new` (2010-2023) pins: protein and dietary
#' energy per capita per day from item 2901 "Grand Total" (elements 674 and
#' 664), which FAOSTAT reports directly, and population from item 2501
#' (element 511, thousands, converted to persons). FAOSTAT's energy element is
#' dietary energy as FAOSTAT derives it from food composition, not the gross
#' (combustion) energy of `"whep_native"`, so the two methods' energy columns
#' are not like for like. FAOSTAT areas are
#' resolved onto `polity_code` exactly as [read_fbs_population()] resolves them:
#' year by year, dropping any area that resolves to no polity (the regional
#' aggregates and area 351 "China", the aggregate over areas 41, 96, 128 and
#' 214, #939); where more than one FAOSTAT area lands on a polity-year the
#' per-capita values are population-weighted. `faostat-fbs-new` wins an
#' overlapping `(year, polity_code)`. The old pin follows FAOSTAT's pre-2014
#' FBS methodology and the new one the revised methodology, so a series
#' crossing 2010 changes vintage there.
#'
#' An area with food but no `population` row has no denominator, so it is
#' absent from the output rather than wrong in it. Those areas are **named at
#' runtime** in a warning, with the share of food protein that leaves with
#' them, because which areas they are moves with every refresh of the
#' `gdp-population` pin and of the food input: this sentence carried a count of
#' 15 that was already 16 by the time #644 measured it. Read the warning, not a
#' number in the documentation.
#'
#' For orientation only, the areas with food protein and no population row in
#' any year, measured against the `faostat-fbs-new` pin over the population
#' pin's 1850-2021 span, are 13, headed by the `China` aggregate (351), `Sudan`
#' (276) and `South Sudan` (277), then Comoros, New Caledonia, Bhutan and the
#' small island states. Two of those are known open issues rather than data
#' gaps: 351 is the aggregate whose members carry population separately, and
#' 151 `Netherlands Antilles` is #787.
#' `options(whep.warn_missing_population = FALSE)` silences the warning.
#'
#' @param method Supply source: `"whep_native"` (default, commodity-balance
#'   food tonnes times `whep::biomass_coefs` divided by population) or
#'   `"faostat_fbs"` (FAOSTAT FBS per-capita supply, injected or read from
#'   the FBS pins).
#' @param data Named list of injected inputs. For `"whep_native"`:
#'   `cbs_food` (`year`, `polity_code`, `item_cbs_code`, `food_t`; legacy
#'   `area_code` is resolved at Boundary 1 via `.ensure_polity_key()`) and
#'   `population` (`year`, `polity_code`, `population`) are required,
#'   `biomass_coefs` / `items_full` override the packaged
#'   `whep::biomass_coefs` / `whep::items_full`, and optional `fbs_coverage`
#'   supplies the `(year, polity_code)` pairs backed by a FAOSTAT Food Balance
#'   Sheet (legacy `area_code` is resolved year-aware at Boundary 1; an
#'   optional logical `has_fbs` column restricts coverage to `TRUE` rows, and
#'   any `(year, polity_code)` table such as [read_fbs_population()] or
#'   `build_food_supply(method = "faostat_fbs")` works directly). When
#'   `fbs_coverage` is supplied, every polity-year is stamped `"fbs_anchored"`
#'   or `"whep_assembled"` in `food_balance_source`; when absent, it is stamped
#'   `"unknown"` (#1563). For `protein_basis = "fbs_polity"`, optional
#'   `fbs_protein_density` supplies per-`(year, polity_code, item_cbs_code)`
#'   implied densities (`protein_g_kg_fm`, g protein per kg fresh matter; legacy
#'   `area_code` resolves year-aware at Boundary 1); otherwise densities are
#'   built via [build_fbs_protein_density()] from `fbs_old`/`fbs_new` or the
#'   FAOSTAT FBS pins. For `"faostat_fbs"`:
#'   `fbs_supply` (`year`, `polity_code`, `protein_g_cap_day`,
#'   `energy_kcal_cap_day`, `population`) is returned on native `polity_code` if
#'   supplied; otherwise `fbs_old` and/or `fbs_new`, the raw pins in their own
#'   long FAOSTAT layout (`Area Code`, `Item Code`, `Element Code`, `Year`,
#'   `Value`), replace the [whep_read_file()] read of whichever is absent.
#' @param protein_basis Protein density basis for `"whep_native"` only:
#'   `"edible_portion"` (default) scales the world food-composition nitrogen
#'   density (`biomass_coefs$N_kgN_kgFM`, falling back to product nitrogen) by
#'   `Edible_portion`, which is correct when `food_t` is commodity mass while
#'   the density applies to the edible part;
#'   `"whole_commodity"` applies no edible scaling, the behaviour before this
#'   argument existed, kept for continuity and sensitivity analysis;
#'   `"product_nitrogen"` uses the agronomic `Product_kgN_kgDM` for both the
#'   edible and inedible fractions, scaled by `Edible_portion`, ignoring
#'   `N_kgN_kgFM`;
#'   `"fbs_polity"` (#1593) uses per-`(year, polity_code, item_cbs_code)`
#'   implied densities from FAOSTAT Food Balance Sheets (via
#'   `data$fbs_protein_density` or [build_fbs_protein_density()]), falling back
#'   to the `"edible_portion"` world density only for polity-item rows absent
#'   from FBS and recording the FBS-sourced protein share in
#'   `fbs_protein_density_share`. Aborts with class `whep_absent_input` if an
#'   explicitly supplied `data$fbs_protein_density` matches zero rows of a
#'   non-empty `data$cbs_food`. A missing `Edible_portion` counts as 1.
#' @param basket Protein density of multi-species FBS items, for
#'   `"whep_native"` with `protein_basis = "edible_portion"` (and the world
#'   fallback under `"fbs_polity"`) only:
#'   `"fao_composition"` (default) weights FAO's FBS food-composition factors
#'   per species by world production (today FBS 2551 `Nuts and products`);
#'   `"representative_species"` uses the one `biomass_coefs` row that
#'   [items_full] bridges the item to.
#' @param non_fbs Treatment of `"whep_native"` polity-years with no FAOSTAT
#'   Food Balance Sheet behind their commodity balance (#1563): `"keep"`
#'   (default) retains every polity-year with its `food_balance_source` and
#'   `food_item_count` stamps, leaving every numeric output unchanged;
#'   `"exclude"` drops `"whep_assembled"` polity-years and keeps only
#'   `"fbs_anchored"` ones, aborting with class
#'   `whep_food_missing_fbs_coverage` if `data$fbs_coverage` was not supplied
#'   so the filter never silently becomes a no-op. Ignored for `"faostat_fbs"`,
#'   where every row is `"fbs_anchored"`.
#' @param example If `TRUE`, return a small fixture instead of computing.
#'   Defaults to `FALSE`.
#' @return A tibble keyed by `year`, `polity_code` with `protein_g_cap_day`,
#'   `energy_kcal_cap_day`, `population`, `food_item_count` (integer count of
#'   distinct matched food items with positive `food_t` for `"whep_native"`,
#'   `NA_integer_` for `"faostat_fbs"`), `food_balance_source`
#'   (`"fbs_anchored"`, `"whep_assembled"`, or `"unknown"`),
#'   `fbs_protein_density_share` (numeric share in `[0, 1]` of polity-year food
#'   protein sourced from per-polity FBS densities under
#'   `protein_basis = "fbs_polity"`, `NA_real_` otherwise or when total protein
#'   is zero), `method_food_supply`, `method_protein_basis` and `method_basket`
#'   (both `NA` for `"faostat_fbs"`), plus the polity columns below.
#' @inheritSection whep_polity_columns Polity columns
#' @export
#' @examples
#' build_food_supply(example = TRUE)
build_food_supply <- function(
  method = c("whep_native", "faostat_fbs"),
  data = list(),
  protein_basis = c(
    "edible_portion",
    "whole_commodity",
    "product_nitrogen",
    "fbs_polity"
  ),
  basket = c("fao_composition", "representative_species"),
  non_fbs = c("keep", "exclude"),
  example = FALSE
) {
  if (isTRUE(example)) {
    return(.example_build_food_supply())
  }
  method <- rlang::arg_match(method)
  protein_basis <- rlang::arg_match(protein_basis)
  basket <- rlang::arg_match(basket)
  non_fbs <- rlang::arg_match(non_fbs)
  fbs <- method == "faostat_fbs"
  out <- if (fbs) {
    .food_supply_fbs(data)
  } else {
    .food_supply_whep_native(data, protein_basis, basket, non_fbs)
  }
  dplyr::mutate(
    out,
    method_food_supply = method,
    method_protein_basis = if (fbs) NA_character_ else protein_basis,
    method_basket = if (fbs) NA_character_ else basket
  ) |>
    .add_reporting_polity_columns() |>
    whep_carry_access(out)
}

#' Build per-polity implied food protein density from FAOSTAT FBS.
#'
#' @description
#' Derives per-`(year, polity_code, item_cbs_code)` implied food protein
#' density (grams of protein per kilogram of fresh matter) from the
#' `faostat-fbs-old` (1961--2013) and `faostat-fbs-new` (2010--2023) Food
#' Balance Sheet pins (#1593). For each FAOSTAT reporting area, year, and leaf
#' food item (excluding item `2501` Population and `2900`--`2999` FBS aggregate
#' groups), the primary ratio is `(element 674 * 365) / element 645` (protein
#' supply in g/capita/day times 365 divided by food supply in kg/capita/yr).
#' Where `faostat-fbs-new` rounds element `674` to `0` on small per-capita
#' flows that still report positive protein tonnes in element `671` and food
#' kilotonnes in element `5142`, or where only tonnage elements are supplied,
#' the ratio falls back to `element 671 / element 5142` (`t / kt = g / kg`).
#'
#' FAOSTAT area codes are resolved year-aware onto `polity_code` at Boundary 1
#' following [read_fbs_population()] (dropping aggregates with no polity such
#' as `World` and area `351` China, #939), and multiple areas mapping to one
#' polity-year are combined by food-weighted mean. `faostat-fbs-new` wins on
#' overlapping `(year, polity_code, item_cbs_code)` cells. Non-positive food,
#' negative protein, non-finite ratios, and physically impossible densities
#' above `1000` g protein per kg fresh matter are dropped.
#'
#' Under the default `rice_basis = "milled"`, rice densities align to WHEP's
#' milled-equivalent `cbs_food` contract for item `2807` (#751).
#' `faostat-fbs-old` item `2805` (`Rice (Milled Equivalent)`) is remapped to
#' `2807` unchanged, and `faostat-fbs-new` item `2807` (reported on a paddy
#' basis) is divided by `.rice_milled_extraction_rate()` (`0.67`). Set
#' `rice_basis = "raw"` to leave raw FBS rice item codes and paddy densities
#' unmodified.
#'
#' @param years Optional numeric or integer vector of calendar years to retain.
#'   `NULL` (default) keeps every year present in the pins.
#' @param data Optional named list of pre-loaded raw FBS pins (`fbs_old` and/or
#'   `fbs_new`) in their long FAOSTAT layout (`Area Code`, `Item Code`,
#'   `Element Code`, `Year`, `Value`). Falls back to [whep_read_file()] for
#'   whichever is absent.
#' @param rice_basis Mass basis for rice: `"milled"` (default, matching WHEP
#'   `cbs_food` item `2807`) or `"raw"` (unmodified FBS item codes and paddy
#'   densities).
#' @param example If `TRUE`, return a small fixture instead of reading remote
#'   data. Defaults to `FALSE`.
#' @return A tibble keyed by `year`, `polity_code`, `item_cbs_code` with
#'   `protein_g_kg_fm` (numeric, grams of protein per kilogram fresh matter in
#'   `[0, 1000]`) and `fbs_density_source` (`"FAOSTAT FBS new"` or
#'   `"FAOSTAT FBS old"`), plus the reporting polity columns below.
#' @inheritSection whep_polity_columns Polity columns
#' @export
#' @examples
#' build_fbs_protein_density(example = TRUE)
build_fbs_protein_density <- function(
  years = NULL,
  data = list(),
  rice_basis = c("milled", "raw"),
  example = FALSE
) {
  if (isTRUE(example)) {
    return(.example_fbs_protein_density())
  }
  rice_basis <- rlang::arg_match(rice_basis)
  years <- .fbs_density_years(years)
  if (!is.list(data)) {
    cli::cli_abort(
      "{.arg data} must be a list.",
      class = "whep_food_invalid_fbs_density"
    )
  }
  old <- .fbs_density_parse(
    data[["fbs_old"]] %||% whep_read_file("faostat-fbs-old"),
    years,
    "FAOSTAT FBS old",
    2L,
    rice_basis
  )
  new <- .fbs_density_parse(
    data[["fbs_new"]] %||% whep_read_file("faostat-fbs-new"),
    years,
    "FAOSTAT FBS new",
    1L,
    rice_basis
  )
  out <- dplyr::bind_rows(old, new) |>
    .fbs_density_prefer_new() |>
    dplyr::select(
      "year",
      "polity_code",
      "item_cbs_code",
      "protein_g_kg_fm",
      "fbs_density_source"
    ) |>
    .add_reporting_polity_columns()
  whep_carry_access(out, old, new)
}

# ---- Private helpers -------------------------------------------------------

# faostat_fbs: an injected `data$fbs_supply` normalises onto `polity_code` at
# Boundary 1 and keeps only the contract columns; otherwise the supply is read
# from the two FBS pins (#413).
.food_supply_fbs <- function(data) {
  out <- if (is.null(data$fbs_supply)) {
    .read_fbs_supply(data)
  } else {
    .check_columns(
      data$fbs_supply,
      c("year", "protein_g_cap_day", "energy_kcal_cap_day", "population"),
      "data$fbs_supply"
    )
    .ensure_polity_key(data$fbs_supply) |>
      dplyr::select(dplyr::all_of(.food_supply_cols())) |>
      whep_carry_access(data$fbs_supply)
  }
  dplyr::mutate(
    out,
    food_item_count = NA_integer_,
    food_balance_source = "fbs_anchored",
    fbs_protein_density_share = NA_real_
  ) |>
    whep_carry_access(out)
}

.food_supply_cols <- function() {
  c(
    "year",
    "polity_code",
    "protein_g_cap_day",
    "energy_kcal_cap_day",
    "population"
  )
}

# Boundary-1 territorial key normaliser for food-supply inputs (#1674).
# Resolves legacy `(area_code, year)` once via `.ensure_polity_key()` and
# records the `(year, polity_code) -> area_code` map solely so unmigrated
# legacy callers keep `area_code`; pure `polity_code` inputs carry none.
.food_norm_polity <- function(df, req_cols, arg) {
  .check_columns(df, req_cols, arg)
  legacy_area <- !.has_populated_polity_key(df, "polity_code") &&
    !.has_populated_polity_key(df, "reporting_polity_code") &&
    rlang::has_name(df, "area_code")
  resolved <- .ensure_polity_key(df)
  area_map <- if (legacy_area) {
    dplyr::distinct(
      resolved,
      .data$year,
      .data$polity_code,
      .data$area_code
    ) |>
      dplyr::slice_head(n = 1L, by = c("year", "polity_code"))
  }
  list(df = resolved, area_map = area_map)
}

.food_attach_legacy_area <- function(out, area_map, fallback_polity = FALSE) {
  if (is.null(area_map)) {
    return(out)
  }
  key_out <- paste(out$year, out$polity_code, sep = "\r")
  key_map <- paste(area_map$year, area_map$polity_code, sep = "\r")
  exact <- area_map$area_code[match(key_out, key_map)]
  out$area_code <- if (isTRUE(fallback_polity)) {
    dplyr::coalesce(
      exact,
      area_map$area_code[match(out$polity_code, area_map$polity_code)]
    )
  } else {
    exact
  }
  dplyr::relocate(out, "area_code", .after = "year")
}

# Both vintages, each parsed and resolved onto `polity_code` on its own, then
# the newer pin's row kept for an overlapping `(year, polity_code)` --
# `read_fbs_population()`'s rule. Each raw pin is parsed before reading the
# next so the 11.5M-row old pin does not stay resident alongside the new one.
.read_fbs_supply <- function(data) {
  old <- .fbs_supply_parse(
    data$fbs_old %||% whep_read_file("faostat-fbs-old"),
    "FAOSTAT FBS old",
    2L
  )
  new <- .fbs_supply_parse(
    data$fbs_new %||% whep_read_file("faostat-fbs-new"),
    "FAOSTAT FBS new",
    1L
  )
  stacked <- data.table::rbindlist(list(old, new), use.names = TRUE)
  if (nrow(stacked) == 0L) {
    empty <- tibble::tibble(
      year = integer(0L),
      polity_code = character(0L),
      protein_g_cap_day = numeric(0L),
      energy_kcal_cap_day = numeric(0L),
      population = numeric(0L)
    )
    return(whep_carry_access(empty, old, new))
  }
  data.table::setorderv(stacked, c("year", "polity_code", "source_rank"))
  stacked <- unique(stacked, by = c("year", "polity_code"))
  cols <- .food_supply_cols()
  out <- tibble::new_tibble(
    as.list(stacked[, cols, with = FALSE]),
    nrow = nrow(stacked)
  )
  whep_carry_access(out, old, new)
}

# Polity-years covered by FAOSTAT Food Balance Sheets (Grand Total protein with
# positive population across `faostat-fbs-old` and `faostat-fbs-new`), resolved
# year-aware onto `(year, polity_code)`.
.food_fbs_coverage <- function(years = NULL, data = list()) {
  cov <- .read_fbs_supply(data) |>
    dplyr::distinct(.data$year, .data$polity_code)
  if (!is.null(years)) {
    cov <- dplyr::filter(cov, .data$year %in% as.integer(.env$years))
  }
  dplyr::arrange(cov, .data$year, .data$polity_code)
}

# One pin reduced to Grand Total protein and energy per capita plus population,
# one row per FAOSTAT area and year, then resolved to `polity_code` at
# Boundary 1. Only the five columns named are read, so a pin's other columns
# (the new pin's logical `Note`, #1178) cannot matter.
.fbs_supply_parse <- function(raw, label, rank) {
  needed <- c("Area Code", "Item Code", "Element Code", "Year", "Value")
  .check_columns(raw, needed, "the FAOSTAT FBS table")
  if (nrow(raw) == 0L) {
    empty <- tibble::tibble(
      year = integer(0L),
      polity_code = character(0L),
      protein_g_cap_day = numeric(0L),
      energy_kcal_cap_day = numeric(0L),
      population = numeric(0L),
      source_rank = integer(0L)
    )
    return(whep_carry_access(empty, raw))
  }
  ic <- as.integer(raw[["Item Code"]])
  ec <- as.integer(raw[["Element Code"]])
  is_prot <- !is.na(ic) & !is.na(ec) & ic == 2901L & ec == 674L
  is_ener <- !is.na(ic) & !is.na(ec) & ic == 2901L & ec == 664L
  is_pop <- !is.na(ic) & !is.na(ec) & ic == 2501L & ec == 511L
  missing <- c(
    if (!any(is_prot)) "protein_g_cap_day",
    if (!any(is_pop)) "population_thousands"
  )
  if (length(missing) > 0L) {
    cli::cli_abort(c(
      "{.val {label}} carries no {.field {missing}} element.",
      i = "Expected item 2901 / element 674 (protein) and item 2501 /
           element 511 (population) in the FAOSTAT FBS layout."
    ))
  }
  keep <- which(is_prot | is_ener | is_pop)
  var_code <- ifelse(
    is_prot[keep],
    "protein_g_cap_day",
    ifelse(is_ener[keep], "energy_kcal_cap_day", "population_thousands")
  )
  dt <- data.table::data.table(
    year = as.integer(raw[["Year"]][keep]),
    area_code = as.integer(raw[["Area Code"]][keep]),
    variable = var_code,
    value = as.numeric(raw[["Value"]][keep])
  )
  dt <- unique(dt, by = c("year", "area_code", "variable"))
  wide <- data.table::dcast(
    dt,
    year + area_code ~ variable,
    value.var = "value"
  )
  for (col in c(
    "protein_g_cap_day",
    "energy_kcal_cap_day",
    "population_thousands"
  )) {
    if (!rlang::has_name(wide, col)) {
      data.table::set(wide, j = col, value = rep(NA_real_, nrow(wide)))
    }
  }
  data.table::set(
    wide,
    j = "population",
    value = wide[["population_thousands"]] * 1000
  )
  parsed <- tibble::new_tibble(
    list(
      year = wide[["year"]],
      area_code = wide[["area_code"]],
      protein_g_cap_day = wide[["protein_g_cap_day"]],
      energy_kcal_cap_day = wide[["energy_kcal_cap_day"]],
      population_thousands = wide[["population_thousands"]],
      population = wide[["population"]]
    ),
    nrow = nrow(wide)
  ) |>
    whep_carry_access(raw)
  .fbs_supply_resolve(parsed, rank)
}

# Item 2901 is FAOSTAT's Grand Total (per-capita supply over every leaf
# commodity, reported directly); item 2501 / element 511 is population in
# thousands ("1000 persons" old, "1000 No" new). An FBS pin missing either
# protein or population aborts rather than returning an empty benchmark.

# Boundary-1 FAOSTAT area -> `polity_code`, year by year, keeping only areas
# that resolve to a polity (the #939 rule `.fbs_pop_resolve()` applies to
# population). An area-year with no positive population or no protein value
# cannot be expressed per capita and is dropped. A polity-year holding several
# FAOSTAT areas gets population-weighted per-capita values, never a sum of two
# per-capita figures.
.fbs_supply_resolve <- function(parsed, rank) {
  resolved <- add_polity_code(
    parsed,
    code_column = "area_code",
    year_column = "year"
  )
  .fbs_pop_report_aggregates(resolved)
  keep <- !is.na(resolved$year) &
    !is.na(resolved$polity_code) &
    is.finite(resolved$population) &
    resolved$population > 0 &
    is.finite(resolved$protein_g_cap_day) &
    resolved$protein_g_cap_day >= 0
  if (!any(keep)) {
    empty <- tibble::tibble(
      year = integer(0L),
      polity_code = character(0L),
      protein_g_cap_day = numeric(0L),
      energy_kcal_cap_day = numeric(0L),
      population = numeric(0L),
      source_rank = integer(0L)
    )
    return(whep_carry_access(empty, parsed))
  }
  dt <- data.table::data.table(
    year = resolved$year[keep],
    polity_code = resolved$polity_code[keep],
    protein_g_cap_day = resolved$protein_g_cap_day[keep],
    energy_kcal_cap_day = resolved$energy_kcal_cap_day[keep],
    population = resolved$population[keep]
  )
  key_cols <- c("year", "polity_code")
  dup <- duplicated(dt, by = key_cols) |
    duplicated(dt, by = key_cols, fromLast = TRUE)
  if (any(dup)) {
    data.table::set(dt, j = "row_ord", value = seq_len(nrow(dt)))
    dup_dt <- dt[dup]
    data.table::set(
      dup_dt,
      j = "w_prot",
      value = dup_dt[["protein_g_cap_day"]] * dup_dt[["population"]]
    )
    data.table::set(
      dup_dt,
      j = "w_ener",
      value = dup_dt[["energy_kcal_cap_day"]] * dup_dt[["population"]]
    )
    dup_agg <- dup_dt[,
      lapply(.SD, sum),
      by = c("year", "polity_code"),
      .SDcols = c("w_prot", "w_ener", "population")
    ]
    first_ord <- dup_dt[!duplicated(dup_dt, by = c("year", "polity_code"))][[
      "row_ord"
    ]]
    data.table::set(dup_agg, j = "row_ord", value = first_ord)
    data.table::set(
      dup_agg,
      j = "protein_g_cap_day",
      value = dup_agg[["w_prot"]] / dup_agg[["population"]]
    )
    data.table::set(
      dup_agg,
      j = "energy_kcal_cap_day",
      value = dup_agg[["w_ener"]] / dup_agg[["population"]]
    )
    keep_cols <- c(
      "year",
      "polity_code",
      "protein_g_cap_day",
      "energy_kcal_cap_day",
      "population",
      "row_ord"
    )
    dt <- data.table::rbindlist(
      list(
        dt[!dup, keep_cols, with = FALSE],
        dup_agg[, keep_cols, with = FALSE]
      ),
      use.names = TRUE
    )
    data.table::setorderv(dt, "row_ord")
  }
  out <- tibble::new_tibble(
    list(
      year = dt[["year"]],
      polity_code = dt[["polity_code"]],
      protein_g_cap_day = dt[["protein_g_cap_day"]],
      energy_kcal_cap_day = dt[["energy_kcal_cap_day"]],
      population = dt[["population"]],
      source_rank = rep(as.integer(rank), nrow(dt))
    ),
    nrow = nrow(dt)
  )
  whep_carry_access(out, parsed)
}

# whep_native: commodity-balance food tonnes times the per-item nutrition
# coefficients, aggregated per polity-year and divided by national population.
.food_supply_whep_native <- function(data, protein_basis, basket, non_fbs) {
  cbs_norm <- .food_norm_polity(
    data$cbs_food,
    c("year", "item_cbs_code", "food_t"),
    "data$cbs_food"
  )
  .check_columns(
    data[["population"]],
    c("year", "population"),
    "data$population"
  )
  pop <- .ensure_polity_key(data[["population"]])
  fbs_keys <- .food_norm_fbs_coverage(data[["fbs_coverage"]], non_fbs)
  coefs <- data$biomass_coefs %||% whep::biomass_coefs
  items <- data$items_full %||% whep::items_full
  is_fbs_polity <- identical(protein_basis, "fbs_polity")
  joined <- if (is_fbs_polity) {
    world_lookup <- .food_nutrition_lookup(
      items,
      coefs,
      "edible_portion",
      basket
    )
    fbs_density <- .food_resolve_fbs_density(
      data,
      years = unique(as.integer(cbs_norm$df$year))
    )
    .food_join_fbs_density(
      cbs_norm$df,
      world_lookup,
      fbs_density,
      explicit_density = !is.null(data[["fbs_protein_density"]])
    )
  } else {
    .food_join_nutrition(
      cbs_norm$df,
      .food_nutrition_lookup(items, coefs, protein_basis, basket)
    )
  }
  out <- joined |>
    .food_aggregate(is_fbs_polity = is_fbs_polity) |>
    .food_apply_fbs_provenance(fbs_keys, non_fbs) |>
    .food_per_capita(pop) |>
    .food_attach_legacy_area(cbs_norm$area_map)
  whep_carry_access(
    out,
    data$cbs_food,
    data[["population"]],
    data[["fbs_coverage"]],
    data[["fbs_protein_density"]],
    data$biomass_coefs,
    data$items_full
  )
}

# ---- Per-polity FBS protein density helpers (#1593) ------------------------

.fbs_density_years <- function(years) {
  if (is.null(years)) {
    return(NULL)
  }
  if (!is.numeric(years) || any(!is.finite(years))) {
    cli::cli_abort(
      "{.arg years} must be a finite numeric or integer vector.",
      class = "whep_food_invalid_fbs_density"
    )
  }
  unique(as.integer(years))
}

.fbs_density_empty <- function() {
  tibble::tibble(
    year = integer(),
    polity_code = character(),
    item_cbs_code = integer(),
    protein_g_kg_fm = numeric(),
    fbs_density_source = character(),
    source_rank = integer()
  )
}

.fbs_density_elements <- function() {
  c(
    "645" = "food_kg_cap_yr",
    "674" = "protein_g_cap_day",
    "5142" = "food_kt",
    "671" = "protein_t"
  )
}

.fbs_density_ratio <- function(
  food_kg_cap_yr,
  protein_g_cap_day,
  food_kt,
  protein_t
) {
  valid_pc <- is.finite(food_kg_cap_yr) &
    food_kg_cap_yr > 0 &
    is.finite(protein_g_cap_day) &
    protein_g_cap_day >= 0
  valid_t <- is.finite(food_kt) &
    food_kt > 0 &
    is.finite(protein_t) &
    protein_t >= 0
  d_pc <- dplyr::if_else(
    valid_pc,
    (protein_g_cap_day * 365) / food_kg_cap_yr,
    NA_real_
  )
  d_t <- dplyr::if_else(valid_t, protein_t / food_kt, NA_real_)
  dplyr::case_when(
    valid_pc & protein_g_cap_day > 0 ~ d_pc,
    valid_pc & protein_g_cap_day == 0 & valid_t & protein_t > 0 ~ d_t,
    valid_pc ~ 0,
    valid_t ~ d_t,
    .default = NA_real_
  )
}

.fbs_density_parse <- function(raw, years, label, rank, rice_basis) {
  needed <- c("Area Code", "Item Code", "Element Code", "Year", "Value")
  .check_columns(raw, needed, "the FAOSTAT FBS table")
  if (nrow(raw) == 0L) {
    return(whep_carry_access(.fbs_density_empty(), raw))
  }
  ic <- as.integer(raw[["Item Code"]])
  ec <- as.integer(raw[["Element Code"]])
  is_comm <- !is.na(ic) & ic != 2501L & !(ic >= 2900L & ic < 3000L)
  els <- unique(ec[is_comm])
  has_pc <- all(c(645L, 674L) %in% els)
  has_t <- all(c(5142L, 671L) %in% els)
  if (!has_pc && !has_t) {
    cli::cli_abort(
      c(
        "{.val {label}} carries neither per-capita ({.val 645}/{.val 674})
         nor tonnage ({.val 5142}/{.val 671}) food-protein elements.",
        "i" = "Expected FAOSTAT FBS food and protein supply elements on
               commodity items."
      ),
      class = "whep_absent_input"
    )
  }

  yr <- as.integer(raw[["Year"]])
  yr_ok <- if (is.null(years)) rep(TRUE, length(yr)) else yr %in% years
  dens_mask <- yr_ok &
    is_comm &
    !is.na(ec) &
    (ec == 645L | ec == 674L | ec == 5142L | ec == 671L)
  if (!any(dens_mask)) {
    return(whep_carry_access(.fbs_density_empty(), raw))
  }

  ac <- as.integer(raw[["Area Code"]])
  val <- raw[["Value"]]

  # Population rows (item 2501, element 511) for food-weight aggregation.
  pop_mask <- yr_ok & !is.na(ic) & ic == 2501L & !is.na(ec) & ec == 511L
  pop_dt <- if (any(pop_mask)) {
    pv <- as.numeric(val[pop_mask])
    ok_p <- is.finite(pv) & pv > 0
    if (any(ok_p)) {
      p_idx <- which(pop_mask)[ok_p]
      unique(
        data.table::data.table(
          year = yr[p_idx],
          area_code = ac[p_idx],
          pop_thousands = pv[ok_p]
        ),
        by = c("year", "area_code")
      )
    } else {
      NULL
    }
  } else {
    NULL
  }

  # Pivot only the four food/protein density elements via C-level dcast.
  d_idx <- which(dens_mask)
  d_dt <- data.table::data.table(
    year = yr[d_idx],
    area_code = ac[d_idx],
    item_cbs_code = ic[d_idx],
    element_code = ec[d_idx],
    value = as.numeric(val[d_idx])
  )
  d_dt <- unique(
    d_dt,
    by = c("year", "area_code", "item_cbs_code", "element_code")
  )
  wide <- data.table::dcast(
    d_dt,
    year + area_code + item_cbs_code ~ element_code,
    value.var = "value"
  )
  if (nrow(wide) == 0L) {
    return(whep_carry_access(.fbs_density_empty(), raw))
  }
  el_map <- .fbs_density_elements()
  for (code_chr in names(el_map)) {
    target_nm <- el_map[[code_chr]]
    if (rlang::has_name(wide, code_chr)) {
      data.table::setnames(wide, code_chr, target_nm)
    } else {
      data.table::set(wide, j = target_nm, value = rep(NA_real_, nrow(wide)))
    }
  }

  if (!is.null(pop_dt)) {
    wide <- pop_dt[wide, on = c("year", "area_code")]
  } else {
    data.table::set(
      wide,
      j = "pop_thousands",
      value = rep(NA_real_, nrow(wide))
    )
  }

  prot <- .fbs_density_ratio(
    wide[["food_kg_cap_yr"]],
    wide[["protein_g_cap_day"]],
    wide[["food_kt"]],
    wide[["protein_t"]]
  )
  item_vec <- wide[["item_cbs_code"]]
  if (identical(rice_basis, "milled")) {
    if (identical(rank, 2L)) {
      item_vec <- ifelse(item_vec == 2805L, 2807L, item_vec)
    } else {
      r_mask <- !is.na(item_vec) & item_vec == 2807L
      if (any(r_mask)) {
        prot[r_mask] <- prot[r_mask] / .rice_milled_extraction_rate()
      }
    }
  }

  ok_b <- !is.na(wide[["year"]]) &
    !is.na(wide[["area_code"]]) &
    !is.na(item_vec) &
    is.finite(prot) &
    prot >= 0 &
    prot <= 1000
  if (!any(ok_b)) {
    return(whep_carry_access(.fbs_density_empty(), raw))
  }
  f_pc <- wide[["food_kg_cap_yr"]][ok_b]
  p_th <- wide[["pop_thousands"]][ok_b]
  f_kt <- wide[["food_kt"]][ok_b]
  food_wt <- dplyr::coalesce(
    ifelse(
      is.finite(f_pc) & f_pc > 0 & is.finite(p_th) & p_th > 0,
      f_pc * p_th,
      NA_real_
    ),
    ifelse(is.finite(f_kt) & f_kt > 0, f_kt * 1000, NA_real_),
    ifelse(is.finite(f_pc) & f_pc > 0, f_pc, NA_real_),
    1
  )
  bounded <- tibble::new_tibble(
    list(
      year = wide[["year"]][ok_b],
      area_code = wide[["area_code"]][ok_b],
      item_cbs_code = item_vec[ok_b],
      protein_g_kg_fm = prot[ok_b],
      food_wt = food_wt
    ),
    nrow = sum(ok_b)
  )
  resolved <- add_polity_code(
    bounded,
    code_column = "area_code",
    year_column = "year"
  )
  .fbs_pop_report_aggregates(resolved)
  keep_p <- !is.na(resolved$polity_code)
  if (!any(keep_p)) {
    return(whep_carry_access(.fbs_density_empty(), raw))
  }
  res_dt <- data.table::data.table(
    year = resolved$year[keep_p],
    polity_code = resolved$polity_code[keep_p],
    item_cbs_code = resolved$item_cbs_code[keep_p],
    protein_g_kg_fm = resolved$protein_g_kg_fm[keep_p],
    food_wt = resolved$food_wt[keep_p]
  )
  key_cols <- c("year", "polity_code", "item_cbs_code")
  dup <- duplicated(res_dt, by = key_cols) |
    duplicated(res_dt, by = key_cols, fromLast = TRUE)
  if (any(dup)) {
    dup_dt <- res_dt[dup]
    data.table::set(
      dup_dt,
      j = "w_num",
      value = dup_dt[["protein_g_kg_fm"]] * dup_dt[["food_wt"]]
    )
    dup_agg <- dup_dt[,
      lapply(.SD, sum),
      by = c("year", "polity_code", "item_cbs_code"),
      .SDcols = c("w_num", "food_wt")
    ]
    data.table::set(
      dup_agg,
      j = "protein_g_kg_fm",
      value = dup_agg[["w_num"]] / dup_agg[["food_wt"]]
    )
    out_cols <- c("year", "polity_code", "item_cbs_code", "protein_g_kg_fm")
    res_dt <- data.table::rbindlist(
      list(
        res_dt[!dup, out_cols, with = FALSE],
        dup_agg[, out_cols, with = FALSE]
      ),
      use.names = TRUE
    )
  }
  out <- tibble::new_tibble(
    list(
      year = res_dt[["year"]],
      polity_code = res_dt[["polity_code"]],
      item_cbs_code = res_dt[["item_cbs_code"]],
      protein_g_kg_fm = res_dt[["protein_g_kg_fm"]],
      fbs_density_source = rep(label, nrow(res_dt)),
      source_rank = rep(as.integer(rank), nrow(res_dt))
    ),
    nrow = nrow(res_dt)
  )
  whep_carry_access(out, raw)
}

.fbs_density_prefer_new <- function(stacked) {
  if (nrow(stacked) == 0L) {
    out <- dplyr::select(stacked, -"source_rank")
    return(whep_carry_access(out, stacked))
  }
  dt <- data.table::as.data.table(stacked)
  data.table::setorderv(
    dt,
    c("year", "polity_code", "item_cbs_code", "source_rank")
  )
  dt <- unique(dt, by = c("year", "polity_code", "item_cbs_code"))
  cols <- setdiff(names(dt), "source_rank")
  out <- tibble::new_tibble(as.list(dt[, cols, with = FALSE]), nrow = nrow(dt))
  whep_carry_access(out, stacked)
}

.food_fbs_density_empty <- function() {
  tibble::tibble(
    year = integer(),
    polity_code = character(),
    item_cbs_code = integer(),
    protein_g_kg_fm = numeric()
  )
}

# Boundary-1 normaliser for injected `data$fbs_protein_density` (#1593).
.food_norm_fbs_density <- function(fbs_density) {
  if (!is.data.frame(fbs_density)) {
    cli::cli_abort(
      "{.field data$fbs_protein_density} must be a data frame.",
      class = "whep_food_invalid_fbs_density"
    )
  }
  .check_columns(
    fbs_density,
    c("year", "item_cbs_code", "protein_g_kg_fm"),
    "data$fbs_protein_density"
  )
  if (!is.numeric(fbs_density$year)) {
    cli::cli_abort(
      "{.field data$fbs_protein_density$year} must be numeric or integer.",
      class = "whep_food_invalid_fbs_density"
    )
  }
  if (!is.numeric(fbs_density$item_cbs_code)) {
    cli::cli_abort(
      "{.field data$fbs_protein_density$item_cbs_code} must be numeric or
       integer.",
      class = "whep_food_invalid_fbs_density"
    )
  }
  if (!is.numeric(fbs_density$protein_g_kg_fm)) {
    cli::cli_abort(
      "{.field data$fbs_protein_density$protein_g_kg_fm} must be numeric.",
      class = "whep_food_invalid_fbs_density"
    )
  }
  resolved <- .ensure_polity_key(fbs_density) |>
    dplyr::transmute(
      year = as.integer(.data$year),
      polity_code = as.character(.data$polity_code),
      item_cbs_code = as.integer(.data$item_cbs_code),
      protein_g_kg_fm = as.numeric(.data$protein_g_kg_fm)
    ) |>
    dplyr::filter(
      !is.na(.data$year),
      !is.na(.data$polity_code),
      !is.na(.data$item_cbs_code)
    )
  bad_range <- is.finite(resolved$protein_g_kg_fm) &
    (resolved$protein_g_kg_fm < 0 | resolved$protein_g_kg_fm > 1000)
  if (any(bad_range)) {
    cli::cli_warn(c(
      "!" = "Dropping {sum(bad_range)} row{?s} from
             {.field data$fbs_protein_density} with {.field protein_g_kg_fm}
             outside [0, 1000] g/kg."
    ))
  }
  clean <- dplyr::filter(
    resolved,
    is.finite(.data$protein_g_kg_fm),
    .data$protein_g_kg_fm >= 0,
    .data$protein_g_kg_fm <= 1000
  )
  dup_dt <- data.table::data.table(
    year = clean$year,
    polity_code = clean$polity_code,
    item_cbs_code = clean$item_cbs_code
  )
  if (anyDuplicated(dup_dt) > 0L) {
    cli::cli_abort(
      "{.field data$fbs_protein_density} must carry at most one row per
       ({.field year}, {.field polity_code}, {.field item_cbs_code}).",
      class = "whep_food_invalid_fbs_density"
    )
  }
  whep_carry_access(clean, fbs_density)
}

.food_resolve_fbs_density <- function(data, years) {
  if (!is.null(data[["fbs_protein_density"]])) {
    return(.food_norm_fbs_density(data[["fbs_protein_density"]]))
  }
  if (length(years) == 0L) {
    return(.food_fbs_density_empty())
  }
  build_fbs_protein_density(
    years = years,
    data = data,
    rice_basis = "milled"
  ) |>
    dplyr::select(
      "year",
      "polity_code",
      "item_cbs_code",
      "protein_g_kg_fm"
    )
}

# Attach per-polity FBS densities on `(year, polity_code, item_cbs_code)` with
# world `"edible_portion"` fallback for absent polity-item rows, refusing a
# caller-supplied density table that matched zero food rows (#1034, #1593).
.food_join_fbs_density <- function(
  cbs_food,
  world_lookup,
  fbs_density,
  explicit_density
) {
  joined <- .food_attach_lookup(cbs_food, world_lookup)
  if (nrow(joined) > 0L && nrow(fbs_density) > 0L) {
    lhs <- data.table::data.table(
      year = as.integer(joined$year),
      polity_code = as.character(joined$polity_code),
      item_cbs_code = as.integer(joined$item_cbs_code)
    )
    rhs <- data.table::data.table(
      year = as.integer(fbs_density$year),
      polity_code = as.character(fbs_density$polity_code),
      item_cbs_code = as.integer(fbs_density$item_cbs_code),
      protein_g_kg_fm = as.numeric(fbs_density$protein_g_kg_fm)
    )
    matched <- rhs[lhs, on = c("year", "polity_code", "item_cbs_code")]
    prot_g <- matched[["protein_g_kg_fm"]]
  } else {
    prot_g <- rep(NA_real_, nrow(joined))
  }
  fbs_frac <- prot_g / 1000
  if (
    isTRUE(explicit_density) &&
      nrow(cbs_food) > 0L &&
      !any(!is.na(fbs_frac))
  ) {
    cli::cli_abort(
      c(
        "Supplied {.field data$fbs_protein_density} matched zero rows of
         {.field data$cbs_food}.",
        "x" = "Refusing to fall back silently to world densities on all
               {nrow(cbs_food)} food row{?s} under
               {.code protein_basis = \"fbs_polity\"}.",
        "i" = "Verify ({.field year}, {.field polity_code},
               {.field item_cbs_code}) keys and confirm
               {.field protein_g_kg_fm} values lie in [0, 1000]."
      ),
      class = "whep_absent_input"
    )
  }
  joined$protein_g_kg_fm <- prot_g
  joined$fbs_protein_frac <- fbs_frac
  joined$used_fbs_density <- !is.na(fbs_frac)
  joined$protein_frac_kgfm <- dplyr::coalesce(
    fbs_frac,
    joined$protein_frac_kgfm
  )
  .food_warn_unmatched(joined)
  out <- joined[!is.na(joined$protein_frac_kgfm), , drop = FALSE]
  whep_carry_access(out, cbs_food, world_lookup, fbs_density)
}

# Boundary-1 normaliser for optional `data$fbs_coverage` (#1563). Refuses
# `non_fbs = "exclude"` without coverage metadata so exclusion can never
# silently turn into a no-op; otherwise resolves `(year, polity_code)` once.
.food_norm_fbs_coverage <- function(fbs_coverage, non_fbs) {
  if (is.null(fbs_coverage)) {
    if (identical(non_fbs, "exclude")) {
      cli::cli_abort(
        c(
          "{.code non_fbs = \"exclude\"} requires {.field data$fbs_coverage}.",
          "i" = "Supply a table of FBS-covered {.field year}/{.field polity_code}
                 rows (for example from {.fn read_fbs_population} or
                 {.code build_food_supply(method = \"faostat_fbs\")}) so
                 non-FBS balances can be identified instead of silently kept."
        ),
        class = "whep_food_missing_fbs_coverage"
      )
    }
    return(NULL)
  }
  if (!is.data.frame(fbs_coverage)) {
    cli::cli_abort(
      "{.field data$fbs_coverage} must be a data frame.",
      class = "whep_food_invalid_fbs_coverage"
    )
  }
  .check_columns(fbs_coverage, "year", "data$fbs_coverage")
  if (!is.numeric(fbs_coverage$year)) {
    cli::cli_abort(
      "{.field data$fbs_coverage$year} must be numeric or integer.",
      class = "whep_food_invalid_fbs_coverage"
    )
  }
  if (
    rlang::has_name(fbs_coverage, "has_fbs") &&
      !is.logical(fbs_coverage$has_fbs)
  ) {
    cli::cli_abort(
      "{.field data$fbs_coverage$has_fbs} must be logical.",
      class = "whep_food_invalid_fbs_coverage"
    )
  }
  resolved <- .ensure_polity_key(fbs_coverage)
  if (rlang::has_name(resolved, "has_fbs")) {
    resolved <- dplyr::filter(
      resolved,
      !is.na(.data$has_fbs) & .data$has_fbs
    )
  }
  resolved |>
    dplyr::filter(!is.na(.data$year), !is.na(.data$polity_code)) |>
    dplyr::transmute(
      year = as.integer(.data$year),
      polity_code = .data$polity_code
    ) |>
    dplyr::distinct(.data$year, .data$polity_code) |>
    dplyr::mutate(.has_fbs = TRUE)
}

# Stamp `food_balance_source` on polity-year food aggregates and drop
# `"whep_assembled"` rows when `non_fbs = "exclude"`.
.food_apply_fbs_provenance <- function(agg, fbs_keys, non_fbs) {
  if (is.null(fbs_keys)) {
    return(dplyr::mutate(agg, food_balance_source = "unknown"))
  }
  stamped <- agg |>
    dplyr::left_join(
      fbs_keys,
      by = c("year", "polity_code"),
      relationship = "one-to-one"
    ) |>
    dplyr::mutate(
      food_balance_source = dplyr::if_else(
        dplyr::coalesce(.data$.has_fbs, FALSE),
        "fbs_anchored",
        "whep_assembled"
      )
    ) |>
    dplyr::select(-".has_fbs")
  if (identical(non_fbs, "exclude")) {
    return(dplyr::filter(
      stamped,
      .data$food_balance_source == "fbs_anchored"
    ))
  }
  stamped
}

# Per-item nutrition coefficients keyed by item_cbs_code. Bridge item_cbs_code
# to Name_biomass (items_full) then to biomass_coefs, deriving protein and
# gross-energy content per kilogram fresh matter. With the "fao_composition"
# basket, a multi-species item's protein on the edible_portion basis is then
# replaced by its FAO basket density (.food_basket_protein()).
.food_nutrition_lookup <- function(
  items,
  coefs,
  protein_basis,
  basket = "fao_composition"
) {
  .check_columns(coefs, .food_coef_cols(), "data$biomass_coefs")
  # ANIMAL PRODUCTS is a section header that leaked into the coefficient table:
  # it carries Edible_portion 4.0 and 3 kg of nitrogen per kg of fresh matter,
  # which as food would be 18.75 kg of protein per kg. No item_cbs_code bridges
  # to it today (asserted in test_biomass_coefs_hygiene.R), so dropping it
  # changes nothing now and stops it going live if a future items_full does.
  coefs <- dplyr::filter(coefs, .data$Name_biomass != "ANIMAL PRODUCTS")
  bridge <- items |>
    dplyr::filter(!is.na(.data$item_cbs_code)) |>
    dplyr::distinct(.data$item_cbs_code, .data$Name_biomass)
  nutrition <- dplyr::transmute(
    coefs,
    Name_biomass = .data$Name_biomass,
    protein_frac_kgfm = .food_protein_frac(
      nitrogen_edible = .data$N_kgN_kgFM,
      nitrogen_product = .data$Product_kgN_kgDM * .data$Product_kgDM_kgFM,
      edible_portion = .data$Edible_portion,
      protein_basis = protein_basis
    ),
    energy_mj_kgfm = dplyr::coalesce(
      .data$GE_product_edible_portion_MJ_kgFM,
      .data$GE_product_MJ_kgFM
    )
  ) |>
    # One coefficient row per biomass name: biomass_coefs carries duplicate
    # Name_biomass rows (e.g. livestock cohorts), and without this a name with
    # >1 row would fan out and double-count food_t downstream.
    dplyr::distinct(.data$Name_biomass, .keep_all = TRUE)
  lookup <- dplyr::left_join(bridge, nutrition, by = "Name_biomass")
  if (protein_basis != "edible_portion" || basket != "fao_composition") {
    return(lookup)
  }
  dplyr::rows_update(
    lookup,
    .food_basket_protein(),
    by = "item_cbs_code",
    unmatched = "ignore"
  )
}

# Protein per kg fresh matter of FBS 2551 `Nuts and products`, FAO's in-shell
# food-composition factors weighted by 2010 world production (#1453).
.food_basket_protein <- function() {
  .nut_basket_species() |>
    dplyr::summarise(
      protein_frac_kgfm = sum(.data$protein_g_100g * .data$prod_2010_t) /
        sum(.data$prod_2010_t) /
        100
    ) |>
    dplyr::mutate(item_cbs_code = 2551, .before = 1)
}

# The ten primary items of FBS 2551 `Nuts and products` (items_prod_full).
# protein_g_100g: FAO, Food balance sheets: a handbook, Rome, 2001, Annex I
# "Food composition in terms of retail weight", PDF page 65, the in-shell
# (primary) rows, the factors FBS itself applies to these items. Read from the
# scanned table; https://www.fao.org/4/x9892e/x9892e00.pdf.
# prod_2010_t: FAOSTAT world production 2010 (faostat-production pin, element
# 5510, tonnes), summed over areas below 5000 with 351 China (the aggregate of
# 41, 96, 128 and 214) excluded.
.nut_basket_species <- function() {
  tibble::tribble(
    ~item_prod_code, ~species,      ~protein_g_100g, ~prod_2010_t,
    216L,            "brazil nuts", 6.9,             75787.0,
    217L,            "cashew nuts", 7.7,             3050698.3,
    220L,            "chestnuts",   1.8,             1999713.3,
    221L,            "almonds",     8.0,             2575821.4,
    222L,            "walnuts",     6.4,             2780468.6,
    223L,            "pistachios",  10.3,            718149.6,
    224L,            "kola nuts",   9.0,             280308.4,
    225L,            "hazelnuts",   6.0,             854742.2,
    226L,            "areca nuts",  4.9,             1086449.0,
    234L,            "nuts nes",    7.0,             869534.9
  )
}

.food_coef_cols <- function() {
  c(
    "Name_biomass",
    "N_kgN_kgFM",
    "Product_kgN_kgDM",
    "Product_kgDM_kgFM",
    "Edible_portion",
    "GE_product_edible_portion_MJ_kgFM",
    "GE_product_MJ_kgFM"
  )
}

# Protein mass fraction per kilogram fresh matter, nitrogen times 6.25.
#
# `Edible_N_kgFM` is deliberately NOT read. It is empty in every one of the 421
# coefficient rows, upstream in afsetools as well as in the packaged data
# (#361), so the edible basis is derived here from the populated columns rather
# than stored redundantly in the coefficient table.
#
# The three bases differ in how the inedible fraction is treated:
#   edible_portion    nitrogen density (edible where available, else product)
#                     scaled by the edible fraction of fresh matter. Correct
#                     when `food_t` is commodity mass but the density applies to
#                     the edible part only. Best agreement with FAOSTAT FBS.
#   whole_commodity   no edible scaling; the pre-#361 behaviour, kept selectable
#                     for continuity and sensitivity analysis.
#   product_nitrogen  agronomic product nitrogen for both fractions, scaled by
#                     the edible fraction, ignoring `N_kgN_kgFM`.
#
# A missing `Edible_portion` is treated as 1 (no inedible fraction) in the two
# scaling bases, so an unpopulated row degrades to the whole-commodity value
# rather than to NA.
.food_protein_frac <- function(
  nitrogen_edible,
  nitrogen_product,
  edible_portion,
  protein_basis
) {
  edible_fraction <- dplyr::coalesce(edible_portion, 1)
  nitrogen <- switch(
    protein_basis,
    edible_portion = dplyr::coalesce(nitrogen_edible, nitrogen_product) *
      edible_fraction,
    whole_commodity = dplyr::coalesce(nitrogen_edible, nitrogen_product),
    product_nitrogen = nitrogen_product * edible_fraction
  )
  nitrogen * 6.25
}

.food_attach_lookup <- function(cbs_food, nutrition) {
  if (anyDuplicated(nutrition$item_cbs_code) > 0L) {
    out <- dplyr::left_join(
      cbs_food,
      nutrition,
      by = "item_cbs_code",
      na_matches = "never"
    )
    return(whep_carry_access(out, cbs_food, nutrition))
  }
  idx <- match(
    cbs_food$item_cbs_code,
    nutrition$item_cbs_code,
    incomparables = NA
  )
  out <- tibble::as_tibble(cbs_food)
  add_cols <- setdiff(names(nutrition), "item_cbs_code")
  for (col in add_cols) {
    out[[col]] <- nutrition[[col]][idx]
  }
  whep_carry_access(out, cbs_food, nutrition)
}

# Attach the nutrition coefficients to the food tonnes and drop (with a
# warning) items that carry no protein coefficient after the coalesce chain.
.food_join_nutrition <- function(cbs_food, nutrition) {
  joined <- .food_attach_lookup(cbs_food, nutrition)
  .food_warn_unmatched(joined)
  out <- joined[!is.na(joined$protein_frac_kgfm), , drop = FALSE]
  whep_carry_access(out, cbs_food, nutrition)
}

# Warn (never silently drop) about food items with no protein coefficient,
# naming the count and a few example item codes.
.food_warn_unmatched <- function(joined) {
  miss <- is.na(joined$protein_frac_kgfm)
  if (!any(miss)) {
    return(invisible())
  }
  unmatched_codes <- unique(joined$item_cbs_code[miss])
  n_unmatched <- length(unmatched_codes)
  examples <- unmatched_codes[seq_len(min(3L, n_unmatched))]
  cli::cli_warn(c(
    "!" = "Excluding {n_unmatched} food item{?s} with no protein
           coefficient after the coalesce chain.",
    "i" = "Example item codes: {examples}."
  ))
}

# Polity-year totals: protein tonnes (food tonnes times the protein mass
# fraction), gross energy megajoules (food tonnes times 1000 kg per tonne
# times the energy density), and count of distinct matched food items with
# positive `food_t`. A missing energy density contributes zero energy (na.rm)
# while the item still counts for protein and item breadth.
.food_aggregate <- function(joined, is_fbs_polity = FALSE) {
  n <- nrow(joined)
  if (n == 0L) {
    empty <- tibble::tibble(
      year = joined$year[0L],
      polity_code = joined$polity_code[0L],
      protein_t = numeric(0L),
      energy_mj = numeric(0L),
      food_item_count = integer(0L),
      fbs_protein_density_share = numeric(0L)
    )
    return(whep_carry_access(empty, joined))
  }
  p_row <- joined$food_t * joined$protein_frac_kgfm
  e_row <- joined$food_t * 1000 * joined$energy_mj_kgfm
  if (isTRUE(is_fbs_polity)) {
    used_fbs <- if (rlang::has_name(joined, "used_fbs_density")) {
      !is.na(joined$used_fbs_density) & joined$used_fbs_density
    } else {
      rep(FALSE, n)
    }
    p_fbs_row <- ifelse(used_fbs, p_row, 0)
    dt <- data.table::data.table(
      year = joined$year,
      polity_code = joined$polity_code,
      p_row = p_row,
      p_fbs_row = p_fbs_row,
      e_row = e_row
    )
    agg <- dt[,
      lapply(.SD, sum, na.rm = TRUE),
      by = c("year", "polity_code"),
      .SDcols = c("p_row", "p_fbs_row", "e_row")
    ]
    data.table::setnames(
      agg,
      c("p_row", "p_fbs_row", "e_row"),
      c("protein_t", "protein_fbs_t", "energy_mj")
    )
    share <- ifelse(
      agg[["protein_t"]] > 0,
      agg[["protein_fbs_t"]] / agg[["protein_t"]],
      NA_real_
    )
  } else {
    dt <- data.table::data.table(
      year = joined$year,
      polity_code = joined$polity_code,
      p_row = p_row,
      e_row = e_row
    )
    agg <- dt[,
      lapply(.SD, sum, na.rm = TRUE),
      by = c("year", "polity_code"),
      .SDcols = c("p_row", "e_row")
    ]
    data.table::setnames(agg, c("p_row", "e_row"), c("protein_t", "energy_mj"))
    share <- rep(NA_real_, nrow(agg))
  }

  pos <- is.finite(joined$food_t) &
    joined$food_t > 0 &
    !is.na(joined$item_cbs_code)
  if (any(pos)) {
    cnt_dt <- unique(data.table::data.table(
      year = joined$year[pos],
      polity_code = joined$polity_code[pos],
      item_cbs_code = joined$item_cbs_code[pos]
    ))[, list(food_item_count = .N), by = c("year", "polity_code")]
    cnt_matched <- cnt_dt[
      agg[, c("year", "polity_code"), with = FALSE],
      on = c("year", "polity_code")
    ]
    item_cnt <- data.table::fcoalesce(cnt_matched[["food_item_count"]], 0L)
  } else {
    item_cnt <- rep(0L, nrow(agg))
  }

  out <- tibble::new_tibble(
    list(
      year = agg[["year"]],
      polity_code = agg[["polity_code"]],
      protein_t = agg[["protein_t"]],
      energy_mj = agg[["energy_mj"]],
      food_item_count = as.integer(item_cnt),
      fbs_protein_density_share = share
    ),
    nrow = nrow(agg)
  )
  whep_carry_access(out, joined)
}

# Divide the polity-year totals by population and 365 days. Protein tonnes to
# grams is 1e6; gross-energy megajoules to kilocalories is division by 0.004184
# (1 kcal = 0.004184 MJ). Polity-years with no population are dropped -- and
# named, because the inner join makes their food vanish from the output rather
# than appear wrong in it (#543).
.food_per_capita <- function(agg, population) {
  pop_keyed <- dplyr::select(population, "year", "polity_code", "population") |>
    dplyr::filter(!is.na(.data$year), !is.na(.data$polity_code))
  if (!is.numeric(pop_keyed$population)) {
    cli::cli_abort(
      "{.field data$population$population} must be numeric.",
      class = "whep_food_invalid_population"
    )
  }
  bad_pop <- !is.finite(pop_keyed$population) | pop_keyed$population <= 0
  if (any(bad_pop)) {
    cli::cli_abort(
      "{.field data$population} must contain finite, strictly positive
       denominators.",
      class = "whep_food_invalid_population"
    )
  }
  dup_dt <- data.table::data.table(
    year = pop_keyed$year,
    polity_code = pop_keyed$polity_code
  )
  if (anyDuplicated(dup_dt) > 0L) {
    cli::cli_abort(
      "{.field data$population} must carry at most one row per
       ({.field year}, {.field polity_code}).",
      class = "whep_food_invalid_population"
    )
  }
  .warn_missing_population(
    agg,
    pop_keyed,
    "protein_t",
    "food protein"
  )
  agg |>
    dplyr::inner_join(
      pop_keyed,
      by = c("year", "polity_code"),
      relationship = "one-to-one",
      na_matches = "never"
    ) |>
    dplyr::mutate(
      protein_g_cap_day = .data$protein_t * 1e6 / .data$population / 365,
      energy_kcal_cap_day = .data$energy_mj /
        0.004184 /
        .data$population /
        365
    ) |>
    dplyr::select(
      "year",
      "polity_code",
      "protein_g_cap_day",
      "energy_kcal_cap_day",
      "population",
      "food_item_count",
      "food_balance_source",
      "fbs_protein_density_share"
    )
}

.food_n_diag_cols <- function() {
  c(
    "Name_biomass",
    "N_kgN_kgFM",
    "Product_kgN_kgDM",
    "Product_kgDM_kgFM",
    "Edible_portion"
  )
}

# Offline diagnostic auditing biomass_coefs for missing, zero, or agronomic-
# equal N_kgN_kgFM rows without modifying any build_food_supply() output
# (#1096). Flags rows where food-composition N is absent (dropped or silently
# coalesced to Product_kgN_kgDM * Product_kgDM_kgFM), zero, or numerically
# equal to Product_kgN_kgDM * Product_kgDM_kgFM within `tol`.
.diagnose_food_n_fallbacks <- function(
  coefs = whep::biomass_coefs,
  items = whep::items_full,
  tol = 1e-12
) {
  .check_columns(coefs, .food_n_diag_cols(), "coefs")
  .check_columns(items, c("item_cbs_code", "Name_biomass"), "items")
  if (!is.numeric(tol) || length(tol) != 1L || !is.finite(tol) || tol < 0) {
    cli::cli_abort(
      "{.arg tol} must be a single finite non-negative number.",
      class = "whep_invalid_tolerance"
    )
  }
  reachable <- unique(
    items$Name_biomass[
      !is.na(items$item_cbs_code) & !is.na(items$Name_biomass)
    ]
  )
  coefs |>
    dplyr::filter(.data$Name_biomass != "ANIMAL PRODUCTS") |>
    dplyr::distinct(.data$Name_biomass, .keep_all = TRUE) |>
    dplyr::transmute(
      Name_biomass = .data$Name_biomass,
      cbs_reachable = .data$Name_biomass %in% .env$reachable,
      N_kgN_kgFM = .data$N_kgN_kgFM,
      product_n_kgfm = .data$Product_kgN_kgDM * .data$Product_kgDM_kgFM,
      edible_portion = .data$Edible_portion,
      n_status = dplyr::case_when(
        is.na(.data$N_kgN_kgFM) & is.na(.data$product_n_kgfm) ~ "missing_all_n",
        is.na(.data$N_kgN_kgFM) ~ "na_fallback_product_n",
        .data$N_kgN_kgFM <= 0 ~ "zero_food_n",
        !is.na(.data$product_n_kgfm) &
          abs(.data$N_kgN_kgFM - .data$product_n_kgfm) <= .env$tol ~
          "equals_product_n",
        .default = "distinct_food_n"
      ),
      protein_g_kgfm = dplyr::coalesce(
        .data$N_kgN_kgFM,
        .data$product_n_kgfm
      ) *
        dplyr::coalesce(.data$edible_portion, 1) *
        6250
    ) |>
    dplyr::filter(.data$n_status != "distinct_food_n") |>
    dplyr::arrange(
      .data$n_status,
      dplyr::desc(.data$cbs_reachable),
      .data$Name_biomass
    )
}
