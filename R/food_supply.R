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
#'   `"unknown"` (#1563). For `"faostat_fbs"`:
#'   `fbs_supply` (`year`, `polity_code`, `protein_g_cap_day`,
#'   `energy_kcal_cap_day`, `population`) is returned on native `polity_code` if
#'   supplied; otherwise `fbs_old` and/or `fbs_new`, the raw pins in their own
#'   long FAOSTAT layout (`Area Code`, `Item Code`, `Element Code`, `Year`,
#'   `Value`), replace the [whep_read_file()] read of whichever is absent.
#' @param protein_basis How the inedible fraction is treated when converting
#'   nitrogen density to protein, for `"whep_native"` only:
#'   `"edible_portion"` (default) scales the nitrogen density by
#'   `Edible_portion`, which is correct when `food_t` is commodity mass while
#'   the density applies to the edible part, and agrees best with FAOSTAT FBS;
#'   `"whole_commodity"` applies no edible scaling, the behaviour before this
#'   argument existed, kept for continuity and sensitivity analysis;
#'   `"product_nitrogen"` uses the agronomic `Product_kgN_kgDM` for both the
#'   edible and inedible fractions, scaled by `Edible_portion`, ignoring
#'   `N_kgN_kgFM`. A missing `Edible_portion` counts as 1.
#' @param basket Protein density of multi-species FBS items, for
#'   `"whep_native"` with `protein_basis = "edible_portion"` only:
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
#'   `method_food_supply`, `method_protein_basis` and `method_basket` (both
#'   `NA` for `"faostat_fbs"`), plus the polity columns below.
#' @inheritSection whep_polity_columns Polity columns
#' @export
#' @examples
#' build_food_supply(example = TRUE)
build_food_supply <- function(
  method = c("whep_native", "faostat_fbs"),
  data = list(),
  protein_basis = c("edible_portion", "whole_commodity", "product_nitrogen"),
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
    .add_reporting_polity_columns()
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
      dplyr::select(dplyr::all_of(.food_supply_cols()))
  }
  dplyr::mutate(
    out,
    food_item_count = NA_integer_,
    food_balance_source = "fbs_anchored"
  )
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
  dplyr::bind_rows(old, new) |>
    .fbs_pop_prefer_new() |>
    dplyr::arrange(.data$year, .data$polity_code) |>
    dplyr::select(dplyr::all_of(.food_supply_cols()))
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
  elements <- .fbs_supply_elements()
  tibble::as_tibble(raw) |>
    dplyr::transmute(
      year = as.integer(.data[["Year"]]),
      area_code = as.integer(.data[["Area Code"]]),
      key = paste(
        as.integer(.data[["Item Code"]]),
        as.integer(.data[["Element Code"]])
      ),
      value = as.numeric(.data[["Value"]])
    ) |>
    dplyr::filter(.data$key %in% names(elements)) |>
    dplyr::mutate(variable = unname(elements[.data$key])) |>
    .fbs_supply_require(label) |>
    tidyr::pivot_wider(
      id_cols = c("year", "area_code"),
      names_from = "variable",
      values_from = "value",
      values_fn = dplyr::first
    ) |>
    ensure_columns(.fbs_supply_prototype()) |>
    dplyr::mutate(population = .data$population_thousands * 1000) |>
    .fbs_supply_resolve(rank)
}

# item-element keys -> output column. Item 2901 is FAOSTAT's Grand Total, the
# per-capita supply over every leaf commodity, reported directly; summing
# leaves reproduces it (median relative difference 2e-4 on protein, #413) but
# needs every aggregate item excluded first. Population is in thousands in
# both pins ("1000 persons" old, "1000 No" new).
.fbs_supply_elements <- function() {
  c(
    "2901 674" = "protein_g_cap_day",
    "2901 664" = "energy_kcal_cap_day",
    "2501 511" = "population_thousands"
  )
}

.fbs_supply_prototype <- function() {
  tibble::tibble(
    year = integer(),
    area_code = integer(),
    protein_g_cap_day = numeric(),
    energy_kcal_cap_day = numeric(),
    population_thousands = numeric()
  )
}

# An FBS pin that holds rows but none of the Grand Total protein or population
# elements is a changed pin layout, not a year with no food: abort rather than
# return an empty benchmark that reads as "no data".
.fbs_supply_require <- function(long, label) {
  missing <- setdiff(
    c("protein_g_cap_day", "population_thousands"),
    unique(long$variable)
  )
  if (length(missing) > 0L) {
    cli::cli_abort(c(
      "{.val {label}} carries no {.field {missing}} element.",
      i = "Expected item 2901 / element 674 (protein) and item 2501 /
           element 511 (population) in the FAOSTAT FBS layout."
    ))
  }
  long
}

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
  resolved |>
    dplyr::filter(
      !is.na(.data$year),
      !is.na(.data$polity_code),
      is.finite(.data$population),
      .data$population > 0,
      !is.na(.data$protein_g_cap_day)
    ) |>
    dplyr::summarise(
      protein_g_cap_day = stats::weighted.mean(
        .data$protein_g_cap_day,
        .data$population
      ),
      energy_kcal_cap_day = stats::weighted.mean(
        .data$energy_kcal_cap_day,
        .data$population
      ),
      population = sum(.data$population),
      .by = c("year", "polity_code")
    ) |>
    dplyr::mutate(source_rank = .env$rank)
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
  cbs_norm$df |>
    .food_join_nutrition(
      .food_nutrition_lookup(items, coefs, protein_basis, basket)
    ) |>
    .food_aggregate() |>
    .food_apply_fbs_provenance(fbs_keys, non_fbs) |>
    .food_per_capita(pop) |>
    .food_attach_legacy_area(cbs_norm$area_map)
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
  bridge <- dplyr::distinct(items, .data$item_cbs_code, .data$Name_biomass)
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

# Attach the nutrition coefficients to the food tonnes and drop (with a
# warning) items that carry no protein coefficient after the coalesce chain.
.food_join_nutrition <- function(cbs_food, nutrition) {
  joined <- dplyr::left_join(cbs_food, nutrition, by = "item_cbs_code")
  .food_warn_unmatched(joined)
  dplyr::filter(joined, !is.na(.data$protein_frac_kgfm))
}

# Warn (never silently drop) about food items with no protein coefficient,
# naming the count and a few example item codes.
.food_warn_unmatched <- function(joined) {
  unmatched <- joined |>
    dplyr::filter(is.na(.data$protein_frac_kgfm)) |>
    dplyr::distinct(.data$item_cbs_code)
  n_unmatched <- nrow(unmatched)
  if (n_unmatched == 0L) {
    return(invisible())
  }
  examples <- unmatched$item_cbs_code[seq_len(min(3L, n_unmatched))]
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
.food_aggregate <- function(joined) {
  dplyr::summarise(
    joined,
    protein_t = sum(.data$food_t * .data$protein_frac_kgfm, na.rm = TRUE),
    energy_mj = sum(
      .data$food_t * 1000 * .data$energy_mj_kgfm,
      na.rm = TRUE
    ),
    food_item_count = as.integer(dplyr::n_distinct(
      .data$item_cbs_code[is.finite(.data$food_t) & .data$food_t > 0],
      na.rm = TRUE
    )),
    .by = c("year", "polity_code")
  )
}

# Divide the polity-year totals by population and 365 days. Protein tonnes to
# grams is 1e6; gross-energy megajoules to kilocalories is division by 0.004184
# (1 kcal = 0.004184 MJ). Polity-years with no population are dropped -- and
# named, because the inner join makes their food vanish from the output rather
# than appear wrong in it (#543).
.food_per_capita <- function(agg, population) {
  pop_keyed <- dplyr::select(population, "year", "polity_code", "population")
  .warn_missing_population(
    agg,
    pop_keyed,
    "protein_t",
    "food protein"
  )
  agg |>
    dplyr::inner_join(pop_keyed, by = c("year", "polity_code")) |>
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
      "food_balance_source"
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
