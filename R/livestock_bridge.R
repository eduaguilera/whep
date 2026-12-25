#' Prepare production data for livestock emission calculations.
#'
#' @description
#' Bridge between `build_primary_production()` output and the
#' livestock emission functions. Maps species codes to names,
#' derives ISO3 codes from `polity_code`, extracts milk and meat yields,
#' and optionally expands herds into GLEAM cohorts.
#'
#' Any extra columns present in the input (e.g., `weight`,
#' `diet_quality`, `fat_percent`) are preserved and flow
#' through to the emission functions automatically.
#'
#' @param data A tibble from `build_primary_production()` with
#'   columns `item_cbs_code`, `unit`, `value`, and optionally
#'   `year`, `polity_code`, `live_anim_code`.
#' @param expand_cohorts Logical. If `TRUE`, distributes herds
#'   across GLEAM cohorts and production systems via
#'   `calculate_cohorts_systems()`. Default `FALSE`.
#' @param system_shares Optional dataframe with custom system
#'   shares. Passed to `calculate_cohorts_systems()`.
#' @param dressing_source Carcass dressing-percentage source used by
#'   `.meat_to_weight_gain()` when converting `t_head` meat yields to
#'   `weight_gain_kg_day`: `"legacy"` (default, keeps the five legacy
#'   species-level constants unchanged per Policy 18) or `"gleam_fao"`
#'   (reads sourced country/regional values from [get_carcass_dressing_pct()],
#'   combining GLEAM 3.0 Supplement S1 Table S.9.1 and FAO Technical
#'   Conversion Factors).
#' @inheritParams calculate_cohorts_systems
#'
#' @return A tibble with columns `species`, `heads`, `iso3`
#'   (if `polity_code` present), and optionally
#'   `milk_yield_kg_day`, `method_milk_yield`, `dressing_pct`,
#'   `weight_gain_kg_day`, `method_dressing_pct`, cohort
#'   columns, plus all extra columns from the input. Milk is read for every
#'   milked species FAOSTAT reports (cattle, buffalo, sheep, goats, camels),
#'   not only for an animal's designated product, and with `expand_cohorts =
#'   TRUE` it sits on the milked cohort only (see
#'   [calculate_cohorts_systems()]).
#' @export
#'
#' @examples
#' tibble::tibble(
#'   item_cbs_code = 961,
#'   unit = "heads",
#'   value = 5000,
#'   polity_code = "DEU-1990-2025"
#' ) |>
#'   prepare_livestock_emissions()
prepare_livestock_emissions <- function(
  data,
  expand_cohorts = FALSE,
  system_shares = NULL,
  method_cohorts = c("milk_animals", "uniform"),
  dressing_source = c("legacy", "gleam_fao")
) {
  method_cohorts <- rlang::arg_match(method_cohorts)
  dressing_source <- rlang::arg_match(dressing_source)
  .validate_production_input(data)
  .check_head_unit(data)
  data <- .as_livestock_tibble(data)
  had_polity <- rlang::has_name(data, "polity_code") ||
    rlang::has_name(data, "reporting_polity_code")
  legacy_area <- !had_polity &&
    rlang::has_name(data, "area_code") &&
    rlang::has_name(data, "year")
  if (had_polity || legacy_area) {
    data <- .ensure_polity_key(data)
  }

  animals <- animals_codes
  excluded <- .excluded_livestock_codes()

  # Identify livestock head rows
  heads_data <- data |>
    dplyr::filter(unit == "heads") |>
    dplyr::semi_join(animals, by = "item_cbs_code") |>
    .exclude_non_ipcc_species(excluded, animals)

  # Map species name from animals_codes
  species_map <- animals |>
    dplyr::select(item_cbs_code, species = item_cbs) |>
    dplyr::distinct(item_cbs_code, .keep_all = TRUE)

  heads_data <- heads_data |>
    dplyr::left_join(species_map, by = "item_cbs_code") |>
    dplyr::rename(heads = value)

  # Extract production yields (milk, meat)
  yields <- .extract_production_yields(
    data,
    animals,
    dressing_source = dressing_source
  )

  if (!is.null(yields)) {
    heads_data <- heads_data |>
      dplyr::left_join(
        yields,
        by = .yield_join_keys(heads_data, yields)
      )
  }

  if (
    rlang::has_name(heads_data, "polity_code") &&
      !rlang::has_name(heads_data, "iso3")
  ) {
    heads_data$iso3 <- .bridge_polity_iso3(heads_data$polity_code)
  }

  if (expand_cohorts) {
    heads_data <- heads_data |>
      calculate_cohorts_systems(
        system_shares = system_shares,
        method_cohorts = method_cohorts
      ) |>
      .drop_mature_weight_gain()
  }

  if (legacy_area) {
    heads_data <- dplyr::select(heads_data, -dplyr::any_of("polity_code"))
  }

  heads_data
}

#' Retrieve carcass dressing percentages by species and polity.
#'
#' @description
#' Unified accessor for carcass-to-live-weight ratios (`dressing_pct`,
#' expressed as a proportion in `(0, 1)`) across livestock species
#' (`whep#1937`). Under `source = "gleam_fao"` (default), it joins:
#' - **GLEAM 3.0 Supplement S1, Table S.9.1** ([gleam_dressing_percentages])
#'   for Cattle (Beef production-system cohort mean, matching
#'   `R/energy_co2_extension.R`), Buffaloes (three-cohort mean), Sheep, Goats,
#'   Pigs (country-specific industrial values for 32 Western European countries
#'   and regional industrial values elsewhere), and Chicken (Broilers).
#' - **FAO (2000) Technical Conversion Factors for Agricultural Commodities**
#'   (1992--1996 national annual averages,
#'   `inst/extdata/coefs/carcass_dressing_percentages.csv`) for Ducks, Geese,
#'   Turkeys, Rabbits, Camels, and Horses, with country-level rows where
#'   reported and global medians across reporting countries as fallback.
#' - **Explicit `NA`** (`dressing_source_scope = "unsourced"`) for species with
#'   no verified primary value in GLEAM 3.0 or FAO TCF: Asses, Mules,
#'   `Camelids, other` (llamas and alpacas, never borrowed from Camels), and
#'   `Rodents, other`.
#'
#' Resolution order for a `(species, polity_code)` query under `"gleam_fao"` is:
#' (1) exact country `polity_code` match, (2) same-ISO3 country match via
#' [polity_regions] for historical epochs of a reported country, (3) GLEAM
#' regional value via the polity's `gleam_region`, (4) global median across
#' reporting regions or countries, and (5) `NA` for unsourced species. Every
#' returned row records its resolution tier in `dressing_source_scope`.
#'
#' @param species Optional character vector of species names (e.g., `"Cattle"`,
#'   `"Pigs"`, `"Ducks"`, `"Camels"`, `"Camelids, other"`). Common WHEP aliases
#'   such as `"Buffalo"`, `"Swine"`, `"Cattle, non-dairy"`,
#'   `"Chickens, broilers"`, `"Rabbits and hares"`, `"Llamas"`, and `"Alpacas"`
#'   are normalized to canonical species keys. If `NULL` and `polity_code` is
#'   also `NULL`, returns the full reference catalog; if `NULL` while
#'   `polity_code` is supplied, resolves all 16 canonical species for each
#'   polity.
#' @param polity_code Optional character vector of canonical `polity_code`
#'   values (e.g., `"DEU-1990-2025"`, `"EGY-1979-2025"`, `"IRN-1828-2025"`).
#'   If `NULL` while `species` is supplied, resolves `"GLOBAL"` medians.
#' @param source Dressing-percentage source: `"gleam_fao"` (default, unified
#'   GLEAM 3.0 + FAO TCF table) or `"legacy"` (the five legacy species-level
#'   constants from `.meat_to_weight_gain()`).
#'
#' @return A tibble with columns `species`, `polity_code`, `gleam_region`,
#'   `dressing_pct` (proportion in `(0, 1)` or `NA_real_`),
#'   `dressing_source_scope` (`"country"`, `"gleam_region"`, `"global_median"`,
#'   `"legacy_species"`, or `"unsourced"`), `source`, `source_page_or_table`,
#'   `n_countries`, and `notes`.
#' @export
#'
#' @examples
#' get_carcass_dressing_pct(
#'   species = c("Cattle", "Pigs", "Ducks", "Camels", "Asses"),
#'   polity_code = c("DEU-1990-2025", "IRN-1828-2025")
#' )
get_carcass_dressing_pct <- function(
  species = NULL,
  polity_code = NULL,
  source = c("gleam_fao", "legacy")
) {
  source <- rlang::arg_match(source)
  if (!is.null(species) && !is.character(species)) {
    cli::cli_abort("{.arg species} must be a character vector or {.code NULL}.")
  }
  if (!is.null(polity_code) && !is.character(polity_code)) {
    cli::cli_abort(
      "{.arg polity_code} must be a character vector or {.code NULL}."
    )
  }
  if (is.null(species) && is.null(polity_code)) {
    if (identical(source, "legacy")) {
      return(.legacy_dressing_catalog())
    }
    return(.gleam_fao_dressing_catalog())
  }
  sp_req <- if (is.null(species)) .canonical_dressing_species() else species
  pol_req <- if (is.null(polity_code)) "GLOBAL" else polity_code
  grid <- tidyr::expand_grid(
    species = unique(sp_req),
    polity_code = unique(pol_req)
  )
  .resolve_dressing_pairs(grid$species, grid$polity_code, source = source)
}

# Private helpers ----

#' Take an exported livestock entry point's input onto the package's tibble
#' contract.
#'
#' `get_primary_production(years = ...)` returns a `data.table` --
#' `.filter_years()` converts -- and dplyr carries that class through every
#' verb, so the emission engines used to receive one. Two of them abort on it,
#' and on the class alone rather than on the data:
#' `.ensure_production_cols()` adds its optional columns with
#' `data[missing] <- NA_real_`, which `[<-.data.table` refuses, and
#' `ensure_columns()` requires a tibble by contract. Converting once, at each
#' exported boundary, is what AGENTS.md asks for -- `data.table` stays an
#' internal detail of private helpers (whep#1136).
#'
#' `as.data.frame()` first, and the attribute dropped afterwards, because
#' `as_tibble()` on a `data.table` carries its `.internal.selfref` pointer out
#' as an attribute; a frame that still has one compares unequal to a plain
#' tibble and can trigger data.table's shallow-copy warning downstream.
#' @noRd
.as_livestock_tibble <- function(data) {
  if (tibble::is_tibble(data) && is.null(attr(data, ".internal.selfref"))) {
    return(data)
  }
  out <- tibble::as_tibble(as.data.frame(data))
  attr(out, ".internal.selfref") <- NULL
  out
}

#' @noRd
.validate_production_input <- function(data) {
  required <- c("item_cbs_code", "unit", "value")
  missing <- setdiff(required, names(data))
  if (length(missing) > 0) {
    cli::cli_abort(
      "Missing required column{?s}: {.field {missing}}."
    )
  }
}

# Herds are selected by `unit == "heads"`. A production table in another unit
# vocabulary matches no row, and every emission engine downstream then receives
# no animals: enteric and manure CH4 and manure N2O come back as an empty frame,
# which a GHG extension distributes to nothing while every conservation check
# passes (whep#1034). So the label is asserted before the filter.
#' @noRd
.check_head_unit <- function(data) {
  check_labels_supplied(
    data,
    "unit",
    "heads",
    details = c(
      i = "Livestock numbers are read from the {.val heads} rows of
           {.fn get_primary_production}."
    )
  )
}

#' @noRd
.excluded_livestock_codes <- function() {
  # Rabbits, Rodents, Animals live nes, Bees, Game
  c(1140L, 1150L, 1171L, 1181L, 1190L)
}

#' @noRd
.exclude_non_ipcc_species <- function(data, excluded, animals) {
  excluded_rows <- data |>
    dplyr::filter(item_cbs_code %in% excluded)

  if (nrow(excluded_rows) > 0) {
    dropped_names <- animals |> # nolint: object_usage.
      dplyr::filter(item_cbs_code %in% excluded) |>
      dplyr::pull(item_cbs) |>
      unique()
    cli::cli_inform(c(
      "i" = paste0(
        "Excluded {nrow(excluded_rows)} row{?s} with no ",
        "IPCC emission factors: ",
        "{.val {dropped_names}}."
      )
    ))
  }

  data |>
    dplyr::filter(!item_cbs_code %in% excluded)
}

#' @noRd
.extract_production_yields <- function(
  data,
  animals,
  dressing_source = "legacy"
) {
  if (!rlang::has_name(data, "unit")) {
    return(NULL)
  }

  yield_rows <- data |>
    dplyr::filter(unit == "t_head")

  if (nrow(yield_rows) == 0) {
    return(NULL)
  }

  product_map <- .yield_product_map(animals)

  if (!rlang::has_name(yield_rows, "live_anim_code")) {
    return(NULL)
  }

  tagged <- .tag_yields_to_animal_product(yield_rows, product_map)
  .check_yields_tagged(tagged)

  if (is.null(tagged) || nrow(tagged) == 0) {
    return(NULL)
  }

  # Milk yields. `t_head` is the reported milk over the animal's whole stock
  # (`fu` in `.compute_yields()`), so it is a per-head yield of the herd row it
  # joins to, whatever share of that herd is actually milked.
  milk_yields <- tagged |>
    dplyr::filter(Liv_prod_cat == "Milk") |>
    dplyr::mutate(
      item_cbs_code = as.integer(live_anim_code),
      milk_yield_kg_day = value * 1000 / 365,
      method_milk_yield = "whole_herd"
    ) |>
    dplyr::select(
      dplyr::any_of(c("year", "polity_code")),
      item_cbs_code,
      milk_yield_kg_day,
      "method_milk_yield"
    )

  # Meat/egg yields: convert carcass weight per head to daily live-weight gain
  # for the energy model's ne_growth term using either legacy species constants
  # (default per Policy 18) or sourced GLEAM 3.0 + FAO TCF dressing shares.
  meat_yields_raw <- tagged |>
    dplyr::filter(Liv_prod_cat != "Milk") |>
    dplyr::mutate(
      item_cbs_code = as.integer(live_anim_code),
      meat_yield_t_head = value
    ) |>
    dplyr::select(
      dplyr::any_of(c("year", "polity_code")),
      item_cbs_code,
      meat_yield_t_head
    )
  meat_yields <- .meat_to_weight_gain(
    meat_yields_raw,
    animals,
    dressing_source = dressing_source
  )

  if (nrow(milk_yields) > 0 && nrow(meat_yields) > 0) {
    yields <- milk_yields |>
      dplyr::full_join(
        meat_yields,
        by = intersect(names(milk_yields), names(meat_yields))
      )
  } else if (nrow(milk_yields) > 0) {
    yields <- milk_yields
  } else {
    yields <- meat_yields
  }

  if (nrow(yields) == 0) {
    return(NULL)
  }
  yields
}

# Yield rows were supplied (the caller only gets here with `t_head` rows that
# carry a `live_anim_code`), so a tagging that matches none of them is a key
# that moved -- a product code in another vocabulary or type -- not an absent
# yield. Unguarded, `.extract_production_yields()` returns NULL, no milk yield
# or weight gain is joined, and `estimate_energy_demand()` silently gives every
# country its species' global `livestock_production_defaults` yield instead of
# the realised one (whep#1034). Measured on the 2010 primary production: 1,342
# of 4,584 `t_head` rows tag, the rest being non-designated co-products, so a
# partial match is the normal state and only a match of none is refused.
.check_yields_tagged <- function(tagged) {
  check_inputs_supplied(
    tibble::tibble(tagged_yield_rows = nrow(tagged)),
    c(designated_product_yield = "tagged_yield_rows"),
    details = c(
      i = "No {.val t_head} row matches an animal's designated product
           ({.field Item_Code_product} in {.code animals_codes}) on
           {.field live_anim_code} and {.field item_prod_code}."
    )
  )
}

# The meat-derived `weight_gain_kg_day` is the growth rate of an animal raised
# to slaughter weight, joined per species before the herd is split into
# cohorts. Every cohort inherited it, so breeding cows and bulls grew about
# 0.5 kg/day for life (whep#1440). IPCC 2019 Vol 4 Ch 10 p. 10.18: "Mature
# animals are generally assumed to have no net weight gain or loss over an
# entire year", so a mature cohort's gain is set to that zero here, and the
# growing cohorts keep the realised rate.
.drop_mature_weight_gain <- function(data) {
  if (!rlang::has_name(data, "weight_gain_kg_day")) {
    return(data)
  }
  stages <- .cohort_life_stages()
  mature <- stages$cohort[.is_mature_stage(stages$cohort_life_stage)]
  data |>
    dplyr::mutate(
      weight_gain_kg_day = dplyr::if_else(
        .data$cohort %in% mature,
        0,
        .data$weight_gain_kg_day
      )
    )
}

# Convert `meat_yield_t_head` (FAOSTAT carcass weight per head, tonnes) to
# `weight_gain_kg_day` (average daily live-weight gain over the fattening
# period). The five legacy dressing fractions (0.55, 0.55, 0.45, 0.45, 0.75)
# and fattening-period / birth-weight parameters are unsourced WHEP legacy
# assumptions; an earlier comment mis-cited IPCC 2019 Vol 4 Ch 10 Table 10.1,
# which lists livestock categories rather than carcass shares (whep#1937).
#
# Under `dressing_source = "legacy"` (default per Policy 18), those legacy
# dressing fractions are retained unchanged so published weight gains do not
# move. Under `dressing_source = "gleam_fao"`, dressing shares are read from
# `get_carcass_dressing_pct()` (GLEAM 3.0 Supplement S1 Table S.9.1 and FAO
# 2000 Technical Conversion Factors). Species without verified fattening
# parameters keep `weight_gain_kg_day = NA_real_` rather than inventing
# fattening periods or borrowing cattle values (whep#1034).
.meat_to_weight_gain <- function(
  meat_yields_raw,
  animals,
  dressing_source = c("legacy", "gleam_fao")
) {
  dressing_source <- rlang::arg_match(dressing_source)
  fattening_params <- tibble::tribble(
    ~species_gen, ~fattening_days, ~birth_weight_kg,
    "Cattle",     547.5,           40,
    "Buffalo",    547.5,           40,
    "Sheep",      365.0,            4,
    "Goats",      365.0,            3,
    "Swine",      183.0,            1.5
  )
  species_key <- tibble::as_tibble(animals) |>
    dplyr::transmute(
      item_cbs_code = as.integer(.data$item_cbs_code),
      item_cbs = as.character(.data$item_cbs),
      species_gen = .get_general_species(.data$item_cbs)
    ) |>
    dplyr::distinct(.data$item_cbs_code, .keep_all = TRUE)
  joined <- meat_yields_raw |>
    dplyr::left_join(species_key, by = "item_cbs_code") |>
    dplyr::left_join(fattening_params, by = "species_gen")
  pol_vec <- if (rlang::has_name(joined, "polity_code")) {
    joined$polity_code
  } else if (rlang::has_name(joined, "reporting_polity_code")) {
    joined$reporting_polity_code
  } else {
    rep("GLOBAL", nrow(joined))
  }
  resolved <- .resolve_dressing_pairs(
    joined$item_cbs,
    pol_vec,
    source = dressing_source
  )
  joined |>
    dplyr::mutate(
      dressing_pct = resolved$dressing_pct,
      method_dressing_pct = .dressing_method_label(resolved, dressing_source),
      live_weight_kg = .data$meat_yield_t_head * 1000 / .data$dressing_pct,
      weight_gain_kg_day = dplyr::if_else(
        !is.na(.data$dressing_pct) &
          !is.na(.data$fattening_days) &
          .data$live_weight_kg > .data$birth_weight_kg,
        (.data$live_weight_kg - .data$birth_weight_kg) / .data$fattening_days,
        NA_real_
      )
    ) |>
    dplyr::select(
      dplyr::any_of(c(
        "year",
        "polity_code",
        "reporting_polity_code"
      )),
      "item_cbs_code",
      "dressing_pct",
      "weight_gain_kg_day",
      "method_dressing_pct"
    )
}

# The products whose `t_head` yield feeds the energy balance: each animal's
# designated product in `animals_codes`, plus the raw milk of the animals
# designated to something else (sheep and goats to their meat) or to nothing
# (buffalo, camels), and buffalo meat. Without these, their milk rows were never
# read, `.join_production_defaults()` coalesced the missing yield to 0, and
# every milking ewe, doe and buffalo cow got no lactation energy (whep#1472).
# Codes are FAOSTAT QCL items, as `items_prim` names them: 951 "Raw milk of
# buffalo", 982 "Raw milk of sheep", 1020 "Raw milk of goats", 1130 "Raw milk of
# camel", 947 "Meat of buffalo, fresh or chilled" (the same buffalo meat code
# `.slaughter_map()` in build_production.R supplements). Each animal has at
# most one milk and one meat product here, so the yield join cannot fan out.
.yield_product_map <- function(animals) {
  designated <- animals |>
    dplyr::filter(!is.na(Item_Code_product)) |>
    dplyr::select(
      item_cbs_code,
      Item_Code_product,
      Liv_prod_cat
    ) |>
    dplyr::distinct() |>
    dplyr::mutate(designated = TRUE)
  co_products <- tibble::tribble(
    ~item_cbs_code, ~Item_Code_product, ~Liv_prod_cat,
    946,            951,                "Milk",
    976,            982,                "Milk",
    1016,           1020,               "Milk",
    1126,           1130,               "Milk",
    946,            947,                "Buffalo meat"
  ) |>
    dplyr::mutate(designated = FALSE)
  dplyr::bind_rows(designated, co_products)
}

# Tag each t_head yield row with the producing animal's product category,
# matching on the animal's DESIGNATED product (`Item_Code_product`), not just on
# `live_anim_code`. Without an `item_prod_code` a yield row cannot say which
# product it is, so only the designated product is matched: a sheep row would
# otherwise be tagged both milk and meat.
.tag_yields_to_animal_product <- function(yield_rows, product_map) {
  # `live_anim_code` arrives as an integer from real production data but the
  # lookups key on it as character, so coerce before any join to keep the
  # key types compatible.
  yield_rows <- dplyr::mutate(
    yield_rows,
    live_anim_code = as.character(.data$live_anim_code)
  )
  if (!rlang::has_name(yield_rows, "item_prod_code")) {
    anim_lookup <- product_map |>
      dplyr::filter(.data$designated) |>
      dplyr::transmute(
        live_anim_code = as.character(item_cbs_code),
        Liv_prod_cat
      )
    return(dplyr::inner_join(yield_rows, anim_lookup, by = "live_anim_code"))
  }
  product_lookup <- product_map |>
    dplyr::transmute(
      live_anim_code = as.character(item_cbs_code),
      item_prod_code = as.character(Item_Code_product),
      Liv_prod_cat
    )
  yield_rows |>
    dplyr::mutate(item_prod_code = as.character(item_prod_code)) |>
    dplyr::inner_join(
      product_lookup,
      by = c("live_anim_code", "item_prod_code")
    )
}

#' @noRd
.bridge_polity_iso3 <- function(polity_codes) {
  pr <- whep::polity_regions
  idx <- match(as.character(polity_codes), pr$polity_code)
  dplyr::coalesce(
    as.character(.polity_iso3_vec(polity_codes)),
    as.character(pr$iso3c[idx])
  )
}

#' @noRd
.yield_join_keys <- function(heads_data, yields) {
  intersect(
    c("year", "polity_code", "item_cbs_code"),
    intersect(names(heads_data), names(yields))
  )
}

# Carcass dressing-percentage catalog and lookup helpers ----

.dressing_cache <- new.env(parent = emptyenv())

#' @noRd
.canonical_dressing_species <- function() {
  c(
    "Cattle",
    "Buffaloes",
    "Sheep",
    "Goats",
    "Pigs",
    "Chicken",
    "Ducks",
    "Geese",
    "Turkeys",
    "Rabbits",
    "Camels",
    "Horses",
    "Asses",
    "Mules",
    "Camelids, other",
    "Rodents, other"
  )
}

#' @noRd
.dressing_region_abbrev <- function() {
  c(
    "NA" = "North America",
    "RUS" = "Russian Federation",
    "WE" = "Western Europe",
    "EE" = "Eastern Europe",
    "NENA" = "West Asia & Northern Africa",
    "ESEA" = "East Asia",
    "OCE" = "Oceania",
    "SA" = "South Asia",
    "LAC" = "Central & South America",
    "SSA" = "Sub-Saharan Africa"
  )
}

#' Normalize species names onto the dressing-percentage catalog vocabulary.
#'
#' Keeps minor poultry (`Ducks`, `Geese`, `Turkeys`, `Chicken`) distinct and
#' keeps `Camelids, other` (llamas/alpacas) distinct from `Camels`, so an
#' unsourced species never borrows a sibling species' dressing share.
#' @noRd
.dressing_species_key <- function(species) {
  if (length(species) == 0L) {
    return(character())
  }
  s <- stringr::str_trim(as.character(species))
  u <- unique(s)
  mapped <- dplyr::case_when(
    is.na(u) ~ NA_character_,
    stringr::str_detect(u, "(?i)cattle") ~ "Cattle",
    stringr::str_detect(u, "(?i)buffalo") ~ "Buffaloes",
    stringr::str_detect(u, "(?i)sheep") ~ "Sheep",
    stringr::str_detect(u, "(?i)goat") ~ "Goats",
    stringr::str_detect(u, "(?i)pig|swine|hog") ~ "Pigs",
    stringr::str_detect(u, "(?i)chicken|broiler|layer|\\bhen\\b") ~ "Chicken",
    stringr::str_detect(u, "(?i)duck") ~ "Ducks",
    stringr::str_detect(u, "(?i)geese|goose") ~ "Geese",
    stringr::str_detect(u, "(?i)turkey") ~ "Turkeys",
    stringr::str_detect(u, "(?i)rabbit|hare") ~ "Rabbits",
    stringr::str_detect(u, "(?i)camelid|llama|alpaca") ~ "Camelids, other",
    stringr::str_detect(u, "(?i)camel") ~ "Camels",
    stringr::str_detect(u, "(?i)horse") ~ "Horses",
    stringr::str_detect(u, "(?i)^mules?\\b") &
      !stringr::str_detect(u, "(?i)ass|donkey") ~ "Mules",
    stringr::str_detect(u, "(?i)\\bass(es)?\\b|donkey") &
      !stringr::str_detect(u, "(?i)mule") ~ "Asses",
    stringr::str_detect(u, "(?i)rodent") ~ "Rodents, other",
    .default = u
  )
  mapped[match(s, u)]
}

#' @noRd
.legacy_dressing_catalog <- function() {
  src <- paste0(
    "WHEP legacy hardcoded defaults (unsourced; previously mis-cited ",
    "as IPCC 2019 Table 10.1)"
  )
  note <- paste0(
    "Legacy species-level constant retained as default under Policy 18 ",
    "(whep#1937)."
  )
  tibble::tribble(
    ~species,    ~dressing_pct,
    "Cattle",    0.55,
    "Buffaloes", 0.55,
    "Sheep",     0.45,
    "Goats",     0.45,
    "Pigs",      0.75
  ) |>
    dplyr::mutate(
      polity_code = "GLOBAL",
      gleam_region = NA_character_,
      dressing_source_scope = "legacy_species",
      source = src,
      source_page_or_table = "R/livestock_bridge.R",
      n_countries = NA_integer_,
      notes = note
    ) |>
    dplyr::select(
      "species",
      "polity_code",
      "gleam_region",
      "dressing_pct",
      "dressing_source_scope",
      "source",
      "source_page_or_table",
      "n_countries",
      "notes"
    )
}

#' @noRd
.gleam_dressing_catalog <- function() {
  gleam_src <- "FAO (2022) GLEAM 3.0 Supplement S1"
  abbrev <- .dressing_region_abbrev()
  gdp <- whep::gleam_dressing_percentages |>
    dplyr::mutate(
      reg = dplyr::coalesce(
        unname(abbrev[.data$gleam_region]),
        .data$gleam_region
      )
    )

  # Country-specific industrial pig values (32 non-NA WE countries; Monaco NA).
  country_raw <- gdp |>
    dplyr::filter(!is.na(.data$country), !is.na(.data$dressing_percent))
  norm_country <- stringr::str_replace(
    country_raw$country,
    "^U\\.K\\.",
    "United Kingdom"
  )
  pol_country <- dplyr::coalesce(
    suppressWarnings(resolve_polity_label(norm_country, year = 2020L)),
    suppressWarnings(
      resolve_polity_label(norm_country, source = "faostat", year = 2020L)
    )
  )
  country_rows <- country_raw |>
    dplyr::transmute(
      species = "Pigs",
      polity_code = pol_country,
      gleam_region = .data$reg,
      dressing_pct = .data$dressing_percent / 100,
      dressing_source_scope = "country",
      source = gleam_src,
      source_page_or_table = "Table S.9.1",
      n_countries = 1L,
      notes = paste0(
        "Country-specific industrial pig value: ",
        .data$country,
        "."
      )
    ) |>
    dplyr::filter(!is.na(.data$polity_code))

  # Regional rows: Beef cohorts mean for Cattle, 3-cohort mean for Buffaloes,
  # direct regional values for Sheep, Goats, Chicken (Broilers), and Pigs
  # (Industrial; WE regional fallback is median of the 32 WE country values).
  reg_non_pig <- gdp |>
    dplyr::filter(
      is.na(.data$country),
      (.data$species == "Cattle" & .data$production_system == "Beef") |
        .data$species %in% c("Buffaloes", "Sheep", "Goats") |
        (.data$species == "Chicken" & .data$production_system == "Broilers")
    ) |>
    dplyr::summarise(
      dressing_pct = mean(.data$dressing_percent, na.rm = TRUE) / 100,
      .by = c("species", "reg")
    )
  reg_pig_other <- gdp |>
    dplyr::filter(
      is.na(.data$country),
      .data$species == "Pigs",
      .data$production_system == "Industrial",
      !is.na(.data$dressing_percent)
    ) |>
    dplyr::transmute(
      species = "Pigs",
      reg = .data$reg,
      dressing_pct = .data$dressing_percent / 100
    )
  reg_pig_we <- tibble::tibble(
    species = "Pigs",
    reg = "Western Europe",
    dressing_pct = stats::median(country_rows$dressing_pct)
  )
  regional_rows <- dplyr::bind_rows(reg_non_pig, reg_pig_other, reg_pig_we) |>
    dplyr::transmute(
      species = .data$species,
      polity_code = NA_character_,
      gleam_region = .data$reg,
      dressing_pct = .data$dressing_pct,
      dressing_source_scope = "gleam_region",
      source = gleam_src,
      source_page_or_table = "Table S.9.1",
      n_countries = NA_integer_,
      notes = dplyr::case_when(
        .data$species == "Cattle" ~
          "Mean of GLEAM 3.0 Beef cattle cohorts in region.",
        .data$species == "Buffaloes" ~
          "Mean of GLEAM 3.0 buffalo cohorts in region.",
        .data$species == "Chicken" ~
          "GLEAM 3.0 broiler chicken value in region.",
        .data$species == "Pigs" & .data$reg == "Western Europe" ~
          "Median of 32 Western European industrial pig countries in Table S.9.1.",
        .data$species == "Pigs" ~
          "GLEAM 3.0 industrial pig value in region.",
        .default = "GLEAM 3.0 regional value."
      )
    )

  global_rows <- regional_rows |>
    dplyr::summarise(
      dressing_pct = stats::median(.data$dressing_pct),
      .by = "species"
    ) |>
    dplyr::mutate(
      polity_code = "GLOBAL",
      gleam_region = NA_character_,
      dressing_source_scope = "global_median",
      source = gleam_src,
      source_page_or_table = "Table S.9.1",
      n_countries = NA_integer_,
      notes = "Median across the 10 GLEAM 3.0 regions."
    ) |>
    dplyr::select(dplyr::all_of(names(regional_rows)))

  dplyr::bind_rows(global_rows, regional_rows, country_rows)
}

#' @noRd
.tcf_dressing_catalog <- function() {
  whep_coef_table("carcass_dressing_percentages") |>
    dplyr::mutate(
      gleam_region = NA_character_,
      dressing_source_scope = dplyr::case_when(
        is.na(.data$dressing_pct) ~ "unsourced",
        .data$polity_code == "GLOBAL" ~ "global_median",
        .default = "country"
      ),
      n_countries = as.integer(.data$n_countries)
    ) |>
    dplyr::select(
      "species",
      "polity_code",
      "gleam_region",
      "dressing_pct",
      "dressing_source_scope",
      "source",
      "source_page_or_table",
      "n_countries",
      "notes"
    )
}

#' @noRd
.gleam_fao_dressing_catalog <- function() {
  cached <- .dressing_cache[["gleam_fao"]]
  if (!is.null(cached)) {
    return(cached)
  }
  out <- dplyr::bind_rows(
    .gleam_dressing_catalog(),
    .tcf_dressing_catalog()
  )
  .dressing_cache[["gleam_fao"]] <- out
  out
}

#' @noRd
.dressing_empty_result <- function() {
  tibble::tibble(
    species = character(),
    polity_code = character(),
    gleam_region = character(),
    dressing_pct = numeric(),
    dressing_source_scope = character(),
    source = character(),
    source_page_or_table = character(),
    n_countries = integer(),
    notes = character()
  )
}

#' @noRd
.resolve_dressing_pairs <- function(species_vec, polity_vec, source) {
  n <- length(species_vec)
  if (n == 0L) {
    return(.dressing_empty_result())
  }
  sp_key <- .dressing_species_key(species_vec)
  pol_req <- as.character(polity_vec)
  pol_req[is.na(pol_req) | pol_req == ""] <- "GLOBAL"

  if (identical(source, "legacy")) {
    leg <- .legacy_dressing_catalog()
    idx <- match(sp_key, leg$species)
    hit <- !is.na(idx)
    return(tibble::tibble(
      species = sp_key,
      polity_code = pol_req,
      gleam_region = NA_character_,
      dressing_pct = dplyr::if_else(hit, leg$dressing_pct[idx], NA_real_),
      dressing_source_scope = dplyr::if_else(
        hit,
        "legacy_species",
        "unsourced"
      ),
      source = dplyr::if_else(hit, leg$source[idx], "none"),
      source_page_or_table = dplyr::if_else(
        hit,
        leg$source_page_or_table[idx],
        "none"
      ),
      n_countries = dplyr::if_else(hit, NA_integer_, 0L),
      notes = dplyr::if_else(
        hit,
        leg$notes[idx],
        "No legacy dressing fraction defined for this species."
      )
    ))
  }

  cat_tbl <- .gleam_fao_dressing_catalog()
  country_tbl <- cat_tbl |>
    dplyr::filter(.data$dressing_source_scope == "country") |>
    dplyr::mutate(iso3 = .bridge_polity_iso3(.data$polity_code))
  region_tbl <- cat_tbl |>
    dplyr::filter(.data$dressing_source_scope == "gleam_region")
  global_tbl <- cat_tbl |>
    dplyr::filter(.data$polity_code == "GLOBAL")

  # Preallocate outputs with unsourced defaults.
  unsourced_note <- paste0(
    "No verified primary source found in FAO TCF (1992-1996) ",
    "or GLEAM 3.0 Supplement S1."
  )
  out <- tibble::tibble(
    species = sp_key,
    polity_code = pol_req,
    gleam_region = rep(NA_character_, n),
    dressing_pct = rep(NA_real_, n),
    dressing_source_scope = rep("unsourced", n),
    source = rep("none", n),
    source_page_or_table = rep("none", n),
    n_countries = rep(0L, n),
    notes = rep(unsourced_note, n)
  )
  resolved <- rep(FALSE, n)

  # 1. Exact country polity_code match.
  not_global <- pol_req != "GLOBAL"
  c_key_pol <- paste(country_tbl$species, country_tbl$polity_code, sep = "\r")
  m_exact <- match(paste(sp_key, pol_req, sep = "\r"), c_key_pol)
  hit1 <- not_global & !is.na(m_exact)
  if (any(hit1)) {
    out <- .fill_dressing_rows(out, which(hit1), country_tbl, m_exact[hit1])
    resolved[hit1] <- TRUE
  }

  # 2. Same-ISO3 country match for historical epochs of a reported country.
  rem2 <- !resolved & not_global
  if (any(rem2)) {
    req_iso3 <- .bridge_polity_iso3(pol_req[rem2])
    c_iso <- country_tbl |> dplyr::filter(!is.na(.data$iso3))
    c_key_iso <- paste(c_iso$species, c_iso$iso3, sep = "\r")
    m_iso <- match(paste(sp_key[rem2], req_iso3, sep = "\r"), c_key_iso)
    sub_hit <- !is.na(req_iso3) & !is.na(m_iso)
    if (any(sub_hit)) {
      idx_all <- which(rem2)[sub_hit]
      out <- .fill_dressing_rows(out, idx_all, c_iso, m_iso[sub_hit])
      resolved[idx_all] <- TRUE
    }
  }

  # 3. GLEAM regional match via polity_regions / overrides.
  rem3 <- !resolved & not_global
  if (any(rem3)) {
    req_reg <- .gleam_region_for_polity(pol_req[rem3])
    r_key <- paste(region_tbl$species, region_tbl$gleam_region, sep = "\r")
    m_reg <- match(paste(sp_key[rem3], req_reg, sep = "\r"), r_key)
    sub_hit <- !is.na(req_reg) & !is.na(m_reg)
    if (any(sub_hit)) {
      idx_all <- which(rem3)[sub_hit]
      out <- .fill_dressing_rows(out, idx_all, region_tbl, m_reg[sub_hit])
      resolved[idx_all] <- TRUE
    }
  }

  # 4. Global median or explicit unsourced catalog row.
  rem4 <- !resolved
  if (any(rem4)) {
    m_glob <- match(sp_key[rem4], global_tbl$species)
    sub_hit <- !is.na(m_glob)
    if (any(sub_hit)) {
      idx_all <- which(rem4)[sub_hit]
      out <- .fill_dressing_rows(out, idx_all, global_tbl, m_glob[sub_hit])
    }
  }

  out
}

#' @noRd
.fill_dressing_rows <- function(out, idx_out, tbl, idx_tbl) {
  cols <- c(
    "gleam_region",
    "dressing_pct",
    "dressing_source_scope",
    "source",
    "source_page_or_table",
    "n_countries",
    "notes"
  )
  out[idx_out, cols] <- tbl[idx_tbl, cols]
  out
}

#' @noRd
.dressing_method_label <- function(resolved, dressing_source) {
  if (identical(dressing_source, "legacy")) {
    return(dplyr::if_else(
      resolved$dressing_source_scope == "legacy_species",
      "legacy",
      "unsourced"
    ))
  }
  is_gleam <- stringr::str_detect(resolved$source, "GLEAM")
  is_tcf <- stringr::str_detect(resolved$source, "Technical Conversion Factors")
  dplyr::case_when(
    is_gleam & resolved$dressing_source_scope == "country" ~ "gleam_country",
    is_gleam & resolved$dressing_source_scope == "gleam_region" ~
      "gleam_region",
    is_gleam & resolved$dressing_source_scope == "global_median" ~
      "gleam_global_median",
    is_tcf & resolved$dressing_source_scope == "country" ~ "fao_tcf_country",
    is_tcf & resolved$dressing_source_scope == "global_median" ~
      "fao_tcf_global_median",
    .default = "unsourced"
  )
}
