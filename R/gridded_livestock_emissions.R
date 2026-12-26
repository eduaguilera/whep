# nolint start: object_length_linter.
# Per-cell IPCC livestock emissions.
#
# WHY THIS EXISTS (whep#1016): the gridded livestock artifact carries
# enteric_ch4_kt, manure_ch4_kt and manure_n2o_kt as EXACTLY ZERO in all
# 208,244 country rows it is spatialized from, because the country table it
# joins no longer holds those FAOSTAT elements and the join's NAs are turned
# into literal zeros. This module computes the three quantities per cell from
# WHEP's own IPCC model instead of disaggregating a national total, so the
# climate zone, the ambient temperature and the diet vary within a country
# rather than being one national constant.
#
# CONFIRMED FACTS (checked in this repo; do not re-derive):
# - `estimate_energy_demand()` performs no aggregation, no national join and no
#   normalisation over its input: every summarise() is over package reference
#   tables and every join is a broadcast lookup. It is therefore safe to apply
#   per cell unchanged, which is what makes a per-cell run tractable at all.
# - The FAOSTAT emission family (`*_kt`, kilotonnes) and the IPCC family
#   (`enteric_ch4_tier1|2`, kilograms) never met anywhere in the package.
#   `livestock_emissions_to_kt()` below is that bridge, in one place.
# - `ipcc_tier2_energy_coefs` covers Cattle, Buffalo, Sheep and Goats only.
#   Since whep#1028 Tier 2 gives camels, equines, swine and poultry their
#   Tier 1 value by default, stamped in `method_*`; with
#   `options$tier2_uncovered = "leave_na"` they stay NA (warned), never zero.

#' Build per-cell livestock greenhouse-gas emissions.
#'
#' @description
#' Run the IPCC 2019 livestock emission model on a gridded herd, one 0.5-degree
#' cell at a time, and return enteric CH4, manure CH4 and manure N2O in
#' kilotonnes per cell, year and species.
#'
#' Unlike a spatial disaggregation of a national emission total, this resolves
#' the drivers that actually vary within a country: the manure-management
#' climate zone and the ambient temperature come from the cell
#' ([build_cell_climate_zone()]), and the diet quality comes from the cell's own
#' feed mix when one is available. A national total spread over cells cannot
#' show any of that, because every cell of a country then carries the same
#' implied climate and diet.
#'
#' **Both grains are reported.** The gridded sum is the primary output. The
#' same model is also run once per country on the head-weighted national mean
#' temperature and the national diet, and each cell additionally carries that
#' national estimate rescaled onto it (`*_national_kt`) plus the per-country
#' ratio between the two (`divergence_*`). The global difference between the
#' two grains is small while the per-country difference is not, so the
#' per-country ratio is emitted per row rather than summarised away.
#'
#' @param gridded_livestock A tibble of gridded head counts (required unless
#'   `example = TRUE`), for example from
#'   [build_gridded_livestock()], with columns `lon`, `lat`, `year`,
#'   `polity_code`, `heads`, and either `species` (an
#'   IPCC species label such as `"Cattle, dairy"`) or `species_group` (a
#'   spatializer group label). Groups that name more than one IPCC species
#'   (`"sheep_goats"`, `"equines"`, `"poultry"`, `"other"`) are split as
#'   `method_species` says. Polity columns and cell identifiers are preserved
#'   when present.
#' @param method_diet How each row's `diet_quality` is resolved, in decreasing
#'   rigour:
#'   - `"per_cell_feed"` (default): from the cell's own feed mix, falling back
#'     per row to that country's national mix where a cell has no classifiable
#'     feed. Needs `data$feed_intake` at cell grain (a `sub_territory` column),
#'     for example from [build_feed_intake_local()].
#'   - `"national_feed"`: from the country's feed mix. Needs
#'     `data$feed_intake` in CBS format, for example from
#'     `get_feed_intake(format = "cbs")`.
#'   - `"uniform_medium"`: every row gets the IPCC `"Medium"` diet. This is an
#'     assumption, not a measurement, and is never selected implicitly.
#'
#'   Whatever is requested, the value actually used is recorded per row in
#'   `method_diet`. A row that no requested method resolves aborts.
#' @param method_species How a `species_group` that names more than one IPCC
#'   species is split into its species:
#'   - `"national_head_share"` (default): each cell's group head count is
#'     divided among the group's members in the proportions the country itself
#'     reports, from the national head counts by live-animal item
#'     (`data$species_heads`). The members are read from the same
#'     `livestock_mapping.csv` the spatializer summed them with, so the split
#'     inverts that grouping at national level: a country's gridded species
#'     mix equals its reported one, and the group's gridded head total is
#'     conserved exactly. It assumes the species mix is the
#'     same in every cell of a country, which is also what the spatializer
#'     assumed, because it gave all members of a group one spatial proxy.
#'     Polities are matched natively on `(polity_code, year)`. A cell whose
#'     polity-year has no member in the head table is returned with `NA`
#'     emissions and a warning, never split on an invented ratio.
#'   - `"refuse"`: abort on any aggregate group, the behaviour before whep#1126.
#'
#'   The rung used is recorded per row in `method_species`.
#' @param method_climate_gap What happens to a cell that has no row in the
#'   climate table, which is where the climate land mask disagrees with the
#'   livestock grid (coastlines, reclaimed land, small islands):
#'   - `"nearest_cell"` (default): the cell takes the mean annual temperature
#'     of its nearest climate cell in the same year (great-circle distance
#'     between cell centres; equidistant cells are averaged), and its zone is
#'     classified from that. `method_climate_zone` reads
#'     `"nearest_cell; <the donor's method>"`. Only cells up to three grid
#'     steps away are searched; a gap with none that close aborts, because it
#'     means the climate table does not cover the herd.
#'   - `"drop"`: such rows are removed, with a warning naming their head
#'     count. Their emissions are then absent from every total.
#'   - `"refuse"`: abort, the behaviour before whep#1126.
#'
#'   No option gives a gap cell a default zone.
#' @param tier IPCC tier, `2` (default) or `1`. Tier 2 is the default here
#'   because the per-cell drivers only enter the Tier 2 energy and
#'   manure-management equations; Tier 1 emission factors carry no climate,
#'   temperature or diet dimension, so a Tier 1 grid differs from a
#'   disaggregated national total only by rounding.
#' @inheritParams manure_engine_options
#' @param data Optional named list of pre-loaded inputs: `cell_climate` (a
#'   [build_cell_climate_zone()] output), `feed_intake` (a feed-intake table)
#'   and `species_heads` (national head counts by live-animal item, with
#'   `year`, `polity_code`, `item_cbs_code` and `value`
#'   or `heads`, optionally `unit`; rows with a `unit` other than `"heads"`
#'   are ignored, except `"t_head"` rows, which give the milk yield, see
#'   section "Milk yield"). `cell_climate` falls back to [build_cell_climate_zone()],
#'   which reads CRU from `WHEP_CRU_DIR`. `species_heads` falls back to
#'   [get_primary_production()], the source the spatializer's country table
#'   is built from, and is read only when an aggregate group is present.
#'   `feed_intake` has no fallback: the readers that produce it rebuild the
#'   whole feed allocation, so it is supplied or the diet method is
#'   `"uniform_medium"`.
#' @param example If `TRUE`, return a small fixture instead of reading remote
#'   data. Defaults to `FALSE`.
#'
#' @section Milk yield:
#' Tier 2 lactation energy (IPCC 2019 Eq 10.8) needs a milk yield per dairy
#' cow. It is taken, in this order, from a `milk_yield_kg_day` column on
#' `gridded_livestock`, or from the realised national yield of the `t_head`
#' rows of `data$species_heads` (milk tonnes per head and year, converted to
#' kilograms per day as [prepare_livestock_emissions()] does). A dairy row
#' that neither supplies aborts: the yield is never filled with zero, which
#' would book every dairy cow as giving no milk.
#'
#' @return A tibble with one row per `year`, `polity_code`, `lon`, `lat` and
#'   `species`:
#' - `heads`: Head count in the cell.
#' - `enteric_ch4_kt`, `manure_ch4_kt`, `manure_n2o_kt`: Gridded emissions
#'   (kilotonnes), the primary output.
#' - `enteric_ch4_national_kt`, `manure_ch4_national_kt`,
#'   `manure_n2o_national_kt`: The national-grain estimate rescaled onto the
#'   cell, so summing these over a country reproduces the national-grain run.
#' - `divergence_enteric_ch4`, `divergence_manure_ch4`,
#'   `divergence_manure_n2o`: Per-country ratio of the gridded total to the
#'   national-grain total. `1` means the two grains agree.
#' - `mean_annual_temp_c`, `climate_zone`, `diet_quality`: The resolved
#'   per-cell drivers.
#' - `species_group`: The spatializer group, when the input carried one.
#' - `method_species`: How the row's `species` was resolved: `"supplied"`,
#'   `"one_to_one"` (the group is a single species), `"national_head_share"` or
#'   `"unsplit_no_national_mix"` (emissions `NA`, see `method_species`).
#' - `method_climate_zone`: How the cell's climate zone was resolved, from
#'   [build_cell_climate_zone()], prefixed `"nearest_cell; "` when it was
#'   taken from the nearest climate cell (see `method_climate_gap`).
#' - `method_diet`, `method_enteric`,
#'   `method_manure_ch4`, `method_manure_n2o`: Method tracking.
#'
#' plus the polity columns below.
#'
#' @inheritSection whep_polity_columns Polity columns
#'
#' @export
#'
#' @examples
#' build_gridded_livestock_emissions(example = TRUE)
build_gridded_livestock_emissions <- function(
  gridded_livestock = NULL,
  method_diet = c("per_cell_feed", "national_feed", "uniform_medium"),
  method_species = c("national_head_share", "refuse"),
  method_climate_gap = c("nearest_cell", "drop", "refuse"),
  tier = 2,
  options = list(),
  data = list(),
  example = FALSE
) {
  if (isTRUE(example)) {
    return(.example_gridded_livestock_emissions())
  }
  method_diet <- rlang::arg_match(method_diet)
  method_species <- rlang::arg_match(method_species)
  method_climate_gap <- rlang::arg_match(method_climate_gap)
  tier <- .check_ghg_tier(tier)
  # Validated here so an unknown option aborts before the climate join, not
  # minutes later inside the manure engine.
  .manure_options(options)
  gridded_livestock_in <- gridded_livestock
  gridded_livestock <- .check_gridded_livestock(gridded_livestock)
  species_heads <- data$species_heads
  if (is.null(species_heads) && .needs_national_heads(gridded_livestock)) {
    species_heads <- .read_species_heads(sort(unique(gridded_livestock$year)))
  }
  herd <- gridded_livestock |>
    .resolve_gridded_species(method_species, species_heads) |>
    .attach_milk_yield(species_heads)
  cells <- herd |>
    dplyr::filter(!is.na(species)) |>
    .join_cell_climate(data$cell_climate, method_climate_gap)
  cells$sub_territory <- .lve_map_pair(cells$lon, cells$lat, .cell_id)
  diet_res <- .lve_resolve_diet_bundle(cells, method_diet, data$feed_intake)
  cells <- diet_res$data

  gridded <- .emissions_at_grain(
    cells,
    tier,
    .cell_group_keys(cells),
    options
  )
  national <- cells |>
    .national_livestock_input() |>
    .resolve_diet_quality(
      .national_diet_method(method_diet),
      data$feed_intake,
      national_diet = diet_res$national_diet
    ) |>
    .emissions_at_grain(tier, c("year", "polity_code", "species"), options)

  out <- .attach_national_grain(gridded, national) |>
    .bind_unsplit_rows(dplyr::filter(herd, is.na(species)))
  .add_reporting_polity_columns(out) |>
    whep_carry_access(
      gridded_livestock_in,
      cells,
      data$cell_climate,
      data$feed_intake,
      data$species_heads,
      species_heads
    )
}

#' Convert IPCC per-animal livestock emissions from kilograms to kilotonnes.
#'
#' @description
#' Bridge the two unit families the package carries. The IPCC calculators
#' ([calculate_livestock_emissions()] and friends) emit kilograms of gas in
#' `enteric_ch4_tier1`/`enteric_ch4_tier2`, `manure_ch4_tier1`/
#' `manure_ch4_tier2` and `manure_n2o_total`. The FAOSTAT-shaped gridded and
#' national artifacts carry kilotonnes in `enteric_ch4_kt`, `manure_ch4_kt` and
#' `manure_n2o_kt`. Nothing converted between them, so the two families never
#' met; this is the one place that conversion happens.
#'
#' The factor is exact: 1 kilotonne is 1e6 kilograms.
#'
#' @param data A tibble from the IPCC livestock calculators, carrying the
#'   kilogram columns for the requested `tier`. A missing column aborts rather
#'   than being treated as zero.
#' @param tier IPCC tier the kilogram columns come from, `2` (default) or `1`.
#'
#' @return `data` with `enteric_ch4_kt`, `manure_ch4_kt` and `manure_n2o_kt`
#'   added.
#' @export
#'
#' @examples
#' tibble::tibble(
#'   enteric_ch4_tier1 = 8e7,
#'   manure_ch4_tier1 = 1e7,
#'   manure_n2o_total = 5e5
#' ) |>
#'   livestock_emissions_to_kt(tier = 1)
livestock_emissions_to_kt <- function(data, tier = 2) {
  tier <- .check_ghg_tier(tier)
  pairs <- .emission_kt_columns(tier)
  missing <- setdiff(pairs$kg, names(data))
  if (length(missing) > 0L) {
    cli::cli_abort(c(
      "Cannot convert to kilotonnes: {.field {missing}} {?is/are} absent.",
      i = "Expected the Tier {tier} output of
           {.fun calculate_livestock_emissions}."
    ))
  }
  scale <- .kg_per_kilotonne()
  out <- tibble::new_tibble(.subset(data, seq_along(data)), nrow = nrow(data))
  out$enteric_ch4_kt <- out[[pairs$kg[1L]]] / scale
  out$manure_ch4_kt <- out[[pairs$kg[2L]]] / scale
  out$manure_n2o_kt <- out[[pairs$kg[3L]]] / scale
  whep_carry_access(out, data)
}

# Private helpers ----

# 1 kilotonne = 1e6 kilograms. Exact, by definition of the SI prefixes.
.kg_per_kilotonne <- function() {
  1e6
}

.emission_kt_names <- function() {
  c("enteric_ch4_kt", "manure_ch4_kt", "manure_n2o_kt")
}

# Kilogram source column -> kilotonne target column, per tier. Manure N2O has
# one name at both tiers because `.calc_manure_n2o_tier1()` writes into the
# same `manure_n2o_total` column the Tier 2 path uses.
.emission_kt_columns <- function(tier) {
  tibble::tibble(
    kg = c(
      paste0("enteric_ch4_tier", tier),
      paste0("manure_ch4_tier", tier),
      "manure_n2o_total"
    ),
    kt = .emission_kt_names()
  )
}

# Columns a gridded herd must carry, plus the zero-head trim. A zero-head cell
# contributes nothing and would give the head-weighted national temperature a
# zero weight, so it is dropped before anything else.
.check_gridded_livestock <- function(gridded_livestock) {
  if (is.null(gridded_livestock)) {
    cli::cli_abort(
      "{.arg gridded_livestock} is required unless {.code example = TRUE}."
    )
  }
  cells <- tibble::as_tibble(gridded_livestock)
  required <- c("lon", "lat", "year", "heads")
  missing <- setdiff(required, names(cells))
  if (length(missing) > 0L) {
    cli::cli_abort(
      "{.arg gridded_livestock} is missing required column{?s}:
       {.field {missing}}."
    )
  }
  if (!any(rlang::has_name(cells, c("species", "species_group")))) {
    cli::cli_abort(
      "{.arg gridded_livestock} needs a {.field species} or
       {.field species_group} column."
    )
  }
  if (!is.numeric(cells$heads)) {
    cli::cli_abort(
      "{.field heads} in {.arg gridded_livestock} must be numeric.",
      class = "whep_gridded_livestock_heads"
    )
  }
  bad_nf <- is.infinite(cells$heads) | is.nan(cells$heads)
  if (any(bad_nf)) {
    cli::cli_abort(
      "{.field heads} in {.arg gridded_livestock} contains {sum(bad_nf)}
       non-finite value{?s} ({.val Inf}, {.val -Inf}, or {.val NaN}).",
      class = "whep_gridded_livestock_heads"
    )
  }
  bad_neg <- !is.na(cells$heads) & cells$heads < 0
  if (any(bad_neg)) {
    cli::cli_abort(
      "{.field heads} in {.arg gridded_livestock} contains {sum(bad_neg)}
       negative value{?s}.",
      class = "whep_gridded_livestock_heads"
    )
  }
  cells <- .lve_ensure_polity_key(cells)
  keep <- !is.na(cells$heads) & cells$heads > 0
  if (all(keep)) cells else vctrs::vec_slice(cells, which(keep))
}

# Spatializer group -> IPCC species label and the live-animal commodity code the
# feed-intake tables key their diets on, for the groups that are one species.
#
# The groups left out ("sheep_goats", "equines", "poultry", "other") are
# aggregates over species whose IPCC coefficients differ: sheep Ym 6.7 vs goats
# 5.5 and different weights, horses vs mules and asses, ducks, geese and
# turkeys on different commodity codes, and three unrelated small stock. They
# are never assigned to whichever member sorts first; `.split_aggregate_groups()`
# divides them by the country's own reported species mix (whep#1126).
.gridded_species_map <- function() {
  tibble::tribble(
    ~species_group,       ~species,             ~item_cbs_code,
    "cattle_dairy",       "Cattle, dairy",      960L,
    "cattle_non_dairy",   "Cattle, non-dairy",  961L,
    "buffalo",            "Buffalo",            946L,
    "camels",             "Camels",             1126L,
    "pigs",               "Pigs",               1049L,
    "chickens_layers",    "Chickens, layers",   1052L,
    "chickens_broilers",  "Chickens, broilers", 1053L
  )
}

# Give every row an IPCC `species` and the `item_cbs_code` the diet is keyed on,
# and say how in `method_species`. A caller-supplied `species` wins; a
# single-species `species_group` is resolved through the crosswalk above; an
# aggregate group is split, or refused under `method_species = "refuse"`. Rows
# an aggregate split cannot resolve come back with `species` NA.
.resolve_gridded_species <- function(
  cells,
  method_species = "national_head_share",
  species_heads = NULL
) {
  if (rlang::has_name(cells, "species")) {
    return(
      .attach_species_item_code(cells) |>
        dplyr::mutate(method_species = "supplied")
    )
  }
  lookup <- .gridded_species_map()
  unresolved <- setdiff(unique(cells$species_group), lookup$species_group)
  if (length(unresolved) > 0L && method_species == "refuse") {
    cli::cli_abort(c(
      "{length(unresolved)} {.field species_group} value{?s} name{?s/} more
       than one IPCC species: {.val {unresolved}}.",
      i = "{.code method_species = \"refuse\"} does not split
           {cli::qty(unresolved)}{?it/them}.",
      i = "Select {.val national_head_share}, supply a {.field species}
           column with an IPCC species label, or spatialize at species grain."
    ))
  }
  single <- cells |>
    dplyr::filter(species_group %in% lookup$species_group) |>
    dplyr::left_join(lookup, by = "species_group") |>
    dplyr::mutate(method_species = "one_to_one")
  aggregate <- dplyr::filter(cells, !species_group %in% lookup$species_group)
  if (nrow(aggregate) == 0L) {
    return(single)
  }
  dplyr::bind_rows(
    single,
    .split_aggregate_groups(
      aggregate,
      species_heads %||% .read_species_heads(sort(unique(cells$year)))
    )
  )
}

# The members of every group the spatializer sums, read from the same
# `livestock_mapping.csv` its producer groups national stocks with, so the split
# cannot disagree with the grouping it inverts. The species label is the
# `animals_codes` name of the same commodity code, which is what the emission
# calculators and the feed-intake tables key on.
.livestock_group_members <- function() {
  path <- system.file("extdata", "livestock_mapping.csv", package = "whep")
  labels <- tibble::as_tibble(animals_codes) |>
    dplyr::distinct(item_cbs_code, .keep_all = TRUE) |>
    dplyr::transmute(
      item_cbs_code = as.integer(item_cbs_code),
      species = item_cbs
    )
  readr::read_csv(path, show_col_types = FALSE) |>
    dplyr::transmute(species_group, item_cbs_code = as.integer(item_code)) |>
    dplyr::inner_join(labels, by = "item_cbs_code")
}

# National head counts by live-animal item, from the production table the
# spatializer's country input is built from. Read only when a split is needed.
.read_species_heads <- function(years) {
  get_primary_production(years = years) |>
    tibble::as_tibble()
}

# Whether the national production table is needed: an aggregate group to split,
# or a dairy herd whose milk yield the caller did not supply.
.needs_national_heads <- function(cells) {
  groups <- cells[["species_group"]]
  species <- cells[["species"]]
  has_milk <- rlang::has_name(cells, "milk_yield_kg_day")
  aggregate <- !is.null(groups) &&
    !rlang::has_name(cells, "species") &&
    any(!groups %in% .gridded_species_map()$species_group)
  dairy <- (!is.null(groups) && any(groups == "cattle_dairy")) ||
    (!is.null(species) && any(.is_dairy(species)))
  aggregate || (dairy && !has_milk)
}

# Give every dairy row the realised milk yield of its country and year, from the
# `t_head` rows of the national production table (the derivation
# `prepare_livestock_emissions()` uses). A caller-supplied `milk_yield_kg_day`
# column is kept. A dairy row left without a yield aborts: the energy model
# would coalesce it to zero, and a zero cannot be told from "these cows give no
# milk" once it is downstream (whep#1439, AGENTS.md "Absent inputs must not
# become zeros").
.attach_milk_yield <- function(herd, species_heads) {
  dairy <- !is.na(herd$species) & .is_dairy(herd$species)
  if (rlang::has_name(herd, "milk_yield_kg_day")) {
    return(.check_dairy_milk(herd, dairy))
  }
  yields <- .national_milk_yields(species_heads)
  if (is.null(yields) || !any(dairy)) {
    return(.check_dairy_milk(herd, dairy))
  }
  join_cols <- intersect(
    c("year", "polity_code", "item_cbs_code"),
    names(yields)
  )
  pos <- .lve_match_keys(herd, yields, join_cols)
  herd$milk_yield_kg_day <- yields$milk_yield_kg_day[pos]
  .check_dairy_milk(herd, dairy)
}

.national_milk_yields <- function(species_heads) {
  if (is.null(species_heads) || !rlang::has_name(species_heads, "unit")) {
    return(NULL)
  }
  rows <- tibble::as_tibble(species_heads) |>
    .ensure_polity_key()
  yields <- .extract_production_yields(rows, animals_codes)
  if (is.null(yields) || !rlang::has_name(yields, "milk_yield_kg_day")) {
    return(NULL)
  }
  yields |>
    dplyr::filter(!is.na(milk_yield_kg_day)) |>
    dplyr::summarise(
      milk_yield_kg_day = max(milk_yield_kg_day),
      .by = dplyr::any_of(c("year", "polity_code", "item_cbs_code"))
    )
}

.check_dairy_milk <- function(herd, dairy) {
  unresolved <- dairy & is.na(herd[["milk_yield_kg_day"]] %||% NA_real_)
  if (any(unresolved)) {
    cli::cli_abort(c(
      "{sum(unresolved)} dairy gridded row{?s} {?has/have} no milk yield.",
      i = "Tier 2 lactation energy would be zero for those cows, which
           cannot be told from a measured zero yield.",
      i = "Supply a {.field milk_yield_kg_day} column, or
           {.code data$species_heads} with the {.val t_head} milk rows of
           {.fun get_primary_production} for the same years and countries."
    ))
  }
  herd
}

# Each member's share of its group's national herd, per year and polity.
# A member the polity does not report contributes no row, and a group the
# polity reports no member of has no share at all: that is a missing input,
# which the caller reports, never a zero-head split.
.national_species_shares <- function(species_heads, members) {
  heads <- .check_species_heads(species_heads)
  heads |>
    dplyr::transmute(
      year = as.integer(year),
      polity_code = as.character(.data$polity_code),
      item_cbs_code = as.integer(item_cbs_code),
      heads_item = .data[[.species_heads_value_col(heads)]]
    ) |>
    dplyr::inner_join(members, by = "item_cbs_code") |>
    dplyr::filter(!is.na(heads_item), heads_item > 0) |>
    dplyr::summarise(
      heads_item = sum(heads_item),
      .by = c(
        "year",
        "polity_code",
        "species_group",
        "species",
        "item_cbs_code"
      )
    ) |>
    dplyr::mutate(
      species_share = heads_item / sum(heads_item),
      .by = c("year", "polity_code", "species_group")
    ) |>
    dplyr::select(-heads_item)
}

# Columns a national head table must carry, and only its head rows.
.check_species_heads <- function(species_heads) {
  heads <- tibble::as_tibble(species_heads)
  if (rlang::has_name(heads, "unit")) {
    .check_species_heads_unit(heads)
    heads <- dplyr::filter(heads, unit == "heads")
  }
  missing <- setdiff(c("year", "item_cbs_code"), names(heads))
  if (length(missing) > 0L || is.null(.species_heads_value_col(heads))) {
    cli::cli_abort(c(
      "{.code data$species_heads} cannot split an aggregate species group.",
      i = "It needs {.field year}, {.field polity_code}, {.field item_cbs_code}
           and a {.field value} or {.field heads} column, as
           {.fun get_primary_production} returns."
    ))
  }
  .ensure_polity_key(heads)
}

# Aggregate species shares are read from `unit == "heads"`. A production table
# whose unit vocabulary moved matches no row, leaving every aggregate group
# unsplit with NA emissions while head counts still conserve identically and
# the unsplit warning blames missing species rather than the unit (whep#1034).
.check_species_heads_unit <- function(heads) {
  check_labels_supplied(
    heads,
    "unit",
    "heads",
    details = c(
      i = "Aggregate species shares are read from the {.val heads} rows of
           {.code data$species_heads} (or {.fn get_primary_production})."
    )
  )
}

.species_heads_value_col <- function(heads) {
  cols <- intersect(c("heads", "value"), names(heads))
  if (length(cols) == 0L) NULL else cols[[1]]
}

# Divide each aggregate row's heads among the group's members by the national
# share on native `(year, polity_code, species_group)`. Rows with no national
# mix keep `species` NA.
.split_aggregate_groups <- function(cells, species_heads) {
  members <- .livestock_group_members()
  shares <- .national_species_shares(species_heads, members)
  split <- .split_by_share(cells, shares, "national_head_share")
  rest <- dplyr::anti_join(
    cells,
    shares,
    by = c("year", "polity_code", "species_group")
  )
  unsplit <- dplyr::mutate(
    rest,
    species = NA_character_,
    item_cbs_code = NA_integer_,
    method_species = "unsplit_no_national_mix"
  )
  dplyr::bind_rows(split, unsplit)
}

# One row per cell and member, carrying the member's share of the cell's heads.
# Many-to-many by design: many cells per polity, several members per group.
.split_by_share <- function(cells, shares, label) {
  cells |>
    dplyr::inner_join(
      shares,
      by = c("year", "polity_code", "species_group"),
      relationship = "many-to-many"
    ) |>
    dplyr::mutate(heads = heads * species_share, method_species = label) |>
    dplyr::select(-species_share)
}

# Rows an aggregate split could not resolve reach the output with NA emissions
# rather than being dropped or split on a guess, and the head count is named.
.bind_unsplit_rows <- function(emissions, unsplit) {
  if (nrow(unsplit) == 0L) {
    return(emissions)
  }
  lost <- dplyr::summarise(
    unsplit,
    heads = sum(heads),
    .by = c("year", "species_group", "polity_code")
  )
  cli::cli_warn(c(
    "!" = "{nrow(unsplit)} gridded row{?s} of an aggregate species group
      could not be split: the national head table reports no member of the
      group for {nrow(lost)} polity, group and year combination{?s}.",
    i = "Groups: {.val {unique(lost$species_group)}}; polities:
         {.val {unique(lost$polity_code)}}; head count
         {.val {round(sum(lost$heads))}}.",
    i = "Their emissions are {.val NA}, never zero."
  ))
  dplyr::bind_rows(
    emissions,
    dplyr::select(unsplit, dplyr::any_of(names(emissions)))
  )
}

# Key a species-labelled herd to the live-animal commodity code the feed-intake
# tables call the same animal, unless the caller keyed it already.
.attach_species_item_code <- function(cells) {
  if (rlang::has_name(cells, "item_cbs_code")) {
    return(dplyr::mutate(cells, item_cbs_code = as.integer(item_cbs_code)))
  }
  codes <- tibble::as_tibble(animals_codes) |>
    dplyr::distinct(item_cbs, .keep_all = TRUE) |>
    dplyr::transmute(
      species = item_cbs,
      item_cbs_code = as.integer(item_cbs_code)
    )
  dplyr::left_join(cells, codes, by = "species")
}

# Attach the per-cell climate zone and the ambient temperature the Tier 2 energy
# model needs. A cell with no climate row is an unresolved cell, not a
# temperate one: it is filled from its nearest climate cell (stamped), dropped,
# or refused, as `method_climate_gap` says. Never given a default zone.
.join_cell_climate <- function(
  cells,
  cell_climate,
  method_climate_gap = "nearest_cell"
) {
  climate_in <- cell_climate %||%
    build_cell_climate_zone(years = sort(unique(cells$year)))
  climate <- climate_in |>
    tibble::as_tibble() |>
    dplyr::select(
      lon,
      lat,
      year,
      mean_annual_temp_c,
      climate_zone,
      method_climate_zone
    )
  if (vctrs::vec_duplicate_any(climate[, c("lon", "lat", "year")])) {
    n_dup <- sum(vctrs::vec_duplicate_detect(
      climate[, c("lon", "lat", "year")]
    ))
    cli::cli_abort(
      c(
        "{.arg cell_climate} contains duplicate {.field (lon, lat, year)}
         keys ({n_dup} row{?s} involved).",
        "i" = "Each cell and year must have at most one climate row so herd
               counts and emissions are not multiplied during the join."
      ),
      class = "whep_cell_climate_duplicate"
    )
  }
  pos <- .lve_match_keys(cells, climate, c("lon", "lat", "year"))
  joined <- cells
  joined$mean_annual_temp_c <- climate$mean_annual_temp_c[pos]
  joined$climate_zone <- climate$climate_zone[pos]
  joined$method_climate_zone <- climate$method_climate_zone[pos]
  gap <- is.na(joined$climate_zone)
  if (any(gap)) {
    joined <- .resolve_climate_gaps(
      vctrs::vec_slice(joined, which(!gap)),
      dplyr::select(
        vctrs::vec_slice(joined, which(gap)),
        -dplyr::all_of(.climate_cols())
      ),
      climate,
      method_climate_gap
    )
  }
  joined$temperature_c <- joined$mean_annual_temp_c
  whep_carry_access(joined, cells, climate_in)
}

.climate_cols <- function() {
  c("mean_annual_temp_c", "climate_zone", "method_climate_zone")
}

# Rows whose cell has no climate row: refuse them, drop them with a warning, or
# give them their nearest climate cell's temperature.
.resolve_climate_gaps <- function(resolved, gap, climate, method) {
  if (method == "refuse") {
    .abort_climate_gap(gap, "refuse")
  }
  n_cells <- nrow(dplyr::distinct(gap, lon, lat))
  n_heads <- round(sum(gap$heads))
  if (method == "drop") {
    cli::cli_warn(c(
      "!" = "Dropping {nrow(gap)} gridded livestock row{?s} in
        {n_cells} cell{?s} with no climate zone, carrying
        {.val {n_heads}} head.",
      i = "{.code method_climate_gap = \"drop\"}: their emissions are
           absent from every total."
    ))
    return(resolved)
  }
  filled <- .fill_climate_gaps(gap, climate)
  cli::cli_inform(c(
    i = "{n_cells} gridded livestock cell{?s} ha{?s/ve} no climate cell
         of {?its/their} own, carrying {.val {n_heads}} head; each takes its nearest climate
         cell's temperature, stamped {.val nearest_cell} in
         {.field method_climate_zone}."
  ))
  dplyr::bind_rows(resolved, filled)
}

# Give each gap row the mean annual temperature of its nearest climate cell in
# the same year, by great-circle distance between cell centres, and classify
# the zone from that temperature. Equidistant nearest cells are averaged, so
# the result does not depend on row order. Only cells within
# `.climate_gap_max_ring()` grid steps are searched: a coastline or island the
# climate land mask misses sits a cell or two from a climate cell, while a gap
# with nothing that close means the climate table does not cover the herd
# (another grid, region or year), which is an input error and aborts.
.fill_climate_gaps <- function(gap, climate) {
  donors <- gap |>
    dplyr::distinct(lon, lat, year) |>
    .climate_gap_candidates(climate) |>
    dplyr::slice_min(distance_km, n = 1L, by = c(lon, lat, year)) |>
    dplyr::summarise(
      mean_annual_temp_c = mean(mean_annual_temp_c),
      method_climate_zone = paste0(
        "nearest_cell; ",
        dplyr::first(method_climate_zone)
      ),
      .by = c(lon, lat, year)
    ) |>
    dplyr::mutate(
      climate_zone = .climate_zone_from_mat(mean_annual_temp_c)
    )
  unfilled <- dplyr::anti_join(gap, donors, by = c("lon", "lat", "year"))
  if (nrow(unfilled) > 0L) {
    .abort_climate_gap(unfilled, "nearest_cell")
  }
  dplyr::left_join(gap, donors, by = c("lon", "lat", "year"))
}

# Climate cells within the search window of each gap cell, with their distance.
# Longitude wraps at the antimeridian. Distances are rounded to a millimetre so
# that geometrically equal distances tie, as `.nearest_donor_id()` does.
.climate_gap_candidates <- function(gap_cells, climate) {
  steps <- seq(-.climate_gap_max_ring(), .climate_gap_max_ring()) * 0.5
  offsets <- tidyr::expand_grid(d_lon = steps, d_lat = steps)
  gap_cells |>
    dplyr::rename(gap_lon = lon, gap_lat = lat) |>
    dplyr::cross_join(offsets) |>
    dplyr::mutate(
      lon = round((gap_lon + d_lon + 180) %% 360 - 180, 2),
      lat = round(gap_lat + d_lat, 2)
    ) |>
    dplyr::inner_join(
      dplyr::mutate(climate, lon = round(lon, 2), lat = round(lat, 2)),
      by = c("lon", "lat", "year")
    ) |>
    dplyr::mutate(
      distance_km = round(
        .haversine_km_pairs(gap_lon, gap_lat, lon, lat),
        6
      )
    ) |>
    dplyr::select(
      lon = gap_lon,
      lat = gap_lat,
      year,
      distance_km,
      mean_annual_temp_c,
      method_climate_zone
    )
}

# Grid steps (0.5 degrees each) searched around a cell with no climate row.
# This bound only decides between filling and aborting; it never sets a value.
# Three steps reach every gap on the 2020 polycell grid against CRU TS 4.09:
# the farthest, in the Nicobar Islands, is 176 km from its nearest CRU cell
# (whep#1126).
.climate_gap_max_ring <- function() {
  3L
}

# Great-circle distance (km) between paired points, element by element.
# Earth radius 6371 km, as `.haversine_km_matrix()`.
.haversine_km_pairs <- function(lon1, lat1, lon2, lat2) {
  to_rad <- pi / 180
  hav <- sin((lat2 - lat1) * to_rad / 2)^2 +
    cos(lat1 * to_rad) *
      cos(lat2 * to_rad) *
      sin((lon2 - lon1) * to_rad / 2)^2
  2 * 6371 * asin(sqrt(pmin(1, pmax(0, hav))))
}

.abort_climate_gap <- function(gap, method) {
  cells <- dplyr::distinct(gap, lon, lat, year)
  max_ring <- .climate_gap_max_ring()
  reason <- if (method == "refuse") {
    "{.code method_climate_gap = \"refuse\"} does not fill them."
  } else {
    "None has a climate cell within {max_ring} grid steps
     in the same year, so the climate table does not cover the herd."
  }
  cli::cli_abort(
    c(
      "{nrow(gap)} gridded livestock row{?s} in {nrow(cells)} cell{?s}
       {?has/have} no climate zone.",
      i = reason,
      i = "An unresolved cell would otherwise take the hardcoded
           {.val Temperate} zone and its animals would be booked against
           the wrong methane conversion factor.",
      i = "Check that {.arg cell_climate} covers the same cells and years as
           {.arg gridded_livestock}."
    ),
    class = "whep_cell_climate_missing"
  )
}

# Time and space columns the two rungs of the diet ladder group on. The
# consuming animal is always added to these, and the feed item is what the
# taxonomy join reads, so neither appears here.
.cell_diet_group_cols <- function() {
  c("year", "polity_code", "sub_territory")
}

.national_diet_group_cols <- function() {
  c("year", "polity_code")
}

# Grouping keys the per-cell emissions are summed back to after the Tier 2
# cohort expansion, keeping the resolved drivers and any polity or cell
# identifiers the input carried.
.cell_group_keys <- function(cells) {
  c(
    "year",
    "polity_code",
    "lon",
    "lat",
    "species",
    intersect(
      c(
        "species_group",
        "method_species",
        "item_cbs_code",
        "polity_area_code",
        "reporting_polity_code",
        "reporting_polity_name",
        "reporting_polity_has_geometry",
        "polycell_id",
        "cell_id"
      ),
      names(cells)
    ),
    "heads",
    "mean_annual_temp_c",
    "climate_zone",
    "diet_quality",
    "method_climate_zone",
    "method_diet"
  )
}

# The national counterpart of the gridded herd: one row per polity, year and
# species, carrying the head-weighted mean of the cells' temperatures. This is
# the grain a national emission total implies, and is what the gridded run is
# compared against.
.national_livestock_input <- function(cells) {
  cells |>
    ensure_columns(tibble::tibble(milk_yield_kg_day = double())) |>
    dplyr::summarise(
      # Weight before the herd is summed: `summarise()` evaluates in order, so
      # this line still sees the per-cell heads that the next line collapses.
      mean_annual_temp_c = stats::weighted.mean(mean_annual_temp_c, heads),
      milk_yield_kg_day = .weighted_milk_yield(milk_yield_kg_day, heads),
      heads = sum(heads),
      .by = c("year", "polity_code", "species", "item_cbs_code")
    ) |>
    dplyr::mutate(
      climate_zone = .climate_zone_from_mat(mean_annual_temp_c),
      temperature_c = mean_annual_temp_c,
      method_climate_zone = "national_head_weighted_mean"
    )
}

# Head-weighted mean yield of a country's cells; absent when no cell has one.
.weighted_milk_yield <- function(yield, heads) {
  if (is.null(yield) || all(is.na(yield))) {
    return(NA_real_)
  }
  stats::weighted.mean(yield, heads, na.rm = TRUE)
}

# The national run mirrors the cell run's diet source: a feed-based cell diet is
# compared against the same country's feed-based national diet, and an assumed
# uniform diet against itself, so the divergence isolates the grain rather than
# mixing in a change of diet source.
.national_diet_method <- function(method_diet) {
  if (method_diet == "uniform_medium") "uniform_medium" else "national_feed"
}

# Run the IPCC chain and sum back to `keys` in kilotonnes. Tier 2 expands the
# herd into GLEAM cohorts first; Tier 1 stays at species grain, as
# `build_livestock_ghg_extension()` does. NA is not suppressed: an unresolved
# cohort must reach the output as NA, never as a zero.
.emissions_at_grain <- function(data, tier, keys, options = list()) {
  n <- nrow(data)
  if (n == 0L) {
    return(.lve_empty_grain_emissions(data, tier, keys, options))
  }
  drop_meta <- intersect(
    c(
      "lon",
      "lat",
      "sub_territory",
      "species_group",
      "method_species",
      "item_cbs_code",
      "polity_area_code",
      "reporting_polity_name",
      "reporting_polity_has_geometry",
      "polycell_id",
      "cell_id",
      "mean_annual_temp_c",
      "method_climate_zone",
      "method_diet"
    ),
    names(data)
  )
  slim <- if (length(drop_meta) > 0L) {
    tibble::new_tibble(
      unclass(data)[setdiff(names(data), drop_meta)],
      nrow = n
    )
  } else {
    data
  }
  slim$.lve_src_row <- seq_len(n)

  expanded <- if (tier == 2L) calculate_cohorts_systems(slim) else slim
  res <- expanded |>
    calculate_livestock_emissions(tier = tier, options = options) |>
    livestock_emissions_to_kt(tier = tier)

  method_cols <- c("method_enteric", "method_manure_ch4", "method_manure_n2o")
  kt_cols <- .emission_kt_names()
  agg <- if (tier == 1L) {
    res
  } else {
    dt <- data.table::setDT(
      as.list(res)[c(".lve_src_row", method_cols, kt_cols)]
    )
    dt[,
      lapply(.SD, sum),
      by = c(".lve_src_row", method_cols),
      .SDcols = kt_cols
    ]
  }
  src_idx <- agg[[".lve_src_row"]]
  out_list <- c(
    lapply(keys, function(col) data[[col]][src_idx]),
    lapply(method_cols, function(col) agg[[col]]),
    lapply(kt_cols, function(col) agg[[col]])
  )
  names(out_list) <- c(keys, method_cols, kt_cols)
  out <- tibble::new_tibble(out_list, nrow = nrow(agg))

  sum_cols <- c(intersect("heads", keys), kt_cols)
  group_keys <- setdiff(keys, "heads")
  key_df <- tibble::new_tibble(unclass(data)[group_keys], nrow = n)
  if (vctrs::vec_duplicate_any(key_df)) {
    group_cols <- c(group_keys, method_cols)
    dt2 <- data.table::setDT(as.list(out)[c(group_cols, sum_cols)])
    agg2 <- dt2[, lapply(.SD, sum), by = group_cols, .SDcols = sum_cols]
    out <- .lve_dt_to_tibble(agg2)[names(out)]
  }
  out
}

.lve_empty_grain_emissions <- function(data, tier, keys, options = list()) {
  expanded <- if (tier == 2L) calculate_cohorts_systems(data) else data
  res <- expanded |>
    calculate_livestock_emissions(tier = tier, options = options) |>
    livestock_emissions_to_kt(tier = tier)
  group_cols <- c(
    keys,
    "method_enteric",
    "method_manure_ch4",
    "method_manure_n2o"
  )
  kt_cols <- .emission_kt_names()
  dt <- data.table::setDT(as.list(res)[c(group_cols, kt_cols)])
  agg <- dt[, lapply(.SD, sum), by = group_cols, .SDcols = kt_cols]
  .lve_dt_to_tibble(agg)
}

# Attach the national-grain estimate and the per-country divergence to every
# cell, then warn about whatever stayed unresolved.
.attach_national_grain <- function(gridded, national) {
  keys <- c("year", "polity_code", "species")
  kt_cols <- .emission_kt_names()
  dt <- data.table::setDT(as.list(gridded)[c(keys, kt_cols)])
  grid_sum <- dt[,
    lapply(.SD, sum, na.rm = TRUE),
    by = keys,
    .SDcols = kt_cols
  ] |>
    .lve_dt_to_tibble()

  ratios <- grid_sum |>
    dplyr::inner_join(
      dplyr::select(national, dplyr::all_of(c(keys, kt_cols))),
      by = keys,
      suffix = c("_grid", "_nat")
    ) |>
    dplyr::transmute(
      year,
      polity_code = .data$polity_code,
      species,
      enteric_ch4_kt_grid = .data$enteric_ch4_kt_grid,
      enteric_ch4_kt_nat = .data$enteric_ch4_kt_nat,
      manure_ch4_kt_grid = .data$manure_ch4_kt_grid,
      manure_ch4_kt_nat = .data$manure_ch4_kt_nat,
      manure_n2o_kt_grid = .data$manure_n2o_kt_grid,
      manure_n2o_kt_nat = .data$manure_n2o_kt_nat,
      divergence_enteric_ch4 = .divergence_ratio(
        enteric_ch4_kt_grid,
        enteric_ch4_kt_nat
      ),
      divergence_manure_ch4 = .divergence_ratio(
        manure_ch4_kt_grid,
        manure_ch4_kt_nat
      ),
      divergence_manure_n2o = .divergence_ratio(
        manure_n2o_kt_grid,
        manure_n2o_kt_nat
      )
    )

  pos <- .lve_match_keys(gridded, ratios, keys)
  div_ent <- ratios$divergence_enteric_ch4[pos]
  div_mch4 <- ratios$divergence_manure_ch4[pos]
  div_mn2o <- ratios$divergence_manure_n2o[pos]
  gridded$divergence_enteric_ch4 <- div_ent
  gridded$divergence_manure_ch4 <- div_mch4
  gridded$divergence_manure_n2o <- div_mn2o
  gridded$enteric_ch4_national_kt <- .rescale_national_kt(
    gridded$enteric_ch4_kt,
    div_ent,
    ratios$enteric_ch4_kt_grid[pos],
    ratios$enteric_ch4_kt_nat[pos]
  )
  gridded$manure_ch4_national_kt <- .rescale_national_kt(
    gridded$manure_ch4_kt,
    div_mch4,
    ratios$manure_ch4_kt_grid[pos],
    ratios$manure_ch4_kt_nat[pos]
  )
  gridded$manure_n2o_national_kt <- .rescale_national_kt(
    gridded$manure_n2o_kt,
    div_mn2o,
    ratios$manure_n2o_kt_grid[pos],
    ratios$manure_n2o_kt_nat[pos]
  )
  .warn_unresolved_cells(gridded)
}

.rescale_national_kt <- function(cell_kt, div, grid_tot, nat_tot) {
  both_zero <- !is.na(cell_kt) &
    cell_kt == 0 &
    !is.na(grid_tot) &
    grid_tot == 0 &
    !is.na(nat_tot) &
    nat_tot == 0
  dplyr::if_else(both_zero, 0, cell_kt / div)
}

# Gridded total over national total. A zero or missing national total leaves the
# ratio undefined rather than infinite.
.divergence_ratio <- function(gridded_total, national_total) {
  dplyr::if_else(
    is.na(national_total) | national_total == 0,
    NA_real_,
    gridded_total / national_total
  )
}

# Say which species were left unresolved and how many head they carry, so a
# coverage gap is visible in the log rather than only in the NAs.
.warn_unresolved_cells <- function(emissions) {
  unresolved <- emissions |>
    dplyr::filter(dplyr::if_any(
      dplyr::all_of(.emission_kt_names()),
      is.na
    )) |>
    dplyr::summarise(heads = sum(heads), .by = species)
  if (nrow(unresolved) == 0L) {
    return(emissions)
  }
  # No cli pluralisation here: a `{?}` bound to a numeric VECTOR (rather than a
  # scalar count) aborts inside cli, which would turn a warning about a
  # coverage gap into a hard failure of the whole build.
  cli::cli_warn(c(
    "!" = "Unresolved emissions in at least one cell for
      {nrow(unresolved)} species: {.val {unresolved$species}}.",
    i = "Head count affected, in the same order:
         {.val {round(unresolved$heads)}}.",
    i = "They are returned as {.val NA}, never as zero. A species with no
         Tier 2 method is NA only under
         {.code options$tier2_uncovered = \"leave_na\"}; otherwise the
         inputs these rows need (diet, weight) are missing."
  ))
  emissions
}

# --- Diet quality -----------------------------------------------------------

# Digestible-energy anchor per feed-taxonomy quality class.
#
# ASSUMED, UNVERIFIED. No published table maps whep's `feed_taxonomy` quality
# classes onto an IPCC diet class, so this mapping is an assumption of this
# package, not a measurement. It deliberately introduces NO new numbers: each
# class is anchored to one of the three DE percentages `feed_characteristics`
# already ships (High 75, Medium 65, Low 55, IPCC 2019 Vol.4 Ch.10), so the
# only judgement is which class sits at which anchor.
#
# The reasoning, class by class:
# - `lactation` (milk) and `high_quality` (oilseed cakes, grain by-products,
#   molasses, oils, fish and animal meals) are concentrates: High.
# - `low_quality` (brans, soy hulls, fodder crops, temporary grassland) and
#   `grass` (permanent grassland, fallow, acorns) are forages of ordinary
#   digestibility: Medium. Anchoring grass at Medium also means the classifier
#   only moves a grazing cell away from the package's existing uniform Medium
#   assumption when its concentrate or residue share actually does so.
# - `residues` (straw, other crop residues) are the least digestible: Low.
# - `zoot_fixed` (minerals, vitamins, amino acids, salts), `draught`,
#   `scavenging` and `non_feed` have no defensible single DE value -- a mineral
#   premix has no digestible energy at all -- so they are left unanchored and
#   excluded from the weighted mean rather than given an invented number.
.feed_quality_de_anchors <- function() {
  tibble::tribble(
    ~feed_quality,   ~de_anchor_class,
    "lactation",     "High",
    "high_quality",  "High",
    "low_quality",   "Medium",
    "grass",         "Medium",
    "residues",      "Low"
  ) |>
    dplyr::left_join(
      dplyr::select(
        tibble::as_tibble(feed_characteristics),
        de_anchor_class = diet_quality,
        de_anchor_percent = de_percent
      ),
      by = "de_anchor_class"
    )
}

# Classify a diet's mass-weighted mean DE% into the shipped IPCC diet classes by
# nearest anchor. The cut points are derived from `feed_characteristics` itself
# (the midpoints between consecutive anchors, 60 and 70 on the shipped table),
# not written down here, so they cannot drift away from the anchors they split.
.diet_quality_from_de <- function(de_percent) {
  anchors <- tibble::as_tibble(feed_characteristics) |>
    dplyr::distinct(diet_quality, de_percent) |>
    dplyr::arrange(de_percent)
  cuts <- (utils::head(anchors$de_percent, -1L) +
    utils::tail(anchors$de_percent, -1L)) /
    2
  anchors$diet_quality[findInterval(de_percent, cuts) + 1L]
}

# Mass-weighted diet class per consuming animal, from a feed-intake table.
# `group_cols` are the time and space keys; the consuming animal
# (`live_anim_code`) is always added, and is renamed to `item_cbs_code` on the
# way out because that is what the herd table calls the same animal. Feed
# classes with no DE anchor are excluded from the weighting.
.diet_from_intake <- function(feed_intake, group_cols) {
  intake <- .check_feed_intake(feed_intake, group_cols)
  anchors <- .feed_quality_de_anchors()
  tax_de <- anchors$de_anchor_percent[
    match(feed_taxonomy$feed_quality, anchors$feed_quality)
  ]
  de_anchor <- tax_de[
    match(intake$item_cbs_code, as.integer(feed_taxonomy$item_cbs_code))
  ]
  dm <- intake$intake_dry_matter
  keep <- !is.na(dm) & dm > 0 & !is.na(de_anchor)
  by_cols <- c(group_cols, "live_anim_code")
  if (!any(keep)) {
    out <- tibble::as_tibble(as.list(intake)[by_cols])[0L, , drop = FALSE]
    out$de_percent_diet <- numeric()
    out$diet_quality <- character()
    names(out)[names(out) == "live_anim_code"] <- "item_cbs_code"
    return(out)
  }
  idx <- which(keep)
  dt_list <- lapply(by_cols, function(col) intake[[col]][idx])
  names(dt_list) <- by_cols
  dt_list$.lve_wd <- de_anchor[idx] * dm[idx]
  dt_list$.lve_w <- dm[idx]
  dt <- data.table::setDT(dt_list)
  agg <- dt[, lapply(.SD, sum), by = by_cols, .SDcols = c(".lve_wd", ".lve_w")]
  de_diet <- agg[[".lve_wd"]] / agg[[".lve_w"]]
  valid <- !is.na(de_diet) & agg[[".lve_w"]] > 0
  if (!all(valid)) {
    agg <- agg[valid]
    de_diet <- de_diet[valid]
  }
  data.table::set(agg, j = ".lve_wd", value = NULL)
  data.table::set(agg, j = ".lve_w", value = NULL)
  data.table::set(agg, j = "de_percent_diet", value = de_diet)
  data.table::set(
    agg,
    j = "diet_quality",
    value = .diet_quality_from_de(de_diet)
  )
  data.table::setnames(agg, "live_anim_code", "item_cbs_code")
  .lve_dt_to_tibble(agg)
}

# Columns a feed-intake table must carry before it can classify a diet.
.check_feed_intake <- function(feed_intake, group_cols) {
  intake <- tibble::as_tibble(feed_intake)
  required <- c(
    group_cols,
    "live_anim_code",
    "item_cbs_code",
    "intake_dry_matter"
  )
  missing <- setdiff(required, names(intake))
  if (length(missing) > 0L) {
    cli::cli_abort(c(
      "{.arg feed_intake} is missing required column{?s}: {.field {missing}}.",
      i = "Pass {.code get_feed_intake(format = \"cbs\")} for national diets,
           or {.fun build_feed_intake_local} for cell-grain diets (which
           additionally need {.field sub_territory})."
    ))
  }
  dplyr::mutate(
    intake,
    item_cbs_code = as.integer(item_cbs_code),
    live_anim_code = as.integer(live_anim_code)
  )
}

# Mass-weighted DE% over the anchored feed only; NA when no anchored feed mass
# exists, which marks the key as unclassifiable rather than average.
.anchored_mean_de <- function(de_anchor_percent, intake_dry_matter) {
  keep <- !is.na(de_anchor_percent)
  if (!any(keep) || sum(intake_dry_matter[keep]) == 0) {
    return(NA_real_)
  }
  stats::weighted.mean(de_anchor_percent[keep], intake_dry_matter[keep])
}

# Resolve `diet_quality` for every row under the requested ladder, recording per
# row which rung actually supplied it. An unresolved row aborts: a missing diet
# is never quietly filled with "Medium", which would move gross energy, enteric
# CH4, volatile solids and nitrogen excretion at once.
.resolve_diet_quality <- function(
  data,
  method_diet,
  feed_intake,
  national_diet = NULL
) {
  .lve_resolve_diet_bundle(data, method_diet, feed_intake, national_diet)$data
}

# Resolve `diet_quality` and return any derived national diet so callers that
# run both cell and national grains aggregate `feed_intake` only once.
.lve_resolve_diet_bundle <- function(
  data,
  method_diet,
  feed_intake,
  national_diet = NULL
) {
  if (method_diet == "uniform_medium") {
    out <- .seed_supplied_diet(data)
    miss <- is.na(out$diet_quality)
    if (any(miss)) {
      out$method_diet[miss] <- "uniform_medium"
      out$diet_quality[miss] <- "Medium"
    }
    return(list(data = out, national_diet = NULL))
  }
  if (is.null(feed_intake) && is.null(national_diet)) {
    cli::cli_abort(c(
      "{.arg method_diet} {.val {method_diet}} needs a feed-intake table.",
      i = "Pass it as {.code data$feed_intake}, or select
           {.val uniform_medium} to assume the IPCC {.val Medium} diet
           explicitly."
    ))
  }
  had_polity <- rlang::has_name(data, "polity_code")
  out <- .seed_supplied_diet(data) |>
    .lve_ensure_polity_key()
  if (method_diet == "per_cell_feed" || is.null(national_diet)) {
    feed_intake <- .lve_ensure_polity_key(tibble::as_tibble(feed_intake))
  }
  if (method_diet == "per_cell_feed") {
    cell_cols <- .cell_diet_group_cols()
    .check_diet_keys(out, cell_cols, method_diet)
    out <- .apply_diet_layer(
      out,
      .diet_from_intake(feed_intake, cell_cols),
      c(cell_cols, "item_cbs_code"),
      "per_cell_feed"
    )
  }
  nation_cols <- .national_diet_group_cols()
  .check_diet_keys(out, nation_cols, "national_feed")
  if (is.null(national_diet)) {
    national_diet <- .diet_from_intake(
      .aggregate_intake_to_nation(feed_intake, nation_cols),
      nation_cols
    )
  }
  out <- .apply_diet_layer(
    out,
    national_diet,
    c(nation_cols, "item_cbs_code"),
    "national_feed"
  )
  out <- .check_diet_resolved(out, method_diet)
  if (!had_polity) {
    out$polity_code <- NULL
  }
  list(data = out, national_diet = national_diet)
}

# Sum a cell-grain intake table up to the national grain, so one classifier
# serves both rungs of the ladder from one input.
.aggregate_intake_to_nation <- function(feed_intake, nation_cols) {
  intake <- .check_feed_intake(feed_intake, nation_cols)
  by_cols <- c(nation_cols, "live_anim_code", "item_cbs_code")
  dt <- data.table::setDT(as.list(intake)[c(by_cols, "intake_dry_matter")])
  agg <- dt[,
    lapply(.SD, sum, na.rm = TRUE),
    by = by_cols,
    .SDcols = "intake_dry_matter"
  ]
  .lve_dt_to_tibble(agg)
}

# A diet the caller already supplied is the top rung: it is kept and labelled,
# never overwritten by a derived one.
.seed_supplied_diet <- function(data) {
  if (!rlang::has_name(data, "diet_quality")) {
    return(dplyr::mutate(
      data,
      diet_quality = NA_character_,
      method_diet = NA_character_
    ))
  }
  dplyr::mutate(
    data,
    method_diet = dplyr::if_else(
      is.na(diet_quality),
      NA_character_,
      "supplied"
    )
  )
}

# The herd table must carry the keys a rung joins on, or that rung would match
# nothing and quietly hand every row to the next one down.
.check_diet_keys <- function(data, cols, label) {
  missing <- setdiff(c(cols, "item_cbs_code"), names(data))
  if (length(missing) > 0L) {
    cli::cli_abort(
      "The {.val {label}} diet needs column{?s} {.field {missing}}."
    )
  }
  n_na <- sum(is.na(data$item_cbs_code))
  if (n_na > 0L) {
    cli::cli_abort(c(
      "{n_na} row{?s} {?has/have} no {.field item_cbs_code}, so {?its/their}
       diet cannot be keyed to a consuming animal.",
      i = "Supply {.field item_cbs_code}, or use a {.field species} label that
           appears in {.field animals_codes}."
    ))
  }
  invisible(NULL)
}

# Fill only the rows still without a diet, stamping the rung that filled them.
.apply_diet_layer <- function(data, diet, keys, label) {
  miss <- is.na(data$diet_quality)
  if (!any(miss)) {
    return(data)
  }
  miss_idx <- which(miss)
  pos <- .lve_match_keys(vctrs::vec_slice(data, miss_idx), diet, keys)
  layer_diet <- diet$diet_quality[pos]
  hit <- !is.na(layer_diet)
  if (any(hit)) {
    fill_idx <- miss_idx[hit]
    data$diet_quality[fill_idx] <- layer_diet[hit]
    data$method_diet[fill_idx] <- label
  }
  data
}

# Fast 1-to-1 lookup indices from `x` into `y` on `by` (unique `y` keys).
.lve_match_keys <- function(x, y, by) {
  xk <- tibble::new_tibble(unclass(x)[by], nrow = nrow(x))
  yk <- tibble::new_tibble(unclass(y)[by], nrow = nrow(y))
  vctrs::vec_match(xk, yk)
}

# Deduplicate territorial key validation/resolution across repeated rows.
.lve_ensure_polity_key <- function(df) {
  if (nrow(df) == 0L) {
    return(.ensure_polity_key(df))
  }
  key_cols <- intersect(
    c("polity_code", "reporting_polity_code", "area_code", "year"),
    names(df)
  )
  if (length(key_cols) == 0L) {
    return(.ensure_polity_key(df))
  }
  km <- .lve_key_index(df, key_cols)
  res_u <- .ensure_polity_key(km$keys)
  if (rlang::has_name(df, "polity_code") && !anyNA(df$polity_code)) {
    return(df)
  }
  df$polity_code <- res_u$polity_code[km$idx]
  df
}

# Fail closed on rows no rung of the ladder resolved.
.check_diet_resolved <- function(data, method_diet) {
  n_missing <- sum(is.na(data$diet_quality))
  if (n_missing == 0L) {
    return(data)
  }
  cli::cli_abort(c(
    "{n_missing} row{?s} {?has/have} no diet under {.arg method_diet}
     {.val {method_diet}}.",
    i = "Their feed mix carries no feed with a digestible-energy anchor, so a
         diet class cannot be derived from it.",
    i = "Select {.val uniform_medium} to assume the IPCC {.val Medium} diet
         explicitly, or extend the feed-intake table to cover them."
  ))
}
# nolint end
