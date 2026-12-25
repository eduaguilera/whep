#' Livestock feed intake
#'
#' @description
#' Get amount of items used for feeding livestock.
#'
#' @param example If `TRUE`, return a small example output without downloading
#'   remote data. Default is `FALSE`.
#' @param grain Spatial grain of the feed allocation. `"national"` (default, one
#'   allocation per country) or `"local"` (the per-cell 0.5-degree engine,
#'   which is heavy and run via [build_feed_intake_local()]; calling it here
#'   redirects there).
#' @param demand_tier Demand-estimation tier. `"ipcc"` (default, the rigorous
#'   IPCC Tier-2 energy demand for the ruminant species it covers, Bouwman FCR
#'   for pigs and poultry, Krausmann per-head for draft / other species) or
#'   `"fcr"` (the Bouwman / Krausmann feed-conversion magnitude for every
#'   species). Both grains allocate with `redistribute_feed()`.
#' @param feed_mode Whether to distribute surplus feed availability.
#'   `"historical"` (default) suppresses the surplus-distribution pass: the CBS
#'   feed element is treated as realised consumption, so leftover availability is
#'   not dumped onto variable-demand livestock (which would inflate non-grass
#'   intake). `"scenario"` distributes the surplus.
#' @param years Integer vector of years to build, or `NULL` (default) for every
#'   year in the production data (1850-2023 via the LUH2 extension). Restricting
#'   the range cuts run time proportionally; allocation is independent per year,
#'   so a subset returns exactly the same rows for those years.
#' @param feed_eligibility Which feeds each livestock category may receive.
#'   `"feed_table"` (default) follows `feed_taxonomy`: an item with a grazer
#'   feed type but no granivore feed type (straw and green fodder) is fibrous
#'   roughage that pigs and poultry do not eat, so it is never allocated to
#'   them, at any allocation level. Granivore demand that the feeds they may
#'   eat cannot cover stays unmet rather than being filled with roughage.
#'   `"none"` lets any category receive any item (the behaviour before
#'   whep#1218), for sensitivity analysis.
#' @param feed_loss Share of the Commodity Balance Sheet `feed` element lost
#'   between distribution and intake. FAOSTAT books storage and transport
#'   losses in a separate element, so the `feed` element is already net of
#'   them. `"wirsenius"` (default) applies the per-class losses of Wirsenius
#'   (2000, sections 3.1.2 and 3.1.5): none on Food Balance Sheet products and
#'   processing by-products, 10% on crop residues (`Straw`, `Other crop
#'   residues`), 20% on harvested grass, legume and cereal fodder (hay-making
#'   and ensiling, harvest to intake) and 5% on fodder vegetables and roots;
#'   temporary grassland, booked as grazed grass, carries none. `"flat"`
#'   applies 10% to every item, the unsourced factor used before whep#1420.
#'   `"none"` takes the `feed` element as intake. Grass from the grassland
#'   sink and scavenging are not Commodity Balance Sheet items and carry no
#'   loss under any method.
#' @param format Output schema to return:
#'   - `"redistribute"` (default): the canonical [redistribute_feed()]
#'     per-livestock-category schema (`year`, `territory`, `sub_territory`,
#'     `livestock_category`, `item_cbs_code`, `feed_group`, `feed_quality`,
#'     `demand_dm_t`, `intake_dm_t`, `scaling_factor`, `hierarchy_level`,
#'     `requested_item`, `source_compartment`, `fixed_demand`,
#'     `method_feed_eligibility`), plus `area_code` and reporting polity
#'     columns. This passes directly into [estimate_n_excretion()] and
#'     [build_livestock_nutrient_flows()].
#'   - `"cbs"`: the reshaped per-animal Commodity Balance Sheet view
#'     (`year`, `area_code`, `live_anim_code`, `item_cbs_code`, `feed_type`,
#'     `supply`, `intake`, `intake_dry_matter`, `loss`, `loss_share`), plus
#'     reporting polity columns, used by supply-use, grazing footprint, and
#'     diet-quality consumers. Dry-matter intake is conserved identically
#'     between the two formats (`sum(intake_dm_t) == sum(intake_dry_matter)`).
#'
#' @returns
#' A tibble with realised livestock feed intake.
#'
#' With `format = "redistribute"` (default), one row per allocated
#' `year x territory x livestock_category x item` in the canonical
#' [redistribute_feed()] contract:
#' - `year`: Calendar year.
#' - `area_code`: Numeric area code corresponding to `territory`, alongside
#'   the reporting polity columns below.
#' - `territory`: Character territory identifier (`as.character(area_code)`).
#' - `sub_territory`: Sub-territory identifier (`NA` at national grain).
#' - `livestock_category`: Livestock category (e.g. `Cattle_milk`, `Pigs`).
#' - `item_cbs_code`: Allocated CBS feed item code (`NA` for unlimited
#'   grassland sink).
#' - `feed_group`: Feed group from `feed_taxonomy` (e.g. `Cereals`, `grass`).
#' - `feed_quality`: Feed quality class (e.g. `high_quality`, `grass`,
#'   `residues`, `scavenging`).
#' - `demand_dm_t`, `intake_dm_t`: Demanded and realised intake in dry-matter
#'   tonnes.
#' - `scaling_factor`, `hierarchy_level`, `requested_item`,
#'   `source_compartment`, `fixed_demand`, `method_feed_eligibility`:
#'   Allocation diagnostics from [redistribute_feed()].
#'
#' With `format = "cbs"`, the reshaped per-animal table with columns:
#' - `year`: The year in which the recorded event occurred.
#' - `area_code`: The code of the country where the data is from. For code
#'    details see e.g. `add_area_name()`.
#' - `live_anim_code`: Commodity balance sheet code for the type of livestock
#'    that is fed. For code details see e.g. `add_item_cbs_name()`.
#' - `item_cbs_code`: The code of the item that is used for feeding the animal.
#'    For code details see e.g. `add_item_cbs_name()`.
#' - `feed_type`: The type of item that is being fed (`animals`, `crops`,
#'    `residues`, `grass`, or `scavenging`).
#' - `supply`, `intake`: Fresh-matter feed supply and intake in tonnes.
#' - `intake_dry_matter`: Realised intake in dry-matter tonnes.
#' - `loss`, `loss_share`: Distribution loss and share (zero under the
#'    demand-pull allocator).
#'
#' @inheritSection whep_polity_columns Polity columns
#'
#' @export
#'
#' @examples
#' get_feed_intake(example = TRUE)
#' get_feed_intake(example = TRUE, format = "cbs")
get_feed_intake <- function(
  example = FALSE,
  grain = c("national", "local"),
  demand_tier = c("ipcc", "fcr"),
  feed_mode = c("historical", "scenario"),
  years = NULL,
  feed_eligibility = c("feed_table", "none"),
  feed_loss = c("wirsenius", "flat", "none"),
  format = c("redistribute", "cbs")
) {
  if (!rlang::is_bool(example)) {
    cli::cli_abort("{.arg example} must be {.code TRUE} or {.code FALSE}.")
  }
  grain <- rlang::arg_match(grain)
  demand_tier <- rlang::arg_match(demand_tier)
  feed_mode <- rlang::arg_match(feed_mode)
  .validate_feed_intake_years(years)
  feed_eligibility <- rlang::arg_match(feed_eligibility)
  feed_loss <- rlang::arg_match(feed_loss)
  format <- rlang::arg_match(format)
  if (example) {
    return(.example_get_feed_intake(format = format))
  }
  out <- .build_redistribute_intake(
    grain = grain,
    demand_tier = demand_tier,
    feed_mode = feed_mode,
    years = years,
    feed_eligibility = feed_eligibility,
    feed_loss = feed_loss,
    format = format
  )
  out |>
    .add_reporting_polity_columns() |>
    whep_carry_access(out)
}

.validate_feed_intake_years <- function(years) {
  if (is.null(years)) {
    return(invisible(NULL))
  }
  if (
    !is.numeric(years) ||
      length(years) == 0L ||
      any(!is.finite(years)) ||
      any(years != floor(years))
  ) {
    cli::cli_abort(
      "{.arg years} must be {.code NULL} or a non-empty vector of finite
       whole years."
    )
  }
  invisible(years)
}
