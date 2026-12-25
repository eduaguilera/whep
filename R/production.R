#' Primary items production
#'
#' @description
#' Get amount of crops, livestock and livestock products.
#'
#' @param years Optional integer vector of years to build. When `NULL`
#'   (default) the whole series is built. Supplying a window builds only that
#'   range rather than building 1850-2023 and discarding the rest, and caches it
#'   under a window-specific key.
#'
#'   A window is not guaranteed to reproduce the full-range result value for
#'   value, because some steps look across the years present. Measured for 2010
#'   against the full range, `area_code`-level totals agree exactly for `ha`,
#'   `t_ha`, `LU` and `heads`; the largest disagreement is 3.0e-04, in the
#'   livestock ratios (`t_head`, `t_LU`) and `slaughtered_heads`, tracked in
#'   issue #625. Use `NULL` when exact agreement with the published series
#'   matters.
#' @param example If `TRUE`, return a small example output without downloading
#'   remote data. Default is `FALSE`.
#'
#' @returns
#' A tibble with the item production data.
#' It contains the following columns:
#' - `year`: The year in which the recorded event occurred.
#' - `area_code`: Legacy numeric reporting area code.
#' - `polity_area_code`: Numeric WHEP reporting polity code used for matrix
#'    workflows. This currently matches `area_code`.
#' - `reporting_polity_code`: WHEP polity code for the reporting polygon.
#' - `reporting_polity_name`: WHEP polity name for the reporting polygon.
#' - `reporting_polity_has_geometry`: Whether the reporting polity has a
#'    polygon in the WHEP polity database.
#' - `item_prod_code`: FAOSTAT internal code for each produced item.
#' - `item_cbs_code`: FAOSTAT internal code for each commodity balance sheet
#'    item. The commodity balance sheet contains an aggregated version of
#'    production items. This field is the code for the corresponding
#'    aggregated item.
#' - `live_anim_code`: Commodity balance sheet code for the type of livestock
#'    that produces the livestock product. It can be:
#'    - `NA`: The entry is not a livestock product.
#'    - Non-`NA`: The code for the livestock type. The name can also be
#'    retrieved by using `add_item_cbs_name()`.
#' - `unit`: Measurement unit for the data. Here, keep in mind three groups of
#'    items: crops (e.g. `Apples and products`, `Beans`...), livestock (e.g.
#'    `Cattle, dairy`, `Goats`...) and livestock products (e.g. `Poultry
#'    Meat`, `Offals, Edible`...). Then the unit can be one of:
#'    - `tonnes`: Available for crops and livestock products.
#'    - `ha`: Hectares, available for crops.
#'    - `t_ha`: Tonnes per hectare, available for crops.
#'    - `heads`: Number of animals (stocks), available for livestock.
#'    - `slaughtered_heads`: Number of animals slaughtered, available
#'      for livestock.
#'    - `LU`: Standard Livestock Unit measure, available for livestock.
#'    - `t_head`: tonnes per head, available for livestock products.
#'    - `t_LU`: tonnes per Livestock Unit, available for livestock products.
#' - `value`: The amount of item produced, measured in `unit`.
#' - `source`: Where the value came from, e.g. `"FAOSTAT_prod"`,
#'    `"EuropeAgriDB"`, `"LUH2_cropland"`, `"imputed_yield"`.
#' - `fao_flag`: FAOSTAT's observation-status code for the value (`"A"`
#'    official, `"E"` estimated, `"I"` imputed, `"M"`, `"X"`), or `NA` where
#'    the number is not one FAOSTAT published under a flag. It describes the
#'    value rather than the item or area, so it is `NA` on WHEP's computed
#'    yields, on the livestock-unit conversions, and on every gap-filled or
#'    back-cast row. See [build_primary_production()] for the full rule.
#'
#' @export
#'
#' @examples
#' get_primary_production(example = TRUE)
get_primary_production <- function(years = NULL, example = FALSE) {
  .check_prod_bool(example, arg = "example")
  years <- .check_prod_years(years)
  if (example) {
    return(.ex_get_primary_prod())
  }
  build_years <- .build_years(years)
  out <- .cached_primary_prod(build_years) |>
    .prod_filter_years(years)
  if (data.table::is.data.table(out)) {
    out <- .prod_as_tibble(out)
  }
  if (!is.null(attr(out, ".cb_extracts"))) {
    attr(out, ".cb_extracts") <- NULL
  }
  out
}

#' Crop residue items
#'
#' @description
#' Get type and amount of residue produced for each crop production item.
#'
#' @param example If `TRUE`, return a small example output without downloading
#'   remote data. Default is `FALSE`.
#' @param source Where crop residues come from:
#'   - `"production"` (default): computed live from primary crop production and
#'     harvested area via [build_crop_residues()] with zero name-keyed joins
#'     (Policy 5, whep#1676).
#'   - `"pin"`: read from the legacy frozen 2025 `crop_residues` pin for
#'     sensitivity comparison.
#' @param production Optional primary production tibble passed through to
#'   [build_crop_residues()] when `source = "production"`. When `NULL`
#'   (default), [get_primary_production()] is called. Passing `production` with
#'   `source = "pin"` aborts.
#' @param years Optional integer vector of calendar years to keep. `NULL`
#'   (default) returns all available years.
#' @param cereal_residue How cereal residue is estimated. One of:
#'   - `"ipcc"` (default): the IPCC yield-dependent line, above-ground residue
#'     dry matter = slope x grain dry-matter yield + intercept, through
#'     [calculate_crop_residues()] with its modern-variety correction.
#'   - `"ensemble"`: the same estimator's mean of that line and the static
#'     [biomass_coefs] ratio, its default for crops without a line.
#'   - `"ratio"`: the static [biomass_coefs] ratio alone.
#'   - `"wirsenius"`: the predecessor's model, Wirsenius (2000) Table 3.16
#'     regional ratios, applied directly on Wirsenius's own region membership.
#'
#'   See the "Cereal residue" section. Other crops are not affected. The soil
#'   carbon and nitrogen chain prices cereals with this argument's default.
#' @param non_cereal_residue How the residue of a non-cereal crop with its
#'   own line in IPCC (2006) Table 11.2 is estimated: soybean, groundnut, dry
#'   beans, peas, chickpeas, lentils and the other pulses, potato, and,
#'   through IPCC's "Tubers" line, cassava, sweet potato, yams and the other
#'   roots. One of `"ipcc"` (default), `"ensemble"` and `"ratio"`, the same
#'   estimators as for `cereal_residue`, or `"pin"`, the pin's ratio as for
#'   every other crop. See the "Non-cereal residue" section. The soil carbon
#'   and nitrogen chain prices these crops with this argument's default.
#' @param oil_palm_residue How oil palm residue (fronds and trunks) is
#'   obtained. One of:
#'   - `"per_product"` (default): 60 Mt DM / 83.09 Mt of fresh fruit bunches
#'     = 0.722 t DM per tonne of fruit, Malaysia's 2010 fronds and trunks over
#'     its 2010 FAOSTAT production. It keeps the pin's production-times-ratio
#'     form and is the cautious rule where the per-hectare one is weakest:
#'     low-yield, semi-wild palm systems such as Nigeria's (2.6 t of fruit per
#'     hectare against Malaysia's ~17), which `"per_hectare"` would give
#'     several times the residue. West African semi-wild systems stay
#'     uncertain under either rule and would need their own source.
#'     Maintainer decision (whep#1424).
#'   - `"per_hectare"`: 60 Mt DM / 4.85 Mha = 12.37 t DM per harvested
#'     hectare, the same 2010 anchor. It treats frond and trunk production as
#'     a property of the standing palm, and the rate barely moves between the
#'     strategy's two Malaysian years (12.26 t DM/ha at 2012, from its "over 83
#'     million dry tonnes" times "about 75 percent" on FAOSTAT's 5.08 Mha),
#'     where the per-tonne ratio drifts (0.656 at 2012).
#'   - `"pin"`: the pin's own oil palm residue, with the recovery rate undone
#'     and the ratio re-keyed like every other non-cereal crop.
#'
#'   See the "Oil palm residue" section.
#' @param sugar_cane_residue How sugar cane trash (tops and leaves) is
#'   obtained. One of:
#'   - `"per_product"` (default): a provisional 0.14 t of gross trash dry
#'     matter per tonne of fresh cane (Hassuani, da Silva & Neves, 2005).
#'   - `"supplied"`: local gross trash dry matter from `sugar_cane_data`,
#'     with complete polity-year coverage required; no fallback.
#'   - `"pin"`: the pin's own sugar cane residue, with the recovery rate
#'     undone and the ratio re-keyed like every other non-cereal crop.
#'
#'   See the "Sugar cane residue" section.
#' @param other_residue How all other primary crops (without an IPCC Table 11.2
#'   line and not oil palm or sugar cane) are estimated when
#'   `source = "production"`: `"ensemble"` (default, matching the soil carbon
#'   and nitrogen chain) or `"ratio"`. Ignored when `source = "pin"`.
#' @param sugar_cane_data For `sugar_cane_residue = "supplied"`, a tibble
#'   with `reporting_polity_code`, `year`, `residue_dm_t` and `source`.
#'   Supply one nonnegative finite gross field-trash total (tonnes DM) per
#'   canonical polity and year, plus a nonempty source/method identifier.
#'   The quantity includes field tops and leaves before recovery, burning or
#'   use, excludes mill bagasse, and is not the removable or soil-returned
#'   fraction. The caller is responsible for source applicability. Missing
#'   coverage or duplicate keys abort; sources are retained in the method
#'   stamp. Extra supplied keys do not create new production rows. Data under
#'   another method abort rather than being ignored.
#'
#' @returns
#' A tibble with the crop residue data.
#' It contains the following columns:
#' - `year`: The year in which the recorded event occurred.
#' - `area_code`: The code of the country where the data is from. For code
#'    details see e.g. `add_area_name()`.
#' - `item_cbs_code_crop`: FAOSTAT internal code for each commodity balance
#'    sheet item. This is the crop that is generating the residue.
#' - `item_cbs_code_residue`: FAOSTAT internal code for each commodity balance
#'    sheet item. This is the obtained residue. In the commodity balance sheet,
#'    this can be three different items right now:
#'    - `2105`: `Straw`
#'    - `2106`: `Other crop residues`
#'    - `2107`: `Firewood`
#'
#'    These are actually not FAOSTAT defined items, but custom defined by us.
#'    When necessary, FAOSTAT codes are extended for our needs.
#' - `value`: The amount of residue produced -- all of it, before any is
#'    recovered from the field -- in tonnes of **fresh matter**, like every
#'    other commodity-balance quantity.
#' - `value_dm`: The same residue in tonnes of **dry matter**: each crop's
#'    fresh residue times its own residue dry-matter content,
#'    `Residue_kgDM_kgFM` in [biomass_coefs], summed per row. `NA` where a
#'    crop with residue mass carries no such coefficient, so the gap stays
#'    visible rather than reading as zero.
#' - `residue_kgdm_kgfm`: The effective dry-matter content of the row
#'    (`value_dm / value`), so `value_dm == value * residue_kgdm_kgfm`.
#' - `method_residue`: how the row's residue was estimated: the
#'    `cereal_residue` method for a cereal, the `non_cereal_residue` method
#'    for a non-cereal crop with its own IPCC line,
#'    `"malaysia_nbs_per_product"` or `"malaysia_nbs_per_hectare"` for oil
#'    palm unless `oil_palm_residue` is `"pin"`; sugar cane uses
#'    `"hassuani_2005_provisional"`, `"supplied_gross_dm:<source>"`, or
#'    `"pin"` for its selected method; `other_residue` (under
#'    `source = "production"`) or `"pin"` (under `source = "pin"`) is used for
#'    every other crop.
#'
#' The pin's residue quantities are fresh matter. Across its crops the ratio of
#' pinned residue to product tracks the fresh-matter residue:product ratio
#' `kg_residue_kg_product_FM` of [biomass_coefs] (about 0.8 of it for nearly
#' every crop), not the residue's dry-matter content, which runs from 0.13
#' (tomato) to 1.0 (rapeseed) (whep#1215). Use `value_dm` wherever a quantity
#' is defined per unit of dry matter, such as a residue nitrogen content.
#'
#' The pin does not hold the residue produced but the share of it recovered
#' from the field: the predecessor pipeline multiplied each residue row by the
#' legacy recovery rate of its region and crop category (`recovery_rates` in
#' `residue_recovery.csv`, see [calculate_residue_destinies()]) before writing
#' it. Every reader of `value` treats it as the whole residue and applies a
#' recovery rate of its own, so `value` is the pin divided by that same rate
#' (whep#1195). The division is exact: WHEP ships the rate the predecessor
#' used, and on the real pin the result equals the predecessor's gross residue
#' on all 427,584 rows where both exist. Where that rate is 0 (fodder crops
#' in seven of the eight regions; roots and tubers, cassava, sugar beet and
#' dry beans in West Europe and in North America and Oceania) the
#' pin holds 0 and the gross residue cannot be recovered from it. Fodder
#' crops and sugar beet carry no residue there, as before; roots and tubers,
#' cassava and dry beans are estimated from yield (see "Non-cereal residue")
#' and so carry the residue they produce, of which the recovery rate of 0
#' downstream recovers nothing.
#'
#' The ratio behind the pin's gross residue is the fresh-matter
#' residue:product ratio of [biomass_coefs], scaled by the region's
#' residue:product ratio relative to West Europe (`residue_dm_product_dm` in
#' the same table, Wirsenius (2000) Table 3.16) and by a harvest-index change
#' factor per region and year. That factor is what makes the ratio vary by
#' year. The predecessor's table carries it at eight anchor years from 1910 to
#' 2000, interpolates linearly between them and holds 2000 constant after it,
#' falling for instance from 1.10 in 1962 to 1.00 in 2000 in East Europe. Its
#' code attributes the table to Krausmann et al. (2013), *PNAS* 110:10324,
#' Table M2 (assumed, unverified), and WHEP does not ship it.
#'
#' The predecessor looked the regional ratio up by `regions_full$region_HANPP`,
#' which carries Wirsenius's eight region names but not his membership
#' (Wirsenius 2000, Table 3.1): Southeast Asia, Russia, Belarus, the Caucasus
#' and Sudan took another region's ratio (whep#1430). For every crop that
#' reads the pin, the ratio is re-keyed here on Wirsenius's own membership,
#' through the (HANPP region, UN M49 sub-region) pairs listed in
#' `residue_feed_regions.csv`. That lowers world non-cereal residue dry
#' matter by 0.2% in 2010.
#'
#' @section Cereal residue:
#' Cereals are the one part of the base with a published global series:
#' Smerald, Rahimi & Scheer (2023), *A global dataset for the production and
#' usage of cereal residues in the period 1997-2021*, Scientific Data 10:685,
#' \doi{10.1038/s41597-023-02587-0}, the mean of three methods (constant
#' regional ratios, and two yield-dependent ones). The pin's model put world
#' cereal residue 16.1% above that mean over 1997-2021 (3899 against 3357 Tg
#' dry matter), and 25% above their constant-ratio method in every year with
#' the same grain production (whep#1448). Besides the membership above, two
#' things caused it. The West Europe anchor presumes that [biomass_coefs]
#' holds the West Europe ratio, and for cereals it does not (wheat 1.34,
#' barley 1.18, sorghum 1.70 and maize 0.96 kg dry matter per kg grain dry
#' matter, against Wirsenius's 1.0, 1.0, 1.2 and 1.2). And Wirsenius's ratios
#' are early-1990s harvest indices, held constant after 2000 while yields
#' rose.
#'
#' Cereal residue is therefore estimated from the pin's own production and
#' harvested area (its `Product` rows, which equal the `primary_prod` pin)
#' with [calculate_crop_residues()], the estimator the soil carbon and
#' nitrogen chain already uses. Its modern-variety harvest-index correction
#' applies, keyed on the HANPP region its adoption table is written in. The
#' `"ipcc"` line is IPCC (2019), *2019 Refinement to the 2006 IPCC Guidelines
#' for National Greenhouse Gas Inventories*, Vol. 4, Ch. 11, Table 11.2
#' (p. 11.19), whose cereal slopes and intercepts are those of IPCC (2006)
#' Table 11.2. Measured against Smerald et al. (`validation/residue_base_dm.R`),
#' world cereal residue in dry matter over 1997-2021 and in 2010 is:
#'
#' | `cereal_residue` | 1997-2021 mean, Tg | vs Smerald | years outside band | 2010, Tg |
#' |---|--:|--:|--:|--:|
#' | `"ipcc"` | 3385 | +0.8% | 0 of 25 | 3333 |
#' | `"ensemble"` | 3059 | -8.9% | 5 of 25 | 3008 |
#' | `"ratio"` | 2732 | -18.6% | 25 of 25 | 2684 |
#' | `"wirsenius"` | 3656 | +8.9% | 9 of 25 | 3598 |
#' | the pin's model | 3899 | +16.1% | 16 of 25 | 3826 |
#'
#' The band is the spread of Smerald et al.'s three methods, widened by 5%;
#' their 2010 mean is 3334 Tg. `"ipcc"` matches the world total, but per crop
#' it books maize about 19% and sorghum about 20% below their mean and wheat
#' about 23% above it (2010 and 2020). `"wirsenius"` keeps the pin's
#' harvest-index factor and corrects the anchor by applying Table 3.16
#' directly: residue dry matter is grain dry matter times the ratio of the
#' area's Wirsenius region.
#'
#' @section Non-cereal residue:
#' The West Europe anchor is not right for non-cereals either, and the error
#' runs both ways (whep#1518). Against the line IPCC (2006) Table 11.2 gives
#' each crop (Vol. 4, Ch. 11, pp. 11.17-11.18), the pin's ratio put world
#' residue dry matter in 2010 at 1.42 times the line for soybean, 1.36 for
#' potato, 1.95 for cassava and 1.88 for sweet potato, but 0.53 for dry
#' beans, 0.41 for the other pulses and 0.34 for chickpeas. Applying Wirsenius
#' (2000) Table 3.16 directly does not cure it: soybean would fall to 0.86 of
#' the line.
#'
#' So the crops that Table 11.2 gives a line of their own are estimated from
#' the pin's production and harvested area exactly as cereals are, with
#' [calculate_crop_residues()] and its modern-variety correction:
#'
#' | crops | Table 11.2 row | slope | intercept, t DM/ha |
#' |---|---|--:|--:|
#' | soybean | Soyabean | 0.93 | 1.35 |
#' | groundnut (with shell) | Peanut (w/pod) | 1.07 | 1.54 |
#' | dry beans, broad beans | Dry bean | 0.36 | 0.68 |
#' | peas, chickpeas, lentils, other pulses | Beans & pulses | 1.13 | 0.85 |
#' | potato | Potato | 0.10 | 1.06 |
#' | cassava, sweet potato, yams, other roots | Tubers | 0.10 | 1.06 |
#'
#' The 2019 Refinement's Table 11.2 (updated, p. 11.19) repeats these
#' values. "Tubers" is IPCC's own crop class, "modelled after potatoes"; the
#' crops reach it through `ipcc_crop_mapping.csv`, as in the soil carbon and
#' nitrogen chain. The other non-cereal lines in `ipcc_residue_coefs.csv`
#' (rapeseed, sunflower, sugar beet, sugar cane, cotton) are not in Table 11.2,
#' so those crops, tree crops and vegetables keep the pin's ratio (sugar cane
#' is anchored instead, see "Sugar cane residue"), as does
#' every crop under `non_cereal_residue = "pin"`.
#'
#' World residue dry matter of the crops estimated from yield, Tg, the pin's
#' ratio against `"ipcc"` (the default):
#'
#' | | 1961 | 2010 | 2020 |
#' |---|--:|--:|--:|
#' | soybean | 51 -> 63 | 500 -> 385 | 673 -> 494 |
#' | groundnut | 33 -> 48 | 90 -> 93 | 112 -> 110 |
#' | dry beans | 7 -> 23 | 14 -> 34 | 15 -> 37 |
#' | peas | 8 -> 17 | 14 -> 17 | 20 -> 22 |
#' | other pulses | 18 -> 57 | 31 -> 79 | 40 -> 97 |
#' | potato | 26 -> 35 | 36 -> 28 | 42 -> 27 |
#' | cassava | 19 -> 16 | 65 -> 37 | 79 -> 46 |
#' | sweet potato | 24 -> 20 | 20 -> 12 | 19 -> 11 |
#' | all non-cereal residue | 533 -> 625 | 2159 -> 2070 | 2755 -> 2595 |
#' | all residue | 2672 -> 2764 | 5492 -> 5402 | 6622 -> 6462 |
#'
#' Soybean, groundnut and potato then sit at 1.05-1.11 of their IPCC line in
#' 2010 and 2020 (`validation/residue_base_dm.R`): the modern-variety
#' correction and the product dry-matter content of `bio_coefs`. No published
#' global non-cereal series exists to check them against independently
#' (whep#1399).
#'
#' The soil carbon and nitrogen chain prices these crops with this argument's
#' default as well, so the residue it returns to the soil and the residue the
#' commodity balance books come from one model (whep#1609). Soybean, the crop
#' whose residue moves most, has one independent check: the field trials
#' compiled by Ludemann et al. (2025), \doi{10.5061/dryad.djh9w0w4m}, with
#' 348 paired grain and residue dry-matter yields from 21 articles. Evaluated
#' at each trial's yield and averaged per article, without the modern-variety
#' correction, the Table 11.2 line books 8.6% less residue than measured, the
#' `"ensemble"` 8.0% more and the `"ratio"` 24.6% more; their mean absolute
#' errors are 1.20, 1.28 and 1.77 t DM/ha. Trials are not a random sample of
#' farms, and no such check exists for the other crops.
#'
#' @section Oil palm residue:
#' Oil palm residue is replaced rather than taken from the pin (whep#1424).
#' Read as gross residue, the pin's oil palm residue is far above an oil palm
#' plantation's whole above-ground net primary production, fruit included:
#' 81% of 17.3 Mg C, so about 30 t DM at the 0.47 kg C per kg DM of
#' [biomass_coefs], per hectare and year in the industrial plantation of
#' Wakhid, Hirano, Dariah & Agus (2022), *Mires and Peat* 28:02,
#' \doi{10.19189/map.2021.snpg.sta.2288}. In Malaysia it is several times the
#' country's whole solid oil palm biomass, mill residues included.
#'
#' The anchor is Malaysia's field residue: fronds (46 Mt) and trunks (14 Mt)
#' of dry matter on 4.85 Mha planted in 2010, Exhibit 1 and p. 10 of Agensi
#' Inovasi Malaysia (2013), *National Biomass Strategy 2020*, version 2.0
#' (FAOLEX `mal228571`). Mill residues (empty fruit bunches, fibre, shells) are
#' part of the fruit bunch and are not field residue, so they are left out.
#' The anchor is a gross residue, so it replaces the pin's figure after the
#' recovery rate has been undone and the ratio re-keyed; neither touches it.
#' The anchored dry matter is converted to fresh mass with the oil palm
#' `Residue_kgDM_kgFM` of [biomass_coefs], so `value_dm` is the anchor
#' exactly. That coefficient is 0.396, the dry matter of fresh oil palm fronds
#' (39.6% as fed, n = 3) in Heuzé, Tran, Sauvant & Lebas (2015), *Oil palm
#' fronds and oil palm crop residues*, Feedipedia,
#' <https://www.feedipedia.org/node/6916> (whep#1516). Fronds are 46 of the
#' 60 Mt; trunks, whose sap is 75-80% of their weight, are wetter, so the
#' fresh mass is if anything understated. It sets the fresh mass booked to
#' `Firewood`, not the dry matter.
#'
#' @section Sugar cane residue:
#' The CBS needs an unburned-equivalent gross harvest-field pool of tops and
#' leaves before recovery and use, excluding mill bagasse. Recoverable material and material returned to
#' soil are separate quantities. This estimate does not determine a sustainable
#' removal rate, the feed fraction, or actual commercial harvest losses.
#'
#' `"per_product"` uses 0.14 t DM/t fresh stalk from Hassuani, da Silva & Neves
#' (2005), *Sugarcane trash recovery alternatives for power generation*,
#' Proc. ISSCT 25:394-402, Introduction p. 394. Their Brazilian experiments
#' considered variety, age and soil; the reported field-trash average includes
#' tops and dry/green leaves, with collection efficiencies treated separately.
#' This matches the required gross field quantity better than a coefficient
#' for bagasse, collected fuel, or leaves alone. It remains a **provisional
#' transfer model**, not an empirically validated constant for every country
#' and year. No new cultivar, harvest-age or irrigation assignments are assumed.
#'
#' The legacy pin has a fixed 0.3/0.7 biomass partition at its base; with the
#' 0.48 trash DM fraction this implies about 0.206 t DM/t cane. Further pin
#' adjustments remain: its annual global ratio varies from about 0.206 to
#' 0.223 over 1961-2021. These values are not impossible in every field.
#' Thompson (1966), *The production of trash and its effects as a mulch on the
#' soil and on sugarcane nutrition*, Proc. S. Afr. Sug. Technol. Ass. 40:333-342,
#' p. 333, explicitly rejects one ratio across varieties, ages and treatments;
#' one Table I treatment implies 8.7/40 = 0.2175. His approximately 1/6 ratio
#' is conditional on NCo376, dryland conditions, spacing and crop age.
#' Donaldson et al. (2008), *Season effects on productivity of some commercial
#' South African sugarcane cultivars, II: trash production*, Proc. S. Afr.
#' Sug. Technol. Ass. 81:528-538, pp. 533-534, excludes tops and restricts its
#' linear equation to N14; its printed intercepts also disagree. Neither
#' validates a global coefficient or supplies a defensible conditional model
#' when cultivar and harvest-age inputs are absent from this pin.
#'
#' SUCRE (2020), *SUCRE Project Final Report*, p. 95, gives 0.12 for
#' Center-South Brazil, citing Menandro et al. (2017), \doi{10.1002/bbb.1760};
#' those are one evidence lineage. Leite et al. (2016),
#' \doi{10.3389/fpls.2016.00466}, Table 2, gives mean dry leaves 9 and tops
#' 11 Mg/ha, and fresh stalk yield 125 Mg/ha in 102 first-ratoon plots at
#' three Southeast Brazil sites ((9 + 11)/125 = 0.16 ratio of rounded means).
#' Franco et al. (2013), *Scientia Agricola* 70(5):305-312,
#' \doi{10.1590/s0103-90162013000500004}, reports 10.7 t DM/ha gross trash
#' (tops and dry leaves) on 133 t/ha fresh stalks across eight Brazilian
#' varieties (0.0805 ratio of means in high-yield plant cane).
#'
#' Outside Brazil and South Africa, two primary field datasets confirm both
#' the ~0.14-0.16 magnitude at commercial yields and strong yield/cultivar
#' dispersion (whep#1551). In Queensland, Australia, Mitchell & Larsen (2000),
#' *A simple method for estimating the return of nutrients in sugarcane trash*,
#' Proc. Aust. Soc. Sugar Cane Technol. 22:212-216, Fig. 1 (seven field
#' experiments; adopted by Queensland ABBA Technical Methods, March 2018),
#' fit total gross unburnt trash (tops plus attached leaves) as
#' `y = 0.18 * y_c - 2.5` t DM/ha (`R^2 = 0.88`, valid over 50-125 t/ha FW),
#' implying 0.130 t DM/t at 50 t/ha, 0.145 t DM/t at the 2020 global mean
#' yield (70.5 t/ha), 0.150 t DM/t at 82.6 t/ha (2020 Australia mean), and
#' 0.160 t DM/t at 125 t/ha. In Tucuman, Argentina, Romero et al. (2007),
#' *Sugarcane potential trash estimation: variety and cane yield effect*,
#' Proc. ISSCT 26:421-425, Table 1 (79 replicated cases across four cultivars
#' covering 95% of area), measure pre-harvest gross dry trash (tops, green
#' and dry leaves) spanning 0.121-0.234 t DM/t fresh stalk (6.9-16.0 t DM/ha
#' over 32-104 t/ha) with an overall mean near 0.16 t DM/t and declining
#' trash-to-stalk ratios at higher yields. These are cross-regional
#' sensitivity references, not alternate universal constants. The underlying
#' Menandro (2017) full text was not read in this review.
#'
#' Select `"supplied"` for a site/region-specific model aggregated to canonical
#' polity-years, with its gross-trash boundary and sources established. It
#' requires complete coverage; there is no automatic global-proxy fallback.
#' Select `"pin"` for the previous model. The default favors a traceable,
#' quantity-matched field estimate over the undocumented fixed partition,
#' not agreement between regional averages. Regional/historical transfer
#' uncertainty remains explicit in `method_residue`.
#'
#' Gross DM is converted to fresh residue with the existing sugar cane
#' `Residue_kgDM_kgFM` (0.48); recovery is not applied again to this anchor.
#' The separate soil chain still defaults to its `"ensemble"` estimator
#' (which includes an assumed sugarcane line), with opt-in CBS parity
#' available via `residue_anchor = "cbs_anchored"` in
#' [calculate_crop_residues()] and [build_soil_carbon_inputs()] (whep#1653).
#' On the same frozen pin, 2010 cane trash changes 344.822 to 234.670 Tg DM
#' (-110.151 Tg DM, -48.343 Tg C, -0.881 Tg N); 2020 changes 383.588 to
#' 261.053 Tg DM (-122.535 Tg DM, -53.778 Tg C, -0.980 Tg N).
#'
#' Resolved anchor rows match on canonical reporting polity and year. Existing
#' unresolved source labels use a flagged local pin-source-code adapter and
#' keep NA polity identity; no modern or historical territory is invented.
#' Caller-supplied estimates require canonical polity coverage and cannot use
#' this adapter. No pin or territorial database is published by this function.
#'
#' @inheritSection whep_read_file The batch pin on the build path
#'
#' @export
#'
#' @examples
#' get_primary_residues(example = TRUE)
get_primary_residues <- function(
  example = FALSE,
  source = c("production", "pin"),
  production = NULL,
  years = NULL,
  cereal_residue = c("ipcc", "ensemble", "ratio", "wirsenius"),
  oil_palm_residue = c("per_product", "per_hectare", "pin"),
  non_cereal_residue = c("ipcc", "ensemble", "ratio", "pin"),
  sugar_cane_residue = c("per_product", "pin", "supplied"),
  other_residue = c("ensemble", "ratio"),
  sugar_cane_data = NULL
) {
  .check_prod_bool(example, arg = "example")
  years <- .check_prod_years(years)
  source <- rlang::arg_match(source)
  cereal_residue <- rlang::arg_match(cereal_residue)
  sugar_cane_residue <- rlang::arg_match(sugar_cane_residue)
  .check_cane_data_method(sugar_cane_residue, sugar_cane_data)
  non_cereal_residue <- rlang::arg_match(non_cereal_residue)
  oil_palm_residue <- rlang::arg_match(oil_palm_residue)
  other_residue <- rlang::arg_match(other_residue)
  .check_residue_source_args(
    source = source,
    production = production,
    oil_palm_residue = oil_palm_residue,
    non_cereal_residue = non_cereal_residue,
    sugar_cane_residue = sugar_cane_residue
  )
  if (example) {
    return(.example_get_primary_residues())
  }
  if (identical(source, "production")) {
    return(build_crop_residues(
      production = production,
      years = years,
      cereal_residue = cereal_residue,
      oil_palm_residue = oil_palm_residue,
      non_cereal_residue = non_cereal_residue,
      sugar_cane_residue = sugar_cane_residue,
      other_residue = other_residue,
      sugar_cane_data = sugar_cane_data
    ))
  }
  .primary_residues_from_pin(
    years = years,
    cereal_residue = cereal_residue,
    oil_palm_residue = oil_palm_residue,
    non_cereal_residue = non_cereal_residue,
    sugar_cane_residue = sugar_cane_residue,
    sugar_cane_data = sugar_cane_data
  )
}

.check_residue_source_args <- function(
  source,
  production,
  oil_palm_residue,
  non_cereal_residue,
  sugar_cane_residue
) {
  if (identical(source, "pin") && !is.null(production)) {
    cli::cli_abort(
      "{.arg production} is only used with {.code source = \"production\"}.",
      class = "whep_residue_unused_production"
    )
  }
  if (identical(source, "production")) {
    pin_only <- c(
      oil_palm_residue = oil_palm_residue,
      non_cereal_residue = non_cereal_residue,
      sugar_cane_residue = sugar_cane_residue
    )
    bad <- names(pin_only)[pin_only == "pin"]
    if (length(bad) > 0L) {
      cli::cli_abort(
        c(
          "{.val pin} is not available for {.arg {bad}} when
           {.code source = \"production\"}.",
          "i" = "Pass {.code source = \"pin\"} for legacy pin sensitivity runs,
           or select a live estimator."
        ),
        class = "whep_residue_source_conflict"
      )
    }
  }
  invisible(NULL)
}

.primary_residues_from_pin <- function(
  years = NULL,
  cereal_residue = "ipcc",
  oil_palm_residue = "per_product",
  non_cereal_residue = "ipcc",
  sugar_cane_residue = "per_product",
  sugar_cane_data = NULL
) {
  # The `crop_residues` pin is predecessor-pipeline output, not a curated
  # input: its `Product` rows equal the `primary_prod` pin's tonnes to the last
  # digit, and its `Residue` rows are the RECOVERED residue of the
  # predecessor's harvest-index model, which `.residue_gross_from_recovered()`
  # turns back into the residue produced (#1195). See the pin-batch section
  # above for the measurement, and note that this is where the predecessor's
  # production series enters the commodity balance (#1054).
  # `.residue_ratio_corrected()` then corrects that model's ratio (see
  # issues 1448 and 1518), and `.residue_oil_palm_anchored()` and
  # `.residue_sugar_cane_anchored()` replace oil palm's and sugar cane's
  # outright (#1424, #1551). Cereal residue, and that of the non-cereals with
  # an IPCC line, is recomputed from the pin's `Product` rows, so both kinds
  # of row resolve their area here, once.
  pin <- "crop_residues" |>
    whep_read_file() |>
    dplyr::rename_with(tolower) |>
    dplyr::filter(.data$product_residue %in% c("Residue", "Product")) |>
    .resolve_pin_polity()
  is_prod <- pin[["product_residue"]] == "Product"
  products <- whep_carry_access(pin[is_prod, , drop = FALSE], pin)
  res_in <- whep_carry_access(pin[!is_prod, , drop = FALSE], pin) |>
    .warn_residues_no_area() |>
    .residue_gross_from_recovered() |>
    .residue_ratio_corrected(
      products = products,
      method = cereal_residue,
      non_cereal = non_cereal_residue
    ) |>
    .residue_oil_palm_anchored(
      products = products,
      method = oil_palm_residue
    ) |>
    .residue_sugar_cane_anchored(
      products = products,
      method = sugar_cane_residue,
      supplied = sugar_cane_data
    ) |>
    .pin_add_cbs_code_fast(
      name_column = "item_cbs_crop",
      code_column = "item_cbs_code_crop"
    ) |>
    .pin_add_cbs_code_fast(
      name_column = "item_cbs",
      code_column = "item_cbs_code_residue"
    ) |>
    .add_residue_dm_content()

  # Precompute dry-matter terms and group via C radix integer id so C++ hybrid
  # `sum()` replaces per-group R dry-matter sums at ~10x speed while
  # preserving bit-exact extended-precision sums (whep#167): NA `prod_ygpit_mg`
  # siblings are ignored, while any non-zero fresh mass with NA
  # `residue_kgdm_kgfm` turns `value_dm` to NA.
  grp_cols <- c(
    "year",
    "polity_code",
    "item_cbs_code_crop",
    "item_cbs_code_residue",
    "method_residue"
  )
  fresh_v <- as.double(res_in[["prod_ygpit_mg"]])
  if (any(is.infinite(fresh_v))) {
    cli::cli_abort(
      "Crop-residue mass {.field prod_ygpit_mg} must not contain non-finite
       ({.val Inf} / {.val -Inf}) values.",
      class = "whep_residue_pin_nonfinite"
    )
  }
  dm_c <- as.double(res_in[["residue_kgdm_kgfm"]])
  has_mass <- !is.na(fresh_v) & fresh_v != 0
  dm_na <- is.na(dm_c)
  if (nrow(res_in) == 0L) {
    agg <- tibble::tibble(
      year = res_in[["year"]][0L],
      polity_code = character(0L),
      item_cbs_code_crop = res_in[["item_cbs_code_crop"]][0L],
      item_cbs_code_residue = res_in[["item_cbs_code_residue"]][0L],
      value = numeric(0L),
      value_dm = numeric(0L),
      residue_kgdm_kgfm = numeric(0L),
      method_residue = character(0L)
    )
  } else {
    gid <- .bc_group_id(res_in, grp_cols)
    first_i <- which(!duplicated(gid))
    s_mg <- rlang::sym("prod_ygpit_mg")
    s_dm <- rlang::sym(".dm_term")
    s_ms <- rlang::sym(".dm_miss")
    sums <- tibble::tibble(
      .gid = gid,
      prod_ygpit_mg = fresh_v,
      .dm_term = data.table::fifelse(has_mass & !dm_na, fresh_v * dm_c, 0),
      .dm_miss = as.integer(has_mass & dm_na)
    ) |>
      dplyr::summarise(
        value = sum(!!s_mg, na.rm = TRUE),
        value_dm = sum(!!s_dm),
        .dm_bad = sum(!!s_ms),
        .by = ".gid"
      )
    vdm <- sums[["value_dm"]]
    vdm[sums[[".dm_bad"]] > 0L] <- NA_real_
    val_v <- sums[["value"]]
    keep_g <- which(val_v > 0)
    fi_k <- first_i[keep_g]
    val_k <- val_v[keep_g]
    vdm_k <- vdm[keep_g]
    agg <- tibble::tibble(
      year = res_in[["year"]][fi_k],
      polity_code = res_in[["polity_code"]][fi_k],
      item_cbs_code_crop = res_in[["item_cbs_code_crop"]][fi_k],
      item_cbs_code_residue = res_in[["item_cbs_code_residue"]][fi_k],
      value = val_k,
      value_dm = vdm_k,
      residue_kgdm_kgfm = vdm_k / val_k,
      method_residue = res_in[["method_residue"]][fi_k]
    )
  }
  out <- whep_carry_access(agg, res_in, pin, sugar_cane_data) |>
    .attach_polity_code_metadata(role = "reporting") |>
    .pin_attach_legacy_code()
  .prod_filter_years(out, years)
}

.check_prod_bool <- function(x, arg = "example") {
  if (!rlang::is_bool(x)) {
    cli::cli_abort(
      "{.arg {arg}} must be {.val TRUE} or {.val FALSE}.",
      class = "whep_production_invalid_arg"
    )
  }
  invisible(x)
}

.check_prod_years <- function(years) {
  if (is.null(years)) {
    return(NULL)
  }
  if (
    !is.numeric(years) ||
      length(years) == 0L ||
      any(!is.finite(years)) ||
      any(years != floor(years)) ||
      any(abs(years) > .Machine$integer.max)
  ) {
    cli::cli_abort(
      "{.arg years} must be {.val NULL} or a non-empty vector of finite
       whole-number years.",
      class = "whep_production_invalid_years"
    )
  }
  as.integer(years)
}

.prod_filter_years <- function(df, years) {
  if (is.null(years)) {
    return(df)
  }
  yr_col <- if ("year" %in% names(df)) {
    "year"
  } else if ("Year" %in% names(df)) {
    "Year"
  } else {
    cli::cli_abort(
      "Could not find a {.field year} column to filter.",
      class = "whep_missing_column"
    )
  }
  yr <- df[[yr_col]]
  years_u <- unique(years)
  y_min <- min(years_u)
  y_max <- max(years_u)
  span <- as.double(y_max) - as.double(y_min) + 1
  keep <- if (span == length(years_u)) {
    !is.na(yr) & yr >= y_min & yr <= y_max
  } else {
    !is.na(yr) & (yr %in% years_u)
  }
  if (all(keep)) {
    return(df)
  }
  out <- if (data.table::is.data.table(df)) {
    df[keep]
  } else {
    df[keep, , drop = FALSE]
  }
  whep_carry_access(out, df)
}

.prod_as_tibble <- function(x, ...) {
  if (data.table::is.data.table(x)) {
    tb <- tibble::new_tibble(
      .subset(x, seq_along(x)),
      nrow = nrow(x)
    )
    return(whep_carry_access(tb, x, ...))
  }
  whep_carry_access(x, ...)
}

.prod_safe_int_year <- function(x) {
  if (is.integer(x)) {
    return(x)
  }
  if (is.numeric(x)) {
    out <- rep.int(NA_integer_, length(x))
    ok <- is.finite(x) & abs(x) <= .Machine$integer.max
    if (any(ok)) {
      out[ok] <- as.integer(x[ok])
    }
    return(out)
  }
  suppressWarnings(as.integer(x))
}

# Boundary-1 ingest for the frozen 2025 `crop_residues` pin: resolves legacy
# text `area` labels to `(polity_code, year)` once -- canonical names via
# `add_area_code()` + `.ensure_polity_key()`, then remaining short-form labels
# directly via `resolve_polity_label()` -- and drops `area_code` so all
# internal recovery, ratio, anchor, and grouping steps run natively.
.resolve_pin_polity <- function(dt) {
  if (
    nrow(dt) > 0L &&
      all(c("area", "year") %in% names(dt)) &&
      !("polity_code" %in% names(dt)) &&
      !("area_code" %in% names(dt))
  ) {
    pairs <- unique(data.table::data.table(
      area = dt[["area"]],
      year = dt[["year"]]
    ))
    pairs_tb <- tibble::new_tibble(
      .subset(pairs, seq_along(pairs)),
      nrow = nrow(pairs)
    ) |>
      add_area_code(name_column = "area") |>
      .ensure_polity_key(year_col = "year")
    pairs_dt <- data.table::setDT(as.list(pairs_tb)[c(
      "area",
      "year",
      "polity_code"
    )])
    q_dt <- data.table::data.table(area = dt[["area"]], year = dt[["year"]])
    hit <- pairs_dt[q_dt, on = c("area", "year"), which = TRUE, mult = "first"]
    out <- .prod_as_tibble(dt)
    out[["polity_code"]] <- pairs_dt[["polity_code"]][hit]
    return(.residue_polity_from_label(whep_carry_access(out, dt)))
  }
  work <- .prod_as_tibble(dt)
  if ("area_code" %in% names(work)) {
    if ("area" %in% names(work) && anyNA(work[["area_code"]])) {
      miss_i <- which(is.na(work[["area_code"]]) & !is.na(work[["area"]]))
      if (length(miss_i) > 0L) {
        u_area <- unique(as.character(work[["area"]][miss_i]))
        lut <- add_area_code(
          tibble::tibble(area = u_area),
          name_column = "area"
        )
        pos <- data.table::chmatch(
          as.character(work[["area"]][miss_i]),
          as.character(lut[["area"]])
        )
        ac <- work[["area_code"]]
        ac[miss_i] <- lut[["area_code"]][pos]
        work[["area_code"]] <- ac
      }
    }
    out <- work |>
      .ensure_polity_key(year_col = "year") |>
      dplyr::select(-"area_code") |>
      .residue_polity_from_label()
    return(.prod_as_tibble(out, dt))
  }
  out <- work |>
    add_area_code(name_column = "area") |>
    .ensure_polity_key(year_col = "year") |>
    dplyr::select(-"area_code") |>
    .residue_polity_from_label()
  .prod_as_tibble(out, dt)
}

# Dictionary-encoded `add_item_cbs_code()` for large pin tables (~100 unique
# crop names across 450k rows), preserving identical canonical mapping.
.pin_add_cbs_code_fast <- function(dt, name_column, code_column) {
  if (nrow(dt) == 0L || !(name_column %in% names(dt))) {
    out <- add_item_cbs_code(
      .prod_as_tibble(dt),
      name_column = name_column,
      code_column = code_column
    )
    return(.prod_as_tibble(out, dt))
  }
  vals <- dt[[name_column]]
  u_vals <- unique(vals)
  lut_in <- tibble::tibble(.nm = u_vals)
  names(lut_in) <- name_column
  lut <- add_item_cbs_code(
    lut_in,
    name_column = name_column,
    code_column = code_column
  )
  lut_keys <- lut[[name_column]]
  if (nrow(lut) != length(u_vals) || anyDuplicated(lut_keys) > 0L) {
    out <- add_item_cbs_code(
      .prod_as_tibble(dt),
      name_column = name_column,
      code_column = code_column
    )
    return(.prod_as_tibble(out, dt))
  }
  vals_chr <- as.character(vals)
  keys_chr <- as.character(lut_keys)
  idx <- rep.int(NA_integer_, length(vals_chr))
  ok_v <- !is.na(vals_chr)
  ok_k <- !is.na(keys_chr)
  if (any(ok_v) && any(ok_k)) {
    pos <- data.table::chmatch(vals_chr[ok_v], keys_chr[ok_k])
    idx[ok_v] <- which(ok_k)[pos]
  }
  codes <- lut[[code_column]][idx]
  out <- .prod_as_tibble(dt)
  out[[code_column]] <- codes
  whep_carry_access(out, dt)
}

# Boundary-2 legacy code attachment for `source = "pin"` callers on main.
.pin_attach_legacy_code <- function(df) {
  if (!rlang::has_name(df, "polity_code")) {
    cli::cli_abort(
      "Column {.field polity_code} not found in {.arg df}.",
      class = "whep_missing_column"
    )
  }
  leg_map <- .prod_polity_legacy_map()
  vals <- unname(as.integer(leg_map[as.character(df[["polity_code"]])]))
  out <- .prod_as_tibble(df)
  out[["area_code"]] <- vals
  whep_carry_access(out, df)
}

# Resolve a residue area label the canonical name lookup could not match,
# directly onto `polity_code` per `(area, year)` via `resolve_polity_label()`.
#
# The frozen 2025 `crop_residues` pin (version `20250714T123350Z-1d7be`) spells
# 14 of its 185 FAOSTAT area labels in common short form ("Tanzania", "Turkey",
# "Netherlands", etc., whep#1175 / whep#684). Measured against
# `faostat-production` (`20260325T111448Z-4fffe`) and `primary_prod`
# (`20250714T123350Z-74e7f`), all 300 raw "Tanzania" rows in 1961-1963 (150
# product and 150 residue across 50 crops; 12 sugarcane/oil-palm anchor rows)
# match FAOSTAT area 215 ("United Republic of Tanzania") to 0.0 t, including
# Zanzibar cloves (9,500 / 9,000 / 13,000 t) and coconuts (230,856 / 222,900 /
# 250,000 t). Routing "Tanzania" through FAOSTAT's canonical label consumes the
# upstream `whep-polities` mapping (`F215-1961-1964` in 1961-1963,
# `TZA-1964-2025` from 1964 on; whep#1613) while keeping `area` untouched as
# provenance. Only rows still NA after canonical lookup are touched.
.residue_polity_from_label <- function(dt) {
  if (!all(c("area", "polity_code", "year") %in% names(dt))) {
    return(dt)
  }
  unresolved <- is.na(dt[["polity_code"]]) & !is.na(dt[["area"]])
  if (!any(unresolved)) {
    return(dt)
  }
  u_idx <- which(unresolved)
  unres_dt <- data.table::data.table(
    area = as.character(dt[["area"]][u_idx]),
    year = .prod_safe_int_year(dt[["year"]][u_idx])
  )
  keys <- unique(unres_dt)
  pol_resolved <- resolve_polity_label(
    .residue_pin_faostat_label(keys[["area"]]),
    source = "faostat",
    year = keys[["year"]]
  )
  idx <- keys[unres_dt, on = c("area", "year"), which = TRUE]
  out <- .prod_as_tibble(dt)
  pol_vec <- as.character(out[["polity_code"]])
  pol_vec[u_idx] <- pol_resolved[idx]
  out[["polity_code"]] <- pol_vec
  out <- whep_carry_access(out, dt)
  .check_pin_alias_collision(out, unresolved)
  .inform_residue_area_route(
    dt[["area"]][u_idx],
    pol_vec[u_idx]
  )
  out
}

# Translate verified FAOSTAT-pin short-form labels whose generic blanket alias
# in `whep::polity_label_aliases` points to a different historical footprint
# than FAOSTAT reports ("Tanzania" -> "United Republic of Tanzania", area 215,
# `F215-1961-1964` in 1961-1963; whep#1613).
.residue_pin_faostat_label <- function(area) {
  out <- as.character(area)
  dplyr::if_else(
    !is.na(out) & out == "Tanzania",
    "United Republic of Tanzania",
    out
  )
}

# Refuse alias resolution that would merge two distinct source labels into the
# same `(polity_code, year)` and double-count their residue totals (whep#1613).
.check_pin_alias_collision <- function(out, unresolved) {
  gained <- unresolved & !is.na(out[["polity_code"]])
  if (!any(gained)) {
    return(invisible(NULL))
  }
  g_i <- which(gained)
  yr_int <- .prod_safe_int_year(out[["year"]])
  new_keys_dt <- unique(data.table::data.table(
    polity_code = as.character(out[["polity_code"]][g_i]),
    year = yr_int[g_i]
  ))
  r_i <- which(!is.na(out[["polity_code"]]) & !is.na(out[["area"]]))
  res_dt <- unique(data.table::data.table(
    area = as.character(out[["area"]][r_i]),
    year = yr_int[r_i],
    polity_code = as.character(out[["polity_code"]][r_i])
  ))
  dup_mask <- duplicated(res_dt, by = c("polity_code", "year")) |
    duplicated(res_dt, by = c("polity_code", "year"), fromLast = TRUE)
  if (!any(dup_mask)) {
    return(invisible(NULL))
  }
  dups_dt <- res_dt[dup_mask]
  hit <- new_keys_dt[dups_dt, on = c("polity_code", "year"), which = TRUE]
  dups_dt <- dups_dt[!is.na(hit)]
  if (nrow(dups_dt) == 0L) {
    return(invisible(NULL))
  }
  dups <- tibble::new_tibble(
    .subset(dups_dt, seq_along(dups_dt)),
    nrow = nrow(dups_dt)
  ) |>
    dplyr::add_count(.data$polity_code, .data$year)
  desc <- sort(unique(paste0(dups$polity_code, " (", dups$year, ")")))
  labels <- sort(unique(dups$area))
  cli::cli_abort(
    c(
      "Crop-residue alias lookup would double-count an existing polity.",
      "i" = "Colliding polity/years: {.val {desc}}.",
      "i" = "Source labels involved: {.val {labels}}."
    ),
    class = "whep_residue_pin_duplicate_polity",
    collisions = dups
  )
}

# Changing where a row's polity comes from is a change of attribution, so say
# it. No cli pluralisation markers, for the reason `.warn_residues_no_area()`
# gives.
.inform_residue_area_route <- function(labels, codes) {
  gained <- !is.na(codes)
  if (!any(gained)) {
    return(invisible(NULL))
  }
  n_rows <- sum(gained)
  named <- sort(unique(as.character(labels[gained])))
  n_labels <- length(named)
  cli::cli_inform(c(
    "v" = "{n_rows} crop-residue rows resolved their polity from alias lookup,
       because no canonical area name matched their label.",
    "i" = "{n_labels} labels resolved this way: {.val {named}}"
  ))
  invisible(NULL)
}

# Say when a residue row cannot be attributed to any polity, instead of
# emitting it silently.
#
# Reports rather than drops. The rows stay in the output, because whether an
# unattributable residue row should be dropped is a modelling question and this
# is a diagnostic.
.warn_residues_no_area <- function(dt) {
  if (!all(c("area", "polity_code", "year") %in% names(dt))) {
    return(dt)
  }
  missing <- is.na(dt[["polity_code"]])
  if (!any(missing)) {
    return(dt)
  }
  # No cli pluralisation markers. `{?s}` keys on "the" quantity, and this message
  # interpolates a count and a vector of labels, so cli cannot decide which and
  # aborts with "length(object) == 1 is not TRUE". Plain wording cannot fail.
  n_missing <- sum(missing)
  labels <- sort(unique(as.character(dt[["area"]][missing])), na.last = TRUE)
  n_labels <- length(labels)
  yrs <- dt[["year"]][missing]
  yrs <- yrs[is.finite(yrs)]
  span_txt <- if (length(yrs) > 0L) {
    paste0("over ", min(yrs), "-", max(yrs))
  } else {
    "with no finite year"
  }
  cli::cli_warn(c(
    "!" = "{n_missing} crop-residue rows resolved to no area, so their polity
       columns stay NA and any join on {.field reporting_polity_code} drops
       them.",
    "i" = "{n_labels} unresolved labels {span_txt}: {.val {labels}}"
  ))
  dt
}

# Turn the pin's RECOVERED residue back into the residue the crop produced.
#
# The pin's `Residue` rows are not gross residue. The predecessor pipeline
# (`Global/R/crop_npp.r`, then `afsetools::residue_use()`) wrote each one as
# the product, times the `kg_residue_kg_product_FM` ratio of `biomass_coefs`,
# times a harvest-index change factor for the region and year, times the
# region's `residue_dm_product_dm` over West Europe's for the category, times
# `Use_Share` -- the legacy recovery rate of the region and category. Every
# consumer of `value` reads it as the whole residue: `calculate_residue_
# destinies()` multiplies it by a recovery rate again, and the soil-N2O path
# takes its unremoved share. So the recovery was applied twice (whep#1195).
#
# Dividing by that same rate undoes it EXACTLY, because WHEP ships the rate the
# predecessor used: `recovery_rates` in `residue_recovery.csv` equals its
# `residue_krausmann$Recovery_rates` in all 160 cells, keyed the same way --
# `items_prod_full$Cat_Krausmann` by production item and
# `regions_full$region_HANPP` by area. Measured on the real pin, the result
# equals the predecessor's gross residue on all 427,584 comparable rows at a
# relative tolerance of 1e-6. Nothing is estimated here.
#
# Where the legacy rate is 0 (31,492 pin rows, all of them 0 in the pin) the
# gross residue was never written, so it cannot be recovered from the pin: the
# row stays 0 and is dropped below, exactly as before. A row with no area has
# no region, so its recovery cannot be undone either; it keeps the pin's figure
# and stays visible with `NA` polity columns, which every consumer that joins
# on an area already drops (`.warn_residues_no_area()` names it).
#
# A row WITH an area that reaches no rate, or a positive residue where the rate
# is 0, means the pin was not written by the rule this inverts. Passing it on
# would book recovered residue as gross, so it aborts.
.residue_gross_from_recovered <- function(dt) {
  req_cols <- c("item_prod", "polity_code", "prod_ygpit_mg")
  miss_cols <- setdiff(req_cols, names(dt))
  if (length(miss_cols) > 0L) {
    cli::cli_abort(
      "The crop-residue table is missing required column(s) {.field {miss_cols}},
       so the recovery rate its residue already carries cannot be undone.",
      class = "whep_residue_pin_recovery"
    )
  }
  raw_vals <- dt[["prod_ygpit_mg"]]
  if (!is.numeric(raw_vals)) {
    cli::cli_abort(
      "Column {.field prod_ygpit_mg} must be numeric.",
      class = "whep_residue_pin_recovery"
    )
  }
  if (any(is.infinite(raw_vals))) {
    cli::cli_abort(
      "Crop-residue mass {.field prod_ygpit_mg} must not contain non-finite
       ({.val Inf} / {.val -Inf}) values.",
      class = "whep_residue_pin_nonfinite"
    )
  }
  rate <- .residue_pin_recovery_polity(dt)
  .check_pin_recovery_vecs(
    polity_code = dt[["polity_code"]],
    item_prod = dt[["item_prod"]],
    prod_ygpit_mg = raw_vals,
    pin_recovery_rate = rate
  )
  vals <- as.double(raw_vals)
  scale_i <- which(!is.na(dt[["polity_code"]]) & !is.na(rate) & rate > 0)
  if (length(scale_i) > 0L) {
    vals[scale_i] <- vals[scale_i] / rate[scale_i]
  }
  out <- .prod_as_tibble(dt)
  out[["prod_ygpit_mg"]] <- vals
  whep_carry_access(out, dt)
}

# Native `polity_code` lookup of the predecessor's legacy recovery rate via
# direct `chmatch()` into `whep::polity_regions$region_hanpp` (zero joins).
.residue_pin_recovery_polity <- function(dt) {
  n <- nrow(dt)
  if (n == 0L) {
    return(numeric(0L))
  }
  ip_chr <- as.character(dt[["item_prod"]])
  u_ip <- unique(ip_chr[!is.na(ip_chr)])
  cat_k <- rep.int(NA_character_, n)
  if (length(u_ip) > 0L) {
    u_codes <- tibble::tibble(item_prod = u_ip) |>
      add_item_prod_code(name_column = "item_prod") |>
      dplyr::pull("item_prod_code") |>
      as.character()
    ipf <- whep::items_prod_full
    ipf_codes <- as.character(ipf[["item_prod_code"]])
    ok_ipf <- !is.na(ipf_codes)
    u_cat <- rep.int(NA_character_, length(u_codes))
    ok_uc <- !is.na(u_codes)
    if (any(ok_uc) && any(ok_ipf)) {
      pos <- data.table::chmatch(u_codes[ok_uc], ipf_codes[ok_ipf])
      u_cat[ok_uc] <- as.character(ipf[["Cat_Krausmann"]][which(ok_ipf)[pos]])
    }
    ok_ip <- !is.na(ip_chr)
    cat_k[ok_ip] <- u_cat[data.table::chmatch(ip_chr[ok_ip], u_ip)]
  }

  pr <- whep::polity_regions
  pr_codes <- as.character(pr[["polity_code"]])
  ok_pr <- !is.na(pr_codes)
  pol_chr <- as.character(dt[["polity_code"]])
  reg_h <- rep.int(NA_character_, n)
  ok_pol <- !is.na(pol_chr)
  if (any(ok_pol) && any(ok_pr)) {
    pos <- data.table::chmatch(pol_chr[ok_pol], pr_codes[ok_pr])
    reg_h[ok_pol] <- as.character(pr[["region_hanpp"]][which(ok_pr)[pos]])
  }

  rr <- .residue_recovery_rates("legacy")
  rr_cat <- as.character(rr[["cat_krausmann"]])
  rr_reg <- as.character(rr[["region_krausmann"]])
  ok_rr <- !is.na(rr_cat) & !is.na(rr_reg)
  rr_cat <- rr_cat[ok_rr]
  rr_reg <- rr_reg[ok_rr]
  rr_val <- as.numeric(rr[["recovery_rates"]][ok_rr])
  if (length(rr_cat) == 0L) {
    return(rep.int(NA_real_, n))
  }
  u_rcat <- unique(rr_cat)
  u_rreg <- unique(rr_reg)
  n_rc <- length(u_rcat)
  lut <- rep(NA_real_, n_rc * length(u_rreg))
  rr_pos <- data.table::chmatch(rr_cat, u_rcat) +
    n_rc * (data.table::chmatch(rr_reg, u_rreg) - 1L)
  # Preserve `match()` first-match semantics if rr ever carries duplicates.
  keep_rr <- !duplicated(rr_pos)
  lut[rr_pos[keep_rr]] <- rr_val[keep_rr]

  ci <- rep.int(NA_integer_, n)
  ri <- rep.int(NA_integer_, n)
  ok_c <- !is.na(cat_k)
  ok_r <- !is.na(reg_h)
  if (any(ok_c)) {
    ci[ok_c] <- data.table::chmatch(cat_k[ok_c], u_rcat)
  }
  if (any(ok_r)) {
    ri[ok_r] <- data.table::chmatch(reg_h[ok_r], u_rreg)
  }
  ok <- !is.na(ci) & !is.na(ri)
  out <- rep(NA_real_, n)
  if (any(ok)) {
    out[ok] <- lut[ci[ok] + n_rc * (ri[ok] - 1L)]
  }
  out
}

# No cli pluralisation markers, for the reason `.warn_residues_no_area()`
# gives.
.check_pin_recovery_vecs <- function(
  polity_code,
  item_prod,
  prod_ygpit_mg,
  pin_recovery_rate
) {
  has_polity <- !is.na(polity_code)
  no_rate <- has_polity &
    (is.na(pin_recovery_rate) |
      !is.finite(pin_recovery_rate) |
      pin_recovery_rate < 0)
  zero_rate_mass <- has_polity &
    !no_rate &
    pin_recovery_rate == 0 &
    !is.na(prod_ygpit_mg) &
    prod_ygpit_mg != 0
  if (!any(no_rate) && !any(zero_rate_mass)) {
    return(invisible(NULL))
  }
  bad <- no_rate | zero_rate_mass
  crops <- sort(unique(as.character(item_prod[bad])), na.last = TRUE)
  n_bad <- sum(bad)
  cli::cli_abort(
    c(
      "{n_bad} crop-residue rows cannot be turned back into gross residue.",
      "i" = "Their crop or region reaches no legacy recovery rate, or the rate
        is 0 while the pin holds residue: {.val {crops}}.",
      "i" = "The pin's residue is recovered residue (whep#1195); without the
        rate it was recovered at, it cannot be read as the residue produced."
    ),
    class = "whep_residue_pin_recovery"
  )
}

# Attach each pin row's residue dry-matter content (kg DM per kg fresh
# residue), keyed on the row's own `name_biomass`, so the conversion follows
# the crop that produced the residue and not the CBS residue item it is booked
# to. "Other crop residues" (2106) mixes vegetable haulm at 0.13-0.30 with
# pulse straw at 0.9; a single coefficient for the item cannot convert it
# (whep#1215).
#
# Joined many-to-one on purpose: `biomass_coefs` repeats a few livestock names,
# and a crop name that ever matched two different contents would be a guess,
# so it aborts rather than duplicating residue mass.
.add_residue_dm_content <- function(dt, biomass_coefs = whep::biomass_coefs) {
  if (!rlang::has_name(dt, "name_biomass")) {
    cli::cli_abort(
      "The crop-residue table has no {.field name_biomass} column, so its
       residue cannot be converted to dry matter."
    )
  }
  req_bc <- c("Name_biomass", "Residue_kgDM_kgFM")
  if (!is.data.frame(biomass_coefs) || !all(req_bc %in% names(biomass_coefs))) {
    miss_bc <- if (is.data.frame(biomass_coefs)) {
      setdiff(req_bc, names(biomass_coefs))
    } else {
      req_bc
    }
    cli::cli_abort(
      "{.arg biomass_coefs} must be a data frame with column(s)
       {.field {miss_bc}}.",
      class = "whep_missing_column"
    )
  }
  nb_vec <- as.character(dt[["name_biomass"]])
  u_nb <- unique(nb_vec[!is.na(nb_vec)])
  bc_nb <- as.character(biomass_coefs[["Name_biomass"]])
  hit_bc <- if (length(u_nb) > 0L) {
    which(!is.na(bc_nb) & bc_nb %in% u_nb)
  } else {
    integer(0L)
  }
  coefs_dt <- unique(data.table::data.table(
    name_biomass = bc_nb[hit_bc],
    residue_kgdm_kgfm = as.double(biomass_coefs[["Residue_kgDM_kgFM"]][hit_bc])
  ))
  if (anyDuplicated(coefs_dt[["name_biomass"]]) > 0L) {
    dup_nb <- unique(coefs_dt[["name_biomass"]][duplicated(coefs_dt[[
      "name_biomass"
    ]])])
    cli::cli_abort(
      c(
        "Each row in {.arg dt} must match at most one row in {.arg biomass_coefs}.",
        "x" = "Duplicate {.field Residue_kgDM_kgFM} values found for
          {.field name_biomass}: {.val {dup_nb}}."
      ),
      class = c(
        "whep_error_residue_dm_duplicate",
        "dplyr_error_join_relationship_many_to_one"
      )
    )
  }
  dm_vals <- rep.int(NA_real_, length(nb_vec))
  ok_nb <- !is.na(nb_vec)
  if (any(ok_nb) && nrow(coefs_dt) > 0L) {
    idx <- data.table::chmatch(nb_vec[ok_nb], coefs_dt[["name_biomass"]])
    dm_vals[ok_nb] <- coefs_dt[["residue_kgdm_kgfm"]][idx]
  }
  out <- .prod_as_tibble(dt)
  out[["residue_kgdm_kgfm"]] <- dm_vals
  .warn_residue_no_dm(whep_carry_access(out, dt))
}

# Name the residue mass that has no dry-matter content, instead of letting it
# vanish from `value_dm`. No cli pluralisation markers, for the reason
# `.warn_residues_no_area()` gives.
.warn_residue_no_dm <- function(dt) {
  if (!all(c("residue_kgdm_kgfm", "prod_ygpit_mg") %in% names(dt))) {
    return(dt)
  }
  gap <- is.na(dt[["residue_kgdm_kgfm"]]) &
    !is.na(dt[["prod_ygpit_mg"]]) &
    dt[["prod_ygpit_mg"]] > 0
  if (!any(gap)) {
    return(dt)
  }
  mass_mt <- round(sum(dt[["prod_ygpit_mg"]][gap]) / 1e6, 3)
  names_gap <- sort(
    unique(as.character(dt[["name_biomass"]][gap])),
    na.last = TRUE
  )
  cli::cli_warn(c(
    "!" = "{mass_mt} Mt of crop residue has no residue dry-matter content in
       {.field biomass_coefs}, so {.field value_dm} is NA for it.",
    "i" = "Biomass names without {.field Residue_kgDM_kgFM}:
       {.val {names_gap}}"
  ))
  dt
}
