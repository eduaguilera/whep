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
  if (example) {
    return(.ex_get_primary_prod())
  }
  build_years <- .build_years(years)
  .cached_primary_prod(build_years) |>
    .filter_years(build_years)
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
#' (FAOLEX mal228571). Mill residues (empty fruit bunches, fibre, shells) are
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
#' Center-South Brazil, citing Menandro et al. (2017), doi:10.1002/bbb.1760;
#' those are one evidence lineage. Leite et al. (2016), doi:10.3389/fpls.2016.00466,
#' Table 2, gives mean dry leaves 9 and tops 11 Mg/ha, and fresh stalk yield
#' 125 Mg/ha in 102 first-ratoon plots at three Southeast Brazil sites.
#' (9 + 11)/125 = 0.16 is a ratio of rounded experimental means, not a
#' reported mean field ratio or representative national estimate. These are
#' sensitivity comparisons, not alternate universal constants or an uncertainty
#' interval. The underlying Menandro full text was not read in this review.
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
#' The separate soil chain still uses its existing ensemble including an
#' assumed sugarcane line. This estimate does not validate that line or claim the
#' two chains now agree. On the same frozen pin, 2010 cane trash changes
#' 344.822 to 234.670 Tg DM; 2020 changes 383.588 to 261.053 Tg DM.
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
    dplyr::filter(product_residue %in% c("Residue", "Product")) |>
    .resolve_pin_polity()
  products <- dplyr::filter(pin, product_residue == "Product")
  out <- pin |>
    dplyr::filter(product_residue == "Residue") |>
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
    add_item_cbs_code(
      name_column = "item_cbs_crop",
      code_column = "item_cbs_code_crop"
    ) |>
    add_item_cbs_code(
      name_column = "item_cbs",
      code_column = "item_cbs_code_residue"
    ) |>
    .add_residue_dm_content() |>
    dplyr::summarise(
      # whep#167: a single NA `prod_ygpit_mg` sibling otherwise poisons the
      # whole group sum to NA, which `filter(value > 0)` below then silently
      # drops -- erasing real, non-NA residue rows along with the missing one.
      value = sum(prod_ygpit_mg, na.rm = TRUE),
      value_dm = .sum_residue_dm(prod_ygpit_mg, residue_kgdm_kgfm),
      .by = c(
        year,
        polity_code,
        item_cbs_code_crop,
        item_cbs_code_residue,
        method_residue
      )
    ) |>
    dplyr::filter(value > 0) |>
    dplyr::mutate(residue_kgdm_kgfm = .data$value_dm / .data$value) |>
    dplyr::select(
      year,
      polity_code,
      item_cbs_code_crop,
      item_cbs_code_residue,
      value,
      value_dm,
      residue_kgdm_kgfm,
      method_residue
    ) |>
    .attach_polity_code_metadata(role = "reporting") |>
    .pin_attach_legacy_code()
  .filter_years(out, years)
}

# Boundary-1 ingest for the frozen 2025 `crop_residues` pin: resolves legacy
# text `area` labels to `(polity_code, year)` once and drops the numeric code
# so all internal recovery, ratio, anchor, and grouping steps run natively.
.resolve_pin_polity <- function(dt) {
  dt |>
    add_area_code(name_column = "area") |>
    .residue_area_from_polity() |>
    .ensure_polity_key() |>
    dplyr::select(-"area_code")
}

# Boundary-2 legacy code attachment for `source = "pin"` callers on main.
.pin_attach_legacy_code <- function(df) {
  cw <- whep::polity_area_crosswalk
  cw <- cw[!is.na(cw$polity_code) & !is.na(cw$area_code), ]
  idx <- match(as.character(df$polity_code), as.character(cw$polity_code))
  df$area_code <- as.integer(cw$area_code[idx])
  df
}

# Resolve a residue area label the NAME join could not, through the polity the
# label names.
#
# `add_area_code()` matches the crosswalk's canonical area names exactly, and
# this pin -- the only source resolved by name -- spells 14 of its 185 labels in
# the common short form: "Tanzania" against "United Republic of Tanzania",
# "Turkey" against "Turkiye", "Netherlands" against "Netherlands (Kingdom of
# the)". Measured on the current pin, those 14 labels are 44,985 of 475,688 rows
# (9.5%) and 16,651,046,476 t of residue fresh matter (5.08%), and every one of
# them then took a missing-value path through the rest of the package:
# `.read_crop_residues()` drops a row that reaches no polity, and
# `calculate_residue_destinies()` gives a row with no `region_krausmann` a
# recovery rate of 0, so the whole residue is booked to soil with nothing
# recovered, nothing fed and nothing burned (whep#1175, whep#684).
#
# NOTHING IS INVENTED HERE. The label goes through `resolve_polity_label()` --
# WHEP's curated alias table, regenerated together with `polities` from one
# upstream revision -- and the polity it names is mapped back to the single area
# that reports it. All 14 resolve, and none of the 14 target codes is already
# carried by another label in the pin, so no country is counted twice.
#
# It is asked per (label, year) because a label's referent moves. "Tanzania" is
# TZA-1964-2025 from 1964 on but the pre-union TZA-1961-1964 before it, and no
# FAOSTAT area reports Tanganyika: those 150 rows (23,413,534 t, 0.14% of the
# gap) keep `NA` rather than being booked to the United Republic, and
# `.warn_residues_no_area()` below names what is left.
#
# Only rows the name join left `NA` are touched, so the 171 labels that already
# resolve keep exactly the code they had.
.residue_area_from_polity <- function(dt) {
  if (!all(c("area", "area_code", "year") %in% names(dt))) {
    return(dt)
  }
  unresolved <- is.na(dt$area_code)
  if (!any(unresolved)) {
    return(dt)
  }
  keys <- tibble::tibble(
    .residue_label = as.character(dt$area[unresolved]),
    .residue_year = as.integer(dt$year[unresolved])
  ) |>
    dplyr::distinct() |>
    dplyr::mutate(
      polity_code = resolve_polity_label(
        .data$.residue_label,
        year = .data$.residue_year
      )
    ) |>
    dplyr::left_join(.unique_polity_area(), by = "polity_code") |>
    dplyr::filter(!is.na(.data$area_code_from_polity)) |>
    dplyr::select(-"polity_code")
  if (nrow(keys) == 0L) {
    return(dt)
  }
  out <- dt |>
    dplyr::mutate(
      .residue_label = as.character(.data$area),
      .residue_year = as.integer(.data$year)
    ) |>
    dplyr::left_join(keys, by = c(".residue_label", ".residue_year")) |>
    dplyr::mutate(
      area_code = dplyr::coalesce(
        .data$area_code,
        .data$area_code_from_polity
      )
    )
  .inform_residue_area_route(
    dt$area[unresolved],
    out$area_code[unresolved]
  )
  dplyr::select(
    out,
    -".residue_label",
    -".residue_year",
    -"area_code_from_polity"
  )
}

# The one area that reports each polity. A polity several areas map to resolves
# to none: in the shipped crosswalk that is only the Rest-of-World bucket
# ROW-1850-2025, which 15 areas share, and picking one of them would be a guess.
.unique_polity_area <- function() {
  .current_area_lookup(include_unmapped = TRUE) |>
    tibble::as_tibble() |>
    dplyr::filter(!is.na(.data$polity_code), !is.na(.data$area_code)) |>
    dplyr::distinct(.data$polity_code, .data$area_code) |>
    dplyr::filter(dplyr::n() == 1L, .by = "polity_code") |>
    dplyr::transmute(
      polity_code = .data$polity_code,
      area_code_from_polity = as.integer(.data$area_code)
    )
}

# Changing where a row's area comes from is a change of attribution, so say it.
# No cli pluralisation markers, for the reason `.warn_residues_no_area()` gives.
.inform_residue_area_route <- function(labels, codes) {
  gained <- !is.na(codes)
  if (!any(gained)) {
    return(invisible(NULL))
  }
  n_rows <- sum(gained)
  named <- sort(unique(as.character(labels[gained])))
  n_labels <- length(named)
  cli::cli_inform(c(
    "v" = "{n_rows} crop-residue rows took their area code from the polity
       their label names, because no canonical area name matched it.",
    "i" = "{n_labels} labels resolved this way: {.val {named}}"
  ))
  invisible(NULL)
}

# Say when a residue row cannot be attributed to any area, instead of emitting
# it silently.
#
# `add_area_code()` resolves this source by NAME -- it is the only builder that
# does -- and leaves `area_code` as NA where no name matches.
# `.residue_area_from_polity()` above now recovers the 14 short-form labels that
# caused nearly all of it; what reaches here is what neither route resolves.
# Those rows travel all the way to the output with NA polity columns and reach
# `build_supply_use()` from there, so the gap stays named rather than silent.
#
# Nothing said so before whep#684. Every other unattributable-row path in this
# package names itself; this was the exception, and it is the origin of the gap,
# so tracing it from downstream took a full-range run instead of reading a
# warning.
#
# Reports rather than drops. The rows stay in the output, because whether an
# unattributable residue row should be dropped is a modelling question and this
# is a diagnostic.
.warn_residues_no_area <- function(dt) {
  key_col <- if (rlang::has_name(dt, "polity_code")) {
    "polity_code"
  } else {
    "area_code"
  }
  if (!all(c("area", key_col, "year") %in% names(dt))) {
    return(dt)
  }
  missing <- is.na(dt[[key_col]])
  if (!any(missing)) {
    return(dt)
  }
  # No cli pluralisation markers. `{?s}` keys on "the" quantity, and this message
  # interpolates a count and a vector of labels, so cli cannot decide which and
  # aborts with "length(object) == 1 is not TRUE". Plain wording cannot fail.
  n_missing <- sum(missing)
  labels <- sort(unique(as.character(dt$area[missing])))
  n_labels <- length(labels)
  first_year <- min(dt$year[missing], na.rm = TRUE)
  last_year <- max(dt$year[missing], na.rm = TRUE)
  cli::cli_warn(c(
    "!" = "{n_missing} crop-residue rows resolved to no area, so their polity
       columns stay NA and any join on {.field reporting_polity_code} drops
       them.",
    "i" = "{n_labels} unresolved labels over {first_year}-{last_year}:
       {.val {labels}}"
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
  if (!rlang::has_name(dt, "item_prod")) {
    cli::cli_abort(
      "The crop-residue table has no {.field item_prod} column, so the
       recovery rate its residue already carries cannot be undone.",
      class = "whep_residue_pin_recovery"
    )
  }
  if (rlang::has_name(dt, "polity_code")) {
    rated <- dplyr::mutate(
      dt,
      pin_recovery_rate = .residue_pin_recovery_polity(dt)
    )
    .check_pin_recovery(rated)
    return(
      rated |>
        dplyr::mutate(
          prod_ygpit_mg = dplyr::case_when(
            is.na(.data$polity_code) ~ .data$prod_ygpit_mg,
            .data$pin_recovery_rate > 0 ~ .data$prod_ygpit_mg /
              .data$pin_recovery_rate,
            .default = .data$prod_ygpit_mg
          )
        ) |>
        dplyr::select(-"pin_recovery_rate")
    )
  }
  rated <- dplyr::left_join(
    dt,
    .residue_pin_recovery_rates(dt),
    by = c("item_prod", "area_code"),
    relationship = "many-to-one"
  )
  .check_pin_recovery(rated)
  rated |>
    dplyr::mutate(
      prod_ygpit_mg = dplyr::case_when(
        is.na(.data$area_code) ~ .data$prod_ygpit_mg,
        .data$pin_recovery_rate > 0 ~ .data$prod_ygpit_mg /
          .data$pin_recovery_rate,
        .default = .data$prod_ygpit_mg
      )
    ) |>
    dplyr::select(-"pin_recovery_rate")
}

# Native `polity_code` lookup of the predecessor's legacy recovery rate via
# direct `match()` into `whep::polity_regions$region_hanpp` (zero joins).
.residue_pin_recovery_polity <- function(dt) {
  item_codes <- tibble::tibble(item_prod = as.character(dt$item_prod)) |>
    add_item_prod_code(name_column = "item_prod") |>
    dplyr::pull("item_prod_code") |>
    as.character()
  ipf <- whep::items_prod_full
  cat_k <- ipf$Cat_Krausmann[match(
    item_codes,
    as.character(ipf$item_prod_code)
  )]
  pr <- whep::polity_regions
  reg_h <- pr$region_hanpp[match(
    as.character(dt$polity_code),
    pr$polity_code
  )]
  rr <- .residue_recovery_rates("legacy")
  r_key <- paste(rr$cat_krausmann, rr$region_krausmann, sep = "\r")
  matched <- rr$recovery_rates[match(paste(cat_k, reg_h, sep = "\r"), r_key)]
  dplyr::if_else(is.na(cat_k) | is.na(reg_h), NA_real_, matched)
}

# The legacy recovery rate behind each (item_prod, area_code) pair the pin
# carries. The pin names its crops, so the production item is resolved through
# `add_item_prod_code()` and everything after it joins on codes.
#
# Keyed on `regions_full$region_HANPP` ON PURPOSE, and it must stay so. That
# membership files Southeast Asia, Russia and the Caucasus under the wrong
# Wirsenius region (whep#1430), but it is the membership the predecessor
# WROTE the pin with, so it is the only one that inverts it exactly. Correcting
# the membership belongs to the forward recovery rate and residue ratio, never
# to this undo.
.residue_pin_recovery_rates <- function(dt) {
  categories <- whep::items_prod_full |>
    dplyr::distinct(
      item_prod_code = as.character(.data$item_prod_code),
      cat_krausmann = .data$Cat_Krausmann
    )
  regions <- .area_region_attributes("region_hanpp") |>
    dplyr::rename(region_krausmann = "region_hanpp")
  dt |>
    dplyr::filter(!is.na(.data$area_code)) |>
    dplyr::distinct(.data$item_prod, .data$area_code) |>
    add_item_prod_code(name_column = "item_prod") |>
    dplyr::mutate(item_prod_code = as.character(.data$item_prod_code)) |>
    dplyr::left_join(categories, by = "item_prod_code") |>
    dplyr::left_join(regions, by = "area_code") |>
    dplyr::left_join(
      .residue_recovery_rates("legacy"),
      by = c("cat_krausmann", "region_krausmann")
    ) |>
    dplyr::select(
      "item_prod",
      "area_code",
      pin_recovery_rate = "recovery_rates"
    )
}

# No cli pluralisation markers, for the reason `.warn_residues_no_area()`
# gives.
.check_pin_recovery <- function(rated) {
  key_col <- if (rlang::has_name(rated, "polity_code")) {
    "polity_code"
  } else {
    "area_code"
  }
  has_area <- !is.na(rated[[key_col]])
  no_rate <- has_area & is.na(rated$pin_recovery_rate)
  zero_rate_mass <- has_area &
    !no_rate &
    rated$pin_recovery_rate == 0 &
    !is.na(rated$prod_ygpit_mg) &
    rated$prod_ygpit_mg > 0
  if (!any(no_rate) && !any(zero_rate_mass)) {
    return(invisible(NULL))
  }
  bad <- no_rate | zero_rate_mass
  crops <- sort(unique(as.character(rated$item_prod[bad])))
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
  coefs <- biomass_coefs |>
    tibble::as_tibble() |>
    dplyr::filter(.data$Name_biomass %in% dt$name_biomass) |>
    dplyr::distinct(
      name_biomass = .data$Name_biomass,
      residue_kgdm_kgfm = .data$Residue_kgDM_kgFM
    )
  dt |>
    dplyr::left_join(
      coefs,
      by = "name_biomass",
      relationship = "many-to-one"
    ) |>
    .warn_residue_no_dm()
}

# Name the residue mass that has no dry-matter content, instead of letting it
# vanish from `value_dm`. No cli pluralisation markers, for the reason
# `.warn_residues_no_area()` gives.
.warn_residue_no_dm <- function(dt) {
  gap <- is.na(dt$residue_kgdm_kgfm) &
    !is.na(dt$prod_ygpit_mg) &
    dt$prod_ygpit_mg > 0
  if (!any(gap)) {
    return(dt)
  }
  mass_mt <- round(sum(dt$prod_ygpit_mg[gap]) / 1e6, 3)
  names_gap <- sort(unique(as.character(dt$name_biomass[gap])))
  cli::cli_warn(c(
    "!" = "{mass_mt} Mt of crop residue has no residue dry-matter content in
       {.field biomass_coefs}, so {.field value_dm} is NA for it.",
    "i" = "Biomass names without {.field Residue_kgDM_kgFM}:
       {.val {names_gap}}"
  ))
  dt
}

# Dry matter of one residue group. A missing fresh mass is ignored, as in
# `value` (whep#167); a missing dry-matter content on real mass is not, and
# makes the group NA.
.sum_residue_dm <- function(fresh_t, kgdm_kgfm) {
  has_mass <- !is.na(fresh_t) & fresh_t > 0
  if (any(has_mass & is.na(kgdm_kgfm))) {
    return(NA_real_)
  }
  sum(fresh_t[has_mass] * kgdm_kgfm[has_mass])
}
