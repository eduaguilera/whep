# Gridded nitrogen INPUT assembly (Module C, Task C6, final phase).
#
# Combines every N-input source already built elsewhere in the package into
# one long-format tibble keyed by (lon, lat, polity_code, item_cbs_code, year,
# fert_type). Each fert_type's heavy upstream computation (BNF, crop NPP,
# livestock nutrient flows, atmospheric deposition, human N, the SOC/SON
# balance) is run by its own dedicated function elsewhere in the package;
# this file only assembles their outputs into the common schema, plus the
# ONE genuinely new assembly for synthetic fertiliser (country total ->
# crop-spatialized via spatialize_country_n_to_crops(), R/n_balance_
# spatialize.R).
#
# Non-item inputs are allocated only over an agricultural land-support table,
# supplied by the caller or derived natively by build_ag_land_support()
# (R/ag_land_support.R) from the cell_polity/type_cropland inputs and the
# crop allocation the gridded pipeline already carries. Deposition is multiplied by agricultural
# hectares rather than whole-cell area, so forest/natural deposition never
# enters the agricultural balance.
# Human N, SOM mineralization, and manure already assigned upstream to Cropland
# but lacking a crop are apportioned only across local cropland items. Cropland
# support carries crop CBS items; all pasture/rangeland support uses CBS 3000
# without claiming a hard intensive/extensive historical split.
#
# Where that no-crop nitrogen goes is a choice, not a fact, so it is selectable
# (`unattributed_method`) and stamped in `method_unattributed` (whep#532). The
# default reproduces the cropland-only rule above; `"agricultural_area"` also
# offers it the grassland support; `"exclude"` drops it, which is the behaviour
# that silently cost the gridded surplus 1.66 Tg of manure N, kept only so the
# tonnage stays measurable by differencing.
#
# accum_loss (perennial-crop standing-biomass N accumulation/decumulation, from
# the source implementation's nitrogen balance) is a DOCUMENTED GAP: its source
# computation was not available for this task. It is listed in the fert_type
# vocabulary below but never emitted -- do not guess a formula.

#' Assemble gridded nitrogen inputs from every WHEP N-input source.
#'
#' @description
#' Combines biological nitrogen fixation ([calculate_bnf()]), residue/root N
#' recycling ([calculate_npp_carbon_nitrogen()]), livestock manure
#' ([build_livestock_nutrient_flows()]), atmospheric deposition
#' ([build_n_deposition()]), human-population N ([build_human_n()]), soil
#' organic-matter mineralization ([build_carbon_balance()]'s
#' `son_change_kgn_ha`) and synthetic fertiliser (a country total
#' spatialized to crops and cells via [spatialize_country_n_to_crops()])
#' into one long-format tibble of nitrogen inputs to agricultural land.
#'
#' `fert_type` values: `"bnf"`, `"recycling"`, `"manure_solid"`,
#' `"manure_liquid"`, `"excreta"`, `"deposition"`, `"human"`,
#' `"som_mineralization"`, `"synthetic"` and `"accum_loss"`. The last is a
#' documented gap (perennial-crop standing-biomass N accumulation from the
#' source implementation's nitrogen balance): its source computation was not
#' available for this task, so it is never emitted, only reserved in the
#' vocabulary.
#'
#' Terms that are fundamentally per-cell or per-land-use rather than per-crop
#' are allocated over the agricultural land support, either supplied as
#' `data$ag_land_support` or derived by [build_ag_land_support()] from the
#' gridded inputs already present. Deposition joins directly onto both cropland
#' and grassland support. Under the default
#' `unattributed_method = "cropland_area"`, `"human"`, `"som_mineralization"`,
#' and manure already assigned upstream to Cropland but lacking a crop use only
#' local cropland support, so manure is not reassigned to grassland after the
#' manure engine's capacity allocation. Setting
#' `unattributed_method = "agricultural_area"` widens that support to cropland
#' and grassland (CBS 3000), and `"exclude"` drops those rows. Forest and
#' natural land are outside that support and therefore outside the agricultural
#' balance. Grassland is represented by CBS 3000; no intensive/extensive class
#' is inferred.
#'
#' @details
#' **Polity validity.** `polity_validity` is forwarded to every builder this
#' function calls that offers it ([build_ag_land_support()],
#' [build_n_deposition()], [build_human_n()], and
#' [spatialize_country_n_to_crops()]) and then applied to the assembled output,
#' so one choice governs the whole assembly instead of each builder deciding on
#' its own key space (whep#727). Under `"drop"` the support table loses those
#' rows too, so a non-item input (`"human"`, `"som_mineralization"`, or
#' unattributed manure) whose own rows were supplied directly and therefore not
#' dropped can find no allocation support left to allocate over; that aborts in
#' the mass check rather than silently losing nitrogen.
#'
#' **Interaction of `unattributed_method`, `method_unsupported`, and
#' `human_n_method_residual`.** Non-item rows (`item_cbs_code = NA`, emitted by
#' `"human"`, `"som_mineralization"`, and unattributed manure; deposition joins
#' directly onto both cropland and grassland support before this step) are
#' placed against a single allocation support constructed from
#' `ag_land_support` according to `unattributed_method`. Because
#' `method_unsupported` reuses that same support (whep#1191),
#' `unattributed_method` controls both which rows count as stranded and where
#' `"reallocate"` or `"reallocate_drop"` rescues them:
#'
#' * `unattributed_method = "cropland_area"` (default): support is cropland
#'   only. A cell with grassland but no cropland is stranded. `"abort"` stops
#'   with class `whep_n_unallocated_non_item`, `"reallocate"` pools stranded
#'   rows per polity-year and spreads them over polity cropland (aborting if
#'   the polity has no cropland anywhere), `"reallocate_drop"` rescues what it
#'   can onto polity cropland and drops irreducible polities with a warning,
#'   and `"drop"` drops all stranded rows with a warning.
#' * `unattributed_method = "agricultural_area"`: support is cropland and
#'   grassland (CBS 3000). A cell with grassland is no longer stranded: its
#'   nitrogen lands locally on CBS 3000 and `method_unsupported` never sees it.
#'   Only cells with neither cropland nor grassland are stranded.
#'   `"reallocate"` and `"reallocate_drop"` spread those remaining stranded
#'   rows over the polity-year's cropland and grassland, so a cropland-free
#'   polity that has grassland is rescued onto CBS 3000 instead of aborting or
#'   being dropped. Only polities with neither cropland nor grassland stay
#'   irreducible.
#' * `unattributed_method = "exclude"`: all `item_cbs_code = NA` rows leave the
#'   assembly with a warning (class `whep_n_unattributed_excluded`) before
#'   stranded-row handling runs. Every `method_unsupported` mode succeeds
#'   without aborting and only stamps `method_unsupported`.
#'
#' [build_human_n()] runs before this allocation step. Under its default
#' `data$human_n_method_residual = "nearest"` (or `"polity"`), human N on a
#' cropland-free cell is moved to same-polity cropland inside
#' [build_human_n()] before `unattributed_method` sees it. Setting
#' `unattributed_method = "agricultural_area"` alone therefore does not keep
#' human N on a grassland-only cell when the polity has cropland room
#' elsewhere; pass `data$human_n_method_residual = "keep"` to leave undelivered
#' human N on its source cell so `unattributed_method` and `method_unsupported`
#' govern it directly. Even under `"nearest"`, human N in polities with no
#' cropland anywhere (or no remaining cropland room) stays on its source cell
#' and reaches `method_unsupported`.
#'
#' @param years Optional integer vector of calendar years to keep. `NULL`
#'   keeps every year the assembled inputs cover.
#' @param synthetic_method Synthetic-N crop allocation method, `"coello"` or
#'   `"area_share"`. When `NULL` (default), uses
#'   `data$synthetic_method %||% "coello"` for backwards compatibility.
#' @param unattributed_method Where nitrogen that reached agricultural land but
#'   no single crop goes: manure the engine placed on Cropland or landed by
#'   transport without a crop, plus human N and SOM mineralization, all of
#'   which carry `item_cbs_code = NA` (atmospheric deposition joins directly
#'   onto full agricultural support before this step). `"cropland_area"`
#'   (default) spreads it over the cell-year's cropland support in proportion
#'   to each crop's hectares; `"agricultural_area"` spreads it over cropland
#'   *and* grassland support (CBS 3000), which is the land the manure engine's
#'   own transport sizing already counts as available room; `"exclude"` drops
#'   it, the pre-whep#532 behaviour, retained as a measurable sensitivity and
#'   not as a fallback (it warns with the excluded tonnage by stream). The
#'   allocating methods conserve mass or abort; `"exclude"` does not conserve
#'   it. When `NULL` (default), uses
#'   `data$unattributed_method %||% "cropland_area"`.
#'
#'   This choice also governs `method_unsupported` (whep#1191): both run on
#'   one allocation support. Under `"agricultural_area"`, a cell holding only
#'   grassland is no longer stranded (its nitrogen lands on its own grassland
#'   and `method_unsupported` never sees it), and a `"reallocate"` or
#'   `"reallocate_drop"` rescue spreads over the polity-year's cropland *and*
#'   grassland rather than its cropland alone. Under `"exclude"`, nothing
#'   reaches the stranded step, so `method_unsupported` is inert apart from its
#'   stamp. See Details for the full interaction with `method_unsupported` and
#'   `data$human_n_method_residual`.
#' @param manure_method Where the three manure terms come from.
#'   `"livestock_intake"` (default) is WHEP's manure engine,
#'   [build_livestock_nutrient_flows()] over the realised feed intake.
#'   `"faostat"` reads them instead from the FAOSTAT livestock-emissions
#'   domain (`data$manure`, the `faostat-emissions-livestock` pin, source
#'   `"FAO TIER 1"`, kg N): `"manure_solid"` and `"manure_liquid"` from
#'   "Manure applied to soils (N content)" for "All Animals", split with the
#'   engine's own solid share per country-year and spread to crops by
#'   harvested-area share and to cells by [spatialize_country_n_to_crops()];
#'   `"excreta"` from the per-species "Manure left on pasture (N content)",
#'   mapped to species groups by `inst/extdata/livestock_mapping.csv` and
#'   spread to cells by [build_gridded_livestock()] with that mapping's
#'   spatial proxies. These are national statistics spread onto cells, a
#'   cross-check on the engine rather than the default. A country-year the
#'   engine gives no solid:liquid split for is booked wholly as solid,
#'   with a warning. Recorded in `method_manure`. When `NULL` (default),
#'   uses `data$manure_method %||% "livestock_intake"`.
#' @param disposal_method How post-transport residual manure above the
#'   cropland ceiling is placed when `manure_method = "livestock_intake"`
#'   (whep#1704, whep#391). `"polity_room"` (default) matches
#'   [build_soil_carbon_inputs()] (#1703) cell-for-cell: residual fills
#'   remaining cropland room under the ceiling elsewhere in the same polity
#'   before any polity-wide surplus spreads proportionally by cropland area,
#'   conserving 100% of polity N mass while eliminating trace-cropland
#'   density blow-ups. `"over_apply_local"` retains the legacy local
#'   over-application on the source cell for sensitivity comparison.
#'   `"split_fates"` keeps post-transport residual on its local source cell
#'   and partitions it explicitly across `"cropland"`, `"grassland"`,
#'   `"forest_natural"`, and `"disposal"` via `residual_fate_shares`:
#'   `"Cropland"` and `"Grassland"` (CBS 3000) enter agricultural N inputs,
#'   while `"Forest_Natural"` and `"Disposal"` are strictly excluded from
#'   crop/agricultural N inputs and retained in the complete manure fate
#'   ledger ([summarize_manure_fates()]). When `NULL` (default), uses
#'   `data$disposal_method %||% data$methods$allocation$disposal_method %||%
#'   "polity_room"`. Recorded in `method_manure_disposal`.
#' @param residual_fate_shares Named numeric vector of post-transport residual
#'   manure fate shares over `c("cropland", "grassland", "forest_natural",
#'   "disposal")` summing to 1 within `1e-9`. Required when
#'   `disposal_method = "split_fates"` (no default forest share is assumed
#'   without evidence) and rejected for other disposal methods. May also be
#'   supplied as `data$residual_fate_shares` or
#'   `data$methods$allocation$residual_fate_shares`.
#' @param resolution `"grid"` (default, per cell/crop/year/fert_type) or
#'   `"polity"` (summed to `polity_code`/`item_cbs_code`/`year`/`fert_type`).
#' @inheritParams build_water_balance
#' @param data Named list of pre-loaded, caller-supplied upstream inputs.
#'   Each of the following is required for its corresponding `fert_type` to
#'   be emitted (a missing one skips that source rather than erroring, since
#'   callers may only want a subset). Supplying one and getting **no**
#'   nitrogen back is a different matter and is refused with a
#'   `whep_absent_input` error, because a stream that arrived empty is
#'   subtracted from the balance without changing anything the mass check can
#'   see -- that check compares the assembled rows against themselves
#'   (#1034). The one exception is `carbon_balance`, which warns instead: its
#'   stream keeps only `son_change_kgn_ha > 0`, so contributing nothing is an
#'   observation there as well as a symptom.
#'   * `bnf_input`: [calculate_bnf()]'s required input tibble (`lon`, `lat`,
#'     `polity_code`, `year`, `item_prod_code`, `crop_npp_n_t`, `product_n_t`,
#'     `weed_npp_n_t`, `land_use`, `legumes_seeded`,
#'     `seeded_cover_crop_share`, `area_ha`). The `"bnf"` term's
#'     `n_input_t` is the `bnf_t` column of [calculate_bnf()]'s output.
#'   * `npp_n_input`: [calculate_npp_carbon_nitrogen()]'s required input
#'     tibble (`lon`, `lat`, `polity_code`, `year`, `item_prod_code`,
#'     `item_cbs_code`, `product_dm_t`, `residue_dm_t`, `root_dm_t`,
#'     optionally `residue_soil_dm_t`). The `"recycling"` term's
#'     `n_input_t` is `root_n_t` plus `residue_soil_n_t`, the residue N left
#'     on the field, from [calculate_npp_carbon_nitrogen()]'s output. When
#'     the input does not carry `residue_soil_dm_t`,
#'     [calculate_residue_destinies()] is applied to it first, with
#'     `residue_destiny_method`, `residue_destiny_recovery` and
#'     `residue_bedding_fraction` (see [build_nitrogen_balance()]; the same
#'     arguments split the residue removal outputs there) and the polity's
#'     `region_krausmann` and `region_un_sub` taken from `polity_code` when the
#'     input does not carry them. An input that already carries
#'     `residue_soil_dm_t` is recycled on the caller's destinies, while
#'     [build_nitrogen_balance()] books its residue removals from
#'     `residue_destiny_input` with the arguments above: the soil-returned
#'     and the removed residue add up to the gross residue only when both
#'     come from the package's own destiny split.
#'   * `recycling_residue_basis`: `"residue_soil_returned"` (default) or
#'     `"total_residue"`, which recycles the gross residue N (`residue_n_t`),
#'     removed residue included. Recorded in `method_recycling_n`.
#'   * `livestock_intake`: [build_livestock_nutrient_flows()]'s `intake`
#'     argument (the [redistribute_feed()] realised-intake contract), plus
#'     `gridded` (its land-surface layer) and `resolution`/`methods`
#'     (forwarded as-is). The manure terms sum `applied_n` from the
#'     `$applied` table of [build_livestock_nutrient_flows()]'s output,
#'     keyed by its `territory`, `sub_territory`, `crop`, `land_use`,
#'     `manure_type` and `year`; `manure_type` selects the `"excreta"`,
#'     `"manure_solid"` or `"manure_liquid"` term. Under
#'     `manure_method = "faostat"` it supplies only the solid:liquid split.
#'   * `manure`, `livestock_spatial`: the `manure_method = "faostat"`
#'     inputs, read only under that method. `manure` is the
#'     `faostat-emissions-livestock` pin, scoped by the caller to the years
#'     wanted, as `fertilizer` is. `livestock_spatial` is a list of the
#'     surfaces [build_gridded_livestock()] spreads pasture manure over:
#'     `gridded_pasture`, `gridded_cropland` and `manure_pattern` (the
#'     `spatialize-*` pins its production callers read), plus an optional
#'     `species_proxy` overriding the mapping's proxies; needed only when
#'     `cell_polity` is supplied.
#'   * `nhx`, `noy`, `cell_polity`: [build_n_deposition()]'s inputs. From
#'     its output the `"deposition"` term reads `deposition_kgn_ha` (the
#'     whole-cell rate), `deposition_n_t` and `area_category` (only to form
#'     the in-scope share of each polycell's mass, see `deposition_scope`)
#'     and `method_deposition`; `n_input_t` is `deposition_kgn_ha` times that
#'     share times the support's `area_ha`, divided by 1000.
#'   * `deposition_scope`: which of a polycell's territory the `"deposition"`
#'     term is credited with. `"territory"` (default) is land plus inland
#'     water plus ice: nitrogen deposited on a lake or a glacier still drives
#'     indirect N2O and still reaches the eutrophication pathway, so the
#'     impact terms have to account for it. `"land"` is the terrestrial
#'     surface alone, for purposes that want it, and it needs a `cell_polity`
#'     carrying `land_area_ha`, `inland_water_ha` and `ice_area_ha`; asking
#'     for it without them aborts rather than silently returning the whole
#'     territory. Recorded in `method_deposition_scope`.
#'   * `ag_land_support`: agricultural physical land support keyed by `lon`,
#'     `lat`, `polity_code`, `year`, `item_cbs_code`, with `land_use`
#'     (`"cropland"` or `"grassland"`) and positive `area_ha`. Optional: when
#'     absent it is derived natively by [build_ag_land_support()] from
#'     `cell_polity`, `type_cropland`, the crop allocation and
#'     `harvested_area` (plus `states` or `grassland_ha` for the grassland
#'     side). Supply it to override that
#'     derivation with a better land surface. Cropland rows identify crop CBS
#'     items; all pasture/rangeland rows use CBS 3000.
#'   * `grassland_source`, `gridded_pasture`, `grassland_ha`, `states`:
#'     forwarded to [build_ag_land_support()] when the support is derived.
#'     `grassland_source` selects its `grassland` argument
#'     (`"gridded_pasture"` default, `"luh2"`, or `"none"` for cropland-only
#'     support).
#'   * `total_population`, `urban_population`, `cropland_ha`, `cell_polity`:
#'     [build_human_n()]'s inputs. Which population is read is set by
#'     `human_n_population_basis`. The `"human"` term's `n_input_t` is the
#'     `human_n_t` column of [build_human_n()]'s output. The term was called
#'     `"urban"` before it was renamed.
#'   * `human_n_population_basis`: [build_human_n()]'s `population_basis`,
#'     `"total"` (default: `total_population`, from
#'     [build_total_population_grid()], with the per-inhabitant rate) or
#'     `"urban"` (`urban_population` with the per-urban-inhabitant rate).
#'     Supplying only the other basis's population aborts. Recorded in
#'     `method_human_population` and `method_human_kgn_cap`.
#'   * `human_n_method_residual`: [build_human_n()]'s `method_residual`
#'     (`"nearest"` default, `"polity"`, `"keep"`, or `"drop"`), for human N
#'     the transport step leaves on a source cell with no cropland. Runs inside
#'     [build_human_n()] before `unattributed_method`, so `"nearest"` and
#'     `"polity"` move human N to same-polity cropland before
#'     `unattributed_method = "agricultural_area"` can place it on local
#'     grassland; only what this rule leaves stranded reaches
#'     `method_unsupported` (see Details).
#'   * `human_n_method_local_residual`: [build_human_n()]'s
#'     `method_local_residual` (`"room_cap"` default or `"uncapped"`), for the
#'     residual a source cell WITH cropland gets back: capped at the cell's own
#'     room, the excess placed by `human_n_method_residual`, or kept whole.
#'   * `carbon_balance`: [build_carbon_balance()]'s `"grid"`-resolution
#'     output (`lon`, `lat`, `polity_code`, `land_use`, `year`, `area_ha`,
#'     `son_change_kgn_ha`); this driver requires it supplied directly, it
#'     is never computed here. The `"som_mineralization"` term keeps the
#'     cropland rows with `son_change_kgn_ha > 0` and takes
#'     `son_change_kgn_ha` times `area_ha`, divided by 1000, as `n_input_t`.
#'   * `crop_allocation`: the crop allocation every gridded crop term is
#'     placed by, the one [build_soil_carbon_inputs()] places the same crops
#'     by (a list of `weights` and `fallback`; see
#'     [spatialize_country_n_to_crops()]). Built once from the pinned
#'     spatialization inputs on `cell_polity` when absent and `years` is
#'     given; `gridded_crops`, `engine_inputs` and `fodder_patterns` replace
#'     its pinned inputs.
#'   * `primary_prod`, `fertilizer`, `cell_polity`: the synthetic-fertiliser
#'     assembly (country total from `fertilizer`, the
#'     `faostat-fertilizer-nutrients` pin, split to crops by the chosen
#'     crop-share method, then to cells by the crop allocation). From `fertilizer` it reads the
#'     raw FAOSTAT columns `Element` (`"Agricultural Use"`), `Item`
#'     (`"Nutrient nitrogen N (total)"`), `Year`, `Area Code` and `Value`;
#'     `Value` becomes the country total `synthetic_n_t`, passed on as the
#'     `n_t` column of [spatialize_country_n_to_crops()]'s `country_totals`,
#'     whose output `n_t` is the `"synthetic"` term's `n_input_t`.
#'   * `synthetic_method`: how the synthetic-N country total is split across
#'     crops, `"coello"` (default; Coello 2025 rate-weighted, FAOSTAT-
#'     conserving) or `"area_share"` (harvested-area shares only).
#'   * `component_policy`: `"error"` (default) or explicitly `"legacy_pool"`,
#'     passed with `primary_prod` to [spatialize_country_n_to_crops()] for
#'     synthetic and FAOSTAT-manure component-coverage checks. The latter
#'     warns and retains the former mixture when a CBS group has an absent
#'     production component; it does not establish that mixture as correct.
#'   * `coello_rates`: crop-specific synthetic-N rate table shaped like
#'     [coello_synthetic_n] (`year`, `polity_code` or legacy `area_code`,
#'     `item_cbs_code`, `kg_n_ha`); defaults to `whep::coello_synthetic_n`.
#'     Used only when `synthetic_method = "coello"`.
#'   * `method_unsupported`: the `method_unsupported` argument, supplied on
#'     `data` instead, so that [build_nitrogen_balance()] can select it by
#'     forwarding its own `data` list.
#'   * `gridded`, `resolution`, `methods`, `disposal_method`,
#'     `residual_fate_shares`: forwarded to [build_livestock_nutrient_flows()].
#'     `resolution` is the manure engine's own axis, not this function's: it
#'     defaults to `"subnational"` at `resolution = "grid"` (cell-level
#'     nitrogen needs cell-level manure) and to `"national"` otherwise. A value
#'     supplied here is always honoured. `disposal_method` sets
#'     `methods$allocation$disposal_method` (default `"polity_room"`, matching
#'     soil carbon `#1703`; `"over_apply_local"` and `"split_fates"` remain
#'     selectable) and `residual_fate_shares` sets
#'     `methods$allocation$residual_fate_shares` for `"split_fates"`.
#'   * `residue_destiny_input`, `residue_destiny_method`,
#'     `residue_bedding_fraction`: the residue-destiny split
#'     [build_nitrogen_balance()] documents. The straw it beds is passed to
#'     [build_livestock_nutrient_flows()] as `bedding`, one supply per
#'     `year x territory` that [add_manure_bedding()] spreads over the housed
#'     litter-using streams, so the bedding N the balance books as leaving the
#'     field returns in the manure input. Nothing is bedded when the input is
#'     absent or the split beds nothing.
#' @param method_unsupported What happens to non-item nitrogen (`"human"`,
#'   `"som_mineralization"`, unattributed manure, and any caller-supplied rows
#'   with `item_cbs_code = NA`) whose own cell-year carries no allocation
#'   support at all. The support is the one `unattributed_method` selects:
#'   cropland under the default `"cropland_area"`, cropland plus grassland
#'   under `"agricultural_area"`, so `unattributed_method` decides both which
#'   rows are stranded and where they are rescued to (whep#1191; see Details).
#'   Under `unattributed_method = "exclude"`, no row reaches this step and
#'   `method_unsupported` only stamps its column. `"abort"` (the default, and
#'   the behaviour before this argument existed) refuses to continue and names
#'   the streams and the mass, so a coverage gap cannot be lost silently.
#'   `"reallocate"` spreads each such row over its own polity-year's support
#'   in proportion to area, which conserves mass and is the same rule
#'   `spatialize_country_n_to_crops()` already applies to a polity-crop with
#'   no crop-pattern cell; it still aborts when the polity-year has no support
#'   anywhere. `"reallocate_drop"` places the same rows the same way
#'   and then discards that irreducible remainder, warning with its mass, so a
#'   global build is not refused over a few polities with population and no
#'   agricultural land. `"drop"` reallocates nothing and discards every such
#'   row.
#'   Whichever is chosen is stamped on every output row as
#'   `method_unsupported`. May also be supplied as `data$method_unsupported`,
#'   which is how [build_nitrogen_balance()] forwards it.
#' @param example If `TRUE`, return a small fixture instead of assembling
#'   real data. Defaults to `FALSE`.
#' @return A tibble. At `resolution = "grid"`: `lon`, `lat`, `polity_code`,
#'   `item_cbs_code`, `year`, `fert_type`, `n_input_t`,
#'   `method_recycling_n`, `method_synthetic`, `method_deposition`,
#'   `method_deposition_scope`, `method_human_population`,
#'   `method_human_kgn_cap`, `method_unsupported`, `method_manure`,
#'   `method_manure_disposal`, `excreta_cpp_share`, `method_excreta_species`,
#'   `method_unattributed`. At
#'   `resolution = "polity"`: `polity_code`, `item_cbs_code`, `year`,
#'   `fert_type`, `method_recycling_n`, `method_synthetic`,
#'   `method_deposition`, `method_deposition_scope`,
#'   `method_human_population`, `method_human_kgn_cap`, `method_unsupported`,
#'   `method_manure`, `method_manure_disposal`, `method_unattributed`,
#'   `n_input_t` (summed over cells),
#'   `excreta_cpp_share` (N-weighted over cells), `method_excreta_species`.
#'   `method_manure` records the source of the three manure terms
#'   (`"livestock_intake"`, `"faostat"`, or `"faostat_all_solid"` on applied
#'   manure booked as solid for want of an engine split) and is `NA` for every
#'   other `fert_type`.
#'   `method_manure_disposal` records the manure allocation disposal rule
#'   (`"polity_room"`, `"over_apply_local"`, `"split_fates"`, or an explicit
#'   engine override) on `livestock_intake` manure rows and is `NA` for every
#'   other row.
#'   `method_crop_components` records the gridded synthetic/FAOSTAT-manure
#'   component-coverage treatment; other input streams carry `NA`.
#'   `excreta_cpp_share` is the share of an `"excreta"` row's N deposited by
#'   cattle, poultry and pigs, the animals of the IPCC 2019 EF3PRP,CPP factor
#'   (Vol 4, Ch 11, Table 11.1 (Updated), p. 11.13); sheep and other animals
#'   (EF3PRP,SO) deposit the rest. `method_excreta_species` records where the
#'   share came from (`"engine_livestock_category"`,
#'   `"faostat_species_group"`) or why the row has none
#'   (`"fallback_label_no_species"` for manure the engine labelled excreta
#'   only for want of a manure-type share, `"no_excreta_n"` for a row with no
#'   N). Both are `NA` for every other `fert_type`.
#'   `method_recycling_n` records which residue basis the `"recycling"` term
#'   used: `"residue_soil_returned"` (residue N net of removal for feed,
#'   bedding and burning) or `"total_residue"` (the gross residue N, only on
#'   request through `data$recycling_residue_basis`); it is `NA` for every
#'   other `fert_type`. `method_synthetic` records the synthetic
#'   crop-split basis (`"coello"` or `"area_share"`) on `"synthetic"` rows and
#'   is `NA` for every other `fert_type`. `method_deposition` records which
#'   deposition product the `"deposition"` term's field came from, read off
#'   the supplied `nhx`/`noy` by [build_n_deposition()] (`"hani"` for
#'   [read_n_deposition()]'s own rows, `"supplied"` for an injected field
#'   carrying no tag of its own), so a corrected field stays visible here.
#'   `method_deposition_scope` records
#'   which of the polycell's territory the `"deposition"` term was credited
#'   with (`"territory"` or `"land"`). Both are `NA` for every other
#'   `fert_type`. `method_human_population` and `method_human_kgn_cap` record
#'   the `"human"` term's population basis and the denominator of its
#'   per-capita rate (see [build_human_n()]); both are `NA` for every other
#'   `fert_type`.
#'   `method_unsupported` records the rule applied to non-item nitrogen with no
#'   allocation support in its own cell, and is the same on every row; read
#'   it together with `method_unattributed`, which fixed that support.
#'   `method_unattributed` records the `unattributed_method` the whole assembly
#'   ran under and is stamped on **every** row, not only on the reallocated
#'   ones: under `"exclude"` no reallocated row survives to carry it, and a
#'   choice that removes nitrogen has to stay readable from the table.
#'   Both grains also carry the polity columns below, plus
#'   `reporting_polity_out_of_span` when `polity_validity = "flag"`.
#' @inheritSection whep_polity_columns Polity columns
#' @export
#' @examples
#' build_n_inputs(example = TRUE)
build_n_inputs <- function(
  years = NULL,
  resolution = c("grid", "polity"),
  synthetic_method = NULL,
  method_unsupported = NULL,
  unattributed_method = NULL,
  polity_validity = c("keep", "flag", "drop"),
  data = list(),
  example = FALSE,
  manure_method = NULL,
  disposal_method = NULL,
  residual_fate_shares = NULL
) {
  resolution <- rlang::arg_match(resolution)
  polity_validity <- rlang::arg_match(polity_validity)
  if (isTRUE(example)) {
    return(.resolve_polity_validity(.example_n_inputs(), polity_validity))
  }
  raw_data <- data
  if (!is.null(synthetic_method)) {
    data$synthetic_method <- rlang::arg_match(
      synthetic_method,
      c("coello", "area_share")
    )
  }
  if (!is.null(method_unsupported)) {
    data$method_unsupported <- rlang::arg_match(
      method_unsupported,
      c("abort", "reallocate", "reallocate_drop", "drop")
    )
  }
  if (!is.null(unattributed_method)) {
    data$unattributed_method <- rlang::arg_match(
      unattributed_method,
      .ni_unattributed_methods()
    )
  }
  if (!is.null(manure_method)) {
    data$manure_method <- rlang::arg_match(
      manure_method,
      .ni_manure_methods()
    )
  }
  if (!is.null(disposal_method)) {
    data$disposal_method <- .n_manure_disposal_method(disposal_method)
  } else if (!is.null(data$disposal_method)) {
    data$disposal_method <- .n_manure_disposal_method(data$disposal_method)
  }
  if (!is.null(residual_fate_shares)) {
    data$residual_fate_shares <- residual_fate_shares
  }
  resolved_disp <- data$disposal_method %||%
    data$methods$allocation$disposal_method
  resolved_shares <- data$residual_fate_shares %||%
    data$methods$allocation$residual_fate_shares
  if (identical(resolved_disp, "split_fates")) {
    .check_residual_fate_shares(resolved_shares)
  } else if (!is.null(resolved_shares)) {
    .abort_unused_fate_shares(resolved_disp %||% "polity_room")
  }
  .crop_alloc_check_years(years)
  data <- .ni_as_tibble_inputs(data)
  .crop_alloc_table_years(data$primary_prod)
  data$primary_prod <- .ni_scope_primary_prod(data$primary_prod, years)
  .crop_alloc_refuse_patterns(data, "build_n_inputs")
  data$.years <- if (!is.null(years)) as.integer(years) else NULL
  data$.n_input_resolution <- resolution
  data$.polity_validity <- polity_validity
  data$resolution <- .ni_manure_resolution(data, resolution)
  data$crop_allocation <- .ni_resolve_allocation(data, years, resolution)
  entered <- .ni_enter_data(data, years)
  data <- entered$data
  data$ag_land_support <- .ni_resolve_land_support(data, years)
  if (!is.null(data$cell_polity) && !is.null(data$ag_land_support)) {
    .ni_deposition_scope(data)
    data$.ag_land_support_clean <- .ni_land_support(data)
  }
  manure_in <- .n_inputs_manure(data)
  if (isTRUE(attr(manure_in, "whep_manure_non_ag_only"))) {
    data$.manure_non_ag_only <- TRUE
  }
  parts_in <- list(
    .ni_empty(),
    .n_inputs_bnf(data),
    .n_inputs_recycling(data),
    manure_in,
    .n_inputs_deposition(data),
    .n_inputs_human(data),
    .n_inputs_som(data),
    .n_inputs_synthetic(data)
  )
  non_empty <- vapply(
    parts_in,
    \(d) is.data.frame(d) && nrow(d) > 0L,
    logical(1L)
  )
  non_empty[[1L]] <- TRUE
  assembled <- .ni_dt_to_tibble(
    data.table::rbindlist(
      parts_in[non_empty],
      use.names = TRUE,
      fill = TRUE
    )
  )
  # Scope to `years` BEFORE allocating, not after. The land support is built
  # for `years` only, while an upstream term can legitimately arrive with more:
  # the carbon balance is marched over a spin-up before the driven year
  # (whep#798), so every spin-up year of SOM mineralization would enter the
  # allocation with no support row to land on, be dropped by the join, and take
  # the mass check with it -- an abort over nitrogen this function was about to
  # discard anyway. Filtering first leaves the retained rows identical.
  out <- assembled |>
    .ni_filter_years(years) |>
    .ni_check_streams(data) |>
    .ni_allocate_unattributed(data, .ni_unsupported_method(data)) |>
    .ni_validate_resolution(resolution) |>
    .ni_resolve(resolution) |>
    .nb_exit_polity(entered) |>
    .balance_polity_tail(polity_validity)
  whep_carry_access(out, raw_data, data, parts_in)
}

# ---- Private helpers: every requested stream must have arrived -------------

# The `data` entries each .n_inputs_*() helper tests before it runs at all.
# Leaving them out is how a caller says it does not want that term, and that
# stays legal; supplying them and getting nothing back is the defect.
.ni_stream_inputs <- function() {
  list(
    bnf = "bnf_input",
    recycling = "npp_n_input",
    manure = "livestock_intake",
    deposition = "cell_polity",
    human = c("total_population", "cropland_ha"),
    som_mineralization = "carbon_balance",
    synthetic = c("primary_prod", "fertilizer")
  )
}

# The `fert_type` values each stream emits. The manure engine emits whichever
# of its three types the herd actually produces, so any one of them is
# evidence that the stream arrived.
.ni_stream_fert_types <- function() {
  list(
    bnf = "bnf",
    recycling = "recycling",
    manure = c("excreta", "manure_solid", "manure_liquid"),
    deposition = "deposition",
    human = "human",
    som_mineralization = "som_mineralization",
    synthetic = "synthetic"
  )
}

.ni_requested_streams <- function(data) {
  # build_nitrogen_balance() hands the NPP result in as `.npp_cache` rather
  # than as `npp_n_input`; either one asks for the recycling term.
  data$npp_n_input <- data$npp_n_input %||% data$.npp_cache
  # Either population asks for the human term; build_human_n() then refuses
  # the one that does not match `human_n_population_basis`. Read by exact
  # name, as every population read in this file is.
  data[["total_population"]] <- data[["total_population"]] %||%
    data[["urban_population"]]
  inputs <- .ni_stream_inputs()
  inputs$manure <- .ni_manure_stream_inputs(.ni_manure_method(data))
  supplied <- purrr::map_lgl(
    inputs,
    \(needed) all(!purrr::map_lgl(needed, \(nm) is.null(data[[nm]])))
  )
  names(supplied)[supplied]
}

# One column per requested stream holding the nitrogen it put in, so a stream
# that contributed nothing is a vacuous column -- the state
# check_inputs_supplied() reads -- rather than an absence of rows, which it
# deliberately does not judge.
.ni_stream_mass_columns <- function(assembled, requested) {
  .ni_stream_fert_types()[requested] |>
    purrr::map(\(types) {
      sum(assembled$n_input_t[assembled$fert_type %in% types], na.rm = TRUE)
    }) |>
    tibble::as_tibble()
}

# Assert that every stream the caller asked for actually put nitrogen in
# (whep#1034).
#
# `bind_rows()` over seven independent streams cannot tell a stream that was
# never requested from one that was requested and came back empty: both
# contribute no rows, the total is a plausible smaller number, and
# .ni_check_unallocated() -- the only reconciliation here -- compares this
# frame against itself, so it balances either way. Measured on the package's
# own fixture, moving the deposition grid removes its whole 1,500 t N of
# 40,641, an unmapped fertiliser area code removes the whole synthetic term,
# and relabelling the carbon balance's land use removes the whole SOM term.
# None of the three said anything.
#
# `som_mineralization` warns where the rest abort, because its stream is
# defined by a sign filter (`son_change_kgn_ha > 0`): a carbon balance whose
# every cropland cell is immobilising legitimately contributes nothing, so an
# empty stream there is an observation as well as a symptom. Everything else
# is a contract -- a moved grid, an unresolvable area code, a relabelled land
# use -- for which no fill is defensible.
.ni_check_streams <- function(assembled, data) {
  requested <- .ni_requested_streams(data)
  if (isTRUE(data$.manure_non_ag_only)) {
    requested <- setdiff(requested, "manure")
  }
  if (length(requested) == 0L) {
    return(assembled)
  }
  masses <- .ni_stream_mass_columns(assembled, requested)
  soft <- intersect(requested, "som_mineralization")
  hard <- setdiff(requested, soft)
  details <- c(
    i = "Each name above was supplied to {.fun build_n_inputs} in
         {.arg data} and its {.field fert_type} rows carry no nitrogen.",
    i = "An absent stream is subtracted from the balance without changing
         anything the mass check can see, because that check compares the
         assembled rows against themselves."
  )
  if (length(hard) > 0L) {
    check_inputs_supplied(masses, hard, details = details)
  }
  if (length(soft) > 0L) {
    check_inputs_supplied(masses, soft, action = "warn", details = details)
  }
  assembled
}

# ---- Private helpers: schema + resolution ------------------------------

# Common output schema every source helper must produce. `method_recycling_n`
# records which residue basis the "recycling" term used (soil-returned vs
# total residue N); it is NA for every other fert_type. `method_deposition`
# and `method_deposition_scope` are the deposition term's two provenance axes
# and are likewise NA elsewhere: the first names the PRODUCT the field came
# from, the second which of the polycell's territory it was credited with.
# `method_human_population` and `method_human_kgn_cap` are the human term's:
# the population basis and the denominator of its per-capita rate.
# `excreta_cpp_share` and `method_excreta_species` are the excreta term's
# grazing species mix (R/excreta_species_mix.R), and are NA for every other
# fert_type by design: only urine and dung deposited by grazing animals has a
# species-specific emission factor.
# All are per-source, so they live here rather than on the assembled schema.
.ni_source_schema <- function() {
  c(
    "lon",
    "lat",
    "polity_code",
    "item_cbs_code",
    "year",
    "fert_type",
    "n_input_t",
    "method_recycling_n",
    "method_synthetic",
    "method_crop_components",
    "method_deposition",
    "method_deposition_scope",
    "method_human_population",
    "method_human_kgn_cap",
    "method_unsupported",
    "method_manure",
    "method_manure_disposal",
    "excreta_cpp_share",
    "method_excreta_species"
  )
}

# The rule for non-item nitrogen whose own cell-year carries no cropland
# support. Read off `data` so build_nitrogen_balance(), which forwards its
# whole `data` list, can select it without a second argument of its own --
# the shape `data$synthetic_method` already uses.
.ni_unsupported_method <- function(data) {
  method <- data$method_unsupported %||% "abort"
  rlang::arg_match0(
    method,
    c("abort", "reallocate", "reallocate_drop", "drop"),
    "method_unsupported"
  )
}

# The two rules that accept a loss of mass, so the guard below must not fire.
.ni_unsupported_allows_loss <- function(method) {
  method %in% c("drop", "reallocate_drop")
}

# The assembled schema: the per-source columns plus the assembly-wide
# `method_unattributed` stamp, which is added once by
# .ni_allocate_unattributed() rather than by each source helper.
.ni_schema <- function() {
  c(.ni_source_schema(), "method_unattributed")
}

.ni_is_polity_table <- function(tbl) {
  is.data.frame(tbl) &&
    rlang::has_name(tbl, "polity_code") &&
    !rlang::has_name(tbl, "area_code")
}

.ni_is_legacy_request <- function(data) {
  tables <- list(
    data$bnf_input,
    data$npp_n_input,
    data$.npp_cache,
    data$ag_land_support,
    data$cell_polity,
    data$carbon_balance,
    data$primary_prod,
    data$fertilizer,
    data$coello_rates,
    data$cropland_ha,
    data[["total_population"]],
    data[["urban_population"]],
    data$residue_destiny_input,
    data$livestock_intake
  )
  has_polity <- any(purrr::map_lgl(tables, .ni_is_polity_table)) ||
    (is.data.frame(data$livestock_intake) &&
      .ni_is_polity_territory(data$livestock_intake$territory))
  if (has_polity) {
    return(FALSE)
  }
  any(purrr::map_lgl(tables, \(tbl) {
    is.data.frame(tbl) &&
      (rlang::has_name(tbl, "area_code") ||
        rlang::has_name(tbl, "Area Code") ||
        rlang::has_name(tbl, "territory"))
  }))
}

.ni_collect_years <- function(data, years = NULL) {
  yrs <- if (!is.null(years)) as.integer(years) else integer()
  for (val in data) {
    if (!is.data.frame(val)) {
      next
    }
    if (rlang::has_name(val, "year")) {
      yrs <- c(yrs, as.integer(val$year))
    } else if (rlang::has_name(val, "Year")) {
      yrs <- c(yrs, as.integer(val$Year))
    }
  }
  sort(unique(yrs[!is.na(yrs)]))
}

# Boundary-1 entry normaliser for build_n_inputs(): resolves every geo-keyed
# table in `data` onto `polity_code` once at entry, recording the legacy
# `(year, polity_code) -> area_code` map only when all caller inputs are
# legacy `area_code`-keyed.
.ni_enter_data <- function(data, years = NULL) {
  is_legacy <- .ni_is_legacy_request(data)
  run_years <- .ni_collect_years(data, years)
  maps <- list()

  slots <- c(
    "bnf_input",
    "npp_n_input",
    ".npp_cache",
    "ag_land_support",
    "carbon_balance",
    "primary_prod",
    "coello_rates",
    "cropland_ha",
    "total_population",
    "urban_population",
    "residue_destiny_input",
    "harvested_area",
    "grassland_ha",
    "livestock_spatial",
    "regime_areas",
    "regime_shares"
  )
  for (nm in slots) {
    tbl <- data[[nm]]
    if (.nb_has_geo_key(tbl)) {
      ent <- .nb_enter_polity(tbl, legacy = is_legacy)
      data[[nm]] <- ent$data
      if (is_legacy && !is.null(ent$map)) {
        maps[[length(maps) + 1L]] <- ent$map
      }
    }
  }

  if (is.data.frame(data$cell_polity)) {
    cp_ent <- .ni_enter_cell_polity(data$cell_polity, run_years, is_legacy)
    data$cell_polity <- cp_ent$data
    if (is_legacy && !is.null(cp_ent$map)) {
      maps[[length(maps) + 1L]] <- cp_ent$map
    }
  }

  if (is.list(data$crop_allocation)) {
    for (part in c("weights", "fallback")) {
      tbl <- data$crop_allocation[[part]]
      if (.nb_has_geo_key(tbl)) {
        ent <- .nb_enter_polity(tbl, legacy = is_legacy)
        data$crop_allocation[[part]] <- ent$data
        if (is_legacy && !is.null(ent$map)) {
          maps[[length(maps) + 1L]] <- ent$map
        }
      }
    }
  }

  if (is_legacy) {
    if (is.data.frame(data$fertilizer)) {
      maps[[length(maps) + 1L]] <- .ni_fert_legacy_map(data$fertilizer)
    }
    if (is.data.frame(data[["manure"]])) {
      maps[[length(maps) + 1L]] <- .ni_faostat_raw_polity_map(data[["manure"]])
    }
    if (is.data.frame(data$livestock_intake)) {
      maps[[length(maps) + 1L]] <- .ni_intake_legacy_map(data$livestock_intake)
    }
  }

  list(
    data = data,
    legacy = is_legacy,
    map = do.call(.nb_merge_polity_maps, maps)
  )
}

.ni_enter_cell_polity <- function(cell_polity, run_years, is_legacy) {
  if (.ni_is_polity_table(cell_polity)) {
    return(list(data = cell_polity, map = NULL))
  }
  if (rlang::has_name(cell_polity, "year")) {
    return(.nb_enter_polity(cell_polity, legacy = is_legacy))
  }
  if (!rlang::has_name(cell_polity, "area_code")) {
    return(list(data = cell_polity, map = NULL))
  }
  yrs <- if (length(run_years) > 0L) run_years else 2010L
  expanded <- tidyr::crossing(cell_polity, year = as.integer(yrs))
  ent <- .nb_enter_polity(expanded, legacy = is_legacy)
  out <- ent$data
  per_area <- dplyr::distinct(
    tibble::tibble(
      area_code = expanded$area_code,
      polity_code = out$polity_code
    )
  )
  if (!anyDuplicated(per_area$area_code)) {
    out <- out |>
      dplyr::select(-"year") |>
      dplyr::distinct()
  }
  list(data = out, map = ent$map)
}

.ni_fert_legacy_map <- function(fertilizer) {
  year_col <- if (rlang::has_name(fertilizer, "year")) {
    "year"
  } else if (rlang::has_name(fertilizer, "Year")) {
    "Year"
  } else {
    return(NULL)
  }
  area_col <- if (rlang::has_name(fertilizer, "area_code")) {
    "area_code"
  } else if (rlang::has_name(fertilizer, "Area Code")) {
    "Area Code"
  } else {
    return(NULL)
  }
  tibble::tibble(
    year = as.integer(fertilizer[[year_col]]),
    area_code = as.integer(fertilizer[[area_col]])
  ) |>
    dplyr::filter(!is.na(.data$year), !is.na(.data$area_code)) |>
    dplyr::distinct(.data$year, .data$area_code) |>
    .nb_enter_polity(legacy = TRUE) |>
    purrr::pluck("map")
}

.ni_intake_legacy_map <- function(intake) {
  if (!all(c("territory", "year") %in% names(intake))) {
    return(NULL)
  }
  terr <- as.character(intake$territory)
  as_int <- suppressWarnings(as.integer(terr))
  need_iso <- is.na(as_int) &
    !is.na(terr) &
    grepl("^[A-Za-z]{3}$", trimws(terr))
  if (any(need_iso)) {
    as_int[need_iso] <- .iso3c_to_area_code(terr[need_iso])
  }
  ok <- !is.na(as_int) & !is.na(intake$year)
  if (!any(ok)) {
    return(NULL)
  }
  tibble::tibble(
    year = as.integer(intake$year[ok]),
    area_code = as.integer(as_int[ok])
  ) |>
    dplyr::distinct(.data$year, .data$area_code) |>
    .nb_enter_polity(legacy = TRUE) |>
    purrr::pluck("map")
}

.ni_is_polity_territory <- function(territory) {
  if (is.null(territory) || !is.character(territory)) {
    return(FALSE)
  }
  vals <- unique(territory[!is.na(territory) & nzchar(trimws(territory))])
  if (length(vals) == 0L) {
    return(FALSE)
  }
  all(
    grepl("^[A-Za-z0-9]+(-[A-Za-z0-9]+)*-[0-9]{4}-[0-9]{4}$", vals) |
      vals %in% whep::polities$polity_code
  )
}

# Boundary-1 normaliser: resolve legacy keyed inputs once via
# .ensure_polity_key() and keep polity_code as the sole territorial key.
.ni_ensure_polity <- function(df) {
  if (is.null(df) || .ni_is_polity_table(df)) {
    return(df)
  }
  .nb_enter_polity(df, legacy = FALSE)$data
}

.ni_filter_years <- function(x, years) {
  if (is.null(years)) {
    return(x)
  }
  dplyr::filter(x, .data$year %in% years)
}

.ni_validate_resolution <- function(x, resolution) {
  if (
    resolution == "grid" &&
      (anyNA(x$lon) || anyNA(x$lat) || anyNA(x$polity_code) || anyNA(x$year))
  ) {
    cli::cli_abort(
      "Grid-resolution nitrogen inputs contain missing spatial keys."
    )
  }
  x
}

# The unattributed-nitrogen policy, validated once and read from `data` by the
# allocation helper (which is also called directly, and by build_nitrogen_
# balance(), without a second argument each). "cropland_area" is the historical
# rule and the default, so an unset value moves no published number.
.ni_unattributed_method <- function(data) {
  unattributed_method <- data$unattributed_method %||% "cropland_area"
  rlang::arg_match(unattributed_method, .ni_unattributed_methods())
}

.ni_unattributed_methods <- function() {
  c("cropland_area", "agricultural_area", "exclude")
}

# The manure engine's OWN resolution, which is a different axis from this
# function's. A grid nitrogen build needs cell-level manure, so "subnational" is
# the default there rather than the engine's own "national". An explicitly
# supplied data$resolution is a deliberate caller choice and is never
# overwritten: silently switching method is what the multi-method contract
# forbids.
.ni_manure_resolution <- function(data, resolution) {
  if (!is.null(data$resolution)) {
    return(data$resolution)
  }
  if (resolution == "grid") "subnational" else "national"
}

# The assembly-wide polity_validity choice, stashed on `data` by
# build_n_inputs() (and by build_nitrogen_balance(), which resolves the land
# support before it calls build_n_inputs()) so the source helpers can forward it
# without a second argument each. "keep" is the package-wide default, so an
# unset value means the historical behaviour.
.ni_polity_validity <- function(data) {
  data$.polity_validity %||% "keep"
}

# Materialise the agricultural land support ONCE, before assembly, so the
# deposition term and the unattributed-input allocation share one table instead
# of each rebuilding it. A caller-supplied table always wins; otherwise it is
# derived natively by build_ag_land_support() from the cell_polity /
# type_cropland inputs and the crop allocation the gridded pipeline carries.
# Without cell_polity there are no gridded cells to place support on, so NULL is
# returned and .ni_land_support() reports the missing input if a term needs it.
.ni_resolve_land_support <- function(data, years) {
  if (!is.null(data$ag_land_support) || is.null(data$cell_polity)) {
    return(data$ag_land_support)
  }
  build_ag_land_support(
    years = years,
    grassland = data$grassland_source %||% "gridded_pasture",
    polity_validity = .ni_polity_validity(data),
    data = c(
      list(
        cell_polity = data$cell_polity,
        type_cropland = data$type_cropland,
        harvested_area = data$harvested_area,
        primary_prod = data$primary_prod,
        gridded_pasture = data$gridded_pasture,
        states = data$states,
        grassland_ha = data$grassland_ha
      ),
      .ni_allocation_data(data)
    )
  )
}

# Build the crop allocation once for a gridded run with known years, so the
# synthetic, FAOSTAT-manure and land-support terms read one table rather than
# each running the spatialization engine (R/crop_allocation.R). It is built on
# the cell support's polity share, the share the land support splits cells by.
.ni_resolve_allocation <- function(data, years, resolution) {
  if (
    !is.null(data$crop_allocation) ||
      resolution != "grid" ||
      is.null(data$cell_polity) ||
      is.null(years)
  ) {
    return(data$crop_allocation)
  }
  if (.ni_is_polity_table(data$cell_polity)) {
    return(NULL)
  }
  .crop_allocation(
    years,
    .normalize_carbon_support(data$cell_polity, "cell_polity"),
    data
  )
}

# The inputs of the crop allocation every gridded crop term is placed by
# (R/crop_allocation.R, whep#1002): the allocation itself when the caller
# built it once, else what it is built from.
.ni_allocation_data <- function(data) {
  primary_prod <- data$primary_prod
  if (is.data.frame(primary_prod)) {
    primary_prod <- .ni_as_tibble(primary_prod)
  }
  list(
    crop_allocation = data$crop_allocation,
    gridded_crops = data$gridded_crops,
    engine_inputs = data$engine_inputs,
    fodder_patterns = data$fodder_patterns,
    primary_prod = primary_prod,
    component_policy = data$component_policy
  )
}

.ni_as_tibble <- function(x) {
  if (
    tibble::is_tibble(x) &&
      is.null(attr(x, ".internal.selfref", exact = TRUE)) &&
      is.null(attr(x, ".cb_extracts", exact = TRUE))
  ) {
    return(x)
  }
  out <- tibble::new_tibble(.subset(x, seq_along(x)), nrow = nrow(x)) |>
    whep_carry_access(x)
  attr(out, ".cb_extracts") <- NULL
  out
}

# Drop the 1.5 GB `.cb_extracts` attribute (CBS-only) and, when `years` is
# given, filter primary production to the requested years before downstream
# polity normalisation and share computation (whep#1832).
.ni_scope_primary_prod <- function(primary_prod, years = NULL) {
  if (!is.data.frame(primary_prod)) {
    return(primary_prod)
  }
  out <- primary_prod
  attr(out, ".cb_extracts") <- NULL
  if (!is.null(years) && rlang::has_name(out, "year")) {
    out <- dplyr::filter(out, .data$year %in% years)
    attr(out, ".cb_extracts") <- NULL
  }
  out
}

.ni_as_tibble_inputs <- function(data) {
  if (!is.list(data) || length(data) == 0L) {
    return(data)
  }
  for (nm in names(data)) {
    val <- data[[nm]]
    if (is.data.frame(val)) {
      data[[nm]] <- .ni_as_tibble(val)
    }
  }
  data
}

.ni_dt_to_tibble <- function(dt) {
  tibble::new_tibble(.subset(dt, seq_along(dt)), nrow = nrow(dt)) |>
    whep_carry_access(dt)
}

.ni_resolve <- function(x, resolution) {
  if (resolution == "grid") {
    return(dplyr::select(x, dplyr::all_of(.ni_schema())))
  }
  # The species stamp and the N-weighted share read the cell rows' own N, so
  # both come before n_input_t is replaced by its sum. Fallback-labelled
  # excreta keeps a row of its own (.excreta_is_fallback()).
  key_cols <- c(
    "polity_code",
    "item_cbs_code",
    "year",
    "fert_type",
    "method_recycling_n",
    "method_synthetic",
    "method_crop_components",
    "method_deposition",
    "method_deposition_scope",
    "method_human_population",
    "method_human_kgn_cap",
    "method_unsupported",
    "method_manure",
    "method_manure_disposal",
    "method_unattributed"
  )
  by_cols <- c(key_cols, ".fallback")
  key_list <- c(
    as.list(x[key_cols]),
    list(.fallback = .excreta_is_fallback(x$method_excreta_species))
  )
  out <- .nbsp_summarise_excreta_dt(
    key_list = key_list,
    by_cols = by_cols,
    n_vec = x$n_input_t,
    share_vec = x$excreta_cpp_share,
    method_vec = x$method_excreta_species
  )
  out$.fallback <- NULL
  out
}

# ---- 1. BNF --------------------------------------------------------------

.n_inputs_bnf <- function(data) {
  if (is.null(data$bnf_input)) {
    return(.ni_empty())
  }
  .ni_ensure_polity(data$bnf_input) |>
    calculate_bnf() |>
    dplyr::transmute(
      lon = .data$lon,
      lat = .data$lat,
      polity_code = .data$polity_code,
      item_cbs_code = .ni_item_cbs_from_prod(.data$item_prod_code),
      year = .data$year,
      fert_type = "bnf",
      n_input_t = .data$bnf_t
    )
}

# ---- 2. Recycling (residue + root N returned to soil) --------------------

.n_inputs_recycling <- function(data) {
  if (!is.null(data$npp_n_input)) {
    data$npp_n_input <- .ni_ensure_polity(data$npp_n_input)
  }
  npp <- .ni_ensure_polity(.n_balance_npp(data))
  if (is.null(npp)) {
    return(.ni_empty())
  }
  basis <- .ni_recycling_basis(npp, data)
  dplyr::transmute(
    npp,
    lon = .data$lon,
    lat = .data$lat,
    polity_code = .data$polity_code,
    item_cbs_code = .data$item_cbs_code,
    year = .data$year,
    fert_type = "recycling",
    n_input_t = .data$root_n_t + .data[[basis]],
    method_recycling_n = .ni_recycling_residue(data)
  )
}

# Which residue N the recycling term returns to the soil, from
# `data$recycling_residue_basis`. "residue_soil_returned" (default) is the
# residue left on the field: the residue that is fed, used as bedding or
# burned leaves it, and the balance books that residue as an output instead
# (`.nb_add_residue_destiny()`). "total_residue" recycles the gross residue,
# removed residue included, and is there only for a caller who asks for it.
# The value is stamped in `method_recycling_n`.
.ni_recycling_residue <- function(data) {
  rlang::arg_match0(
    data$recycling_residue_basis %||% "residue_soil_returned",
    c("residue_soil_returned", "total_residue"),
    arg_nm = "data$recycling_residue_basis"
  )
}

# The NPP column of the recycled residue N. The soil-returned residue N is
# `residue_soil_n_t`, which .n_balance_npp() produces by applying the residue
# destinies; an NPP result handed in pre-computed (`data$.npp_cache`) without
# it cannot be split any more, and is refused rather than recycled gross.
.ni_recycling_basis <- function(npp, data) {
  if (.ni_recycling_residue(data) == "total_residue") {
    return("residue_n_t")
  }
  if (!rlang::has_name(npp, "residue_soil_n_t")) {
    cli::cli_abort(
      c(
        "The NPP-N table has no soil-returned residue N
         ({.field residue_soil_n_t}).",
        i = "Supply {.code data$npp_n_input}, to which the residue destinies
             are applied, or ask for the gross residue with
             {.code data$recycling_residue_basis = \"total_residue\"}."
      ),
      class = "whep_recycling_basis_missing"
    )
  }
  "residue_soil_n_t"
}

# Shared NPP-N computation: build_nitrogen_balance() (Task C7) needs the SAME
# calculate_npp_carbon_nitrogen() result for prod_n_t/residue N, so this is
# exposed as a package-internal helper rather than letting each caller
# invoke calculate_npp_carbon_nitrogen(data$npp_n_input) separately. Returns
# NULL (not an empty tibble) when data$npp_n_input is absent, so callers can
# distinguish "not computed" from "computed but empty".
#
# data$.npp_cache lets a caller that needs this result more than once within
# a single top-level call (build_nitrogen_balance() calls this both via
# build_n_inputs()'s "recycling" term and its own prod_n_t term) compute it
# ONCE and short-circuit every subsequent call, rather than re-running
# calculate_npp_carbon_nitrogen() per call site.
#
# The recycling term returns only the residue left on the field, so the
# residue destinies are applied to the NPP input before its N partition when
# it does not already carry them (`residue_soil_dm_t`), with the same
# arguments the residue removal outputs are split with
# (.nb_residue_destinies()).
.n_balance_npp <- function(data) {
  if (!is.null(data$.npp_cache)) {
    return(data$.npp_cache)
  }
  if (is.null(data$npp_n_input)) {
    return(NULL)
  }
  npp <- data$npp_n_input
  soil_returned <- .ni_recycling_residue(data) == "residue_soil_returned"
  if (soil_returned && !rlang::has_name(npp, "residue_soil_dm_t")) {
    npp <- .nb_residue_destinies(npp, data)
  }
  calculate_npp_carbon_nitrogen(npp)
}

# item_cbs_code from item_prod_code via the same crosswalk used elsewhere
# (whep::items_prod_full).
.ni_item_cbs_from_prod <- function(item_prod_code) {
  ip <- as.character(whep::items_prod_full$item_prod_code)
  ic <- .as_integer_quiet(whep::items_prod_full$item_cbs_code)
  keep <- !duplicated(ip)
  ic[keep][match(as.character(item_prod_code), ip[keep], incomparables = NA)]
}

# ---- 3. Manure (solid / liquid / excreta) ---------------------------------

.n_inputs_manure <- function(data) {
  if (.ni_manure_method(data) == "faostat") {
    return(.n_inputs_manure_faostat(data))
  }
  if (is.null(data$livestock_intake)) {
    return(.ni_empty())
  }
  flows <- .ni_manure_flows(data)
  out <- .manure_to_n_inputs(flows$applied)
  if (is.data.frame(out) && nrow(out) == 0L && is.data.frame(flows$applied)) {
    non_ag <- dplyr::filter(
      flows$applied,
      .data$land_use %in% c("Forest_Natural", "Disposal"),
      .data$applied_n > 0
    )
    if (!is.null(data$.years)) {
      non_ag <- dplyr::filter(non_ag, as.integer(.data$year) %in% data$.years)
    }
    if (nrow(non_ag) > 0L) {
      attr(out, "whep_manure_non_ag_only") <- TRUE
    }
  }
  out
}

# One engine run, shared by the default manure terms and by the solid:liquid
# split of the "faostat" source (R/n_balance_manure_faostat.R).
.ni_manure_flows <- function(data) {
  intake <- .ni_normalize_territory(data$livestock_intake)
  gridded <- .ni_normalize_gridded(data[["gridded"]])
  build_livestock_nutrient_flows(
    intake,
    resolution = data$resolution %||% "national",
    methods = .n_manure_methods(data),
    gridded = gridded,
    bedding = .ni_manure_bedding(data)
  )
}

.ni_normalize_territory <- function(df, quiet = FALSE) {
  if (!is.data.frame(df) || !all(c("territory", "year") %in% names(df))) {
    return(df)
  }
  pol <- if (isTRUE(quiet)) {
    suppressWarnings(.ni_manure_territory_polity(df))
  } else {
    .ni_manure_territory_polity(df)
  }
  dplyr::mutate(df, territory = pol)
}

.ni_normalize_gridded <- function(gridded) {
  if (!is.list(gridded)) {
    return(gridded)
  }
  for (nm in intersect(c("crops", "grass"), names(gridded))) {
    gridded[[nm]] <- .ni_normalize_territory(gridded[[nm]], quiet = TRUE)
  }
  gridded
}

# The bedding straw build_nitrogen_balance() books as leaving the field
# (bedding_residue_n_t) is mixed into the housed manure and comes back to the
# land with it (whep#1445). It is read from the same residue-destiny split,
# .nb_residue_destinies() on `data$residue_destiny_input` with the balance's
# one argument set, so the two terms cannot disagree.
#
# The supply is national (year x territory), even at grid resolution: the
# straw is booked in the cell where it grew, the manure in the cell where the
# animals are housed, and nothing places one in the other. add_manure_bedding()
# spreads a territory's supply over its cells' litter-using streams in
# proportion to their nitrogen, which keeps the national mass whole; keying it
# per cell would strand the straw of every cell without housed animals.
#
# Under build_nitrogen_balance()'s rainfed/irrigated yield split the bedding
# each part books as leaving the field is the residue model at the part's
# yield, so each production item's bedding is scaled by its factor over both
# parts (`data$.regime_bedding_factors`, .nb_attach_regime_layer()) and the
# manure brings back the bedding the parts removed. Without those factors
# (any other call) the bedding is the unsplit split's.
#
# No residue-destiny input, or a split that beds nothing (residue_bedding_
# fraction defaults to 0), means no bedding was booked out either, so no supply
# is passed and the manure engine runs as it did before bedding existed.
.ni_manure_bedding <- function(data) {
  if (is.null(data$residue_destiny_input)) {
    return(NULL)
  }
  destiny <- .nb_residue_destinies(data$residue_destiny_input, data) |>
    .ni_ensure_polity() |>
    .ni_regime_bedding(data$.regime_bedding_factors)
  if (!any(destiny$residue_bedding_dm_t > 0, na.rm = TRUE)) {
    return(NULL)
  }
  destiny |>
    dplyr::transmute(
      year = as.integer(.data$year),
      territory = as.character(.data$polity_code),
      item_prod_code = .data$item_prod_code,
      residue_bedding_dm_t = .data$residue_bedding_dm_t
    ) |>
    build_residue_bedding_supply()
}

# Each production item's bedding times its factor over the regime parts
# (.nb_bedding_factors()). The factors are keyed on the regime layer's typed
# cell coordinates, so the destiny rows are matched on a normalised copy of
# their key. An item without a factor has no part re-evaluated and is booked
# wholly rainfed at its unsplit bedding, as the parts' bedding removal books
# it (.nb_rainfed_parts()), so its factor is 1.
.ni_regime_bedding <- function(destiny, factors) {
  if (is.null(factors)) {
    return(destiny)
  }
  destiny <- .ni_ensure_polity(destiny)
  factors <- .ni_ensure_polity(factors)
  item_key <- .nb_residue_item_key("polity_code")
  factor <- destiny |>
    dplyr::select(dplyr::all_of(item_key)) |>
    .nb_round_cell_coords() |>
    dplyr::left_join(factors, by = item_key, relationship = "many-to-one") |>
    dplyr::pull("bedding_factor")
  dplyr::mutate(
    destiny,
    residue_bedding_dm_t = .data$residue_bedding_dm_t *
      dplyr::coalesce(.env$factor, 1)
  )
}

# Map build_livestock_nutrient_flows()'s $applied grain (territory,
# sub_territory, crop, manure_type) to this function's schema. Grassland
# rows (crop = NA) use item_cbs_code 3000L, the package-wide grass code (see
# build_production.R / grassland_land_extension.R); a missing sub_territory
# (national/global resolution, no cell grain) drops lon/lat to NA -- those
# rows are only usable at resolution = "polity".
#
# The excreta rows also carry their grazing species mix (R/excreta_species_
# mix.R). Several engine rows can fold into one output row, so the share is
# re-weighted by N here, and the stamp is computed BEFORE the share is
# overwritten by its own summary. Excreta labelled only as the fallback of a
# manure-type split is collected manure, so it folds into a row of its own
# beside the grazing excreta of its key: a key can carry two excreta rows.
.manure_to_n_inputs <- function(applied) {
  .ni_report_non_ag_manure(applied)
  coords <- .ni_manure_coords(applied$sub_territory)
  pol_val <- .ni_manure_territory_polity(applied)
  disposal_val <- if (rlang::has_name(applied, "disposal_method")) {
    as.character(applied$disposal_method)
  } else {
    rep(NA_character_, nrow(applied))
  }
  applied <- .ni_excreta_species_cols(applied)
  item_cbs <- .ni_manure_item_cbs(applied$crop, applied$land_use)
  fert_t <- .ni_manure_fert_type(applied$manure_type)
  keep <- applied$land_use %in% c("Cropland", "Grassland", "transported")
  by_cols <- c(
    "lon",
    "lat",
    "polity_code",
    "item_cbs_code",
    "year",
    "fert_type",
    "method_manure_disposal",
    ".fallback"
  )
  key_list <- list(
    lon = coords$lon[keep],
    lat = coords$lat[keep],
    polity_code = pol_val[keep],
    item_cbs_code = item_cbs[keep],
    year = applied$year[keep],
    fert_type = fert_t[keep],
    method_manure_disposal = disposal_val[keep],
    .fallback = .excreta_is_fallback(applied$method_excreta_species[keep])
  )
  out <- .nbsp_summarise_excreta_dt(
    key_list = key_list,
    by_cols = by_cols,
    n_vec = applied$applied_n[keep],
    share_vec = applied$excreta_cpp_share[keep],
    method_vec = applied$method_excreta_species[keep]
  )
  out$.fallback <- NULL
  out$method_manure <- rep("livestock_intake", nrow(out))
  dplyr::select(
    out,
    "lon",
    "lat",
    "polity_code",
    "item_cbs_code",
    "year",
    "fert_type",
    "n_input_t",
    "excreta_cpp_share",
    "method_excreta_species",
    "method_manure",
    "method_manure_disposal"
  )
}

# Report non-agricultural manure fates (Forest_Natural, Disposal, Unallocated)
# excluded from agricultural N inputs so excluded tonnage stays visible
# alongside the complete manure fate ledger (whep#391).
.ni_report_non_ag_manure <- function(applied) {
  non_ag <- dplyr::filter(
    applied,
    !.data$land_use %in% c("Cropland", "Grassland", "transported"),
    .data$applied_n > 0
  )
  if (nrow(non_ag) == 0L) {
    return(invisible(NULL))
  }
  by_lu <- dplyr::summarise(
    non_ag,
    mass = sum(.data$applied_n, na.rm = TRUE),
    .by = "land_use"
  ) |>
    dplyr::arrange(.data$land_use)
  total <- signif(sum(by_lu$mass), 6)
  parts <- paste0(by_lu$land_use, "=", signif(by_lu$mass, 6), " t N")
  cli::cli_inform(
    c(
      i = "Excluding {total} t N of non-agricultural manure from
           agricultural N inputs (retained in manure fate ledger).",
      i = "By fate: {.val {parts}}."
    ),
    class = "whep_manure_non_ag_excluded"
  )
  invisible(NULL)
}

# Resolve manure engine `$applied$territory` to `polity_code`: trust native
# polity-code strings directly, and convert legacy numeric or ISO3 territory
# literals once at Boundary 1 via `.ensure_polity_key()`.
.ni_manure_territory_polity <- function(applied) {
  if (.has_populated_polity_key(applied, "polity_code")) {
    .validate_polity_key_vec(applied$polity_code, "polity_code")
    return(as.character(applied$polity_code))
  }
  terr <- as.character(applied$territory)
  u_terr <- unique(terr)
  u_native <- is.na(u_terr) |
    grepl("^[A-Za-z0-9]+(-[A-Za-z0-9]+)*-[0-9]{4}-[0-9]{4}$", u_terr) |
    u_terr %in% whep::polities$polity_code
  need_bridge <- !u_native[match(terr, u_terr)]
  if (any(need_bridge)) {
    area_int <- .manure_territory_to_area_code(terr[need_bridge])
    resolved <- .ensure_polity_key(
      tibble::tibble(
        area_code = area_int,
        year = as.integer(applied$year[need_bridge])
      ),
      year_col = "year",
      polity_col = "polity_code"
    )
    terr[need_bridge] <- resolved$polity_code
  }
  .validate_polity_key_vec(terr, "polity_code")
  terr
}

# Legacy bridge retained while unowned manure/carbon callers still resolve
# stringified numeric or ISO3 `territory` keys onto integer `area_code`.
.manure_territory_to_area_code <- function(territory) {
  as_int <- suppressWarnings(as.integer(territory))
  still_missing <- is.na(as_int) & !is.na(territory)
  if (any(still_missing)) {
    from_iso3 <- .iso3c_to_area_code(territory[still_missing])
    as_int[still_missing] <- from_iso3
    bridged <- unique(territory[still_missing][!is.na(from_iso3)])
    if (length(bridged) > 0) {
      cli::cli_warn(c(
        "Resolving {.field territory} from an {.field iso3c} literal is
         deprecated.",
        i = "Bridged as {.field iso3c}: {.val {bridged}}. Pass
             {.code as.character(area_code)} instead, the vocabulary the
             manure pipeline itself produces.",
        i = "An {.field iso3c} resolves to the latest reporting
             {.field area_code} without year awareness."
      ))
    }
  }
  unresolved <- unique(territory[is.na(as_int) & !is.na(territory)])
  if (length(unresolved) > 0) {
    cli::cli_abort(c(
      "Could not resolve {.field territory} to an {.field area_code}.",
      i = "Unrecognised value{?s}: {.val {unresolved}}. Expected a
           stringified area_code or a known {.field iso3c} in
           {.code whep::polity_area_crosswalk}."
    ))
  }
  as_int
}

.ni_manure_coords <- function(sub_territory) {
  if (all(is.na(sub_territory))) {
    return(list(
      lon = rep(NA_real_, length(sub_territory)),
      lat = rep(NA_real_, length(sub_territory))
    ))
  }
  u <- unique(sub_territory)
  if (length(u) < length(sub_territory)) {
    parsed <- .parse_cell_id(u)
    idx <- match(sub_territory, u)
    return(list(lon = parsed$lon[idx], lat = parsed$lat[idx]))
  }
  .parse_cell_id(sub_territory)
}

# Grassland's crop is always NA in the manure engine's grain (grazing/
# grassland-spilled manure is not attributed to any single crop): map those
# rows to item_cbs_code 3000L, the grass sentinel used package-wide. Every
# other row whose crop is NA keeps the ordinary NA_integer_ no-specific-item
# sentinel: a Cropland residual (e.g. an over_apply_local remainder) and a
# transport landing (pooled across crop and grass capacity with no crop)
# alike. The is.na(crop) branch is checked before the crosswalk default so a
# missing crop never reaches .ni_crop_to_item_cbs(). A real crop resolves via
# the item_prod crosswalk.
.ni_manure_item_cbs <- function(crop, land_use) {
  resolved <- .ni_crop_to_item_cbs(crop)
  dplyr::case_when(
    land_use == "Grassland" ~ 3000L,
    is.na(crop) ~ NA_integer_,
    .default = resolved
  )
}

# Resolve the manure engine's Cropland `crop` key to an item_cbs_code.
#
# The canonical key is `as.character(item_prod_code)` -- a code, per AGENTS.md's
# "join on codes, never on names": item_prod_code -> item_cbs_code is 1:1 across
# all 310 crosswalk rows, whereas item_prod is not (`Fallow` names two codes)
# and three codes carry no name at all. `.sci_manure_crop_layer()`
# (R/soil_carbon_inputs.R), the only in-package producer of a real gridded crops
# layer, emits codes; before this contract was fixed the nitrogen side resolved
# the same column by name only, so the carbon path's layer aborted here -- every
# one of its 9298 rows for 2010, all 171 crops, 1.383e9 ha (#788).
#
# A crop name is still accepted as a deprecated compatibility bridge, for layers
# hand-built against the old contract, and warns with the condition class
# "whep_crop_key_name_deprecated" -- tests assert on that class rather than on
# the word "deprecated", which dplyr's own lifecycle warnings also carry. Ordering is unambiguous: no
# item_prod name equals a DIFFERENT item_prod_code in the crosswalk (`Fallow` is
# the only name/code collision and both rows are the same item), so trying codes
# first can never steal a name's match.
#
# A non-NA crop that matches neither is a genuine mapping gap, so abort naming
# it rather than emit an NA item_cbs_code indistinguishable from the
# deliberately non-crop-specific deposition/human/SOM rows, mirroring
# .manure_territory_to_area_code()'s treatment of unresolvable territories. An
# NA crop never reaches this abort: .ni_manure_item_cbs() assigns either the
# grass code or the no-specific-item sentinel from land_use.
.ni_crop_to_item_cbs <- function(crop) {
  resolved <- .ni_crop_code_lookup(crop)
  by_name <- is.na(resolved) & !is.na(crop)
  if (any(by_name)) {
    from_name <- .ni_crop_name_lookup(crop[by_name])
    resolved[by_name] <- from_name
    bridged <- unique(crop[by_name][!is.na(from_name)])
    if (length(bridged) > 0) {
      cli::cli_warn(
        c(
          "Resolving the manure {.field crop} key from a crop name is
         deprecated.",
          i = "Bridged by name: {.val {bridged}}. Pass
             {.code as.character(item_prod_code)} instead, the key the carbon
             balance's own crops layer already uses.",
          i = "A name is not a unique key: {.val Fallow} names two
             {.field item_prod_code}s and three codes carry no name."
        ),
        class = "whep_crop_key_name_deprecated"
      )
    }
  }
  unresolved <- unique(crop[is.na(resolved) & !is.na(crop)])
  if (length(unresolved) > 0) {
    cli::cli_abort(c(
      "Could not resolve manure {.field crop} to an {.field item_cbs_code}.",
      i = "Unrecognised value{?s}: {.val {unresolved}}. Expected
           {.code as.character(item_prod_code)} from
           {.code whep::items_prod_full} (a crop name is accepted but
           deprecated)."
    ))
  }
  resolved
}

# item_prod_code -> item_cbs_code, keyed on the stringified code. Rows whose
# item_cbs_code is NA are dropped from the lookup so they fall through to the
# name bridge and then the abort, rather than resolving to a silent NA.
.ni_crop_code_lookup <- function(crop) {
  ip <- as.character(whep::items_prod_full$item_prod_code)
  ic <- .as_integer_quiet(whep::items_prod_full$item_cbs_code)
  ok <- !is.na(ip) & !is.na(ic)
  ip <- ip[ok]
  ic <- ic[ok]
  first <- !duplicated(ip)
  ic[first][match(as.character(crop), ip[first], incomparables = NA)]
}

# Case-folded item_prod name -> item_cbs_code, the deprecated bridge.
.ni_crop_name_lookup <- function(crop) {
  nm <- stringr::str_to_lower(whep::items_prod_full$item_prod)
  ic <- .as_integer_quiet(whep::items_prod_full$item_cbs_code)
  ok <- !is.na(nm) & !is.na(ic)
  nm <- nm[ok]
  ic <- ic[ok]
  first <- !duplicated(nm)
  ic[first][match(stringr::str_to_lower(crop), nm[first], incomparables = NA)]
}

.ni_manure_fert_type <- function(manure_type) {
  valid <- c("Excreta", "Solid", "Liquid")
  mapped <- c("excreta", "manure_solid", "manure_liquid")
  idx <- match(manure_type, valid)
  if (anyNA(idx)) {
    unexpected <- setdiff(unique(manure_type), valid)
    cli::cli_abort(c(
      "Unexpected {.field manure_type} value{?s}: {.val {unexpected}}.",
      i = "Expected one of {.val Excreta}, {.val Solid} or {.val Liquid}."
    ))
  }
  mapped[idx]
}

# ---- 4. Atmospheric deposition (agricultural land support only) -----------

.n_inputs_deposition <- function(data) {
  if (is.null(data$cell_polity)) {
    return(.ni_empty())
  }
  scope <- .ni_deposition_scope(data)
  support <- .ni_land_support(data)
  deposition <- build_n_deposition(
    polity_validity = .ni_polity_validity(data),
    data = list(
      nhx = data$nhx,
      noy = data$noy,
      cell_polity = data$cell_polity
    )
  ) |>
    .ni_ensure_polity() |>
    .ni_deposition_in_scope(scope)
  dplyr::inner_join(
    support,
    deposition,
    by = c("lon", "lat", "polity_code", "year"),
    relationship = "many-to-one"
  ) |>
    dplyr::transmute(
      lon = .data$lon,
      lat = .data$lat,
      polity_code = .data$polity_code,
      item_cbs_code = .data$item_cbs_code,
      year = .data$year,
      fert_type = "deposition",
      n_input_t = .data$deposition_kgn_ha *
        .data$scope_frac *
        .data$area_ha /
        1000,
      # Two independent provenance axes, both needed. The scope is this
      # function's own choice; `method_deposition` is the field's, read off
      # whatever `data$nhx`/`data$noy` declared (#1097). Dropping it here is
      # what made an EMEP-corrected field indistinguishable from raw HaNi
      # from `build_n_inputs()` onward (#1105).
      method_deposition = .data$method_deposition,
      method_deposition_scope = scope
    ) |>
    whep_carry_access(support, deposition)
}

# DA-14, decided 2026-08-06 on the measurement in
# inst/scripts/measure_deposition_categories.R: the ledger takes the WHOLE
# territory. Deposition on inland water and on ice is real flux that drives
# indirect N2O and feeds the eutrophication pathway, so the impact terms have
# to account for it; the terrestrial-only scope would have discarded 0.89 Tg N
# of it. "land" stays selectable, per the repo's multi-method rule, because a
# different purpose may want the terrestrial surface alone.
.ni_deposition_scope <- function(data) {
  scope <- data$deposition_scope %||% "territory"
  if (!rlang::is_string(scope) || !scope %in% c("territory", "land")) {
    cli::cli_abort(c(
      "{.field data$deposition_scope} must be {.val territory} or
       {.val land}.",
      x = "Got {.val {scope}}."
    ))
  }
  scope
}

# Collapse build_n_deposition()'s per-category rows to one row per polycell,
# carrying the whole-cell rate and `scope_frac`, the fraction of that
# polycell's deposited mass the scope covers. Under "territory" the numerator
# and the denominator are the same sum, so `scope_frac` is exactly 1 and every
# ledger value is bit-identical to the pre-C3b one -- which is what makes
# DA-14's "keep whole" decision a no-op on published numbers rather than a
# claim about one.
#
# The filter is explicit and its emptiness is an abort, not a shrug: under
# `.ni_empty()` semantics a filter that matches nothing is indistinguishable
# from an absent input, so a mislabelled category would delete the entire
# deposition term without a word.
.ni_deposition_in_scope <- function(deposition, scope) {
  deposition <- .ni_ensure_polity(deposition)
  if (nrow(deposition) == 0L) {
    return(
      .ni_deposition_scope_cols(deposition) |> whep_carry_access(deposition)
    )
  }
  wanted <- .nd_scope_categories(scope, deposition$method_area_split)
  in_scope <- deposition$area_category %in% wanted
  if (!any(in_scope)) {
    cli::cli_abort(c(
      "No deposition row falls inside scope {.val {scope}}.",
      x = "Filtering {.field area_category} to {.val {wanted}} kept 0 of
           {nrow(deposition)} row{?s}.",
      i = "Present categor{?y/ies}:
           {.val {unique(deposition$area_category)}}."
    ))
  }
  if (any(!is.finite(deposition$deposition_kgn_ha))) {
    n_bad <- sum(!is.finite(deposition$deposition_kgn_ha))
    cli::cli_abort(
      c(
        "{.field deposition_kgn_ha} must be finite on every row.",
        x = "{n_bad} row{?s} carr{?ies/y} missing or non-finite
             {.field deposition_kgn_ha}."
      ),
      class = "whep_n_deposition_rate_invalid"
    )
  }
  dt <- data.table::setDT(list(
    lon = deposition$lon,
    lat = deposition$lat,
    polity_code = deposition$polity_code,
    year = deposition$year,
    method_deposition = deposition$method_deposition,
    deposition_kgn_ha = deposition$deposition_kgn_ha,
    value = data.table::fifelse(in_scope, deposition$deposition_n_t, 0),
    area_ha = deposition$deposition_n_t
  ))
  agg <- dt[,
    .(
      deposition_kgn_ha = max(deposition_kgn_ha),
      min_rate = min(deposition_kgn_ha),
      scope_n_t = sum(value),
      total_n_t = sum(area_ha)
    ),
    by = c("lon", "lat", "polity_code", "year", "method_deposition")
  ]
  agg$rate_spread <- agg$deposition_kgn_ha - agg$min_rate
  agg <- .ni_check_one_rate(.ni_dt_to_tibble(agg))
  agg$scope_frac <- data.table::fifelse(
    agg$total_n_t != 0,
    agg$scope_n_t / agg$total_n_t,
    0
  )
  .ni_deposition_scope_cols(agg) |>
    whep_carry_access(deposition)
}

.ni_deposition_scope_cols <- function(x) {
  if (!rlang::has_name(x, "scope_frac")) {
    x <- dplyr::mutate(x, scope_frac = double())
  }
  dplyr::select(
    x,
    "lon",
    "lat",
    "polity_code",
    "year",
    "deposition_kgn_ha",
    "scope_frac",
    "method_deposition"
  )
}

# AM-5 risk 1, checked where the rate is consumed rather than only where it is
# produced: `deposition_kgn_ha` is a whole-cell mean, so every polity and every
# category row of a cell must carry the same one. If they ever diverge, then
# rate x area recovers the cell's whole mass once per polity and the ledger
# silently multiplies deposition by the number of polities sharing a border.
.ni_check_one_rate <- function(x) {
  non_fin <- !is.finite(x$rate_spread)
  if (rlang::has_name(x, "deposition_kgn_ha")) {
    non_fin <- non_fin | !is.finite(x$deposition_kgn_ha)
  }
  if (any(non_fin)) {
    cli::cli_abort(
      c(
        "{.field deposition_kgn_ha} must be finite on every polycell.",
        x = "{sum(non_fin)} polycell{?s} carr{?ies/y} missing or non-finite
             deposition rates."
      ),
      class = "whep_n_deposition_rate_invalid"
    )
  }
  if (all(x$rate_spread == 0)) {
    return(dplyr::select(x, -"rate_spread"))
  }
  cli::cli_abort(c(
    "{.field deposition_kgn_ha} must be one whole-cell rate per polycell.",
    x = "{sum(x$rate_spread != 0)} polycell{?s} carry more than one rate
         (worst spread {sprintf('%.3g', max(x$rate_spread))})."
  ))
}

# ---- 5. Human N (cell-level, not crop-specific) ---------------------------

.n_inputs_human <- function(data) {
  # Exact-name reads throughout, so no population slot can partially match
  # another `data` entry and hand a string on as a population.
  no_population <- is.null(data[["urban_population"]]) &&
    is.null(data[["total_population"]])
  if (no_population || is.null(data$cropland_ha)) {
    return(.ni_empty())
  }
  human <- build_human_n(
    population_basis = .ni_human_population_basis(data),
    polity_validity = .ni_polity_validity(data),
    method_residual = data[["human_n_method_residual"]] %||% "nearest",
    method_local_residual = data[["human_n_method_local_residual"]] %||%
      "room_cap",
    data = list(
      urban_population = data[["urban_population"]],
      total_population = data[["total_population"]],
      cell_polity = data$cell_polity,
      cropland_ha = data$cropland_ha
    )
  ) |>
    .ni_ensure_polity()
  dplyr::transmute(
    human,
    lon = .data$lon,
    lat = .data$lat,
    polity_code = .data$polity_code,
    item_cbs_code = NA_integer_,
    year = .data$year,
    fert_type = "human",
    n_input_t = .data$human_n_t,
    method_human_population = .data$method_human_population,
    method_human_kgn_cap = .data$method_human_kgn_cap
  ) |>
    whep_carry_access(human)
}

# The human term's population basis, read off `data` like `deposition_scope`
# so build_nitrogen_balance(), which forwards its whole `data` list, selects
# it without an argument of its own. "total" is the default, as it is for
# build_human_n() itself.
.ni_human_population_basis <- function(data) {
  basis <- data[["human_n_population_basis"]] %||% "total"
  if (!rlang::is_string(basis) || !basis %in% c("total", "urban")) {
    cli::cli_abort(c(
      "{.field data$human_n_population_basis} must be {.val total} or
       {.val urban}.",
      x = "Got {.val {basis}}."
    ))
  }
  basis
}

# ---- 6. SOM mineralization (positive son_change_kgn_ha only) -------------

# Simple sentinel approach (not crop-weighted): SOM mineralization is a
# per-land-use flux, not per-crop, in build_carbon_balance() itself, so it
# is assigned the same NA_integer_ "not crop-specific" code as deposition
# and human N rather than area-weight-split across the cell's actual crops.
# Positive cropland mineralization is summed across crop groups per
# (lon, lat, polity_code, year) before .ni_allocate_unattributed() spreads
# it over every crop of the cell, keeping cell-crop N identical while
# avoiding O(n_groups * n_crops) row explosion (whep#1832).
.n_inputs_som <- function(data) {
  if (is.null(data$carbon_balance)) {
    return(.ni_empty())
  }
  cb <- .ni_ensure_polity(data$carbon_balance)
  keep <- (.soc_is_cropland(cb$land_use) %in% TRUE) &
    !is.na(cb$son_change_kgn_ha) &
    cb$son_change_kgn_ha > 0
  if (!any(keep)) {
    return(.ni_empty())
  }
  idx <- which(keep)
  if (!rlang::has_name(cb, "area_ha")) {
    cli::cli_abort(
      "{.field carbon_balance} is missing required column {.field area_ha}.",
      class = "whep_n_inputs_som_invalid"
    )
  }
  son_vals <- cb$son_change_kgn_ha[idx]
  area_vals <- cb$area_ha[idx]
  if (any(!is.finite(son_vals))) {
    cli::cli_abort(
      c(
        "{.field son_change_kgn_ha} in {.field carbon_balance} must be finite.",
        x = "{sum(!is.finite(son_vals))} mineralising cropland row{?s}
             carr{?ies/y} non-finite {.field son_change_kgn_ha}."
      ),
      class = "whep_n_inputs_som_invalid"
    )
  }
  bad_area <- !is.finite(area_vals) | area_vals < 0
  if (any(bad_area)) {
    cli::cli_abort(
      c(
        "{.field area_ha} in {.field carbon_balance} must be finite and
         non-negative on mineralising cropland rows.",
        x = "{sum(bad_area)} row{?s} carr{?ies/y} missing, non-finite or
             negative {.field area_ha}."
      ),
      class = "whep_n_inputs_som_invalid"
    )
  }
  dt <- data.table::setDT(list(
    lon = cb$lon[idx],
    lat = cb$lat[idx],
    polity_code = cb$polity_code[idx],
    year = cb$year[idx],
    value = son_vals * area_vals / 1000
  ))
  agg <- dt[,
    .(n_input_t = sum(value, na.rm = TRUE)),
    by = c("lon", "lat", "polity_code", "year")
  ]
  .ni_dt_to_tibble(agg) |>
    dplyr::mutate(
      item_cbs_code = NA_integer_,
      fert_type = "som_mineralization"
    ) |>
    dplyr::relocate("item_cbs_code", .after = "polity_code") |>
    dplyr::relocate("fert_type", .after = "year") |>
    whep_carry_access(cb)
}

# ---- Allocate non-item agricultural inputs over explicit support ------------

# The support table is materialised once by .ni_resolve_land_support() before
# assembly, so reaching this abort means no support could be built AND none was
# supplied (no cell_polity to place the cells against).
.ni_land_support <- function(data) {
  if (!is.null(data$.ag_land_support_clean)) {
    return(data$.ag_land_support_clean)
  }
  support <- data$ag_land_support
  if (is.null(support)) {
    cli::cli_abort(c(
      "Non-item nitrogen inputs require agricultural land support.",
      i = "Supply {.field data$ag_land_support}, or the
           {.field data$cell_polity} / {.field data$type_cropland} /
           {.field data$crop_allocation} inputs [build_ag_land_support()]
           needs to derive it."
    ))
  }
  support <- .ni_ensure_polity(support)
  .check_columns(
    support,
    c(
      "lon",
      "lat",
      "polity_code",
      "item_cbs_code",
      "year",
      "land_use",
      "area_ha"
    ),
    "ag_land_support"
  )
  raw_lu <- support$land_use
  u_lu <- unique(raw_lu)
  lu <- if (is.character(raw_lu) && all(u_lu %in% c("cropland", "grassland"))) {
    raw_lu
  } else {
    stringr::str_to_lower(raw_lu)
  }
  ic <- if (is.integer(support$item_cbs_code)) {
    support$item_cbs_code
  } else {
    as.integer(support$item_cbs_code)
  }
  invalid_land <- setdiff(unique(lu), c("cropland", "grassland"))
  if (length(invalid_land) > 0L) {
    cli::cli_abort(c(
      "{.field ag_land_support$land_use} is agricultural support only.",
      i = "Unexpected value{?s}: {.val {invalid_land}}."
    ))
  }
  if (any(lu == "grassland" & !is.na(ic) & ic != 3000L)) {
    cli::cli_abort(
      "Grassland support must use {.field item_cbs_code = 3000}."
    )
  }
  area <- support$area_ha
  keep <- is.finite(area) & area > 0 & !is.na(ic)
  if (!any(keep)) {
    return(tibble::tibble(
      lon = support$lon[0L],
      lat = support$lat[0L],
      polity_code = support$polity_code[0L],
      item_cbs_code = integer(),
      year = support$year[0L],
      land_use = character(),
      area_ha = double()
    ))
  }
  cols <- if (all(keep)) {
    list(
      lon = support$lon,
      lat = support$lat,
      polity_code = support$polity_code,
      item_cbs_code = ic,
      year = support$year,
      land_use = lu,
      area_ha = area
    )
  } else {
    idx <- which(keep)
    list(
      lon = support$lon[idx],
      lat = support$lat[idx],
      polity_code = support$polity_code[idx],
      item_cbs_code = ic[idx],
      year = support$year[idx],
      land_use = lu[idx],
      area_ha = area[idx]
    )
  }
  dt <- data.table::setDT(cols)
  agg <- dt[,
    .(area_ha = sum(area_ha)),
    by = c("lon", "lat", "polity_code", "item_cbs_code", "year", "land_use")
  ]
  .ni_dt_to_tibble(agg)
}

# `.source_row` numbers each non-item row so its mass is split across the
# support of its own cell-year, and so the rows the inner join drops -- a
# cell-year with non-item nitrogen but no support at all -- can still be named
# once the residual is known.
#
# No `support_ha > 0` filter: .ni_land_support already drops every non-positive
# and NA support area before summarising, so each group's sum is positive by
# construction and the filter it used to carry could never fire. What actually
# loses mass here is the inner join, and the residual check below is the only
# place that loss surfaces.
.ni_allocate_unattributed <- function(
  inputs,
  data,
  method_unsupported = "abort"
) {
  method <- .ni_unattributed_method(data)
  unattributed <- dplyr::filter(inputs, is.na(.data$item_cbs_code))
  if (nrow(unattributed) == 0L) {
    return(
      inputs |>
        .ni_stamp_unsupported(method_unsupported) |>
        .ni_stamp_unattributed(method)
    )
  }
  .ni_report_unattributed(unattributed, method)
  if (method == "exclude") {
    return(
      inputs |>
        dplyr::filter(!is.na(.data$item_cbs_code)) |>
        .ni_stamp_unsupported(method_unsupported) |>
        .ni_stamp_unattributed(method)
    )
  }
  inputs <- .ni_ensure_polity(inputs)
  support <- .ni_land_support(data)
  spread_over <- .ni_allocation_support(support, method)
  sourced <- unattributed |>
    .ni_ensure_polity() |>
    dplyr::select(-"item_cbs_code") |>
    dplyr::mutate(.source_row = dplyr::row_number())
  allocated <- .ni_spread_over_support(
    sourced,
    spread_over,
    c("lon", "lat", "polity_code", "year")
  )
  # whep#1191: the two policies meet here. `spread_over` is the support
  # `unattributed_method` chose, and the stranded step reuses it, so that
  # choice decides both WHICH rows are stranded (none in a grassland-only cell
  # under "agricultural_area") and WHERE a "reallocate" rescue puts them (the
  # polity-year's cropland plus grassland). A single policy for the whole
  # allocation is deliberate; giving the rescue its own cropland-only support
  # would be a second land definition inside one assembly.
  placement <- .ni_place_stranded(
    allocated,
    sourced,
    spread_over,
    list(unsupported = method_unsupported, unattributed = method)
  )
  if (!.ni_unsupported_allows_loss(method_unsupported)) {
    .ni_check_unallocated(sourced, placement, support, method)
  }
  keep_attr <- inputs[!is.na(inputs$item_cbs_code), , drop = FALSE]
  placed_cols <- intersect(.ni_schema(), names(placement$rows))
  placed_keep <- placement$rows[placed_cols]
  out <- if (nrow(keep_attr) == 0L && nrow(placed_keep) == 0L) {
    dplyr::bind_rows(keep_attr, placed_keep)
  } else {
    .ni_dt_to_tibble(
      data.table::rbindlist(
        list(keep_attr, placed_keep),
        use.names = TRUE,
        fill = TRUE
      )
    )
  }
  out |>
    .ni_stamp_unsupported(method_unsupported) |>
    .ni_stamp_unattributed(method)
}

# Split each source row's nitrogen across the support rows it joins, in
# proportion to their area. `by` is the grain the split happens on: the row's
# own cell-year for the normal path, the row's polity-year when a stranded row
# is reallocated.
.ni_spread_over_support <- function(sourced, cropland, by) {
  overlap <- intersect(
    setdiff(names(sourced), by),
    setdiff(names(cropland), by)
  )
  if (nrow(sourced) == 0L || nrow(cropland) == 0L || length(overlap) > 0L) {
    w_names <- make.unique(c(names(sourced), names(cropland), "..ni_sup_area"))
    w_col <- w_names[[length(w_names)]]
    crop_in <- cropland
    crop_in[[w_col]] <- as.numeric(cropland$area_ha)
    joined <- dplyr::inner_join(
      sourced,
      crop_in,
      by = by,
      relationship = "many-to-many"
    )
    if (nrow(joined) == 0L) {
      joined[[w_col]] <- NULL
      return(joined)
    }
    dt <- data.table::setDT(list(
      .rf_id = joined$.source_row,
      area_ha = joined[[w_col]]
    ))
    tot <- dt[, lapply(.SD, sum), by = ".rf_id", .SDcols = "area_ha"]
    denom <- tot$area_ha[match(joined$.source_row, tot$.rf_id)]
    joined$n_input_t <- joined$n_input_t * joined[[w_col]] / denom
    joined[[w_col]] <- NULL
    return(joined)
  }
  crop_dt <- data.table::setDT(c(
    as.list(cropland[by]),
    list(..nbsp_a = as.numeric(cropland$area_ha))
  ))
  tot <- crop_dt[, lapply(.SD, sum), by = by, .SDcols = "..nbsp_a"]
  d_idx <- tot[crop_dt, on = by, which = TRUE]
  crop_aug <- data.table::setDT(c(
    as.list(cropland),
    list(..nbsp_denom = tot$..nbsp_a[d_idx])
  ))
  src_dt <- data.table::setDT(as.list(sourced))
  joined <- crop_aug[
    src_dt,
    on = by,
    nomatch = NULL,
    allow.cartesian = TRUE
  ]
  if (nrow(joined) == 0L) {
    data.table::set(joined, j = "..nbsp_denom", value = NULL)
    col_ord <- c(names(sourced), setdiff(names(cropland), by))
    data.table::setcolorder(joined, col_ord)
    return(.ni_dt_to_tibble(joined))
  }
  data.table::set(
    joined,
    j = "n_input_t",
    value = joined$n_input_t * joined$area_ha / joined$..nbsp_denom
  )
  data.table::set(joined, j = "..nbsp_denom", value = NULL)
  col_ord <- c(names(sourced), setdiff(names(cropland), by))
  data.table::setcolorder(joined, col_ord)
  .ni_dt_to_tibble(joined)
}

# Which land the non-item nitrogen is spread over. "cropland_area" is the
# historical rule; "agricultural_area" adds the grassland support (CBS 3000).
# This is the support both the normal placement and the stranded-row rescue
# below run on, so one policy governs the whole allocation.
.ni_allocation_support <- function(support, method) {
  if (method == "agricultural_area") {
    return(support)
  }
  dplyr::filter(support, .data$land_use == "cropland")
}

# The assembly-wide policy stamp. Unlike `method_synthetic` (which labels only
# the rows its own term produced) this goes on EVERY row: under "exclude" there
# are no reallocated rows left to carry it, so a subset stamp would make the
# very choice that removed the nitrogen unreadable from the table.
.ni_stamp_unattributed <- function(x, method) {
  x$method_unattributed <- rep(method, nrow(x))
  x
}

# whep#532: nitrogen carrying no crop identity must be attributable, whether it
# is kept or dropped. Naming the streams and the tonnage is the point -- a
# missing-item filter that reports nothing is what let 1.66 Tg of manure N
# leave the gridded surplus unseen.
.ni_report_unattributed <- function(unattributed, method) {
  mass <- signif(sum(unattributed$n_input_t, na.rm = TRUE), 6)
  streams <- .ni_stream_masses(unattributed)
  if (method == "exclude") {
    cli::cli_warn(
      c(
        "!" = "Excluding {mass} t N of nitrogen with no
               {.field item_cbs_code}.",
        i = "By stream: {.val {streams}}.",
        i = "This nitrogen reached agricultural land but no single crop, and
             leaves the balance entirely."
      ),
      class = "whep_n_unattributed_excluded"
    )
    return(invisible(NULL))
  }
  land <- .ni_allocation_land_label(method)
  cli::cli_inform(
    c(
      i = "Spreading {mass} t N with no {.field item_cbs_code} over local
           {land} support.",
      i = "By stream: {.val {streams}}."
    ),
    class = "whep_n_unattributed_allocated"
  )
}

# What happens to non-item nitrogen whose own cell-year carries no support at
# all, returned as the placed rows plus the ids of the SOURCE rows
# they account for -- the pooling below renumbers, so the residual check cannot
# recover that from the rows themselves.
#
# The condition is real, not hypothetical: build_human_n() hands back the
# nitrogen its transport step could not deliver, at the SOURCE cell, and on a
# 2010 global run (urban basis) 1985 of those cells hold no cropland --
# 38,425 t of 4.02 Mt, which took the whole balance down (whep#446). Since
# whep#1171 the human-N builder places that nitrogen itself, under its
# method_residual rule (default "nearest"), so what still reaches this rule
# from human N is the part in a polity with no cropland at all: 70 cells and
# 2,145 t N at 2010 on the total basis (Qatar, Iceland, Samoa).
#
# "abort" (the default) leaves those rows unplaced so .ni_check_unallocated()
# names them and stops: no published number moves, and a real gap stays loud.
# "reallocate" spreads each stranded row over its OWN polity-year's support,
# weighted by area -- mass-conserving, and the same rule
# .n_grid_unmatched() already applies to a polity-crop with no crop-pattern
# cell, so the two gaps in this chain are answered the same way. It still
# aborts for a polity-year with no cropland support ANYWHERE, because then
# there is nothing to spread onto: 51 rows and 834 t N of that same 2010 run.
# "reallocate_drop" is the same placement and then discards that irreducible
# remainder rather than refusing the build over 0.02% of one stream, saying how
# much it cost. "drop" reallocates nothing and discards every stranded row.
.ni_place_stranded <- function(allocated, sourced, spread_over, methods) {
  method <- methods$unsupported
  land <- .ni_allocation_land_label(methods$unattributed)
  stranded <- dplyr::filter(
    sourced,
    !.data$.source_row %in% allocated$.source_row
  )
  if (method == "abort" || nrow(stranded) == 0L) {
    return(list(rows = allocated, placed = allocated$.source_row))
  }
  if (method == "drop") {
    .ni_warn_stranded_dropped(stranded, land)
    return(list(rows = allocated, placed = allocated$.source_row))
  }
  str_dt <- data.table::setDT(list(
    polity_code = stranded$polity_code,
    year = stranded$year
  ))
  sup_u <- unique(data.table::setDT(list(
    polity_code = spread_over$polity_code,
    year = spread_over$year
  )))
  sup_hit <- sup_u[str_dt, on = c("polity_code", "year"), which = TRUE]
  supported <- stranded[!is.na(sup_hit), , drop = FALSE]
  rescued <- .ni_spread_over_support(
    .ni_pool_stranded(supported),
    spread_over,
    c("polity_code", "year")
  )
  .ni_report_reallocated(supported, stranded, method, land)
  rows_out <- if (nrow(rescued) == 0L) {
    allocated
  } else if (nrow(allocated) == 0L) {
    rescued
  } else {
    .ni_dt_to_tibble(
      data.table::rbindlist(
        list(allocated, rescued),
        use.names = TRUE,
        fill = TRUE
      )
    )
  }
  list(
    rows = rows_out,
    placed = c(allocated$.source_row, supported$.source_row)
  )
}

# Sum the stranded rows to one per polity-year and stream before spreading
# them. The allocation is linear in mass, so pooling first puts exactly the
# same nitrogen on exactly the same support rows -- and it is the difference
# between fanning every stranded ROW across its polity's cropland and fanning
# every polity-year-stream. On the 2010 global grid the unpooled form reached
# 37 GB and was killed; pooled, 1985 rows become a few hundred.
#
# `.source_row` is renumbered past the end of the original range, because it
# now groups a pooled split rather than identifying a source row, and a
# collision would make .ni_check_unallocated() read a pooled row as one of the
# source rows it is accounting for.
#
# Excreta keeps its species stamp as a key and its share as the N-weighted
# mean of the pooled rows, so fallback-labelled excreta (collected manure with
# no type split, the excreta that can arrive without a crop item) is still
# priced as applied manure after it is reallocated.
.ni_pool_stranded <- function(stranded) {
  keys <- c(
    "polity_code",
    "year",
    "fert_type",
    "method_recycling_n",
    "method_synthetic",
    "method_crop_components",
    "method_deposition",
    "method_deposition_scope",
    "method_human_population",
    "method_human_kgn_cap",
    "method_manure",
    "method_manure_disposal",
    "method_excreta_species"
  )
  offset <- max(c(0L, stranded$.source_row), na.rm = TRUE)
  stranded <- ensure_columns(
    stranded,
    tibble::tibble(excreta_cpp_share = double())
  )
  present_keys <- intersect(keys, names(stranded))
  out <- .nbsp_summarise_excreta_dt(
    key_list = as.list(stranded[present_keys]),
    by_cols = present_keys,
    n_vec = stranded$n_input_t,
    share_vec = stranded$excreta_cpp_share,
    method_vec = NULL
  )
  res <- out[c(present_keys, "excreta_cpp_share", "n_input_t")]
  res$.source_row <- offset + seq_len(nrow(res))
  res
}

# Say what the placement moved, and -- for "reallocate_drop" -- what no polity
# could carry and is therefore gone.
.ni_report_reallocated <- function(supported, stranded, method, land) {
  cli::cli_inform(c(
    i = "Reallocated {nrow(supported)} non-item nitrogen row{?s}
         ({signif(sum(supported$n_input_t, na.rm = TRUE), 6)} t N) with no
         {land} support in their own cell over their polity's {land} cells."
  ))
  if (method != "reallocate_drop") {
    return(invisible(NULL))
  }
  lost <- dplyr::anti_join(stranded, supported, by = ".source_row")
  if (nrow(lost) > 0L) {
    .ni_warn_stranded_dropped(
      lost,
      land,
      "whose polity has no {land} support"
    )
  }
  invisible(NULL)
}

.ni_warn_stranded_dropped <- function(
  rows,
  land,
  why = "with no {land} support in their own cell"
) {
  why <- cli::format_inline(why)
  cli::cli_warn(c(
    "Dropping {nrow(rows)} non-item nitrogen row{?s}
     ({signif(sum(rows$n_input_t, na.rm = TRUE), 6)} t N) {why}.",
    i = "{.code method_unsupported = \"reallocate\"} refuses instead, so the
         gap has to be answered rather than absorbed."
  ))
}

# Every row carries the rule, so a balance built from these inputs names it.
.ni_stamp_unsupported <- function(x, method) {
  x$method_unsupported <- rep(method, nrow(x))
  x
}

.ni_allocation_land_label <- function(method) {
  if (method == "agricultural_area") "cropland and grassland" else "cropland"
}

# Abort when the cropland support could not carry every non-item tonne, naming
# the streams on both sides of the loss.
#
# Two very different conditions reach this abort and a single pair of totals
# cannot tell them apart. One is the expected territorial-coverage gap of #423:
# deposition, human nitrogen and soil-organic-matter mineralization all have a
# whole-territory extent, cropland support does not, so a cell with no cropland
# has nowhere to put its share. The other is one stream arriving at an
# implausible magnitude -- whep#792 reached this abort with 1,409 Tg N of source
# mass, of which som_mineralization alone was 1,403 Tg against a whole-territory
# deposition of 63 Tg, and the message said only "Source: 1409438267 t N".
# Decomposing both the source and the unallocated residual by fert_type is what
# separates the two, and it costs one summarise on the failure path only. A
# third condition is worth naming outright because it looks like neither: a
# term arriving over more years than the support covers, which is what a marched
# carbon balance handed to a single-year balance does.
.ni_check_unallocated <- function(sourced, placement, support, method) {
  is_placed <- sourced$.source_row %in% placement$placed
  lost <- sourced[
    !is_placed & !is.na(sourced$n_input_t) & sourced$n_input_t != 0,
    ,
    drop = FALSE
  ]
  has_unplaced_mass <- nrow(lost) > 0L
  source_mass <- sum(sourced$n_input_t, na.rm = TRUE)
  placed_source_mass <- sum(sourced$n_input_t[is_placed], na.rm = TRUE)
  allocated_mass <- sum(placement$rows$n_input_t, na.rm = TRUE)
  placed_reconciles <- isTRUE(all.equal(
    placed_source_mass,
    allocated_mass,
    tolerance = 1e-8
  ))
  if (!has_unplaced_mass && placed_reconciles) {
    return(invisible(NULL))
  }
  unallocated_mass <- if (has_unplaced_mass && placed_reconciles) {
    sum(lost$n_input_t, na.rm = TRUE)
  } else {
    source_mass - allocated_mass
  }
  by_source <- .ni_stream_masses(sourced)
  by_lost <- .ni_stream_masses(lost)
  off_span <- sort(setdiff(unique(lost$year), unique(support$year)))
  land <- .ni_allocation_land_label(method)
  cli::cli_abort(
    c(
      "Could not allocate all non-item nitrogen over agricultural support.",
      i = "Source: {source_mass} t N; allocated: {allocated_mass} t N;
           unallocated: {unallocated_mass} t N.",
      i = "Source by stream: {.val {by_source}}.",
      i = "Unallocated by stream: {.val {by_lost}}.",
      i = "{nrow(lost)} source row{?s} sit{?s/} on a cell-year with no {land}
           support, so the allocation join drops them (#423). A
           {.code polity_validity = \"drop\"} support also removes rows whose
           polity did not exist in that year.",
      .ni_off_span_bullet(off_span)
    ),
    class = "whep_n_unallocated_non_item"
  )
}

# The bullet naming years the support does not cover at all, or nothing when
# every unallocated row is inside the support's span. A term arriving over more
# years than the support was built for cannot be diagnosed from a mass total,
# and it is the shape a marched carbon balance takes when it is handed to a
# single-year nitrogen balance unsliced.
.ni_off_span_bullet <- function(off_span) {
  if (length(off_span) == 0L) {
    return(character(0))
  }
  c(
    i = cli::format_inline(
      "{cli::qty(length(off_span))}{length(off_span)} unallocated year{?s}
       {?is/are} outside the support's span entirely: {.val {off_span}}."
    )
  )
}

# One "<fert_type> <mass> t N" label per stream, heaviest first, for the abort
# above. Kept separate so the message body stays readable.
.ni_stream_masses <- function(rows) {
  rows |>
    dplyr::summarise(
      n_input_t = sum(.data$n_input_t, na.rm = TRUE),
      .by = "fert_type"
    ) |>
    dplyr::arrange(dplyr::desc(.data$n_input_t)) |>
    dplyr::mutate(
      label = paste(.data$fert_type, signif(.data$n_input_t, 6), "t N")
    ) |>
    dplyr::pull(.data$label)
}

# ---- 7. Synthetic fertiliser (country total -> crop -> grid) -------------

.n_inputs_synthetic <- function(data) {
  if (is.null(data$primary_prod) || is.null(data$fertilizer)) {
    return(.ni_empty())
  }
  country_totals <- .ni_synthetic_totals_polity(data$fertilizer)
  crop_shares <- .ni_synthetic_shares_polity(
    data$primary_prod,
    data$synthetic_method %||% "coello",
    data$coello_rates
  )
  spatialized <- if (is.null(data$cell_polity)) {
    .ni_synthetic_polity(country_totals, crop_shares, data)
  } else {
    .ni_synthetic_grid(country_totals, crop_shares, data)
  }
  .ni_attach_synthetic_method(spatialized, crop_shares)
}

.ni_synthetic_totals_polity <- function(fertilizer) {
  val_col <- intersect(c("synthetic_n_t", "n_t", "Value"), names(fertilizer))
  if (length(val_col) == 0L) {
    cli::cli_abort(
      "Polity-keyed {.field fertilizer} must carry {.field synthetic_n_t},
       {.field n_t}, or {.field Value}."
    )
  }
  year_col <- if (rlang::has_name(fertilizer, "year")) {
    "year"
  } else if (rlang::has_name(fertilizer, "Year")) {
    "Year"
  } else {
    cli::cli_abort(
      "Polity-keyed {.field fertilizer} must carry {.field year} or
       {.field Year}.",
      class = "whep_n_inputs_missing_year"
    )
  }
  out <- .ni_filter_fertilizer_rows(fertilizer)
  raw_n <- as.numeric(out[[val_col[[1L]]]])
  if (any(is.infinite(raw_n))) {
    cli::cli_abort(
      c(
        "{.field {val_col[[1L]]}} in {.field fertilizer} must be finite.",
        x = "{sum(is.infinite(raw_n))} row{?s} carr{?ies/y} infinite values."
      ),
      class = "whep_n_inputs_nonfinite"
    )
  }
  if (rlang::has_name(out, "Area Code") && !rlang::has_name(out, "area_code")) {
    out <- dplyr::mutate(out, area_code = as.integer(.data[["Area Code"]]))
  }
  out <- dplyr::mutate(out, year = as.integer(.data[[year_col]]))
  if (!.has_populated_polity_key(out, "polity_code")) {
    out <- .ensure_polity_key(
      out,
      year_col = "year",
      polity_col = "polity_code"
    )
  }
  out |>
    dplyr::transmute(
      year = .data$year,
      polity_code = as.character(.data$polity_code),
      n_t = as.numeric(.data[[val_col[[1L]]]])
    ) |>
    dplyr::filter(
      !is.na(.data$polity_code),
      !is.na(.data$n_t),
      .data$n_t >= 0
    ) |>
    dplyr::summarise(
      n_t = sum(.data$n_t, na.rm = TRUE),
      .by = c("year", "polity_code")
    )
}

.ni_filter_fertilizer_rows <- function(fertilizer) {
  out <- fertilizer
  if (rlang::has_name(out, "Element")) {
    check_labels_supplied(
      out,
      "Element",
      "Agricultural Use",
      details = c(i = "Source: the {.val faostat-fertilizer-nutrients} pin.")
    )
    out <- dplyr::filter(out, .data$Element == "Agricultural Use")
  }
  if (rlang::has_name(out, "Item")) {
    check_labels_supplied(
      out,
      "Item",
      "Nutrient nitrogen N (total)",
      details = c(i = "Source: the {.val faostat-fertilizer-nutrients} pin.")
    )
    out <- dplyr::filter(out, .data$Item == "Nutrient nitrogen N (total)")
  }
  out
}

.ni_synthetic_shares_polity <- function(
  primary_prod,
  method = "coello",
  coello_rates = NULL
) {
  method <- rlang::arg_match0(
    method,
    c("coello", "area_share"),
    "synthetic_method"
  )
  attr(primary_prod, ".cb_extracts") <- NULL
  primary_prod <- .ni_ensure_polity(primary_prod)
  if (rlang::has_name(primary_prod, "area_share")) {
    shares <- as.numeric(primary_prod$area_share)
    if (any(is.infinite(shares))) {
      cli::cli_abort(
        c(
          "{.field area_share} in {.field primary_prod} must be finite.",
          x = "{sum(is.infinite(shares))} row{?s} carr{?ies/y} infinite values."
        ),
        class = "whep_n_inputs_nonfinite"
      )
    }
    return(
      primary_prod |>
        dplyr::transmute(
          year = as.integer(.data$year),
          polity_code = as.character(.data$polity_code),
          item_cbs_code = as.integer(.data$item_cbs_code),
          area_share = as.numeric(.data$area_share),
          method_synthetic = if (
            rlang::has_name(primary_prod, "method_synthetic")
          ) {
            .data$method_synthetic
          } else {
            .env$method
          }
        )
    )
  }
  ha <- .ni_crop_area_polity(primary_prod)
  if (method == "area_share") {
    return(
      ha |>
        dplyr::mutate(
          area_share = .data$area_ha / sum(.data$area_ha),
          method_synthetic = "area_share",
          .by = c("year", "polity_code")
        ) |>
        dplyr::select(
          "year",
          "polity_code",
          "item_cbs_code",
          "area_share",
          "method_synthetic"
        )
    )
  }
  rates <- .ni_coello_rates_polity(
    coello_rates %||% whep::coello_synthetic_n,
    unique(ha$year)
  )
  ha |>
    dplyr::left_join(
      rates,
      by = c("year", "polity_code", "item_cbs_code"),
      relationship = "many-to-one"
    ) |>
    .ni_rate_shares_polity()
}

.ni_crop_area_polity <- function(primary_prod) {
  grass <- c(3000L, 3002L, 3003L)
  ha <- primary_prod
  if (!rlang::has_name(ha, "year")) {
    cli::cli_abort(
      "{.field primary_prod} is missing required column {.field year}.",
      class = "whep_n_inputs_missing_year"
    )
  }
  keep <- rep(TRUE, nrow(ha))
  if (rlang::has_name(ha, "unit")) {
    keep <- !is.na(ha$unit) & ha$unit == "ha"
  }
  ic <- if (rlang::has_name(ha, "item_cbs_code")) {
    as.integer(ha$item_cbs_code)
  } else {
    .ni_item_cbs_from_prod(ha$item_prod_code)
  }
  area_col <- if (rlang::has_name(ha, "value")) {
    "value"
  } else if (rlang::has_name(ha, "area_ha")) {
    "area_ha"
  } else {
    cli::cli_abort(
      "{.field primary_prod} must carry {.field value} or {.field area_ha}."
    )
  }
  val <- as.numeric(ha[[area_col]])
  pol <- as.character(ha$polity_code)
  base_keep <- keep & !is.na(pol) & !is.na(ic) & !(ic %in% grass)
  bad_area <- is.infinite(val[base_keep]) | is.nan(val[base_keep])
  if (any(bad_area)) {
    cli::cli_abort(
      c(
        "{.field {area_col}} in {.field primary_prod} must be finite.",
        x = "{sum(bad_area)} crop-area row{?s} carr{?ies/y}
             non-finite values."
      ),
      class = "whep_n_inputs_nonfinite"
    )
  }
  keep <- base_keep & !is.na(val) & val > 0
  if (!any(keep)) {
    return(tibble::tibble(
      year = integer(),
      polity_code = character(),
      item_cbs_code = integer(),
      area_ha = double()
    ))
  }
  dt <- data.table::setDT(list(
    year = as.integer(ha$year[keep]),
    polity_code = pol[keep],
    item_cbs_code = ic[keep],
    area_ha = val[keep]
  ))
  agg <- dt[,
    lapply(.SD, sum, na.rm = TRUE),
    by = c("year", "polity_code", "item_cbs_code"),
    .SDcols = "area_ha"
  ]
  .ni_dt_to_tibble(agg)
}

.ni_coello_rates_polity <- function(rates, years) {
  yrs <- as.integer(years)
  yr_vec <- if (is.integer(rates$year)) {
    rates$year
  } else {
    as.integer(rates$year)
  }
  keep <- yr_vec %in% yrs
  if (!any(keep)) {
    return(tibble::tibble(
      year = integer(),
      polity_code = character(),
      item_cbs_code = integer(),
      kg_n_ha = double()
    ))
  }
  sub <- rates[keep, , drop = FALSE]
  sub$year <- yr_vec[keep]
  sub <- .ni_ensure_polity(sub)
  pol <- as.character(sub$polity_code)
  ok <- !is.na(pol)
  tibble::tibble(
    year = as.integer(sub$year[ok]),
    polity_code = pol[ok],
    item_cbs_code = as.integer(sub$item_cbs_code[ok]),
    kg_n_ha = as.numeric(sub$kg_n_ha[ok])
  )
}

.ni_rate_shares_polity <- function(joined) {
  .nbsp_rate_shares_dt(joined)
}

.nbsp_is_constant_col <- function(v) {
  n <- length(v)
  if (n <= 1L) {
    return(TRUE)
  }
  v1 <- v[[1L]]
  if (is.na(v1)) {
    all(is.na(v))
  } else {
    !anyNA(v) && all(v == v1)
  }
}

.nbsp_summarise_excreta_dt <- function(
  key_list,
  by_cols,
  n_vec,
  share_vec,
  method_vec
) {
  emit_method <- !is.null(method_vec)
  n_rows <- length(n_vec)
  if (n_rows == 0L) {
    out <- tibble::as_tibble(key_list)
    out$n_input_t <- double()
    out$excreta_cpp_share <- double()
    if (emit_method) {
      out$method_excreta_species <- character()
    }
    return(out)
  }
  const_mask <- vapply(
    by_cols,
    \(nm) .nbsp_is_constant_col(key_list[[nm]]),
    logical(1L)
  )
  active_by <- by_cols[!const_mask]
  if (length(active_by) == 0L) {
    active_by <- by_cols[[1L]]
    const_mask[[1L]] <- FALSE
  }
  active_keys <- key_list[active_by]
  const_cols <- by_cols[const_mask]
  n_num <- if (is.double(n_vec)) n_vec else as.numeric(n_vec)
  n_clean <- if (anyNA(n_num)) {
    data.table::fifelse(is.na(n_num), 0, n_num)
  } else {
    n_num
  }
  share_num <- if (is.double(share_vec)) share_vec else as.numeric(share_vec)
  method_chr <- if (!emit_method) {
    NULL
  } else if (is.character(method_vec)) {
    method_vec
  } else {
    as.character(method_vec)
  }
  any_method <- emit_method && !all(is.na(method_chr))
  any_share <- !all(is.na(share_num))
  if (!any_method && !any_share) {
    dt <- data.table::setDT(c(active_keys, list(..nbsp_n = n_clean)))
    agg <- dt[, lapply(.SD, sum), by = active_by, .SDcols = "..nbsp_n"]
    n_g <- nrow(agg)
    out_cols <- vector("list", length(by_cols))
    names(out_cols) <- by_cols
    for (nm in active_by) {
      out_cols[[nm]] <- agg[[nm]]
    }
    for (nm in const_cols) {
      out_cols[[nm]] <- rep(key_list[[nm]][[1L]], n_g)
    }
    out_cols$n_input_t <- agg$..nbsp_n
    out_cols$excreta_cpp_share <- rep(NA_real_, n_g)
    if (emit_method) {
      out_cols$method_excreta_species <- rep(NA_character_, n_g)
    }
    return(tibble::new_tibble(out_cols, nrow = n_g))
  }
  pos <- !is.na(n_num) & n_num > 0
  has_share <- !is.na(share_num)
  sd_list <- list(
    ..nbsp_n = n_clean,
    ..nbsp_pn = data.table::fifelse(pos, n_num, 0),
    ..nbsp_psn = data.table::fifelse(pos & has_share, share_num * n_num, 0),
    ..nbsp_pna = as.integer(pos & !has_share)
  )
  sum_cols <- names(sd_list)
  present <- NULL
  m_levels <- character()
  if (any_method) {
    present <- !is.na(method_chr)
    pos_pres <- present & pos
    pos_unk <- pos_pres & !has_share
    m_levels <- sort(unique(method_chr[present]))
    sd_list$..nbsp_np <- as.integer(present)
    sd_list$..nbsp_npp <- as.integer(pos_pres)
    sd_list$..nbsp_npu <- as.integer(pos_unk)
    sum_cols <- c(sum_cols, "..nbsp_np", "..nbsp_npp", "..nbsp_npu")
  }
  dt <- data.table::setDT(c(active_keys, sd_list))
  sums <- dt[, lapply(.SD, sum), by = active_by, .SDcols = sum_cols]
  n_g <- nrow(sums)
  share_out <- data.table::fifelse(
    sums$..nbsp_pn > 0 & sums$..nbsp_pna == 0L,
    sums$..nbsp_psn / sums$..nbsp_pn,
    NA_real_
  )
  out_cols <- vector("list", length(by_cols))
  names(out_cols) <- by_cols
  for (nm in active_by) {
    out_cols[[nm]] <- sums[[nm]]
  }
  for (nm in const_cols) {
    out_cols[[nm]] <- rep(key_list[[nm]][[1L]], n_g)
  }
  out_cols$n_input_t <- sums$..nbsp_n
  out_cols$excreta_cpp_share <- share_out
  if (emit_method) {
    method_out <- rep(NA_character_, n_g)
    if (any_method) {
      no_n_label <- .excreta_species_methods()[["no_n"]]
      has_pres <- sums$..nbsp_np > 0L
      no_pos <- has_pres & sums$..nbsp_npp == 0L
      method_out[no_pos] <- no_n_label
      need_lbl <- has_pres & !no_pos
      if (any(need_lbl)) {
        if (length(m_levels) == 1L) {
          method_out[need_lbl] <- m_levels[[1L]]
        } else {
          method_out[need_lbl] <- .nbsp_resolve_excreta_methods(
            active_keys = active_keys,
            active_by = active_by,
            sums = sums,
            need_idx = which(need_lbl),
            present = present,
            method_chr = method_chr,
            share_num = share_num,
            n_num = n_num,
            m_levels = m_levels
          )
        }
      }
    }
    out_cols$method_excreta_species <- method_out
  }
  tibble::new_tibble(out_cols, nrow = n_g)
}

.nbsp_resolve_excreta_methods <- function(
  active_keys,
  active_by,
  sums,
  need_idx,
  present,
  method_chr,
  share_num,
  n_num,
  m_levels
) {
  p_idx <- which(present)
  m_sub <- method_chr[p_idx]
  s_sub <- share_num[p_idx]
  n_sub <- n_num[p_idx]
  pos_sub <- !is.na(n_sub) & n_sub > 0
  unk_sub <- pos_sub & is.na(s_sub)
  hi <- length(m_levels) + 1L
  m_code <- match(m_sub, m_levels)
  p_keys <- lapply(active_keys, \(v) v[p_idx])
  p_dt <- data.table::setDT(c(
    p_keys,
    list(
      ..nbsp_ulo = data.table::fifelse(unk_sub, m_code, hi),
      ..nbsp_uhi = data.table::fifelse(unk_sub, m_code, 0L),
      ..nbsp_plo = data.table::fifelse(pos_sub, m_code, hi),
      ..nbsp_phi = data.table::fifelse(pos_sub, m_code, 0L)
    )
  ))
  mins <- p_dt[,
    lapply(.SD, min),
    by = active_by,
    .SDcols = c("..nbsp_ulo", "..nbsp_plo")
  ]
  maxs <- p_dt[,
    lapply(.SD, max),
    by = active_by,
    .SDcols = c("..nbsp_uhi", "..nbsp_phi")
  ]
  sub_sums <- data.table::setDT(as.list(sums)[active_by])[need_idx]
  ord <- mins[sub_sums, on = active_by, which = TRUE]
  ulo <- mins$..nbsp_ulo[ord]
  uhi <- maxs$..nbsp_uhi[ord]
  plo <- mins$..nbsp_plo[ord]
  phi <- maxs$..nbsp_phi[ord]
  use_unk <- sums$..nbsp_npu[need_idx] > 0L
  out <- character(length(need_idx))
  one_unk <- use_unk & (ulo == uhi)
  if (any(one_unk)) {
    out[one_unk] <- m_levels[ulo[one_unk]]
  }
  one_pos <- !use_unk & (plo == phi)
  if (any(one_pos)) {
    out[one_pos] <- m_levels[plo[one_pos]]
  }
  multi <- (use_unk & !one_unk) | (!use_unk & !one_pos)
  if (any(multi)) {
    out[multi] <- .nbsp_multi_excreta_stamp(
      key_list = p_keys,
      by_cols = active_by,
      sums = sub_sums,
      multi_idx = which(multi),
      method_chr = m_sub,
      share_num = s_sub,
      n_num = n_sub
    )
  }
  out
}

.nbsp_multi_excreta_stamp <- function(
  key_list,
  by_cols,
  sums,
  multi_idx,
  method_chr,
  share_num,
  n_num
) {
  sub_keys <- data.table::setDT(as.list(sums)[by_cols])[multi_idx]
  row_keys <- data.table::setDT(key_list)
  hit <- sub_keys[row_keys, on = by_cols, which = TRUE]
  keep <- !is.na(hit)
  by_g <- split(which(keep), hit[keep])
  out <- character(length(multi_idx))
  for (k in names(by_g)) {
    idx <- by_g[[k]]
    out[[as.integer(k)]] <- .excreta_method_stamp(
      method_chr[idx],
      share_num[idx],
      n_num[idx]
    )
  }
  out
}

# method_synthetic is uniform within a (year, polity_code) group (the coello vs
# area_share choice is per country-year), so join it back by (year, polity_code)
# after spatialization, which drops non-key columns.
.ni_attach_synthetic_method <- function(spatialized, crop_shares) {
  lookup <- dplyr::distinct(
    crop_shares,
    .data$year,
    .data$polity_code,
    .data$method_synthetic
  )
  dplyr::left_join(spatialized, lookup, by = c("year", "polity_code"))
}

.ni_synthetic_polity <- function(country_totals, crop_shares, data) {
  spatialize_country_n_to_crops(
    country_totals,
    crop_shares,
    cell_polity = NULL,
    resolution = "polity_crop",
    polity_validity = .ni_polity_validity(data)
  ) |>
    .ni_ensure_polity() |>
    dplyr::transmute(
      lon = NA_real_,
      lat = NA_real_,
      polity_code = .data$polity_code,
      item_cbs_code = .data$item_cbs_code,
      year = .data$year,
      fert_type = "synthetic",
      n_input_t = .data$n_t
    )
}

.ni_synthetic_grid <- function(country_totals, crop_shares, data) {
  spatialize_country_n_to_crops(
    country_totals,
    crop_shares,
    cell_polity = data$cell_polity,
    resolution = "grid",
    polity_validity = .ni_polity_validity(data),
    data = .ni_allocation_data(data)
  ) |>
    .ni_ensure_polity() |>
    dplyr::transmute(
      lon = .data$lon,
      lat = .data$lat,
      polity_code = .data$polity_code,
      item_cbs_code = .data$item_cbs_code,
      year = .data$year,
      fert_type = "synthetic",
      n_input_t = .data$n_t,
      method_crop_components = .data$method_crop_components
    )
}

# ---- Shared helpers --------------------------------------------------------

.ni_empty <- function() {
  tibble::tibble(
    lon = double(),
    lat = double(),
    polity_code = character(),
    item_cbs_code = integer(),
    year = integer(),
    fert_type = character(),
    n_input_t = double(),
    method_recycling_n = character(),
    method_synthetic = character(),
    method_crop_components = character(),
    method_deposition = character(),
    method_deposition_scope = character(),
    method_human_population = character(),
    method_human_kgn_cap = character(),
    method_unsupported = character(),
    method_manure = character(),
    method_manure_disposal = character(),
    excreta_cpp_share = double(),
    method_excreta_species = character()
  )
}

# Toy fixture for a runnable example: a small multi-fert_type slice.
.example_n_inputs <- function() {
  tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~item_cbs_code, ~year, ~fert_type,           ~n_input_t,
    -0.25, -0.25, "ARM-1991-2025", 2511L,          2020L, "bnf",                3.2,
    -0.25, -0.25, "ARM-1991-2025", 2511L,          2020L, "recycling",          5.6,
    -0.25, -0.25, "ARM-1991-2025", 2511L,          2020L, "synthetic",          12.4,
    -0.25, -0.25, "ARM-1991-2025", NA_integer_,    2020L, "deposition",         0.9,
    -0.25, -0.25, "ARM-1991-2025", NA_integer_,    2020L, "human",              4.5,
    -0.25, -0.25, "ARM-1991-2025", NA_integer_,    2020L, "som_mineralization", 1.1,
    -0.25, -0.25, "ARM-1991-2025", 3000L,          2020L, "excreta",            2.3,
    -0.25, -0.25, "ARM-1991-2025", 2511L,          2020L, "manure_solid",       1.8,
    -0.25, -0.25, "ARM-1991-2025", 2511L,          2020L, "manure_liquid",      0.7
  ) |>
    dplyr::mutate(
      method_recycling_n = dplyr::if_else(
        .data$fert_type == "recycling",
        "residue_soil_returned",
        NA_character_
      ),
      method_synthetic = dplyr::if_else(
        .data$fert_type == "synthetic",
        "coello",
        NA_character_
      ),
      method_crop_components = dplyr::if_else(
        .data$fert_type == "synthetic",
        "supplied_targets_covered",
        NA_character_
      ),
      method_deposition = dplyr::if_else(
        .data$fert_type == "deposition",
        "hani",
        NA_character_
      ),
      method_deposition_scope = dplyr::if_else(
        .data$fert_type == "deposition",
        "territory",
        NA_character_
      ),
      method_human_population = dplyr::if_else(
        .data$fert_type == "human",
        "total_population",
        NA_character_
      ),
      method_human_kgn_cap = dplyr::if_else(
        .data$fert_type == "human",
        "kg_n_per_total_inhabitant",
        NA_character_
      ),
      method_unsupported = "abort",
      method_manure = dplyr::if_else(
        .data$fert_type %in% c("excreta", "manure_solid", "manure_liquid"),
        "livestock_intake",
        NA_character_
      ),
      method_manure_disposal = dplyr::if_else(
        .data$fert_type %in% c("excreta", "manure_solid", "manure_liquid"),
        "polity_room",
        NA_character_
      ),
      excreta_cpp_share = dplyr::if_else(
        .data$fert_type == "excreta",
        1,
        NA_real_
      ),
      method_excreta_species = dplyr::if_else(
        .data$fert_type == "excreta",
        "engine_livestock_category",
        NA_character_
      ),
      method_unattributed = "cropland_area"
    ) |>
    .add_reporting_polity_columns()
}
