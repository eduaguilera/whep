# Full nitrogen balance assembler (Module C, Task C7), ported from the balance
# and indicator equations of an earlier regional historical reconstruction.
# Combines the gridded N-input assembly (build_n_inputs(),
# R/n_balance_inputs.R) with the output side (production, residues, grazed
# weeds, soil organic-matter change) and the loss cascade
# (calculate_nh3()/calculate_soil_n2o()/
# calculate_n_leaching()/calculate_indirect_n2o_nh3(), R/n_balance_
# losses.R) into one balance-closing tibble with NUE indicators, an
# N-limitation cap on SOM sequestration and a GWP/CO2e indicator.
#
# The loss cascade (calculate_nh3()/calculate_soil_n2o()/
# calculate_indirect_n2o_nh3()) is run at the (key, fert_type) grain
# directly on build_n_inputs()'s long-format rows, per the task's "build x
# from the assembled N_input_for_N2O_MgN-style rows" instruction, then
# summed back to the balance key (year/polity_code/item_cbs_code, plus
# lon/lat at resolution = "grid"). calculate_n_leaching() instead runs once
# per balance key (n_surplus_t is a balance-level quantity, not a
# per-fert_type one).
#
# "Agro_industry" and "accum_loss"/"Accum_gain_AG_MgN"/"Accum_gain_BG_MgN"
# (perennial-crop standing-biomass N accumulation, input AND output side)
# are documented gaps carried over unchanged from build_n_inputs(): their
# source computations were not available for this task, so they contribute
# zero rather than being fabricated. Both sides are treated consistently
# (neither is silently included while the other is skipped).
#
# fert_type vocabulary bridge: build_n_inputs() emits lowercase snake_case
# fert_type values ("bnf", "recycling", "manure_solid", "manure_liquid",
# "excreta", "deposition", "human", "som_mineralization", "synthetic"), but
# n_balance_losses.R's coefficient tables (fertiliser_n2o_modifiers,
# subsoil_no3_reduction) are keyed on a DIFFERENT Title-case vocabulary
# ("Synthetic", "Solid", "Liquid", "Recycling", "Excreta_cattle_monog",
# "Excreta_other", "SOM", "Human", "Deposition", "BNF") that additionally
# splits excreta by species. build_n_inputs() pools a cell's excreta into one
# row and carries its species mix beside it as `excreta_cpp_share`, the share
# of its N deposited by cattle, poultry and pigs (R/excreta_species_mix.R).
# .nb_loss_fert_type() therefore maps "excreta" to "Excreta", a label for
# excreta whose species are in that share rather than in the label, and
# .nb_loss_rows() carries the share (N-weighted) to the loss rows. The loss
# methods price it there: IPCC 2019 as the EF3PRP,CPP/EF3PRP,SO blend, and
# aguilera as the share-weighted blend of the Excreta_cattle_monog and
# Excreta_other modifiers. Every other term is a direct 1:1 rename.
# N_input_for_N2O_MgN's rows (Excreta, Liquid, Solid, SOM, Synthetic, Human,
# Recycling) are exactly the fert_types that resolve to a real
# fertiliser_n2o_modifiers row; "bnf" and "deposition" are excluded from
# that sum and therefore never reach calculate_soil_n2o()/calculate_nh3()
# here, consistent with the verified N_input_for_N2O_MgN formula.

#' Build the full nitrogen balance: inputs, outputs, losses and NUE.
#'
#' @description
#' Assembles [build_n_inputs()]'s long-format nitrogen inputs into the
#' aggregate `N_input_*` sums, adds the output side (crop production,
#' residue use/burning, grazed weeds, soil organic-matter sequestration),
#' runs the nitrogen-loss cascade ([calculate_nh3()], [calculate_soil_n2o()],
#' [calculate_n_leaching()], [calculate_indirect_n2o_nh3()]), closes the
#' balance (`N_input_full - N_output_full`), applies the N-limitation cap on
#' SOM sequestration, and derives nutrient-use-efficiency (NUE) indicators
#' plus a GWP/CO2e indicator for the nitrous-oxide streams. Ported from the
#' balance and indicator equations of an earlier regional historical
#' reconstruction.
#'
#' @param methods A named list of method choices: `nh3` (forwarded to
#'   [calculate_nh3()], default `"manner"`), `nh3_wind_source` (forwarded to
#'   [calculate_nh3()] as `wind_source`, default `"none"` holding legacy
#'   behaviour; `"lpjml"` opts into joining gridded LPJmL windspeed via
#'   [attach_nh3_windspeed()] at `resolution = "grid"`, using optional
#'   `data$wind` and `data$nh3_wind_options` and stamping `method_windspeed`),
#'   `n2o` (forwarded to
#'   [calculate_soil_n2o()], default `"ipcc2019"`, the IPCC 2019 Tier 1
#'   wet/dry factors of Table 11.1 (Updated) p. 11.13; `"ipcc2019_atl_med"`,
#'   `"aguilera"` and `"ipcc2006"` are selectable), `rice_ef_regime`
#'   (forwarded to [calculate_soil_n2o()], default `"all_flooded"`;
#'   `"irrigated_flooded"` keeps `EF1FR` on irrigated rice and prices rainfed
#'   rice with `EF1`, requiring `water_regime` on rice rows),
#'   `aguilera_excreta` (forwarded to [calculate_soil_n2o()], default
#'   `"species_blend"`; `"excreta_other"` restores the pre-whep#1526
#'   `Excreta_other` modifier mapping for pooled grazing excreta under
#'   `n2o = "aguilera"`), `n2o_indirect`
#'   (forwarded to [calculate_indirect_n2o_nh3()], default `"ipcc2019"`, the
#'   wet/dry EF4 of Table 11.3 (Updated) p. 11.26, or `"ipcc2019_atl_med"`),
#'   `leaching` (forwarded to [calculate_n_leaching()], default
#'   `"meisinger_drainage"`; `"ipcc_fracleach"`, the wet/dry
#'   FracLEACH-(H) of Section 11.2.2.2 p. 11.25 applied to the N added;
#'   `"fracleach_surplus"`, the same fractions on the surplus; or
#'   `"image_gnm"`, the IMAGE-GNM root zone of Beusen et al. 2015,
#'   eqs. 10-14 p. 4052), `leaching_transport`, `leaching_none_class` and
#'   `leaching_initial_pool` (forwarded to [calculate_n_leaching()] as
#'   `transport`, default `"swat_mixing"`, `none_class`, default
#'   `"retention"`, and `initial_pool`, default `"steady_state"`; read only
#'   under `"meisinger_drainage"`, which threads the retained nitrate
#'   through the years of the balance on each key without its year) and
#'   `regime`, how each grid
#'   row is split into a rainfed and an irrigated part (see Details):
#'   `"yield_split"` (default), `"area_split"` or `"none"`, and
#'   `uncovered_ratio`, what to do under `regime = "yield_split"` when a
#'   dual-regime cell-crop-year has no matching ratio in `data$regime_ratio`
#'   (or `ratio_unbounded` is `NA`): `"area_split"` (default, falls back to
#'   the area share and stamps `method_regime_split = "no_ratio"`) or
#'   `"abort"` (aborts with `whep_regime_ratio_uncovered` naming the
#'   uncovered keys; ignored when `regime != "yield_split"`), and
#'   `residue_anchor`, how the regime split's per-part residue and root
#'   re-evaluation prices sugar cane (`156`) and oil palm fruit (`254`):
#'   `"ensemble"` (default, unchanged) or `"cbs_anchored"` (matches the
#'   commodity-balance anchors in [calculate_crop_residues()]; whep#1653;
#'   match this to the anchor used to build `data$npp_n_input` and
#'   `data$residue_destiny_input`, stamped in `method_residue_anchor` when
#'   the regime split runs). The IPCC 2019
#'   wet/dry methods read `moisture_regime` from the driver tables in `data`.
#' @param resolution `"grid"` (default) or `"polity"`, as in
#'   [build_n_inputs()]; `"polity"` sums every term (and re-derives every
#'   indicator) over cells.
#' @inheritParams build_water_balance
#' @param data Named list of pre-loaded upstream inputs. `n_inputs`
#'   ([build_n_inputs()]'s output) is used directly when supplied, else
#'   [build_n_inputs()] is called with this SAME `data` list (so its nested
#'   readers, e.g. `bnf_input`/`npp_n_input`/`livestock_intake`, propagate
#'   through). Also required:
#'   * `npp_n_input`: shared with [build_n_inputs()]'s `"recycling"` term
#'     (see [calculate_npp_carbon_nitrogen()]); used here for `prod_n_t`.
#'   * `ag_land_support`: the [build_ag_land_support()] table, supplying
#'     `area_ha` (the per-hectare boundary denominator) on a physical-land
#'     basis. Derived natively when absent and derivable, and shared with
#'     [build_n_inputs()] so both see one table; when neither supplied nor
#'     derivable, `area_ha` falls back to the harvested area the NPP input
#'     carries.
#'   * `residue_destiny_input`: [calculate_residue_destinies()]'s required
#'     input (`item_prod_code`, `residue_dm_t`, plus whatever the chosen
#'     `residue_destiny_method` needs; the polity's `region_krausmann` and
#'     `region_un_sub` are resolved from `polity_code` when absent), for
#'     `used_residue_n_t`/`bedding_residue_n_t`/`burnt_residue_n_t`.
#'     `residue_destiny_method` selects the method (default
#'     `"recovery_regional"`), `residue_destiny_recovery` its recovery-rate
#'     variant (default `"wirsenius"`, the package default), `residue_bedding`
#'     the bedding rule (default `"wirsenius"`, 12.4% of the recovered cereal
#'     straw) and, under `residue_bedding = "fraction"`,
#'     `residue_bedding_fraction` the share of the recovered non-feed residue
#'     used as bedding (default `0`; see [calculate_residue_destinies()]).
#'     The same arguments split the
#'     residue of `npp_n_input` for the `"recycling"` input of
#'     [build_n_inputs()], which returns to the soil only the residue left on
#'     the field (`recycling_residue_basis`, default
#'     `"residue_soil_returned"`; `"total_residue"` recycles the gross
#'     residue and is recorded in `method_recycling_n`). An `npp_n_input`
#'     that already carries `residue_soil_dm_t` keeps it: the recycling then
#'     uses the caller's destinies while the removal outputs use
#'     `residue_destiny_input` and these arguments, so the
#'     soil-returned and removed residue add up to the gross residue only
#'     when both come from the package's own destiny split.
#'     The bedded straw also comes back as a manure input, through
#'     [build_n_inputs()], read from the same split as
#'     `bedding_residue_n_t`. `residue_feed_share` selects that split's
#'     `feed_share` (default `"wirsenius"`).
#'   * `regime_areas`, `regime_ratio`, `regime_production`, `regime_shares`:
#'     the rainfed/irrigated split's inputs (see Details), each read or built
#'     when absent: the rainfed and irrigated hectares per cell and
#'     production item (`lon`, `lat`, `polity_code`, `item_prod_code`, `year`,
#'     `rainfed_ha`, `irrigated_ha`; built with [build_gridded_landuse()]),
#'     the [build_regime_yield_ratio()] table (built on the NPP rows; pass
#'     the table [build_carbon_inputs()] reads to make both chains apply one
#'     ratio), and the [get_primary_production()] table the yield bounds of
#'     [split_regime_yield()] are pooled from. `regime_shares` replaces all
#'     three with pre-built shares per grid key (`lon`, `lat`, `polity_code`,
#'     `item_cbs_code`, `year`, `irrigated_area_share`,
#'     `irrigated_yield_share`), which carry no production item: the residue
#'     terms then follow the production share.
#'   * `livestock_intake`: shared with [build_n_inputs()]'s manure term;
#'     its `"grass"` `feed_quality` rows drive `grazed_weeds_n_t`.
#'   * `carbon_balance`: shared with [build_n_inputs()]'s `"som_
#'     mineralization"` term; its `son_change_kgn_ha` drives `som_
#'     sequestration_n_t`.
#'   * `n_balance_drivers` and `n_balance_leaching_drivers`: the loss
#'     drivers. At grid resolution each one left `NULL` is built by
#'     [build_n_loss_drivers()] on the split balance's own rows (the IPCC 2019
#'     wet/dry class and the ATL/MED drivers mapped from it; see its table of
#'     which methods it supplies), and `method_drivers` says so. That needs
#'     the rainfed/irrigated split (`methods$regime` other than `"none"`).
#'     The leaching drivers are built for `methods$leaching`; the
#'     Meisinger and IMAGE-GNM ones read the balance's own
#'     `data$carbon_balance`. The MANNER `nh3` methods read drivers it does
#'     not supply and are refused before any input is assembled unless their
#'     table is supplied. At polity resolution both must be supplied.
#'   * `n_loss_driver_inputs`: optional list passed as `data` to
#'     [build_n_loss_drivers()] when it runs (`climate`, `crop_depth`,
#'     `lpjml_years`, `lpjml_grid`, `regime_areas`, `moisture_regime`, and
#'     the leaching layers it lists); the balance's own `country_grid` and
#'     `carbon_balance` are shared with it. `n_loss_driver_methods`: optional
#'     list of its `methods` (`som_source`, `som_factor`, `root_depth`,
#'     `dry_climate`); its `leaching` is always `methods$leaching`.
#'   * `n_balance_drivers`: additional per-`(key, fert_type)` driver
#'     columns [calculate_nh3()]/[calculate_soil_n2o()]/
#'     [calculate_indirect_n2o_nh3()] need beyond `n_input_t`/`fert_type`
#'     (`moisture_regime` for the IPCC 2019 wet/dry methods, `climate` and
#'     `irrig_type` for the ATL/MED ones, plus every MANNER driver column
#'     when `methods$nh3 == "manner"`), joined by the balance key AND
#'     `fert_type` (the Title-case vocabulary of the loss functions:
#'     `"Synthetic"`, `"Solid"`, `"Liquid"`, `"Excreta"`, `"Human"`,
#'     `"Recycling"`, `"SOM"`). The excreta rows' species mix,
#'     `excreta_cpp_share`, comes from [build_n_inputs()], N-weighted over
#'     the rows pooled into each loss row. A second set of
#'     balance-key-only driver columns (`moisture_regime`, `fert_type`,
#'     `climate`, `irrig_cat`, `tillage`, `som_share`, `cn_input`,
#'     `land_use`) for [calculate_n_leaching()] is read from
#'     `n_balance_leaching_drivers`, which must hold at most one row per
#'     balance key (a many-to-one join aborts on duplicate keys rather than
#'     fanning the rows out and misaligning `drainage_mm`). Under
#'     `"meisinger_drainage"` it carries no `fert_type`, which the balance
#'     sets on each input part (see Details), and a `c_input_t` (t C per
#'     year) it carries in place of `cn_input` is divided by the item's
#'     `n_input_full_nosom_t`, summed over the water regimes; a
#'     `c_input_mgc_ha` density is first put on the item's `area_ha`, and a
#'     key with N and no C input takes its item's C:N over the polity, else
#'     over the year, stamped in `method_c_input` (an item with none aborts,
#'     `whep_n_balance_c_input`). Missing required
#'     drivers abort inside the called `calculate_*()` function, naming the
#'     exact column; for the MANNER `nh3` methods the check runs on
#'     `n_balance_drivers` before any input is assembled, because no
#'     function in the package supplies the non-wind MANNER drivers
#'     (`windspeed_ms` can be attached via `methods$nh3_wind_source = "lpjml"`
#'     at grid resolution, reading `data$wind` or [read_lpjml_wind()] with
#'     optional `data$nh3_wind_options`).
#'   * `wind`, `nh3_wind_options`: optional pre-loaded monthly windspeed tibble
#'     matching [read_lpjml_wind()] and options list for
#'     [attach_nh3_windspeed()], forwarded when
#'     `methods$nh3_wind_source = "lpjml"`.
#'   * `drainage_mm`: annual drainage (mm) for [calculate_n_leaching()]'s
#'     `"meisinger_drainage"` (`"image_gnm"` reads `runoff_mm` instead), as
#'     a numeric vector aligned to the balance-key rows, or already present
#'     as a `drainage_mm` column via `n_balance_leaching_drivers`. At grid
#'     resolution the rainfed/irrigated split doubles the rows, so an aligned
#'     vector only fits with `methods$regime = "none"`; otherwise supply
#'     drainage as a column of `n_balance_leaching_drivers`.
#'   * `initial_retained_pool`: optional tibble carrying the end-of-previous-year
#'     retained nitrate pool into `"meisinger_drainage"`, keyed by the balance
#'     key without `year` plus `fert_type` (the shape attached as
#'     `attr(balance, "retained_pool")` by a prior `"meisinger_drainage"`
#'     call) and `retained_profile_n_t` (or `retained_carried_in_n_t`).
#'     Forwarded to [calculate_n_leaching()] so a sequence of single-year calls
#'     matches a single multi-year call. Ignored under other leaching methods.
#' @param gwp 100-year global warming potential standard for N2O, `"ar6"`
#'   (default), `"ar5"` or `"ar4"`, matching [build_crop_soil_n2o_extension()].
#' @param example If `TRUE`, return a small fixture instead of assembling
#'   real data. Defaults to `FALSE`.
#' @param som_seq_allocation How cropland soil organic-matter (SOM)
#'   sequestration from `data$carbon_balance` is keyed onto balance rows
#'   (whep#1983). `"legacy_na"` (default, preserved under Policy 18 until
#'   maintainer review) attaches cropland SOM sequestration onto
#'   `item_cbs_code = NA` cell rows, where `.nb_cap_som()` zeroes it whenever
#'   all N inputs were allocated onto crop rows (emitting a
#'   `whep_som_seq_legacy_na_zeroed` diagnostic message when sequestration is
#'   zeroed on zero-input `NA`-item rows). `"mirror_unattributed"` allocates
#'   positive cropland SOM sequestration onto non-`NA` crop rows using the
#'   same area weights [build_n_inputs()] uses for SOM mineralization
#'   (cropland support under `"cropland_area"`, cropland plus grassland CBS
#'   3000 under `"agricultural_area"`, falling back to cell-level
#'   `item_cbs_code = NA` rows only when a cell has zero support area), so
#'   N-limitation capping evaluates against real crop-row inputs and zero-mass
#'   `NA`-item ghost rows are not created. Recorded in
#'   `method_som_seq_allocation` when `"mirror_unattributed"` is selected.
#' @return A tibble keyed by `year`/`polity_code`/`item_cbs_code` (plus
#'   `lon`/`lat` at `resolution = "grid"`, and `water_regime`, `"rainfed"` or
#'   `"irrigated"`, at grid resolution unless `methods$regime = "none"`) with
#'   `area_ha` (each crop's harvested hectares in the cell, summed over cells
#'   at
#'   `resolution = "polity"`; used downstream to convert tonnes N to a
#'   per-hectare rate), the input aggregates
#'   (`n_input_full_t`, `n_input_full_nosom_t`, `n_input_std_t`,
#'   `n_input_som_t`, `n_input_for_n2o_t`), the output aggregates
#'   (`n_output_residues_t`, `n_output_som_t`, `n_output_useful_t`,
#'   `n_output_std_t`, `n_output_full_t`), the loss terms (`nh3_n_t`,
#'   `n2o_direct_n_t`, `no3_n_t`, `denitrification_n_t`,
#'   `retained_profile_n_t`, `n2o_indirect_no3_n_t`, `n2o_indirect_nh3_n_t`;
#'   `no3_n_t + denitrification_n_t + retained_profile_n_t` is the surplus
#'   plus, under `"meisinger_drainage"`, the nitrate the profile carried in
#'   from the key's previous year, `retained_carried_in_n_t`, and less,
#'   under `"image_gnm"`, the `surface_runoff_n_t` it computes from the
#'   inputs, to at most the surplus; on grassland and natural rows with a
#'   total runoff below 3 mm/yr `"image_gnm"` holds the whole surplus as
#'   inactive N in `retained_profile_n_t` and books its surface runoff beside
#'   it; `"image_gnm"` also reports the eroded
#'   soil N, `erosion_n_t`, which no budget pays for; see
#'   [calculate_n_leaching()]), the (post-cap)
#'   `som_sequestration_n_t`, `n_balance_t`, `surplus_t`, `surplus_share`,
#'   the five NUE ratios (`nue_std`, `nue_residues`, `nue_som`,
#'   `nue_useful`, `nue_full`), `total_gwp_co2e_kg`, and the `method_nh3`/
#'   `method_soil_n2o`/`method_n2o_indirect_nh3`/`method_leaching`
#'   provenance columns (the per-row stamps of the loss functions; a balance
#'   row pooling loss rows priced differently lists them joined by `"|"`,
#'   and a row with no N2O-relevant input, which emits no direct or
#'   NH3-indirect N2O, carries the method chosen suffixed `"_no_loss_row"`,
#'   e.g. `"ipcc2019_no_loss_row"`),
#'   `method_drivers` (`"whep_built"`, `"supplied"` or
#'   `"supplied|whep_built"`), and, when the leaching drivers carry them (as
#'   built ones do), the row's wet/dry `moisture_regime`, how it was obtained
#'   (`method_moisture_regime`) and `climate_fill_km`,
#'   `method_regime`
#'   and `method_regime_split` when the split ran (`"yield_ratio"`;
#'   `"no_ratio"` where a dual-regime cell-crop-year had known production but
#'   no matching yield ratio and fell back to the area share;
#'   `"area_no_production"` where the crop's production could not be
#'   expressed in fresh weight and the area share was used for everything;
#'   `"regime_shares"` for shares supplied as `data$regime_shares`; or
#'   `"no_regime_share"` for a row booked wholly rainfed because the regime
#'   layer does not cover it), and `method_residue_regime`, how the row's
#'   residue terms were split, the rules of its production items joined by
#'   `"|"`: `"part_yield"` (re-evaluated at a rainfed part's yield),
#'   `"part_yield_irrigation_terms"` (re-evaluated at an irrigated part's
#'   yield, with the model's irrigation terms), `"crop_density"` (the item's
#'   per-hectare values on the part's area: no part yield, or
#'   `"area_split"`) or `"yield_share"` (the production share, for shares
#'   supplied without production items), `NA` on a row with no residue
#'   term, and `method_residue_anchor` (`"ensemble"` or `"cbs_anchored"`,
#'   when the regime split ran), plus `method_som_seq_allocation`
#'   (`"mirror_unattributed"` or `"mirror_unattributed_cell_fallback"`,
#'   present when `som_seq_allocation = "mirror_unattributed"`),
#'   `method_windspeed` (present when `methods$nh3_wind_source = "lpjml"` and
#'   `methods$nh3` is a MANNER method), and the
#'   polity columns below. When the
#'   supplied `n_inputs` carry them, the
#'   `method_recycling_n`, `method_synthetic`, `method_deposition`,
#'   `method_deposition_scope`, `method_human_population`,
#'   `method_human_kgn_cap`, `method_unsupported`, `method_manure` and
#'   `method_unattributed` stamps from
#'   [build_n_inputs()] are carried through as well, so a balance names the
#'   input conventions that produced it. Gains
#'   `reporting_polity_out_of_span` when `polity_validity = "flag"`. Under
#'   `methods$leaching = "meisinger_drainage"`, the returned tibble carries a
#'   `retained_pool` attribute holding the end-of-run per-part
#'   `retained_profile_n_t` state keyed by the balance key without `year` and
#'   `fert_type`, ready to pass as `data$initial_retained_pool` into the next
#'   year.
#'
#' @details
#' **Rainfed/irrigated split.** At grid resolution each crop row is split
#' into a rainfed and an irrigated part before the losses are computed, so
#' regime-specific loss drivers can attach. Two shares per row drive it:
#' the irrigated share of the crop's cell area, from the spatialization
#' chain's rainfed/irrigated hectares ([build_gridded_landuse()]), and the
#' irrigated share of its production, from [split_regime_yield()] on the
#' ratio of [build_regime_yield_ratio()]. Synthetic N and production N split
#' by the production share, on the assumption that N availability per unit
#' of yield is the same in both regimes; every other input, the harvested
#' area, grazed weeds and SOM sequestration split by the area share. The
#' residue terms -- the residue and root N returned to soil
#' (`"recycling"`) and the used, bedding and burnt residue N -- are
#' evaluated per part: for each production item of the row, the parts'
#' yields keep its production (`Y_r = Y / (1 + s (R - 1))`, `Y_i = R Y_r`),
#' and each part carries the item's residue and root N per hectare times
#' the response of [calculate_crop_residues()] and [calculate_crop_roots()]
#' from the item's mean yield to the part's yield, in the part's water
#' regime, so the model's irrigation terms (a lower residue ratio for the
#' crop groups that respond, a lower root:shoot ratio) apply to the
#' irrigated part. On the default chains, whose NPP input is built with the
#' polity's `region_hanpp` and without `n_input_kg_ha`, the item's residue
#' and root per hectare are the model's at its mean yield, so each part's
#' are the model's at the part's own yield; with any other NPP input they
#' are the item's own density scaled by the model's response. Residue and
#' root are affine in yield, so a high-yield hectare carries less than its
#' yield share. Summing the two parts
#' reproduces the unsplit balance for every additive column except the
#' residue terms and the totals that contain them, which sum to the parts'
#' evaluation instead: with the irrigation terms, the residue and root N of
#' irrigated land fall. The bedded straw the manure input brings back is
#' the parts' bedding: when the balance builds its own inputs and beds any
#' straw, each production item's bedding is scaled by its factor over the
#' two parts before it reaches the manure engine, so the manure columns,
#' too, differ from an unsplit run by the bedding the irrigation terms take
#' off, and the bedded N that leaves the field is still the bedded N that
#' returns. A non-zero residue term at a key the per-item
#' evaluation does not cover means the balance's inputs and the NPP-N table
#' disagree, and aborts. `"area_split"` uses the area share for everything,
#' residue terms included, and `"none"` returns the unsplit balance.
#' Loss-driver tables without a `water_regime` column apply to both parts.
#'
#' `polity_validity` is forwarded to [build_n_inputs()] -- which forwards it in
#' turn to [build_ag_land_support()], [build_n_deposition()], [build_human_n()]
#' and [spatialize_country_n_to_crops()] -- and then applied to the balance rows
#' themselves, so one choice governs the whole build (whep#727). A
#' `data$n_inputs` table supplied directly is left alone: it was built by its
#' own call with its own choice, and the balance rows derived from it still get
#' this argument's fate at the tail.
#'
#' **Grazing excreta.** The `"excreta"` input is the N grazing animals deposit
#' on pasture, range and paddock, and its N2O is in `n2o_direct_n_t`,
#' `n2o_indirect_nh3_n_t` and `total_gwp_co2e_kg`, as the field loss it is.
#' [calculate_livestock_emissions()] prices the same emission and reports it
#' as `manure_n2o_direct_pasture` and `manure_n2o_indirect_pasture`, and that
#' is the chain WHEP's GHG footprint takes it from. So these balance columns
#' are not to be added to livestock manure N2O: subtract the pasture columns
#' from one of the two first (whep#1524).
#'
#' @section Loss drivers:
#' Which driver columns each loss method reads, and whether
#' [build_n_loss_drivers()] supplies them. At grid resolution that function
#' builds each driver table left `NULL`; at polity resolution both tables must
#' be supplied.
#'
#' |Method|Driver columns|Supplied|Status|
#' |---|---|---|---|
#' |`nh3`: `"ipcc"`|`fert_type`|yes|built|
#' |`nh3`: `"manner"`, `"manner_default"`|MANNER's|no|note 1|
#' |`n2o`: `"ipcc2019"`|`moisture_regime`|yes|built|
#' |`n2o`: `"ipcc2019_atl_med"`|`climate`|yes|built|
#' |`n2o`: `"aguilera"`, `"ipcc2006"`|`climate`, `irrig_type`|yes|built|
#' |`n2o_indirect`: `"ipcc2019"`|`moisture_regime`|yes|built|
#' |`n2o_indirect`: `"ipcc2019_atl_med"`|`climate`, `irrig_type`|yes|built|
#' |`leaching`: `"ipcc_fracleach"`, `"fracleach_surplus"`|`moisture_regime`, `water_regime`|yes|built|
#' |`leaching`: `"meisinger_drainage"`|Meisinger's|yes|built, note 2|
#' |`leaching`: `"image_gnm"`|IMAGE-GNM's|yes|built, note 3|
#'
#' - Note 1: MANNER reads `manner_fertiliser`, `soil_ph`, `rate_kg_ha`,
#'   `rainfall_mm`, `irrigated`, `temp_c`, `temp_c_annual_mean`, `windspeed_ms`,
#'   `technique`, `system`, `incorporation_delay_h` and `species` (see
#'   [calculate_nh3()]). Drivers must be supplied; global drivers planned.
#' - Note 2: Meisinger reads `fert_type`, `climate`, `irrig_cat`, `land_use`,
#'   `cn_input`, `tillage`, `som_share`, `drainage_mm`, `root_depth_cm`
#'   and, by transport, `soil_porosity` (`"swat_mixing"`) or
#'   `soil_field_capacity` (`"burns"`); see [calculate_n_leaching()]. The
#'   builder supplies them from LPJmL, HWSD, FAO-56 and the carbon balance
#'   (see its Leaching drivers section).
#' - Note 3: IMAGE-GNM reads `runoff_mm` (the year's total runoff, LPJmL
#'   `mrunoff.nc`), `surface_runoff_fraction`,
#'   `slope_m_per_km` (both from [read_image_gnm_runoff()]), `land_use`,
#'   `temp_c_annual_mean`, `soil_field_capacity`, `soil_wilting_point`,
#'   `soil_texture_class`, `soil_drainage_class` and
#'   `soil_organic_carbon_pct`, plus the balance's own `n_input_std_t`,
#'   `nh3_n_t` and `area_ha`; see [calculate_n_leaching()]. The builder
#'   supplies them, as for note 2.
#'
#' [build_nitrogen_balance()] refuses a method of note 1 before assembling
#' any input unless its driver table is supplied.
#'
#' **Meisinger per input part.** Under `"meisinger_drainage"` each balance
#' key's surplus is split over the inputs of `n_input_full_t` (biological
#' fixation, excreta, liquid and solid manure, synthetic fertiliser, human N,
#' deposition and soil organic matter mineralisation) in proportion to their
#' N, `n_surplus_t * N_f / n_input_full_t`, and each part is leached on its
#' own Meisinger rows (Synthetic or Manure topsoil denitrification, its own
#' subsoil reduction), as the regional reconstruction this cascade is ported
#' from does (its surplus share is surplus over the full input, recycled
#' residues excluded). Each part carries its own retained nitrate from year
#' to year, on the key and the part's `fert_type`, and the parts' flows sum to
#' the key, so `no3_n_t + denitrification_n_t + retained_profile_n_t` equals
#' the surplus plus `retained_carried_in_n_t` on every key. A key with no
#' input carries no surplus and is stamped `meisinger_drainage_no_input`.
#'
#' @inheritSection whep_polity_columns Polity columns
#' @export
#' @examples
#' build_nitrogen_balance(example = TRUE)
build_nitrogen_balance <- function(
  methods = list(
    nh3 = "manner",
    n2o = "ipcc2019",
    n2o_indirect = "ipcc2019",
    leaching = "meisinger_drainage"
  ),
  resolution = c("grid", "polity"),
  polity_validity = c("keep", "flag", "drop"),
  data = list(),
  gwp = c("ar6", "ar5", "ar4"),
  example = FALSE,
  som_seq_allocation = c("legacy_na", "mirror_unattributed")
) {
  resolution <- rlang::arg_match(resolution)
  polity_validity <- rlang::arg_match(polity_validity)
  gwp <- rlang::arg_match(gwp)
  som_seq_allocation <- rlang::arg_match(som_seq_allocation)
  if (isTRUE(example)) {
    return(.resolve_polity_validity(
      .example_nitrogen_balance(),
      polity_validity
    ))
  }
  m <- .nb_methods(methods)
  if (
    m$nh3_wind_source == "lpjml" && m$nh3 != "ipcc" && resolution == "polity"
  ) {
    cli::cli_abort(
      c(
        "{.code methods$nh3_wind_source = \"lpjml\"} requires \\
         {.code resolution = \"grid\"}.",
        i = "LPJmL windspeed joins on gridded {.field (lon, lat, year)} cells; \\
             supply {.field windspeed_ms} on {.code data$n_balance_drivers} \\
             at polity resolution."
      ),
      class = "whep_error_nh3_wind_resolution"
    )
  }
  .nh3_check_drivers_supplied(
    m$nh3,
    data$n_balance_drivers,
    "data$n_balance_drivers",
    wind_source = m$nh3_wind_source
  )
  .nb_check_driver_sources(data, m, resolution)
  # Compute calculate_npp_carbon_nitrogen() once and cache it on data, so
  # build_n_inputs()'s "recycling" term and this function's own prod_n_t
  # term (both calling .n_balance_npp()) share one result instead of each
  # re-running the full NPP-N pipeline.
  data$.npp_cache <- .n_balance_npp(data)
  # Materialise the agricultural land support once here so this function's
  # area_ha denominator and build_n_inputs()'s non-item allocation share ONE
  # table: derived twice they could disagree, and area_ha would silently fall
  # back to harvested area even though physical support was available.
  data$.polity_validity <- polity_validity
  data$ag_land_support <- .ni_resolve_land_support(data, years = NULL)
  key <- .nb_key(resolution)
  data <- .nb_attach_regime_layer(
    data,
    key,
    resolution,
    m$regime,
    uncovered_ratio = m$uncovered_ratio,
    residue_anchor = m$residue_anchor
  )
  n_inputs <- (data$n_inputs %||%
    build_n_inputs(
      resolution = resolution,
      polity_validity = polity_validity,
      data = data
    )) |>
    .human_upgrade_legacy_inputs()
  entered <- .nb_enter_balance_data(n_inputs, data)
  n_inputs <- entered$n_inputs
  data <- entered$data
  data <- .human_upgrade_legacy_drivers(data)
  .nb_validate_input_grain(n_inputs, resolution)

  split <- .nb_split_balance(
    n_inputs,
    data,
    key,
    resolution,
    m$regime,
    uncovered_ratio = m$uncovered_ratio,
    residue_anchor = m$residue_anchor,
    som_seq_allocation = som_seq_allocation
  )
  drivers <- .nb_resolve_drivers(data, split, m)
  data[names(drivers$tables)] <- drivers$tables
  pass1 <- split$x |>
    .nb_losses(split$n_inputs, split$key, m, data) |>
    .nb_indicators_pass1()
  capped <- .nb_cap_som(pass1)
  .nbs_inform_legacy_zeroed(pass1, capped, som_seq_allocation)
  pass2 <- capped |>
    .nb_indicators_pass2(m, data, split$key, gwp)
  retained_pool <- attr(pass2, "retained_pool")
  out <- pass2 |>
    dplyr::mutate(method_drivers = drivers$stamp) |>
    .nb_finalise() |>
    .nb_exit_polity(entered) |>
    .balance_polity_tail(polity_validity)
  out <- whep_carry_access(out, n_inputs, data)
  if (!is.null(retained_pool)) {
    attr(out, "retained_pool") <- .nb_exit_retained_pool(
      retained_pool,
      entered
    ) |>
      whep_carry_access(n_inputs, data)
  }
  out
}

.nb_as_tibble <- function(x) {
  if (
    inherits(x, "tbl_df") &&
      !inherits(x, "data.table") &&
      is.null(attr(x, ".internal.selfref", exact = TRUE))
  ) {
    return(x)
  }
  tibble::new_tibble(.subset(x, seq_along(x)), nrow = nrow(x)) |>
    whep_carry_access(x)
}

.nb_append_stamp <- function(mc, suffix) {
  dplyr::if_else(
    is.na(mc) | !nzchar(mc),
    suffix,
    paste0(mc, ";", suffix)
  )
}

.nb_check_nonneg_area <- function(cb) {
  area <- as.double(cb$area_ha)
  neg <- !is.na(area) & area < 0
  if (any(neg)) {
    cli::cli_abort(
      "{sum(neg)} {.arg carbon_balance} row{?s} carry negative \\
       {.field area_ha}.",
      class = "whep_n_balance_negative_area"
    )
  }
  invisible(cb)
}

# Boundary-1 entry normaliser for build_nitrogen_balance(): converts `n_inputs`
# and all year-keyed tables in `data` onto `polity_code` once at entry, while
# recording the `(year, polity_code) -> area_code` boundary map for legacy
# callers so the balance pipeline runs strictly on `polity_code`.
.nb_has_geo_key <- function(df) {
  is.data.frame(df) &&
    rlang::has_name(df, "year") &&
    any(rlang::has_name(
      df,
      c("polity_code", "reporting_polity_code", "area_code")
    ))
}

.nb_enter_balance_data <- function(n_inputs, data) {
  inp <- if (.nb_has_geo_key(n_inputs)) {
    .nb_enter_polity(n_inputs)
  } else {
    list(data = n_inputs, legacy = FALSE, map = NULL)
  }
  slots <- c(
    "ag_land_support",
    ".npp_cache",
    "npp_n_input",
    "regime_areas",
    "regime_shares",
    "carbon_balance",
    "residue_destiny_input",
    "n_balance_drivers",
    "n_balance_leaching_drivers",
    "soil_moisture",
    "moisture_regime",
    "carbon_inputs",
    "crop_production",
    "primary_prod"
  )
  entered_slots <- purrr::map(
    rlang::set_names(slots),
    \(nm) if (.nb_has_geo_key(data[[nm]])) .nb_enter_polity(data[[nm]])
  ) |>
    purrr::compact()
  data[names(entered_slots)] <- purrr::map(entered_slots, "data")
  slot_maps <- if (isTRUE(inp$legacy)) {
    purrr::map(entered_slots, "map")
  } else {
    list()
  }
  intake_map <- if (isTRUE(inp$legacy)) {
    .nb_intake_legacy_map(data$livestock_intake)
  }
  merged_map <- do.call(
    .nb_merge_polity_maps,
    c(list(inp$map, intake_map), slot_maps)
  )
  yrs <- if (is.data.frame(inp$data) && rlang::has_name(inp$data, "year")) {
    inp$data$year
  }
  ref_year <- if (!is.null(yrs) && any(!is.na(yrs))) {
    as.integer(min(yrs, na.rm = TRUE))
  } else {
    NA_integer_
  }
  pool_entered <- .nb_enter_initial_pool(
    data$initial_retained_pool,
    ref_year,
    merged_map
  )
  data$initial_retained_pool <- pool_entered$pool
  list(
    n_inputs = inp$data,
    data = data,
    legacy = isTRUE(inp$legacy),
    map = .nb_merge_polity_maps(merged_map, pool_entered$map)
  )
}

.nb_enter_initial_pool <- function(pool, ref_year, map) {
  if (!is.data.frame(pool)) {
    return(list(pool = pool, map = NULL))
  }
  pool <- .nb_as_tibble(pool)
  if (
    !rlang::has_name(pool, "area_code") ||
      rlang::has_name(pool, "polity_code")
  ) {
    return(list(pool = pool, map = NULL))
  }
  areas <- pool$area_code
  polities <- rep(NA_character_, length(areas))
  if (is.data.frame(map) && nrow(map) > 0L) {
    ord <- order(map$year, map$polity_code, na.last = TRUE)
    map_ord <- map[ord, , drop = FALSE]
    polities <- map_ord$polity_code[match(areas, map_ord$area_code)]
  }
  extra_map <- NULL
  miss <- is.na(polities) & !is.na(areas)
  if (any(miss)) {
    u_areas <- unique(areas[miss])
    if (!is.na(ref_year)) {
      resolved <- tibble::tibble(
        year = as.integer(ref_year),
        area_code = u_areas
      ) |>
        .nb_enter_polity(legacy = TRUE)
      extra_map <- resolved$map
    } else {
      extra_map <- tibble::tibble(
        year = rep(NA_integer_, length(u_areas)),
        polity_code = paste0(".whep_unmapped_area_", u_areas),
        area_code = u_areas
      )
    }
    polities[miss] <- extra_map$polity_code[match(
      areas[miss],
      extra_map$area_code
    )]
  }
  pos <- match("area_code", names(pool))
  out <- pool
  out$polity_code <- polities
  out <- dplyr::select(out, -"area_code") |>
    .nb_relocate_pos("polity_code", pos) |>
    whep_carry_access(pool)
  list(pool = out, map = extra_map)
}

.nb_intake_legacy_map <- function(intake) {
  if (
    !is.data.frame(intake) || !all(c("territory", "year") %in% names(intake))
  ) {
    return(NULL)
  }
  terr <- as.character(intake$territory)
  is_num <- !is.na(terr) & grepl("^[0-9]+$", trimws(terr))
  if (!any(is_num)) {
    return(NULL)
  }
  tibble::tibble(
    year = as.integer(intake$year[is_num]),
    area_code = as.integer(terr[is_num])
  ) |>
    dplyr::distinct(.data$year, .data$area_code) |>
    .nb_enter_polity(legacy = TRUE) |>
    purrr::pluck("map")
}

# ---- Private helpers: loss drivers ----------------------------------------

# The two driver tables the loss cascade joins.
.nb_driver_tables <- function() {
  c("n_balance_drivers", "n_balance_leaching_drivers")
}

.nb_drivers_to_build <- function(data) {
  .nb_driver_tables()[purrr::map_lgl(
    .nb_driver_tables(),
    \(name) is.null(data[[name]])
  )]
}

# Refused before any input is assembled: drivers the balance would have to
# build but cannot. build_n_loss_drivers() works on the grid key per water
# regime, and supplies no Meisinger driver yet.
.nb_check_driver_sources <- function(data, m, resolution) {
  absent <- .nb_drivers_to_build(data)
  if (length(absent) == 0L) {
    return(invisible(NULL))
  }
  if (resolution == "polity") {
    cli::cli_abort(
      c(
        "A polity balance needs its loss drivers supplied:
         {.code data${absent}} {?is/are} missing.",
        i = "{.fn build_n_loss_drivers} builds them on the grid key only.
             Build the balance at grid resolution, or supply driver tables
             keyed by {.field polity_code}, {.field item_cbs_code} and
             {.field year}."
      ),
      class = "whep_n_loss_drivers_polity"
    )
  }
  if (m$regime == "none") {
    cli::cli_abort(
      c(
        "WHEP-built loss drivers are per water regime, and
         {.code methods$regime = \"none\"} leaves the rows unsplit.",
        i = "Use {.val yield_split} or {.val area_split}, or supply
             {.code data${absent}}."
      ),
      class = "whep_n_loss_drivers_regime"
    )
  }
  invisible(NULL)
}

# Builds the driver tables the caller did not supply, from the split
# balance's own keys, and says where the drivers came from: "whep_built",
# "supplied", or "supplied|whep_built" when one table was supplied and the
# other built. The builder reads `data$n_loss_driver_inputs` and shares the
# balance's cell support (`country_grid`).
.nb_resolve_drivers <- function(data, split, m) {
  absent <- .nb_drivers_to_build(data)
  if (length(absent) == 0L) {
    return(list(tables = list(), stamp = "supplied"))
  }
  inputs <- data$n_loss_driver_inputs %||% list()
  inputs$country_grid <- inputs$country_grid %||% data$country_grid
  inputs$carbon_balance <- inputs$carbon_balance %||% data$carbon_balance
  driver_methods <- utils::modifyList(
    as.list(data$n_loss_driver_methods),
    list(leaching = m$leaching)
  )
  tables <- build_n_loss_drivers(
    .nb_driver_rows(split),
    data = inputs,
    methods = driver_methods
  )
  stamp <- if (length(absent) == length(.nb_driver_tables())) {
    "whep_built"
  } else {
    "supplied|whep_built"
  }
  list(tables = tables[absent], stamp = stamp)
}

# The balance keys the drivers must cover: every balance row (for leaching)
# and, with its loss fert_type, every loss row .nb_loss_rows() forms. Each
# carries its N, which build_n_loss_drivers() needs to tell an irrigated row
# without irrigated land of its item from one that carries no irrigated N.
.nb_driver_rows <- function(split) {
  key <- split$key
  loss <- split$n_inputs |>
    dplyr::filter(.data$fert_type %in% .nb_n2o_fert_types()) |>
    .nb_sum_by("n_input_t", c(key, "fert_type"), na_rm = TRUE) |>
    dplyr::mutate(fert_type = .nb_loss_fert_type(.data$fert_type))
  key_n <- .nb_sum_by(split$n_inputs, "n_input_t", key, na_rm = TRUE)
  # A balance key with no input row in build_n_inputs()' own ledger (one
  # that only an output term opened) received no input N: a structural zero.
  balance <- split$x |>
    dplyr::distinct(dplyr::pick(dplyr::all_of(key))) |>
    dplyr::left_join(key_n, by = key, relationship = "one-to-one") |>
    dplyr::mutate(
      n_input_t = dplyr::coalesce(.data$n_input_t, 0),
      fert_type = NA_character_
    )
  dplyr::bind_rows(loss, balance)
}

# ---- Private helpers: method validation ----------------------------------

.nb_methods <- function(methods) {
  if (is.null(methods)) {
    methods <- list()
  }
  if (!is.list(methods)) {
    cli::cli_abort(
      "{.arg methods} must be a named list, not \\
       {.obj_type_friendly {methods}}.",
      class = "whep_n_balance_methods"
    )
  }
  if (length(methods) > 0L) {
    nms <- names(methods)
    if (is.null(nms) || anyNA(nms) || any(!nzchar(nms))) {
      cli::cli_abort(
        "Every element of {.arg methods} must be named.",
        class = "whep_n_balance_methods"
      )
    }
    if (anyDuplicated(nms) > 0L) {
      dups <- unique(nms[duplicated(nms)])
      cli::cli_abort(
        "Duplicate {.arg methods} {cli::qty(length(dups))}name{?s}: \\
         {.val {dups}}.",
        class = "whep_n_balance_methods"
      )
    }
  }
  valid_names <- c(
    "nh3",
    "nh3_wind_source",
    "n2o",
    "rice_ef_regime",
    "aguilera_excreta",
    "n2o_indirect",
    "leaching",
    "leaching_transport",
    "leaching_none_class",
    "leaching_initial_pool",
    "regime",
    "uncovered_ratio",
    "residue_anchor"
  )
  unknown <- setdiff(names(methods), valid_names)
  if (length(unknown) > 0L) {
    # qty() pinned: the marker sat ahead of both interpolations, so cli had to
    # defer it to post-processing, which refuses a message carrying more than
    # one candidate quantity -- every unknown name aborted with "Multiple
    # quantities for pluralization" instead of naming the name (#621).
    cli::cli_abort(
      "Unknown {.arg methods} {cli::qty(length(unknown))}name{?s}: \\
       {.val {unknown}}. Use {.val {valid_names}}."
    )
  }
  # [[ ]], not $: `$` partial-matches on a list, so methods$n2o read
  # n2o_indirect's value whenever n2o itself was not given.
  nh3 <- methods[["nh3"]] %||% "manner"
  nh3_wind_source <- methods[["nh3_wind_source"]] %||% "none"
  n2o <- methods[["n2o"]] %||% "ipcc2019"
  rice_ef_regime <- methods[["rice_ef_regime"]] %||% "all_flooded"
  aguilera_excreta <- methods[["aguilera_excreta"]] %||% "species_blend"
  n2o_indirect <- methods[["n2o_indirect"]] %||% "ipcc2019"
  leaching <- methods[["leaching"]] %||% "meisinger_drainage"
  transport <- methods[["leaching_transport"]] %||% "swat_mixing"
  none_class <- methods[["leaching_none_class"]] %||% "retention"
  initial_pool <- methods[["leaching_initial_pool"]] %||% "steady_state"
  regime <- methods[["regime"]] %||% "yield_split"
  uncovered_ratio <- methods[["uncovered_ratio"]] %||% "area_split"
  residue_anchor <- methods[["residue_anchor"]] %||% "ensemble"
  list(
    nh3 = rlang::arg_match(nh3, c("manner", "ipcc", "manner_default")),
    nh3_wind_source = rlang::arg_match(nh3_wind_source, c("none", "lpjml")),
    n2o = rlang::arg_match(
      n2o,
      c("ipcc2019", "ipcc2019_atl_med", "aguilera", "ipcc2006")
    ),
    rice_ef_regime = rlang::arg_match(
      rice_ef_regime,
      c("all_flooded", "irrigated_flooded")
    ),
    aguilera_excreta = rlang::arg_match(
      aguilera_excreta,
      c("species_blend", "excreta_other")
    ),
    n2o_indirect = rlang::arg_match(
      n2o_indirect,
      c("ipcc2019", "ipcc2019_atl_med")
    ),
    leaching = rlang::arg_match(
      leaching,
      c(
        "meisinger_drainage",
        "ipcc_fracleach",
        "fracleach_surplus",
        "image_gnm"
      )
    ),
    leaching_transport = rlang::arg_match(
      transport,
      c("swat_mixing", "swat_uniform", "burns", "unlimited")
    ),
    leaching_none_class = rlang::arg_match(
      none_class,
      c("retention", "waterlogged")
    ),
    leaching_initial_pool = rlang::arg_match(
      initial_pool,
      c("steady_state", "zero")
    ),
    regime = rlang::arg_match(
      regime,
      c("yield_split", "area_split", "none")
    ),
    uncovered_ratio = rlang::arg_match(
      uncovered_ratio,
      c("area_split", "abort")
    ),
    residue_anchor = rlang::arg_match(
      residue_anchor,
      c("ensemble", "cbs_anchored")
    )
  )
}

.nb_key <- function(resolution) {
  if (resolution == "grid") {
    c("lon", "lat", "polity_code", "item_cbs_code", "year")
  } else {
    c("polity_code", "item_cbs_code", "year")
  }
}

# ---- Step 1: input aggregates ---------------------------------------------

# The four N_input_* sums, as in the source implementation. "recycling" is
# deliberately excluded (it feeds the residue OUTPUT terms, not an input
# sum) and n_input_for_n2o_t is a separate sum that DOES include it, as the
# source's N2O input sum does.
.nb_inputs <- function(n_inputs, key) {
  grp <- .nb_group_index(n_inputs, key)
  wide <- .nb_pivot_inputs(n_inputs, grp) |>
    .nb_ensure_fert_cols()
  out <- .nb_input_totals(wide) |>
    whep_carry_access(n_inputs)
  method_cols <- intersect(.nb_input_method_cols(), names(n_inputs))
  if (length(method_cols) == 0L) {
    return(out)
  }
  stamps <- .nb_stamp_cols(n_inputs, method_cols, grp)
  tibble::new_tibble(c(as.list(out), stamps), nrow = grp$n) |>
    whep_carry_access(n_inputs)
}

.nb_pivot_inputs <- function(n_inputs, grp) {
  n_groups <- grp$n
  if (n_groups == 0L) {
    return(whep_carry_access(grp$keys, n_inputs))
  }
  ft <- as.character(n_inputs$fert_type)
  valid <- names(.nb_fert_type_map)
  bad_ft <- is.na(ft) | !(ft %in% valid)
  if (any(bad_ft)) {
    bad_vals <- unique(ft[bad_ft])
    cli::cli_abort(
      c(
        "Unknown or missing {.field fert_type} in {.arg n_inputs}: \\
         {.val {bad_vals}}.",
        i = "Expected one of {.val {valid}}."
      ),
      class = "whep_n_balance_fert_type"
    )
  }
  vals <- as.double(n_inputs$n_input_t)
  if (any(!is.na(vals) & vals < 0)) {
    cli::cli_abort(
      "Negative nitrogen input in {.arg n_inputs}: all {.field n_input_t} \\
       values must be non-negative.",
      class = "whep_n_balance_negative_input"
    )
  }
  ft_levels <- unique(ft)
  dt <- data.table::setDT(list(
    .nb_gid = grp$gid,
    .nb_ft = match(ft, ft_levels),
    .nb_val = vals
  ))
  summed <- dt[,
    lapply(.SD, sum, na.rm = TRUE),
    by = c(".nb_gid", ".nb_ft"),
    .SDcols = ".nb_val"
  ]
  s_gid <- summed[[".nb_gid"]]
  s_ft <- summed[[".nb_ft"]]
  s_val <- summed[[".nb_val"]]
  by_ft <- split(
    seq_along(s_ft),
    factor(s_ft, levels = seq_along(ft_levels))
  )
  wide_cols <- lapply(seq_along(ft_levels), \(k) {
    vec <- numeric(n_groups)
    idx <- by_ft[[k]]
    vec[s_gid[idx]] <- s_val[idx]
    vec
  }) |>
    rlang::set_names(ft_levels)
  tibble::new_tibble(c(as.list(grp$keys), wide_cols), nrow = n_groups) |>
    whep_carry_access(n_inputs)
}

# The input aggregates, recomputed from the per-fert_type columns wherever
# those change (after the rainfed/irrigated split, which weights synthetic
# N differently from the other inputs).
.nb_input_totals <- function(wide) {
  out <- .nb_as_tibble(wide)
  base_no_dep <- out$bnf +
    out$excreta +
    out$manure_liquid +
    out$manure_solid +
    out$synthetic +
    out$human
  nosom <- base_no_dep + out$deposition
  out$n_input_full_t <- nosom + out$som_mineralization
  out$n_input_full_nosom_t <- nosom
  out$n_input_std_t <- nosom
  out$n_input_som_t <- base_no_dep + out$som_mineralization
  out$n_input_for_n2o_t <- out$excreta +
    out$manure_liquid +
    out$manure_solid +
    out$som_mineralization +
    out$synthetic +
    out$human +
    out$recycling
  out
}

.nb_validate_input_grain <- function(n_inputs, resolution) {
  if (resolution != "grid") {
    return(invisible(n_inputs))
  }
  key <- c("lon", "lat", "polity_code", "item_cbs_code", "year")
  .check_columns(n_inputs, key, "n_inputs")
  incomplete <- !stats::complete.cases(.nb_as_tibble(n_inputs)[,
    key,
    drop = FALSE
  ])
  if (any(incomplete)) {
    cli::cli_abort(c(
      "Grid nitrogen inputs must carry complete grid and item keys.",
      i = "{sum(incomplete)} row{?s} are incomplete; allocate non-item inputs
           over agricultural support before building the balance."
    ))
  }
  invisible(n_inputs)
}

.nb_input_methods <- function(n_inputs, key) {
  method_cols <- intersect(.nb_input_method_cols(), names(n_inputs))
  if (length(method_cols) == 0L) {
    return(NULL)
  }
  grp <- .nb_group_index(n_inputs, key)
  stamps <- .nb_stamp_cols(n_inputs, method_cols, grp)
  tibble::new_tibble(c(as.list(grp$keys), stamps), nrow = grp$n) |>
    whep_carry_access(n_inputs)
}

.nb_stamp_cols <- function(df, cols, grp) {
  lapply(cols, \(col) .nb_stamp_by_group(df[[col]], grp$gid, grp$n)) |>
    rlang::set_names(cols)
}

.nb_group_index <- function(df, key) {
  n_rows <- nrow(df)
  if (n_rows == 0L) {
    keys0 <- lapply(key, \(col) df[[col]][0L]) |>
      rlang::set_names(key) |>
      tibble::new_tibble(nrow = 0L)
    return(list(gid = integer(), keys = keys0, n = 0L))
  }
  kdt <- data.table::setDT(.subset(df, key))
  rank <- data.table::frankv(
    kdt,
    cols = key,
    ties.method = "dense",
    na.last = TRUE
  )
  u <- unique(rank)
  n_groups <- length(u)
  inv <- integer(n_groups)
  inv[u] <- seq_len(n_groups)
  gid <- inv[rank]
  rep_idx <- integer(n_groups)
  rep_idx[gid] <- seq_len(n_rows)
  keys <- lapply(key, \(col) df[[col]][rep_idx]) |>
    rlang::set_names(key) |>
    tibble::new_tibble(nrow = n_groups)
  list(gid = gid, keys = keys, n = n_groups)
}

.nb_stamp_by_group <- function(x, gid, n_groups, drop_empty = TRUE) {
  if (n_groups == 0L) {
    return(character())
  }
  if (!is.character(x)) {
    x <- as.character(x)
  }
  valid <- if (drop_empty) !is.na(x) & nzchar(x) else !is.na(x)
  if (!any(valid)) {
    return(rep(NA_character_, n_groups))
  }
  if (all(valid)) {
    vx <- x
    vg <- gid
  } else {
    vx <- x[valid]
    vg <- gid[valid]
  }
  u <- sort(unique(vx))
  k <- length(u)
  if (k == 1L) {
    out <- rep(NA_character_, n_groups)
    out[vg] <- u
    return(out)
  }
  code <- match(vx, u)
  slot <- integer(n_groups)
  slot[vg] <- code
  mixed <- code != slot[vg]
  out <- rep(NA_character_, n_groups)
  pos <- slot > 0L
  out[pos] <- u[slot[pos]]
  if (!any(mixed)) {
    return(out)
  }
  .nb_stamp_mixed(out, vg, code, mixed, u, n_groups)
}

.nb_stamp_mixed <- function(out, vg, code, mixed, u, n_groups) {
  is_mixed <- logical(n_groups)
  is_mixed[vg[mixed]] <- TRUE
  in_mixed <- is_mixed[vg]
  k <- length(u)
  if (k <= 30L) {
    bits <- bitwShiftL(1L, seq_len(k) - 1L)
    pairs <- unique(data.table::setDT(list(
      g = vg[in_mixed],
      bit = bits[code[in_mixed]]
    )))
    masks <- pairs[, lapply(.SD, sum), by = "g", .SDcols = "bit"]
    u_masks <- unique(masks[["bit"]])
    labels <- vapply(
      u_masks,
      \(m) paste(u[bitwAnd(as.integer(m), bits) != 0L], collapse = "|"),
      character(1L)
    )
    out[masks[["g"]]] <- labels[match(masks[["bit"]], u_masks)]
    return(out)
  }
  pairs <- unique(data.table::setDT(list(
    g = vg[in_mixed],
    code = code[in_mixed]
  )))
  data.table::setorderv(pairs, c("g", "code"))
  agg <- pairs[,
    list(val = paste(u[.SD[["code"]]], collapse = "|")),
    by = "g"
  ]
  out[agg[["g"]]] <- agg[["val"]]
  out
}

.nb_sum_cols_gid <- function(df, cols, gid, n_groups, na_rm = TRUE) {
  if (n_groups == 0L) {
    return(lapply(cols, \(col) numeric()) |> rlang::set_names(cols))
  }
  dt <- data.table::setDT(c(
    list(.nb_gid = gid),
    lapply(cols, \(col) as.double(df[[col]])) |> rlang::set_names(cols)
  ))
  agg <- if (na_rm) {
    dt[, lapply(.SD, sum, na.rm = TRUE), by = ".nb_gid", .SDcols = cols]
  } else {
    dt[, lapply(.SD, sum), by = ".nb_gid", .SDcols = cols]
  }
  ord <- match(seq_len(n_groups), agg[[".nb_gid"]])
  lapply(cols, \(col) agg[[col]][ord]) |> rlang::set_names(cols)
}

.nb_sum_by <- function(df, col, key, na_rm = TRUE) {
  grp <- .nb_group_index(df, key)
  sums <- .nb_sum_cols_gid(df, col, grp$gid, grp$n, na_rm = na_rm)
  tibble::new_tibble(c(as.list(grp$keys), sums), nrow = grp$n) |>
    whep_carry_access(df)
}

.nb_method_stamp <- function(x) {
  values <- sort(unique(x[!is.na(x) & nzchar(x)]))
  if (length(values) == 0L) NA_character_ else paste(values, collapse = "|")
}

# fert_type columns not present after the pivot (a source with zero rows)
# contribute 0 to every sum rather than erroring; "recycling" is read too
# (for n_input_for_n2o_t); "accum_loss" is the documented gap and is always
# absent from build_n_inputs()'s output, so it never needs a column here.
.nb_ensure_fert_cols <- function(wide) {
  missing <- setdiff(names(.nb_fert_type_map), names(wide))
  if (length(missing) > 0) {
    wide[missing] <- 0
  }
  wide
}

# ---- Step 2: output aggregates ---------------------------------------------

.nb_outputs <- function(x, data, key, som_seq_allocation = "legacy_na") {
  x |>
    .nb_add_prod_n(data, key) |>
    .nb_add_residue_destiny(data, key) |>
    .nb_add_grazed_weeds(data, key) |>
    .nb_add_som_sequestration(
      data,
      key,
      som_seq_allocation = som_seq_allocation
    )
}

# prod_n_t: the SAME calculate_npp_carbon_nitrogen() result build_n_inputs()
# already computes for its "recycling" term, via the shared .n_balance_npp()
# helper (R/n_balance_inputs.R) -- not a second, separate NPP-N call.
# area_ha (each crop's harvested hectares, needed downstream by
# calculate_n_surplus()/build_n_pathway_exceedance() to convert tonnes N to a
# per-hectare rate) is summed from the SAME NPP rows onto the balance key: at
# resolution = "grid" per (lon, lat, polity_code, item_cbs_code, year), at
# "polity" over cells. Several item_prod_code crops can map to one
# item_cbs_code, so the harvested areas are summed the same way prod_n_t is.
.nb_add_prod_n <- function(x, data, key) {
  npp <- .n_balance_npp(data)
  if (is.null(npp)) {
    area <- .nb_area_support(data, key)
    if (is.null(area)) {
      return(dplyr::mutate(.nb_as_tibble(x), prod_n_t = 0, area_ha = 0))
    }
    return(.nb_merge_output_term(x, dplyr::mutate(area, prod_n_t = 0), key))
  }
  prod_n <- .nb_sum_by(npp, "product_n_t", key, na_rm = TRUE) |>
    dplyr::rename(prod_n_t = "product_n_t")
  support <- .nb_area_support(data, key)
  prod <- if (is.null(support)) {
    npp |>
      .nb_npp_with_area() |>
      dplyr::summarise(
        area_ha = .sum_if_any(.data$area_ha),
        .by = dplyr::all_of(key)
      ) |>
      dplyr::full_join(prod_n, by = key) |>
      whep_carry_access(npp, prod_n)
  } else {
    dplyr::full_join(prod_n, support, by = key) |>
      whep_carry_access(prod_n, support)
  }
  .nb_merge_output_term(x, prod, key)
}

# Prefer explicit physical agricultural support for the per-hectare boundary
# denominator. Harvested area can exceed physical land under multicropping and
# leaves grass rows without an area; it remains a compatibility fallback only.
.nb_area_support <- function(data, key) {
  if (is.null(data$ag_land_support)) {
    return(NULL)
  }
  support <- .ni_land_support(data)
  .nb_sum_by(support, "area_ha", key, na_rm = FALSE) |>
    whep_carry_access(data$ag_land_support)
}

# The NPP result carries each crop's harvested area (area_ha) when the upstream
# npp_n_input supplied it (the real crop-NPP chain, calculate_crop_npp() etc.,
# preserves it). When a caller assembled npp_n_input without area_ha, the
# harvested area is genuinely unknown, so an NA column is added instead of a
# guessed value. That NA collapses (na.rm) to 0 on the balance key, which
# downstream yields an NA per-hectare rate (the same guard as a true zero-area
# cell) rather than a spurious finite rate.
.nb_npp_with_area <- function(npp) {
  if (rlang::has_name(npp, "area_ha")) {
    return(npp)
  }
  dplyr::mutate(npp, area_ha = NA_real_)
}

# used_residue_n_t / bedding_residue_n_t / burnt_residue_n_t:
# calculate_residue_destinies() splits residue_dm_t into feed/bedding/burn/soil
# destinies; the three removed shares are converted to N with the SAME
# residue_n_kgdm coefficient calculate_npp_carbon_nitrogen() uses internally
# (whep::whep_coef_table("bio_coefs"), joined on item_prod_code).
#
# Bedding needs its own term rather than being left inside the burn share it is
# carved from: all three leave the field and so all three belong in
# n_output_full_t, but bedding is the only one that comes back as manure, so a
# reader has to be able to see it separately. Folding it into burnt_residue_n_t
# would keep the balance closed and mislabel the flow.
.nb_add_residue_destiny <- function(x, data, key) {
  if (is.null(data$residue_destiny_input)) {
    return(dplyr::mutate(
      x,
      used_residue_n_t = 0,
      bedding_residue_n_t = 0,
      burnt_residue_n_t = 0
    ))
  }
  .nb_merge_output_term(x, .nb_residue_destiny_n(data, key), key)
}

# The used, bedding and burnt residue N of `data$residue_destiny_input`,
# summed by `by` (the balance key, or the production-item grain the regime
# split re-evaluates parts at).
.nb_residue_destiny_n <- function(data, by) {
  bio <- whep::whep_coef_table("bio_coefs")
  dest <- .nb_residue_destinies(data$residue_destiny_input, data)
  idx <- match(
    as.character(dest$item_prod_code),
    as.character(bio$item_prod_code)
  )
  n_kgdm <- as.double(bio$residue_n_kgdm)[idx]
  dest$residue_n_kgdm <- n_kgdm
  .nb_check_residue_n_joined(dest)
  grp <- .nb_group_index(dest, by)
  if (grp$n == 0L) {
    return(
      tibble::new_tibble(
        c(
          as.list(grp$keys),
          list(
            used_residue_n_t = double(),
            bedding_residue_n_t = double(),
            burnt_residue_n_t = double()
          )
        ),
        nrow = 0L
      ) |>
        whep_carry_access(dest, data$residue_destiny_input)
    )
  }
  dt <- data.table::setDT(list(
    .nb_gid = grp$gid,
    used_residue_n_t = as.double(dest$residue_feed_dm_t) * n_kgdm,
    bedding_residue_n_t = as.double(dest$residue_bedding_dm_t) * n_kgdm,
    burnt_residue_n_t = as.double(dest$residue_burn_dm_t) * n_kgdm
  ))
  cols <- c("used_residue_n_t", "bedding_residue_n_t", "burnt_residue_n_t")
  agg <- dt[, lapply(.SD, sum, na.rm = TRUE), by = ".nb_gid", .SDcols = cols]
  ord <- match(seq_len(grp$n), agg[[".nb_gid"]])
  sums <- lapply(cols, \(col) agg[[col]][ord]) |>
    rlang::set_names(cols)
  tibble::new_tibble(c(as.list(grp$keys), sums), nrow = grp$n) |>
    whep_carry_access(dest, data$residue_destiny_input)
}

# The one residue-destiny split of a balance, applied by all of its residue
# paths: the residue removal outputs above, the soil-returned residue N of
# the recycling input (.n_balance_npp()) and the bedding that comes back as
# manure (.ni_manure_bedding(), R/n_balance_inputs.R). What leaves the field,
# what stays and what returns through the yard are parts of one split, so
# all three read this one set of arguments: `data$residue_destiny_method`
# (default "recovery_regional"), `data$residue_destiny_recovery` (default
# "wirsenius", calculate_residue_destinies()'s own default),
# `data$residue_bedding` (default "wirsenius") with
# `data$residue_bedding_fraction` (default 0, read under "fraction") and
# `data$residue_feed_share` (default "wirsenius"). A residue table without
# the polity's regions resolves them from `polity_code`
# (.nb_with_residue_regions()).
.nb_residue_destinies <- function(x, data) {
  args <- .nb_residue_destiny_args(data)
  x |>
    .nb_with_residue_regions() |>
    calculate_residue_destinies(
      method = args$method,
      bedding = args$bedding,
      bedding_fraction = args$bedding_fraction,
      recovery = args$recovery,
      feed_share = args$feed_share
    )
}

.nb_residue_destiny_args <- function(data) {
  list(
    method = data$residue_destiny_method %||% "recovery_regional",
    bedding = data[["residue_bedding"]] %||% "wirsenius",
    bedding_fraction = data$residue_bedding_fraction %||% 0,
    recovery = data$residue_destiny_recovery %||% "wirsenius",
    feed_share = data$residue_feed_share %||% "wirsenius"
  )
}

# calculate_residue_destinies() reads the polity's Krausmann region (recovery
# rate) and UN M49 sub-region (feed-use fraction). A residue table that does
# not carry them resolves `polity_code` once at Boundary 1 and attaches them
# from `whep::polity_regions` via `add_polity_region()`; one that already
# carries them keeps its own.
.nb_with_residue_regions <- function(x) {
  missing <- setdiff(c("region_krausmann", "region_un_sub"), names(x))
  if (length(missing) == 0L) {
    return(x)
  }
  had_polity <- rlang::has_name(x, "polity_code")
  resolved <- .ensure_polity_key(x) |>
    add_polity_region(cols = missing, polity_col = "polity_code")
  if (had_polity) {
    return(resolved)
  }
  dplyr::select(resolved, -"polity_code")
}

# The N content is joined on item_prod_code, and a key that does not match
# (a code space or a spelling bio_coefs does not share) leaves residue_n_kgdm
# NA on every row. The three sums below then drop it through na.rm, so the
# used, bedding and burnt residue removals all ship as zero, the surplus rises
# by their whole N, and the balance still closes (whep#1034). One crop without
# a coefficient is a partial absence and passes; none at all is refused.
.nb_check_residue_n_joined <- function(destiny) {
  check_inputs_supplied(
    destiny,
    c("residue N content" = "residue_n_kgdm"),
    details = c(
      i = "No {.field item_prod_code} of {.arg data$residue_destiny_input}
           matched {.code whep_coef_table(\"bio_coefs\")}, so no residue
           removal could be converted to N."
    )
  )
}

# grazed_weeds_n_t: real grazed-forage intake from data$livestock_intake
# (redistribute_feed()'s feed_quality == "grass" rows), converted to N with
# whep::whep_coef_table("weed_coefs")$residue_n_kgdm_weed -- the SAME
# above-ground weed N-content coefficient crop_npp.R's .npp_cn_weeds() uses
# for weed_ag_n_t, the closest analogous purpose in the package (grass and
# spontaneous weed above-ground biomass share the one weed_coefs table).
# Territory/sub_territory resolve to polity_code/lon/lat via the SAME private
# helpers build_n_inputs()'s manure term uses (R/n_balance_inputs.R).
.nb_add_grazed_weeds <- function(x, data, key) {
  if (is.null(data$livestock_intake)) {
    out <- .nb_as_tibble(x)
    out$grazed_weeds_n_t <- rep(0, nrow(out))
    return(out)
  }
  weed_n_kgdm <- whep::whep_coef_table("weed_coefs")$residue_n_kgdm_weed
  .nb_check_grazed_label(data$livestock_intake)
  intake <- .nb_as_tibble(.nb_grazed_territory(data$livestock_intake))
  need_coords <- any(c("lon", "lat") %in% key)
  req_cols <- c(
    "year",
    "territory",
    "intake_dm_t",
    if (need_coords) "sub_territory"
  )
  .check_columns(intake, req_cols, "livestock_intake")
  keep <- which(!is.na(intake$feed_quality) & intake$feed_quality == "grass")
  sub <- intake[keep, , drop = FALSE] |>
    whep_carry_access(intake)
  has_sub <- rlang::has_name(intake, "sub_territory")
  sum_by <- c("year", "territory", if (need_coords || has_sub) "sub_territory")
  by_sub <- .nb_sum_by(sub, "intake_dm_t", sum_by, na_rm = TRUE)
  coorded <- .nb_grazed_coords(by_sub, need_coords = need_coords)
  coorded$grazed_weeds_n_t <- coorded$intake_dm_t * weed_n_kgdm
  grazed <- .nb_sum_by(coorded, "grazed_weeds_n_t", key, na_rm = TRUE) |>
    check_inputs_supplied(
      c("grazed forage N" = "grazed_weeds_n_t"),
      details = .nb_grazed_remedy()
    )
  .nb_merge_output_term(x, grazed, key)
}

# Promote a native `polity_code` / `reporting_polity_code` column onto
# `territory` when a caller passes a polity-keyed intake without `territory`.
.nb_grazed_territory <- function(intake) {
  if (rlang::has_name(intake, "territory")) {
    return(intake)
  }
  resolved <- .ensure_polity_key(intake)
  dplyr::mutate(resolved, territory = as.character(.data$polity_code))
}

# `"grass"` is redistribute_feed()'s vocabulary, not a contract this function
# controls. A supplied intake whose label has moved matches no row, the grazed
# term is then an empty frame, and .nb_merge_output_term() zero-fills it into
# every balance row: n_output_full_t loses its whole grazing removal, the
# surplus rises by the same amount, and n_balance_t = input - output still
# closes exactly, because zero satisfies it (whep#1034). The label is asserted
# before the filter; check_inputs_supplied() after it catches an intake whose
# grass rows exist but carry no dry matter.
.nb_check_grazed_label <- function(intake) {
  check_labels_supplied(
    intake,
    "feed_quality",
    "grass",
    details = .nb_grazed_remedy()
  )
}

.nb_grazed_remedy <- function() {
  c(
    i = "{.arg data$livestock_intake} is the {.fn redistribute_feed} result;
         its {.val grass} rows are the grazed forage the balance removes as
         {.field grazed_weeds_n_t}.",
    i = "Leave {.arg data$livestock_intake} out to build a balance with no
         grazing removal at all."
  )
}

# Reuse build_n_inputs()'s manure territory/coordinate resolution verbatim
# (same package, private helpers callable directly) rather than
# reimplementing it a third time. Grazed forage is grass, so item_cbs_code is
# 3000L, the SAME grass sentinel build_n_inputs()'s manure engine assigns to
# grassland rows (.ni_manure_item_cbs()): this keys grazed weeds onto the
# grass N rows they belong with instead of the NA "no specific item" code
# (which never matches the 3000L grass input rows).
.nb_grazed_coords <- function(x, need_coords = TRUE) {
  if (!isTRUE(need_coords)) {
    return(dplyr::mutate(
      x,
      polity_code = .nb_territory_to_polity(.data$territory, .data$year),
      item_cbs_code = 3000L
    ))
  }
  coords <- .ni_manure_coords(x$sub_territory)
  x |>
    dplyr::mutate(
      lon = coords$lon,
      lat = coords$lat,
      polity_code = .nb_territory_to_polity(.data$territory, .data$year),
      item_cbs_code = 3000L
    )
}

# som_sequestration_n_t: pmax(0, -son_change_kgn_ha) * area_ha / 1000, the
# SAME clamp direction as build_n_inputs()'s "som_mineralization" term
# (which keeps son_change_kgn_ha > 0), using build_carbon_balance()'s own
# area_ha directly (the same way .n_inputs_som() does). carbon_balance is
# per-land-use, not per-crop, so it carries no item_cbs_code (like
# .n_inputs_som()'s deposition/human/SOM rows); the NA_integer_
# "not crop-specific" sentinel is used. A cell in net carbon GAIN
# (son_change_kgn_ha < 0) emits no som_mineralization input row, so .nb_merge_
# output_term()'s full join is what keeps the sequestration output when no
# NA-item input row (deposition/human/SOM) exists at that cell to attach to.
.nb_add_som_sequestration <- function(
  x,
  data,
  key,
  som_seq_allocation = "legacy_na"
) {
  som_seq_allocation <- rlang::arg_match(
    som_seq_allocation,
    c("legacy_na", "mirror_unattributed")
  )
  if (som_seq_allocation == "mirror_unattributed") {
    return(.nbs_allocate_som_seq(x, data, key))
  }
  if (is.null(data$carbon_balance)) {
    out <- .nb_as_tibble(x)
    out$som_sequestration_n_t <- rep(0, nrow(out))
    return(out)
  }
  cb <- .nb_as_tibble(data$carbon_balance)
  .nb_check_nonneg_area(cb)
  keep <- which(.soc_is_cropland(cb$land_use))
  sub <- cb[keep, , drop = FALSE] |>
    whep_carry_access(cb)
  sub$item_cbs_code <- rep(NA_integer_, nrow(sub))
  sub$som_sequestration_n_t <- pmax(0, -as.double(sub$son_change_kgn_ha)) *
    as.double(sub$area_ha) /
    1000
  seq_n <- .nb_sum_by(sub, "som_sequestration_n_t", key, na_rm = TRUE)
  .nb_merge_output_term(x, seq_n, key)
}

# Opt-in allocation of cropland SOM sequestration onto non-NA crop rows using
# the same area weights .ni_allocate_unattributed() uses for SOM mineralization
# (whep#1983). Falls back to cell-level NA rows only when a sequestering cell
# has zero support area, preserving 100% of pre-cap sequestration mass.
.nbs_allocate_som_seq <- function(x, data, key) {
  x <- .nb_as_tibble(x)
  if (is.null(data$carbon_balance)) {
    out <- x
    out$som_sequestration_n_t <- rep(0, nrow(out))
    out$method_som_seq_allocation <- rep("mirror_unattributed", nrow(out))
    return(whep_carry_access(out, x))
  }
  cell_key <- setdiff(key, "item_cbs_code")
  cb <- .nb_as_tibble(data$carbon_balance)
  .nb_check_nonneg_area(cb)
  son <- as.double(cb$son_change_kgn_ha)
  keep <- which(.soc_is_cropland(cb$land_use) & !is.na(son) & son < 0)
  if (length(keep) == 0L) {
    out <- x
    out$som_sequestration_n_t <- rep(0, nrow(out))
    out$method_som_seq_allocation <- rep("mirror_unattributed", nrow(out))
    return(whep_carry_access(out, x, cb))
  }
  sub <- cb[keep, cell_key, drop = FALSE] |>
    whep_carry_access(cb)
  sub$som_sequestration_n_t <- -son[keep] * as.double(cb$area_ha[keep]) / 1000
  seq_n <- .nb_sum_by(sub, "som_sequestration_n_t", cell_key, na_rm = TRUE)
  pos_seq <- which(seq_n$som_sequestration_n_t > 0)
  if (length(pos_seq) == 0L) {
    out <- x
    out$som_sequestration_n_t <- rep(0, nrow(out))
    out$method_som_seq_allocation <- rep("mirror_unattributed", nrow(out))
    return(whep_carry_access(out, x, cb))
  }
  seq_n <- seq_n[pos_seq, , drop = FALSE] |>
    whep_carry_access(seq_n)
  unattr_method <- .nbs_unattributed_method(x, data)
  weights <- .nbs_allocation_weights(x, data, key, unattr_method)
  spread <- .nblp_nbs_spread(seq_n, weights, key, cell_key)
  term <- spread$allocated
  if (length(spread$unmatched_idx) > 0L) {
    fb <- seq_n[spread$unmatched_idx, , drop = FALSE]
    fb$item_cbs_code <- rep(NA_integer_, nrow(fb))
    fb <- fb[, c(key, "som_sequestration_n_t"), drop = FALSE]
    term <- dplyr::bind_rows(term, fb) |>
      whep_carry_access(term, seq_n)
  }
  out <- .nb_merge_output_term(x, term, key)
  out$method_som_seq_allocation <- dplyr::if_else(
    is.na(out$item_cbs_code) & out$som_sequestration_n_t > 0,
    "mirror_unattributed_cell_fallback",
    "mirror_unattributed"
  )
  whep_carry_access(out, x, cb, term)
}

# Mirror the unattributed_method governing build_n_inputs(): read data first,
# then the unique stamp carried on pre-built n_inputs, defaulting to
# "cropland_area".
.nbs_unattributed_method <- function(x, data) {
  if (!is.null(data$unattributed_method)) {
    return(.ni_unattributed_method(data))
  }
  if (rlang::has_name(x, "method_unattributed")) {
    vals <- unique(stats::na.omit(as.character(x$method_unattributed)))
    if (length(vals) == 1L && vals %in% .ni_unattributed_methods()) {
      return(vals)
    }
  }
  "cropland_area"
}

# Area weights per balance key matching .ni_allocation_support(): physical
# support from ag_land_support when available, else positive area_ha on x's
# non-NA crop rows (excluding grassland CBS 3000 unless "agricultural_area").
.nbs_allocation_weights <- function(x, data, key, unattr_method) {
  x <- .nb_as_tibble(x)
  if (!is.null(data$ag_land_support)) {
    support <- .ni_land_support(data) |>
      .ni_allocation_support(unattr_method)
    return(
      .nb_sum_by(support, "area_ha", key, na_rm = FALSE) |>
        whep_carry_access(data$ag_land_support)
    )
  }
  if (!rlang::has_name(x, "area_ha")) {
    return(x[0L, key, drop = FALSE] |> dplyr::mutate(area_ha = double()))
  }
  keep <- !is.na(x$item_cbs_code) & is.finite(x$area_ha) & x$area_ha > 0
  if (unattr_method != "agricultural_area") {
    keep <- keep & x$item_cbs_code != 3000L
  }
  if (!any(keep)) {
    return(x[0L, c(key, "area_ha"), drop = FALSE])
  }
  .nb_sum_by(
    x[keep, c(key, "area_ha"), drop = FALSE],
    "area_ha",
    key,
    na_rm = FALSE
  )
}

.nbs_inform_legacy_zeroed <- function(before, after, som_seq_allocation) {
  if (som_seq_allocation != "legacy_na") {
    return(invisible(NULL))
  }
  na_rows <- is.na(before$item_cbs_code) &
    !is.na(before$n_input_full_t) &
    before$n_input_full_t == 0 &
    !is.na(before$som_sequestration_n_t) &
    before$som_sequestration_n_t > 0 &
    !is.na(after$som_sequestration_n_t) &
    after$som_sequestration_n_t == 0
  if (!any(na_rows)) {
    return(invisible(NULL))
  }
  zeroed_t <- sum(before$som_sequestration_n_t[na_rows], na.rm = TRUE)
  cli::cli_inform(
    c(
      i = "{.code som_seq_allocation = \"legacy_na\"} zeroed \\
           {signif(zeroed_t, 6)} t N of cropland SOM sequestration across \\
           {sum(na_rows)} {.field item_cbs_code} = {.code NA} row{?s} \\
           with zero input N (whep#1983).",
      i = "Use {.code som_seq_allocation = \"mirror_unattributed\"} to \\
           allocate cropland SOM sequestration onto crop rows before \\
           N-limitation capping."
    ),
    class = "whep_som_seq_legacy_na_zeroed"
  )
  invisible(NULL)
}

# Merge an output term keyed by `key` onto x. Unlike a left join (which drops
# any term row whose key is absent from x -- the failure mode when a cell in
# net carbon gain, or a grass cell with no manure input row, has no
# pre-existing balance-key row to attach to), a full join keeps the term's
# rows and creates the balance-key row when it is missing. Every non-key
# numeric column (the newly-added output column and the input/output
# aggregates already on x) is coalesced to 0 on those output-only rows, which
# would otherwise carry NA from the join and poison the balance closure.
.nb_merge_output_term <- function(x, term, key) {
  .nblp_nb_merge_term(x, term, key)
}

# ---- Step 3a: loss cascade -------------------------------------------------

# Runs calculate_nh3(), then calculate_soil_n2o() + calculate_indirect_n2o_
# nh3() (which needs nh3_n_t already on the row), at the (key, fert_type)
# grain (n_inputs, restricted to the N_input_for_N2O_MgN fert_types, per
# the verified formula), then sums nh3_n_t/n2o_direct_n_t/n2o_indirect_
# nh3_n_t back to the balance key. Recycling/SOM rows get nh3_n_t = 0 (IPCC
# Tier 1's own "Recycling"/"SOM" fraction is 0; MANNER has no residue/SOM-N
# path), consistent with calculate_nh3(method = "ipcc")'s own treatment,
# but still flow through calculate_soil_n2o()/calculate_indirect_n2o_nh3(),
# matching fertiliser_n2o_modifiers's coverage.
.nb_losses <- function(x, n_inputs, key, m, data) {
  rows <- .nb_loss_rows(n_inputs, key, data)
  no_loss <- .nb_no_loss_stamps(m)
  wind_source <- m[["nh3_wind_source"]] %||% "none"
  carry_wind <- identical(wind_source, "lpjml") && !identical(m$nh3, "ipcc")
  if (nrow(rows) == 0L) {
    out <- .nb_as_tibble(x)
    n <- nrow(out)
    out$nh3_n_t <- rep(0, n)
    out$n2o_direct_n_t <- rep(0, n)
    out$n2o_indirect_nh3_n_t <- rep(0, n)
    out$method_nh3 <- rep(m$nh3, n)
    out$method_soil_n2o <- rep(no_loss$soil, n)
    out$method_n2o_indirect_nh3 <- rep(no_loss$indirect, n)
    if (carry_wind) {
      out$method_windspeed <- rep("lpjml_no_loss_row", n)
    }
    return(whep_carry_access(out, x, rows, n_inputs))
  }
  with_nh3 <- if (identical(m$nh3, "ipcc")) {
    calculate_nh3(rows, method = "ipcc")
  } else {
    is_nv <- rows$fert_type %in% c("Recycling", "SOM")
    if (!any(is_nv)) {
      calculate_nh3(
        rows,
        method = m$nh3,
        wind_source = wind_source,
        wind = data$wind,
        wind_options = data$nh3_wind_options %||% list()
      )
    } else {
      nv_idx <- which(is_nv)
      v_idx <- which(!is_nv)
      no_volat_rows <- .nb_as_tibble(rows[nv_idx, , drop = FALSE])
      no_volat_rows$nh3_n_t <- rep(0, length(nv_idx))
      no_volat_rows$method_nh3 <- rep(m$nh3, length(nv_idx))
      if (carry_wind) {
        no_volat_rows$method_windspeed <- rep(
          "not_used_no_volat",
          length(nv_idx)
        )
      }
      volat_rows <- calculate_nh3(
        rows[v_idx, , drop = FALSE],
        method = m$nh3,
        wind_source = wind_source,
        wind = data$wind,
        wind_options = data$nh3_wind_options %||% list()
      )
      dplyr::bind_rows(volat_rows, no_volat_rows)
    }
  }
  # The soil-N2O and indirect stamps name the factor each loss row took, so
  # a balance row pooling several of them lists every one ("|"-joined).
  losses <- with_nh3 |>
    calculate_soil_n2o(
      method = m$n2o,
      rice_ef_regime = m$rice_ef_regime,
      aguilera_excreta = m$aguilera_excreta
    ) |>
    calculate_indirect_n2o_nh3(method = m$n2o_indirect) |>
    .nb_summarise_losses(key, m$nh3, carry_wind = carry_wind)
  # A balance row with no loss row (no N2O-relevant input) emits nothing;
  # its zeros are structural, and it is stamped with the method chosen and
  # the reason, apart from the rows that method priced.
  .nblp_nb_attach_losses(x, losses, key, m$nh3, no_loss, carry_wind)
}

# The N2O stamps of a balance row with no loss row. Several methods stamp
# their priced rows with the bare method name ("ipcc2019_atl_med",
# "ipcc2006", "aguilera" on non-excreta rows), so the bare name alone would
# read as a priced row; the suffix says no factor was applied. method_nh3
# stays the bare method on every row, as calculate_nh3() stamps it.
.nb_no_loss_stamps <- function(m) {
  list(
    soil = paste0(m$n2o, "_no_loss_row"),
    indirect = paste0(m$n2o_indirect, "_no_loss_row")
  )
}

# N_input_for_N2O_MgN's own fert_types (Excreta, Liquid, Solid, SOM,
# Synthetic, Human, Recycling), mapped to the loss cascade's Title-case
# vocabulary (see file header) and joined against data$n_balance_drivers on
# (key, fert_type) for the moisture_regime/climate/irrig_type/MANNER driver
# columns; never invents driver values, missing columns abort inside
# calculate_*().
.nb_loss_rows <- function(n_inputs, key, data) {
  n_inputs <- .nb_as_tibble(n_inputs)
  keep <- which(n_inputs$fert_type %in% .nb_n2o_fert_types())
  rows <- .nb_pool_loss_rows(n_inputs[keep, , drop = FALSE], key)
  rows$fert_type <- .nb_loss_fert_type(rows$fert_type)
  drv <- data$n_balance_drivers
  if (is.null(drv)) {
    return(rows)
  }
  by <- c(.nb_driver_key(key, drv), "fert_type")
  .nblp_left_join_m2o(rows, drv, by)
}

# N_input_for_N2O_MgN's own fert_types, in build_n_inputs()' vocabulary.
.nb_n2o_fert_types <- function() {
  c(
    "excreta",
    "manure_liquid",
    "manure_solid",
    "som_mineralization",
    "synthetic",
    "human",
    "recycling"
  )
}

# Sum the N of the rows sharing a (key, fert_type). The excreta species mix
# travels with it: the share is the N-weighted mean of the pooled rows, and
# undefined (NA) when any pooled row carrying N has none, so a row of
# unknown species is never priced as though it had the mix of the rest
# (.excreta_weighted_share()). The share is computed before n_input_t is
# replaced by its sum. Excreta labelled only as the fallback of a manure-type
# split is collected manure, priced as applied manure, so it pools apart from
# the grazing excreta of its key rather than erasing their mix: a key can
# then carry two "Excreta" loss rows. build_n_inputs() already keeps the two
# apart; this holds the rule for a supplied input table too.
.nb_summarise_losses <- function(
  loss_rows,
  key,
  method_nh3,
  carry_wind = FALSE
) {
  grp <- .nb_group_index(loss_rows, key)
  num_cols <- c("nh3_n_t", "n2o_direct_n_t", "n2o_indirect_nh3_n_t")
  sums <- .nb_sum_cols_gid(loss_rows, num_cols, grp$gid, grp$n, na_rm = TRUE)
  stamps <- list(
    method_soil_n2o = .nb_stamp_by_group(
      loss_rows$method_soil_n2o,
      grp$gid,
      grp$n
    ),
    method_n2o_indirect_nh3 = .nb_stamp_by_group(
      loss_rows$method_n2o_indirect_nh3,
      grp$gid,
      grp$n
    ),
    method_nh3 = rep(method_nh3, grp$n)
  )
  if (carry_wind && rlang::has_name(loss_rows, "method_windspeed")) {
    stamps$method_windspeed <- .nb_stamp_by_group(
      loss_rows$method_windspeed,
      grp$gid,
      grp$n
    )
  }
  tibble::new_tibble(
    c(as.list(grp$keys), sums, stamps),
    nrow = grp$n
  ) |>
    whep_carry_access(loss_rows)
}

.nb_pool_loss_rows <- function(rows, key) {
  rows <- .nb_as_tibble(rows)
  by <- c(key, "fert_type")
  if (!rlang::has_name(rows, "excreta_cpp_share")) {
    return(.nb_sum_by(rows, "n_input_t", by, na_rm = TRUE))
  }
  method <- if (rlang::has_name(rows, "method_excreta_species")) {
    as.character(rows$method_excreta_species)
  } else {
    rep(NA_character_, nrow(rows))
  }
  rows$.fallback <- .excreta_is_fallback(method)
  grp <- .nb_group_index(rows, c(by, ".fallback"))
  n_groups <- grp$n
  keys_out <- as.list(grp$keys)[by]
  if (n_groups == 0L) {
    return(
      tibble::new_tibble(
        c(
          keys_out,
          list(
            method_excreta_species = character(),
            excreta_cpp_share = numeric(),
            n_input_t = numeric()
          )
        ),
        nrow = 0L
      ) |>
        whep_carry_access(rows)
    )
  }
  gid <- grp$gid
  n <- as.double(rows$n_input_t)
  share <- as.double(rows$excreta_cpp_share)
  tibble::new_tibble(
    c(
      keys_out,
      list(
        method_excreta_species = .nb_excreta_method_by_group(
          method,
          share,
          n,
          gid,
          n_groups
        ),
        excreta_cpp_share = .nb_excreta_share_by_group(
          share,
          n,
          gid,
          n_groups
        ),
        n_input_t = .nb_sum_cols_gid(
          rows,
          "n_input_t",
          gid,
          n_groups,
          na_rm = TRUE
        )[["n_input_t"]]
      )
    ),
    nrow = n_groups
  ) |>
    whep_carry_access(rows)
}

.nb_excreta_share_by_group <- function(share, n, gid, n_groups) {
  out <- rep(NA_real_, n_groups)
  pos <- !is.na(n) & n > 0
  if (!any(pos)) {
    return(out)
  }
  bad <- logical(n_groups)
  bad[gid[pos & is.na(share)]] <- TRUE
  keep <- pos & !bad[gid]
  if (!any(keep)) {
    return(out)
  }
  dt <- data.table::setDT(list(
    .nb_gid = gid[keep],
    num = share[keep] * n[keep],
    den = n[keep]
  ))
  agg <- dt[, lapply(.SD, sum), by = ".nb_gid", .SDcols = c("num", "den")]
  out[agg[[".nb_gid"]]] <- agg[["num"]] / agg[["den"]]
  out
}

.nb_excreta_method_by_group <- function(method, share, n, gid, n_groups) {
  present <- !is.na(method)
  if (!any(present)) {
    return(rep(NA_character_, n_groups))
  }
  pos <- !is.na(n) & n > 0
  unk <- pos & is.na(share)
  has_present <- logical(n_groups)
  has_present[gid[present]] <- TRUE
  has_pos <- logical(n_groups)
  has_pos[gid[pos]] <- TRUE
  has_unk <- logical(n_groups)
  has_unk[gid[unk]] <- TRUE
  pick <- present & (unk | (pos & !has_unk[gid]))
  out <- .nb_stamp_by_group(
    method[pick],
    gid[pick],
    n_groups,
    drop_empty = FALSE
  )
  out[has_present & !has_pos] <- .excreta_species_methods()[["no_n"]]
  out
}

# ---- Step 3b/c: balance closure, SOM cap, NUE ------------------------------

# First-pass balance from the input/output aggregates, BEFORE leaching (the
# leaching call needs n_surplus_t from this pass, per the source
# implementation's ordering).
.nb_indicators_pass1 <- function(x) {
  x |>
    .nb_output_aggregates() |>
    .nb_balance()
}

.nb_output_aggregates <- function(x) {
  out <- .nb_as_tibble(x)
  prod <- out$prod_n_t
  used <- out$used_residue_n_t
  grazed <- out$grazed_weeds_n_t
  som <- out$som_sequestration_n_t
  out$n_output_residues_t <- prod + used
  out$n_output_som_t <- prod + som
  out$n_output_useful_t <- prod + used + grazed + som
  out$n_output_std_t <- prod + grazed
  out$n_output_full_t <- prod +
    used +
    out$bedding_residue_n_t +
    out$burnt_residue_n_t +
    grazed +
    out$nh3_n_t +
    som
  out
}

.nb_balance <- function(x) {
  out <- .nb_as_tibble(x)
  bal <- out$n_input_full_t - out$n_output_full_t
  surp <- pmax(0, bal)
  out$n_balance_t <- bal
  out$surplus_t <- surp
  out$surplus_share <- .nb_ratio(surp, out$n_input_full_t)
  out
}

# N-limitation cap (as in the source implementation): a soil already in
# deficit cannot additionally sequester N it doesn't have. Only engages
# when n_balance_t < 0 AND som_sequestration_n_t > 0.
.nb_cap_som <- function(x) {
  out <- .nb_as_tibble(x)
  bal <- out$n_balance_t
  som <- out$som_sequestration_n_t
  cap <- !is.na(bal) & bal < 0 & !is.na(som) & som > 0
  if (any(cap)) {
    som[cap] <- pmax(0, som[cap] + bal[cap])
    out$som_sequestration_n_t <- som
  }
  out
}

# Second pass: run leaching with the (capped-SOM) surplus, recompute every
# output/balance term from the capped som_sequestration_n_t, then the NUE
# ratios and the GWP/CO2e indicator.
.nb_indicators_pass2 <- function(x, m, data, key, gwp) {
  x_in <- .nb_as_tibble(x)
  x_in$n_surplus_t <- x_in$surplus_t
  leached <- .nb_run_leaching(x_in, m, data, key)
  retained_pool <- attr(leached, "retained_pool")
  out <- leached |>
    .nb_output_aggregates() |>
    .nb_balance() |>
    .nb_nue() |>
    .nb_gwp(gwp)
  if (!is.null(retained_pool)) {
    attr(out, "retained_pool") <- retained_pool
  }
  out
}

# calculate_n_leaching() runs on the balance rows joined to
# data$n_balance_leaching_drivers at the balance key, with data$drainage_mm (a
# numeric vector aligned to x, or a "drainage_mm" column already present via
# n_balance_leaching_drivers). "ipcc_fracleach" and "image_gnm" run once per
# balance key. "meisinger_drainage" runs once per input part of each key
# (.nb_meisinger_parts()) and carries the retained nitrate of each part from
# year to year on the balance key without its year (cell, polity, item and
# water regime) and the part's fert_type, so every year of the balance is
# threaded in order on that key.
.nb_run_leaching <- function(x, m, data, key) {
  joined <- if (is.null(data$n_balance_leaching_drivers)) {
    x
  } else {
    .nb_leaching_join(x, data$n_balance_leaching_drivers, key)
  }
  if (m$leaching == "meisinger_drainage") {
    return(
      joined |>
        .nb_attach_drainage(data) |>
        .nb_derive_cn_input(key) |>
        .nb_meisinger_parts(
          m,
          key,
          initial_retained_pool = data$initial_retained_pool
        )
    )
  }
  # calculate_n_leaching() stamps each row with the fraction it took (for
  # ipcc_fracleach, wet, dry irrigated or dry rainfed, and whether the cap at
  # the surplus bound), so the stamp is kept.
  calculate_n_leaching(
    joined,
    drainage_mm = data$drainage_mm,
    method = m$leaching,
    transport = m$leaching_transport,
    none_class = m$leaching_none_class,
    initial_pool = m$leaching_initial_pool,
    carry_over_by = setdiff(key, "year")
  )
}

# The drainage as a column of the balance rows: the drivers' own, else
# data$drainage_mm, a single value or a vector aligned to the rows. Absent,
# it stays absent and calculate_n_leaching() refuses the run.
.nb_attach_drainage <- function(joined, data) {
  joined <- .nb_as_tibble(joined)
  if (rlang::has_name(joined, "drainage_mm") || is.null(data$drainage_mm)) {
    return(joined)
  }
  joined$drainage_mm <- vctrs::vec_recycle(
    data$drainage_mm,
    nrow(joined),
    x_arg = "data$drainage_mm"
  )
  joined
}

# The input C:N Meisinger's attenuation reads (cn_input), from the C input
# the WHEP-built drivers carry (c_input_t, t C per year) over the item's non-SOM
# N input, n_input_full_nosom_t, the definition the A_CN span was calibrated
# with. Both regime rows of an item carry the item's whole C, so the ratio
# divides by the item's whole N, summed over the water regimes, and both rows
# are stamped `item_level_cn`: the soil carbon inputs carry no water regime
# here, so the rainfed and irrigated parts share the item's C:N. An item with no
# non-SOM N has no input C:N (NA, which calculate_n_leaching() reads as the
# minimum C:N, no attenuation), stamped. A supplied cn_input is kept.
.nb_derive_cn_input <- function(joined, key) {
  out <- .nb_as_tibble(joined)
  if (
    rlang::has_name(out, "cn_input") ||
      !rlang::has_name(out, "c_input_t")
  ) {
    return(out)
  }
  if (!rlang::has_name(out, "method_c_input")) {
    out$method_c_input <- rep(NA_character_, nrow(out))
  }
  item_key <- setdiff(key, "water_regime")
  item_grp <- .nb_group_index(out, item_key)
  out <- .nblp_density_c_input(out, item_grp)
  n_sums <- .nb_sum_cols_gid(
    out,
    "n_input_full_nosom_t",
    item_grp$gid,
    item_grp$n,
    na_rm = FALSE
  )[["n_input_full_nosom_t"]]
  item_n <- n_sums[item_grp$gid]
  c_in <- out$c_input_t
  out$cn_input <- dplyr::if_else(
    !is.na(item_n) & item_n > 0,
    c_in / item_n,
    NA_real_
  )
  mc <- as.character(out$method_c_input)
  has_c <- !is.na(c_in)
  if (any(has_c)) {
    pos_n <- has_c & !is.na(item_n) & item_n > 0
    zero_n <- has_c & !pos_n
    if (any(pos_n)) {
      mc[pos_n] <- .nb_append_stamp(mc[pos_n], "item_level_cn")
    }
    if (any(zero_n)) {
      mc[zero_n] <- .nb_append_stamp(mc[zero_n], "no_non_som_n")
    }
  }
  out$method_c_input <- mc
  out$.item_n_t <- item_n
  out <- .nblp_fallback_cn_input(out, item_grp)
  out$.item_n_t <- NULL
  out
}

.nb_check_cn_input <- function(rows, open) {
  rows <- .nb_as_tibble(rows)
  bad <- open & is.na(rows$cn_input)
  if (!any(bad)) {
    return(rows)
  }
  items <- rows[bad, ] |>
    dplyr::summarise(
      n_t = sum(.data$n_input_full_nosom_t),
      .by = "item_cbs_code"
    ) |>
    dplyr::arrange(dplyr::desc(.data$n_t))
  bullets <- rlang::set_names(
    paste0(items$item_cbs_code, ": ", signif(items$n_t, 6), " t non-SOM N"),
    rep("*", nrow(items))
  )
  cli::cli_abort(
    c(
      "{sum(bad)} balance row{?s} carrying non-SOM N {?has/have} no input
       C:N: {?its/their} item has no soil carbon input anywhere in the
       year.",
      i = "Items ({.field item_cbs_code}):",
      utils::head(bullets, 10L)
    ),
    class = c("whep_n_balance_c_input", "whep_absent_input")
  )
}

# The Meisinger cascade per input part. Each key's surplus is split over its
# input fert_types (every term of n_input_full_t; recycled residues book their
# surplus at 0) in proportion to their N, n_surplus_t * N_f /
# n_input_full_t, as the ported source does (Surplus_MgN = MgN *
# Surplus_share, Surplus_share = Surplus / N_input_full), and each part takes
# its own topsoil denitrification class (Synthetic or Manure) and subsoil
# reduction. A key's parts are the fert_types it carries in any year of the
# run, so a part's carried pool keeps cascading in a year without its input.
# The parts' flows sum back to the key, so the key's partition closes:
# n_surplus_t + retained_carried_in_n_t = no3_n_t + denitrification_n_t +
# retained_profile_n_t.
.nb_meisinger_parts <- function(joined, m, key, initial_retained_pool = NULL) {
  .nb_check_no_fert_type(joined)
  types <- .nb_fert_type_map[names(.nb_fert_type_map) != "recycling"]
  stay <- setdiff(key, "year")
  part_key <- c(stay, "fert_type")
  init_pool <- .leaching_check_initial_pool(initial_retained_pool, part_key)
  parts <- .nblp_meisinger_parts_tbl(joined, key, stay, types, init_pool)
  calc_init <- .nb_meisinger_calc_init(parts, stay, init_pool)
  leached <- calculate_n_leaching(
    parts,
    drainage_mm = "drainage_mm",
    method = "meisinger_drainage",
    transport = m$leaching_transport,
    none_class = m$leaching_none_class,
    initial_pool = m$leaching_initial_pool,
    carry_over_by = part_key,
    initial_retained_pool = calc_init
  )
  end_pool <- .nb_meisinger_end_pool(leached, part_key, init_pool)
  out <- .nb_join_part_flows(joined, .nb_summarise_part_flows(leached))
  attr(out, "retained_pool") <- end_pool
  out
}

# When an existing balance key gains a new fert_type in a later year, a single
# multi-year build_nitrogen_balance() call ran that part at surplus = 0 in the
# earlier year so it enters the new year with carried_in = 0 rather than a
# fresh steady state; a brand-new balance key (absent from init_pool) still
# initializes from initial_pool.
.nb_meisinger_calc_init <- function(parts, stay, init_pool) {
  if (is.null(init_pool) || nrow(init_pool) == 0L || nrow(parts) == 0L) {
    return(if (is.null(init_pool)) NULL else .nb_as_tibble(init_pool))
  }
  parts <- .nb_as_tibble(parts)
  init_pool <- .nb_as_tibble(init_pool)
  part_key <- c(stay, "fert_type")
  part_keys <- dplyr::distinct(parts, dplyr::pick(dplyr::all_of(part_key)))
  in_init_part <- vctrs::vec_in(part_keys, init_pool[part_key])
  in_init_stay <- vctrs::vec_in(
    part_keys[stay],
    dplyr::distinct(init_pool, dplyr::pick(dplyr::all_of(stay)))
  )
  new_part_on_old_stay <- !in_init_part & in_init_stay
  if (!any(new_part_on_old_stay)) {
    return(init_pool)
  }
  zeros <- part_keys[new_part_on_old_stay, , drop = FALSE] |>
    dplyr::mutate(retained_profile_n_t = 0)
  dplyr::bind_rows(init_pool, zeros) |>
    whep_carry_access(init_pool, parts)
}

# End-of-run per-part retained nitrate state: latest year's retained_profile_n_t
# per part_key plus any untouched keys from init_pool that were absent this run.
.nb_meisinger_end_pool <- function(leached, part_key, init_pool) {
  leached <- .nb_as_tibble(leached)
  if (!is.null(init_pool)) {
    init_pool <- .nb_as_tibble(init_pool)
  }
  if (nrow(leached) == 0L) {
    updated <- leached[0L, c(part_key, "retained_profile_n_t"), drop = FALSE]
  } else {
    ord <- order(leached$year, decreasing = TRUE)
    ordered <- leached[ord, , drop = FALSE]
    keep <- vctrs::vec_duplicate_id(ordered[part_key]) == seq_len(nrow(ordered))
    updated <- ordered[keep, c(part_key, "retained_profile_n_t"), drop = FALSE]
  }
  if (is.null(init_pool) || nrow(init_pool) == 0L) {
    return(whep_carry_access(updated, leached, init_pool))
  }
  untouched <- !vctrs::vec_in(init_pool[part_key], updated[part_key])
  if (!any(untouched)) {
    return(whep_carry_access(updated, leached, init_pool))
  }
  dplyr::bind_rows(updated, init_pool[untouched, , drop = FALSE]) |>
    whep_carry_access(leached, init_pool)
}

.nb_summarise_part_flows <- function(leached) {
  flow_cols <- .nb_leaching_flow_cols()
  grp <- .nb_group_index(leached, ".row")
  sums <- .nb_sum_cols_gid(leached, flow_cols, grp$gid, grp$n, na_rm = FALSE)
  tibble::new_tibble(
    c(
      list(.row = grp$keys[[".row"]]),
      sums,
      list(
        method_leaching = .nb_stamp_by_group(
          leached$method_leaching,
          grp$gid,
          grp$n
        )
      )
    ),
    nrow = grp$n
  )
}

# The flows a Meisinger part returns, summed to its key.
.nb_leaching_flow_cols <- function() {
  c(
    "no3_n_t",
    "denitrification_n_t",
    "retained_profile_n_t",
    "retained_carried_in_n_t",
    "n2o_indirect_no3_n_t"
  )
}

# The columns of the joined balance a part carries into the cascade: the
# drivers Meisinger reads (and the drainage), no other balance term.
.nb_meisinger_driver_cols <- function(joined, drivers) {
  intersect(
    c(
      "climate",
      "irrig_cat",
      "land_use",
      "cn_input",
      "tillage",
      "som_share",
      "drainage_mm",
      "root_depth_cm",
      "soil_porosity",
      "soil_field_capacity"
    ),
    drivers
  )
}

# A key with no input part has no surplus (the surplus is at most the input)
# and no pool: its flows are structural zeros, stamped.
.nb_join_part_flows <- function(joined, flows) {
  out <- .nb_as_tibble(joined)
  n <- nrow(out)
  r_idx <- flows$.row
  for (col in .nb_leaching_flow_cols()) {
    vec <- numeric(n)
    if (length(r_idx) > 0L) {
      vec[r_idx] <- flows[[col]]
    }
    out[[col]] <- vec
  }
  ml <- rep("meisinger_drainage_no_input", n)
  if (length(r_idx) > 0L) {
    ml[r_idx] <- flows$method_leaching
  }
  out$method_leaching <- ml
  if (rlang::has_name(out, ".row")) {
    out$.row <- NULL
  }
  out
}

# Under the input-part split the balance gives each part its own fert_type;
# a fert_type in the supplied leaching drivers would name one source for a
# surplus of many.
.nb_check_no_fert_type <- function(joined) {
  if (!rlang::has_name(joined, "fert_type")) {
    return(invisible(joined))
  }
  cli::cli_abort(
    c(
      "{.code data$n_balance_leaching_drivers} carries {.field fert_type}.",
      i = "Meisinger leaching splits each key's surplus over its input
           fert_types itself; drop the column."
    ),
    class = "whep_leaching_fert_type_supplied"
  )
}

# n_balance_leaching_drivers is caller-supplied and documented as one row per
# balance key. Enforce that with a many-to-one join: a duplicate key would
# otherwise fan x out to more rows than the caller's balance-key-aligned
# drainage_mm vector, and calculate_n_leaching() would then either abort with
# a size-mismatch error far from the cause or (when the fanned count happens
# to match) bind drainage to the wrong cells silently, corrupting the
# leaching/denitrification partition. dplyr aborts here at the join instead,
# naming the offending row.
.nb_leaching_join <- function(x, drivers, key) {
  .nblp_left_join_m2o(x, drivers, .nb_driver_key(key, drivers))
}

# Five NUE ratios (the source implementation's balance parameters and NUE
# calculation): nue_std/nue_residues divide by N_input_std, nue_som/nue_useful
# by N_input_full, nue_full by N_input_SOM. These denominators are NOT
# collapsed into one shared variable -- the source genuinely uses two
# different conventions and this keeps them independently traceable.
.nb_nue <- function(x) {
  out <- .nb_as_tibble(x)
  std <- out$n_input_std_t
  full <- out$n_input_full_t
  out$nue_std <- .nb_ratio(out$prod_n_t, std)
  out$nue_residues <- .nb_ratio(out$n_output_residues_t, std)
  out$nue_som <- .nb_ratio(out$n_output_som_t, full)
  out$nue_useful <- .nb_ratio(out$n_output_useful_t, full)
  out$nue_full <- .nb_ratio(out$n_output_full_t, out$n_input_som_t)
  out
}

# A nutrient-use ratio is undefined when its input denominator is zero. Return
# NA rather than leaking NaN/Inf from output-only balance rows.
.nb_ratio <- function(numerator, denominator) {
  dplyr::if_else(
    !is.na(denominator) & denominator > 0,
    numerator / denominator,
    NA_real_
  )
}

# GWP/CO2e indicator: reuses .ghg_gwp_factors() (livestock_ghg_extension.R)
# and the 44/28 N2O-N to N2O conversion (crop_soil_n2o_extension.R's own
# .soil_n2o_factors()$n_to_n2o), matching this codebase's own kg-CO2e
# convention for impact_u/co2e_kg (tonnes N x 1000 -> kilograms).
.nb_gwp <- function(x, gwp) {
  gwp_n2o <- .ghg_gwp_factors(gwp)[["n2o"]]
  n_to_n2o <- .soil_n2o_factors()$n_to_n2o
  out <- .nb_as_tibble(x)
  out$total_gwp_co2e_kg <- (out$n2o_direct_n_t +
    out$n2o_indirect_nh3_n_t +
    out$n2o_indirect_no3_n_t) *
    n_to_n2o *
    gwp_n2o *
    1000
  out
}

# ---- Final resolution aggregation / column selection -----------------------

.nb_finalise <- function(x) {
  cols <- c(
    .nb_present_key(x),
    "area_ha",
    "n_input_full_t",
    "n_input_full_nosom_t",
    "n_input_std_t",
    "n_input_som_t",
    "n_input_for_n2o_t",
    "prod_n_t",
    "used_residue_n_t",
    "bedding_residue_n_t",
    "burnt_residue_n_t",
    "grazed_weeds_n_t",
    "som_sequestration_n_t",
    "n_output_residues_t",
    "n_output_som_t",
    "n_output_useful_t",
    "n_output_std_t",
    "n_output_full_t",
    "nh3_n_t",
    "n2o_direct_n_t",
    "no3_n_t",
    "denitrification_n_t",
    "retained_profile_n_t",
    intersect(
      c("retained_carried_in_n_t", "surface_runoff_n_t", "erosion_n_t"),
      names(x)
    ),
    "n2o_indirect_no3_n_t",
    "n2o_indirect_nh3_n_t",
    "n_balance_t",
    "surplus_t",
    "surplus_share",
    "nue_std",
    "nue_residues",
    "nue_som",
    "nue_useful",
    "nue_full",
    "total_gwp_co2e_kg",
    "method_nh3",
    "method_soil_n2o",
    "method_n2o_indirect_nh3",
    "method_leaching",
    "method_drivers",
    intersect(.nb_driver_cols(), names(x)),
    intersect(
      c(
        "method_windspeed",
        "method_regime",
        "method_regime_split",
        "method_residue_regime",
        "method_residue_anchor",
        "method_som_seq_allocation"
      ),
      names(x)
    ),
    intersect(.nb_input_method_cols(), names(x))
  )
  dplyr::select(x, dplyr::all_of(cols))
}

# The wet/dry class each balance row was priced on and how it was obtained,
# and the stamp of every other leaching driver, kept when the leaching drivers
# carry them (build_n_loss_drivers() does).
.nb_driver_cols <- function() {
  c(
    "moisture_regime",
    "method_moisture_regime",
    "climate_fill_km",
    "method_climate",
    "method_tillage",
    "method_som",
    "method_c_input",
    "method_drainage",
    "method_root_depth",
    "method_soil_hydraulic",
    "method_runoff",
    "method_image_gnm_runoff",
    "method_soil_texture_fao",
    "method_soil_drainage"
  )
}

# The method columns build_n_inputs() stamps on its rows, carried through to
# the balance so a published balance names the conventions that produced it.
# `method_deposition_scope` is here because DA-14 made deposition scope a
# choice: a territory-scope balance and a land-scope balance differ by about
# 1.4% of the deposition term and would otherwise be indistinguishable.
# `method_deposition` is the other deposition axis (whep#1105): which product
# the field itself came from. HaNi is measurably biased over Europe and the
# bias grows backwards in time (whep#1097/#1121), so a balance built on a
# corrected field and one built on raw HaNi have to be tellable apart.
#
# `method_human_population` and `method_human_kgn_cap` are here because the
# human term's population basis is a choice: per inhabitant on the WPP total,
# or per urban inhabitant on HYDE's urban count, which differ by the ratio of
# each country's urban share to the calibration one.
#
# `method_unattributed` is here for the same reason (whep#532): the nitrogen
# that reached agricultural land but no single crop is a real mass, and whether
# a balance spread it over cropland, over all agricultural land, or dropped it
# is not recoverable from the numbers.
#
# `intersect()`ed against the actual columns by the caller, so an `n_inputs`
# table supplied from an older build that predates a stamp still balances.
.nb_input_method_cols <- function() {
  c(
    "method_recycling_n",
    "method_synthetic",
    "method_deposition",
    "method_deposition_scope",
    "method_human_population",
    "method_human_kgn_cap",
    "method_unsupported",
    "method_manure",
    "method_unattributed"
  )
}

.nb_present_key <- function(x) {
  intersect(
    c("lon", "lat", "polity_code", "item_cbs_code", "water_regime", "year"),
    names(x)
  )
}

# ---- fert_type vocabulary bridge (documented mapping, see file header) ----

.nb_fert_type_map <- c(
  bnf = "BNF",
  recycling = "Recycling",
  manure_solid = "Solid",
  manure_liquid = "Liquid",
  excreta = "Excreta",
  deposition = "Deposition",
  human = "Human",
  som_mineralization = "SOM",
  synthetic = "Synthetic"
)

.nb_loss_fert_type <- function(fert_type) {
  unname(.nb_fert_type_map[fert_type])
}

# ---- Shared polity-native key helpers (whep#1674) --------------------------

# Boundary-1 territorial normaliser for N-balance and SJOS-N modules (#1674).
# Resolves `polity_col` once at entry via `.ensure_polity_key()` and strips
# `area_col` so internal joins and groupings run strictly on `(year,
# polity_code)`. When a legacy caller supplies `area_col` without `polity_col`,
# records the `(year, polity_code) -> area_code` boundary map and guards
# synthetic unmapped legacy test codes so internal joins never collide on NA.
.nb_enter_polity <- function(
  df,
  year_col = "year",
  polity_col = "polity_code",
  area_col = "area_code",
  legacy = NULL
) {
  has_only_area <- rlang::has_name(df, area_col) &&
    !rlang::has_name(df, polity_col)
  is_legacy <- if (is.null(legacy)) {
    has_only_area
  } else {
    isTRUE(legacy)
  }
  orig_pos <- match(area_col, names(df))
  out <- .ensure_polity_key(
    df,
    year_col = year_col,
    polity_col = polity_col,
    area_col = area_col
  ) |>
    .nb_as_tibble()
  map <- NULL
  if (rlang::has_name(out, area_col)) {
    raw_area <- out[[area_col]]
    if (has_only_area || is_legacy) {
      miss <- is.na(out[[polity_col]]) & !is.na(raw_area)
      if (any(miss)) {
        out[[polity_col]][miss] <- paste0(
          ".whep_unmapped_area_",
          raw_area[miss]
        )
      }
    }
    if (is_legacy) {
      map <- tibble::tibble(
        year = out[[year_col]],
        polity_code = out[[polity_col]],
        area_code = raw_area
      ) |>
        dplyr::distinct(.data$year, .data$polity_code, .keep_all = TRUE)
    }
    out <- dplyr::select(out, -dplyr::all_of(area_col))
    if (!is.na(orig_pos) && rlang::has_name(out, polity_col)) {
      out <- .nb_relocate_pos(out, polity_col, orig_pos)
    }
  }
  list(data = out, legacy = is_legacy, map = map)
}

# Restore legacy `area_col` at exit from a Boundary-1 map; no-op for native
# `polity_code` callers.
.nb_exit_polity <- function(
  df,
  entered,
  polity_col = "polity_code",
  area_col = "area_code",
  year_col = "year"
) {
  out <- .nb_as_tibble(df)
  if (!isTRUE(entered$legacy)) {
    return(out)
  }
  pos <- match(polity_col, names(out))
  if (is.null(entered$map) || nrow(entered$map) == 0L) {
    out[[area_col]] <- rep(NA_integer_, nrow(out))
  } else {
    idx <- match(
      paste(out[[year_col]], out[[polity_col]], sep = "\r"),
      paste(entered$map$year, entered$map$polity_code, sep = "\r")
    )
    out[[area_col]] <- entered$map$area_code[idx]
  }
  if (rlang::has_name(out, polity_col)) {
    out <- dplyr::select(out, -dplyr::all_of(polity_col))
  }
  if (!is.na(pos)) {
    out <- .nb_relocate_pos(out, area_col, pos)
  }
  out
}

.nb_exit_retained_pool <- function(pool, entered) {
  if (is.null(pool)) {
    return(NULL)
  }
  out <- .nb_as_tibble(pool)
  if (!isTRUE(entered$legacy) || !rlang::has_name(out, "polity_code")) {
    return(out)
  }
  pos <- match("polity_code", names(out))
  pol_vec <- out$polity_code
  if (is.null(entered$map) || nrow(entered$map) == 0L) {
    out$area_code <- rep(NA_integer_, nrow(out))
  } else {
    idx <- match(pol_vec, entered$map$polity_code)
    out$area_code <- entered$map$area_code[idx]
  }
  out <- dplyr::select(out, -"polity_code") |>
    .nb_relocate_pos("area_code", pos) |>
    whep_carry_access(pool)
  key_cols <- setdiff(names(out), "retained_profile_n_t")
  if (nrow(out) > 1L && vctrs::vec_duplicate_any(out[key_cols])) {
    yr_score <- rep(-Inf, nrow(out))
    if (
      is.data.frame(entered$map) &&
        nrow(entered$map) > 0L &&
        rlang::has_name(entered$map, "year")
    ) {
      m_yr <- as.double(entered$map$year)
      m_pol <- entered$map$polity_code
      ok_m <- !is.na(m_yr) & !is.na(m_pol)
      if (any(ok_m)) {
        dt_m <- data.table::setDT(list(p = m_pol[ok_m], y = m_yr[ok_m]))
        mx <- dt_m[, lapply(.SD, max), by = "p", .SDcols = "y"]
        hit_m <- match(pol_vec, mx[["p"]])
        yr_score[!is.na(hit_m)] <- mx[["y"]][hit_m[!is.na(hit_m)]]
      }
    }
    ord <- order(yr_score, decreasing = TRUE)
    out <- out[ord, , drop = FALSE]
    keep <- vctrs::vec_duplicate_id(out[key_cols]) == seq_len(nrow(out))
    out <- out[keep, , drop = FALSE] |>
      whep_carry_access(pool)
  }
  out
}

.nb_relocate_pos <- function(df, col, pos) {
  if (pos <= 1L) {
    return(dplyr::relocate(df, dplyr::all_of(col), .before = 1L))
  }
  others <- setdiff(names(df), col)
  target <- others[min(pos - 1L, length(others))]
  dplyr::relocate(df, dplyr::all_of(col), .after = dplyr::all_of(target))
}

.nb_merge_polity_maps <- function(...) {
  maps <- purrr::compact(list(...))
  if (length(maps) == 0L) {
    return(NULL)
  }
  dplyr::bind_rows(maps) |>
    dplyr::distinct(.data$year, .data$polity_code, .keep_all = TRUE)
}

# Resolve a manure/intake `territory` vector (native `polity_code`, stringified
# integer FAOSTAT `area_code`, or deprecated `iso3c` literal) to `polity_code`.
.nb_territory_to_polity <- function(territory, year) {
  out <- as.character(territory)
  if (length(out) == 0L) {
    return(out)
  }
  trimmed <- trimws(out)
  is_int <- !is.na(out) & grepl("^[0-9]+$", trimmed)
  is_iso3 <- !is.na(out) & !is_int & grepl("^[A-Za-z]{3}$", trimmed)
  to_resolve <- is_int | is_iso3
  if (!any(to_resolve)) {
    return(out)
  }
  area_int <- .manure_territory_to_area_code(trimmed[to_resolve])
  resolved <- .nb_enter_polity(
    tibble::tibble(
      area_code = area_int,
      year = as.integer(year[to_resolve])
    ),
    legacy = TRUE
  )$data
  out[to_resolve] <- resolved$polity_code
  out
}

# Finalise reporting-polity metadata and validity on a balance output.
# Legacy `area_code`-keyed tables run through the exact existing resolver;
# native `polity_code`-keyed tables (no `area_code`) skip area_code round-trip.
.balance_polity_tail <- function(table, polity_validity = NULL) {
  out <- .nb_as_tibble(table)
  if (rlang::has_name(out, "area_code")) {
    if (is.null(polity_validity)) {
      return(.add_reporting_polity_columns(out))
    }
    return(.resolve_polity_validity(out, polity_validity))
  }
  if (is.null(polity_validity)) {
    return(out)
  }
  .apply_polity_validity(out, polity_validity, attach_flag = TRUE)
}

# ---- Vectorized balance helpers (.nblp_*) ----------------------------------

.nblp_nbs_spread <- function(seq_n, weights, key, cell_key) {
  seq_n <- .nb_as_tibble(seq_n)
  weights <- .nb_as_tibble(weights)
  empty_alloc <- weights[0L, key, drop = FALSE]
  empty_alloc$som_sequestration_n_t <- double()
  empty_alloc <- whep_carry_access(empty_alloc, seq_n, weights)
  valid_w <- is.finite(weights$area_ha) & weights$area_ha > 0
  if (!any(valid_w)) {
    return(list(allocated = empty_alloc, unmatched_idx = seq_len(nrow(seq_n))))
  }
  weights <- weights[valid_w, , drop = FALSE]
  w_to_s <- vctrs::vec_match(weights[cell_key], seq_n[cell_key])
  hit <- which(!is.na(w_to_s))
  if (length(hit) == 0L) {
    return(list(allocated = empty_alloc, unmatched_idx = seq_len(nrow(seq_n))))
  }
  s_idx <- w_to_s[hit]
  w_area <- as.double(weights$area_ha[hit])
  dt <- data.table::setDT(list(.nbs_id = s_idx, area_ha = w_area))
  tot <- dt[, lapply(.SD, sum), by = ".nbs_id", .SDcols = "area_ha"]
  denom_vec <- numeric(nrow(seq_n))
  denom_vec[tot[[".nbs_id"]]] <- tot[["area_ha"]]
  alloc_n <- as.double(seq_n$som_sequestration_n_t[s_idx]) *
    w_area /
    denom_vec[s_idx]
  # Preserve original inner_join(indexed, weights) row order (ordered by s_idx, then hit)
  ord <- order(s_idx, hit)
  out_cols <- lapply(key, \(col) weights[[col]][hit[ord]]) |>
    rlang::set_names(key)
  out_cols$som_sequestration_n_t <- alloc_n[ord]
  allocated <- tibble::new_tibble(out_cols, nrow = length(hit)) |>
    whep_carry_access(seq_n, weights)
  seen <- logical(nrow(seq_n))
  seen[tot[[".nbs_id"]]] <- TRUE
  list(allocated = allocated, unmatched_idx = which(!seen))
}

.nblp_nb_merge_term <- function(x, term, key) {
  x <- .nb_as_tibble(x)
  term <- .nb_as_tibble(term)
  x_non_key <- setdiff(names(x), key)
  t_non_key <- setdiff(names(term), key)
  same_types <- identical(
    unname(lapply(x[key], vctrs::vec_ptype)),
    unname(lapply(term[key], vctrs::vec_ptype))
  )
  dup_x <- nrow(x) > 1L && vctrs::vec_duplicate_any(x[key])
  dup_t <- nrow(term) > 1L && vctrs::vec_duplicate_any(term[key])
  if (
    length(intersect(x_non_key, t_non_key)) > 0L ||
      !same_types ||
      dup_x ||
      dup_t
  ) {
    return(
      dplyr::full_join(x, term, by = key) |>
        dplyr::mutate(dplyr::across(
          !dplyr::all_of(key) & dplyr::where(is.numeric),
          \(v) tidyr::replace_na(v, 0)
        )) |>
        whep_carry_access(x, term)
    )
  }
  n_x <- nrow(x)
  m_tx <- if (nrow(term) > 0L && n_x > 0L) {
    vctrs::vec_match(term[key], x[key])
  } else {
    rep(NA_integer_, nrow(term))
  }
  matched <- !is.na(m_tx)
  new_t <- which(!matched)
  n_new <- length(new_t)
  n_tot <- n_x + n_new
  cols <- vector("list", length(names(x)) + length(t_non_key))
  names(cols) <- c(names(x), t_non_key)
  for (col in names(x)) {
    vx <- x[[col]]
    is_k <- col %in% key
    if (n_new == 0L) {
      if (!is_k && is.numeric(vx) && anyNA(vx)) {
        vx[is.na(vx)] <- if (is.integer(vx)) 0L else 0
      }
      cols[[col]] <- vx
    } else if (is_k) {
      cols[[col]] <- c(vx, term[[col]][new_t])
    } else if (is.numeric(vx)) {
      z <- if (is.integer(vx)) 0L else 0
      if (anyNA(vx)) {
        vx[is.na(vx)] <- z
      }
      cols[[col]] <- c(vx, rep(z, n_new))
    } else {
      cols[[col]] <- c(vx, vctrs::vec_init(vx, n_new))
    }
  }
  for (col in t_non_key) {
    vt <- term[[col]]
    if (is.numeric(vt)) {
      z <- if (is.integer(vt)) 0L else 0
      out_v <- rep(z, n_tot)
      if (any(matched)) {
        mv <- vt[matched]
        if (anyNA(mv)) {
          mv[is.na(mv)] <- z
        }
        out_v[m_tx[matched]] <- mv
      }
      if (n_new > 0L) {
        nv <- vt[new_t]
        if (anyNA(nv)) {
          nv[is.na(nv)] <- z
        }
        out_v[seq.int(n_x + 1L, n_tot)] <- nv
      }
      cols[[col]] <- out_v
    } else {
      out_v <- vctrs::vec_init(vt, n_tot)
      if (any(matched)) {
        out_v[m_tx[matched]] <- vt[matched]
      }
      if (n_new > 0L) {
        out_v[seq.int(n_x + 1L, n_tot)] <- vt[new_t]
      }
      cols[[col]] <- out_v
    }
  }
  tibble::new_tibble(cols, nrow = n_tot) |>
    whep_carry_access(x, term)
}

.nblp_left_join_m2o <- function(x, y, by) {
  x <- .nb_as_tibble(x)
  y <- .nb_as_tibble(y)
  y_extra <- setdiff(names(y), by)
  same_types <- identical(
    unname(lapply(x[by], vctrs::vec_ptype)),
    unname(lapply(y[by], vctrs::vec_ptype))
  )
  if (
    length(intersect(setdiff(names(x), by), y_extra)) > 0L ||
      !same_types
  ) {
    return(
      dplyr::left_join(x, y, by = by, relationship = "many-to-one") |>
        whep_carry_access(x, y)
    )
  }
  out <- x
  idx <- if (nrow(out) > 0L && nrow(y) > 0L) {
    loc <- tryCatch(
      vctrs::vec_locate_matches(
        out[by],
        y[by],
        relationship = "many-to-one"
      ),
      error = function(e) NULL
    )
    if (is.null(loc)) {
      return(
        dplyr::left_join(x, y, by = by, relationship = "many-to-one") |>
          whep_carry_access(x, y)
      )
    }
    loc$haystack
  } else {
    rep(NA_integer_, nrow(out))
  }
  if (length(y_extra) == 0L) {
    return(whep_carry_access(out, x, y))
  }
  for (col in y_extra) {
    out[[col]] <- y[[col]][idx]
  }
  whep_carry_access(out, x, y)
}

.nblp_nb_attach_losses <- function(
  x,
  losses,
  key,
  method_nh3,
  no_loss,
  carry_wind
) {
  out <- .nb_as_tibble(x)
  losses <- .nb_as_tibble(losses)
  n <- nrow(out)
  idx <- if (n > 0L && nrow(losses) > 0L) {
    vctrs::vec_match(out[key], losses[key])
  } else {
    rep(NA_integer_, n)
  }
  hit <- !is.na(idx)
  nh3 <- numeric(n)
  n2o_dir <- numeric(n)
  n2o_ind <- numeric(n)
  m_nh3 <- rep(method_nh3, n)
  m_soil <- rep(no_loss$soil, n)
  m_ind <- rep(no_loss$indirect, n)
  if (any(hit)) {
    h_idx <- idx[hit]
    v_nh3 <- as.double(losses$nh3_n_t[h_idx])
    v_dir <- as.double(losses$n2o_direct_n_t[h_idx])
    v_ind <- as.double(losses$n2o_indirect_nh3_n_t[h_idx])
    nh3[hit] <- dplyr::if_else(is.na(v_nh3), 0, v_nh3)
    n2o_dir[hit] <- dplyr::if_else(is.na(v_dir), 0, v_dir)
    n2o_ind[hit] <- dplyr::if_else(is.na(v_ind), 0, v_ind)
    v_mnh3 <- as.character(losses$method_nh3[h_idx])
    v_msoil <- as.character(losses$method_soil_n2o[h_idx])
    v_mind <- as.character(losses$method_n2o_indirect_nh3[h_idx])
    m_nh3[hit] <- dplyr::if_else(is.na(v_mnh3), method_nh3, v_mnh3)
    m_soil[hit] <- dplyr::if_else(is.na(v_msoil), no_loss$soil, v_msoil)
    m_ind[hit] <- dplyr::if_else(is.na(v_mind), no_loss$indirect, v_mind)
  }
  out$nh3_n_t <- nh3
  out$n2o_direct_n_t <- n2o_dir
  out$n2o_indirect_nh3_n_t <- n2o_ind
  out$method_nh3 <- m_nh3
  out$method_soil_n2o <- m_soil
  out$method_n2o_indirect_nh3 <- m_ind
  if (carry_wind) {
    m_wind <- rep("lpjml_no_loss_row", n)
    if (any(hit) && rlang::has_name(losses, "method_windspeed")) {
      v_w <- as.character(losses$method_windspeed[idx[hit]])
      m_wind[hit] <- dplyr::if_else(is.na(v_w), "lpjml_no_loss_row", v_w)
    }
    out$method_windspeed <- m_wind
  }
  whep_carry_access(out, x, losses)
}

.nblp_density_c_input <- function(out, item_grp) {
  out <- .nb_as_tibble(out)
  if (!rlang::has_name(out, "c_input_mgc_ha")) {
    return(out)
  }
  if (!rlang::has_name(out, "method_c_input")) {
    out$method_c_input <- rep(NA_character_, nrow(out))
  }
  c_in <- out$c_input_t
  c_dens <- out$c_input_mgc_ha
  dense <- is.na(c_in) & !is.na(c_dens)
  if (any(dense) && !rlang::has_name(out, "area_ha")) {
    cli::cli_abort(
      "The leaching drivers carry a carbon input density, and the balance
       rows have no {.field area_ha} to put it on.",
      class = "whep_n_balance_c_input"
    )
  }
  if (!any(dense)) {
    out$c_input_mgc_ha <- NULL
    return(out)
  }
  ha_sums <- .nb_sum_cols_gid(
    out,
    "area_ha",
    item_grp$gid,
    item_grp$n,
    na_rm = FALSE
  )[["area_ha"]]
  item_ha <- ha_sums[item_grp$gid]
  has_area <- !is.na(item_ha) & item_ha > 0
  out$c_input_t <- dplyr::if_else(
    dense & has_area,
    c_dens * item_ha,
    c_in
  )
  mc <- as.character(out$method_c_input)
  no_area <- dense & !has_area
  if (any(no_area)) {
    mc[no_area] <- .nb_append_stamp(mc[no_area], "no_area")
  }
  out$method_c_input <- mc
  out$c_input_mgc_ha <- NULL
  out
}

.nblp_fallback_cn_input <- function(rows, item_grp) {
  rows <- .nb_as_tibble(rows)
  if (!rlang::has_name(rows, "method_c_input")) {
    rows$method_c_input <- rep(NA_character_, nrow(rows))
  }
  open <- is.na(rows$c_input_t) &
    !is.na(rows$item_cbs_code) &
    !is.na(rows$.item_n_t) &
    rows$.item_n_t > 0
  if (!any(open)) {
    return(rows)
  }
  own_rows <- which(!is.na(rows$cn_input))
  if (length(own_rows) > 0L) {
    own_keep <- own_rows[!duplicated(item_grp$gid[own_rows])]
    own_df <- tibble::new_tibble(
      list(
        polity_code = rows$polity_code[own_keep],
        item_cbs_code = rows$item_cbs_code[own_keep],
        year = rows$year[own_keep],
        c_input_t = as.double(rows$c_input_t[own_keep]),
        .item_n_t = as.double(rows$.item_n_t[own_keep])
      ),
      nrow = length(own_keep)
    )
    p_grp <- .nb_group_index(own_df, c("polity_code", "item_cbs_code", "year"))
    p_sums <- .nb_sum_cols_gid(
      own_df,
      c("c_input_t", ".item_n_t"),
      p_grp$gid,
      p_grp$n,
      na_rm = FALSE
    )
    p_cn <- p_sums[["c_input_t"]] / p_sums[[".item_n_t"]]
    g_grp <- .nb_group_index(own_df, c("item_cbs_code", "year"))
    g_sums <- .nb_sum_cols_gid(
      own_df,
      c("c_input_t", ".item_n_t"),
      g_grp$gid,
      g_grp$n,
      na_rm = FALSE
    )
    g_cn <- g_sums[["c_input_t"]] / g_sums[[".item_n_t"]]
    open_idx <- which(open)
    p_hit <- vctrs::vec_match(
      rows[open_idx, c("polity_code", "item_cbs_code", "year"), drop = FALSE],
      p_grp$keys
    )
    g_hit <- vctrs::vec_match(
      rows[open_idx, c("item_cbs_code", "year"), drop = FALSE],
      g_grp$keys
    )
    val_p <- p_cn[p_hit]
    val_g <- g_cn[g_hit]
    use_p <- !is.na(val_p)
    use_g <- !use_p & !is.na(val_g)
    cn <- rows$cn_input
    mc <- as.character(rows$method_c_input)
    if (any(use_p)) {
      ii <- open_idx[use_p]
      cn[ii] <- val_p[use_p]
      mc[ii] <- .nb_append_stamp(mc[ii], "polity_item_cn")
    }
    if (any(use_g)) {
      ii <- open_idx[use_g]
      cn[ii] <- val_g[use_g]
      mc[ii] <- .nb_append_stamp(mc[ii], "global_item_cn")
    }
    rows$cn_input <- cn
    rows$method_c_input <- mc
  }
  .nb_check_cn_input(rows, open)
}

.nblp_meisinger_parts_tbl <- function(joined, key, stay, types, init_pool) {
  joined <- .nb_as_tibble(joined)
  if (!is.null(init_pool)) {
    init_pool <- .nb_as_tibble(init_pool)
  }
  n_rows <- nrow(joined)
  type_names <- names(types)
  type_labels <- unname(types)
  n_types <- length(types)
  drivers <- setdiff(
    names(joined),
    c(type_names, "n_surplus_t", "n_input_full_t", key, "fert_type")
  )
  drv_cols <- .nb_meisinger_driver_cols(joined, drivers)
  if (!is.null(init_pool) && nrow(init_pool) > 0L) {
    known <- init_pool$fert_type %in% type_labels
    if (!all(known)) {
      bad <- unique(init_pool$fert_type[!known])
      cli::cli_abort(
        c(
          "Unknown {.field fert_type} in {.arg initial_retained_pool}:
           {.val {bad}}.",
          i = "Expected one of {.val {type_labels}}."
        ),
        class = "whep_leaching_initial_pool"
      )
    }
  }
  if (n_rows == 0L) {
    cols <- c(
      list(.row = integer()),
      lapply(key, \(col) joined[[col]]) |> rlang::set_names(key),
      list(fert_type = character(), n_surplus_t = double()),
      lapply(drv_cols, \(col) joined[[col]]) |> rlang::set_names(drv_cols)
    )
    return(tibble::new_tibble(cols, nrow = 0L))
  }
  stay_grp <- .nb_group_index(joined, stay)
  stay_gid <- stay_grp$gid
  n_stay <- stay_grp$n
  init_by_type <- vector("list", n_types)
  if (!is.null(init_pool) && nrow(init_pool) > 0L) {
    s_hit <- vctrs::vec_match(init_pool[stay], stay_grp$keys)
    t_hit <- match(init_pool$fert_type, type_labels)
    ok <- !is.na(s_hit)
    if (any(ok)) {
      for (k in seq_len(n_types)) {
        init_by_type[[k]] <- s_hit[ok & t_hit == k]
      }
    }
  }
  n_mat <- matrix(0, nrow = n_types, ncol = n_rows)
  act_mat <- matrix(FALSE, nrow = n_types, ncol = n_rows)
  for (k in seq_len(n_types)) {
    v <- as.double(joined[[type_names[[k]]]])
    if (any(!is.na(v) & v < 0)) {
      cli::cli_abort(
        "Negative nitrogen input in {.field {type_names[[k]]}}: \\
         all per-source nitrogen inputs must be non-negative.",
        class = "whep_n_balance_negative_input"
      )
    }
    n_mat[k, ] <- dplyr::if_else(is.na(v), 0, v)
    active_stay <- logical(n_stay)
    pos <- !is.na(v) & v > 0
    if (any(pos)) {
      active_stay[stay_gid[pos]] <- TRUE
    }
    if (length(init_by_type[[k]]) > 0L) {
      active_stay[init_by_type[[k]]] <- TRUE
    }
    if (any(active_stay)) {
      act_mat[k, ] <- active_stay[stay_gid]
    }
  }
  hits <- which(act_mat)
  n_parts <- length(hits)
  row_idx <- ((hits - 1L) %/% n_types) + 1L
  type_idx <- ((hits - 1L) %% n_types) + 1L
  part_n <- n_mat[hits]
  full_n <- as.double(joined$n_input_full_t)[row_idx]
  surp <- as.double(joined$n_surplus_t)[row_idx]
  part_surp <- dplyr::if_else(
    !is.na(full_n) & full_n > 0,
    surp * part_n / full_n,
    0
  )
  cols <- c(
    list(.row = row_idx),
    lapply(key, \(col) joined[[col]][row_idx]) |> rlang::set_names(key),
    list(fert_type = type_labels[type_idx], n_surplus_t = part_surp),
    lapply(drv_cols, \(col) joined[[col]][row_idx]) |>
      rlang::set_names(drv_cols)
  )
  tibble::new_tibble(cols, nrow = n_parts)
}

# ---- Example fixture -------------------------------------------------------

# Constructed to close exactly by design: n_input_full_t == n_output_full_t
# (n_balance_t = 0, surplus_t = 0), so no SOM cap engages, the Meisinger
# leaching partition closes (12 + 3 + 0 == 0 + 15 carried in), and
# n_input_full_t != n_input_som_t so nue_som/nue_useful vs nue_full exercise
# different denominators.
.example_nitrogen_balance <- function() {
  tibble::tribble(
    ~polity_code,
    ~item_cbs_code,
    ~year,
    ~area_ha,
    ~n_input_full_t,
    ~n_input_full_nosom_t,
    ~n_input_std_t,
    ~n_input_som_t,
    ~n_input_for_n2o_t,
    ~prod_n_t,
    ~used_residue_n_t,
    ~bedding_residue_n_t,
    ~burnt_residue_n_t,
    ~grazed_weeds_n_t,
    ~som_sequestration_n_t,
    ~n_output_residues_t,
    ~n_output_som_t,
    ~n_output_useful_t,
    ~n_output_std_t,
    ~n_output_full_t,
    ~nh3_n_t,
    ~n2o_direct_n_t,
    ~no3_n_t,
    ~denitrification_n_t,
    ~retained_profile_n_t,
    ~retained_carried_in_n_t,
    ~n2o_indirect_no3_n_t,
    ~n2o_indirect_nh3_n_t,
    ~n_balance_t,
    ~surplus_t,
    ~surplus_share,
    ~nue_std,
    ~nue_residues,
    ~nue_som,
    ~nue_useful,
    ~nue_full,
    ~total_gwp_co2e_kg,
    ~method_nh3,
    ~method_soil_n2o,
    ~method_n2o_indirect_nh3,
    ~method_leaching,
    ~method_drivers,
    "AUS-1901-2025",
    2511L,
    2020L,
    120,
    100,
    98,
    98,
    99,
    97,
    40,
    10,
    0,
    5,
    8,
    2,
    50,
    42,
    60,
    48,
    100,
    35,
    1.5,
    12,
    3,
    0,
    15,
    0.132,
    0.49,
    0,
    0,
    0,
    40 / 98,
    50 / 98,
    42 / 100,
    60 / 100,
    100 / 99,
    (1.5 + 0.49 + 0.132) * (44 / 28) * 273 * 1000,
    "manner",
    "ipcc2019_wet_dry",
    "ipcc2019_wet_dry",
    paste0(
      "meisinger_drainage;swat_mixing;none_retention;",
      "initial_pool_steady_state"
    ),
    "supplied"
  ) |>
    .add_reporting_polity_columns()
}
