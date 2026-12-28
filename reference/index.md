# Package index

## Direct livestock water

- [`as_annual_livestock_water()`](https://eduaguilera.github.io/whep/reference/as_annual_livestock_water.md)
  : Validate annual livestock consumption against cohort exposure.
- [`calculate_livestock_water()`](https://eduaguilera.github.io/whep/reference/calculate_livestock_water.md)
  : Account for cohort-specific direct livestock water.
- [`estimate_dairy_drinking()`](https://eduaguilera.github.io/whep/reference/estimate_dairy_drinking.md)
  : Estimate free drinking intake of lactating dairy cows.

## Build datasets

Build full datasets from raw FAOSTAT inputs. These functions orchestrate
reading, gap-filling, historical extension, and balance validation.

- [`build_primary_production()`](https://eduaguilera.github.io/whep/reference/build_primary_production.md)
  : Build primary production dataset
- [`supplement_french_dom_crops()`](https://eduaguilera.github.io/whep/reference/supplement_french_dom_crops.md)
  : Fold external French overseas departments crop supplement into
  France
- [`build_crop_residues()`](https://eduaguilera.github.io/whep/reference/build_crop_residues.md)
  : Build gross crop residues from primary production
- [`build_historical_land_areas()`](https://eduaguilera.github.io/whep/reference/build_historical_land_areas.md)
  : Build a pre-1962 land series measured on each year's own borders
- [`build_commodity_balances()`](https://eduaguilera.github.io/whep/reference/build_commodity_balances.md)
  : Build commodity balance sheets
- [`cbs_options()`](https://eduaguilera.github.io/whep/reference/cbs_options.md)
  : Configure commodity balance sheet policy options
- [`carve_cereal_bran()`](https://eduaguilera.github.io/whep/reference/carve_cereal_bran.md)
  : Carve cereal milling bran from CBS food into Brans feed
- [`build_processing_coefs()`](https://eduaguilera.github.io/whep/reference/build_processing_coefs.md)
  : Build processing coefficients
- [`build_detailed_trade()`](https://eduaguilera.github.io/whep/reference/build_detailed_trade.md)
  : Build detailed bilateral trade matrix
- [`build_trade_prices()`](https://eduaguilera.github.io/whep/reference/build_trade_prices.md)
  : Build global trade prices
- [`build_primary_prices()`](https://eduaguilera.github.io/whep/reference/build_primary_prices.md)
  : Build primary item prices
- [`build_cbs_prices()`](https://eduaguilera.github.io/whep/reference/build_cbs_prices.md)
  : Build CBS item prices

## Panel imputation and balance reconciliation

Imputation provenance and domain registries, empirical observation
reliability, precision-weighted multi-source pooling, Step 0 missingness
classification, 1D hierarchical state-space panel imputation, temporal
disaggregation and historical census benchmarking, hierarchical
donor-share imputation, multi-candidate dispatch and headline selection,
multi-source overlap splicing, masking benchmarks, conformal uncertainty
calibration, and exact bounded Stone-Byron balance reconciliation.

- [`read_imputation_methods()`](https://eduaguilera.github.io/whep/reference/read_imputation_methods.md)
  : Read the imputation source-to-method provenance registry
- [`read_imputation_catalogue()`](https://eduaguilera.github.io/whep/reference/read_imputation_catalogue.md)
  : Read the WHEP imputation method catalogue
- [`read_flag_reliability()`](https://eduaguilera.github.io/whep/reference/read_flag_reliability.md)
  : Read the canonical flag-reliability prior registry
- [`read_structural_zeros()`](https://eduaguilera.github.io/whep/reference/read_structural_zeros.md)
  : Read the documented structural-zero and not-applicable domain rules
- [`diagnose_zero_fills()`](https://eduaguilera.github.io/whep/reference/diagnose_zero_fills.md)
  : Diagnose structural zeros and undocumented zero-fills in panel
  tables
- [`validate_imputation_registries()`](https://eduaguilera.github.io/whep/reference/validate_imputation_registries.md)
  : Validate cross-registry integrity of the WHEP imputation registries
- [`default_flag_reliability()`](https://eduaguilera.github.io/whep/reference/default_flag_reliability.md)
  : Return default log-scale observation reliability by data flag
- [`estimate_source_reliability()`](https://eduaguilera.github.io/whep/reference/estimate_source_reliability.md)
  : Estimate empirical log-scale reliability between two sources or
  vintages
- [`pool_sources_precision()`](https://eduaguilera.github.io/whep/reference/pool_sources_precision.md)
  : Pool multiple data sources using inverse-variance precision weights
- [`classify_panel_cells()`](https://eduaguilera.github.io/whep/reference/classify_panel_cells.md)
  : Classify panel cells before temporal imputation
- [`impute_whep_panel()`](https://eduaguilera.github.io/whep/reference/impute_whep_panel.md)
  : Impute missing values in a WHEP panel dataset
- [`disaggregate_benchmark_series()`](https://eduaguilera.github.io/whep/reference/disaggregate_benchmark_series.md)
  : Disaggregate and benchmark panel series against historical censuses
- [`fill_donor_share()`](https://eduaguilera.github.io/whep/reference/fill_donor_share.md)
  : Impute missing panel cells from hierarchical L1-L5 donor pools
- [`impute_series()`](https://eduaguilera.github.io/whep/reference/impute_series.md)
  : Dispatch multiple imputation candidates across a WHEP panel
- [`select_headline()`](https://eduaguilera.github.io/whep/reference/select_headline.md)
  : Select a per-cell headline series from multi-candidate imputations
- [`compute_aggregate_flags()`](https://eduaguilera.github.io/whep/reference/compute_aggregate_flags.md)
  : Compute aggregate quality flags for grouped WHEP totals
- [`diagnose_headline_policy()`](https://eduaguilera.github.io/whep/reference/diagnose_headline_policy.md)
  : Diagnose headline selection and beyond-cap policies side by side
- [`splice_panel_sources()`](https://eduaguilera.github.io/whep/reference/splice_panel_sources.md)
  : Splice historical and modern panel data sources across an overlap
  window
- [`build_backcast_drivers()`](https://eduaguilera.github.io/whep/reference/build_backcast_drivers.md)
  : Build pre-1961 backcast driver candidates on polity-year panels
- [`benchmark_panel_model()`](https://eduaguilera.github.io/whep/reference/benchmark_panel_model.md)
  : Benchmark panel imputation methods via real-data masking
- [`benchmark_driver_candidates()`](https://eduaguilera.github.io/whep/reference/benchmark_driver_candidates.md)
  : Benchmark pre-1961 driver candidates head-to-head via
  benchmark_panel_model
- [`calibrate_panel_sd()`](https://eduaguilera.github.io/whep/reference/calibrate_panel_sd.md)
  : Calibrate panel imputation uncertainty from benchmark errors
- [`reconcile_balance_block()`](https://eduaguilera.github.io/whep/reference/reconcile_balance_block.md)
  : Reconcile a single linear accounting balance with box bounds.
- [`reconcile_balance_multi()`](https://eduaguilera.github.io/whep/reference/reconcile_balance_multi.md)
  : Reconcile multiple coupled linear balances with box bounds.
- [`reconcile_cbs_balances()`](https://eduaguilera.github.io/whep/reference/reconcile_cbs_balances.md)
  : Reconcile commodity balance sheet rows with Stone-Byron GLS.
- [`diagnose_balance_truncation()`](https://eduaguilera.github.io/whep/reference/diagnose_balance_truncation.md)
  : Diagnose post-balance truncation uncertainty on commodity balance
  sheets.
- [`reconcile_processing_chain()`](https://eduaguilera.github.io/whep/reference/reconcile_processing_chain.md)
  : Reconcile coupled commodity processing chains with bounded outer
  iterations
- [`diagnose_processing_reconcile()`](https://eduaguilera.github.io/whep/reference/diagnose_processing_reconcile.md)
  : Diagnose bilinear processing reconciliation and convergence policies
- [`reconcile_trade_matrix()`](https://eduaguilera.github.io/whep/reference/reconcile_trade_matrix.md)
  : Reconcile bilateral trade mirrors and world trade balances
- [`benchmark_trade_mirror()`](https://eduaguilera.github.io/whep/reference/benchmark_trade_mirror.md)
  : Benchmark bilateral trade mirror reconciliation on masked flows

## Spatialization

Disaggregate country-level agricultural data to a 0.5-degree grid.
[`run_spatialize()`](https://eduaguilera.github.io/whep/reference/run_spatialize.md)
wraps
[`build_gridded_landuse()`](https://eduaguilera.github.io/whep/reference/build_gridded_landuse.md)
with named presets (LPJmL-faithful vs full WHEP) for direct cross-model
comparison.

- [`run_spatialize()`](https://eduaguilera.github.io/whep/reference/run_spatialize.md)
  : Run the gridded land-use spatialization pipeline
- [`prepare_polity_crop_inputs()`](https://eduaguilera.github.io/whep/reference/prepare_polity_crop_inputs.md)
  : Prepare crop inputs on source reporting polities
- [`build_gridded_landuse()`](https://eduaguilera.github.io/whep/reference/build_gridded_landuse.md)
  : Build gridded landuse dataset
- [`build_gridded_crop_yield()`](https://eduaguilera.github.io/whep/reference/build_gridded_crop_yield.md)
  : Build mass-conserving gridded crop yields
- [`build_gridded_livestock()`](https://eduaguilera.github.io/whep/reference/build_gridded_livestock.md)
  : Build gridded livestock dataset
- [`default_irrig_rf_ratios()`](https://eduaguilera.github.io/whep/reference/default_irrig_rf_ratios.md)
  : Default irrigated-to-rainfed crop ratio table
- [`map_irrig_rf_ratios()`](https://eduaguilera.github.io/whep/reference/map_irrig_rf_ratios.md)
  : Map irrigated-to-rainfed CFT ratios onto crop items
- [`diagnose_irrig_rf_coverage()`](https://eduaguilera.github.io/whep/reference/diagnose_irrig_rf_coverage.md)
  : Diagnose irrigated-to-rainfed ratio coverage across crop items
- [`diagnose_grid_polity_shift()`](https://eduaguilera.github.io/whep/reference/diagnose_grid_polity_shift.md)
  : Diagnose area shifts and polity coverage between centroid and
  fraction grids
- [`diagnose_spatialize_expansion()`](https://eduaguilera.github.io/whep/reference/diagnose_spatialize_expansion.md)
  : Diagnose capacity-overflow cell expansion in gridded landuse
  spatialization
- [`read_glw_density()`](https://eduaguilera.github.io/whep/reference/read_glw_density.md)
  : Read GLW3 gridded livestock counts on WHEP's 0.5-degree grid
- [`admin_shares_prototype()`](https://eduaguilera.github.io/whep/reference/admin_shares_prototype.md)
  : The admin-shares zero-row prototype
- [`admin_shares_schema()`](https://eduaguilera.github.io/whep/reference/admin_shares_schema.md)
  : The admin-shares table contract
- [`ensure_admin_shares()`](https://eduaguilera.github.io/whep/reference/ensure_admin_shares.md)
  : Complete a table to the admin-shares contract
- [`read_admin_stats_nass()`](https://eduaguilera.github.io/whep/reference/read_admin_stats_nass.md)
  : Read United States state or county agricultural statistics from NASS
- [`read_admin_stats_eurostat()`](https://eduaguilera.github.io/whep/reference/read_admin_stats_eurostat.md)
  : Read Eurostat regional crop and livestock statistics
- [`read_admin_stats_sidra()`](https://eduaguilera.github.io/whep/reference/read_admin_stats_sidra.md)
  : Read Brazilian state agricultural statistics from IBGE SIDRA
- [`read_admin_family()`](https://eduaguilera.github.io/whep/reference/read_admin_family.md)
  : Read the per-family subnational admin-statistics pins
- [`read_admin_shares()`](https://eduaguilera.github.io/whep/reference/read_admin_shares.md)
  : Read the assembled subnational admin-shares pin
- [`assemble_admin_livestock()`](https://eduaguilera.github.io/whep/reference/assemble_admin_livestock.md)
  : Assemble subnational livestock shares under explicit species-group
  rules
- [`diagnose_admin_livestock_drops()`](https://eduaguilera.github.io/whep/reference/diagnose_admin_livestock_drops.md)
  : Diagnose dropped and merged subnational livestock rows
- [`diagnose_admin_treatment()`](https://eduaguilera.github.io/whep/reference/diagnose_admin_treatment.md)
  : Diagnose value provenance across subnational admin-shares tables
- [`resolve_admin_units()`](https://eduaguilera.github.io/whep/reference/resolve_admin_units.md)
  : Resolve source-native admin identifiers to polity codes
- [`resolve_admin_shares()`](https://eduaguilera.github.io/whep/reference/resolve_admin_shares.md)
  : Resolve one source per container from the admin-shares table
- [`read_level_country_grid()`](https://eduaguilera.github.io/whep/reference/read_level_country_grid.md)
  : Read the cell-to-polity country grid at a containment depth
- [`build_allocation_layer()`](https://eduaguilera.github.io/whep/reference/build_allocation_layer.md)
  : Choose an allocation depth per country and assert no cell is claimed
  twice
- [`admin_coverage_prototype()`](https://eduaguilera.github.io/whep/reference/admin_coverage_prototype.md)
  : Zero-row prototype of the run's admin-coverage report
- [`build_level_crop_targets()`](https://eduaguilera.github.io/whep/reference/build_level_crop_targets.md)
  : Split a national crop total across the units of its container
- [`allocate_level_crops()`](https://eduaguilera.github.io/whep/reference/allocate_level_crops.md)
  : Allocate national crop areas at a granted containment depth
- [`reconcile_admin_allocation()`](https://eduaguilera.github.io/whep/reference/reconcile_admin_allocation.md)
  : Reconcile a level allocation against the national totals that bind
- [`unit_cropland_extent()`](https://eduaguilera.github.io/whep/reference/unit_cropland_extent.md)
  : The cropland each unit holds, on the basis the capacity ceiling uses
- [`aggregate_unit_extent()`](https://eduaguilera.github.io/whep/reference/aggregate_unit_extent.md)
  : Aggregate a gridded land quantity onto administrative units
- [`check_extent_jumps()`](https://eduaguilera.github.io/whep/reference/check_extent_jumps.md)
  : Flag implausible year-on-year jumps in a per-unit extent
- [`backcast_admin_shares()`](https://eduaguilera.github.io/whep/reference/backcast_admin_shares.md)
  : Back-cast admin shares across the seam
- [`seam_gate_tolerances()`](https://eduaguilera.github.io/whep/reference/seam_gate_tolerances.md)
  : Tolerances of the admin-shares seam gate
- [`seam_gate()`](https://eduaguilera.github.io/whep/reference/seam_gate.md)
  : Gate an admin-shares back-cast at its seams

## Polycell spatial support

Build the canonical spatial support unit, the polycell: a 0.5-degree
grid cell intersected with a polity over its validity interval, carrying
the territory decomposed into land, inland water and ice so that
polycells re-aggregate to a polity without value change or cross-border
leakage.

- [`build_polycell_land_uses()`](https://eduaguilera.github.io/whep/reference/build_polycell_land_uses.md)
  : Partition each polycell into mutually exclusive land uses.
- [`build_polycell_support()`](https://eduaguilera.github.io/whep/reference/build_polycell_support.md)
  : Build the polycell spatial support table
- [`build_reporting_support()`](https://eduaguilera.github.io/whep/reference/build_reporting_support.md)
  : Build source-specific reporting support on a complete physical
  domain
- [`read_reporting_support()`](https://eduaguilera.github.io/whep/reference/read_reporting_support.md)
  : Read native reporting support without renormalizing its physical
  domain
- [`expand_polycell_years()`](https://eduaguilera.github.io/whep/reference/expand_polycell_years.md)
  : Expand the interval-keyed polycell support to one row per year
- [`polycell_example_geometries()`](https://eduaguilera.github.io/whep/reference/polycell_example_geometries.md)
  : A minimal polity geometry table for examples and smoke tests
- [`read_polycell_support()`](https://eduaguilera.github.io/whep/reference/read_polycell_support.md)
  : Read the polycell support table from its registered pin
- [`read_glwd_water()`](https://eduaguilera.github.io/whep/reference/read_glwd_water.md)
  : Read the GLWD inland-water fraction on the 0.5-degree grid
- [`glwd_water_fraction()`](https://eduaguilera.github.io/whep/reference/glwd_water_fraction.md)
  : Derive the lake-and-river fraction of each 0.5-degree cell from GLWD
- [`read_glaciated_areas()`](https://eduaguilera.github.io/whep/reference/read_glaciated_areas.md)
  : Read the Natural Earth glaciated-areas ice layer
- [`read_luh2_terrestrial()`](https://eduaguilera.github.io/whep/reference/read_luh2_terrestrial.md)
  : Read the LUH2 terrestrial-area validation layer

## Constant-territory back-casting

Rebuild historical series onto a fixed reference-year’s boundaries by
dasymetric spatial reallocation, optionally weighted by LPJmL/WHEP
gridded covariates.

- [`build_constant_territory_series()`](https://eduaguilera.github.io/whep/reference/build_constant_territory_series.md)
  : Build a constant-territory time series for a reference year's
  boundaries
- [`make_lpjml_covariate()`](https://eduaguilera.github.io/whep/reference/make_lpjml_covariate.md)
  : Build an LPJmL/WHEP spatial covariate function

## LPJmL grass availability

Read managed-grassland net primary production from a finished LPJmL run
into grazable above-ground dry-matter availability, the forage supply
ceiling for feed allocation.

- [`build_grass_availability()`](https://eduaguilera.github.io/whep/reference/build_grass_availability.md)
  : Build grazable grass availability.
- [`build_grass_availability_lpjml()`](https://eduaguilera.github.io/whep/reference/build_grass_availability_lpjml.md)
  : Build grazable grass availability from an LPJmL run.
- [`grass_access_shares()`](https://eduaguilera.github.io/whep/reference/grass_access_shares.md)
  : Accessibility and conversion parameters for grazable grass
  availability.
- [`aggregate_grass_to_polity()`](https://eduaguilera.github.io/whep/reference/aggregate_grass_to_polity.md)
  : Aggregate gridded grass availability to polity totals.
- [`read_lpjml_grass_productivity()`](https://eduaguilera.github.io/whep/reference/read_lpjml_grass_productivity.md)
  : Read natural-grass productivity from an LPJmL run.

## Soil balances - water

Read LPJmL hydrology outputs (drainage, evapotranspiration components,
precipitation, irrigation, runoff, discharge, soil water content and the
per-crop net irrigation requirement) into tidy long form, close the
gridded soil water balance exposing the footprint-relevant terms
(precipitation, applied irrigation, blue and green consumptive water,
net irrigation requirement), and assemble the monthly climate drivers
(with the HWSD soil hydraulic properties) for the soil-organic-carbon
dynamics.

- [`read_lpjml_hydrology()`](https://eduaguilera.github.io/whep/reference/read_lpjml_hydrology.md)
  : Read an LPJmL hydrology variable into a tidy tibble.
- [`read_lpjml_regime_yield()`](https://eduaguilera.github.io/whep/reference/read_lpjml_regime_yield.md)
  : Read LPJmL irrigated and rainfed crop yields per cell.
- [`read_spam_yields()`](https://eduaguilera.github.io/whep/reference/read_spam_yields.md)
  : Read SPAM harvested area, production and yield by crop and
  technology.
- [`build_regime_yield_ratio()`](https://eduaguilera.github.io/whep/reference/build_regime_yield_ratio.md)
  : Build the irrigated:rainfed yield ratio per cell, crop and year.
- [`split_regime_yield()`](https://eduaguilera.github.io/whep/reference/split_regime_yield.md)
  : Split a cell-crop's production between its rainfed and irrigated
  regimes.
- [`diagnose_regime_ratio_divergence()`](https://eduaguilera.github.io/whep/reference/diagnose_regime_ratio_divergence.md)
  : Diagnose divergence between carbon and nitrogen regime yield ratios
- [`read_cru_climate()`](https://eduaguilera.github.io/whep/reference/read_cru_climate.md)
  : Read a CRU TS 4.09 monthly climate variable into a tidy tibble.
- [`read_soil_hydraulic()`](https://eduaguilera.github.io/whep/reference/read_soil_hydraulic.md)
  : Read gridded soil hydraulic properties from HWSD onto WHEP's grid.
- [`build_water_balance()`](https://eduaguilera.github.io/whep/reference/build_water_balance.md)
  : Build a gridded soil water balance from LPJmL hydrology.
- [`build_crop_water_consumption()`](https://eduaguilera.github.io/whep/reference/build_crop_water_consumption.md)
  : Build per-crop consumptive water from an LPJmL run, one row per
  band.
- [`build_crop_water_use()`](https://eduaguilera.github.io/whep/reference/build_crop_water_use.md)
  : Build per-crop monthly applied irrigation from an LPJmL run.
- [`get_soc_climate_drivers()`](https://eduaguilera.github.io/whep/reference/get_soc_climate_drivers.md)
  : Assemble monthly SOC climate drivers from CRU climate and LPJmL
  hydrology.

## Soil-balance coefficient tables

Structural parameter tables for the soil-organic-carbon turnover models
(HSOC, RothC, ICBM, AMG, Century), the AMG humification coefficient by
carbon input type, the soil carbon-to-nitrogen ratios used to convert
soil-carbon change into net nitrogen mineralization or sequestration,
the per-input-type humification fractions for the HSOC model, and the
USDA texture-class soil hydraulic properties (with the HWSD texture-code
crosswalk) feeding the ICBM moisture modifier.

- [`soc_turnover_params`](https://eduaguilera.github.io/whep/reference/soc_turnover_params.md)
  : Soil organic carbon turnover parameters by model.
- [`amg_h_by_input_type`](https://eduaguilera.github.io/whep/reference/amg_h_by_input_type.md)
  : AMG humification coefficient by carbon input type.
- [`soil_cn_ratios`](https://eduaguilera.github.io/whep/reference/soil_cn_ratios.md)
  : Soil carbon-to-nitrogen ratios for organic-matter balances.
- [`residue_humification`](https://eduaguilera.github.io/whep/reference/residue_humification.md)
  : Humification fraction by carbon input type.
- [`soc_soil_cover_curve`](https://eduaguilera.github.io/whep/reference/soc_soil_cover_curve.md)
  : Generic land-use soil-cover curve for the RothC/HSOC cover factor.
- [`soil_hydraulic_by_texture`](https://eduaguilera.github.io/whep/reference/soil_hydraulic_by_texture.md)
  : Soil hydraulic properties by USDA texture class.
- [`hwsd_texture_usda`](https://eduaguilera.github.io/whep/reference/hwsd_texture_usda.md)
  : HWSD topsoil USDA texture code to texture-class crosswalk.

## Nitrogen-loss coefficient tables

Coefficient datasets for the nitrogen-loss cascade (Module C): the
disaggregated direct N2O emission factors by climate and irrigation, the
fertiliser-type N2O modifying factors, the Meisinger and Randall topsoil
denitrification matrix with its drainage-class bins, the subsoil nitrate
reduction shares, the MANNER ammonia-volatilisation factor tables (plus
the synthetic-fertiliser rate/rainfall factors, the organic-manure
incorporation-delay factor, the inorganic nitrogen fraction by species
and the gross-default technique/incorporation-delay blend), the IPCC
2006 Tier 1 direct soil N2O factors, the soil organic matter content
bins, and the C:N leaching-attenuation and indirect-N2O constants.

- [`n2o_efs_disaggregated`](https://eduaguilera.github.io/whep/reference/n2o_efs_disaggregated.md)
  : Disaggregated direct soil N2O emission factors by climate and
  irrigation.
- [`fertiliser_n2o_modifiers`](https://eduaguilera.github.io/whep/reference/fertiliser_n2o_modifiers.md)
  : Fertiliser-type modifying factors for direct soil N2O.
- [`meisinger_denitrification`](https://eduaguilera.github.io/whep/reference/meisinger_denitrification.md)
  : Meisinger and Randall topsoil denitrification share matrix.
- [`drainage_ranges`](https://eduaguilera.github.io/whep/reference/drainage_ranges.md)
  : Drainage-class bins keyed on annual soil drainage.
- [`subsoil_no3_reduction`](https://eduaguilera.github.io/whep/reference/subsoil_no3_reduction.md)
  : Subsoil nitrate reduction shares by source, climate and irrigation.
- [`manner_params`](https://eduaguilera.github.io/whep/reference/manner_params.md)
  : MANNER process-based ammonia-volatilisation factors.
- [`manner_rate_factor`](https://eduaguilera.github.io/whep/reference/manner_rate_factor.md)
  : MANNER synthetic-fertiliser application-rate factor.
- [`manner_rain_factor`](https://eduaguilera.github.io/whep/reference/manner_rain_factor.md)
  : MANNER synthetic-fertiliser rainfall factor.
- [`manner_incorporation_factor`](https://eduaguilera.github.io/whep/reference/manner_incorporation_factor.md)
  : MANNER organic-manure incorporation-delay factor.
- [`manure_inorganic_n`](https://eduaguilera.github.io/whep/reference/manure_inorganic_n.md)
  : Inorganic (mineral) nitrogen fraction of excreted manure by species.
- [`manner_default_technique_mix`](https://eduaguilera.github.io/whep/reference/manner_default_technique_mix.md)
  : Gross-default technique/incorporation-delay blend for MANNER.
- [`n2o_efs_ipcc2006`](https://eduaguilera.github.io/whep/reference/n2o_efs_ipcc2006.md)
  : IPCC 2006 Tier 1 direct soil N2O emission factors by climate and
  irrigation.
- [`som_ranges`](https://eduaguilera.github.io/whep/reference/som_ranges.md)
  : Soil organic matter content bins.
- [`n_attenuation_constants`](https://eduaguilera.github.io/whep/reference/n_attenuation_constants.md)
  : Nitrogen leaching-attenuation and indirect-N2O constants.
- [`ipcc_2019_soil_n_ef`](https://eduaguilera.github.io/whep/reference/ipcc_2019_soil_n_ef.md)
  : IPCC 2019 Tier 1 soil nitrogen emission and leaching factors.
- [`fao56_root_depth`](https://eduaguilera.github.io/whep/reference/fao56_root_depth.md)
  : FAO-56 maximum effective rooting depth by production item.
- [`image_gnm_leaching_factors`](https://eduaguilera.github.io/whep/reference/image_gnm_leaching_factors.md)
  : IMAGE-GNM soil denitrification and land-use leaching factors.
- [`image_gnm_runoff_factors`](https://eduaguilera.github.io/whep/reference/image_gnm_runoff_factors.md)
  : IMAGE-GNM surface runoff and erosion factors.

## Human-population nitrogen coefficient tables

Historical calibration series (Module C, Task C3) behind
[`build_human_n()`](https://eduaguilera.github.io/whep/reference/build_human_n.md)’s
global default per-capita rate for the nitrogen a population returns to
farmland (municipal solid waste, sewage sludge, human excreta): the raw
national-total series and its derived per-capita rates, per inhabitant
and per urban inhabitant.

- [`human_n_reference`](https://eduaguilera.github.io/whep/reference/human_n_reference.md)
  [`urban_n_reference`](https://eduaguilera.github.io/whep/reference/human_n_reference.md)
  : Historical human-population nitrogen applied to agriculture.
- [`human_kgn_cap_total_reference`](https://eduaguilera.github.io/whep/reference/human_kgn_cap_total_reference.md)
  : Human-population nitrogen rate per inhabitant.
- [`human_kgn_cap_reference`](https://eduaguilera.github.io/whep/reference/human_kgn_cap_reference.md)
  [`urban_kgn_cap_reference`](https://eduaguilera.github.io/whep/reference/human_kgn_cap_reference.md)
  : Human-population nitrogen rate per urban inhabitant.

## Soil balances - carbon (SOC climate)

Per-model native climate rate-modifying functions for the
soil-organic-carbon turnover models. Each model carries its own
published temperature and moisture response (RothC/HSOC a*b*c, ICBM
re_clim, AMGv2 f(T)\*f(H), Century DEFAC), not a shared scalar.

- [`soc_rate_modifier_rothc()`](https://eduaguilera.github.io/whep/reference/soc_rate_modifier_rothc.md)
  : Compute the RothC and HSOC annual climate rate modifier.
- [`soc_rate_modifier_icbm()`](https://eduaguilera.github.io/whep/reference/soc_rate_modifier_icbm.md)
  : Compute the ICBM annual climate rate modifier.
- [`soc_rate_modifier_lpjml()`](https://eduaguilera.github.io/whep/reference/soc_rate_modifier_lpjml.md)
  : Compute the LPJmL annual decomposition response.
- [`soc_rate_modifier_amg()`](https://eduaguilera.github.io/whep/reference/soc_rate_modifier_amg.md)
  : Compute the AMG (AMGv2) annual climate rate modifier.
- [`soc_rate_modifier_century()`](https://eduaguilera.github.io/whep/reference/soc_rate_modifier_century.md)
  : Compute the Century DEFAC annual climate rate modifier.

## Soil balances - carbon (SOC models)

Soil-organic-carbon turnover models sharing a common annual call
contract. HSOC (two pools plus inert organic matter) and RothC (five
pools) step forward in time; ICBM (two pools) and AMG (active plus
stable) are analytical; Century (five pools) integrates an ODE. Each
pulls its rate constants from `soc_turnover_params` and takes an annual
climate modifier. `calculate_soc_dynamics` is the selector that
dispatches to any of them and builds the per-model native climate
modifier from supplied climate drivers. Each model function returns its
own wide pool columns; the selector normalises all five to one long
schema (`year`, `pool`, `stock_mgc_ha`, `soc_total`, `method_soc`) so
callers never branch on the model.

- [`calculate_soc_dynamics()`](https://eduaguilera.github.io/whep/reference/calculate_soc_dynamics.md)
  : Simulate soil organic carbon dynamics with a selectable model.
- [`calculate_soc_hsoc()`](https://eduaguilera.github.io/whep/reference/calculate_soc_hsoc.md)
  : Simulate soil organic carbon with the HSOC two-pool model.
- [`calculate_soc_rothc()`](https://eduaguilera.github.io/whep/reference/calculate_soc_rothc.md)
  : Simulate soil organic carbon with the RothC five-pool model.
- [`calculate_soc_icbm()`](https://eduaguilera.github.io/whep/reference/calculate_soc_icbm.md)
  : Simulate soil organic carbon with the ICBM two-pool model.
- [`calculate_soc_lpjml()`](https://eduaguilera.github.io/whep/reference/calculate_soc_lpjml.md)
  : Simulate soil organic carbon with the LPJmL two-pool soil model.
- [`calculate_soc_amg()`](https://eduaguilera.github.io/whep/reference/calculate_soc_amg.md)
  : Simulate soil organic carbon with the AMG model.
- [`calculate_soc_century()`](https://eduaguilera.github.io/whep/reference/calculate_soc_century.md)
  : Simulate soil organic carbon with the Century five-pool model.

## Soil balances - carbon (inputs)

Assemble the soil carbon-input layer the turnover models consume: crop
residue, root and applied-manure carbon per cell, crop and year in
megagrams of carbon per hectare, plus the carbon-weighted humification
fraction from `residue_humification`. The grassland and natural-land
carbon inputs come from the LPJmL net primary production minus harvested
carbon (grassland additionally carrying grazing-excreta carbon), read
per plant functional type and as litterfall by land-use class.

- [`read_lpjml_npp()`](https://eduaguilera.github.io/whep/reference/read_lpjml_npp.md)
  : Read a per-PFT annual LPJmL carbon variable into a tidy tibble.
- [`read_lpjml_litterfall()`](https://eduaguilera.github.io/whep/reference/read_lpjml_litterfall.md)
  : Read litterfall by land-use class from an LPJmL run.
- [`soc_crop_group()`](https://eduaguilera.github.io/whep/reference/soc_crop_group.md)
  : Assign each crop to its soil-carbon crop group.
- [`build_soil_carbon_inputs()`](https://eduaguilera.github.io/whep/reference/build_soil_carbon_inputs.md)
  : Assemble soil carbon inputs per cell, crop and year.
- [`build_grass_natural_carbon_inputs()`](https://eduaguilera.github.io/whep/reference/build_grass_natural_carbon_inputs.md)
  : Build grassland and natural-land soil carbon inputs from LPJmL
- [`build_carbon_inputs()`](https://eduaguilera.github.io/whep/reference/build_carbon_inputs.md)
  : Assemble the per-land-use-class soil carbon inputs.

## Soil balances - nitrogen

Gridded nitrogen-balance inputs (Module C). Atmospheric nitrogen
deposition from HaNi NHx and NOy, aggregated to WHEP’s 0.5-degree grid
and converted to a per-hectare rate using the true latitude-dependent
cell area, with an opt-in year-resolved correction of its European trend
toward the EMEP MSC-W model. Urban/human-excreta nitrogen from gridded
HYDE population and a per-capita rate, with neighbour-cell transport
buffering for cells with no local cropland room. Ammonia-N
volatilisation from the MANNER process-based model, for synthetic
fertiliser and organic manure, plus a gross-default organic-manure
variant that fills in the application technique and incorporation delay
from a documented placeholder blend instead of requiring
per-cell/per-era survey data. Gridded windspeed and soil pH drivers, the
cell-polity assembly, and the polity-to-crop-to-grid spatialization of a
country-level nitrogen total (Task C6 infrastructure). The gridded
nitrogen INPUT assembly combines every source (BNF, residue/root
recycling, manure, deposition, urban, soil organic-matter
mineralization, synthetic fertiliser) into one long-format table (Task
C6 final phase). The gridded soil-surface nitrogen surplus (net inputs
minus harvested-nitrogen exports) is a balance term computed from that
balance.

- [`read_n_deposition()`](https://eduaguilera.github.io/whep/reference/read_n_deposition.md)
  : Read a HaNi atmospheric nitrogen deposition species onto WHEP's
  grid.
- [`build_n_deposition()`](https://eduaguilera.github.io/whep/reference/build_n_deposition.md)
  : Build gridded atmospheric nitrogen deposition inputs.
- [`read_emep_deposition()`](https://eduaguilera.github.io/whep/reference/read_emep_deposition.md)
  : Read EMEP MSC-W atmospheric nitrogen deposition onto WHEP's grid.
- [`correct_n_deposition()`](https://eduaguilera.github.io/whep/reference/correct_n_deposition.md)
  : Correct HaNi's European deposition trend toward EMEP.
- [`read_hyde_population()`](https://eduaguilera.github.io/whep/reference/read_hyde_population.md)
  : Read gridded HYDE population onto WHEP's grid.
- [`build_total_population_grid()`](https://eduaguilera.github.io/whep/reference/build_total_population_grid.md)
  : Build gridded total population from UN WPP and HYDE.
- [`read_population()`](https://eduaguilera.github.io/whep/reference/read_population.md)
  : Read national population on WHEP polity codes.
- [`read_wpp_population()`](https://eduaguilera.github.io/whep/reference/read_wpp_population.md)
  : Read UN World Population Prospects population.
- [`read_fbs_population()`](https://eduaguilera.github.io/whep/reference/read_fbs_population.md)
  : Read FAOSTAT Food Balance Sheet population on WHEP polity codes.
- [`population_source_reach()`](https://eduaguilera.github.io/whep/reference/population_source_reach.md)
  : Report which areas a present-day-ISO3 population source can reach.
- [`build_human_n()`](https://eduaguilera.github.io/whep/reference/build_human_n.md)
  [`build_urban_n()`](https://eduaguilera.github.io/whep/reference/build_human_n.md)
  : Build gridded human-population nitrogen inputs to agriculture.
- [`calculate_manner_nh3()`](https://eduaguilera.github.io/whep/reference/calculate_manner_nh3.md)
  : Estimate ammonia-N volatilisation with the MANNER process-based
  model.
- [`calculate_manner_nh3_default()`](https://eduaguilera.github.io/whep/reference/calculate_manner_nh3_default.md)
  : Estimate ammonia-N volatilisation with MANNER's gross-default
  technique and incorporation-delay blend.
- [`calculate_nh3()`](https://eduaguilera.github.io/whep/reference/calculate_nh3.md)
  : Estimate ammonia-N volatilisation from applied nitrogen.
- [`calculate_soil_n2o()`](https://eduaguilera.github.io/whep/reference/calculate_soil_n2o.md)
  : Estimate direct soil N2O emissions from applied nitrogen.
- [`calculate_n_leaching()`](https://eduaguilera.github.io/whep/reference/calculate_n_leaching.md)
  : Estimate nitrate leaching, topsoil denitrification and indirect N2O.
- [`read_image_gnm_runoff()`](https://eduaguilera.github.io/whep/reference/read_image_gnm_runoff.md)
  : Read IMAGE-GNM's surface runoff fraction and slope layers.
- [`calculate_indirect_n2o_nh3()`](https://eduaguilera.github.io/whep/reference/calculate_indirect_n2o_nh3.md)
  : Estimate indirect N2O from volatilised ammonia.
- [`read_lpjml_wind()`](https://eduaguilera.github.io/whep/reference/read_lpjml_wind.md)
  : Read gridded LPJmL-forcing windspeed onto WHEP's grid.
- [`attach_nh3_windspeed()`](https://eduaguilera.github.io/whep/reference/attach_nh3_windspeed.md)
  : Attach gridded LPJmL windspeed to nitrogen-loss records.
- [`diagnose_nh3_wind_driver()`](https://eduaguilera.github.io/whep/reference/diagnose_nh3_wind_driver.md)
  : Diagnose ammonia-volatilisation sensitivity to LPJmL windspeed.
- [`read_soil_ph()`](https://eduaguilera.github.io/whep/reference/read_soil_ph.md)
  : Read gridded soil pH onto WHEP's grid.
- [`read_soil_drainage()`](https://eduaguilera.github.io/whep/reference/read_soil_drainage.md)
  : Read gridded soil drainage class from HWSD onto WHEP's grid.
- [`read_soil_texture_fao()`](https://eduaguilera.github.io/whep/reference/read_soil_texture_fao.md)
  : Read gridded FAO soil texture class from HWSD onto WHEP's grid.
- [`build_cell_polity()`](https://eduaguilera.github.io/whep/reference/build_cell_polity.md)
  : Assemble WHEP's cell-polity crosswalk with true grid-cell area.
- [`backcast_synthetic_n_smil()`](https://eduaguilera.github.io/whep/reference/backcast_synthetic_n_smil.md)
  : Backcast pre-1961 national synthetic nitrogen using Smil (2001)
- [`spatialize_country_n_to_crops()`](https://eduaguilera.github.io/whep/reference/spatialize_country_n_to_crops.md)
  : Spatialize a polity-level nitrogen total to crops and grid cells.
- [`build_ag_land_support()`](https://eduaguilera.github.io/whep/reference/build_ag_land_support.md)
  : Build the gridded agricultural land support.
- [`build_synthetic_n_products()`](https://eduaguilera.github.io/whep/reference/build_synthetic_n_products.md)
  : Build a reconciled product-level synthetic nitrogen fertiliser
  table.
- [`build_n_inputs()`](https://eduaguilera.github.io/whep/reference/build_n_inputs.md)
  : Assemble gridded nitrogen inputs from every WHEP N-input source.
- [`build_n_loss_drivers()`](https://eduaguilera.github.io/whep/reference/build_n_loss_drivers.md)
  : Build the IPCC 2019 wet/dry drivers of the nitrogen loss cascade.
- [`build_nitrogen_balance()`](https://eduaguilera.github.io/whep/reference/build_nitrogen_balance.md)
  : Build the full nitrogen balance: inputs, outputs, losses and NUE.
- [`calculate_n_surplus()`](https://eduaguilera.github.io/whep/reference/calculate_n_surplus.md)
  : Calculate the gridded soil-surface nitrogen surplus.

## SJOS - nitrogen

Safe and Just Operating Space for nitrogen. Reader for the
Schulte-Uebbing et al. (2022) gridded critical-nitrogen layers (critical
surplus, critical input, exceedance, the medium-specific critical losses
and the binding-threshold map) that the boundary-exceedance modules
compare the WHEP nitrogen surplus and process-based losses against. The
surplus-mode critical-boundary exceedance of the nitrogen surplus (see
[`calculate_n_surplus()`](https://eduaguilera.github.io/whep/reference/calculate_n_surplus.md)
under the nitrogen balance), decomposed per crop into the parts within
and above the boundary. The pathway-mode boundary instead routes each
process-based nitrogen loss to its medium-specific critical load
(ammonia to air, nitrate to the tighter of groundwater and surface
water), decomposing each medium and naming the binding boundary per
crop. The nourishment (“just”) axis supplies per-capita protein and
dietary energy, from the commodity-balance food element times the
biomass nutrition coefficients divided by population, or from FAOSTAT
Food Balance Sheet per-capita supply, and normalizes that supply onto a
piecewise adequacy score classified Under, Adequate or Over. The
boundary and nourishment sides are then crossed per crop into the 2-way
safe-and-just classification, and each crop’s exceedance,
within-boundary or total surplus nitrogen becomes the intensity of an
embodied-nitrogen trade footprint extension.

- [`read_critical_n()`](https://eduaguilera.github.io/whep/reference/read_critical_n.md)
  : Read a Schulte-Uebbing gridded critical-nitrogen layer.
- [`calculate_critical_n()`](https://eduaguilera.github.io/whep/reference/calculate_critical_n.md)
  : Calculate critical-nitrogen allowances with the Schulte-Uebbing
  method.
- [`build_grassland_intensity_classes()`](https://eduaguilera.github.io/whep/reference/build_grassland_intensity_classes.md)
  : Classify grassland cells as intensive or extensive through time
- [`build_critical_n_binding()`](https://eduaguilera.github.io/whep/reference/build_critical_n_binding.md)
  : Derive the binding critical-nitrogen threshold per cell.
- [`build_n_boundary_exceedance()`](https://eduaguilera.github.io/whep/reference/build_n_boundary_exceedance.md)
  : Build source-exact gridded critical-nitrogen exceedance.
- [`build_n_boundary_country()`](https://eduaguilera.github.io/whep/reference/build_n_boundary_country.md)
  : Summarise gridded nitrogen exceedance to a country-year table.
- [`build_n_pathway_exceedance()`](https://eduaguilera.github.io/whep/reference/build_n_pathway_exceedance.md)
  : Build the pathway-mode critical-nitrogen boundary exceedance.
- [`build_food_supply()`](https://eduaguilera.github.io/whep/reference/build_food_supply.md)
  : Build per-capita food supply for the nourishment axis.
- [`build_fbs_protein_density()`](https://eduaguilera.github.io/whep/reference/build_fbs_protein_density.md)
  : Build per-polity implied food protein density from FAOSTAT FBS.
- [`build_protein_requirement()`](https://eduaguilera.github.io/whep/reference/build_protein_requirement.md)
  : Build the population protein requirement.
- [`read_habitual_cv()`](https://eduaguilera.github.io/whep/reference/read_habitual_cv.md)
  : Read FAOSTAT's coefficient of variation of habitual caloric
  consumption.
- [`build_intake_dispersion()`](https://eduaguilera.github.io/whep/reference/build_intake_dispersion.md)
  : Build the within-country intake dispersion.
- [`build_loss_wedge()`](https://eduaguilera.github.io/whep/reference/build_loss_wedge.md)
  : Build the supply-to-intake loss wedge.
- [`build_protein_quality()`](https://eduaguilera.github.io/whep/reference/build_protein_quality.md)
  : Build the protein-quality correction for the nourishment band.
- [`build_protein_score()`](https://eduaguilera.github.io/whep/reference/build_protein_score.md)
  : Score a diet's protein against the age-weighted requirement pattern.
- [`build_nourishment_band()`](https://eduaguilera.github.io/whep/reference/build_nourishment_band.md)
  : Build the SJOS-N nourishment band.
- [`normalize_nourishment()`](https://eduaguilera.github.io/whep/reference/normalize_nourishment.md)
  : Normalize and classify per-capita nourishment.
- [`calculate_food_gini()`](https://eduaguilera.github.io/whep/reference/calculate_food_gini.md)
  : Between-country population-weighted Gini of per-capita food supply.
- [`disaggregate_ussr()`](https://eduaguilera.github.io/whep/reference/disaggregate_ussr.md)
  : Split the pre-1992 aggregate USSR supply into successor states.
- [`build_n_boundary_percapita()`](https://eduaguilera.github.io/whep/reference/build_n_boundary_percapita.md)
  : Build the per-capita nitrogen-boundary versus nourishment scatter.
- [`build_n_percapita()`](https://eduaguilera.github.io/whep/reference/build_n_percapita.md)
  : Build country per-capita anthropogenic reactive nitrogen.
- [`classify_sjos_n()`](https://eduaguilera.github.io/whep/reference/classify_sjos_n.md)
  : Classify crops into the 2-way SJOS-N safe-and-just space.
- [`build_n_exceedance_extension()`](https://eduaguilera.github.io/whep/reference/build_n_exceedance_extension.md)
  : Build the embodied-nitrogen footprint extension.
- [`build_sjos_n_footprint()`](https://eduaguilera.github.io/whep/reference/build_sjos_n_footprint.md)
  : Build the embodied-nitrogen trade footprint.
- [`build_sjos_nitrogen()`](https://eduaguilera.github.io/whep/reference/build_sjos_nitrogen.md)
  : Assemble the end-to-end SJOS-N output tables.

## SJOS - nitrogen coefficient tables

Planetary reactive-nitrogen boundary parameters, the nourishment
protein/energy thresholds (with the waste-inequality factor and class
cutoffs), and the boundary/nourishment classification levels with their
plotting colours, feeding the SJOS-N per-capita boundary axis and the
2-way safe-and-just classification.

- [`n_boundary_params`](https://eduaguilera.github.io/whep/reference/n_boundary_params.md)
  : Planetary reactive-nitrogen boundary parameters.
- [`nourishment_thresholds`](https://eduaguilera.github.io/whep/reference/nourishment_thresholds.md)
  : Nourishment protein and energy thresholds.
- [`sjos_levels`](https://eduaguilera.github.io/whep/reference/sjos_levels.md)
  : Safe-and-just nitrogen classification levels and colours.
- [`nourish_levels`](https://eduaguilera.github.io/whep/reference/nourish_levels.md)
  : Nourishment classification levels and colours.

## Soil balances - carbon (historical balance)

Reconstruct per-cell soil-organic-carbon stock trajectories: equilibrium
initialisation under the earliest land-use carbon inputs, a forward
march on yearly per-cell per-class land-use areas with a
carbon-conserving land-use-change transfer, and the derived
soil-organic-nitrogen change via the asymmetric soil carbon-to-nitrogen
ratios. The LPJmL soil-cover readers supply its optional cropland and
natural-land cover inputs, and the HWSD topsoil organic-carbon reader is
its observational benchmark.

- [`build_carbon_balance()`](https://eduaguilera.github.io/whep/reference/build_carbon_balance.md)
  : Build the historical gridded soil-organic-carbon balance.
- [`split_soc_inputs_by_depth()`](https://eduaguilera.github.io/whep/reference/split_soc_inputs_by_depth.md)
  : Partition soil carbon inputs across depth horizons.
- [`diagnose_soc_depth_profile()`](https://eduaguilera.github.io/whep/reference/diagnose_soc_depth_profile.md)
  : Diagnose topsoil-fraction and subsoil-depth SOC sensitivity.
- [`adjust_humification_for_cn()`](https://eduaguilera.github.io/whep/reference/adjust_humification_for_cn.md)
  : Adjust humification fractions for litter C:N drift
- [`diagnose_humification_cn_drift()`](https://eduaguilera.github.io/whep/reference/diagnose_humification_cn_drift.md)
  : Diagnose SOC sensitivity to humification C:N drift
- [`diagnose_humified_weighting()`](https://eduaguilera.github.io/whep/reference/diagnose_humified_weighting.md)
  : Diagnose humified-fraction weighting on historical polity merges
- [`read_luh2_landuse()`](https://eduaguilera.github.io/whep/reference/read_luh2_landuse.md)
  : Read gridded yearly LUH2 land-use-class fractions and areas.
- [`read_lpjml_crop_cover()`](https://eduaguilera.github.io/whep/reference/read_lpjml_crop_cover.md)
  : Read monthly cropland soil cover from an LPJmL run's crop calendar.
- [`read_lpjml_natural_cover()`](https://eduaguilera.github.io/whep/reference/read_lpjml_natural_cover.md)
  : Read natural-land soil cover from an LPJmL run.
- [`read_hwsd_topsoil_soc()`](https://eduaguilera.github.io/whep/reference/read_hwsd_topsoil_soc.md)
  : Read observed topsoil organic carbon from HWSD onto WHEP's grid.
- [`read_hwsd_topsoil_mass()`](https://eduaguilera.github.io/whep/reference/read_hwsd_topsoil_mass.md)
  : Read the topsoil soil mass from HWSD onto WHEP's grid.

## Crop NPP, BNF and coefficient tables

Crop net primary production (products, residues, roots, weeds),
biological nitrogen fixation, residue destinies, and the coefficient
tables that drive them. Ported from afsetools, item-keyed and
multi-method.

- [`whep_coef_table()`](https://eduaguilera.github.io/whep/reference/whep_coef_table.md)
  : Read a WHEP coefficient table.
- [`calculate_potential_npp()`](https://eduaguilera.github.io/whep/reference/calculate_potential_npp.md)
  : Estimate potential net primary production.
- [`calculate_crop_residues()`](https://eduaguilera.github.io/whep/reference/calculate_crop_residues.md)
  : Estimate crop above-ground residue biomass.
- [`calculate_crop_roots()`](https://eduaguilera.github.io/whep/reference/calculate_crop_roots.md)
  : Estimate crop below-ground (root) biomass.
- [`calculate_crop_npp()`](https://eduaguilera.github.io/whep/reference/calculate_crop_npp.md)
  : Estimate total crop net primary production.
- [`calculate_npp_carbon_nitrogen()`](https://eduaguilera.github.io/whep/reference/calculate_npp_carbon_nitrogen.md)
  : Partition crop and weed NPP into dry matter, carbon and nitrogen.
- [`calculate_crop_npp_components()`](https://eduaguilera.github.io/whep/reference/calculate_crop_npp_components.md)
  : Estimate cropland NPP components including weeds.
- [`calculate_crop_bnf()`](https://eduaguilera.github.io/whep/reference/calculate_crop_bnf.md)
  : Estimate symbiotic biological nitrogen fixation by crop legumes.
- [`calculate_weed_bnf()`](https://eduaguilera.github.io/whep/reference/calculate_weed_bnf.md)
  : Estimate symbiotic biological nitrogen fixation by weeds and cover
  crops.
- [`calculate_nonsymbiotic_bnf()`](https://eduaguilera.github.io/whep/reference/calculate_nonsymbiotic_bnf.md)
  : Estimate non-symbiotic biological nitrogen fixation.
- [`calculate_bnf()`](https://eduaguilera.github.io/whep/reference/calculate_bnf.md)
  : Estimate total biological nitrogen fixation.
- [`summarize_bnf()`](https://eduaguilera.github.io/whep/reference/summarize_bnf.md)
  : Summarise biological nitrogen fixation results.
- [`calculate_residue_destinies()`](https://eduaguilera.github.io/whep/reference/calculate_residue_destinies.md)
  : Estimate the destinies of crop residues.
- [`build_residue_bedding_supply()`](https://eduaguilera.github.io/whep/reference/build_residue_bedding_supply.md)
  : Build the bedding straw supply reaching the managed manure chain.

## Tidy datasets

Get cleaned dataframes with project related data.

### Production

Production, supply/use, and processing datasets.

- [`build_supply_use()`](https://eduaguilera.github.io/whep/reference/build_supply_use.md)
  : Supply and use tables
- [`get_feed_intake()`](https://eduaguilera.github.io/whep/reference/get_feed_intake.md)
  : Livestock feed intake
- [`build_feed_demand()`](https://eduaguilera.github.io/whep/reference/build_feed_demand.md)
  : Build livestock feed demand.
- [`build_feed_intake_local()`](https://eduaguilera.github.io/whep/reference/build_feed_intake_local.md)
  : Build local (per-cell) feed intake, chunked by year.
- [`get_primary_production()`](https://eduaguilera.github.io/whep/reference/get_primary_production.md)
  : Primary items production
- [`get_primary_residues()`](https://eduaguilera.github.io/whep/reference/get_primary_residues.md)
  : Crop residue items
- [`get_processing_coefs()`](https://eduaguilera.github.io/whep/reference/get_processing_coefs.md)
  : Processed products share factors
- [`get_wide_cbs()`](https://eduaguilera.github.io/whep/reference/get_wide_cbs.md)
  : Commodity balance sheet data.
- [`get_livestock_cbs()`](https://eduaguilera.github.io/whep/reference/get_livestock_cbs.md)
  : Livestock commodity balance sheet entries
- [`read_fishstat_production()`](https://eduaguilera.github.io/whep/reference/read_fishstat_production.md)
  : Read FAO FishStat Global Production (1950-present) in tonnes live
  weight
- [`map_fishstat_to_cbs()`](https://eduaguilera.github.io/whep/reference/map_fishstat_to_cbs.md)
  : Map FAO FishStat Global Production rows to WHEP CBS fish items
- [`read_diga_crop_export()`](https://eduaguilera.github.io/whep/reference/read_diga_crop_export.md)
  : Read and harmonize a single dig-a crop export CSV
- [`read_diga_exports_dir()`](https://eduaguilera.github.io/whep/reference/read_diga_exports_dir.md)
  : Read and harmonize a directory of dig-a crop export CSVs
- [`read_diga_crop_bridge()`](https://eduaguilera.github.io/whep/reference/read_diga_crop_bridge.md)
  : Read the dig-a crop-to-WHEP item bridge table
- [`map_diga_crops_to_items()`](https://eduaguilera.github.io/whep/reference/map_diga_crops_to_items.md)
  : Map dig-a crop slugs onto WHEP item codes
- [`resolve_diga_polities()`](https://eduaguilera.github.io/whep/reference/resolve_diga_polities.md)
  : Resolve dig-a territory labels to WHEP polity codes

### Trade

Bilateral trade datasets.

- [`get_bilateral_trade()`](https://eduaguilera.github.io/whep/reference/get_bilateral_trade.md)
  : Bilateral trade data
- [`diagnose_head_trade_seeding()`](https://eduaguilera.github.io/whep/reference/diagnose_head_trade_seeding.md)
  : Diagnose head-denominated bilateral trade seeding
- [`diagnose_bilateral_unit_dedup()`](https://eduaguilera.github.io/whep/reference/diagnose_bilateral_unit_dedup.md)
  : Diagnose cross-unit drops in bilateral trade mirror deduplication

### Nitrogen cycles

Nitrogen inputs, outputs, production, and destinies for Spain.

- [`create_n_prov_destiny()`](https://eduaguilera.github.io/whep/reference/create_n_prov_destiny.md)
  : GRAFS Nitrogen (N) flows
- [`create_n_soil_inputs()`](https://eduaguilera.github.io/whep/reference/create_n_soil_inputs.md)
  : Nitrogen (N) soil inputs for Spain
- [`create_n_production()`](https://eduaguilera.github.io/whep/reference/create_n_production.md)
  : N production for Spain
- [`calculate_nue_crops()`](https://eduaguilera.github.io/whep/reference/calculate_nue_crops.md)
  : N soil inputs and Nitrogen Use Efficiency (NUE) for crop
- [`calculate_nue_livestock()`](https://eduaguilera.github.io/whep/reference/calculate_nue_livestock.md)
  : NUE for Livestock
- [`calculate_system_nue()`](https://eduaguilera.github.io/whep/reference/calculate_system_nue.md)
  : System NUE
- [`create_n_nat_destiny()`](https://eduaguilera.github.io/whep/reference/create_n_nat_destiny.md)
  : GRAFS Nitrogen (N) flows – National Spain
- [`build_food_protein_destiny()`](https://eduaguilera.github.io/whep/reference/build_food_protein_destiny.md)
  : Per-capita food protein from the Spain N destiny flows
- [`create_grafs_plot_df()`](https://eduaguilera.github.io/whep/reference/create_grafs_plot_df.md)
  : Create GRAFS plot dataset.
- [`plot_input_output()`](https://eduaguilera.github.io/whep/reference/plot_input_output.md)
  : Plot national nitrogen inputs, production, and surplus for a land
  system.
- [`plot_input_output_livestock()`](https://eduaguilera.github.io/whep/reference/plot_input_output_livestock.md)
  : Plot national nitrogen inputs, production, and surplus for
  livestock.
- [`plot_input_output_system()`](https://eduaguilera.github.io/whep/reference/plot_input_output_system.md)
  : Plot national nitrogen inputs and uses for the full agro-food
  system.
- [`plot_input_output_land_panel()`](https://eduaguilera.github.io/whep/reference/plot_input_output_land_panel.md)
  : Plot cropland and semi-natural input-output panels side by side
- [`plot_input_output_total_panel()`](https://eduaguilera.github.io/whep/reference/plot_input_output_total_panel.md)
  : Plot livestock and agro-food system input-output panels side by side
- [`plot_input_output_four_panel()`](https://eduaguilera.github.io/whep/reference/plot_input_output_four_panel.md)
  : Plot all four input-output panels together

## Download large input datasets

Fetch large files from external sources and cache them.

- [`whep_read_file()`](https://eduaguilera.github.io/whep/reference/whep_read_file.md)
  : Download, cache and read files
- [`whep_inputs`](https://eduaguilera.github.io/whep/reference/whep_inputs.md)
  : External inputs
- [`whep_list_file_versions()`](https://eduaguilera.github.io/whep/reference/whep_list_file_versions.md)
  : Input file versions
- [`whep_registry()`](https://eduaguilera.github.io/whep/reference/whep_registry.md)
  : Read a registry of pinned input files
- [`whep_clear_cache()`](https://eduaguilera.github.io/whep/reference/whep_clear_cache.md)
  : Clear the build pipeline cache
- [`whep_data_access_status()`](https://eduaguilera.github.io/whep/reference/whep_data_access_status.md)
  : Check access to restricted input datasets
- [`whep_assert_publishable()`](https://eduaguilera.github.io/whep/reference/whep_assert_publishable.md)
  : Refuse to publish restricted data
- [`whep_data_access()`](https://eduaguilera.github.io/whep/reference/whep_data_access.md)
  : Report the recorded access provenance of an object
- [`whep_carry_access()`](https://eduaguilera.github.io/whep/reference/whep_carry_access.md)
  : Carry restricted-input provenance onto a derived object

## Code namings

Add name columns in dataframes from their codes or viceversa.

### Polities

- [`polities`](https://eduaguilera.github.io/whep/reference/polities.md)
  : Polities
- [`polity_regions`](https://eduaguilera.github.io/whep/reference/polity_regions.md)
  : Polity-keyed regional and supranational groupings
- [`iso3_successor_map`](https://eduaguilera.github.io/whep/reference/iso3_successor_map.md)
  : Historical ISO3-to-polity successor map
- [`polity_area_crosswalk`](https://eduaguilera.github.io/whep/reference/polity_area_crosswalk.md)
  : FAOSTAT/FABIO area-to-polity crosswalk
- [`polity_label_aliases`](https://eduaguilera.github.io/whep/reference/polity_label_aliases.md)
  : Source label to polity aliases
- [`polity_containment`](https://eduaguilera.github.io/whep/reference/polity_containment.md)
  : Polity containment edges
- [`polity_label_item_corrections`](https://eduaguilera.github.io/whep/reference/polity_label_item_corrections.md)
  : Source label corrections scoped to one item
- [`polity_code_renames`](https://eduaguilera.github.io/whep/reference/polity_code_renames.md)
  : Polity code renames
- [`add_polity_code()`](https://eduaguilera.github.io/whep/reference/add_polity_code.md)
  : Add WHEP polity codes to a table
- [`add_polity_name()`](https://eduaguilera.github.io/whep/reference/add_polity_name.md)
  : Get polity names from polity codes
- [`add_polity_region()`](https://eduaguilera.github.io/whep/reference/add_polity_region.md)
  : Get regional and supranational groupings from polity codes
- [`polity_anchor_drift()`](https://eduaguilera.github.io/whep/reference/polity_anchor_drift.md)
  : Find back-cast rows whose polity label and growth proxy describe
  different territories
- [`polity_coverage_gaps()`](https://eduaguilera.github.io/whep/reference/polity_coverage_gaps.md)
  : Find rows attributed to a polity not live in the row's year
- [`polity_mapping_provenance()`](https://eduaguilera.github.io/whep/reference/polity_mapping_provenance.md)
  : Report which authority a row's territorial identity rests on
- [`diagnose_containment_overlap()`](https://eduaguilera.github.io/whep/reference/diagnose_containment_overlap.md)
  : Diagnose active territorial containment overlaps in reporting polity
  sets
- [`diagnose_reused_iso3_partitions()`](https://eduaguilera.github.io/whep/reference/diagnose_reused_iso3_partitions.md)
  : Diagnose parent-reused-ISO3 partitions in the polity succession
  graph
- [`add_area_code()`](https://eduaguilera.github.io/whep/reference/add_area_code.md)
  : Get area codes from area names
- [`add_area_name()`](https://eduaguilera.github.io/whep/reference/add_area_name.md)
  : Get area names from area codes
- [`get_polity_geometries()`](https://eduaguilera.github.io/whep/reference/get_polity_geometries.md)
  : Get WHEP polity geometries
- [`whep_polity_columns`](https://eduaguilera.github.io/whep/reference/whep_polity_columns.md)
  : Polity columns on WHEP outputs
- [`resolve_polity_label()`](https://eduaguilera.github.io/whep/reference/resolve_polity_label.md)
  : Resolve a source's country label to a polity
- [`resolve_polity_lineage()`](https://eduaguilera.github.io/whep/reference/resolve_polity_lineage.md)
  : Resolve a national row onto the polity its grid support carries that
  year
- [`polity_identity_conventions()`](https://eduaguilera.github.io/whep/reference/polity_identity_conventions.md)
  : Which territorial identity WHEP's year-less objects carry
- [`harmonize_polity_keys()`](https://eduaguilera.github.io/whep/reference/harmonize_polity_keys.md)
  : Harmonize country and region labels to WHEP polity codes
- [`polity_aggregate_drop_list()`](https://eduaguilera.github.io/whep/reference/polity_aggregate_drop_list.md)
  : Return the curated aggregate and non-territory drop-list
- [`validate_polity_keys()`](https://eduaguilera.github.io/whep/reference/validate_polity_keys.md)
  : Validate WHEP polity keys against the canonical format and registry

### Commodity balance sheet items

- [`items_cbs`](https://eduaguilera.github.io/whep/reference/items_cbs.md)
  : Commodity balance sheet items
- [`items_full`](https://eduaguilera.github.io/whep/reference/items_full.md)
  : Full CBS item table
- [`cbs_trade_codes`](https://eduaguilera.github.io/whep/reference/cbs_trade_codes.md)
  : CBS to trade item code mapping
- [`add_item_cbs_code()`](https://eduaguilera.github.io/whep/reference/add_item_cbs_code.md)
  : Get commodity balance sheet item codes from item names
- [`add_item_cbs_name()`](https://eduaguilera.github.io/whep/reference/add_item_cbs_name.md)
  : Get commodity balance sheet item names from item codes

### Primary production items

- [`items_prod`](https://eduaguilera.github.io/whep/reference/items_prod.md)
  : Primary production items
- [`items_prim`](https://eduaguilera.github.io/whep/reference/items_prim.md)
  : Primary production items linked to CBS
- [`items_prod_full`](https://eduaguilera.github.io/whep/reference/items_prod_full.md)
  : Full production item table
- [`add_item_prod_code()`](https://eduaguilera.github.io/whep/reference/add_item_prod_code.md)
  : Get production item codes from item names
- [`add_item_prod_name()`](https://eduaguilera.github.io/whep/reference/add_item_prod_name.md)
  : Get production item names from item codes

### Administrative-statistics vocabularies

Source crop classes and livestock classes of the subnational statistics
readers mapped onto WHEP items and species groups, with the mapping kind
and, for livestock aggregates, the group set whose sum they constrain.

- [`admin_source_vocabularies`](https://eduaguilera.github.io/whep/reference/admin_source_vocabularies.md)
  : Source-item vocabularies for the subnational admin statistics
- [`admin_items_nass`](https://eduaguilera.github.io/whep/reference/admin_items_nass.md)
  : USDA NASS crop series and their WHEP items
- [`admin_items_eurostat`](https://eduaguilera.github.io/whep/reference/admin_items_eurostat.md)
  : Eurostat crop classes and their WHEP items
- [`admin_items_sidra`](https://eduaguilera.github.io/whep/reference/admin_items_sidra.md)
  : IBGE SIDRA crop classes and their WHEP items
- [`admin_items_jrc`](https://eduaguilera.github.io/whep/reference/admin_items_jrc.md)
  : JRC subnational crop classes and their WHEP items
- [`admin_species_nass`](https://eduaguilera.github.io/whep/reference/admin_species_nass.md)
  : USDA NASS livestock series and their WHEP species groups
- [`admin_species_eurostat`](https://eduaguilera.github.io/whep/reference/admin_species_eurostat.md)
  : Eurostat livestock classes and their WHEP species groups
- [`admin_species_sidra`](https://eduaguilera.github.io/whep/reference/admin_species_sidra.md)
  : IBGE SIDRA herd types and their WHEP species groups

## Reference tables

Lookup and coefficient tables used internally across the pipeline.

- [`animals_codes`](https://eduaguilera.github.io/whep/reference/animals_codes.md)
  : Animal codes and classifications
- [`biomass_coefs`](https://eduaguilera.github.io/whep/reference/biomass_coefs.md)
  : Biomass coefficients for crops and livestock products
- [`cb_processing`](https://eduaguilera.github.io/whep/reference/cb_processing.md)
  : Commodity balance sheet processing fractions
- [`cft_mapping`](https://eduaguilera.github.io/whep/reference/cft_mapping.md)
  : FAOSTAT crop to LPJmL crop functional type (CFT) mapping
- [`coello_synthetic_n`](https://eduaguilera.github.io/whep/reference/coello_synthetic_n.md)
  : Coello (2025) crop-specific synthetic nitrogen application rates
- [`crops_eurostat`](https://eduaguilera.github.io/whep/reference/crops_eurostat.md)
  : Eurostat crop classification codes
- [`crops_manure_n`](https://eduaguilera.github.io/whep/reference/crops_manure_n.md)
  : Manure nitrogen application by crop and country
- [`lassaletta_grassland_share`](https://eduaguilera.github.io/whep/reference/lassaletta_grassland_share.md)
  : Grassland share of synthetic nitrogen by country and year
- [`liv_lu_coefs`](https://eduaguilera.github.io/whep/reference/liv_lu_coefs.md)
  : Livestock unit coefficients
- [`mueller_synthetic_n`](https://eduaguilera.github.io/whep/reference/mueller_synthetic_n.md)
  : Synthetic nitrogen application rates by crop and country
- [`primary_double`](https://eduaguilera.github.io/whep/reference/primary_double.md)
  : Items with double-counting in production statistics
- [`regime_yield_crop_mapping`](https://eduaguilera.github.io/whep/reference/regime_yield_crop_mapping.md)
  : Crop sources for the irrigated:rainfed regime yield ratio
- [`smil_2001_synthetic_n_global`](https://eduaguilera.github.io/whep/reference/smil_2001_synthetic_n_global.md)
  : Smil (2001) global synthetic nitrogen production, 1913-2000

## Data sources

Get a tidy dataframe with the found sources for different data.

- [`expand_trade_sources()`](https://eduaguilera.github.io/whep/reference/expand_trade_sources.md)
  : Trade data sources

## Nitrogen typologies Spain

Functions to generate data for N inputs, outputs, production, destinies,
typologies, etc.

- [`create_typologies_of_josette()`](https://eduaguilera.github.io/whep/reference/create_typologies_of_josette.md)
  : Typologies of Josette
- [`create_typologies_grafs_spain()`](https://eduaguilera.github.io/whep/reference/create_typologies_grafs_spain.md)
  : Typologies of Julia
- [`create_alfredos_typologies()`](https://eduaguilera.github.io/whep/reference/create_alfredos_typologies.md)
  : Alfredo's typology classification
- [`create_typologies_whep()`](https://eduaguilera.github.io/whep/reference/create_typologies_whep.md)
  : Create WHEP typologies for Spain
- [`run_typology_sensitivity()`](https://eduaguilera.github.io/whep/reference/run_typology_sensitivity.md)
  : Run one-at-a-time sensitivity analysis on typology thresholds.
- [`run_typology_area_sensitivity()`](https://eduaguilera.github.io/whep/reference/run_typology_area_sensitivity.md)
  : Reclassify typologies with Julia's and Josette's thresholds, on both
  area bases
- [`plot_typology_indicators_panel()`](https://eduaguilera.github.io/whep/reference/plot_typology_indicators_panel.md)
  : Plot four N indicators as time series per typology
- [`plot_typology_periods_panel()`](https://eduaguilera.github.io/whep/reference/plot_typology_periods_panel.md)
  : Plot four N indicators as period comparisons per typology

## Data-frame utilities

Declare a table’s schema once, as serializable data, then build it,
reach it or prove it.
[`empty_table_from_schema()`](https://eduaguilera.github.io/whep/reference/empty_table_from_schema.md)
turns the schema into the typed zero-row table it describes;
[`ensure_columns()`](https://eduaguilera.github.io/whep/reference/ensure_columns.md)
coerces a table onto such a prototype;
[`check_table_schema()`](https://eduaguilera.github.io/whep/reference/check_table_schema.md)
reports every violation of a declarative schema without touching the
table, and
[`assert_table_schema()`](https://eduaguilera.github.io/whep/reference/assert_table_schema.md)
is the build-time gate over the same schema.

- [`empty_table_from_schema()`](https://eduaguilera.github.io/whep/reference/empty_table_from_schema.md)
  : Build a typed zero-row table from a declarative schema.
- [`ensure_columns()`](https://eduaguilera.github.io/whep/reference/ensure_columns.md)
  : Complete columns from a typed prototype.
- [`check_table_schema()`](https://eduaguilera.github.io/whep/reference/check_table_schema.md)
  : Check a table against a declarative schema.
- [`assert_table_schema()`](https://eduaguilera.github.io/whep/reference/assert_table_schema.md)
  : Assert that a table conforms to a declarative schema.

## Measurement conversions and bounds

Explicit unit conversions and non-mutating numeric-bound diagnostics.
[`convert_area_to_kha()`](https://eduaguilera.github.io/whep/reference/convert_area_to_kha.md)
converts canonical area unit codes to thousand hectares;
[`convert_to_share()`](https://eduaguilera.github.io/whep/reference/convert_to_share.md)
converts canonical percent or fraction codes to share fractions;
[`check_numeric_bounds()`](https://eduaguilera.github.io/whep/reference/check_numeric_bounds.md)
reports lower, upper, missingness, and non-finite violations without
modifying the input table.

- [`convert_area_to_kha()`](https://eduaguilera.github.io/whep/reference/convert_area_to_kha.md)
  : Convert area values to thousand hectares.
- [`convert_to_share()`](https://eduaguilera.github.io/whep/reference/convert_to_share.md)
  : Convert percentages or fractions to share fractions.
- [`check_numeric_bounds()`](https://eduaguilera.github.io/whep/reference/check_numeric_bounds.md)
  : Diagnose numeric-bound, missingness, and finiteness violations.

## Absent-input guards

Assert that an input *arrived*, never that the totals it feeds
reconcile. Zero satisfies a sum, so a consistency identity, a
conservation check and a row count are all passed by an absence.
[`check_inputs_supplied()`](https://eduaguilera.github.io/whep/reference/check_inputs_supplied.md)
refuses a column that is missing, or present and identically zero or
missing;
[`check_labels_supplied()`](https://eduaguilera.github.io/whep/reference/check_labels_supplied.md)
refuses a value vocabulary that no longer carries the labels a filter
selects on, and names what it carries instead;
[`stamp_inputs_supplied()`](https://eduaguilera.github.io/whep/reference/stamp_inputs_supplied.md)
writes the provenance label the first one reads, which no arithmetic
downstream can forge.

- [`check_inputs_supplied()`](https://eduaguilera.github.io/whep/reference/check_inputs_supplied.md)
  : Refuse an input that was never supplied
- [`check_labels_supplied()`](https://eduaguilera.github.io/whep/reference/check_labels_supplied.md)
  : Refuse a value vocabulary that no longer contains the labels a
  filter needs
- [`check_crop_area_coverage()`](https://eduaguilera.github.io/whep/reference/check_crop_area_coverage.md)
  : Detect crop nitrogen inputs whose polity-year has zero land support.
- [`stamp_inputs_supplied()`](https://eduaguilera.github.io/whep/reference/stamp_inputs_supplied.md)
  : Record which optional inputs a build consumed

## Gap filling functions

Functions to fill gaps (NA values) in time-dependent variables using
different methods.
[`interp_vec()`](https://eduaguilera.github.io/whep/reference/interp_vec.md)
is the vector-level interpolation primitive behind
`fill_linear(log_space = TRUE)`, for callers working with plain vectors.

- [`fill_linear()`](https://eduaguilera.github.io/whep/reference/fill_linear.md)
  : Fill gaps by linear interpolation, or carrying forward or backward.
- [`fill_sum()`](https://eduaguilera.github.io/whep/reference/fill_sum.md)
  : Fill gaps summing the previous value of a variable to the value of
  another variable.
- [`fill_proxy_growth()`](https://eduaguilera.github.io/whep/reference/fill_proxy_growth.md)
  : Fill gaps using growth rates from proxy variables
- [`interp_vec()`](https://eduaguilera.github.io/whep/reference/interp_vec.md)
  : Interpolate anchor points at arbitrary output positions.

## Multi-source consolidation

Reduce a multi-source panel to one winning row per cell by source
priority, with measure-aware demotion, coverage and quality tie-breaks,
an isolated-flip continuity override, correlated precision pooling, and
pooling diagnostics.

- [`consolidate_sources()`](https://eduaguilera.github.io/whep/reference/consolidate_sources.md)
  : Consolidate a multi-source panel to one winning row per cell.
- [`default_source_correlations()`](https://eduaguilera.github.io/whep/reference/default_source_correlations.md)
  : Return default derived-vintage source correlations for precision
  pooling
- [`diagnose_precision_pooling()`](https://eduaguilera.github.io/whep/reference/diagnose_precision_pooling.md)
  : Diagnose priority, independent precision, and correlated precision
  pooling

## Decomposition analysis

Functions for index decomposition analysis, and LMDI decomposition of
territorial nitrogen surplus and losses (cropland, semi-natural,
livestock manure, urban), specialization and crop-livestock connectivity
covariance, and destiny-mix shifts.

- [`calculate_lmdi()`](https://eduaguilera.github.io/whep/reference/calculate_lmdi.md)
  : Calculate LMDI decomposition.
- [`decompose_weighted_ratio()`](https://eduaguilera.github.io/whep/reference/decompose_weighted_ratio.md)
  : Decompose a weighted aggregate ratio.
- [`decompose_cropland_surplus()`](https://eduaguilera.github.io/whep/reference/decompose_cropland_surplus.md)
  : Decompose cropland N surplus into size, intensity, and inefficiency
  drivers
- [`decompose_semi_natural_surplus()`](https://eduaguilera.github.io/whep/reference/decompose_semi_natural_surplus.md)
  : Decompose semi-natural agroecosystem N surplus into size, intensity,
  and inefficiency drivers
- [`decompose_manure_losses()`](https://eduaguilera.github.io/whep/reference/decompose_manure_losses.md)
  : Decompose livestock manure management losses into herd, feed,
  excretion, and management-loss drivers
- [`decompose_urban_losses()`](https://eduaguilera.github.io/whep/reference/decompose_urban_losses.md)
  : Decompose urban nitrogen losses into population, per-capita, and
  recycling drivers
- [`decompose_terr_losses()`](https://eduaguilera.github.io/whep/reference/decompose_terr_losses.md)
  : Decompose total territorial N losses into compartments and
  mechanisms
- [`decompose_terr_losses_periods()`](https://eduaguilera.github.io/whep/reference/decompose_terr_losses_periods.md)
  : Decompose territorial N losses by reference period (chained)
- [`decompose_specialization_cov()`](https://eduaguilera.github.io/whep/reference/decompose_specialization_cov.md)
  : Decompose specialization from diversification via the Olley-Pakes
  allocation covariance
- [`decompose_crop_livestock_conn()`](https://eduaguilera.github.io/whep/reference/decompose_crop_livestock_conn.md)
  : Compute the crop-livestock connectivity index per province
- [`decompose_destiny_mix()`](https://eduaguilera.github.io/whep/reference/decompose_destiny_mix.md)
  : Compute the national cropland destiny mix over time
- [`plot_loss_decomp()`](https://eduaguilera.github.io/whep/reference/plot_loss_decomp.md)
  : Plot cumulative drivers of the change in territorial N losses
- [`plot_loss_decomp_periods()`](https://eduaguilera.github.io/whep/reference/plot_loss_decomp_periods.md)
  : Plot period-based drivers of the change in territorial N losses
- [`plot_loss_decomp_periods_panel()`](https://eduaguilera.github.io/whep/reference/plot_loss_decomp_periods_panel.md)
  : Plot period-based drivers of territorial N losses, as one combined
  panel plot
- [`plot_loss_decomp_rolling()`](https://eduaguilera.github.io/whep/reference/plot_loss_decomp_rolling.md)
  : Plot rolling-mean year-on-year drivers of the change in territorial
  N losses
- [`plot_loss_decomp_rolling_panel()`](https://eduaguilera.github.io/whep/reference/plot_loss_decomp_rolling_panel.md)
  : Plot rolling-mean year-on-year drivers of territorial N losses, as
  one combined panel plot
- [`plot_loss_decomp_yearly()`](https://eduaguilera.github.io/whep/reference/plot_loss_decomp_yearly.md)
  : Plot year-on-year (non-cumulative) drivers of the change in
  territorial N losses
- [`plot_compart_factor()`](https://eduaguilera.github.io/whep/reference/plot_compart_factor.md)
  : Plot each compartment's own factor breakdown
- [`plot_compart_factor_periods()`](https://eduaguilera.github.io/whep/reference/plot_compart_factor_periods.md)
  : Plot each compartment's own factor breakdown by period, as one
  combined panel plot
- [`plot_compart_factor_roll()`](https://eduaguilera.github.io/whep/reference/plot_compart_factor_roll.md)
  : Plot each compartment's own factor breakdown, rolling mean
- [`plot_compart_factor_roll_panel()`](https://eduaguilera.github.io/whep/reference/plot_compart_factor_roll_panel.md)
  : Plot each compartment's own factor breakdown, rolling mean, as one
  combined panel plot
- [`plot_compart_factor_yearly()`](https://eduaguilera.github.io/whep/reference/plot_compart_factor_yearly.md)
  : Plot each compartment's own factor breakdown, year-on-year
  (non-cumulative)
- [`plot_specialization_cov()`](https://eduaguilera.github.io/whep/reference/plot_specialization_cov.md)
  : Plot the specialization-vs-diversification allocation covariance
- [`plot_crop_livestock_conn()`](https://eduaguilera.github.io/whep/reference/plot_crop_livestock_conn.md)
  : Plot the crop-livestock connectivity index
- [`plot_destiny_mix()`](https://eduaguilera.github.io/whep/reference/plot_destiny_mix.md)
  : Plot the cropland destiny mix over time

## Circularity index

Finn’s cycling index for the nitrogen flow network.

- [`create_finn_indicator()`](https://eduaguilera.github.io/whep/reference/create_finn_indicator.md)
  : Calculate Finn Cycling Index for each province and year
- [`plot_finn_circularity()`](https://eduaguilera.github.io/whep/reference/plot_finn_circularity.md)
  : Plot Finn Cycling Index evolution and period comparison

## National trade validation

Compare provincial-model trade flows against raw FAOSTAT bilateral trade
totals.

- [`compute_trade_flows_raw()`](https://eduaguilera.github.io/whep/reference/compute_trade_flows_raw.md)
  : Compute national trade flows: model vs. raw historical FAO series
- [`validate_national_trade()`](https://eduaguilera.github.io/whep/reference/validate_national_trade.md)
  : Validate national net trade balance
- [`validate_national_trade_raw()`](https://eduaguilera.github.io/whep/reference/validate_national_trade_raw.md)
  : Validate national net trade against raw historical FAO series
- [`plot_national_trade_flows_raw()`](https://eduaguilera.github.io/whep/reference/plot_national_trade_flows_raw.md)
  : Plot national trade flows: model vs. raw historical FAO series
- [`plot_national_trade_validation()`](https://eduaguilera.github.io/whep/reference/plot_national_trade_validation.md)
  : Plot national net trade validation
- [`europe_fao_spain_trade`](https://eduaguilera.github.io/whep/reference/europe_fao_spain_trade.md)
  : Spain's historical export and import series, 1849-1960

## Grazing-water methods

Build native grassland evapotranspiration and compare explicitly
supplied biomass, occupation and economic attribution bases.

- [`build_grazing_water_lpjml()`](https://eduaguilera.github.io/whep/reference/build_grazing_water_lpjml.md)
  : Build native grassland evapotranspiration from an LPJmL run.
- [`calculate_grazing_water()`](https://eduaguilera.github.io/whep/reference/calculate_grazing_water.md)
  : Attribute grazing water with an explicit accounting basis.

## Multi-regional input-output model

Build and analyze multi-regional input-output (MRIO) models following
the FABIO framework.

- [`build_io_model()`](https://eduaguilera.github.io/whep/reference/build_io_model.md)
  : Build multi-regional input-output model.
- [`compute_leontief_inverse()`](https://eduaguilera.github.io/whep/reference/compute_leontief_inverse.md)
  : Compute Leontief inverse.
- [`balance_ras()`](https://eduaguilera.github.io/whep/reference/balance_ras.md)
  : Balance a matrix to target margins by RAS.
- [`balance_io_flows()`](https://eduaguilera.github.io/whep/reference/balance_io_flows.md)
  : Balance input-output flows so the footprint conserves.
- [`compute_footprint()`](https://eduaguilera.github.io/whep/reference/compute_footprint.md)
  : Compute environmental footprints.
- [`build_footprint()`](https://eduaguilera.github.io/whep/reference/build_footprint.md)
  : Compute a footprint end-to-end from an extension table.
- [`align_extension()`](https://eduaguilera.github.io/whep/reference/align_extension.md)
  : Align an extension table to input-output sector labels.
- [`compute_footprint_paths()`](https://eduaguilera.github.io/whep/reference/compute_footprint_paths.md)
  : Compute first-use footprint paths.
- [`compute_fp_product_paths()`](https://eduaguilera.github.io/whep/reference/compute_fp_product_paths.md)
  : Compute final-product footprint paths.
- [`add_footprint_product_stage()`](https://eduaguilera.github.io/whep/reference/add_footprint_product_stage.md)
  : Add a final-demand product-area stage to footprints.
- [`build_crop_land_extension()`](https://eduaguilera.github.io/whep/reference/build_crop_land_extension.md)
  : Build per-crop physical cropland extension.
- [`get_crop_land_extension()`](https://eduaguilera.github.io/whep/reference/get_crop_land_extension.md)
  : Get the per-crop physical cropland extension from spatialization
  inputs.
- [`get_arable_permanent_land()`](https://eduaguilera.github.io/whep/reference/get_arable_permanent_land.md)
  : Physical arable and permanent-crop land base (fallow-inclusive).
- [`build_fao_arable_fallow_extension()`](https://eduaguilera.github.io/whep/reference/build_fao_arable_fallow_extension.md)
  : Build a per-crop physical land extension with FAO fallow-inclusive
  arable land.
- [`build_cropgrids_land_extension()`](https://eduaguilera.github.io/whep/reference/build_cropgrids_land_extension.md)
  : Build a per-crop physical land extension from CROPGRIDS.
- [`build_hayr_land_extension()`](https://eduaguilera.github.io/whep/reference/build_hayr_land_extension.md)
  : Build a hectare-year (land-occupation) crop land extension.
- [`build_grassland_land_extension()`](https://eduaguilera.github.io/whep/reference/build_grassland_land_extension.md)
  : Build the native grassland land extension.
- [`build_livestock_ghg_extension()`](https://eduaguilera.github.io/whep/reference/build_livestock_ghg_extension.md)
  : Build the livestock greenhouse-gas emissions extension.
- [`build_energy_co2_extension()`](https://eduaguilera.github.io/whep/reference/build_energy_co2_extension.md)
  : Build the livestock energy-use CO2 footprint extension (meat only).
- [`build_crop_soil_n2o_extension()`](https://eduaguilera.github.io/whep/reference/build_crop_soil_n2o_extension.md)
  : Build the crop/soil N2O extension.
- [`gridded_fallow_weights()`](https://eduaguilera.github.io/whep/reference/gridded_fallow_weights.md)
  : Build agro-climatic, rainfed-gated fallow allocation weights.
- [`attribute_fallow_to_crops()`](https://eduaguilera.github.io/whep/reference/attribute_fallow_to_crops.md)
  : Attribute reported fallow land to crops.
- [`plot_footprint_sankey()`](https://eduaguilera.github.io/whep/reference/plot_footprint_sankey.md)
  : Interactive footprint Sankey viewer
- [`compute_footprint_balance()`](https://eduaguilera.github.io/whep/reference/compute_footprint_balance.md)
  : Compute land footprints by physical trade balance.
- [`build_land_balance_footprint()`](https://eduaguilera.github.io/whep/reference/build_land_balance_footprint.md)
  : Build a consumption land footprint by physical trade balance.
- [`melt_bilateral_trade()`](https://eduaguilera.github.io/whep/reference/melt_bilateral_trade.md)
  : Melt a bilateral trade matrix to long format.
- [`compare_footprint_methods()`](https://eduaguilera.github.io/whep/reference/compare_footprint_methods.md)
  : Compare two footprint estimates.
- [`allocate_grazing_to_products()`](https://eduaguilera.github.io/whep/reference/allocate_grazing_to_products.md)
  : Allocate grazing land forward to livestock products.
- [`build_grazing_feed_footprint()`](https://eduaguilera.github.io/whep/reference/build_grazing_feed_footprint.md)
  : Build a grazing-land footprint by forward feed-allocation.

## Trustworthiness and quality control

Checks that make footprint, balance and time-series results trustworthy:
conservation invariants, accounting identities, within-series jump
detection (the level-2 detector of the AFE data-validation framework),
completeness against an expected key lattice, and other data-quality
diagnostics.

- [`check_footprint_conservation()`](https://eduaguilera.github.io/whep/reference/check_footprint_conservation.md)
  : Check footprint conservation against direct extensions.
- [`summarise_conservation()`](https://eduaguilera.github.io/whep/reference/summarise_conservation.md)
  : Summarise a footprint conservation report.
- [`assert_footprint_invariants()`](https://eduaguilera.github.io/whep/reference/assert_footprint_invariants.md)
  : Assert that footprint conservation invariants hold.
- [`check_supply_use_balance()`](https://eduaguilera.github.io/whep/reference/check_supply_use_balance.md)
  : Check the commodity balance sheet supply-use identity.
- [`diagnose_fbs_trade_mechanisms()`](https://eduaguilera.github.io/whep/reference/diagnose_fbs_trade_mechanisms.md)
  : Diagnose mechanisms behind FBS global trade imbalances
- [`diagnose_pre1961_fish_production()`](https://eduaguilera.github.io/whep/reference/diagnose_pre1961_fish_production.md)
  : Diagnose pre-1961 FishStat production against 1961 CBS/FBS anchors
- [`diagnose_pre1961_fish_stock_draw()`](https://eduaguilera.github.io/whep/reference/diagnose_pre1961_fish_stock_draw.md)
  : Diagnose pre-1961 unbacked fish supply and candidate CBS treatments
- [`diagnose_fishstat_weight_basis()`](https://eduaguilera.github.io/whep/reference/diagnose_fishstat_weight_basis.md)
  : Diagnose product-weight versus live-weight FishStat trade
- [`diagnose_meat_nes_backcast()`](https://eduaguilera.github.io/whep/reference/diagnose_meat_nes_backcast.md)
  : Diagnose pre-1961 "Meat nes" (1166) back-cast exposure and collapse
  signals
- [`compare_meat_nes_policies()`](https://eduaguilera.github.io/whep/reference/compare_meat_nes_policies.md)
  : Compare Policy-18 back-cast regimes for "Meat nes" (item 1166)
- [`diagnose_zero_stock_effect()`](https://eduaguilera.github.io/whep/reference/diagnose_zero_stock_effect.md)
  : Diagnose the effect of forcing zero stock variation in CBS
- [`diagnose_stock_vintage_footprint()`](https://eduaguilera.github.io/whep/reference/diagnose_stock_vintage_footprint.md)
  : Diagnose stock-vintage footprint non-conservation
- [`diagnose_tobacco_manufacturing()`](https://eduaguilera.github.io/whep/reference/diagnose_tobacco_manufacturing.md)
  : Diagnose tobacco leaf-to-product double-counting
- [`diagnose_cereal_bran()`](https://eduaguilera.github.io/whep/reference/diagnose_cereal_bran.md)
  : Diagnose cereal milling bran hidden in CBS food
- [`diagnose_french_dom_crop_gap()`](https://eduaguilera.github.io/whep/reference/diagnose_french_dom_crop_gap.md)
  : Diagnose French overseas departments crop gap in primary production
- [`diagnose_fodder_level_jumps()`](https://eduaguilera.github.io/whep/reference/diagnose_fodder_level_jumps.md)
  : Diagnose multi-fold fodder level jumps and plateaus
- [`diagnose_int_yield_seam_jumps()`](https://eduaguilera.github.io/whep/reference/diagnose_int_yield_seam_jumps.md)
  : Diagnose seam jumps in international historical yields
- [`check_series_jumps()`](https://eduaguilera.github.io/whep/reference/check_series_jumps.md)
  : Flag implausible year-on-year jumps in a time series.
- [`check_keys_complete()`](https://eduaguilera.github.io/whep/reference/check_keys_complete.md)
  : Refuse an aggregate built over an incomplete key lattice
- [`key_lattice_gaps()`](https://eduaguilera.github.io/whep/reference/key_lattice_gaps.md)
  : Report the expected keys that no row supplies
- [`check_fodder_land_share()`](https://eduaguilera.github.io/whep/reference/check_fodder_land_share.md)
  : Check how much arable land the fallow split attributes to fodder
  crops.
- [`check_arable_composition()`](https://eduaguilera.github.io/whep/reference/check_arable_composition.md)
  : Check where the arable-land extension changes composition mid-panel.
- [`check_parquet_integrity()`](https://eduaguilera.github.io/whep/reference/check_parquet_integrity.md)
  : Check the structural integrity of a Parquet file.
- [`assert_parquet_integrity()`](https://eduaguilera.github.io/whep/reference/assert_parquet_integrity.md)
  : Assert that a Parquet file is structurally sound.
- [`write_parquet_checked()`](https://eduaguilera.github.io/whep/reference/write_parquet_checked.md)
  : Write a Parquet file and verify it before returning.
- [`write_table_checked()`](https://eduaguilera.github.io/whep/reference/write_table_checked.md)
  : Write a table to disk safely and verifiably.

### Uncertainty and sensitivity

Propagate input uncertainty through a footprint, combine data-quality
coefficients of variation, and rank sectors by local sensitivity.

- [`propagate_fp_uncertainty()`](https://eduaguilera.github.io/whep/reference/propagate_fp_uncertainty.md)
  : Propagate input uncertainty through a footprint.
- [`combine_cov()`](https://eduaguilera.github.io/whep/reference/combine_cov.md)
  : Combine independent coefficient-of-variation components.
- [`footprint_sensitivity()`](https://eduaguilera.github.io/whep/reference/footprint_sensitivity.md)
  : Local sensitivity of a footprint to each extension.

### Provenance and reproducibility

Record and carry the code and input versions behind a result so any
number can be traced back to what produced it.

- [`record_provenance()`](https://eduaguilera.github.io/whep/reference/record_provenance.md)
  : Record provenance for a reproducible result.
- [`attach_provenance()`](https://eduaguilera.github.io/whep/reference/attach_provenance.md)
  : Attach a provenance record to a result.
- [`get_provenance()`](https://eduaguilera.github.io/whep/reference/get_provenance.md)
  : Retrieve a result's provenance record.

### Row-level evidence

Record what each row of a result rests on — the producer, its source
version and the row’s documented evidence fields — as a keyed sidecar
table that survives the joins an attribute would not.
[`row_evidence()`](https://eduaguilera.github.io/whep/reference/row_evidence.md)
produces it,
[`row_evidence_schema()`](https://eduaguilera.github.io/whep/reference/row_evidence_schema.md)
is its contract,
[`combine_row_evidence()`](https://eduaguilera.github.io/whep/reference/combine_row_evidence.md)
merges producers without letting one overwrite another,
[`evidence_conflicts()`](https://eduaguilera.github.io/whep/reference/evidence_conflicts.md)
reports where they disagree, and
[`evidence_for()`](https://eduaguilera.github.io/whep/reference/evidence_for.md)
carries evidence through a join.

- [`row_evidence()`](https://eduaguilera.github.io/whep/reference/row_evidence.md)
  : Produce row-level evidence for a table.
- [`row_evidence_schema()`](https://eduaguilera.github.io/whep/reference/row_evidence_schema.md)
  : The declarative schema of a row-evidence table.
- [`combine_row_evidence()`](https://eduaguilera.github.io/whep/reference/combine_row_evidence.md)
  : Combine row evidence from several producers.
- [`evidence_conflicts()`](https://eduaguilera.github.io/whep/reference/evidence_conflicts.md)
  : Report where row evidence disagrees.
- [`evidence_for()`](https://eduaguilera.github.io/whep/reference/evidence_for.md)
  : Carry row evidence through a join or a filter.

### Scope and transparency

Attach a machine-readable goal-and-scope record (method, boundary,
allocation, vintage, limitations) to a footprint result.

- [`footprint_scope()`](https://eduaguilera.github.io/whep/reference/footprint_scope.md)
  : Describe the scope of a footprint result.
- [`attach_scope()`](https://eduaguilera.github.io/whep/reference/attach_scope.md)
  : Attach a scope record to a result.
- [`get_scope()`](https://eduaguilera.github.io/whep/reference/get_scope.md)
  : Retrieve a result's scope record.

## Livestock emissions

Calculate livestock GHG emissions using IPCC 2019 Tier 1 and Tier 2
methods for enteric methane, manure methane, and manure nitrous oxide.

- [`prepare_livestock_emissions()`](https://eduaguilera.github.io/whep/reference/prepare_livestock_emissions.md)
  : Prepare production data for livestock emission calculations.

- [`get_carcass_dressing_pct()`](https://eduaguilera.github.io/whep/reference/get_carcass_dressing_pct.md)
  : Retrieve carcass dressing percentages by species and polity.

- [`get_dressing_pct_catalog()`](https://eduaguilera.github.io/whep/reference/get_dressing_pct_catalog.md)
  : Return sourced carcass dressing-percentage catalog across all meat
  items

- [`diagnose_dressing_percentages()`](https://eduaguilera.github.io/whep/reference/diagnose_dressing_percentages.md)
  : Diagnose carcass dressing-percentage coverage and bridge sensitivity

- [`calculate_livestock_emissions()`](https://eduaguilera.github.io/whep/reference/calculate_livestock_emissions.md)
  : Calculate all livestock emissions.

- [`build_gridded_livestock_emissions()`](https://eduaguilera.github.io/whep/reference/build_gridded_livestock_emissions.md)
  : Build per-cell livestock greenhouse-gas emissions.

- [`build_cell_climate_zone()`](https://eduaguilera.github.io/whep/reference/build_cell_climate_zone.md)
  : Build the per-cell IPCC climate zone from CRU mean annual
  temperature.

- [`build_cell_moisture_regime()`](https://eduaguilera.github.io/whep/reference/build_cell_moisture_regime.md)
  : Build the IPCC 2019 wet/dry moisture regime of WHEP's crop land.

- [`livestock_emissions_to_kt()`](https://eduaguilera.github.io/whep/reference/livestock_emissions_to_kt.md)
  : Convert IPCC per-animal livestock emissions from kilograms to
  kilotonnes.

- [`calculate_enteric_ch4()`](https://eduaguilera.github.io/whep/reference/calculate_enteric_ch4.md)
  : Calculate enteric methane emissions.

- [`diagnose_enteric_ch4_tier_gap()`](https://eduaguilera.github.io/whep/reference/diagnose_enteric_ch4_tier_gap.md)
  : Diagnose Tier 2 versus Tier 1 enteric CH4 emission gaps

- [`calculate_manure_emissions()`](https://eduaguilera.github.io/whep/reference/calculate_manure_emissions.md)
  : Calculate manure emissions (CH4 + N2O).

- [`manure_engine_options`](https://eduaguilera.github.io/whep/reference/manure_engine_options.md)
  : Manure engine options

- [`get_typical_animal_mass()`](https://eduaguilera.github.io/whep/reference/get_typical_animal_mass.md)
  : Get typical animal mass by live-animal item and IPCC region.

- [`animal_mass_table()`](https://eduaguilera.github.io/whep/reference/animal_mass_table.md)
  : Return Policy-18 typical animal mass catalog by CBS item and IPCC
  region

- [`diagnose_animal_mass_coverage()`](https://eduaguilera.github.io/whep/reference/diagnose_animal_mass_coverage.md)
  : Diagnose typical animal mass coverage and borrowing on a livestock
  herd table

- [`estimate_n_excretion()`](https://eduaguilera.github.io/whep/reference/estimate_n_excretion.md)
  : Estimate livestock nitrogen, carbon and volatile-solids excretion.

- [`get_ipcc_2019_refinement_coefs()`](https://eduaguilera.github.io/whep/reference/get_ipcc_2019_refinement_coefs.md)
  : Return verified IPCC 2019 Refinement Tier 1 livestock coefficients

- [`diagnose_ipcc_2019_divergence()`](https://eduaguilera.github.io/whep/reference/diagnose_ipcc_2019_divergence.md)
  :

  Diagnose divergence between legacy `ipcc_2019_*` datasets and 2019
  Refinement

- [`check_excretion_faostat_floor()`](https://eduaguilera.github.io/whep/reference/check_excretion_faostat_floor.md)
  : Check WHEP N excretion against FAOSTAT element 72538 and
  pasture-residual floor

- [`get_live_animal_nutrients()`](https://eduaguilera.github.io/whep/reference/get_live_animal_nutrients.md)
  : Return live-animal whole-body nutrient composition

- [`check_live_animal_n_retention()`](https://eduaguilera.github.io/whep/reference/check_live_animal_n_retention.md)
  : Cross-check live-animal nitrogen retention by mass balance

- [`get_reindeer_ipcc_coefs()`](https://eduaguilera.github.io/whep/reference/get_reindeer_ipcc_coefs.md)
  : Return IPCC default coefficients for domesticated reindeer

- [`check_reindeer_item1171_overlap()`](https://eduaguilera.github.io/whep/reference/check_reindeer_item1171_overlap.md)
  : Check reindeer herd counts for overlap with FAOSTAT item 1171

- [`diagnose_other_birds_gap()`](https://eduaguilera.github.io/whep/reference/diagnose_other_birds_gap.md)
  : Diagnose omitted FAOSTAT "Other birds" (item 1083) livestock gap

- [`split_manure_management()`](https://eduaguilera.github.io/whep/reference/split_manure_management.md)
  : Split livestock excretion across manure-management systems.

- [`add_manure_bedding()`](https://eduaguilera.github.io/whep/reference/add_manure_bedding.md)
  : Add bedding carbon and nitrogen to the housed manure streams.

- [`apply_management_losses()`](https://eduaguilera.github.io/whep/reference/apply_management_losses.md)
  : Apply IPCC manure-management losses to the collected manure streams.

- [`build_livestock_nutrient_flows()`](https://eduaguilera.github.io/whep/reference/build_livestock_nutrient_flows.md)
  : Build livestock nutrient flows from realised feed intake.

- [`allocate_manure_to_land()`](https://eduaguilera.github.io/whep/reference/allocate_manure_to_land.md)
  : Allocate field-available manure to cropland and grassland by crop.

- [`summarize_manure_fates()`](https://eduaguilera.github.io/whep/reference/summarize_manure_fates.md)
  : Summarize manure allocation fates and reconcile total mass.

- [`allocate_manure_transport()`](https://eduaguilera.github.io/whep/reference/allocate_manure_transport.md)
  : Spill surplus manure to neighbouring cells with spare capacity.

- [`estimate_energy_demand()`](https://eduaguilera.github.io/whep/reference/estimate_energy_demand.md)
  : Estimate energy demand (Gross Energy) - Tier 2

- [`calculate_cohorts_systems()`](https://eduaguilera.github.io/whep/reference/calculate_cohorts_systems.md)
  : Calculate cohort and production system distribution.

- [`calculate_uncertainty_bounds()`](https://eduaguilera.github.io/whep/reference/calculate_uncertainty_bounds.md)
  : Calculate uncertainty bounds for livestock emissions.

- [`build_animal_mass_index()`](https://eduaguilera.github.io/whep/reference/build_animal_mass_index.md)
  : Build a time-varying animal-mass index from carcass-weight series

- [`scale_animal_mass_by_year()`](https://eduaguilera.github.io/whep/reference/scale_animal_mass_by_year.md)
  : Scale constant animal mass by a time-varying live-weight index

## Feed intake

Estimate livestock feed demand and allocate it against feed
availability.

- [`redistribute_feed()`](https://eduaguilera.github.io/whep/reference/redistribute_feed.md)
  : Redistribute available feed supply among livestock demand.
- [`diagnose_grass_shortage()`](https://eduaguilera.github.io/whep/reference/diagnose_grass_shortage.md)
  : Diagnose per-polity cellular grass shortage and beyond-estimate
  grazing
- [`build_origin_residue_kgdm()`](https://eduaguilera.github.io/whep/reference/build_origin_residue_kgdm.md)
  : Build origin-weighted dry-matter content for composite crop-residue
  feed

### Feed coefficient tables

Bouwman and Krausmann feed coefficients, feed taxonomy and diet share
caps.

- [`conv_bouwman`](https://eduaguilera.github.io/whep/reference/conv_bouwman.md)
  : Bouwman feed conversion ratios.
- [`conv_krausmann`](https://eduaguilera.github.io/whep/reference/conv_krausmann.md)
  : Krausmann per head feed intake.
- [`feed_taxonomy`](https://eduaguilera.github.io/whep/reference/feed_taxonomy.md)
  : Feed taxonomy.
- [`max_intake_share`](https://eduaguilera.github.io/whep/reference/max_intake_share.md)
  : Maximum intake shares.

## Livestock coefficient tables

IPCC and GLEAM coefficient tables for livestock emission calculations.

### GLEAM supplement tables

Data from MacLeod et al. (2018) GLEAM 3.0 Supplement S1.

- [`gleam_animal_weights`](https://eduaguilera.github.io/whep/reference/gleam_animal_weights.md)
  : GLEAM animal weights.
- [`gleam_crop_residue_params`](https://eduaguilera.github.io/whep/reference/gleam_crop_residue_params.md)
  : GLEAM crop residue parameters.
- [`gleam_dressing_percentages`](https://eduaguilera.github.io/whep/reference/gleam_dressing_percentages.md)
  : GLEAM dressing percentages.
- [`gleam_enteric_params`](https://eduaguilera.github.io/whep/reference/gleam_enteric_params.md)
  : Enteric methane conversion factors (IPCC defaults, not GLEAM).
- [`gleam_feed_categories`](https://eduaguilera.github.io/whep/reference/gleam_feed_categories.md)
  : GLEAM feed categories.
- [`gleam_feed_composition`](https://eduaguilera.github.io/whep/reference/gleam_feed_composition.md)
  : GLEAM feed use efficiency.
- [`gleam_feed_conversion_ratios`](https://eduaguilera.github.io/whep/reference/gleam_feed_conversion_ratios.md)
  : GLEAM feed conversion ratios for monogastrics.
- [`gleam_feed_digestibility`](https://eduaguilera.github.io/whep/reference/gleam_feed_digestibility.md)
  : GLEAM feed digestibility for ruminants.
- [`gleam_geographic_hierarchy`](https://eduaguilera.github.io/whep/reference/gleam_geographic_hierarchy.md)
  : GLEAM geographic hierarchy.
- [`gleam_livestock_categories`](https://eduaguilera.github.io/whep/reference/gleam_livestock_categories.md)
  : GLEAM livestock categories.
- [`gleam_milk_production`](https://eduaguilera.github.io/whep/reference/gleam_milk_production.md)
  : GLEAM milk production.
- [`gleam_mms_shares`](https://eduaguilera.github.io/whep/reference/gleam_mms_shares.md)
  : GLEAM manure management system shares.
- [`gleam_field_operation_ef`](https://eduaguilera.github.io/whep/reference/gleam_field_operation_ef.md)
  : Emission factors for field operations on feed materials.
- [`gleam_mechanization_levels`](https://eduaguilera.github.io/whep/reference/gleam_mechanization_levels.md)
  : Country-level mechanization levels for feed materials.
- [`gleam_processing_transport_ef`](https://eduaguilera.github.io/whep/reference/gleam_processing_transport_ef.md)
  : Processing and transport emission factors for feeds.
- [`gleam_crop_residue_nitrogen`](https://eduaguilera.github.io/whep/reference/gleam_crop_residue_nitrogen.md)
  : Nitrogen parameters for crop residues of feed materials.
- [`gleam_fracremove`](https://eduaguilera.github.io/whep/reference/gleam_fracremove.md)
  : Country-level fraction of crop residues removed.
- [`gleam_energy_use_ef`](https://eduaguilera.github.io/whep/reference/gleam_energy_use_ef.md)
  : Energy use emission factors for livestock production.

### IPCC 2019 Refinement tables

Emission factors and parameters from IPCC 2019, Vol 4, Ch 10.

- [`ipcc_2019_enteric_ef_cattle`](https://eduaguilera.github.io/whep/reference/ipcc_2019_enteric_ef_cattle.md)
  : IPCC 2019 enteric EF for cattle.
- [`ipcc_2019_enteric_ef_other`](https://eduaguilera.github.io/whep/reference/ipcc_2019_enteric_ef_other.md)
  : IPCC 2019 enteric EF for non-cattle.
- [`ipcc_2019_manure_ch4_ef_cattle`](https://eduaguilera.github.io/whep/reference/ipcc_2019_manure_ch4_ef_cattle.md)
  : IPCC 2019 manure CH4 EF for cattle.
- [`ipcc_2019_manure_ch4_ef_other`](https://eduaguilera.github.io/whep/reference/ipcc_2019_manure_ch4_ef_other.md)
  : IPCC 2019 manure CH4 EF for non-cattle.
- [`ipcc_2019_mcf_manure`](https://eduaguilera.github.io/whep/reference/ipcc_2019_mcf_manure.md)
  : IPCC 2019 MCF for manure management.
- [`ipcc_2019_n_excretion`](https://eduaguilera.github.io/whep/reference/ipcc_2019_n_excretion.md)
  : IPCC 2019 nitrogen excretion rates.
- [`ipcc_2019_n2o_ef_direct`](https://eduaguilera.github.io/whep/reference/ipcc_2019_n2o_ef_direct.md)
  : IPCC 2019 direct N2O emission factors.
- [`ipcc_enteric_ef_tier1`](https://eduaguilera.github.io/whep/reference/ipcc_enteric_ef_tier1.md)
  : IPCC Tier 1 enteric emission factors, as published.
- [`ipcc_manure_ef3`](https://eduaguilera.github.io/whep/reference/ipcc_manure_ef3.md)
  : IPCC direct manure N2O emission factors (EF3), by edition.
- [`ipcc_n_excretion_tier1`](https://eduaguilera.github.io/whep/reference/ipcc_n_excretion_tier1.md)
  : IPCC Tier 1 nitrogen excretion per head, as published.
- [`ipcc_2019_ym`](https://eduaguilera.github.io/whep/reference/ipcc_2019_ym.md)
  : IPCC Ym values.
- [`ipcc_2019_bo`](https://eduaguilera.github.io/whep/reference/ipcc_2019_bo.md)
  : IPCC 2019 Bo values (Table 10.16A).
- [`ipcc_2019_cfi`](https://eduaguilera.github.io/whep/reference/ipcc_2019_cfi.md)
  : IPCC 2019 Cfi values (Table 10.4).

### IPCC 2006 tables

Emission factors from IPCC 2006 Guidelines, Vol 4, Ch 10.

- [`ipcc_2006_enteric_ef`](https://eduaguilera.github.io/whep/reference/ipcc_2006_enteric_ef.md)
  : IPCC 2006 Tier 1 enteric emission factors.
- [`ipcc_2006_manure_ef`](https://eduaguilera.github.io/whep/reference/ipcc_2006_manure_ef.md)
  : IPCC 2006 Tier 1 manure emission factors.
- [`ipcc_2006_mcf_temp`](https://eduaguilera.github.io/whep/reference/ipcc_2006_mcf_temp.md)
  : IPCC 2006 MCF by temperature.

### Tier 2 parameters

Detailed parameters for IPCC Tier 2 calculations.

- [`ipcc_tier2_energy_coefs`](https://eduaguilera.github.io/whep/reference/ipcc_tier2_energy_coefs.md)
  : Tier 2 energy coefficients.
- [`ipcc_tier2_ym_values`](https://eduaguilera.github.io/whep/reference/ipcc_tier2_ym_values.md)
  : Tier 2 Ym values.
- [`ipcc_tier2_bo_values`](https://eduaguilera.github.io/whep/reference/ipcc_tier2_bo_values.md)
  : Tier 2 Bo values.
- [`ipcc_tier2_manure_ash`](https://eduaguilera.github.io/whep/reference/ipcc_tier2_manure_ash.md)
  : Tier 2 manure ash content.
- [`ipcc_tier2_n_retention`](https://eduaguilera.github.io/whep/reference/ipcc_tier2_n_retention.md)
  : Tier 2 nitrogen retention fractions.
- [`livestock_production_defaults`](https://eduaguilera.github.io/whep/reference/livestock_production_defaults.md)
  : Default production parameters.
- [`feed_characteristics`](https://eduaguilera.github.io/whep/reference/feed_characteristics.md)
  : Feed characteristics by diet quality.
- [`livestock_constants`](https://eduaguilera.github.io/whep/reference/livestock_constants.md)
  : Livestock physical constants.

### Other livestock tables

Climate, manure management, and uncertainty tables.

- [`climate_mcf`](https://eduaguilera.github.io/whep/reference/climate_mcf.md)
  : Climate-zone MCF values.
- [`climate_mcf_ipcc`](https://eduaguilera.github.io/whep/reference/climate_mcf_ipcc.md)
  : As-published MCF alternatives to climate_mcf.
- [`regional_mms_distribution`](https://eduaguilera.github.io/whep/reference/regional_mms_distribution.md)
  : Regional MMS distribution.
- [`temperature_adjustment`](https://eduaguilera.github.io/whep/reference/temperature_adjustment.md)
  : Temperature adjustment factors for NEm.
- [`grazing_energy_coefs`](https://eduaguilera.github.io/whep/reference/grazing_energy_coefs.md)
  : Grazing energy coefficients.
- [`indirect_n2o_ef`](https://eduaguilera.github.io/whep/reference/indirect_n2o_ef.md)
  : Indirect N2O emission factors.
- [`uncertainty_ranges`](https://eduaguilera.github.io/whep/reference/uncertainty_ranges.md)
  : Uncertainty ranges for emission parameters.

## Harmonization

Functions to harmonize time series items according to specified mapping.

- [`harmonize_simple()`](https://eduaguilera.github.io/whep/reference/harmonize_simple.md)
  : Harmonize rows labeled "simple" by summing values
- [`harmonize_interpolate()`](https://eduaguilera.github.io/whep/reference/harmonize_interpolate.md)
  : Harmonize advanced cases with interpolation for 1:N groups
