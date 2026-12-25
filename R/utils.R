# Suppress R CMD check warnings for NSE (Non Standard Evaluation)
# data.table symbols (.N, .SD, ., ..) and package-internal dt variables.
#
# Nothing generates this list -- it is hand-maintained, file-grouped prose plus
# strings, and `devtools::document()` never touches it. It is split into
# multiple `utils::globalVariables()` calls so each `c(...)` stays small enough
# for `lintr >= 3.3`'s XML AST linters (#1346, #1677). Two invariants keep it
# workable with many branches in flight, and `tests/testthat/test_utils.R`
# asserts both (#1129):
#
#   1. This file contains nothing but `utils::globalVariables()` calls.
#      That is what makes the `R/utils.R merge=union` line in `.gitattributes`
#      safe: union merge keeps both sides of a conflicting hunk, which is the
#      right answer for an allowlist of strings -- order carries no meaning and
#      `globalVariables()` drops duplicates -- and the wrong answer for
#      anything else. A helper belongs in another file.
#   2. Every `c(...)` list ends in a `NULL` sentinel, so every entry line is
#      comma-terminated. Without it, two branches that each append a block
#      merge into `"last of A"` followed by `"first of B"` with no comma
#      between them -- a syntax error, which union merge would introduce
#      silently. `c()` drops the `NULL`, so the sentinel costs nothing.
#
# Append new symbols as a block at the end of the final call, above the
# sentinel, preceded by a comment naming the file and what the symbols are for.
# Do not reorder or alphabetise: the file-grouped comments are the only thing
# making 2000 lines reviewable.

utils::globalVariables(
  c(
    ".",
    ":=",
    # carbon_balance.R (vectorised SOC march, data.table NSE)
    "cell_key",
    "eff_rate",
    "old_area",
    "k_prev",
    "input_prev",
    "new_stock",
    # conservation.R (footprint + supply-use invariants)
    "status",
    "rel_diff",
    # footprint_balance.R (land-balance method + comparison)
    "from_code",
    "to_code",
    # footprint_grazing.R (forward feed-allocation)
    "intake",
    # build_production.R historical-anchor + prod-side lookups (merged from main)
    ".preserve_historical_tonnes",
    ".source_rank",
    "item_cbs_code_lookup_prod",
    "item_cbs_lookup",
    "item_cbs_lookup_prod",
    "item_prod_lookup",
    "item_prod_lookup_prod",
    "live_anim_code_lookup",
    "live_anim_code_lookup_prod",
    "live_anim_lookup",
    "live_anim_lookup_prod",
    # polities.R + build_production.R (dependency-to-sovereign attribution)
    "sovereign_iso3c",
    "prefix_iso3c",
    "legacy_polity_prefix",
    # crop_npp.R (potential NPP + residues/roots/components)
    "temp_c",
    "temp_grassland_ha",
    "water_input_mm",
    "aet_mm",
    "npp_potential_dm_t_ha",
    "item_prod_code",
    "production_t",
    "area_ha",
    "crop_group",
    "water_regime",
    "modern_share",
    "residue_dm_t",
    NULL
  )
)

utils::globalVariables(
  c(
    "lon",
    "lat",
    # bnf.R (biological nitrogen fixation)
    "clay_pct",
    "irrig_mm",
    "f_env_symbiotic",
    "ndfa_adj",
    "crop_bnf_t",
    "land_use",
    "weed_bnf_t",
    "f_env_nonsymbiotic",
    "nonsymbiotic_bnf_t",
    "bnf_t",
    "legume_category",
    NULL
  )
)

utils::globalVariables(
  c(
    # residue_destiny.R
    "region_krausmann",
    "cat_krausmann",
    "removed_scale",
    "use_share",
    "burn_share",
    "item_cbs_code",
    "avail_dm_t",
    "feed_group",
    "feed_quality",
    "feed_scale",
    "sub_territory",
    # feed_lpjml.R (LPJmL grass-availability read-back)
    "cft_frac",
    # lpjml_hydrology.R (gridded hydrology NetCDF reader)
    "month",
    # water_balance.R (gridded soil water balance + SOC climate drivers)
    "runoff_mm",
    "soil_water_change_mm",
    "consump_blue_mm",
    "consump_green_mm",
    "water_minus_pet_mm",
    "grass_npp_gc_m2",
    "cell_area_ha",
    "grass_avail_dm_t",
    "total",
    "grass_npp",
    "leftover",
    "terr_deficit",
    ".I",
    ".N",
    ".SD",
    "..cols",
    "..dup_cols",
    # data.table update-join (dt[lookup, col := i.col, on = ...]) symbols
    "i.dest_share_global",
    "i.domestic_supply",
    "i.harvest_fraction",
    "i.other_mean",
    "i.scale_new_old",
    "i.source",
    ".fu_n",
    ".t_n",
    ".tcbs_n",
    "crop_pattern_ha",
    "qc_fodder_break",
    ".data",
    NULL
  )
)

utils::globalVariables(
  c(
    ".src_rank",
    "{AN_LS}",
    "{AN_LS_OTH}",
    "{AN_OTH}",
    "align",
    "area",
    "area_code",
    "area_code_fao",
    "area_iso3c",
    "area_mha",
    "Area_ha",
    "area_name",
    "Area_Mha",
    "Area_ygpit_ha",
    "AreaCode",
    "Box",
    "Cat_1",
    "Category",
    "cf",
    "check",
    "check_fu",
    "check_t",
    "code",
    "comm_group",
    "cp",
    "country_share",
    "crop_type",
    "default_destiny",
    "deposition",
    "dest_share",
    "dest_share_global",
    "destiny",
    "Destiny",
    "domestic_supply",
    "elem_cat",
    "element",
    "Element",
    "end_year",
    "export",
    "Export",
    "export_share",
    "feed",
    "feed_import_N",
    "fertiliser_N",
    NULL
  )
)

utils::globalVariables(
  c(
    "fixation",
    "food",
    "mean_val",
    "prev_fci",
    "change_pct",
    "finn_index",
    "from_comp",
    "mean_fci",
    "period",
    "period_label",
    "q25",
    "q75",
    "from_polity_code",
    "fu",
    "fu2",
    "group",
    "ha",
    "has_geometry",
    "ha_share",
    "heads",
    "Herb_Woody",
    "herbaceous",
    "human_share",
    "Imp/Exp",
    "impact_u",
    "import",
    "Import",
    "ind_growth",
    "Info_Format",
    "inputs",
    "irrig_cat",
    "Irrig_cat",
    "iso3",
    "iso3c",
    "item",
    "Item",
    "Item_Code",
    "Item_area",
    "item_cbs",
    "item_cbs_code_crop",
    "item_cbs_code_processed",
    "item_cbs_name",
    "item_code",
    "item_code_trade",
    "item_prod",
    "item_trade",
    "item_type",
    "ItemCode",
    "join_end_year",
    "join_start_year",
    "kdollars",
    "kdollars_prod",
    "kgnha_euadb",
    "label",
    "Label",
    "Land_Use",
    "LandUse",
    "live_anim",
    "live_anim_code",
    "livestock_cat",
    "Livestock_cat",
    NULL
  )
)

utils::globalVariables(
  c(
    "Livestock_name",
    "LU",
    "LU_head",
    "loss",
    "LU_total",
    "ma_base",
    "manure",
    "mapping_status",
    "measurement",
    "mg_n",
    "MgN",
    "monogastric",
    "Multi_type",
    "n",
    "N_input_type",
    "N_input_value",
    "n_overlap",
    "name",
    "Name",
    "Name_biomass",
    "Name_Eurostat",
    "national_production_fm",
    "Net_feed_import",
    "No",
    "origin",
    "Origin",
    "other_uses",
    "Palm_kernels",
    "polity_area_code",
    "polity_code",
    "polity_end_year",
    "polity_name",
    "polity_start_year",
    "polity_type",
    "pop",
    "Pop_Mpeop_yg",
    "price",
    "price_export",
    "price_prod",
    "price_scaling",
    "proc_cbs_code",
    "proc_group",
    "ProcessedItem",
    "n_in",
    "n_missing",
    "n_out",
    "processing",
    "prod_cbs_ratio",
    "Prod_Mg",
    "Prod_MgN",
    "Prod_MgN_total",
    "prod_type",
    NULL
  )
)

utils::globalVariables(
  c(
    "Product_fraction",
    "Product_kgDM_kgFM",
    "Product_kgN_kgDM",
    "product_residue",
    "production_n",
    "province_name",
    "Province_name",
    "Region",
    "Required",
    "required",
    "Residue_kgDM_kgFM",
    "Residue_kgN_kgDM",
    "ruminant",
    "SACO_link",
    "scaling",
    "scaling_raw",
    "seg",
    "share",
    "share_processing",
    "Source",
    "source_price_scaling",
    "source_scaling_raw",
    "start_year",
    "Stock_Number",
    "stock_addition",
    "stock_variation",
    "stock_withdrawal",
    "sum_dests",
    "sumprod_cbs_ratio",
    "synthetic",
    "t_cbs",
    "t_ha",
    "t_ha_raw",
    "t2",
    "Timeline_End",
    "Timeline_Freq",
    "Timeline_Start",
    "to_comp",
    "to_polity_code",
    "tonnes",
    "total_export",
    "total_import",
    "Total_N_input",
    "total_prod",
    "total_trade",
    "total_value",
    NULL
  )
)

utils::globalVariables(
  c(
    "Typologie",
    "Typology",
    "Unit",
    "unit",
    "urban",
    "value",
    "Value",
    "value_agriland",
    "value_comb",
    "value_cropland",
    "value_final",
    "value_fm",
    "value_livestockyield",
    "value_new",
    "value_proc",
    "value_proc_raw",
    "value_share",
    "value_st",
    "value_to_process",
    "Value_fraction",
    "woody",
    "woody_prod",
    "woody_share",
    "x",
    "year",
    "Year",
    "yield",
    "yield_c",
    "yield_glo",
    # clean_faostat.R / build_v2.R QC helpers
    ".is_cf",
    ".smoothed",
    ".time",
    ".use_anchor",
    ".val",
    "qc_carry_forward",
    "FAOSTAT_FBS_New",
    "FAOSTAT_FBS_Old",
    "FAOSTAT_prod",
    "FBS_Old_scaled",
    "fao_flag",
    "other_mean",
    "scale_new_old",
    "scale_raw",
    # spatialize.R — data.table i.* and computed cols
    ".cross",
    "i.cropland_ha",
    "i.ir_capacity",
    "i.irrigated_ha",
    "i.luh2_type",
    "i.rf_capacity",
    "irrigated_sum",
    "rainfed_sum",
    "type_pot",
    NULL
  )
)

utils::globalVariables(
  c(
    # spatialize.R — dplyr NSE cols
    "..out_cols",
    ".GRP",
    ".orig_cropland_ha",
    ".orig_irrigated_ha",
    ".orig_rainfed_ha",
    "allocated",
    "allocated_ir",
    "allocated_rf",
    "national_area",
    "cell_area_frac",
    "cell_harv_total",
    "cropland_ha",
    "harvested_ha",
    "p",
    "physical_ha",
    "ratio",
    "frac",
    "harvest_fraction",
    "harvested_area_ha",
    "ir_capacity",
    "ir_over",
    "ir_pot_sum",
    "ir_potential",
    "ir_uniform",
    "irrigated_area_ha",
    "irrigated_ha",
    "lat_i",
    "lon_i",
    "mc_irrigated",
    "mc_rainfed",
    "rainfed_ha",
    "rainfed_target",
    "rf_capacity",
    "rf_over",
    "rf_pot_sum",
    "rf_potential",
    "rf_uniform",
    "total_ir",
    "total_rf",
    "x2562",
    "x2577",
    # livestock emission functions
    "category",
    "climate_zone",
    "cohort",
    "cohort_share",
    "de_percent",
    "diet_quality",
    "ef3",
    "ef_cattle",
    "ef_global",
    "ef_kg_head_yr",
    "ef_other",
    "fraction",
    "manure_ch4_per_head",
    "manure_ef_kgch4",
    "manure_n2o_direct",
    "manure_n2o_indirect",
    "mcf_percent",
    "methane_potential",
    "milk_yield_kg_day",
    "mms_type",
    "n_cohorts",
    "nex_kg_n_head_yr",
    "cat_base",
    NULL
  )
)

utils::globalVariables(
  c(
    "parameter",
    "production_system",
    "region",
    "row_id",
    "row_id_n2o",
    "species",
    "species_base",
    "species_gen",
    "species_group",
    "spatial_proxy",
    "subcategory",
    "volatile_solids",
    "weight",
    "weight_kg",
    "work_hours_day",
    "system_share",
    "routed_system",
    # livestock bridge
    "Item_Code_product",
    "Liv_prod_cat",
    # spatialize internals
    "luh2_type",
    "type_ha",
    "type_irrig_ha",
    # redistribute_feed internals
    "territory",
    "livestock_category",
    "demand_dm_t",
    "demand_id",
    "avail_remaining",
    "avail_id",
    "intake_dm_t",
    NULL
  )
)

utils::globalVariables(
  c(
    # redistribute_feed cap / reroute internals
    "avail_limit",
    "total_intake",
    "excess",
    "reduction",
    "group_dm",
    "total_dm",
    "limit_dm",
    "var_value",
    "total_excess",
    # feed_intake_redistribute.R (Engine 1 demand)
    "method_demand",
    # feed_intake_redistribute.R (Engine 2 mix)
    "region_bouwman",
    "item_bouwman",
    "dm_share",
    "feed_type",
    "graniv_grazers",
    # feed_intake_redistribute.R (Phase 6 reshape to contract)
    "code_share",
    "grazer_feedtype",
    "granivore_feedtype",
    "intake_dry_matter",
    # feed_intake_redistribute.R (local grain)
    "cell_share",
    # feed_intake_redistribute.R (Phase 5b grass border grazing)
    "surplus",
    "received",
    "slon",
    "slat",
    "dlon",
    "dlat",
    "flow",
    # feed_intake_build.R (shared demand/lookup NSE columns)
    "dm_share_scav",
    "fcr",
    # .fix_luh2_crop_collapse NSE columns (merged)
    "cropland_mha",
    "neighbor_mha",
    "next_mha",
    "prev_mha",
    # footprint / production build internals (origin/main)
    ".env",
    # soil-balance coefficient datasets (Module B, Task B1)
    # nitrogen-loss coefficient datasets (Module C, Task C1)
    # soc_models.R (Module B, Task B4) — SOC turnover model NSE columns
    "input_type",
    "h",
    # soc_dynamics.R (Module B, Task B5) — selector output stamp
    # soil_carbon_inputs.R (Module B, Task B2a-2) — gridded soil C input NSE
    "c_mass_mg",
    "crop_area_ha",
    "residue_c_mg",
    "root_c_mg",
    "manure_c_mg",
    "weed_c_mg",
    NULL
  )
)

utils::globalVariables(
  c(
    # .sci_sum_components() pre-masks c_mass_mg by input_type into these four
    # dot-prefixed data.table columns, then sums them per cell.
    ".residue",
    ".root",
    ".weed",
    ".manure",
    # carbon_balance.R (Module B, Task B2a-3) — gridded SOC balance NSE columns
    "c_input_mgc_ha_yr",
    "soc_eq_mgc_ha",
    "stock_mgc_ha",
    "luc_transfer_mgc_ha",
    "mass_moved",
    # lpjml_npp.R (Module B, Task B2c-2) — per-PFT carbon reader NSE
    "npft",
    "name_pft",
    # grass_natural_carbon_inputs.R (Module B, Task B2c-2) — grassland/natural
    # soil carbon input NSE columns
    "stand_frac",
    # n_deposition.R (Module C, Task C2) — gridded HaNi deposition NSE columns
    "deposition_kgn_ha",
    # hyde_population.R (Module C, Task C3) — gridded HYDE population NSE
    # columns
    # n_urban.R (Module C, Task C3) — urban nitrogen driver NSE columns
    # manner_model.R (Module C, Task C4) — MANNER coefficient datasets + NSE
    # calculate_manner_nh3_default() (Module C, Task C4 follow-up) — gross
    # default technique/incorporation-delay blend NSE columns
    # n_balance_losses.R (Module C, Task C5) — NH3, soil N2O, leaching NSE
    # lpjml_wind.R (Module C, Task C6) — gridded windspeed reader NSE
    "windspeed_ms",
    # grafs_plot_df.R (GRAFS plot dataset)
    "province",
    "{RUMIANTSLU}",
    "{RUMIANTSMLU}",
    "{MONOGLU}",
    "{MONOGMLU}",
    # input_output_plots.R (national N input/output plots)
    "Type",
    # typology and intensification/specialization variables
    "Area_ha_crops",
    "Color",
    "MgN_dep",
    "MgN_fix",
    "MgN_syn",
    "Percent_N_input",
    "Total_N_input_all",
    "Typology_base",
    "contribution_mgn",
    "feed_import",
    NULL
  )
)

utils::globalVariables(
  c(
    "imported_mg_n",
    "indicator",
    "is_urban",
    "local_mg_n",
    "pattern_fill",
    "pattern_type",
    "population",
    "xend",
    "y",
    "yend",
    # validate_national_trade.R and plot_national_trade_validation
    "value_n",
    "net_prov",
    "net_fao",
    "dm_coef",
    "n_coef",
    # decomposition_analysis.R
    "herd_lu",
    "loss_frac",
    "cumulative_mgn",
    "output_mg",
    "compartment",
    "mechanism",
    "factor_label",
    "component_type",
    "additive",
    "t0",
    "excr_n",
    "prev_sign",
    "destiny_grp",
    "self_sufficiency",
    "recycling_ratio",
    "dimension",
    "period_years",
    "contribution_per_yr_mgn",
    "rolling_mgn",
    "net_mgn",
    NULL
  )
)

utils::globalVariables(
  c(
    # input_output_plots.R (per-ha normalization + accumulation term)
    # typology files (land-use panel, decomposition, kgN/ha, self-sufficiency)
    "arable_ha",
    "permanent_ha",
    "kind",
    # build_production.R / fao_arable_fallow extension (perennial back-cast
    # and arable/permanent reconciliation) -- pre-existing on main
    "cap",
    "fao_crop1961",
    "fao_permfrac1961",
    "item_name",
    "luh2_crop1961",
    "luh2_cropland",
    "luh2_permfrac",
    "luh2_permfrac1961",
    "perennial",
    "permfrac",
    # n_prov_destiny.R / n_soil_inputs_nue.R (alice data-layer NSE columns)
    "N_excr_MgN",
    # soil_carbon_inputs.R (.sci_sum_components — data.table NSE temp cols)
    # typologies_sensitivity.R (.compute_agreement threshold sensitivity)
    "Typology_base_base",
    "Typology_base_new",
    "agreement_pct",
    # typologies_spain_plot.R (create_typo_ts_plot legend layout)
    "sq_xmin",
    "sq_xmax",
    "sq_ymin",
    "sq_ymax",
    "label_x",
    "label_y",
    NULL
  )
)

utils::globalVariables(
  c(
    # polycell_support.R. The producer itself is written entirely in `.data$`
    # form, so it needs no declarations; these two are the polycell keys the
    # compartment helpers in spatialize_compartments.R already name, and they
    # were absent, so any bare-symbol use of them fails `R CMD check`.
    # sjos_n coefficient datasets (Module 0, Task 0.4)
    # n_surplus.R (SJOS-N Module 2, Task 2.1) — surplus decomposition NSE
    # n_boundary_exceedance.R (SJOS-N Module 2, Task 2.2) — boundary exceedance
    # decomposition NSE columns
    # n_pathway_boundary.R (SJOS-N Module 2, Task 2.3) — pathway-mode
    # per-medium boundary exceedance NSE columns
    # food_supply.R (SJOS-N Module 3, Task 3.1) — per-capita food supply NSE
    "protein_g_cap_day",
    # nourishment.R (SJOS-N Module 3, Task 3.3) — normalization NSE columns
    # food_gini.R (SJOS-N Module 3, Task 3.4) — between-country Gini + USSR
    # disaggregation NSE columns
    # n_boundary_percapita.R (SJOS-N Module 3, Task 3.5) — per-capita boundary
    # axis NSE columns
    # sjos_n_class.R (SJOS-N Module 4, Task 4.1) — 2-way SJOS classification NSE
    "sjos_class",
    # n_exceedance_extension.R (SJOS-N Module 4, Task 4.2) — footprint extension
    # category provenance stamp
    # iso3_code — used by table_mappings.R, eu_aggregate.R,
    # population_reach.R, polity_folds.R and polities.R
    # polity_folds.R (#419) — reporting-area fold diagnostic
    "rows",
    # build_production.R — dissolved-federation LUH2 land bridge (whep#408)
    "n_successors",
    # spatialize_compartments.R (#582) - .spatialize_to_bucket() data.table NSE
    # columns: the carried raw reporting code and the bucket joined onto it
    "grid_area_code",
    "polity_bucket",
    "i.polity_area_code",
    # build_production.R (#633) — LUH2 land bucket-label derivation NSE columns
    "bucket_area",
    "member_code",
    # build_cbs.R (#580) — .cbs_area_labels() data.table NSE column
    "label_source_rank",
    # water_balance.R, feed_lpjml.R, feed_intake_redistribute.R,
    # run_spatialize.R — the cell-polity crosswalk's land-area share. Six
    # unqualified uses survive the polycell migration and are deliberate: the
    # water balance is owned elsewhere, the feed path is frozen, and
    # `.read_fraction_country_grid()` reads the deployed crosswalk on purpose.
    "polity_frac",
    # historical_land_areas.R (#761) — data.table NSE columns for the pre-1962
    # land series measured inside each year's own polity polygon. `cell` and
    # `ID` left with the raster cover whep#800 replaced by the polycell, which
    # brings `polity_area_ha` in their place.
    "polity_area_ha",
    "land_now",
    "land_next",
    "land_mha",
    "log_ratio",
    # polities.R (#763) — .mark_backcast_anchor_status() data.table NSE
    # columns: the row's OWN year, joined back onto the anchored resolution
    "data_year",
    "i.data_year",
    # protein_requirement.R — TRS 935 age/sex requirement classes and the
    # population-by-age input they are weighted by
    # intake_dispersion.R — FAOSTAT food-security columns and the CV carry-back
    "first_year",
    # wpp_population.R — UN WPP 2024 column names and the pivoted sexes
    # arable_permanent_land.R (#423) — .luh2_national_states() aggregates the
    # LUH2 national areas for an arbitrary state set; luh2_ha is the column it
    # creates inside the data.table `.()` expression
    # build_production.R (#548) — .zero_proxy_land_areas() NSE columns for the
    # zero-land bucket of the back-cast warning
    "zero_proxy",
    "all_zero",
    # n_prov_destiny.R (#449) — .spain_processing_coefs() reads
    # get_processing_coefs() instead of the frozen pin, so it selects on the
    # builder's conversion-factor column rather than the pin's `cf`
    "final_conversion_factor",
    # parquet_integrity.R (#531) — Parquet footer column-chunk metadata and
    # the derived byte range the layout check walks
    "row_group",
    "column",
    "data_page_offset",
    "dictionary_page_offset",
    "total_compressed_size",
    "chunk_start",
    "chunk_end",
    "issue",
    "detail",
    # build_production.R (#650) — .same_source_collisions() NSE columns for the
    # same-source duplicate report of .dedup_production()
    "dropped",
    # row_evidence.R (#372) — columns of the row-evidence format the
    # producer orders by and the conflict report groups on
    "row_key",
    "source_id",
    "field",
    # polity_folds.R / build_cbs.R (#884) — area-vintage columns of the
    # reporting-window check that keeps a wrong-vintage area code from
    # becoming a duplicated territory
    "map_year_start",
    "map_year_end",
    "window_start",
    "window_end",
    # arable_permanent_land.R (#937, #938) — the recorded netting amount and
    # the two selected-method columns of the fallow-inclusive extension, plus
    # the FAOSTAT observation-status flag that decides which item 6633 rows
    # are an official measurement rather than FAO's own gap-filling
    "temp_grassland_netted_ha",
    "flag",
    # polities.R (#1000) — the containment edge the label resolver reads
    # admin_stats_nass.R (#1000) — USDA NASS bulk-dump column names and reader intermediates
    "AGG_LEVEL_DESC",
    "national_value",
    "state_sum",
    NULL
  )
)

utils::globalVariables(
  c(
    # admin_stats_eurostat.R (#1000) — Eurostat SDMX-CSV columns and reader intermediates
    "quantity",
    # spatialize_levels.R (#1000) — level-aware country grid and allocation layer
    "cell_land_ha",
    "container_code",
    "container_land_ha",
    "end_year_edge",
    "land_area_ha",
    "level",
    "level_polity_code",
    "share_span",
    "start_year_edge",
    # admin_shares_seam.R (#1000) — seam back-cast, unit extents and zero-case counters
    ".cell_value",
    ".t0",
    ".t0_clamped",
    ".t0_new",
    ".term",
    ".unit_ha",
    "diagnostic",
    "extent_ha",
    "indicator_used",
    "treatment",
    "treatment_year",
    # admin_shares_resolve.R (#1000) — source-precedence resolver
    "forced_source",
    "forced_source_all",
    "grain",
    "grain_rank",
    "n_grains",
    "n_tiers",
    "override_id",
    "override_id_all",
    "resolution_rule",
    "run_length",
    "seam_kind",
    "seam_year",
    "tied_top",
    "tier",
    NULL
  )
)

utils::globalVariables(
  c(
    # admin_shares_gate.R (#1000) — three-tier seam gate on a back-cast
    # share table (identity at the anchor, seam log-ratio vs. the
    # observed distribution, cell-level smoke test)
    "beyond_quantile",
    "flag_rate",
    "flag_rate_next",
    "flag_rate_prev",
    "flag_rate_seam",
    "frac_beyond",
    "gate_status",
    "n_beyond",
    "n_flag",
    "n_gated",
    "n_reference",
    "n_regime_mismatch",
    "n_series",
    "neighbour_rate",
    "prev_treatment",
    "q_reference",
    "reported_value",
    "role",
    "seam_start_year",
    "threshold",
    "value_total",
    "y1",
    "y2",
    # glw_density.R (#1000) — GLW3 gridded livestock reader and its
    # species-group crosswalk
    "glw_code",
    "glw_species",
    # spatialize_levels.R (#1000, T13) — two-level crop allocation: unit
    # targets, the residual pseudo-unit, coverage, breach and straddle tables
    "admin_sum",
    "allocated_ha",
    "basis",
    "difference_frac",
    "difference_ha",
    "discrepancy_frac",
    "discrepancy_ha",
    "irrigated_target_ha",
    "irrigation_clipped_ha",
    "method_crop_alloc",
    "n_areas_here",
    "n_cells",
    "n_units_here",
    "national_total_ha",
    "share_reported",
    "target_ha",
    # spatialize.R (#1000, T13) — the unit multicropping ceiling inside the
    # engine; `i.` names are data.table join-side columns
    "i.unit_mc_ir",
    "i.unit_mc_rf",
    "ir_share",
    "rf_share",
    "unit_ir",
    "unit_ir_land",
    "unit_mc_ir",
    "unit_mc_rf",
    "unit_rf",
    "unit_rf_land",
    NULL
  )
)

utils::globalVariables(
  c(
    # admin_shares_gate.R (#1000, T29b) — the tier-B hold-out leg
    "anchor_year",
    "n_units_gated",
    "share_backcast",
    "share_observed",
    # admin_reconcile.R (#1000, T14) — reconciliation diagnostics; the
    # columns it shares with spatialize_levels.R are declared above
    "beyond_tolerance",
    "coverage_complete",
    "first_observed",
    "interior",
    "last_observed",
    "longest_interior_run",
    "n_indicators",
    "n_years_observed",
    "observed",
    "run_end",
    "run_start",
    # admin_shares_gate.R (#1000) — the three symbols the file's own header block
    # lists and that were never appended here. `offset` is created by a
    # `mutate()` and read on the next line of the same call
    # (`.sg_cell_pair_plan`, `.sg_regime_mismatch`); `pass` likewise in
    # `.sg_judged_series`. R CMD check reports both as "no visible binding".
    "pass",
    # livestock_climate.R (#1016) -- CRU annual reduction and the held
    # climatology that stands in for the years before the record starts
    "mean_annual_temp_c",
    "method_climate_zone",
    # gridded_livestock_emissions.R (#1016) -- per-cell IPCC emissions, the
    # kilogram-to-kilotonne bridge, and the diet ladder that resolves
    # diet_quality per row instead of defaulting it
    "enteric_ch4_kt",
    "manure_ch4_kt",
    "manure_n2o_kt",
    "enteric_ch4_kt_grid",
    "enteric_ch4_kt_nat",
    "manure_ch4_kt_grid",
    "manure_ch4_kt_nat",
    "manure_n2o_kt_grid",
    "manure_n2o_kt_nat",
    "divergence_enteric_ch4",
    "divergence_manure_ch4",
    "divergence_manure_n2o",
    # livestock_manure.R (#1010, #1016) -- the declared assumptions a species
    # outside the IPCC coefficient tables takes, and the base-category leg that
    # makes swine and poultry reach their own nitrogen retention
    "husbandry_like",
    # build_cbs.R (#953) — the source bucket the FAOSTAT observation-status
    # flag is folded on, so the restored `fao_flag` follows the source the
    # value was selected from, plus the joined-in flag column
    "source_group",
    "i.fao_flag",
    # read_raw_inputs.R / build_production.R (#1044) — carrying the FAOSTAT
    # observation-status flag from the production pin to the CBS. The two
    # per-unit flags the yield dcast pivots ("Area harvested" and "Production"
    # are flagged separately), their update-join counterparts, the grouped
    # fold's own columns, and the character unit the parked lookup joins on
    "flag_fu",
    "flag_t",
    "i.flag_fu",
    "i.flag_t",
    "i.fao_flag_folded",
    # build_cbs.R (#1024) — the per-key count of distinct units, used by
    # `.abort_if_units_mixed()` to reject a sum that would add two
    # denominations into one `value`
    # build_cbs.R (#1065) — the reconstructed `production + import - export`
    # domestic supply of a pre-1962 row, reported when it comes out negative
    "computed_supply",
    # build_cbs.R (#1085) — the historical-trade scale screen: the per-item
    # world bound it joins on and the running world sum it is built from
    "world_max",
    "i.world_max",
    # polity_lineage.R (#1004) — the national-side lineage walk. The per-pair
    # key and frontier columns, the candidate/support match columns, and the
    # published lineage columns
    "pair_id",
    "live_code",
    NULL
  )
)

utils::globalVariables(
  c(
    # soil_carbon_inputs.R (#1006) — the nitrogen that travels with each
    # carbon component so an input C:N can be formed, and the data.table
    # masks `.sci_sum_components()` builds to total ONLY the components whose
    # nitrogen is known together with the carbon that matched them
    "n_mass_mg",
    ".n_known",
    ".c_with_n",
    "input_n_mg",
    "input_c_with_n_mg",
    # livestock_coefs.R / livestock_manure.R (#1022) — the as-published MCF
    # table the `mcf_source` option can read instead of `climate_mcf`, and
    # the IPCC-edition column that selects one of its two transcriptions
    "edition",
    # polity_lineage.R (issue 1004) -- the succession edge list the polity
    # lineage walk consumes, and the year-aware polity column it reads each
    # row anchor from
    "predecessor",
    "reporting_polity_code",
    # build_cbs.R (issue 980) -- flags a destiny share above one that comes
    # from the `.cbs_pp_items()` construction rather than from a reported
    # value, so the overflow report can separate the two
    # build_cbs.R (issue 1117) -- the reporter-level bound the historical
    # trade scale screen reports against, and its join-side alias
    "reporter_max",
    "i.reporter_max",
    # arable_permanent_land.R (issue 1034) -- the one folded spelling of the
    # FAOSTAT RL unit label that both the land filter and its
    # check_labels_supplied() guard read
    "unit_key",
    # residue_destiny.R (issue 1175) -- the per-row flag that separates a
    # recovery rate the table gives as zero from a zero standing in for a
    # lookup that found nothing
    # spam_yields.R (issue #1233) -- the data.table `:=` targets when
    # pivoting a SPAM member's wide crop columns to long (spam_crop) and
    # stamping the technology it was read for
    "spam_crop",
    "technology",
    # n_prov_destiny.R (issue 1014) -- processing volume above domestic
    # production that the share cap leaves out, and the years it spans
    "excess_fm",
    # lpjml_landuse_floor.R (issue 985) -- the per-cell land-use total, the
    # float32-resolution keep flag and the surviving total it renormalises to
    "cell_total_",
    "keep_",
    "kept_total_",
    # grafs_plot_df.R -- .create_crop_type_n_df()'s primary-crop/byproduct
    # split and its residue aggregate, and .create_wastewater_surplus_df()'s
    # returned-to-source share
    "is_primary_crop",
    "is_byproduct",
    "residue_mgn",
    # arable_permanent_land.R (#937) -- which source supplied the temporary
    # grassland netted out of each country-year's arable target
    "temp_grassland_source",
    # gridded_livestock_emissions.R (issue 1126) -- the national species mix
    # that splits an aggregate spatializer group into its IPCC species
    "species_share",
    "heads_item",
    # livestock_cohorts.R (issue 1194) -- per-row provenance of the production
    # system split: reported by the commodity, assumed default, or supplied
    "method_system_share",
    # livestock_manure.R (issue 1137) -- the Bo an MCF row is published with
    # and the per-stream split of the Tier 2 Bo x MCF product it feeds
    "paired_bo_m3_kg_vs",
    "paired_bo",
    "published_pair",
    "unpaired_mcf",
    "paired_bo_mcf",
    # commodity_balance_sheet.R (issue 1237) -- the live animal a dairy /
    # layer cull is folded onto, and the cull method column
    "meat_code",
    # R/bilateral_trade.R (whep#1031): the CBS margin unit each trade matrix
    # is seeded and labelled in, and the anchoring flag it is labelled by
    "margin_unit",
    # silk_mass_basis.R (issue 1251) -- per area-year terms of the silk chain
    "processed",
    "raw_use",
    "raw_prod",
    "has_raw_use",
    "has_processed",
    # redistribute_feed.R / feed_intake_redistribute.R (issue 1218) -- feed
    # eligibility: the barred-category key partitioning availability, the
    # leftover a barred category may not eat, and the granivore flag
    "barred_leftover",
    "granivore",
    # production.R + residue_dry_matter.R (issue 1215) -- each crop's residue
    # dry-matter content, and the fresh vs dry residue feed summed per polity
    "residue_kgdm_kgfm",
    # hist_trade_scale.R (whep#1085) -- per-row evidence of the "correct"
    # historical trade screen
    "flagged",
    "mirror",
    "neighbour",
    "hist_trade_class",
    "near_year",
    "near",
    "i.near",
    "i.own",
    "i.total",
    NULL
  )
)

utils::globalVariables(
  c(
    # polity_lineage.R (issue 1298) -- the successor edges the sibling rule
    # reads to refuse a co-successor, and the aggregate edges the walk follows
    "successor",
    # n_prov_destiny.R (whep#932) -- per-tissue wood residue nitrogen
    "wood_tissue_kgN_kgDM",
    # crop_soil_n2o_extension.R (whep#1034) -- residue N source stamp
    "method_residue_n",
    # tobacco_leaf_use.R (whep#1390) -- product production netted off leaf use
    # gridded_livestock_emissions.R (whep#1126) -- nearest climate cell
    "d_lat",
    "d_lon",
    "distance_km",
    "gap_lat",
    "gap_lon",
    # silk_mass_basis.R (whep#1281) -- FAO's own residual of a cocoon row,
    # which confirms a duplicated use
    "residual",
    # silk_mass_basis.R (whep#1456) -- which cocoon use the residual cancels
    "equal",
    "minus_processed",
    "minus_other",
    # R/build_production.R, flax fibre basis (whep#1351)
    "ElementCode",
    "fibre_t",
    "fibre_ratio",
    # soil_carbon_inputs.R (issue 1233) -- the residue and root nitrogen the
    # rainfed/irrigated split re-forms each part's input C:N from
    ".residue_n",
    ".root_n",
    "residue_n_mg",
    "root_n_mg",
    # moisture_regime.R -- the irrigated-years window mean of a separate
    # irrigation record and its stamp field
    "irrigated_year",
    "n_irrigated",
    ".irrig_years",
    # livestock_enteric.R (whep#601) -- the 2019 Tier 1 enteric factor lookup
    ".ef_regional",
    ".ef_split",
    ".ef_flat",
    "productivity",
    # livestock_manure.R (whep#1365) -- per-MMS indirect manure N2O fractions
    "animal_category",
    "frac_gas_ms",
    "frac_leach_ms",
    "loss_category",
    "row_id_indirect",
    # livestock_cohorts.R (whep#1127) -- dairy-cattle herd routed to its cows
    # livestock_manure.R (whep#1524) -- grazing N2O reported apart
    "pasture",
    # fbs_vintage_rebase.R (whep#1495) -- FBS 2551 trade on the old level
    "cut_export",
    "cut_import",
    "i.rebase_old_new",
    "i.value",
    "net_cut",
    "ok",
    "r_export",
    "r_import",
    "rebase_old_new",
    # fbs_vintage_rebase.R (whep#1550) -- rebase destinies beyond food
    "in_food",
    "in_feed",
    "room_food",
    "room_feed",
    "cut_feed",
    "cut_food",
    "r_feed",
    # livestock_manure.R (whep#601) -- the 2019 Tier 1 N excretion table
    # grafs_plot_df.R: resolved source-geography joins and support coverage.
    "grafs_geography_key",
    "support_n",
    "target_n",
    "booked_n",
    "total_share",
    # polity_source_targets.R -- source-specific territorial interval join.
    "source_area_code",
    # cbs_source_accounts.R, conservation.R (whep#412) -- source accounts
    "source_rank",
    # R/cbs_trade_provenance.R: per-key distinct source count (whep#1647)
    ".source_bit",
    ".source_mask",
    # R/carbon_balance.R: vectorised SOC climate modifiers, data.table joins,
    # and integer-keyed carbon march
    "group_share",
    "group_area_ha",
    "i.climate_modifier",
    "lost_ha",
    "all_ha",
    ".m_bit",
    ".cover_key",
    ".irrigated",
    "i.clay_pct",
    ".grp",
    "nc_val",
    "i.natural_cover",
    ".crop_profile",
    "cc_val",
    "i.cropland_cover",
    "irrigated_frac",
    ".irrigated_frac",
    "i..irrigated_frac",
    "months_from_peak",
    ".min_yr",
    "i.cell_id",
    "cell_id",
    "climate_modifier",
    "lu_id",
    "has_prev",
    "input_cn",
    "i.input_cn",
    "net_rate",
    "v",
    "g",
    # R/carbon_inputs.R, R/soil_carbon_inputs.R, R/regime_residue.R:
    # data.table NSE symbols for fast class collapse, stamps, and gridding
    "yield_t_ha",
    ".EACHI",
    ".cn_v",
    ".cn_keep",
    ".tonnes",
    ".ha",
    ".m_idx",
    ".bit",
    "cropland_area_ha",
    "cropland_weight",
    "area_weight",
    "irrigated_share",
    NULL
  )
)

utils::globalVariables(
  c(
    # R/build_livestock_nutrient_flows.R, R/manure_allocation.R,
    # R/manure_transport.R, R/soil_carbon_manure_cells.R, R/excretion.R,
    # R/redistribute_feed.R -- data.table NSE columns for livestock manure
    # placement, polity_room spillover, excretion, and feed redistribution.
    ".part_n",
    ".pc",
    ".pg",
    "add1_c",
    "add1_n",
    "add1_vs",
    "applied_c",
    "applied_n",
    "applied_vs",
    "cap_n",
    "cell_total",
    "crop_room_n",
    "crop_wt",
    "flow_n",
    "grass_cap_n",
    "i.placed_crop",
    "i.placed_grass",
    "i.sent_n",
    "i.tr_n",
    "ov_c",
    "ov_n",
    "ov_vs",
    "pol_c",
    "pol_n",
    "pol_t",
    "pol_vs",
    "rem_room",
    "residual_n",
    "room_n",
    "sent_n",
    "surplus_n",
    "tot_room",
    "tot_wt",
    "tr_n",
    "type_n",
    "wt_sh",
    ".n_in",
    ".vs_dm",
    "c_per_n",
    "flow_c",
    "flow_vs",
    "flow0",
    "nbr_room",
    "sink_demand",
    "surplus_c",
    "surplus_vs",
    "vs_per_n",
    ".rf_grp",
    ".rf_id",
    ".rf_in",
    ".rf_is_cap",
    ".rf_pos",
    ".rf_prev",
    ".rf_v",
    # R/read_raw_inputs.R, R/cbs_sources.R, R/cbs_source_accounts.R,
    # R/cbs_balance.R, R/cbs_qc.R -- single-pass GForce flag/unit/sum helpers.
    ".f_lo",
    ".f_hi",
    ".v_ok",
    ".val_num",
    ".ratio",
    ".u_lo",
    ".u_hi",
    NULL
  )
)

utils::globalVariables(
  c(
    # cbs_history.R / gapfilling.R — historical CBS extension & vectorized
    # proxy growth filling
    "observed_source",
    "i.observed_source",
    # redistribute_feed.R (#1705) — integer-encoded join keys and compact
    # allocation columns
    ".rf_ar",
    ".rf_ag",
    ".rf_gid",
    ".rf_sh",
    ".rf_mode",
    # build_production.R — single-pass GForce flag/ratio/stock-share columns
    ".bp_fid",
    ".bp_flo",
    ".bp_fhi",
    ".bp_sum_t",
    ".bp_tcbs1",
    ".bp_sv",
    ".bp_n",
    "i..bp_sv",
    "i..bp_n",
    "i.item_cbs_code",
    "i.group",
    "i.prod_cbs_count",
    "i.sumprod_cbs_ratio",
    "fao_flag_folded",
    # cbs_inputs.R / residue_base.R — GForce crop-residue aggregation columns
    ".residue_row",
    ".rc_rec",
    ".rc_feed",
    ".rb_prod",
    ".rb_area",
    # feed_intake_redistribute.R — GForce demand/share/intake aggregation
    ".fi_mid",
    ".fi_md",
    ".fi_x",
    ".fi_tot",
    ".fi_n",
    # input_files.R, Typologies_Josette.R, grafs_plot_df.R, glw_density.R,
    # supply_use.R, admin_shares_gate.R, cbs_source_accounts.R, conservation.R,
    # soc_models.R, redistribute_feed.R — NSE column names colliding with
    # graphics/stats/utils symbols (flagged by R CMD check under
    # R_DEFAULT_PACKAGES=NULL)
    "alias",
    "box",
    "data",
    "density",
    "offset",
    "var",
    # historical_land_areas.R — capped cell-share weights for overlapping
    # historical umbrellas
    "sum_p",
    "max_p",
    "cap_ha",
    "cap_eff",
    "denom",
    "terrestrial_ha",
    # feed_intake_grass_shortage.R — data.table NSE columns for cellular grass
    # shortage pooling and per-polity diagnostics (whep#1864)
    ".gs_bey",
    ".gs_bord",
    ".gs_border",
    ".gs_cat_sh",
    ".gs_cat_un",
    ".gs_ceil",
    ".gs_cell",
    ".gs_dem",
    ".gs_don",
    ".gs_fill",
    ".gs_fill_r",
    ".gs_gdem",
    ".gs_ginc",
    ".gs_inc",
    ".gs_meth",
    ".gs_pol_sp",
    ".gs_pol_un",
    ".gs_pre",
    ".gs_room",
    ".gs_spare",
    ".gs_take",
    ".gs_unmet",
    ".gs_used",
    ".gs_within",
    "grass_beyond_estimate_dm_t",
    "grass_border_dm_t",
    "grass_cell_dm_t",
    "grass_dropped_dm_t",
    "grass_polity_room_dm_t",
    # cbs_stock_diagnostics.R — data.table NSE columns for zero-stock CBS
    # counterfactual shifts and interannual volatility diagnostics (whep#1093)
    "item_group",
    "domestic_supply_zero_stock",
    ".cbs_group_in",
    ".cbs_item_in",
    ".sv_eff",
    ".abs_shift",
    ".rel_shift",
    ".gt_20pct",
    # spatialize_expansion.R (whep#1001) -- data.table NSE columns for opt-in
    # capacity-overflow cell expansion and expansion diagnostics
    ".spe_cid",
    "i..spe_cid",
    ".spe_tot_exp",
    "overflow_none_rf_ha",
    "overflow_none_ir_ha",
    "overflow_none_ha",
    "overflow_expanded_rf_ha",
    "overflow_expanded_ir_ha",
    "overflow_expanded_ha",
    "area_recovered_rf_ha",
    "area_recovered_ir_ha",
    "area_recovered_ha",
    "in_force",
    # bilateral_trade.R (whep#1031) -- physical unit of the observed bilateral
    # seed rows supplying partner structure before balancing
    "seed_unit",
    # nh3_wind_wiring.R (whep#1078). Data.table NSE column for monthly
    # windspeed aggregation
    ".nh3w_val",
    # spatialize.R, spatialize_compartments.R, hwsd_soil.R, run_spatialize.R
    # -- data.table GForce NSE temporary columns for parity-preserving hot paths
    ".tp",
    "i.type_ha",
    "i.type_irrig_ha",
    ".rf_land",
    ".ir_land",
    ".alloc_tot",
    ".cft_gid",
    ".cft_code",
    ".cft_bit",
    ".g_non_na",
    ".mid",
    ".hwsd_num",
    ".hwsd_den",
    ".na_s",
    ".na_v",
    # key_lattice.R, row_evidence.R, footprint_paths.R, footprint_grazing.R —
    # data.table NSE columns for vectorized key-lattice, conflict, product-
    # stage, and grazing-allocation hot paths
    ".kl_in_w",
    "n_keys",
    ".re_v",
    ".re_s",
    "product_share",
    "product_total",
    "product_value",
    ".gz_pos",
    ".gz_alloc",
    "land_animal",
    "output_share",
    NULL
  )
)
