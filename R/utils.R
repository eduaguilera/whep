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
    "prev_stock",
    "stepped",
    "old_area",
    "k_prev",
    "input_prev",
    "is_shrink",
    "is_grow",
    "shrink_area",
    "shrink_carbon",
    "gained",
    "pool_area",
    "pool_carbon",
    "dens",
    "cum_prev",
    "active_grow",
    "drawn_area",
    "drawn_c",
    "new_stock",
    "mineralization",
    "luc",
    # conservation.R (footprint + supply-use invariants)
    "origin_area",
    "origin_item",
    "direct",
    "embodied",
    "discrepancy",
    "rel_discrepancy",
    "status",
    "abs_diff",
    "rel_diff",
    "balanced",
    # footprint_balance.R (land-balance method + comparison)
    "from_code",
    "to_code",
    "value_a",
    "value_b",
    # footprint_grazing.R (forward feed-allocation)
    "land_animal",
    "intake",
    "intake_share",
    "output_share",
    # footprint_uncertainty.R (Monte Carlo + sensitivity)
    ".draw",
    # build_production.R historical-anchor + prod-side lookups (merged from main)
    ".historical_anchor",
    ".observed_source",
    ".observed_value",
    ".preserve_historical_tonnes",
    ".source_rank",
    "item_cbs_code_from_prod",
    "item_cbs_code_lookup_prod",
    "item_cbs_from_prod",
    "item_cbs_lookup",
    "item_cbs_lookup_prod",
    "item_prod_lookup",
    "item_prod_lookup_prod",
    "live_anim_code_lookup",
    "live_anim_code_lookup_prod",
    "live_anim_lookup",
    "live_anim_lookup_prod",
    "source_any",
    "source_prod",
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
    "product_dm_kgfm",
    "residue_dm_kgfm",
    "residue_kg_product_fm_kg",
    "product_dm_t",
    "yield_dm_t_ha",
    "ipcc_crop",
    "crop_group",
    "slope_ag",
    "intercept_ag_dm_t_ha",
    "residue_ipcc_t_ha",
    "residue_ipcc_t",
    "residue_ipcc_adj_t",
    "residue_ratio_t",
    "residue_ratio_adj_t",
    "residue_ratio_factor",
    "irr_residue_sensitivity",
    "water_regime",
    "region_hanpp",
    "modern_share",
    "hi_gap_factor",
    "hi_correction_factor",
    "residue_dm_t",
    "method_residue",
    NULL
  )
)

utils::globalVariables(
  c(
    "root_dm_t",
    "root_shoot_ratio",
    "bg_biomass_dm_kg_ha",
    "rs_default",
    "bg_ref_dm_t_ha",
    "n_input_kg_ha",
    "n_rs_idx",
    "n_rs_factor_raw",
    "n_rs_factor",
    "rs_n_sensitivity",
    "rs_ratio_factor",
    "rs_base",
    "rs_effective",
    "aerial_dm_t",
    "root_rs_t",
    "bg_ref_used",
    "root_ref_t",
    "crop_npp_dm_t",
    "weed_ag_dm_t",
    "weed_bg_dm_t",
    "weed_npp_dm_t",
    "weed_ag_n_t",
    "weed_bg_n_t",
    "weed_npp_n_t",
    "weed_ag_c_t",
    "weed_bg_c_t",
    "weed_npp_c_t",
    "product_n_t",
    "residue_n_t",
    "root_n_t",
    "crop_npp_n_t",
    "product_c_t",
    "residue_c_t",
    "root_c_t",
    "crop_npp_c_t",
    "residue_soil_dm_t",
    "product_n_kgdm",
    "residue_n_kgdm",
    "root_n_kgdm",
    "product_c_kgdm",
    "residue_c_kgdm",
    "root_c_kgdm",
    "rhizodeposit_n_kgn_krootn",
    "lon",
    "lat",
    "weed_scaling",
    # bnf.R (biological nitrogen fixation)
    "n_synth_kg_ha",
    "n_org_kg_ha",
    "pet_mm",
    "som_pct",
    "soil_ph",
    "clay_pct",
    "precip_mm",
    "irrig_mm",
    "name_bnf",
    "ndfa",
    "n_harvest_index",
    "below_ground_n_ratio",
    "nonsymbiotic_base_kg_ha",
    "leguminous_share",
    "f_nitrogen_symbiotic",
    "f_temperature_symbiotic",
    "f_water_symbiotic",
    "f_env_symbiotic",
    "ndfa_adj",
    "crop_bnf_t",
    "crop_bnf_anglade_t",
    "land_use",
    "legumes_seeded",
    "seeded_cover_crop_share",
    "legumes_spontaneous",
    "f_env_weed",
    "weed_ndfa",
    "weed_leg_share",
    "weed_bnf_t",
    "f_nitrogen_nonsymbiotic",
    "f_temperature_nonsymbiotic",
    "f_water_nonsymbiotic",
    "f_som_nonsymbiotic",
    "f_ph_nonsymbiotic",
    "f_clay_nonsymbiotic",
    "f_env_nonsymbiotic",
    "nonsymbiotic_bnf_t",
    "bnf_t",
    "climate_type",
    "legume_category",
    "total_crop_bnf_t",
    "total_weed_bnf_t",
    "total_nonsymbiotic_bnf_t",
    "total_bnf_t",
    ".bnf_row",
    NULL
  )
)

utils::globalVariables(
  c(
    # residue_destiny.R
    "region_krausmann",
    "region_un_sub",
    "cat_krausmann",
    "Cat_Krausmann",
    "recovery_rates",
    "feed_use_fraction",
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
    "layer",
    "time_index",
    # water_balance.R (gridded soil water balance + SOC climate drivers)
    "transp",
    "evap",
    "interc",
    "prec",
    "irrig",
    "aet_blue_mm",
    "aet_green_mm",
    "prec_mm",
    "blue_consump_mm",
    "green_consump_mm",
    "cft_nir_mm",
    "drainage_mm",
    "runoff_mm",
    "soil_water_change_mm",
    "depth_mm",
    "storage_jan_mm",
    "storage_dec_mm",
    "consump_blue_mm",
    "consump_green_mm",
    ".bg_method",
    "method_water",
    "swc_topsoil",
    "water_minus_pet_mm",
    "pet_mm_day",
    "water_balance_mm",
    "theta",
    "t_field",
    "t_wilt",
    "porosity",
    "method_water_input",
    "grass_npp_gc_m2",
    "cell_area_ha",
    "grass_avail_dm_t_ha",
    "grass_avail_dm_t",
    "total",
    "grass_npp",
    "leftover",
    "terr_deficit",
    "maintenance_dm_t",
    ".I",
    ".N",
    ".SD",
    "..cols",
    "..dup_cols",
    "..keep",
    ".cross_key",
    "..grp_cols",
    # data.table update-join (dt[lookup, col := i.col, on = ...]) symbols
    "i..has_np",
    "i.dest_share_global",
    "i.area",
    "i.domestic_supply",
    "i.harvest_fraction",
    "i.other_mean",
    "i.product_area_name",
    "i.scale_new_old",
    "i.source",
    ".has_np",
    ".fu_n",
    ".fu_ok",
    ".run_id",
    ".t_n",
    ".t_ok",
    ".tcbs_n",
    ".tcbs_ok",
    "crop_pattern_ha",
    "qc_fodder_break",
    "qc_spike",
    ".comb_g",
    ".comb_g_tmp",
    ".data",
    ".g_end",
    ".g_lead_tmp",
    ".grp_n",
    ".grp_pos",
    ".is_miss_tmp",
    ".lambda",
    NULL
  )
)

utils::globalVariables(
  c(
    ".all_na",
    ".na",
    ".n_rates",
    ".pred_end",
    ".prod_inner",
    ".prod_total",
    ".rlen",
    ".smooth_var",
    ".n",
    ".src_rank",
    ".t_aft",
    ".t_bef",
    ".v0",
    ".v1",
    ".v_aft",
    ".v_bef",
    ".v_end",
    ".v_start",
    "{AN_LS}",
    "{AN_LS_OTH}",
    "{AN_OTH}",
    "align",
    "all_present",
    "Animal_class",
    "area",
    "area_code",
    "area_share",
    "area_code_fao",
    "area_code_p",
    "area_code_partner",
    "area_iso3c",
    "area_mha",
    "Area_ha",
    "Area_ha_cropland",
    "area_name",
    "Area_Mha",
    "Area_ygpit_ha",
    "AreaCode",
    "arrowColor",
    "backfill_years",
    "forwardfill_years",
    "balanced_export",
    "balanced_import",
    "balance",
    "bilateral_trade",
    "Biomass_match",
    "BNF",
    "Box",
    "Box_semi_natural_agroecosystems",
    "Cat_1",
    "Category",
    "cf",
    "check",
    "check_fu",
    "check_t",
    "code",
    "comm_group",
    "consumption",
    "cp",
    "country_share",
    "crop_type",
    "Cropland_Production_MgN",
    "default_destiny",
    "deposition",
    "Deposition",
    "dest_share",
    "dest_share_global",
    "destiny",
    "Destiny",
    "destiny_replacement",
    "distinct",
    "dm",
    "Domestic_feed_MgN",
    "domestic_supply",
    "ds2",
    "ds3",
    "elem_cat",
    "element",
    "Element",
    "end_year",
    "Excreta",
    "export",
    "Export",
    "export_share",
    "export_val",
    "Export_prov",
    "feed",
    "Feed",
    "feed_amount",
    "Feed_import_MgN",
    "feed_import_N",
    "feed_n",
    "feed_share",
    "feed_total",
    "fertiliser_N",
    NULL
  )
)

utils::globalVariables(
  c(
    "final_value_processed",
    "fixation",
    "food",
    "Food",
    "food_pets",
    "food_share",
    "ext_mg",
    "int_mg",
    "intens_mg",
    "mean_val",
    "surplus_mg",
    "prev_fci",
    "change_pct",
    "finn_index",
    "from_comp",
    "mean_fci",
    "period",
    "period_label",
    "q25",
    "q75",
    "from_polity_area_code",
    "from_polity_code",
    "fu",
    "fu_mean",
    "fu_sum",
    "fu2",
    "GrazedWeeds_MgDM",
    "GrazedWeeds_MgN",
    "gross_avail",
    "group",
    "group_item",
    "ha",
    "ha_euadb",
    "harm_set",
    "has_geometry",
    "ha_share",
    "ha_tot",
    "heads",
    "Herb_Woody",
    "herbaceous",
    "human_share",
    "Imp/Exp",
    "impact_u",
    "import",
    "Import",
    "import_consumption",
    "import_feed",
    "Import_prov",
    "Imported_feed_share",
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
    "item_cbs_code_residue",
    "item_cbs_code_to_process",
    "item_cbs_name",
    "item_code",
    "item_idx",
    "item_code_harm",
    "item_code_trade",
    "item_firewood",
    "item_prod",
    "item_prod_name",
    "item_st",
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
    "lag_src",
    "lag_yr",
    "Land_Use",
    "LandUse",
    "Liquid",
    "live_anim",
    "live_anim_code",
    "livestock_cat",
    "Livestock_cat",
    "Livestock_density",
    "livestock_mono",
    NULL
  )
)

utils::globalVariables(
  c(
    "Livestock_name",
    "livestock_rum",
    "Livestock_type",
    "local_consumption",
    "local_feed_share",
    "LU",
    "LU_head",
    "loss",
    "LU_share",
    "LU_total",
    "LU_total_spain",
    "ma_base",
    "manure",
    "mapping_status",
    "mass_balance",
    "measurement",
    "mg_n",
    "MgN",
    "MgN_total",
    "min_scaling",
    "monogastric",
    "Multi_type",
    "multi_type",
    "n",
    "N_input_type",
    "N_input_value",
    "n_overlap",
    "n_value",
    "name",
    "Name",
    "Name_biomass",
    "Name_biomass_primary",
    "Name_Eurostat",
    "national_production_fm",
    "National_area",
    "net_bal1",
    "net_bal2",
    "Net_feed_import",
    "net_trade",
    "No",
    "nue",
    "nue_system",
    "observed_harm",
    "origin",
    "original",
    "Origin",
    "other_uses",
    "Other_uses",
    "other_uses_share",
    "output",
    "outputs",
    "Palm_kernels",
    "pets",
    "partner_polity_area_code",
    "polity_area_code",
    "polity_code",
    "polity_end_year",
    "polity_name",
    "polity_start_year",
    "polity_type",
    "pop",
    "Pop_Mpeop_yg",
    "Pop_share",
    "population_food",
    "population_other_uses",
    "price",
    "price_export",
    "price_prod",
    "price_scaling",
    "proc_cbs_code",
    "proc_group",
    "proc_idx",
    "processed_item",
    "ProcessedItem",
    "processed_fm",
    "biomass_match",
    "from_item",
    "item_biomass",
    "n_in",
    "n_missing",
    "n_out",
    "n_per_fm",
    "output_scale",
    "processing",
    "processing_primary",
    "processing_used",
    "processing_primary_share",
    "processing_share",
    "prod_calc",
    "prod_cbs_count",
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
    "prod_ygpit_mg",
    "Prod_ygpit_Mg",
    "Product_fraction",
    "Product_kgDM_kgFM",
    "Product_kgN_kgDM",
    "product_area",
    "product_area_name",
    "product_area_rank",
    "product_item",
    "product_residue",
    "product_share",
    "product_total",
    "product_value",
    "Product_residue",
    "production",
    "Production",
    "production_fm",
    "production_n",
    "Production_prov",
    "production_share",
    "production_total",
    "province_name",
    "Province_name",
    "reclassified_value",
    "Region",
    "reporting_polity_area_code",
    "Required",
    "required",
    "Residue_kgDM_kgFM",
    "Residue_kgN_kgDM",
    "ruminant",
    "SACO_link",
    "scaling",
    "scaling_raw",
    "seed",
    "seed_used",
    "seed_rate",
    "seg",
    "Seed_rate_per_ha",
    "Seed_total",
    "Seeds_used_capped",
    "Seeds_used_MgFM",
    "Semi_nat_feed_MgN",
    "SemiNatural_feed_MgN",
    "share",
    "share_processing",
    "share_mono",
    "share_rum",
    "Solid",
    "Source",
    "source_price_scaling",
    "source_scaling_raw",
    "source_value",
    "start_year",
    "Stock_Number",
    "stock_addition",
    "stock_variation",
    "stock_withdrawal",
    "sum_dests",
    "sum_ha",
    "sumprod_cbs_ratio",
    "supply",
    "synthetic",
    "Synthetic",
    "t_2",
    "t_cbs",
    "t_dm",
    "t_dmbased",
    "t_euadb",
    "t_ha",
    "t_ha_raw",
    "t_head",
    "t_LU",
    "t2",
    "Timeline_End",
    "Timeline_Freq",
    "Timeline_Start",
    "to_comp",
    "to_polity_area_code",
    "to_polity_code",
    "tonnes",
    "total_export",
    "Total_feed_import",
    "Total_feed_MgN",
    "total_import",
    "Total_N_input",
    "Total_pop_spain",
    "total_prod",
    "total_trade",
    "total_value",
    "Total_value",
    "share_sum",
    "target_area",
    "target_area_name",
    "target_fd",
    NULL
  )
)

utils::globalVariables(
  c(
    "target_item",
    "type",
    "Typologie",
    "Typology",
    "Unit",
    "unit",
    "urban",
    "Urban",
    "Used_Residue_MgFM",
    "UsedResidue_MgN",
    "value",
    "Value",
    "value_agriland",
    "value_comb",
    "value_cropland",
    "Value_destiny",
    "Value_destiny_DM",
    "Value_destiny_N",
    "value_final",
    "value_final_old",
    "value_fm",
    "value_livestockyield",
    "value_lu",
    "value_new",
    "value_proc",
    "value_proc_raw",
    "value_scaling",
    "value_share",
    "value_st",
    "sum_value_st",
    "value_to_process",
    "value2",
    "Value_fraction",
    "w",
    "woody",
    "woody_prod",
    "woody_share",
    "x",
    "year",
    "Year",
    "yield",
    "yield_c",
    "yield_dm",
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
    "fao_trade_export",
    "fao_trade_import",
    "has_reliable_anchor",
    "i",
    "j",
    "is_tradeable",
    "other_mean",
    "scale_new_old",
    "scale_raw",
    # spatialize.R — data.table i.* and computed cols
    ".cell_group",
    ".cross",
    ".crop_group",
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
    "cft_name",
    "cropland_ha",
    "harvested_ha",
    "method_grassland",
    "method_ghg",
    "method_soil_n2o",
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
    "scale_factor",
    "total_ir",
    "total_rf",
    "x2562",
    "x2577",
    # livestock emission functions
    "ash_percent",
    "activity_coef",
    "bo_category",
    "bo_m3_kg_vs",
    "ca_feedlot",
    "ca_pasture",
    "category",
    "cfi",
    "cfi_mj_day_kg075",
    "climate_zone",
    "cohort",
    "cohort_share",
    "cp_percent",
    "cw",
    "de_percent",
    "de_percent_feed",
    "defaults_key",
    "diet_quality",
    "ef3",
    "ef_cattle",
    "ef_global",
    "ef_kg_head_yr",
    "ef_other",
    "energy_content_gain_mj_kg",
    "enteric_ch4_per_head",
    "enteric_ef_kgch4",
    "fat_percent",
    "fat_percent_default",
    "fraction",
    "gross_energy",
    "grazing_distance_km",
    "lactose_percent",
    "lactose_percent_default",
    "manure_category",
    "manure_ch4_per_head",
    "manure_ef_kgch4",
    "manure_n2o_direct",
    "manure_n2o_indirect",
    "mcf_percent",
    "methane_potential",
    "method_energy",
    "method_manure_ch4",
    "milk_yield_kg_day",
    "mms_type",
    "n_cohorts",
    "n_excretion",
    "n_intake",
    "nex_kg_n_head_yr",
    "cat_base",
    NULL
  )
)

utils::globalVariables(
  c(
    "n_ret_category",
    "n_retention_frac",
    "n2o_leaching",
    "n2o_volatilization",
    "ndf_percent",
    "ne_activity",
    "ne_growth",
    "ne_lactation",
    "ne_maintenance",
    "ne_pregnancy",
    "ne_total_growth",
    "ne_total_maintenance",
    "ne_wool",
    "ne_work",
    "parameter",
    "pregnant_fraction",
    "pregnant_fraction_default",
    "production_system",
    "protein_percent",
    "protein_percent_default",
    "reg",
    "region",
    "rem",
    "row_id",
    "row_id_n2o",
    "species",
    "species_base",
    "species_gen",
    "species_group",
    "spatial_proxy",
    "subcategory",
    "temp_adjustment",
    "temp_min",
    "temperature_c",
    "volatile_solids",
    "weight",
    "weight_gain_kg_day",
    "weight_gain_kg_day_default",
    "weight_kg",
    "weight_kg_global",
    "weighted_ef3",
    "wool_production_kg_yr",
    "work_coef",
    "cw_effective",
    "work_hours_day",
    "work_hours_day_default",
    "ym_factor",
    "ym_percent",
    "cohort_fraction",
    "system_share",
    "routed_system",
    # livestock bridge
    "Item_Code_product",
    "Liv_prod_cat",
    "meat_yield_t_head",
    "dressing_frac",
    "fattening_days",
    "birth_weight_kg",
    "live_weight_kg",
    # livestock coefficient datasets (data/livestock_coefs.rda)
    # luh2_landuse.R local states.nc aggregation internals
    "lon5",
    "lat5",
    "native_area",
    "state_area",
    # spatialize internals
    "c_wt",
    "lu_now",
    "luh2_type",
    "manure_intensity",
    "p_wt",
    "pasture_ha",
    "rangeland_ha",
    "type_ha",
    "type_irrig_ha",
    "weight_sum",
    # redistribute_feed internals
    "territory",
    "livestock_category",
    "demand_dm_t",
    "fixed_demand",
    "demand_id",
    "remaining",
    "requested_item",
    "source_compartment",
    "demand_group",
    "avail_group",
    "demand_share",
    "avail_share",
    "avail_remaining",
    "avail_id",
    "intake_dm_t",
    "hierarchy_level",
    "scaling_factor",
    "priority",
    "bucket_lo",
    "bucket_hi",
    "contribution",
    "supply_lo",
    "supply_hi",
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
    "other_dm",
    "limit_dm",
    "var_value",
    "capped_excess",
    "total_excess",
    "prev",
    "alloc",
    # feed_intake_redistribute.R (Engine 1 demand)
    "demand_aft",
    "method_demand",
    "cohort_heads",
    "ge_content_mj_kg_dm",
    "demand_source",
    "dm_t",
    # feed_intake_redistribute.R (Engine 2 mix)
    "region_bouwman",
    "item_bouwman",
    "conversion",
    "dm_share",
    "feed_type",
    "graniv_grazers",
    "demand_ft",
    # feed_intake_redistribute.R (Engine 3 national availability)
    "product_kgdm_kgfm",
    # feed_intake_redistribute.R (Phase 6 reshape to contract)
    "code_share",
    "grazer_feedtype",
    "granivore_feedtype",
    "intake_dry_matter",
    # feed_intake_redistribute.R (local grain)
    "cell_share",
    # feed_intake_redistribute.R (Phase 5b grass border grazing)
    "surplus",
    "demand",
    "filled",
    "received",
    "got",
    "cell_deficit",
    "row_deficit",
    "slon",
    "slat",
    "dlon",
    "dlat",
    "d_tot",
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
    ".has_milled_rice",
    "area_item_cbs_code",
    "i..has_milled_rice",
    "output_key",
    # soil-balance coefficient datasets (Module B, Task B1)
    # nitrogen-loss coefficient datasets (Module C, Task C1)
    # soc_models.R (Module B, Task B4) — SOC turnover model NSE columns
    "model",
    "component",
    "pattern",
    "input_type",
    "match_order",
    "h",
    "dpm",
    "rpm",
    "bio",
    "hum",
    "met",
    "act",
    "slw",
    "pas",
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
    "area_change",
    "mass_moved",
    # lpjml_npp.R (Module B, Task B2c-2) — per-PFT carbon reader NSE
    "npft",
    "name_pft",
    # grass_natural_carbon_inputs.R (Module B, Task B2c-2) — grassland/natural
    # soil carbon input NSE columns
    "stand_frac",
    # n_deposition.R (Module C, Task C2) — gridded HaNi deposition NSE columns
    "lon_block",
    "lat_block",
    "value_g",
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
    # n_balance_spatialize.R (Module C, Task C6) — cell_polity assembly +
    # crop-pattern spatialization NSE columns
    "cropland_share",
    # n_balance_spatialize.R (C5) — the polity share of the cell that weights
    # every grid cell, under whichever split key was resolved
    "cell_frac",
    # n_balance_inputs.R — recycling-N basis provenance stamp
    # n_balance_spatialize.R / n_balance_inputs.R — synthetic-N crop-split
    # basis provenance stamp (Coello vs area_share, Module 1)
    "method_synthetic",
    # check_series_jumps.R (level-2 within-series jump detector)
    ".value_now",
    ".value_prev",
    ".time_num",
    ".time_prev",
    ".lo",
    ".hi",
    "i.band_lo",
    "i.band_hi",
    "allowlisted",
    "..allow_keys",
    # consolidate_sources.R — winner-selection NSE columns
    ".value_na",
    ".effective_rank",
    ".coverage_ord",
    ".quality_rank",
    ".variant_rank",
    ".best_variant",
    ".prev_source",
    ".next_source",
    ".prev_time",
    ".next_time",
    ".n_tie",
    # grafs_plot_df.R (GRAFS plot dataset)
    "province",
    "input",
    "FORha",
    "PERiha",
    "PERrha",
    "HORiha",
    "HORrha",
    "NPEiha",
    "NPErha",
    "{GREHha}",
    "{HAGRASS}",
    "{RUMIANTSLU}",
    "{RUMIANTSMLU}",
    "{MONOGLU}",
    "{MONOGMLU}",
    # input_output_plots.R (national N input/output plots)
    "Type",
    "input_total",
    "use_total",
    "net",
    # typology and intensification/specialization variables
    "Area_ha_crops",
    "Color",
    "H",
    "HHI",
    "H_norm",
    "Input",
    "LU_total_row",
    "MgN_dep",
    "MgN_fix",
    "MgN_manure",
    "MgN_syn",
    "MgN_urban",
    "NRR",
    "NUE",
    "Percent_N_input",
    "Synthetic_fertilizer",
    "Total_N_Mg",
    "Total_N_input_all",
    "Total_all",
    "Typology_base",
    "area_ygpit_ha",
    "bnf",
    "circularity",
    "contribution_mgn",
    "crop_N",
    "crop_input",
    "crop_output",
    "crop_productivity",
    "n_excr_mgn",
    "external",
    "external_GgN",
    "external_dependency",
    "feed_import",
    "fertilizer",
    NULL
  )
)

utils::globalVariables(
  c(
    "fertilizer_N",
    "fertilizer_dependency",
    "imported_mg_n",
    "indicator",
    "intensification",
    "intensification_index",
    "internal",
    "internal_GgN",
    "is_urban",
    "kgN_ha",
    "land_productivity",
    "landuse",
    "liquid",
    "local_mg_n",
    "mean_kgN",
    "n_groups",
    "n_mg_n",
    "name_clean",
    "nitrogen_intensity",
    "organic",
    "organic_share",
    "pattern_fill",
    "pattern_type",
    "pop_mpeop_yg",
    "population",
    "prod_mgn",
    "prod_source",
    "recycled",
    "sd_kgN",
    "solid",
    "specialization",
    "specialization_index",
    "synthetic_share",
    "total_GgN",
    "total_input_mg",
    "total_inputs",
    "value_MgN",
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
    "lu_head",
    "stock_number",
    "cumulative_mgn",
    "herd_total",
    "excr_total",
    "total_area",
    "output_mg",
    "item_total",
    "compartment",
    "mechanism",
    "factor_label",
    "component_type",
    "additive",
    "t0",
    "excr_n",
    "prev_sign",
    "destiny_grp",
    "intake_mgn",
    "s",
    "w_mean",
    "s_mean",
    "local_feed",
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
    "Fixation",
    "Manure",
    "kind",
    "land_prod",
    "food_self_suf",
    "external_share",
    "internal_share",
    "synth_share",
    "local_consumed",
    "total_consumed",
    # build_production.R / fao_arable_fallow extension (perennial back-cast
    # and arable/permanent reconciliation) -- pre-existing on main
    "N",
    "actual_arable",
    "actual_permanent",
    "arable_rep",
    "arable_rows",
    "base_arable",
    "base_peren",
    "cap",
    "fallback_weight",
    "fao_crop1961",
    "fao_permfrac1961",
    "invalid_weight",
    "item_name",
    "luh2_crop1961",
    "luh2_cropland",
    "luh2_permfrac",
    "luh2_permfrac1961",
    "perennial",
    "perennial_base",
    "permanent_rep",
    "permfrac",
    "polity",
    "target_arable",
    "target_permanent",
    "tolerance",
    # n_prov_destiny.R / n_soil_inputs_nue.R (alice data-layer NSE columns)
    "intake_MgFM",
    "demand_total",
    "GrazedAcorns_MgDM",
    "GrazedFodder_MgDM",
    "N_excr_MgN",
    "Total_ha",
    # .split_local_consumption() local/import allocation
    "local_food",
    "local_food_raw",
    "local_other_uses",
    "local_other_raw",
    "local_feed_raw",
    "local_total",
    "total_local_alloc",
    "share_total",
    "destiny_share",
    "feed_gap",
    "feed_local",
    "feed_mono",
    "feed_rum",
    "food_gap",
    "food_local",
    "MgN_local",
    "other",
    "other_gap",
    "other_local",
    "share_feed",
    "share_feed_mono",
    "share_feed_rum",
    "share_food",
    "share_other",
    "total_gap",
    "total_production",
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
    # intensification_specialization_plot.R (period-wide pivoted columns +
    # per-province system productivity)
    "1865-1870",
    "2015-2020",
    "delta_external",
    "delta_productivity",
    "system_MgN",
    "system_N",
    "system_productivity",
    "agri_area_ha",
    "n_productivity",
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
    "protein_t",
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
    # polity_folds.R (#563) — bucket area-label derivation NSE columns
    "member_name",
    # feed_intake_build.R / feed_intake_redistribute.R (#467) — weight of each
    # Bouwman region in an aggregate reporting bucket's herd
    "region_weight",
    # gapfilling.R (#171) — proxy-growth aggregation weight, lagged to the
    # period its growth rate was measured over
    "lag_weight",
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
    # read_raw_inputs.R (#586) — .iso3_area_code_bridge() data.table NSE
    # columns for the canonical-area tie-break
    "is_canonical",
    "keep",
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
    "n_buckets",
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
    # footprint_balance.R (#212) — presence flags telling a cell absent
    # from one method apart from a present but NA-valued one
    "in_a",
    "in_b",
    # build_production.R (#548) — .zero_proxy_land_areas() NSE columns for the
    # zero-land bucket of the back-cast warning
    "zero_proxy",
    "all_zero",
    # n_prov_destiny.R (#449) — .spain_processing_coefs() reads
    # get_processing_coefs() instead of the frozen pin, so it selects on the
    # builder's conversion-factor column rather than the pin's `cf`
    "final_conversion_factor",
    # n_prov_destiny.R — .processing_n_scaling()'s N-conserving scaling
    # table and the helpers that consume it
    "priced",
    "processing_loss_n",
    "remove_mass",
    # build_production.R (#655) — .attach_fodder_area() coalesces the resolved
    # polity label with the label the fodder source itself carried
    "source_area",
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
    ".keep_source",
    "dropped",
    # table_schema.R (#373) — diagnostic columns the schema validator sorts
    # and filters its report by
    "rule",
    "severity",
    # row_evidence.R (#372) — columns of the row-evidence format the
    # producer orders by and the conflict report groups on
    "row_key",
    "source_id",
    "recorded_at",
    "field",
    "n_values",
    # build_production.R (#937) — flag marking the recomputed copy of a
    # double-product key, which `.deduplicate_doubles()` used to identify by
    # the absence of a `source`
    ".double_combined",
    # polity_folds.R / build_cbs.R (#884) — area-vintage columns of the
    # reporting-window check that keeps a wrong-vintage area code from
    # becoming a duplicated territory
    "map_year_start",
    "map_year_end",
    "window_start",
    "window_end",
    # water_balance.R (#916) — the all-band (whole-cell) consumptive-water
    # totals the blue/green AET split uses, kept apart from the
    # `bands`-restricted pair the output reports
    # commodity_balance_sheet.R (#168) — the live-animal slaughter total
    # `.warn_trade_only_livestock()` checks for NA to flag a trade-only key
    "slaughtered",
    # arable_permanent_land.R (#937, #938) — the recorded netting amount and
    # the two selected-method columns of the fallow-inclusive extension, plus
    # the FAOSTAT observation-status flag that decides which item 6633 rows
    # are an official measurement rather than FAO's own gap-filling
    "temp_grassland_netted_ha",
    "flag",
    # bilateral_trade.R (#943) — integer copy of the country factor level,
    # used to join a trade matrix's own row/column margins onto the country
    # dimension when no CBS row anchors the item
    "area_code_int",
    # polities.R (#1000) — the containment edge the label resolver reads
    # admin_stats_nass.R (#1000) — USDA NASS bulk-dump column names and reader intermediates
    "AGG_LEVEL_DESC",
    "DOMAIN_DESC",
    "FREQ_DESC",
    "PRODN_PRACTICE_DESC",
    "REFERENCE_PERIOD_DESC",
    "SHORT_DESC",
    "SOURCE_DESC",
    "STATE_FIPS_CODE",
    "VALUE",
    "national_value",
    "state_sum",
    "to_whep",
    NULL
  )
)

utils::globalVariables(
  c(
    # admin_stats_eurostat.R (#1000) — Eurostat SDMX-CSV columns and reader intermediates
    "conf_status",
    "geo",
    "geo_class",
    "item_raw",
    "keep_row",
    "label_check",
    "last_update",
    "max_rank",
    "measure_code",
    "measure_label",
    "measure_raw",
    "n_at_max",
    "n_codes",
    "nuts_level",
    "nuts_version",
    "obs_flag",
    "obs_value",
    "quantity",
    "source_native_item_code",
    "source_native_unit_id",
    "source_native_unit_name",
    "time_period",
    "vintage_rank",
    # admin_stats_sidra.R (#1000) — IBGE SIDRA JSON fields and reader intermediates
    "sidra_unit_code",
    "unit_code",
    "unit_label",
    "variable_code",
    # spatialize_levels.R (#1000) — level-aware country grid and allocation layer
    "cell_land_ha",
    "container_area_code",
    "container_code",
    "container_land_ha",
    "end_year_edge",
    "land_area_ha",
    "level",
    "level_polity_code",
    "n_units",
    "share_span",
    "start_year_edge",
    # admin_shares_seam.R (#1000) — seam back-cast, unit extents and zero-case counters
    ".cell_value",
    ".direct",
    ".extent_t0",
    ".filled",
    ".held",
    ".hold_sum",
    ".is_back",
    ".last",
    ".n_back",
    ".n_na",
    ".neighbour_ha",
    ".next_ha",
    ".no_share",
    ".prev_ha",
    ".refuse_why",
    ".residual_ha",
    ".share_t0",
    ".sib_sum",
    ".t0",
    ".t0_clamped",
    ".t0_ext",
    ".t0_new",
    ".term",
    ".tilde",
    ".unit_ha",
    ".zeroed",
    "diagnostic",
    "extent_ha",
    "indicator_used",
    "treatment",
    "treatment_year",
    # admin_shares_resolve.R (#1000) — source-precedence resolver
    "candidate_rank",
    "forced",
    "forced_source",
    "forced_source_all",
    "grain",
    "grain_rank",
    "has_previous",
    "indicator_rank",
    "keep_indicator",
    "n_grains",
    "n_tiers",
    "override_id",
    "override_id_all",
    "reporting_units",
    "resolution_rule",
    "resolved_grain",
    "resolved_source",
    "resolved_tier",
    "run_id",
    "run_length",
    "seam_kind",
    "seam_year",
    "switch_value",
    "tied_top",
    "tier",
    "value_from",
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
    "max_ha",
    "n_beyond",
    "n_flag",
    "n_gated",
    "n_reference",
    "n_regime",
    "n_regime_mismatch",
    "n_series",
    "n_years",
    "neighbour_rate",
    "prev_share",
    "prev_treatment",
    "prev_year",
    "q_reference",
    "regime",
    "reported_value",
    "role",
    "seam_start_year",
    "threshold",
    "value_total",
    "y1",
    "y2",
    # admin_shares_polities.R (#1000) — source-native admin identifiers
    # resolved to polity codes at load time
    "alias_source",
    "n_unresolved",
    # glw_density.R (#1000) — GLW3 gridded livestock reader and its
    # species-group crosswalk
    "glw_code",
    "glw_species",
    # spatialize_levels.R (#1000, T13) — two-level crop allocation: unit
    # targets, the residual pseudo-unit, coverage, breach and straddle tables
    "admin_sum",
    "allocated_ha",
    "basis",
    "candidate",
    "candidate_share",
    "cell_ha",
    "cropland_irrigated_ha",
    "cropland_rainfed_ha",
    "denominator",
    "difference_frac",
    "difference_ha",
    "discrepancy_frac",
    "discrepancy_ha",
    "irrigated_raw_ha",
    "irrigated_target_ha",
    "irrigation_basis",
    "irrigation_clipped_ha",
    "is_reporter",
    "land_area",
    "method_crop_alloc",
    "n_areas_here",
    "n_cells",
    "n_units_here",
    "n_units_reporting",
    "national_total_ha",
    "reports",
    "reports_value",
    "residual_share",
    "share_reported",
    "shares_foreign",
    "shares_sibling",
    "target_ha",
    "weight_area",
    "weight_basis",
    "weight_irrigated",
    "weight_rainfed",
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
    "area_share_renorm",
    "area_sum",
    "beyond_tolerance",
    "breach_national_ha",
    "breach_unit_ha",
    "common",
    "coverage_complete",
    "cropping_intensity",
    "first_observed",
    "floor_binding",
    "floor_binding_ha",
    "interior",
    "last_observed",
    "longest_interior_run",
    "mc_basis",
    "mc_factor_national",
    "n_common",
    "n_indicators",
    "n_years_observed",
    "national_total",
    "observed",
    "over_ha",
    "prod_sum",
    "production_basis",
    "production_raw",
    "run_end",
    "run_start",
    "share_divergence",
    "sown_ha",
    "usable",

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
    "de_anchor_percent",
    "de_percent_diet",
    "layer_diet",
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
    "mms_basis",
    "husbandry_like",
    "n_ret_base",
    "n_retention_base",
    # gridded_livestock_emissions.R (#1016) -- `method_diet` is created by an
    # earlier `mutate()` and read again on the right-hand side of the
    # `if_else()` in `.apply_diet_layer()`, which R CMD check reports as a
    # missing binding.
    "method_diet",
    # livestock_ghg_extension.R (#1029) — the manure-management split the
    # manure engine stamped, carried through the extension's sum so a
    # non-default `options` run is self-describing downstream
    "method_mms",
    # build_cbs.R (#953) — the source bucket the FAOSTAT observation-status
    # flag is folded on, so the restored `fao_flag` follows the source the
    # value was selected from, plus the joined-in flag column
    "source_group",
    "n_group_flags",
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
    ".n_group_flags",
    "i.fao_flag_folded",
    ".join_unit",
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
    "depth",
    "path",
    "edge_rank",
    "live_code",
    ".lineage_row",
    "lineage_polity_code",
    "method_polity_lineage",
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
    # read_raw_inputs.R (issue 1111) -- the `.test_cbs()` flag saying a row's
    # supply side reconstructs `domestic_supply` to within rounding noise,
    # which replaces the exact `ds_destinies == balance` equality
    "supply_agrees",
    # residue_destiny.R (issue 1175) -- the per-row flag that separates a
    # recovery rate the table gives as zero from a zero standing in for a
    # lookup that found nothing
    # spam_yields.R (issue #1233) -- the data.table `:=` targets when
    # pivoting a SPAM member's wide crop columns to long (spam_crop) and
    # stamping the technology it was read for
    "spam_crop",
    "technology",
    # regime_yield_ratio.R (issue #1233) -- the Smil (2001) global
    # synthetic-N series interpolated by fill_linear() for the pre-1961
    # back-cast of the regime ratio's fertiliser scaling
    "global_t",
    # n_prov_destiny.R (issue 1014) -- processing volume above domestic
    # production that the share cap leaves out, and the years it spans
    "excess_fm",
    # build_production.R (issue 1027) -- `fill_linear()`'s provenance of a
    # fodder area, kept so a carried area is labelled as carried
    "source_ha",
    # check_series_jumps.R (whep#938) — each series' first time, where the
    # dropout completion grid starts
    ".time_first",
    # arable_permanent_land.R (whep#938) — the per-country-year fodder input
    # coverage label
    "fodder_coverage",
    # lpjml_landuse_floor.R (issue 985) -- the per-cell land-use total, the
    # float32-resolution keep flag and the surviving total it renormalises to
    "cell_total_",
    "keep_",
    "kept_total_",
    # livestock_energy.R (issue 217) -- which NEl equation each row used
    # build_trade.R (issue 232) -- fill_linear()'s provenance column, read to
    # keep observed trade rows when the time extension is scoped to CBS cells
    "source_country_share",
    # n_prov_destiny.R -- build_food_protein_destiny() NSE columns
    "Edible_portion",
    "edible_fraction",
    # n_soil_inputs_nue.R -- .calculate_n_production()'s pivoted destiny
    # column for the inedible remainder .split_food_inedible_loss()
    # (n_prov_destiny.R) split out of population_food
    "population_food_inedible",
    # n_prov_destiny.R -- N_kgN_kgFM (the tabulated fresh-matter nitrogen
    # density three item-conversion helpers coalesce ahead of the
    # Product-derived value) and the processing-excess allocation/shortfall
    # columns built and consumed across the processing-excess-shares,
    # by-province, import-shortfall and shortfall-routing helpers
    "N_kgN_kgFM",
    # grafs_plot_df.R -- .create_crop_type_n_df()'s primary-crop/byproduct
    # split and its residue aggregate, and .create_wastewater_surplus_df()'s
    # returned-to-source share
    "is_primary_crop",
    "is_byproduct",
    "residue_mgn",
    "residue",
    "returned",
    # n_human.R (whep#1301) -- the human-population N term's renamed columns
    "human_kgn_cap",
    # typologies_uaa_sensitivity.R -- the UAA area join column and the
    # left_join(suffix)-generated Typology_base name for the UAA-basis
    # reclassification, compared against the baseline's own Typology_base
    "Area_ha_uaa",
    "Typology_base_uaa",
    # n_prov_destiny.R (#379) -- the aquaculture feed intake/share .add_feed()
    # computes as a third Livestock_type alongside ruminant/monogastric, and
    # its resulting destiny column in the local/import consumption split
    # helpers
    "aquaculture",
    "share_aqua",
    # arable_permanent_land.R (#937) -- which source supplied the temporary
    # grassland netted out of each country-year's arable target
    "temp_grassland_source",
    # gridded_livestock_emissions.R (issue 1126) -- the national species mix
    # that splits an aggregate spatializer group into its IPCC species
    "species_share",
    "share_key",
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
    "has_pair",
    # commodity_balance_sheet.R (issue 1237) -- the live animal a dairy /
    # layer cull is folded onto, and the cull method column
    "meat_code",
    # R/bilateral_trade.R (whep#1031): the CBS margin unit each trade matrix
    # is seeded and labelled in, and the anchoring flag it is labelled by
    "margin_unit",
    "has_cbs_totals",
    # silk_mass_basis.R (issue 1251) -- per area-year terms of the silk chain
    "processed",
    "raw_use",
    "raw_prod",
    "has_raw_use",
    "has_processed",
    # redistribute_feed.R / feed_intake_redistribute.R (issue 1218) -- feed
    # eligibility: the barred-category key partitioning availability, the
    # leftover a barred category may not eat, and the granivore flag
    "part_key",
    "barred_leftover",
    "granivore",
    # production.R + residue_dry_matter.R (issue 1215) -- each crop's residue
    # dry-matter content, and the fresh vs dry residue feed summed per polity
    "residue_kgdm_kgfm",
    "value_dm",
    "feed_fm_t",
    "feed_true_dm_t",
    # n_prov_destiny.R (#379) -- .assemble_n_nat_destiny()'s national-level
    # aquaculture feed term and its share, alongside the provincial
    # aquaculture/share_aqua pair above
    "feed_aqua",
    "share_feed_aqua",
    # typologies_uaa_sensitivity.R -- the specialized-livestock province-year
    # count .compute_uaa_agreement() returns alongside agreement_pct
    "n_specialized_livestock",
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
    # consolidate_sources.R (issue 393) -- the scope-key match that resolves a
    # (source, category)-keyed priority entry to a rank, and the continuity
    # exemption mask that keeps a deliberately sparse source's anchors
    ".cs_row",
    ".rank",
    ".specificity",
    ".n_rank",
    ".cs_exempt",
    # polity_identity_carry.R (whep#707) -- marks the rows that carry no
    # reporting identity, so the write-back fills them and nothing else
    ".polity_hole",
    # polity_lineage.R (issue 1298) -- the successor edges the sibling rule
    # reads to refuse a co-successor, and the aggregate edges the walk follows
    "successor",
    "via_aggregate",
    "is_aggregate",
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
    # build_production.R (whep#1414) -- year-aware ISO3 land bridge
    "live",
    "rank_key",
    "live_first",
    # soil_carbon_inputs.R (issue 1233) -- the residue and root nitrogen the
    # rainfed/irrigated split re-forms each part's input C:N from
    ".residue_n",
    ".root_n",
    "residue_n_mg",
    "root_n_mg",
    # moisture_regime.R (issue 359) -- IPCC 2019 wet/dry classifier inputs,
    # its window-mean water terms and the internal stamp fields
    "mat_c",
    "frost_days",
    "water_mm",
    "moisture_ratio",
    ".unclassified",
    ".method",
    # moisture_regime.R -- the irrigated-years window mean of a separate
    # irrigation record and its stamp field
    "irrigated_year",
    "n_irrigated",
    ".irrig_years",
    # livestock_enteric.R (whep#601) -- the 2019 Tier 1 enteric factor lookup
    "ef_2019",
    ".ef_regional",
    ".ef_split",
    ".ef_flat",
    "productivity",
    # residue_destiny.R (whep#1398) -- Wirsenius Table 3.1 region key
    "region_wirsenius",
    # livestock_manure.R (whep#1365) -- per-MMS indirect manure N2O fractions
    "animal_category",
    "frac_gas_ms",
    "frac_leach_ms",
    "loss_category",
    "row_id_indirect",
    # livestock_energy.R (whep#1440) -- growth and pregnancy by cohort stage
    "cohort_life_stage",
    # livestock_cohorts.R (whep#1127) -- dairy-cattle herd routed to its cows
    # livestock_manure.R (whep#1524) -- grazing N2O reported apart
    "weighted_ef3_pasture",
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
    "regime_share",
    "total_share",
    # polity_source_targets.R -- source-specific territorial interval join.
    "source_area_code",
    # reporting_support.R -- source footprints and physical domain audit.
    # typologies_uaa_sensitivity.R -- duplicate source aliases.
    "uaa_source_labels",
    # cbs_source_accounts.R, conservation.R (whep#412) -- source accounts
    "accounting_balanced",
    "accounting_diff",
    "balance_discrepancy",
    "flow_use",
    "losses",
    "source_element",
    "source_item_code",
    "source_rank",
    "source_unit",
    "tourist_consumption",
    # R/cbs_trade_provenance.R: per-key distinct source count (whep#1647)
    ".source_bit",
    ".source_mask",
    # R/carbon_balance.R: vectorised SOC climate modifiers, data.table joins,
    # and integer-keyed carbon march
    "mod_ha",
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
    ".area",
    ".c_mass",
    ".hf_c",
    ".cn_k",
    ".cn_w",
    ".cn_vw",
    ".rs_non_na",
    ".ys_c",
    ".m_c",
    ".m_unsp",
    ".m_cw",
    ".m_reg",
    ".m_man",
    ".lo_sp",
    ".hi_sp",
    ".lo_re",
    ".hi_re",
    ".lo_cn",
    ".hi_cn",
    ".tot_v",
    ".EACHI",
    ".hf_v",
    ".ys_flag",
    ".cn_v",
    ".cn_keep",
    ".tonnes",
    ".ha",
    ".m_idx",
    ".bit",
    "cropland_area_ha",
    "cropland_weight",
    "faostat_area_ha",
    "area_weight",
    "irrigated_share",
    # Append sentinel. Keeps every entry above it comma-terminated, so two
    # branches appending at once merge into valid R; `c()` drops it.
    # cbs_coverage.R — bucket source-policy stamp (whep#1481).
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
    ".pl_row_id",
    ".ts_row_id",
    "add1_c",
    "add1_n",
    "add1_vs",
    "applied_c",
    "applied_n",
    "applied_vs",
    "cap_n",
    "cell_total",
    "crop",
    "crop_room_n",
    "crop_wt",
    "flow_n",
    "grass_cap_n",
    "grass_room_n",
    "i.placed_crop",
    "i.placed_grass",
    "i.sent_n",
    "i.tr_n",
    "manure_type",
    "ov_c",
    "ov_n",
    "ov_vs",
    "placed_crop",
    "placed_grass",
    "pol_c",
    "pol_n",
    "pol_t",
    "pol_vs",
    "rem_room",
    "residual_n",
    "room_n",
    "sent_n",
    "source_stream",
    "surplus_n",
    "tot_room",
    "tot_wt",
    "tr_n",
    "type_n",
    "wt_sh",
    ".n_in",
    ".vs_dm",
    ".cc",
    ".cn",
    ".cv",
    ".gc",
    ".gn",
    ".gv",
    ".ma_row_id",
    "a0",
    "coll_n",
    "crop_alloc_n",
    "excess0",
    "i.placed",
    "room",
    "stream_n",
    "sum_room",
    "sum_w",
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
    ".rf_rid",
    ".rf_v",
    ".sh",
    "i.tot_crop_ha",
    "tot_crop_ha",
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
    ".t1",
    # redistribute_feed.R (#1705) — integer-encoded join keys and compact
    # allocation columns
    ".rf_ky",
    ".rf_kt",
    ".rf_ks",
    ".rf_ki",
    ".rf_kfg",
    ".rf_kfq",
    ".rf_nz",
    ".rf_rk",
    ".rf_prov",
    ".rf_nat",
    ".rf_ar",
    ".rf_ag",
    ".rf_an",
    ".rf_a1",
    ".rf_gid",
    ".rf_dg",
    ".rf_sh",
    ".rf_df",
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
    "proxy",
    ".rb_prod",
    ".rb_area",
    # feed_intake_redistribute.R — GForce demand/share/intake aggregation
    ".fi_geo",
    ".fi_mid",
    ".fi_md",
    ".fi_lo",
    ".fi_hi",
    ".fi_x",
    ".fi_tot",
    ".fi_n",
    "loss_share",
    NULL
  )
)
