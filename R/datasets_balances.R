# Soil-balance Coefficient Tables Documentation
#
# Roxygen2 documentation for the soil-organic-carbon turnover and
# soil carbon-to-nitrogen coefficient datasets (Module B, Task B1),
# stored in data/soc_turnover_params.rda, data/amg_h_by_input_type.rda
# and data/soil_cn_ratios.rda.

#' Soil organic carbon turnover parameters by model.
#'
#' @description
#' Per-model structural parameters for the six soil organic carbon
#' turnover models ported in Module B: HSOC (Spain two-pool plus inert
#' organic matter), RothC (five pools), ICBM (two pools), AMG (active
#' plus stable), Century (five pools), and LPJmL (fast and slow soil
#' pools plus litter split). Stored in long form so a builder can
#' assemble each model's pool rate constants, initial pool fractions,
#' inter-pool transfer fractions, and texture/lignin defaults. Climate
#' rate modifiers are model-native and live in the turnover functions,
#' not in this table.
#'
#' @format A tibble in long form with columns:
#' \describe{
#'   \item{model}{Model namespace: one of \code{"hsoc"}, \code{"rothc"},
#'     \code{"icbm"}, \code{"amg"}, \code{"century"}, \code{"lpjml"}.}
#'   \item{component}{Pool or structural component the parameter belongs
#'     to (e.g. \code{"fresh"}, \code{"dpm"}, \code{"young"},
#'     \code{"active"}, \code{"str"}, \code{"defaults"}).}
#'   \item{parameter}{Parameter name (e.g.
#'     \code{"decomposition_rate"}, \code{"init_active_fraction"},
#'     \code{"transfer_fraction"}, \code{"base_rate_weekly"}).}
#'   \item{value}{Numeric parameter value.}
#'   \item{unit}{Unit of the value (e.g. \code{"per_year"},
#'     \code{"fraction"}, \code{"per_week"}).}
#'   \item{description}{Human-readable description of the parameter.}
#' }
#'
#' @source RothC: Coleman, K. & Jenkinson, D. S. (1996). RothC-26.3: A
#'   model for the turnover of carbon in soil. In D. S. Powlson et al.
#'   (Eds.), *Evaluation of Soil Organic Matter Models* (NATO ASI
#'   Series I, Vol. 38, pp. 237-246). Springer.
#'   \doi{10.1007/978-3-642-61094-3_17}.
#'   ICBM: Andren, O. & Katterer, T. (1997). ICBM: The introductory
#'   carbon balance model for exploration of soil carbon balances.
#'   *Ecological Applications*, 7(4), 1226-1236.
#'   \doi{10.1890/1051-0761(1997)007[1226:ITICBM]2.0.CO;2}.
#'   AMG: Saffih-Hdadi, K. & Mary, B. (2008). Modeling consequences of
#'   straw residues export on soil organic carbon. *Soil Biology and
#'   Biochemistry*, 40(3), 594-607.
#'   \doi{10.1016/j.soilbio.2007.08.022}.
#'   Century: Parton, W. J., Schimel, D. S., Cole, C. V. & Ojima, D. S.
#'   (1987). Analysis of factors controlling soil organic matter levels
#'   in Great Plains grasslands. *Soil Science Society of America
#'   Journal*, 51(5), 1173-1179.
#'   \doi{10.2136/sssaj1987.03615995005100050015x}; SoilR Century
#'   implementation: Sierra, C. A., Mueller, M. & Trumbore, S. E.
#'   (2012). Models of soil organic matter decomposition: the SoilR
#'   package, version 1.0. *Geoscientific Model Development*, 5,
#'   1045-1060. \doi{10.5194/gmd-5-1045-2012}.
#'   Inert organic matter initialisation (RothC, HSOC): Falloon, P.,
#'   Smith, P., Coleman, K. & Marshall, S. (1998). Estimating the size
#'   of the inert organic matter pool from total soil organic carbon
#'   content for use in the Rothamsted carbon model. *Soil Biology and
#'   Biochemistry*, 30(8-9), 1207-1211.
#'   \doi{10.1016/S0038-0717(97)00256-3}.
#'   LPJmL: Schaphoff, S., von Bloh, W., Rammig, A., Thonicke, K.,
#'   Biemans, H., Forkel, M., ... Waha, K. (2018). LPJmL4 - a dynamic
#'   global vegetation model with managed land - Part 1: Model
#'   description. *Geoscientific Model Development*, 11, 1343-1375.
#'   \doi{10.5194/gmd-11-1343-2018}, with WHEP LPJmL 6.1.1 run
#'   configuration values.
#'
#' @examples
#' soc_turnover_params
"soc_turnover_params"

#' AMG humification coefficient by carbon input type.
#'
#' @description
#' Lookup table giving the AMG humification coefficient \code{h} (the
#' fraction of carbon inputs entering the active pool) as a function of
#' the carbon input type. Rows are matched in ascending
#' \code{match_order} against the lowercased input type using the
#' \code{pattern} regular expression; the last row (input type
#' \code{"default"}, with a missing pattern) is the fallthrough.
#'
#' @format A tibble with columns:
#' \describe{
#'   \item{match_order}{Integer matching priority (lower is tried
#'     first).}
#'   \item{input_type}{Canonical input type label (e.g.
#'     \code{"green_manure"}, \code{"manure"}, \code{"residue"},
#'     \code{"default"}).}
#'   \item{pattern}{Regular expression matched against the lowercased
#'     input type; \code{NA} for the fallthrough row.}
#'   \item{h}{Humification coefficient (fraction of input carbon
#'     stabilised).}
#' }
#'
#' @source Saffih-Hdadi, K. & Mary, B. (2008). Modeling consequences of
#'   straw residues export on soil organic carbon. *Soil Biology and
#'   Biochemistry*, 40(3), 594-607.
#'   \doi{10.1016/j.soilbio.2007.08.022}.
#'
#' @examples
#' amg_h_by_input_type
"amg_h_by_input_type"

#' Soil carbon-to-nitrogen ratios for organic-matter balances.
#'
#' @description
#' Soil carbon-to-nitrogen ratios used to convert a soil organic carbon
#' stock change into net nitrogen mineralization (when carbon is lost)
#' or net nitrogen sequestration (when carbon accumulates), by cropland
#' class and management system.
#'
#' @format A tibble with columns:
#' \describe{
#'   \item{cropland_class}{Land class: \code{"Cropland"} or
#'     \code{"NonCropland"}.}
#'   \item{management}{Management system: \code{"Conventional"} or
#'     \code{"Organic"}. \strong{Only the \code{"Conventional"} rows are
#'     selectable by this package.} \code{build_carbon_balance()} has no
#'     management dimension -- it is a global gridded balance -- so an argument
#'     for this column could only be set world-wide, and "run the whole world as
#'     organic" is not a run anyone should perform. The \code{"Organic"} rows
#'     therefore ship as \emph{reference values for downstream consumers}, not
#'     as inputs this package can be asked to use (issue 809).}
#'   \item{cn_ratio}{Soil organic-matter carbon-to-nitrogen ratio.}
#'   \item{cn_mineralization}{Carbon-to-nitrogen ratio applied when soil
#'     organic carbon is mineralized (net carbon loss).}
#'   \item{cn_sequestration}{Carbon-to-nitrogen ratio applied when soil
#'     organic carbon is sequestered (net carbon gain).}
#' }
#'
#' @section What the asymmetry represents:
#' The two directional ratios are not two process stoichiometries. They express
#' the FLEXIBILITY of soil C:N: a soil gaining carbon is expected to move to a
#' wider ratio, a soil losing carbon to a narrower one, so the pair brackets
#' the bulk value. Cropland is 8 -- 10 -- 11 and non-cropland 11 -- 15 -- 15.
#'
#' This is why both are documented as applying to the \emph{net} change: the
#' ratio describes where a given soil's C:N is heading, which is a property of
#' the soil, not of an individual crop or field on part of it. Applying the
#' choice at a finer grain than the soil makes the two directions
#' non-cancelling and manufactures nitrogen at a soil whose carbon did not
#' change.
#'
#' The bounds themselves remain unsourced; see the source section below. What
#' is wanted is a published \emph{marginal} C:N -- the ratio of the CHANGE in
#' soil carbon to the change in soil nitrogen -- not a bulk soil C:N, which is
#' a different quantity.
#'
#' @source **Expert parameterisation with a documented rationale and no
#'   citation.** Traced through the coefficient workbook of the earlier
#'   regional historical reconstruction the values come from, whose C:N sheet
#'   has no source column and no notes column, as does the packaged
#'   \code{inst/extdata/balances/soil_cn_ratios.csv}:
#'
#'   \itemize{
#'     \item The bulk ratios (\code{cn_ratio} 10 cropland, 15 non-cropland)
#'       enter the workbook on 2025-03-14, in a sheet holding only
#'       \code{Cropland_class} and \code{CN_ratio}. The workbook's earliest
#'       tracked version (2021-02-19) has no such sheet at all.
#'     \item The asymmetry -- management stratification plus
#'       \code{cn_mineralization} and \code{cn_sequestration} -- is added on
#'       2026-03-26, together with an N-limitation on SOC sequestration.
#'   }
#'
#'   The rationale recorded with the values is: a lower ratio on
#'   mineralization for the microbial-biomass and labile pools that are
#'   preferentially decomposed, a higher one on sequestration for stable
#'   humus formation, and organic cropland sequestering at 13 against 11
#'   conventional for the larger stable-humus fraction of manure- and
#'   compost-derived carbon. No citation is attached to any of the values.
#'
#'   One published anchor exists nearby and is worth knowing: the source's
#'   methods cite Cleveland & Liptzin (2007),
#'   \doi{10.1007/s10533-007-9132-0}, for a soil microbial-biomass C:N of
#'   roughly 8-13, and the cropland \code{cn_mineralization} values (8 and
#'   9) fall inside it. It is cited there for a different parameter, and it
#'   is not offered here as the source of these numbers -- only as the
#'   nearest published range they are consistent with.
#'
#'   This entry previously cited Coleman & Jenkinson's RothC (1996) as the
#'   framework the values are "consistent with". That attribution has been
#'   removed: RothC is a carbon-only model and sets no carbon-to-nitrogen
#'   ratio at all -- \code{\link{calculate_soc_rothc}} returns \code{dpm},
#'   \code{rpm}, \code{bio}, \code{hum}, \code{iom} and \code{soc_total},
#'   and no nitrogen anywhere -- so no RothC reference can be a source for
#'   these numbers. Naming one made an undocumented coefficient set read as
#'   a sourced one (whep#346).
#'
#'   The values move published nitrogen: every soil-carbon stock change is
#'   divided by one of them to reach mineralized or sequestered nitrogen.
#'   Whether to cite Cleveland & Liptzin for the mineralization ratios, and
#'   what to cite for the rest, is whep#346 and still open.
#'
#' @examples
#' soil_cn_ratios
"soil_cn_ratios"

#' Generic land-use soil-cover curve for the RothC/HSOC cover factor.
#'
#' @description
#' Monthly vegetated soil-cover fraction (0 bare, 1 fully covered) by land-use
#' class, driving the plant-cover term of the RothC and HSOC decomposition
#' modifier (\code{\link{soc_rate_modifier_rothc}}, where the cover factor is
#' \code{0.6 + 0.4 * (1 - soil_cover)}: covered soil decomposes more slowly than
#' bare soil). \code{\link{build_carbon_balance}} attaches these values to each
#' cell-month before reducing the monthly climate drivers to an annual modifier,
#' so cropland (a seasonal crop canopy with a bare fallow period) mineralizes
#' soil carbon differently from grassland and natural land (perennial cover).
#' The curve is keyed on the signed month offset from the cell-year's warmest
#' (peak-canopy) month rather than the calendar month, so the same generic
#' curve aligns to the growing season in either hemisphere from the temperature
#' seasonality alone.
#'
#' For cropland the fractions follow the FAO-56 crop growth-stage canopy
#' development of a generic 150-day annual field crop (the FAO-56 maize-grain
#' template, 30/40/50/30 days for the initial, development, mid-season and
#' late-season stages): a low establishment cover during the initial stage
#' (about 10 percent ground cover), rising through the development stage to an
#' effective full canopy at mid-season (the peak, offset 0), then declining
#' through late-season senescence, with the remaining fallow/off-season months
#' at a low bare-soil cover. Woody cropland, grassland and natural land carry a
#' sustained high perennial cover in every month (no bare fallow period),
#' following the RothC convention that permanent vegetation is treated as
#' covered year-round.
#'
#' @format A tibble with columns:
#' \describe{
#'   \item{land_use}{Land-use class: \code{"cropland"},
#'     \code{"woody_cropland"}, \code{"grassland"} or \code{"natural"}
#'     (matched case-insensitively; a class absent from the table, such as
#'     \code{"urban"}, is treated as bare soil).}
#'   \item{months_from_peak}{Signed month offset from the warmest month of the
#'     cell-year (integer \code{-5} to \code{6}; \code{0} is the peak-canopy
#'     mid-season month).}
#'   \item{soil_cover}{Vegetated soil-cover fraction for that class and month
#'     offset (0 bare, 1 fully covered).}
#' }
#'
#' @source Crop canopy development stages and their durations follow the FAO-56
#'   crop coefficient framework: Allen, R. G., Pereira, L. S., Raes, D. &
#'   Smith, M. (1998). *Crop evapotranspiration: Guidelines for computing crop
#'   water requirements* (FAO Irrigation and Drainage Paper 56). Food and
#'   Agriculture Organization of the United Nations, Rome (Chapter 6 and Table
#'   11: initial stage to about 10 percent ground cover, development to
#'   effective full cover, full canopy at mid-season, senescence in
#'   late-season; generic 150-day annual-crop template). The binary
#'   covered-versus-bare cover convention it feeds is that of the RothC model:
#'   Coleman, K. & Jenkinson, D. S. (1996). RothC-26.3: a model for the
#'   turnover of carbon in soil. \doi{10.1007/978-3-642-61094-3_17} (the soil
#'   cover rate-modifying factor slows decomposition when growing plants are
#'   present). The perennial grassland/natural cover and the fallow-period
#'   bare-soil value are generic modelling assumptions, not a per-crop
#'   observational survey.
#'
#' @examples
#' soc_soil_cover_curve
"soc_soil_cover_curve"

#' Humification fraction by carbon input type.
#'
#' @description
#' Per-input-type fraction of soil carbon input that is stabilised
#' directly into humus (rather than entering the labile, fresh pool).
#' The HSOC turnover model takes a scalar humification fraction; this
#' table supplies the type-specific values so a carbon-input builder can
#' compute a carbon-weighted effective humification fraction per
#' cell-year before running the SOC model. Other models (RothC, ICBM,
#' AMG, Century) use their native carbon partition and ignore this table;
#' AMG instead uses \code{amg_h_by_input_type}. Values are transcribed
#' from the biomass coefficient table of an earlier regional historical
#' reconstruction, its \code{Residue_humified_kgC_kgC} column (manure and
#' roots from the corresponding manure and \code{Root_humified_kgC_kgC}
#' entries).
#'
#' @format A tibble with columns:
#' \describe{
#'   \item{input_type}{Canonical carbon input type:
#'     \code{"crop_residue"}, \code{"root"}, \code{"weed"},
#'     \code{"woody_residue"}, \code{"manure"}, \code{"excreta"},
#'     \code{"urban"}, \code{"urban_compost"}, \code{"compost"},
#'     \code{"green_manure"}.}
#'   \item{humified_fraction}{Fraction of input carbon stabilised
#'     directly into humus (kg humified carbon per kg carbon input).}
#'   \item{description}{Human-readable description of the input type and
#'     its provenance in the source coefficient table.}
#' }
#'
#' @source Biomass coefficient set of an earlier regional historical
#'   reconstruction (its \code{Residue_humified_kgC_kgC} and
#'   \code{Root_humified_kgC_kgC} columns), itself compiled from soil
#'   organic carbon turnover and litter humification studies including
#'   Andren, O. & Katterer, T. (1997).
#'   \doi{10.1890/1051-0761(1997)007[1226:ITICBM]2.0.CO;2}; Katterer, T.,
#'   Bolinder, M. A., Andren, O., Kirchmann, H. & Menichetti, L. (2011).
#'   Roots contribute more to refractory soil organic matter than above-
#'   ground crop residues, as revealed by a long-term field experiment.
#'   *Agriculture, Ecosystems & Environment*, 141(1-2), 184-192.
#'   \doi{10.1016/j.agee.2011.02.029}.
#'
#' @examples
#' residue_humification
"residue_humification"

#' Disaggregated direct soil N2O emission factors by climate and irrigation.
#'
#' @description
#' Direct nitrous-oxide emission factors (fraction of applied nitrogen
#' emitted as N2O-N) disaggregated by climate zone and irrigation type.
#' Atlantic strata use the IPCC Tier 1 default of 0.01 (row
#' \code{irrig_type == "Tier_1"}); Mediterranean strata use the
#' Cayuela et al. (2017) meta-analytic factors that resolve the strong
#' effect of water management on N2O. Atlantic non-flooded irrigation
#' rows carry a missing factor because Atlantic strata are routed to the
#' \code{"Tier_1"} factor; the Atlantic flooded row keeps its own value.
#'
#' @format A tibble with columns:
#' \describe{
#'   \item{irrig_type}{Irrigation / management stratum: one of
#'     \code{"Tier_1"}, \code{"Rainfed"}, \code{"Traditional"},
#'     \code{"Drip"}, \code{"Sprinkler"}, \code{"Flooded"},
#'     \code{"Med_average"}.}
#'   \item{climate}{Climate zone: \code{"MED"} (Mediterranean) or
#'     \code{"ATL"} (Atlantic).}
#'   \item{ef}{Direct N2O emission factor (kg N2O-N per kg applied N);
#'     \code{NA} for Atlantic non-flooded irrigation strata.}
#' }
#'
#' @source Cayuela, M. L., Aguilera, E., Sanz-Cobena, A., Adams, D. C.,
#'   Abalos, D., Barton, L., Ryals, R., Silver, W. L., Alfaro, M. A.,
#'   Pappa, V. A., Smith, P., Garnier, J., Billen, G., Bouwman, L.,
#'   Bondeau, A. & Lassaletta, L. (2017). Direct nitrous oxide emissions
#'   in Mediterranean climate cropping systems: emission factors based on
#'   a meta-analysis of available measurement data. *Agriculture,
#'   Ecosystems & Environment*, 238, 25-35.
#'   \doi{10.1016/j.agee.2016.10.006}. Precursor Mediterranean N2O
#'   review: Aguilera, E., Lassaletta, L., Sanz-Cobena, A., Garnier, J.
#'   & Vallejo, A. (2013). The potential of organic fertilizers and water
#'   management to reduce N2O emissions in Mediterranean climate cropping
#'   systems. A review. *Agriculture, Ecosystems & Environment*, 164,
#'   32-52. \doi{10.1016/j.agee.2012.09.006}. Atlantic Tier 1 default:
#'   IPCC (2019), 2019 Refinement to the 2006 IPCC Guidelines for
#'   National Greenhouse Gas Inventories, Vol. 4, Chapter 11.
#'
#' @examples
#' n2o_efs_disaggregated
"n2o_efs_disaggregated"

#' Fertiliser-type modifying factors for direct soil N2O.
#'
#' @description
#' Multiplicative modifying factors applied to the disaggregated direct
#' N2O emission factor by fertiliser type and climate zone. They scale
#' the climate-by-irrigation emission factor up or down according to the
#' nitrogen source. Mediterranean factors follow the Cayuela et al.
#' (2017) meta-analysis for synthetic, solid and liquid sources and the
#' IPCC (2019) dry-area values for excreta; Atlantic factors follow the
#' IPCC (2019) wet-area values. Mediterranean solid-organic pathways
#' (recycled organic fertilisers, soil organic matter, and
#' human-population N) carry a modifying factor of \code{0} rather than
#' \code{NA}.
#'
#' @format A tibble with columns:
#' \describe{
#'   \item{fert_type}{Nitrogen source: one of \code{"Synthetic"},
#'     \code{"Solid"}, \code{"Liquid"}, \code{"Recycling"},
#'     \code{"Excreta_cattle_monog"}, \code{"Excreta_other"},
#'     \code{"SOM"}, \code{"Human"} (the human-population N term,
#'     keyed \code{"Urban"} before it was renamed; the former key is still
#'     read, with a deprecation warning).}
#'   \item{climate}{Climate zone: \code{"MED"} or \code{"ATL"}.}
#'   \item{mf}{Multiplicative modifying factor on the N2O emission
#'     factor (\code{0} for Mediterranean solid-organic streams:
#'     \code{"Recycling"}, \code{"SOM"}, and \code{"Human"}).}
#'   \item{source}{Provenance note transcribed from the coefficient
#'     workbook (Cayuela et al. 2017 or IPCC 2019).}
#' }
#'
#' @source Cayuela, M. L. et al. (2017). Direct nitrous oxide emissions
#'   in Mediterranean climate cropping systems. *Agriculture, Ecosystems
#'   & Environment*, 238, 25-35. \doi{10.1016/j.agee.2016.10.006}. IPCC
#'   (2019), 2019 Refinement to the 2006 IPCC Guidelines for National
#'   Greenhouse Gas Inventories, Vol. 4, Chapter 11.
#'
#' @examples
#' fertiliser_n2o_modifiers
"fertiliser_n2o_modifiers"

#' Meisinger and Randall topsoil denitrification share matrix.
#'
#' @description
#' Fraction of nitrogen surplus lost through topsoil denitrification, as
#' a function of fertiliser category, soil organic matter content,
#' drainage class and climate. The full matrix is keyed by fertiliser
#' category (synthetic versus manure), tillage regime, soil organic
#' matter class, climate category and drainage class. Where drainage is
#' \code{"None"} (waterlogged), the entire surplus is denitrified
#' (share 1.00).
#'
#' @format A tibble with columns:
#' \describe{
#'   \item{fert_cat}{Fertiliser category: \code{"Synthetic"} or
#'     \code{"Manure"}.}
#'   \item{tillage}{Tillage regime: \code{"Tillage"},
#'     \code{"No_tillage"} or \code{"Not_specified"} (manure).}
#'   \item{som_content}{Soil organic matter class: \code{"Low"},
#'     \code{"Medium"} or \code{"High"}.}
#'   \item{climate_cat}{Climate category label used in the source
#'     matrix: \code{"Semiarid"} or \code{"Humid"}.}
#'   \item{drainage_rate}{Drainage class: \code{"Very_high"},
#'     \code{"High"}, \code{"Medium"}, \code{"Low"}, \code{"Very_low"}
#'     or \code{"None"}.}
#'   \item{denit_share}{Fraction of nitrogen surplus denitrified in the
#'     topsoil.}
#'   \item{climate}{Climate zone the row applies to: \code{"MED"} or
#'     \code{"ATL"}.}
#' }
#'
#' @source Meisinger, J. J. & Randall, G. W. (1991). Estimating nitrogen
#'   budgets for soil-crop systems. In R. F. Follett, D. R. Keeney & R.
#'   M. Cruse (Eds.), *Managing Nitrogen for Groundwater Quality and Farm
#'   Profitability* (pp. 85-124). Soil Science Society of America.
#'   \doi{10.2136/1991.managingnitrogen.c5}. Values transcribed from the
#'   nitrogen coefficient workbook of an earlier regional historical
#'   reconstruction.
#'
#' @examples
#' meisinger_denitrification
"meisinger_denitrification"

#' Drainage-class bins keyed on annual soil drainage.
#'
#' @description
#' Half-open bins that map an annual soil drainage flux (mm) to a
#' drainage class. A drainage value \code{s} is assigned to the class
#' whose interval satisfies \code{s_min < s <= s_max}. The classes key the
#' Meisinger denitrification matrix and the subsoil NO3 reduction table.
#'
#' @format A tibble with columns:
#' \describe{
#'   \item{drainage_rate}{Drainage class: \code{"Very_high"},
#'     \code{"High"}, \code{"Medium"}, \code{"Low"}, \code{"Very_low"}
#'     or \code{"None"}.}
#'   \item{s_min}{Lower bound of the drainage flux interval (mm).}
#'   \item{s_max}{Upper bound of the drainage flux interval (mm).}
#' }
#'
#' @source Nitrogen coefficient workbook of an earlier regional historical
#'   reconstruction, companion to the Meisinger & Randall (1991)
#'   denitrification matrix.
#'   \doi{10.2136/1991.managingnitrogen.c5}.
#'
#' @examples
#' drainage_ranges
"drainage_ranges"

#' Subsoil nitrate reduction shares by source, climate and irrigation.
#'
#' @description
#' Fraction of leaching nitrate reduced (denitrified) in the subsoil
#' below the rooting zone, by nitrogen source, climate zone and
#' irrigation category. Applied after topsoil denitrification to compute
#' the nitrate that reaches groundwater.
#'
#' @format A tibble with columns:
#' \describe{
#'   \item{fert_type}{Nitrogen source: one of \code{"Synthetic"},
#'     \code{"SOM"}, \code{"Deposition"}, \code{"Solid"},
#'     \code{"Excreta_cattle_monog"}, \code{"Excreta_other"},
#'     \code{"Liquid"}, \code{"Human"}, \code{"BNF"}. \code{"Human"} was
#'     keyed \code{"Urban"} before it was renamed; the former key is still
#'     read, with a deprecation warning.}
#'   \item{climate}{Climate zone: \code{"MED"} or \code{"ATL"}.}
#'   \item{irrig_cat}{Irrigation category: \code{"Rainfed"} or
#'     \code{"Irrigated"}.}
#'   \item{no3_red}{Fraction of leaching nitrate reduced in the subsoil.}
#' }
#'
#' @source Nitrogen coefficient workbook of an earlier regional historical
#'   reconstruction, parameterised from Mediterranean and Atlantic subsoil
#'   denitrification literature consistent with the IPCC (2019) indirect
#'   N2O framework.
#'
#' @examples
#' subsoil_no3_reduction
"subsoil_no3_reduction"

#' MANNER process-based ammonia-volatilisation factors.
#'
#' @description
#' Long-form lookup of the discrete factor tables of the MANNER ammonia
#' volatilisation model. Each row gives one factor, identified by its
#' table (\code{category}), the lookup key (\code{key}) and, where the
#' table is two-dimensional, a second key (\code{sub_key}). The tables
#' are: the per-fertiliser maximum ammonia-loss ceiling
#' (\code{max_nh3}); the soil-pH factor for synthetic fertiliser
#' (\code{ph}, sub-keyed by pH band); the incorporation / land-use factor
#' (\code{incorporation}); the manure application-technique factor
#' (\code{technique}); the wind-speed factor (\code{windspeed}); and the
#' combined rainfall-by-wetness factor (\code{rainfall_wet}). Continuous
#' fertiliser-rate, temperature and rainfall response surfaces are
#' computed in the MANNER function and are not part of this table.
#'
#' @format A tibble with columns:
#' \describe{
#'   \item{category}{Factor table: one of \code{"max_nh3"}, \code{"ph"},
#'     \code{"incorporation"}, \code{"technique"}, \code{"windspeed"},
#'     \code{"rainfall_wet"}.}
#'   \item{key}{Primary lookup key (fertiliser, technique, wind-speed
#'     class, or rainfall-wetness class).}
#'   \item{sub_key}{Secondary lookup key (pH band for the \code{ph}
#'     table); \code{NA} for one-dimensional tables.}
#'   \item{factor}{Numeric multiplicative factor.}
#' }
#'
#' @source Nicholson, F. A., Bhogal, A., Chadwick, D., Gill, E., Gooday,
#'   R. D., Lord, E., Misselbrook, T., Rollett, A. J., Sagoo, E., Smith,
#'   K. A., Thorman, R. E., Williams, J. R. & Chambers, B. J. (2013). An
#'   enhanced software tool to support better use of manure nutrients:
#'   MANNER-NPK. *Soil Use and Management*, 29(4), 473-484.
#'   \doi{10.1111/sum.12078}. Underlying mass-flow ammonia framework:
#'   Webb, J. & Misselbrook, T. H. (2004). A mass-flow model of ammonia
#'   emissions from UK livestock production. *Atmospheric Environment*,
#'   38(14), 2163-2176. \doi{10.1016/j.atmosenv.2004.01.023}. Values
#'   transcribed from the MANNER implementation of an earlier regional
#'   historical reconstruction.
#'
#' @examples
#' manner_params
"manner_params"

#' Nitrogen leaching-attenuation and indirect-N2O constants.
#'
#' @description
#' Scalar constants for the nitrogen-loss cascade: the input C:N leaching
#' attenuation parameters (\code{a_cn_*}), the IPCC indirect-emission
#' factors and the constants of the nitrate transport factors of
#' [calculate_n_leaching()]. The C:N attenuation reduces nitrate leaching for
#' carbon-rich, low-availability inputs; the indirect factors convert
#' volatilised ammonia and leached nitrate into indirect N2O and set the
#' ammonia-volatilisation fractions. \code{swat_anion_exclusion} is the
#' SWAT anion-exclusion fraction of porosity; \code{beusen_*} and
#' \code{molar_gas_constant} give the Arrhenius temperature effect on
#' root-zone denitrification of the IMAGE-GNM method, and
#' \code{image_gnm_*} its root-zone depth, the bounds its authors' model
#' code places on the residence time and the temperature effect, the total
#' runoff below which it moves no water through the root zone, the
#' calibration factor of its surface runoff nitrogen and the four constants
#' of its erosion slope factor. \code{water_flux_floor_mm} is the lowest
#' drainage or total runoff accepted as a float residue of zero, shared by
#' the Meisinger and IMAGE-GNM checks of [calculate_n_leaching()].
#' \code{som_soc_factor_pribyl} and \code{som_soc_factor_conventional}
#' convert soil organic carbon to soil organic matter, and
#' \code{root_depth_topsoil_cm} gives the HWSD v1.2 topsoil root-zone
#' depth option for the Meisinger transport method.
#'
#' @format A tibble with columns:
#' \describe{
#'   \item{constant}{Constant name: \code{"a_cn_min_cn"},
#'     \code{"a_cn_span"}, \code{"a_cn_span_other"}, \code{"a_cn_max"},
#'     \code{"ef5_no3_to_n2o"}, \code{"ef4_nh3_to_n2o_atl"},
#'     \code{"nh3_frac_synthetic"}, \code{"nh3_frac_organic"},
#'     \code{"swat_anion_exclusion"}, \code{"beusen_arrhenius_factor"},
#'     \code{"beusen_activation_energy"}, \code{"molar_gas_constant"},
#'     \code{"image_gnm_tawc_depth_m"},
#'     \code{"image_gnm_crop_max_residence_yr"},
#'     \code{"image_gnm_no_drainage_residence_yr"},
#'     \code{"image_gnm_max_temperature_effect"},
#'     \code{"image_gnm_min_runoff_mm"}, \code{"water_flux_floor_mm"},
#'     \code{"image_gnm_runoff_calibration"},
#'     \code{"image_gnm_erosion_slope_offset"},
#'     \code{"image_gnm_erosion_slope_range"},
#'     \code{"image_gnm_erosion_slope_intercept"},
#'     \code{"image_gnm_erosion_slope_rate"},
#'     \code{"som_soc_factor_pribyl"},
#'     \code{"som_soc_factor_conventional"},
#'     \code{"root_depth_topsoil_cm"}.}
#'   \item{value}{Numeric value of the constant.}
#'   \item{description}{Human-readable description of the constant.}
#' }
#'
#' @source C:N attenuation parameters from the nitrogen pipeline of an
#'   earlier regional historical reconstruction. Indirect emission factors
#'   and ammonia
#'   volatilisation fractions: IPCC (2019), 2019 Refinement to the 2006
#'   IPCC Guidelines for National Greenhouse Gas Inventories, Vol. 4,
#'   Chapter 11 (EF5 = 0.011 for nitrate leaching to N2O; EF4 = 0.014 for
#'   Atlantic, i.e. wet-climate, ammonia to N2O, p. 11.26; NH3
#'   volatilisation fractions 0.11 synthetic and 0.21 organic, Table 11.3).
#'   Anion exclusion 0.5: the ANION_EXCL default of the SWAT Input/Output
#'   File Documentation, Version 2012, ch. 22, p. 304, as used in Neitsch et
#'   al. (2011), SWAT 2009 Theoretical Documentation, TR-406, eqs. 4:2.1.2 to
#'   4:2.1.8. Arrhenius factor 7.94e12, activation energy 74,830 J/mol and
#'   gas constant 8.3144 J/(mol K): Beusen et al. (2015), Geosci. Model Dev.
#'   8:4045-4067, doi:10.5194/gmd-8-4045-2015, eqs. 12-13, p. 4052. The
#'   1 m depth of the total available water capacity: the same paper, eq. 14,
#'   p. 4052 (the top 1 m "or less if thinner"; WHEP has no soil-thickness
#'   layer, so the full 1 m is used). The cropland residence time of at most
#'   1 year, the 100-year residence time without excess water and the bound
#'   of 1 on the temperature effect: the authors' IMAGE-GNM model code
#'   published with the paper, \code{n_soil_denitrification.py} (in
#'   \code{N_model/trunk/tools/}), lines 377-378, 179-182 and 97. The
#'   3 mm/yr total runoff below which no water moves through the root zone:
#'   the same file, lines 341-344, with \code{minimal_soil_infiltration =
#'   3.0} (mm/yr) in \code{parameters_history_100.ini}, lines 203-204; the
#'   same threshold sets dry grassland and natural surpluses aside as
#'   inactive N in \code{n_nowater.py}, lines 31-46. The water-flux floor of
#'   -0.1 mm is assumed, unverified: the lower edge of the None bin of
#'   [drainage_ranges], with no source recorded for that edge. The
#'   surface runoff calibration factor 0.3: the same paper, \code{f_cal} of
#'   eq. 9, p. 4052, and \code{C_sro,N} of Table 3, p. 4056. The erosion
#'   slope factor \code{a + b / (1 + exp(c - d S / 1000))} with
#'   \code{a = -1.5}, \code{b = 17}, \code{c = 2.3} and \code{d = 6.1}: the
#'   authors' code, \code{n_erosion.py}, line 50, for the soil loss of
#'   Cerdan et al. (2010) the paper cites on p. 4052. SOM-to-SOC conversion
#'   factors 2 and 1.724: Pribyl, D. W. (2010), *Geoderma*, 156, 75-83,
#'   \doi{10.1016/j.geoderma.2010.02.003}; Minasny et al. (2020), *Geoderma
#'   Regional*, 22, e00306, p. 4. Topsoil root-zone depth 30 cm: HWSD v1.2
#'   topsoil layer (0-30 cm; FAO/IIASA/ISRIC/ISSCAS/JRC 2012).
#'
#' @examples
#' n_attenuation_constants
"n_attenuation_constants"

#' IMAGE-GNM soil denitrification and land-use leaching factors.
#'
#' @description
#' The class factors of IMAGE-GNM's root-zone leaching fraction (Beusen et
#' al. 2015, eq. 11, p. 4052),
#' \code{f_leach = [1 - min(f_climate + f_text + f_drain + f_soc, 1)]
#' f_landuse}, read by [calculate_n_leaching()] with
#' \code{method = "image_gnm"}: the denitrification fractions for soil
#' texture (\code{f_text}), soil drainage (\code{f_drain}) and soil organic
#' carbon content (\code{f_soc}) of Table 2 (p. 4053), and the land-use
#' factor \code{f_landuse} (p. 4052). Table 2 is transcribed as printed. Its
#' drainage column names five classes; the FAO classes it does not name,
#' well drained and somewhat excessively drained, take 0 from the authors'
#' model code, which books every well-drained class at 0. The organic-carbon
#' classes are half-open, \code{soc_min_pct <= SOC < soc_max_pct}, as in the
#' authors' class code; the table gives no numeric bound for its Organic
#' class, which here starts where the 6-50% class ends, and both take 0.3.
#'
#' @format A tibble with columns:
#' \describe{
#'   \item{factor}{Which factor the row gives: \code{"texture"},
#'     \code{"drainage"}, \code{"soc"} or \code{"land_use"}.}
#'   \item{class}{The class key [calculate_n_leaching()] matches:
#'     texture \code{"coarse"}, \code{"medium"}, \code{"fine"},
#'     \code{"very_fine"}, \code{"organic"}; drainage
#'     \code{"excessively_drained"}, \code{"somewhat_excessively_drained"},
#'     \code{"well_drained"}, \code{"moderately_well_drained"},
#'     \code{"imperfectly_drained"}, \code{"poorly_drained"},
#'     \code{"very_poorly_drained"}; organic carbon \code{"below_1_pct"},
#'     \code{"1_to_3_pct"}, \code{"3_to_6_pct"}, \code{"6_to_50_pct"},
#'     \code{"organic"}; land use \code{"Cropland"}, \code{"Grassland"},
#'     \code{"Natural"}.}
#'   \item{label}{The class as the source prints it (\code{NA} for the two
#'     drainage classes taken from the authors' code).}
#'   \item{soc_min_pct, soc_max_pct}{Bounds of an organic-carbon class, %
#'     by weight (\code{NA} on other rows).}
#'   \item{value}{The factor (dimensionless).}
#'   \item{source}{Locator of the value.}
#' }
#'
#' @source Beusen, A. H. W., Van Beek, L. P. H., Bouwman, A. F. et al.
#'   (2015). Coupling global models for hydrology and nutrient loading to
#'   simulate nitrogen and phosphorus retention in surface water -
#'   description of IMAGE-GNM and analysis of performance. Geosci. Model
#'   Dev. 8, 4045-4067. \doi{10.5194/gmd-8-4045-2015}. Table 2 (p. 4053,
#'   after Van Drecht et al. 2003) for \code{f_text}, \code{f_drain} and
#'   \code{f_soc}; p. 4052 for \code{f_landuse} (1 for arable land, 0.36
#'   for grassland and natural vegetation, citing Keuskamp, J. A., Van
#'   Drecht, G. & Bouwman, A. F. 2012, Environ. Pollut. 165, 67-76,
#'   \doi{10.1016/j.envpol.2012.02.008}). The well-drained and somewhat
#'   excessively drained classes: the authors' model code published with the
#'   paper, \code{n_soil_denitrification.py} (in
#'   \code{N_model/trunk/tools/}), \code{fr_Ndenitrification_drainage()},
#'   lines 163-165.
#'
#' @examples
#' image_gnm_leaching_factors
"image_gnm_leaching_factors"

#' IMAGE-GNM surface runoff and erosion factors.
#'
#' @description
#' The factors of IMAGE-GNM's surface runoff nitrogen (Beusen et al. 2015,
#' eqs. 8-9, p. 4052), read by [calculate_n_leaching()] with
#' \code{method = "image_gnm"}:
#'
#' - \code{runoff_land_use}: \code{f_qsro(landuse)} of eq. 3 (p. 4049),
#'   the land-use factor of the surface runoff fraction, as listed with
#'   its standard values in Table 3 (p. 4056).
#' - \code{erosion_texture}: the texture factor of the erodibility, from
#'   the authors' \code{fix_input/texture_erosion.vat}.
#' - \code{soil_loss}: the soil loss per km2 and year per unit erodibility
#'   of each land use, from the authors' parameter file. The paper prints
#'   only the European means these were calibrated to (360, 40 and 15 t
#'   per km2 for arable land, grassland and natural vegetation, p. 4052).
#' - \code{erosion_cn}: the C:N ratio of eroded soil (p. 4052).
#'
#' The paper sets the soil loss of peat soils equal to that of fine
#' texture (p. 4052); the authors' table gives peat 0.5 and fine 1.5, and
#' the table, the one their results came from, is used.
#'
#' @format A tibble with columns:
#' \describe{
#'   \item{factor}{\code{"runoff_land_use"}, \code{"erosion_texture"},
#'     \code{"soil_loss"} or \code{"erosion_cn"}.}
#'   \item{class}{Land use \code{"Cropland"}, \code{"Grassland"} or
#'     \code{"Natural"}, or the texture classes of
#'     [image_gnm_leaching_factors] (\code{"coarse"}, \code{"medium"},
#'     \code{"fine"}, \code{"very_fine"}, \code{"organic"}).}
#'   \item{value}{The factor.}
#'   \item{unit}{Its unit.}
#'   \item{source}{Locator of the value.}
#' }
#'
#' @source Beusen, A. H. W., Van Beek, L. P. H., Bouwman, A. F. et al.
#'   (2015). Coupling global models for hydrology and nutrient loading to
#'   simulate nitrogen and phosphorus retention in surface water -
#'   description of IMAGE-GNM and analysis of performance. Geosci. Model
#'   Dev. 8, 4045-4067. \doi{10.5194/gmd-8-4045-2015}. Table 3 (p. 4056)
#'   for \code{runoff_land_use} and p. 4052 for \code{erosion_cn}. The
#'   authors' model code and inputs published with the paper,
#'   \doi{10.5194/gmd-8-4045-2015-supplement}:
#'   \code{N_model/trunk/tools/parameters_history_100.ini} lines 112-121 and
#'   213-215, and \code{fix_input/texture_erosion.vat}.
#'
#' @examples
#' image_gnm_runoff_factors
"image_gnm_runoff_factors"

#' IPCC 2019 Tier 1 soil nitrogen emission and leaching factors.
#'
#' @description
#' IPCC 2019 Refinement Tier 1 default factors for managed soils: direct N2O
#' emission factors for N inputs (EF1), flooded rice (EF1FR) and urine and
#' dung deposited by grazing animals (EF3PRP), the indirect N2O factors for
#' volatilisation and redeposition (EF4) and for leaching and runoff (EF5),
#' and the leaching fraction FracLEACH-(H). Many are given as an aggregated
#' value and as wet and dry climate values. A climate is wet if annual
#' precipitation / potential evapotranspiration (PET) is greater than 1 in
#' temperate and boreal climates, or annual precipitation is greater than
#' 1000 mm in tropical climates (Table 11.1, footnote 4); otherwise it is
#' dry.
#'
#' @format A tibble with columns:
#' \describe{
#'   \item{parameter}{IPCC parameter name: \code{"EF1"}, \code{"EF1FR"},
#'     \code{"EF3PRP_CPP"}, \code{"EF3PRP_SO"}, \code{"EF4"}, \code{"EF5"}
#'     or \code{"FracLEACH_H"}.}
#'   \item{disaggregation}{Climate or water-management stratum the value
#'     applies to, e.g. \code{"aggregated"}, \code{"wet"}, \code{"dry"}.}
#'   \item{value}{The factor.}
#'   \item{unit}{Unit of the factor.}
#'   \item{source}{Locator of the value in the IPCC 2019 Refinement.}
#' }
#'
#' @source IPCC (2019), 2019 Refinement to the 2006 IPCC Guidelines for
#'   National Greenhouse Gas Inventories, Vol. 4, Chapter 11: Table 11.1
#'   (Updated) p. 11.13; Table 11.3 (Updated) p. 11.26; Section 11.2.2.2
#'   p. 11.25.
#'
#' @examples
#' ipcc_2019_soil_n_ef
"ipcc_2019_soil_n_ef"

#' FAO-56 maximum effective rooting depth by production item.
#'
#' @description
#' Ranges of maximum effective rooting depth Zr as printed in FAO-56
#' Table 22 (Allen, Pereira, Raes & Smith 1998, FAO Irrigation and Drainage
#' Paper 56, Chapter 8), mapped to WHEP production items. Footnote 1 of the
#' table says that smaller values may be used for irrigation scheduling and
#' larger ones for modelling soil water stress or rainfed conditions. Items
#' without a row of their own in the table carry a stated proxy
#' (`method_root_depth` `"proxy"`), and non-crop items (processed, animal,
#' aggregate or non-plant products) have missing depths.
#'
#' @format A tibble with columns:
#' \describe{
#'   \item{item_prod_code}{Production item code, as in [items_prod_full].}
#'   \item{fao56_crop}{FAO-56 Table 22 crop name(s) the item maps to,
#'     separated by `"; "` when several rows are used; missing for non-crop
#'     items.}
#'   \item{depth_min_m}{Lower end of the Table 22 range, in metres; missing
#'     for non-crop items.}
#'   \item{depth_max_m}{Upper end of the Table 22 range, in metres; missing
#'     for non-crop items.}
#'   \item{method_root_depth}{How the item maps to Table 22:
#'     `"direct"` (one table row), `"direct_multi"` (several table rows),
#'     `"proxy"` (a stated substitute crop) or `"none"` (no root depth
#'     applies).}
#'   \item{rationale}{Why a proxy was chosen, or why no depth applies;
#'     missing for some direct matches.}
#'   \item{source}{Locator of the value in FAO-56 (Chapter 8, Table 22 and
#'     the section(s) of the table); missing when no depth applies.}
#' }
#'
#' @source Allen, R. G., Pereira, L. S., Raes, D. & Smith, M. (1998). *Crop
#'   evapotranspiration: Guidelines for computing crop water requirements*.
#'   FAO Irrigation and Drainage Paper 56, Chapter 8, Table 22.
#'   <https://www.fao.org/4/x0490e/x0490e0e.htm>.
#'
#' @examples
#' fao56_root_depth
"fao56_root_depth"

#' Historical human-population nitrogen applied to agriculture.
#'
#' @description
#' National-total nitrogen from a population's municipal solid waste, sewage
#' sludge and human excreta actually applied to agricultural land, at
#' benchmark years: the Spanish series taken as reference. It calibrates the
#' per-capita rates [human_kgn_cap_total_reference] and
#' [human_kgn_cap_reference] that [build_human_n()] applies everywhere, as a
#' documented placeholder (see that function's Details) rather than a
#' globally calibrated estimate.
#'
#' `urban_n_reference` is the deprecated former name of this table, kept for
#' one release. It holds the same rows, with `human_n_gg` under its former
#' name `urban_n_gg`.
#'
#' @format A tibble with columns:
#' \describe{
#'   \item{area_code}{Numeric FAOSTAT area code, as everywhere else in this
#'     package; currently a single national series. The vendored CSV records
#'     an ISO3 string and it is resolved to a code through
#'     [polity_area_crosswalk] at build time, so this series joins to
#'     area-keyed tables without a hand conversion. It held the string itself
#'     until 0.3.0.9000, which made it the one column named \code{area_code}
#'     in this package that was not one (whep#401). Keep using it to join;
#'     it is an aggregation key, not the territory's identity.}
#'   \item{polity_code}{The polity the row's territory IS: the identifier
#'     every place in WHEP that names a territory is meant to carry
#'     (whep#458). Resolved at build time against the polity active in that
#'     benchmark year, so a series spanning a succession would carry more than
#'     one code. Added alongside \code{area_code} rather than replacing it
#'     (whep#495), so callers keying on the numeric are unaffected.}
#'   \item{year}{Benchmark calendar year.}
#'   \item{human_n_gg}{National-total human-population nitrogen applied to
#'     agriculture (Gg N/year).}
#' }
#'
#' @source Aguilera, E. (WHEP project team). Own estimation from unpublished
#'   project data (no public DOI): workbook \code{Urban_waste.xlsx}, sheet
#'   \code{UrbanN}, and its update \code{UrbanN_update.csv}.
#'
#' @examples
#' human_n_reference
"human_n_reference"

#' @rdname human_n_reference
#' @format NULL
"urban_n_reference"

#' Human-population nitrogen rate per urban inhabitant.
#'
#' @description
#' The calibration nitrogen per URBAN inhabitant,
#' \code{human_n_reference$human_n_gg * 1e6} over the calibration country's
#' urban population, at each [human_n_reference] benchmark year a verified
#' rate could be computed for. It is the rate [build_human_n()] applies under
#' `population_basis = "urban"`. See \code{data-raw/build_human_kgn_cap.R}
#' for the derivation: every [human_n_reference] benchmark year, including
#' 1860, 1900 and 1950, has its own verified denominator. Most rows use real
#' gridded HYDE baseline-scenario urban population (summed over the
#' calibration country's cell_polity footprint from
#' \code{whep::build_cell_polity()}); the 2018, 2020 and 2022 rows keep the
#' World Bank \code{SP.URB.TOTL} urban-population denominator instead,
#' because the local HYDE mirror used to build this table only extends
#' through 2017. Every row is real, verified data; not all rows share the
#' same source.
#'
#' `urban_kgn_cap_reference` is the deprecated former name of this table,
#' kept for one release. It holds the same rows, with `human_kgn_cap` under
#' its former name `urban_kgn_cap`.
#'
#' @format A tibble with columns:
#' \describe{
#'   \item{year}{Benchmark calendar year.}
#'   \item{human_kgn_cap}{Human-population nitrogen applied to agriculture per
#'     urban inhabitant (kg N per person per year).}
#' }
#'
#' @source Derived from [human_n_reference] and the calibration country's
#'   urban population: HYDE baseline-scenario gridded population (1860-2016
#'   rows) and World Bank indicator \code{SP.URB.TOTL} (2018-2022 rows); see
#'   \code{data-raw/build_human_kgn_cap.R}.
#'
#' @examples
#' human_kgn_cap_reference
"human_kgn_cap_reference"

#' @rdname human_kgn_cap_reference
#' @format NULL
"urban_kgn_cap_reference"

#' Human-population nitrogen rate per inhabitant.
#'
#' @description
#' The calibration nitrogen per inhabitant,
#' \code{human_n_reference$human_n_gg * 1e6 / calibration_population}, where
#' \code{calibration_population} is the calibration country's UN WPP 2024
#' total population. It is the rate [build_human_n()] applies under its
#' default `population_basis = "total"`, whose population level is the UN
#' WPP total ([build_total_population_grid()]), and the counterpart of
#' [human_kgn_cap_reference] (kg N per URBAN inhabitant). Pairing each
#' population with the rate on its own basis is what lets either basis
#' regenerate its calibration total; applying the per-urban-inhabitant rate
#' to a total population would scale the term by the inverse urban fraction
#' (global WPP total over HYDE urban population: 3.02 in 1960, 2.01 in 2010,
#' 1.91 in 2017).
#'
#' The series starts at 1950, the first year UN WPP covers, so the 1860 and
#' 1900 benchmarks of [human_n_reference] have no row here. The same
#' calibration series is applied as a global default under either basis; see
#' [build_human_n()].
#'
#' @format A tibble with columns:
#' \describe{
#'   \item{year}{Benchmark calendar year.}
#'   \item{human_kgn_cap}{Human-population nitrogen applied to agriculture per
#'     inhabitant (kg N per person per year).}
#'   \item{calibration_population}{The calibration country's total population
#'     that year (persons), the denominator, from [read_wpp_population()] with
#'     `by = "total"`.}
#' }
#'
#' @source Derived from [human_n_reference] and United Nations, Department of
#'   Economic and Social Affairs, Population Division (2024), World
#'   Population Prospects 2024, medium variant
#'   (\code{WPP2024_PopulationByAge5GroupSex_Medium.csv.gz}); see
#'   \code{data-raw/build_human_kgn_cap.R}.
#'
#' @examples
#' human_kgn_cap_total_reference
"human_kgn_cap_total_reference"

#' MANNER synthetic-fertiliser application-rate factor.
#'
#' @description
#' Multiplicative ammonia-volatilisation factor for synthetic fertiliser as a
#' function of the nitrogen application rate, keyed by fertiliser, soil type
#' (calcareous / non-calcareous) and application-rate bin (kg N/ha). Used by
#' [calculate_manner_nh3()]'s synthetic-fertiliser path. AN and CAN are 1 for
#' every soil type and rate bin; Urea follows the same rate-response curve on
#' both soil types; AS follows the Urea curve on calcareous soils and is 1 on
#' non-calcareous soils.
#'
#' @format A tibble with columns:
#' \describe{
#'   \item{fertiliser}{Synthetic fertiliser: \code{"Urea"}, \code{"AN"},
#'     \code{"CAN"} or \code{"AS"}.}
#'   \item{soil_type}{\code{"calcareous"} or \code{"non-calcareous"}.}
#'   \item{rate_bin}{Application-rate bin (kg N/ha): one of \code{"0-30"},
#'     \code{"30-60"}, \code{"60-90"}, \code{"90-120"}, \code{"120-150"},
#'     \code{"150-180"}, \code{"180-200"}, \code{">200"}.}
#'   \item{factor}{Numeric multiplicative rate factor.}
#' }
#'
#' @source WHEP project-internal coefficient workbook (not a public DOI):
#'   the MANNER implementation of an earlier regional historical
#'   reconstruction, synthetic-fertiliser factors.
#'
#' @examples
#' manner_rate_factor
"manner_rate_factor"

#' MANNER synthetic-fertiliser rainfall factor.
#'
#' @description
#' Multiplicative ammonia-volatilisation factor for synthetic fertiliser as a
#' function of soil pH class and the same rainfall/wetness classification
#' used by the organic-manure \code{rainfall_wet} table in
#' [manner_params]. Used by [calculate_manner_nh3()]'s synthetic-fertiliser
#' path. AN and CAN are 1 for every pH class and rainfall class; AS is 1 for
#' every \code{pH<7} row.
#'
#' @format A tibble with columns:
#' \describe{
#'   \item{fertiliser}{Synthetic fertiliser: \code{"Urea"}, \code{"AN"},
#'     \code{"CAN"} or \code{"AS"}.}
#'   \item{ph_class}{Soil pH class: \code{"pH<7"} or \code{"other pH"}.}
#'   \item{rainfall_class}{Combined rainfall-level/wetness class (e.g.
#'     \code{"noraindry"}, \code{"heavyrainwet"}), the same 9 classes as
#'     [manner_params]'s \code{rainfall_wet} table.}
#'   \item{factor}{Numeric multiplicative rainfall factor.}
#' }
#'
#' @source WHEP project-internal coefficient workbook (not a public DOI):
#'   the MANNER implementation of an earlier regional historical
#'   reconstruction, synthetic-fertiliser factors.
#'
#' @examples
#' manner_rain_factor
"manner_rain_factor"

#' MANNER organic-manure incorporation-delay factor.
#'
#' @description
#' Multiplicative ammonia-volatilisation factor for organic manure as a
#' function of the delay between surface application and soil incorporation,
#' by manure type. Used by [calculate_manner_nh3()]'s organic-manure path,
#' distinct from [manner_params]'s \code{incorporation} table (a land-use
#' factor reused by the synthetic-fertiliser path; see that dataset's
#' description). The delay bins are monotonically increasing; a supplied
#' delay is assigned to the first (shortest) bin whose \code{delay_hours} is
#' greater than or equal to it, and a missing or infinite delay maps to
#' \code{"No incorporation"} (factor 1, no volatilisation reduction).
#'
#' @format A tibble with columns:
#' \describe{
#'   \item{manure_type}{Organic manure type: \code{"cattle_slurry"},
#'     \code{"pig_slurry"}, \code{"FYM"} or \code{"poultry_manure"}.}
#'   \item{delay_bin}{Incorporation-delay bin label (e.g. \code{"<2 h"},
#'     \code{"6-12 days"}, \code{"No incorporation"}).}
#'   \item{delay_hours}{Upper bound of the delay bin in hours; \code{NA} for
#'     \code{"No incorporation"}.}
#'   \item{factor}{Numeric multiplicative incorporation factor.}
#' }
#'
#' @source WHEP project-internal coefficient workbook (not a public DOI):
#'   the MANNER implementation of an earlier regional historical
#'   reconstruction, manure factors.
#'
#' @examples
#' manner_incorporation_factor
"manner_incorporation_factor"

#' Gross-default technique/incorporation-delay blend for MANNER.
#'
#' @description
#' A deliberate, permanent gross-assumption default for
#' [calculate_manner_nh3()]'s \code{technique} and
#' \code{incorporation_delay_h} organic-manure drivers, for use where real
#' per-cell/per-era manure-application-technique survey data does not exist
#' (which is everywhere right now). Every row fixes
#' \code{technique = "Broadcast"}, matching the production MANNER run of the
#' earlier regional historical reconstruction this model is ported from
#' (which itself applies Broadcast nationally with no region/era
#' variation). The four rows blend
#' [manner_incorporation_factor]'s \code{delay_bin} categories in equal
#' shares: a quarter of applied nitrogen assumed never incorporated, a
#' quarter incorporated within 2 hours, a quarter within 12-24 hours, and a
#' quarter within 1-2 days. See [calculate_manner_nh3_default()]'s Details
#' for the full reasoning; this is not derived from a region/era survey.
#'
#' @format A tibble with columns:
#' \describe{
#'   \item{technique}{Manure application technique: always
#'     \code{"Broadcast"}.}
#'   \item{delay_bin}{Incorporation-delay bin label, one of
#'     [manner_incorporation_factor]'s \code{delay_bin} values:
#'     \code{"No incorporation"}, \code{"<2 h"}, \code{"12-24 h"} or
#'     \code{"1-2 days"}.}
#'   \item{incorporation_delay_h}{Hours between surface application and soil
#'     incorporation passed to [calculate_manner_nh3()]: \code{NA} for
#'     \code{"No incorporation"}, \code{2} for \code{"<2 h"}, \code{24} for
#'     \code{"12-24 h"} and \code{48} for \code{"1-2 days"}.}
#'   \item{share}{Fraction of applied nitrogen assumed to follow this
#'     incorporation-delay bin; the four shares sum to 1 (0.25 each).}
#' }
#'
#' @source Gross default assumption, not a region/era-specific survey; see
#'   [calculate_manner_nh3_default()]'s Details for the reasoning.
#'
#' @examples
#' manner_default_technique_mix
"manner_default_technique_mix"

#' Inorganic (mineral) nitrogen fraction of excreted manure by species.
#'
#' @description
#' Fraction of total excreted nitrogen that is in inorganic (ammoniacal) form
#' and therefore available for ammonia volatilisation, by livestock species
#' and manure stream (whole excreta, or after separation into a liquid and a
#' solid fraction). Used by [calculate_manner_nh3()]'s organic-manure path to
#' scale the realised emission factor down to the ammoniacal nitrogen actually
#' applied. The mapping from [calculate_manner_nh3()]'s \code{manure_type}
#' argument to this table's \code{species}/\code{manure_stream} keys
#' (\code{cattle_slurry}/\code{pig_slurry} to the \code{"Liquid"} stream,
#' \code{FYM} to Cattle \code{"Solid"}, \code{poultry_manure} to Poultry
#' \code{"Solid"}) is a documented modelling choice made when porting this
#' table, not a literal crosswalk from the source implementation; see
#' [calculate_manner_nh3()]'s Details.
#'
#' @format A tibble with columns:
#' \describe{
#'   \item{species}{Livestock species: \code{"Sheep"}, \code{"Goats"},
#'     \code{"Poultry"}, \code{"Cattle"}, \code{"Pigs"}, \code{"Horses"},
#'     \code{"Donkeys_mules"} or \code{"Rabbits"}.}
#'   \item{manure_stream}{Manure stream: \code{"Excreta"} (whole, unseparated
#'     excreta), \code{"Liquid"} or \code{"Solid"} (after mechanical
#'     separation); not every species has a \code{"Liquid"} row.}
#'   \item{inorganic_n_fraction}{Fraction of the stream's total nitrogen that
#'     is inorganic (ammoniacal).}
#'   \item{source}{Short author-year provenance string as cited in the
#'     source livestock coefficient workbook for that coefficient. These are
#'     secondary citations transcribed from that workbook, not independently
#'     DOI-verified full bibliographic entries.}
#' }
#'
#' @source WHEP project-internal coefficient workbook (not a public DOI):
#'   the livestock coefficient workbook of an earlier regional historical
#'   reconstruction, manure inorganic-nitrogen sheet. That sheet in turn
#'   cites: Van Soest, P.
#'   J. (1994); Nahm, K. H. (2003); Nahm, K. H. (2005); Smith, K. A. & Frost,
#'   J. P. (2000); Chambers, B. J. et al. (1999); Chambers, B. J. et al.
#'   (2000); Nicholson, F. A. et al. (1996); Canh, T. T. et al. (1997);
#'   Sommer, S. G. et al. (2004); Burton, C. H. & Turner, C. (2003);
#'   Martinez, J. & Burton, C. H. (2003); Rotz, C. A. (2004); Wheeler, E. F.
#'   et al. (2011); Gungor-Demirci, G. & Demirer, G. N. (2004); Lebas, F.
#'   (1975); Lebas, F. (2004). These secondary citations are transcribed as
#'   recorded in the workbook and have not been independently verified
#'   against the primary sources.
#'
#' @examples
#' manure_inorganic_n
"manure_inorganic_n"

#' IPCC 2006 Tier 1 direct soil N2O emission factors by climate and
#' irrigation.
#'
#' @description
#' Direct nitrous-oxide emission factors (fraction of applied nitrogen
#' emitted as N2O-N) under the IPCC 2006 Guidelines Tier 1 defaults,
#' disaggregated by irrigation/management stratum and climate zone. Unlike
#' [n2o_efs_disaggregated()] (the Cayuela et al. 2017 meta-analytic
#' Mediterranean factors plus the IPCC 2019 Atlantic default), every stratum
#' here carries the flat IPCC 2006 default (0.010), except flooded rice
#' (0.003) in both climate zones. Used by [calculate_soil_n2o()]'s
#' `method = "ipcc2006"`.
#'
#' @format A tibble with columns:
#' \describe{
#'   \item{irrig_type}{Irrigation / management stratum: one of
#'     \code{"Tier_1"}, \code{"Rainfed"}, \code{"Traditional"},
#'     \code{"Drip"}, \code{"Sprinkler"}, \code{"Flooded"},
#'     \code{"Med_average"}.}
#'   \item{climate}{Climate zone: \code{"MED"} (Mediterranean) or
#'     \code{"ATL"} (Atlantic).}
#'   \item{ef}{Direct N2O emission factor (kg N2O-N per kg applied N).}
#' }
#'
#' @source WHEP project-internal coefficient workbook (not independently
#'   DOI-verified): \code{N_coefficients.xlsx}, sheet
#'   \code{N2O_EFs_IPCC2006}, itself transcribed from IPCC (2006), 2006 IPCC
#'   Guidelines for National Greenhouse Gas Inventories, Vol. 4, Chapter 11,
#'   Tier 1 defaults.
#'
#' @examples
#' n2o_efs_ipcc2006
"n2o_efs_ipcc2006"

#' Soil organic matter content bins.
#'
#' @description
#' Half-open bins that map a soil organic matter share (fraction) to a
#' soil organic matter class. A share \code{s} is assigned to the class
#' whose interval satisfies \code{s_min < s <= s_max}; the top (\code{High})
#' bin has no finite ceiling in the source and is treated as open-ended
#' (any share above its \code{s_min} is \code{"High"}), so \code{s_max = 1}
#' here is a wide ceiling, not a literal source value. The classes key the
#' Meisinger denitrification matrix ([meisinger_denitrification]).
#'
#' @format A tibble with columns:
#' \describe{
#'   \item{som_content}{Soil organic matter class: \code{"High"},
#'     \code{"Medium"} or \code{"Low"}.}
#'   \item{som_min}{Lower bound of the soil organic matter share interval
#'     (fraction).}
#'   \item{som_max}{Upper bound of the soil organic matter share interval
#'     (fraction); the \code{"High"} row's value is a wide ceiling, not a
#'     literal source bound (see Description).}
#' }
#'
#' @source Nitrogen coefficient workbook of an earlier regional historical
#'   reconstruction, companion to the Meisinger & Randall (1991)
#'   denitrification matrix.
#'   \doi{10.2136/1991.managingnitrogen.c5}.
#'
#' @examples
#' som_ranges
"som_ranges"

#' Soil hydraulic properties by USDA texture class.
#'
#' @description
#' Class-average volumetric soil water contents by USDA texture class:
#' total porosity (saturation), field capacity (33 kPa) and permanent
#' wilting point (1500 kPa), each as a volumetric fraction
#' (cubic metre water per cubic metre soil). These are the per-cell soil
#' hydraulic drivers the ICBM soil-carbon moisture modifier consumes
#' ([soc_rate_modifier_icbm()]'s \code{t_field}, \code{t_wilt} and
#' \code{porosity}); [read_soil_hydraulic()] joins this table onto the
#' dominant HWSD texture class of each grid cell to emit those columns, which
#' then feed [get_soc_climate_drivers()]. Every row satisfies
#' \code{porosity > field_capacity > wilting_point} with all three in
#' \code{(0, 1)}.
#'
#' @format A tibble with columns:
#' \describe{
#'   \item{usda_texture_class}{USDA texture class (snake_case):
#'     \code{"sand"}, \code{"loamy_sand"}, \code{"sandy_loam"},
#'     \code{"silt_loam"}, \code{"silt"}, \code{"loam"},
#'     \code{"sandy_clay_loam"}, \code{"silty_clay_loam"},
#'     \code{"clay_loam"}, \code{"sandy_clay"}, \code{"silty_clay"} or
#'     \code{"clay"}.}
#'   \item{porosity}{Total porosity / saturated volumetric water content
#'     (fraction).}
#'   \item{field_capacity}{Volumetric water content at field capacity, 33 kPa
#'     (fraction).}
#'   \item{wilting_point}{Volumetric water content at the permanent wilting
#'     point, 1500 kPa (fraction).}
#' }
#'
#' @source Class-average hydraulic properties compiled by texture class in
#'   "Average hydraulic properties of ARS soil texture classes" (Schaake, J.,
#'   draft February 2000; 2128 soil samples), the values used as the default
#'   soil-texture lookup in the VIC land-surface model
#'   (\url{https://vic.readthedocs.io/en/master/Documentation/soiltext/}).
#'   The underlying regression relating the water-retention parameters to
#'   texture is Cosby, B. J., Hornberger, G. M., Clapp, R. B. & Ginn, T. R.
#'   (1984). A statistical exploration of the relationships of soil moisture
#'   characteristics to the physical properties of soils. *Water Resources
#'   Research*, 20(6), 682-690. \doi{10.1029/WR020i006p00682}.
#'
#' @examples
#' soil_hydraulic_by_texture
"soil_hydraulic_by_texture"

#' HWSD topsoil USDA texture code to texture-class crosswalk.
#'
#' @description
#' Maps the HWSD (Harmonized World Soil Database) topsoil USDA texture code
#' \code{t_usda_tex} (the \code{TEXTURE_USDA} field, integers 1 to 13) to the
#' canonical USDA texture-class name keying [soil_hydraulic_by_texture].
#' [read_soil_hydraulic()] uses it to translate each grid cell's dominant
#' HWSD texture code into its hydraulic properties. HWSD splits clay into a
#' heavy-clay (code 1) and a light-clay (code 3) class; both map to the single
#' USDA \code{"clay"} class of the standard 12-class system, matching how the
#' WHEP HWSD preparation pipeline collapses them.
#'
#' @format A tibble with columns:
#' \describe{
#'   \item{t_usda_tex}{HWSD topsoil USDA texture code (integer 1 to 13).}
#'   \item{usda_texture_class}{Canonical USDA texture class (snake_case), one
#'     of the classes in [soil_hydraulic_by_texture].}
#' }
#'
#' @source HWSD topsoil USDA texture-code legend as documented for the local
#'   HWSD extract in the WHEP spatial-input preparation pipeline
#'   (\code{inst/scripts/prepare_spatialize_all.R}), following the Harmonized
#'   World Soil Database version 2.0 \code{D_TEXTURE_USDA} class ordering.
#'   FAO & IIASA (2023). *Harmonized World Soil Database version 2.0*. Rome
#'   and Laxenburg. \doi{10.4060/cc3823en}.
#'
#' @examples
#' hwsd_texture_usda
"hwsd_texture_usda"
