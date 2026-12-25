# Livestock Coefficient Tables Documentation
#
# Roxygen2 documentation for all livestock coefficient data
# objects stored in data/livestock_coefs.rda.

# GLEAM Excel Supplement Tables ----
#
# Provenance of the twelve tables in this section: they are parsed from
# data-raw/GLEAM_3.0_Supplement_S1.xlsx, which is byte-identical (149119
# bytes, md5 207e3e928c176b2189e520bddcb0c5f6) to the workbook FAO
# publishes at
# https://www.fao.org/fileadmin/user_upload/gleam/docs/GLEAM_3.0_Supplement_S1.xlsx
# Its own file metadata names "FAO of the UN" and is dated 2022-12-20; the
# parent document, "Global Livestock Environmental Assessment Model,
# Version 3.0 - Model description", is dated 2022-12-10 on
# https://www.fao.org/gleam/resources/en/. Neither carries a DOI: Crossref
# holds no GLEAM 3.0 model-description record and the FAO-style DOI
# 10.4060/cd8425en does not resolve, so these tables are cited by title and
# URL. The DOI they used to cite, 10.1088/1748-9326/aad4d8, is not
# registered at all (doi.org 404, Crossref "Resource not found") -- it was
# never a real reference. See whep#607.

#' GLEAM crop residue parameters.
#'
#' @description
#' Dry matter content and parameters for calculating crop
#' residue yield by crop type.
#'
#' @format A tibble with columns:
#' \describe{
#'   \item{crop}{Crop name.}
#'   \item{dry_matter_pct}{Dry matter content (percent).}
#'   \item{slope}{Slope for residue yield calculation.}
#'   \item{intercept}{Intercept for residue yield calculation.}
#' }
#'
#' @source FAO (2022) GLEAM version 3.0, Supplement S1 (an FAO
#'   workbook; no DOI is issued for it), Table S.3.1:
#'   \url{https://www.fao.org/fileadmin/user_upload/gleam/docs/GLEAM_3.0_Supplement_S1.xlsx}
#'
#' @examples
#' gleam_crop_residue_params
"gleam_crop_residue_params"

#' GLEAM geographic hierarchy.
#'
#' @description
#' Maps countries (ISO3) to GLEAM regions, FAOSTAT regions,
#' and classification indicators.
#'
#' This is GLEAM's own registry of the countries that exist today, so
#' [polity_identity_conventions()] types it `"present_day_polity"` and it
#' carries the polity its `iso3` resolves to in the present day. All 204 rows
#' now resolve: ATF, SGS and WLF used to keep
#' `NA` for want of any WHEP polity, and upstream supplied one for each. A gap
#' would still stay visible rather than being guessed at. The 204 GLEAM regions
#' themselves are unchanged.
#'
#' `oecd` is the one column not carried through verbatim. Cell G41 of the
#' published sheet flags Comoros as an OECD member; it is not one, so
#' `data-raw/livestock_coefficients.R` rebuilds the whole column from the
#' OECD's own list of its 38 Members (oecd.org, "Members and partners", read
#' 2026-08-25; the URL is in the builder, which is not URL-checked, because the
#' host answers `R CMD check --as-cran` with a 403) and
#' aborts if the sheet ever stops listing a Member. Every other flagged code
#' already matched that list, Colombia (2020) and Costa Rica (2021) included,
#' and `eu27` beside it is exactly the 27 real EU members, so the cell reads as
#' a data-entry slip rather than a GLEAM grouping that borrows the name. The
#' flag is load-bearing: [build_energy_co2_extension()] reads it for two of
#' GLEAM's three country-grouping schemes, and as shipped it priced Comoros'
#' meat at OECD energy intensity, up to 129 percent high (whep#574).
#'
#' @format A tibble with columns:
#' \describe{
#'   \item{iso3}{ISO3 country code.}
#'   \item{country}{Country name.}
#'   \item{continent}{Continent.}
#'   \item{faostat_region}{FAOSTAT regional grouping.}
#'   \item{gleam_region}{GLEAM regional grouping.}
#'   \item{eu27}{1 for an EU-27 member, 0 otherwise.}
#'   \item{oecd}{1 for an OECD member, 0 otherwise.}
#'   \item{reporting_polity_code}{The [polities] code `iso3` resolves to in the
#'     present day, `NA` where WHEP has no polity for the territory.}
#'   \item{reporting_polity_name}{The name of that polity.}
#' }
#'
#' @source FAO (2022) GLEAM version 3.0, Supplement S1 (an FAO
#'   workbook; no DOI is issued for it), Tables S.A1-S.A2:
#'   \url{https://www.fao.org/fileadmin/user_upload/gleam/docs/GLEAM_3.0_Supplement_S1.xlsx}
#'
#' @examples
#' gleam_geographic_hierarchy
"gleam_geographic_hierarchy"

#' GLEAM feed use efficiency.
#'
#' @description
#' Regional feed use efficiency (FUE) values for forages and
#' crop residues of ruminant species.
#'
#' @format A tibble with columns:
#' \describe{
#'   \item{feed_group}{Feed material group (1-6 or 9-15).}
#'   \item{feed_type}{Feed type (\code{"mixed"}, \code{"grassland"}, or
#'     \code{"all production systems"}).}
#'   \item{gleam_region}{GLEAM geographic region.}
#'   \item{feed_use_efficiency}{FUE value (0-1 fraction).}
#' }
#'
#' @source FAO (2022) GLEAM version 3.0, Supplement S1 (an FAO
#'   workbook; no DOI is issued for it), Table S.3.2:
#'   \url{https://www.fao.org/fileadmin/user_upload/gleam/docs/GLEAM_3.0_Supplement_S1.xlsx}
#'
#' @examples
#' gleam_feed_composition
"gleam_feed_composition"

#' GLEAM feed digestibility for ruminants.
#'
#' @description
#' Nutritional values for feed materials of ruminant species,
#' including gross energy, nitrogen content, and digestibility.
#'
#' @format A tibble with columns:
#' \describe{
#'   \item{number}{Feed material number.}
#'   \item{material}{Feed material code.}
#'   \item{gross_energy_mj_kg}{Gross energy (MJ per kg DM).}
#'   \item{n_content_g_kg}{Nitrogen content (g per kg DM).}
#'   \item{digestibility_pct}{Digestibility (percent).}
#' }
#'
#' @source FAO (2022) GLEAM version 3.0, Supplement S1 (an FAO
#'   workbook; no DOI is issued for it), Table S.3.3:
#'   \url{https://www.fao.org/fileadmin/user_upload/gleam/docs/GLEAM_3.0_Supplement_S1.xlsx}
#'
#' @examples
#' gleam_feed_digestibility
"gleam_feed_digestibility"

#' GLEAM feed conversion ratios for monogastrics.
#'
#' @description
#' Nutritional values for feed materials of monogastric
#' species (chicken and pigs).
#'
#' @format A tibble with columns:
#' \describe{
#'   \item{number}{Feed material number.}
#'   \item{material}{Feed material code.}
#'   \item{gross_energy_j_kg}{Gross energy (J per kg).}
#'   \item{n_content_g_kg}{Nitrogen content (g per kg DM).}
#'   \item{me_chicken_j_kg}{Metabolisable energy for chicken
#'     (J per kg).}
#'   \item{me_pigs_j_kg}{Metabolisable energy for pigs
#'     (J per kg).}
#'   \item{digestibility_pct}{Digestibility (percent).}
#' }
#'
#' @source FAO (2022) GLEAM version 3.0, Supplement S1 (an FAO
#'   workbook; no DOI is issued for it), Table S.3.4:
#'   \url{https://www.fao.org/fileadmin/user_upload/gleam/docs/GLEAM_3.0_Supplement_S1.xlsx}
#'
#' @examples
#' gleam_feed_conversion_ratios
"gleam_feed_conversion_ratios"

#' Emission factors for field operations on feed materials.
#'
#' @description
#' CO2-equivalent emissions per hectare from field operations
#' for ruminant and monogastric feed materials.
#'
#' @format A tibble with columns:
#' \describe{
#'   \item{material_number}{Sequential material identifier.}
#'   \item{material}{Feed material code
#'     (e.g. \code{"GRASSF"}, \code{"WHEAT"}).}
#'   \item{emission_factor_kg_co2eq_ha}{Emission factor in
#'     kg CO2-eq per hectare.}
#'   \item{species_group}{\code{"ruminant"} or
#'     \code{"monogastric"}.}
#' }
#'
#' @source FAO (2022) GLEAM version 3.0, Supplement S1 (an FAO
#'   workbook; no DOI is issued for it), Tables S.6.1 and S.6.2:
#'   \url{https://www.fao.org/fileadmin/user_upload/gleam/docs/GLEAM_3.0_Supplement_S1.xlsx}
#'
#' @examples
#' gleam_field_operation_ef
"gleam_field_operation_ef"

#' Country-level mechanization levels for feed materials.
#'
#' @description
#' Mechanization level by country for each feed material,
#' for ruminant and monogastric species.
#'
#' @format A tibble in long format with columns:
#' \describe{
#'   \item{country}{Country name.}
#'   \item{continent}{Continent.}
#'   \item{region}{GLEAM region.}
#'   \item{feed_material}{Feed material code in lowercase.}
#'   \item{mechanization_level}{Numeric mechanization level.}
#'   \item{species_group}{\code{"ruminant"} or
#'     \code{"monogastric"}.}
#' }
#'
#' @source FAO (2022) GLEAM version 3.0, Supplement S1 (an FAO
#'   workbook; no DOI is issued for it), Tables S.6.3 and S.6.4:
#'   \url{https://www.fao.org/fileadmin/user_upload/gleam/docs/GLEAM_3.0_Supplement_S1.xlsx}
#'
#' @examples
#' gleam_mechanization_levels
"gleam_mechanization_levels"

#' Processing and transport emission factors for feeds.
#'
#' @description
#' Emission factors for processing and transport of feed
#' materials, for ruminant and monogastric species.
#'
#' @format A tibble with columns:
#' \describe{
#'   \item{material_number}{Sequential material identifier.}
#'   \item{material}{Feed material code.}
#'   \item{processing_g_co2eq_kg_dm}{Processing emission
#'     factor in g CO2-eq per kg dry matter.}
#'   \item{transport_g_co2eq_kg_dm}{Transport emission factor
#'     in g CO2-eq per kg dry matter.}
#'   \item{species_group}{\code{"ruminant"} or
#'     \code{"monogastric"}.}
#' }
#'
#' @source FAO (2022) GLEAM version 3.0, Supplement S1 (an FAO
#'   workbook; no DOI is issued for it), Tables S.6.5 and S.6.6:
#'   \url{https://www.fao.org/fileadmin/user_upload/gleam/docs/GLEAM_3.0_Supplement_S1.xlsx}
#'
#' @examples
#' gleam_processing_transport_ef
"gleam_processing_transport_ef"

#' Nitrogen parameters for crop residues of feed materials.
#'
#' @description
#' Nitrogen content of above- and below-ground residues and
#' root-to-shoot ratios for feed materials.
#'
#' @format A tibble with columns:
#' \describe{
#'   \item{material_number}{Sequential material identifier.}
#'   \item{material}{Feed material code.}
#'   \item{n_ag}{Nitrogen content of above-ground residues.}
#'   \item{rbg_bio}{Ratio of below-ground residues to
#'     above-ground biomass.}
#'   \item{n_bg}{Nitrogen content of below-ground residues.}
#'   \item{species_group}{\code{"ruminant"} or
#'     \code{"monogastric"}.}
#' }
#'
#' @source FAO (2022) GLEAM version 3.0, Supplement S1 (an FAO
#'   workbook; no DOI is issued for it), Tables S.6.7 and S.6.8:
#'   \url{https://www.fao.org/fileadmin/user_upload/gleam/docs/GLEAM_3.0_Supplement_S1.xlsx}
#'
#' @examples
#' gleam_crop_residue_nitrogen
"gleam_crop_residue_nitrogen"

#' Country-level fraction of crop residues removed.
#'
#' @description
#' Countries whose FracReMove value differs from the GLEAM
#' default.
#'
#' @format A tibble with columns:
#' \describe{
#'   \item{country}{Country name.}
#'   \item{continent}{Continent.}
#'   \item{region}{GLEAM region.}
#'   \item{fracremove}{Fraction of crop residues removed
#'     (0 to 1).}
#' }
#'
#' @source FAO (2022) GLEAM version 3.0, Supplement S1 (an FAO
#'   workbook; no DOI is issued for it), Table S.6.9:
#'   \url{https://www.fao.org/fileadmin/user_upload/gleam/docs/GLEAM_3.0_Supplement_S1.xlsx}
#'
#' @examples
#' gleam_fracremove
"gleam_fracremove"

#' Energy use emission factors for livestock production.
#'
#' @description
#' Emission factors for embedded (feed-production) and direct
#' (on-farm) energy use in livestock production, from GLEAM 3.0
#' tables S.7.1 through S.7.7. Note that the factors are
#' expressed per kilogram of \emph{live weight}, \emph{milk} or
#' \emph{egg} depending on the species and herd: see the
#' \code{denominator} column. The GLEAM footnotes are
#' materialised as derived rows: embedded energy for meat
#' (non-dairy) cattle and all buffalo is half of dairy cattle
#' (S.7.1 note a); embedded energy for non-dairy small ruminants
#' is half of the listed values (S.7.2 note a); direct energy
#' for dairy small ruminants is double the dairy cattle values
#' (S.7.5 note a).
#'
#' @format A tibble in long format with columns:
#' \describe{
#'   \item{species}{Animal species or group (\code{"cattle"},
#'     \code{"buffalo"}, \code{"large_ruminants"},
#'     \code{"small_ruminants"}, \code{"pigs"},
#'     \code{"chickens"}).}
#'   \item{herd}{Herd or product line (\code{"dairy"},
#'     \code{"non_dairy"}, \code{"broilers"}, \code{"layers"},
#'     \code{"all"}). \code{NA} for pigs.}
#'   \item{grouping}{Country or country group as reported by
#'     GLEAM (e.g. \code{"OECD"}, \code{"EU 27"},
#'     \code{"Least developed countries"}).}
#'   \item{grouping_scheme}{Which country grouping the
#'     \code{grouping} belongs to: \code{"development3"}
#'     (OECD / least developed / others), \code{"region5"}
#'     (OECD / four non-OECD regions) or \code{"detailed15"}
#'     (individual OECD members plus world regions).}
#'   \item{system}{Production system (e.g.
#'     \code{"grassland_based"}, \code{"industrial"}).
#'     \code{NA} when not applicable.}
#'   \item{climate}{Climate zone (\code{"arid"},
#'     \code{"humid"}, \code{"temperate"}). \code{NA} when
#'     not applicable.}
#'   \item{energy_type}{\code{"embedded"} or
#'     \code{"direct"}.}
#'   \item{denominator}{Reporting basis of the factor:
#'     \code{"lw"} (live weight), \code{"milk"} or
#'     \code{"egg"}.}
#'   \item{emission_factor}{Emission factor in kg CO2-eq per
#'     kg of the \code{denominator}.}
#' }
#'
#' @source FAO (2022) GLEAM version 3.0, Supplement S1 (an FAO
#'   workbook; no DOI is issued for it), Tables S.7.1 through S.7.7:
#'   \url{https://www.fao.org/fileadmin/user_upload/gleam/docs/GLEAM_3.0_Supplement_S1.xlsx}
#'
#' @examples
#' gleam_energy_use_ef
"gleam_energy_use_ef"

#' GLEAM dressing percentages.
#'
#' @description
#' Carcass weight as percentage of live weight by species,
#' production system, cohort, and GLEAM region. Includes
#' country-specific overrides for industrial pig systems in
#' Western Europe.
#'
#' @format A tibble with columns:
#' \describe{
#'   \item{species}{Animal species (Cattle, Buffaloes, Sheep,
#'     Goats, Pigs, Chicken).}
#'   \item{production_system}{Production system (Dairy, Beef,
#'     Backyard, Intermediate, Industrial, Layers, Broilers).
#'     NA for species without system breakdown.}
#'   \item{cohort}{Cohort (e.g. Adult and replacement female).
#'     NA for species without cohort breakdown.}
#'   \item{country}{Country name for country-specific values.
#'     NA for regional values.}
#'   \item{gleam_region}{GLEAM region abbreviation (NA, RUS,
#'     WE, EE, NENA, ESEA, OCE, SA, LAC, SSA).}
#'   \item{dressing_percent}{Dressing percentage.}
#' }
#'
#' @source FAO (2022) GLEAM version 3.0, Supplement S1 (an FAO
#'   workbook; no DOI is issued for it), Table S.9.1:
#'   \url{https://www.fao.org/fileadmin/user_upload/gleam/docs/GLEAM_3.0_Supplement_S1.xlsx}
#'
#' @examples
#' gleam_dressing_percentages
"gleam_dressing_percentages"

#' GLEAM livestock categories.
#'
#' @description
#' Species, production systems, and cohort definitions from
#' GLEAM 3.0.
#'
#' @format A tibble with columns:
#' \describe{
#'   \item{species}{Animal species.}
#'   \item{production_system}{Dairy, Beef, Meat, etc.}
#'   \item{cohort}{Age/sex cohort.}
#'   \item{description}{Cohort description.}
#' }
#'
#' @source Partly traced (whep#881). The cohort vocabulary corresponds to
#'   FAO. 2022. *Global Livestock Environmental Assessment Model, Model
#'   Description, Version 3.0*. Rome, FAO, Table 2.1 "Summary of cohorts in
#'   GLEAM", p. 10 (document code `cd8425en`, served from `www.fao.org/3/` and
#'   `openknowledge.fao.org`), identical to Table 2.1
#'   p. 9 of the Version 2.0 Revision 5 description
#'   (<https://www.fao.org/fileadmin/user_upload/gleam/docs/GLEAM_2.0_Model_description.pdf>).
#'   The shipped table is **not** a transcription of it: GLEAM names cohorts
#'   AF/RF/AM/RM/MF/MM (plus MFr/MMr/MFf/MMf for feedlots) within one herd,
#'   whereas this table renames them, crosses them with a
#'   Dairy/Beef/Meat/Other production system GLEAM's Table 2.1 does not have,
#'   and supplies its own `description` strings. GLEAM publishes no table of
#'   cohort shares; it derives herd structure from the replacement, fertility,
#'   mortality and age-at-first-calving rates in Supplement S1 of the
#'   Version 2.0 description. `calculate_cohorts_systems()` instead splits a
#'   herd equally, `1 / n` per row of this table, so the row COUNT per
#'   (species, production system) is a result-affecting, unsourced assumption:
#'   Cattle Dairy 6 cohorts (16.7% each), Cattle Beef 5 (20% each). Treat the
#'   layout and the implied equal split as unverified.
#'
#' @examples
#' gleam_livestock_categories
"gleam_livestock_categories"

#' GLEAM feed categories.
#'
#' @description
#' Feed classification used in GLEAM 3.0.
#'
#' @format A tibble with `feed_category`, `feed_type`,
#'   `description`.
#'
#' @source Not traced to any GLEAM document (whep#881). Searched and ruled
#'   out: the GLEAM 3.0 Supplement S1 workbook (no sheet holds it); FAO. 2022.
#'   *Model Description, Version 3.0*, Table 3.1/3.3 (ruminants, 27 feed
#'   materials grouped as Roughages / Cereals / By-products / Concentrates,
#'   pp. 32-37) and Table 3.5 (monogastrics, 42 materials grouped as Swill and
#'   scavenging / Locally-produced / Non-local, p. 45); and Tables 3.2, 3.3
#'   and 3.14 of the Version 2.0 Revision 5 description. None of those
#'   groupings is the six-way Grass / Crop residues / Concentrates / Fodder
#'   crops / Processed feeds / Animal products split shipped here, and
#'   "Animal products - Milk, fish meal" has no counterpart in GLEAM's
#'   ruminant material list at all. Treat the classification as a WHEP-local
#'   convenience taxonomy, not a GLEAM table. No function in `R/` reads it.
#'
#' @examples
#' gleam_feed_categories
"gleam_feed_categories"

#' Enteric methane conversion factors (IPCC defaults, not GLEAM).
#'
#' @description
#' Ym (% of gross energy converted to CH4) by species and production
#' system. Despite the object name, the values are IPCC defaults, mixed
#' across the 2006 and 2019 editions, plus one unsourced row; none is a
#' GLEAM value. No function in `R/` reads this object; the Tier 2 enteric
#' chain uses [ipcc_tier2_ym_values] instead.
#'
#' @format A tibble with `species`, `system`, `ym_percent`,
#'   `notes`.
#'
#' @source Traced row by row against the published tables (whep#959):
#'   - Cattle and buffalo 6.5% (grazing, mixed) and feedlot cattle 3.0% are
#'     the 2006 IPCC Guidelines, Vol 4, Ch 10, Table 10.12, which gives
#'     6.5% for every non-feedlot cattle and buffalo class and 3.0% for
#'     cattle fed diets of 90 percent or more concentrates. They are not the
#'     2019 Refinement's Table 10.12 (Updated), which resolves Ym by
#'     production level and digestibility (5.7 / 6.0 / 6.3 / 6.5 for dairy
#'     cows and buffalo, 7.0 / 6.3 for non-dairy, 4.0 for grain feedlots and
#'     3.0 only for steam-flaked-corn feedlots).
#'   - Sheep 6.5% is the 2006 Table 10.13 "Mature Sheep" value (lambs under
#'     one year are 4.5% there). The 2019 Refinement's Table 10.13 (Updated)
#'     replaces it with a single 6.7% for all sheep.
#'   - Goats 5.5% is the 2019 Refinement, Vol 4, Ch 10, Table 10.13
#'     (Updated); the 2006 edition has no goat Ym.
#'   - Pigs 0.0% ("negligible") appears in no IPCC table. **Assumed,
#'     unverified.** IPCC gives swine no Ym, only a Tier 1 enteric factor
#'     of 1.5 (developed) and 1.0 (developing countries)
#'     kg CH4 head-1 yr-1 (2006 Table 10.10; the same in the 2019 Table
#'     10.10 (Updated)).
#'
#'   GLEAM does not publish fixed Ym values of this shape. FAO. 2018.
#'   *Global Livestock Environmental Assessment Model, Model description,
#'   Version 2.0, Revision 5*, Table 4.12, p. 67, computes Ym for
#'   non-feedlot cattle, buffalo and adult small ruminants as
#'   9.75 - 0.05 x ration digestibility (7.75 - 0.05 x digestibility for
#'   young small ruminants), uses 3 for feedlot cattle, and gives pigs 1.01
#'   (adult reproductive) and 0.39 (replacement and fattening), not 0. The
#'   GLEAM 2.0 and 3.0 Supplement S1 workbooks in `data-raw/` contain no Ym
#'   table. The Version 3.0 model description was not checked.
#'
#' @examples
#' gleam_enteric_params
"gleam_enteric_params"

#' GLEAM manure management system shares.
#'
#' @description
#' Regional MMS allocation by species and system.
#'
#' @format A tibble with `region`, `species`, `system`, `mms`,
#'   `share_percent`.
#'
#' @source The shipped values are unsourced placeholders, but the real GLEAM
#'   table has been located (whep#881): FAO. 2018. *Global Livestock
#'   Environmental Assessment Model, Model description, Version 2.0,
#'   Revision 5*. Rome, FAO, Supplement S1, Tables 4.2-4.11 (regional MMS
#'   averages for dairy cattle, beef cattle, feedlot cattle, dairy and
#'   non-dairy buffalo, small ruminants, backyard/intermediate/industrial pigs
#'   and chickens), workbook
#'   <https://www.fao.org/fileadmin/user_upload/gleam/docs/GLEAM_2.0_Supplement_S1.xlsx>
#'   (md5 `72fd2ea477dfe8b30cd3657b2baa4af1`, retrieved 2026-08-26). The
#'   Version 3.0 description and its Supplement S1 publish MMS *definitions*
#'   (Tables 4.1-4.5) but no regional shares. The shipped values disagree
#'   materially with Table 4.2/4.3: Western Europe dairy cattle is
#'   liquid/slurry 42%, solid storage 30%, pasture 27%, daily spread 1% in
#'   GLEAM against 60/30/10 here, and the Sub-Saharan Africa (90/10), Latin
#'   America (95/5) and South Asia (60/30/10) rows omit the drylot share
#'   GLEAM gives as 35%, 42% and 54% respectively. Not re-ingested here
#'   because no function in `R/` reads this object. The manure chain reads
#'   [regional_mms_distribution] instead, which whep#958 re-ingested from the
#'   same GLEAM 2.0 tables.
#'
#' @examples
#' gleam_mms_shares
"gleam_mms_shares"

#' GLEAM animal weights.
#'
#' @description
#' Typical live weights by region, species, system, and cohort.
#'
#' @format A tibble with `region`, `species`, `system`,
#'   `cohort`, `weight_kg`.
#'
#' @source The shipped values are unsourced placeholders, but the real GLEAM
#'   table has been located (whep#881): FAO. 2018. *Global Livestock
#'   Environmental Assessment Model, Model description, Version 2.0,
#'   Revision 5*. Rome, FAO, Supplement S1, "Live weights (kg)" block of
#'   Tables 2.4 (dairy cattle), 2.5 (beef cattle), 2.6 (feedlot cattle),
#'   2.7 (buffaloes), 2.10 (sheep), 2.11 (goats) and 2.14-2.16 (backyard,
#'   intermediate and industrial pigs), workbook
#'   <https://www.fao.org/fileadmin/user_upload/gleam/docs/GLEAM_2.0_Supplement_S1.xlsx>
#'   (md5 `72fd2ea477dfe8b30cd3657b2baa4af1`, retrieved 2026-08-26). The
#'   Version 3.0 description drops those regional herd-parameter tables, which
#'   is why the committed GLEAM 3.0 Supplement S1 workbook has no sheet for
#'   them.
#'
#'   The shipped values do **not** match that source and have not been
#'   replaced here, because doing so is a science decision that moves
#'   published numbers: `.join_weights()` in `R/livestock_energy.R` uses this
#'   table as the Tier 2 live weight, and gross energy scales as
#'   `weight^0.75` for maintenance and `weight` for activity. Measured per
#'   cohort against the GLEAM values (system-averaged the way
#'   `.join_weights()` averages them), gross energy -- hence Tier 2 enteric
#'   CH4 -- would move by: Global cattle adult female 400 -> 457 kg, +6.9%;
#'   Global cattle fattening 300 -> 399 kg, +14.2%; Western Europe cattle
#'   adult male 1000 -> 732 kg, -16.4%; North America cattle adult female
#'   615 -> 700 kg, +7.3%; Global sheep adult female 45 -> 53 kg, +7.2%.
#'   GLEAM also publishes no live weight for the Replacement cohorts (its
#'   herd module derives them), so a re-ingest cannot remove every assumption.
#'   Separately, the `"Latin America"` rows are unreachable: `.gleam_region_of()`
#'   emits GLEAM 3.0 region labels, in which that region is
#'   `"Central & South America"`, so those rows silently take the Global
#'   weights.
#'
#' @examples
#' gleam_animal_weights
"gleam_animal_weights"

#' GLEAM milk production.
#'
#' @description
#' Average annual milk yields and lactation lengths by region.
#'
#' @format A tibble with `region`, `species`, `system`,
#'   `milk_kg_head_yr`, `lactation_days`.
#'
#' @source Not traced to any GLEAM document, and GLEAM appears to publish no
#'   such table (whep#881). Searched and ruled out: the GLEAM 3.0 Supplement
#'   S1 workbook; the herd-parameter tables of Supplement S1 of the
#'   Version 2.0 Revision 5 description (Tables 2.4-2.21 give live weights and
#'   replacement, fertility, mortality and age-at-first-calving rates, but no
#'   milk yield and no lactation length); and both model descriptions, in
#'   which `MILKyield` (Equation 9.1) and the lactation period are
#'   country-level inputs taken from FAOSTAT and national data rather than
#'   defaults -- Table 1.2 of the Version 2.0 description lists them under
#'   national/sub-national resolution. GLEAM-i likewise asks the user for
#'   "annual average milk yield per milking cow". Treat the values as
#'   unverified placeholders. No function in `R/` reads this object: the Tier
#'   2 lactation energy term takes `milk_yield_kg_day` from the caller, and
#'   `.build_demand_energy()` derives it from the FAOSTAT `t_head` rows.
#'
#' @examples
#' gleam_milk_production
"gleam_milk_production"

# IPCC 2019 Refinement Tables ----

#' IPCC 2019 enteric EF for cattle.
#'
#' @description
#' Tier 1 enteric fermentation emission factors for cattle by region
#' (kg CH4/head/yr). Regional cattle factors are Table 10.11 in both
#' the 2006 Guidelines and the 2019 Refinement; Table 10.10 holds the
#' non-cattle species (see [ipcc_2019_enteric_ef_other]).
#'
#' @format A tibble with `region`, `category`, `ef_kg_head_yr`.
#'
#' @source Predominantly the 2006 Guidelines, Vol 4, Ch 10, Table 10.11,
#'   not the 2019 Refinement's Table 10.11 (Updated). Verified against both
#'   published tables:
#'   - 2006 values, differing from the 2019 Refinement: North America
#'     128/53 (2019: 138/64), Western Europe 117/57 (126/52), Eastern Europe
#'     99/58 (93/58), Latin America 72/56 (87/56), Asia 68/47 (78/54),
#'     Africa 46/31 (76/52), Middle East other cattle 31 (60).
#'   - Matching neither edition: Oceania dairy 90 (2006: 100;
#'     2019: 93), Middle East dairy 63 (2006 groups Africa and the Middle
#'     East at 46; 2019: 76), Indian Subcontinent 68/47 (2006: 58/27;
#'     2019: 73/46).
#'   - The `"Global"` fallback row (80/47) appears in no IPCC table in
#'     either edition. **Assumed, unverified.**
#'   The 2019 Refinement also moved buffalo into this table (78 Western
#'   Europe, 68 Eastern Europe / Latin America / Asia, 81 Africa, 67 Middle
#'   East, 85 Indian Subcontinent), which is not reflected here.
#'   Since whep#601 Tier 1 enteric CH4 reads the as-published 2019 factors
#'   in [ipcc_enteric_ef_tier1] by default. This table is read only under
#'   the `enteric_ef_source = "as_shipped"` manure-engine option (see
#'   [manure_engine_options]), and as the fallback for rows the 2019 edition
#'   prices at nothing.
#'
#' @examples
#' ipcc_2019_enteric_ef_cattle
"ipcc_2019_enteric_ef_cattle"

#' IPCC 2019 enteric EF for non-cattle.
#'
#' @description
#' Tier 1 enteric fermentation emission factors for non-cattle species
#' (kg CH4/head/yr). Non-cattle species are Table 10.10 in both the
#' 2006 Guidelines and the 2019 Refinement; regional cattle factors are
#' Table 10.11 (see [ipcc_2019_enteric_ef_cattle]).
#'
#' @format A tibble with `category`, `ef_kg_head_yr`.
#'
#' @source The 2006 Guidelines, Vol 4, Ch 10, Table 10.10,
#'   developed-countries column (buffalo 55, sheep 8, goats 5, camels 46,
#'   horses 18, mules and asses 10, swine 1.5), not the 2019 Refinement.
#'   The Refinement's Table 10.10 (Updated) splits every ruminant and swine
#'   factor by productivity system (sheep 9 high / 5 low, goats 9 / 5,
#'   swine 1.5 / 1.0), leaves camels, horses and mules unchanged, and moves
#'   buffalo out of this table into the regional Table 10.11. Poultry is
#'   stored as `0`; both editions say "insufficient data for calculation",
#'   so the zero is a project choice rather than a published factor.
#'   Since whep#601 Tier 1 enteric CH4 reads [ipcc_enteric_ef_tier1] by
#'   default; this table is read only under `enteric_ef_source =
#'   "as_shipped"` and as the fallback for rows the 2019 edition prices at
#'   nothing (poultry, and buffalo in North America and Oceania).
#'
#' @examples
#' ipcc_2019_enteric_ef_other
"ipcc_2019_enteric_ef_other"

#' IPCC 2019 manure CH4 EF for cattle.
#'
#' @description
#' Tier 1 manure management CH4 emission factors for cattle by region
#' (kg CH4/head/yr).
#'
#' @format A tibble with `region`, `category`, `climate`,
#'   `ef_kg_head_yr`.
#'
#' @source Not the 2019 Refinement. Its Table 10.14 (Updated) publishes
#'   manure CH4 per kilogram of volatile solids (g CH4 kg VS-1), by
#'   productivity class and ten climate zones; the Refinement contains no
#'   per-head Tier 1 manure CH4 table at all (its only per-head CH4 tables
#'   are the enteric Tables 10.10/10.11 and Table 10.15 for deer, reindeer,
#'   rabbits, ostrich and fur-bearing animals). The per-head quantity stored
#'   here is the form of the 2006 Guidelines Table 10.14, but the values do
#'   not match it either (North American dairy cattle 27/42/60 for
#'   cool/temperate/warm against 48/78/112 in 2006; Latin American dairy
#'   cattle 47 against 2). **The provenance of these values is unknown and
#'   unverified**; tracked in whep#601.
#'
#' @examples
#' ipcc_2019_manure_ch4_ef_cattle
"ipcc_2019_manure_ch4_ef_cattle"

#' IPCC 2019 manure CH4 EF for non-cattle.
#'
#' @description
#' Tier 1 manure management CH4 emission factors for non-cattle species
#' (kg CH4/head/yr).
#'
#' @format A tibble with `category`, `climate`, `ef_kg_head_yr`.
#'
#' @source 2006 Guidelines, Vol 4, Ch 10, Tables 10.14 (buffalo, swine) and
#'   10.15 (sheep, goats, poultry, horses, mules and asses, camels), not the
#'   2019 Refinement, which publishes no per-head Tier 1 manure CH4 table.
#'   The temperature column each value is taken from varies by species
#'   (sheep 0.19 and goats 0.13 are the developed-country cool column, while
#'   horses 1.64, mules 0.90 and camels 1.92 are the developing-country
#'   temperate column). For buffalo 2.00 and swine 6.00 the source region is
#'   not recorded and cannot be recovered from the value: 2006 Table 10.14 is
#'   resolved by region and by degree Celsius, and more than one cell carries
#'   each of those two numbers. Tracked in whep#601.
#'
#' @examples
#' ipcc_2019_manure_ch4_ef_other
"ipcc_2019_manure_ch4_ef_other"

#' IPCC 2019 MCF for manure management.
#'
#' @description
#' Methane conversion factors (percent) by manure management system and
#' climate zone, using `"All"` for the systems that take a single factor.
#'
#' @format A tibble with `system`, `climate_zone`, `mcf_percent`.
#'
#' @source Predominantly the 2006 Guidelines, Vol 4, Ch 10, Table 10.17,
#'   whose cool/temperate/warm structure this table follows. The 2019
#'   Refinement's Table 10.17 (Updated) is resolved by ten climate zones and
#'   by liquid-system retention time instead, and differs in level: it gives
#'   a single 0.47 percent for pasture/range/paddock against 1.0/1.5/2.0
#'   here, and 1.0/2.0/2.5 for static-pile and passive-windrow composting
#'   against 0.5/0.5/0.5 and 1.0/1.0/1.5 here. Some cells match neither
#'   edition: dry lot 1.5/2.5/4.0 (both editions give 1.0/1.5/2.0),
#'   intensive-windrow composting 0.5/0.5/0.5 (both give 0.5/1.0/1.5),
#'   passive-windrow composting 1.0/1.0/1.5 (2006 gives 0.5/1.0/1.5, the
#'   2019 Refinement 1.0/2.0/2.5), pit storage under one month 3/3/5 (2006
#'   gives 3/3/30) and liquid/slurry with crust warm 47 percent, which is in
#'   no column of that 2006 row (its warm class runs 44 percent at 26 degrees,
#'   48 at 27 and 50 at 28 or above) and in no cell of the 2019 table.
#'   `"Anaerobic Digester"` 0 is not a published default in either edition:
#'   2006 Table 10.17 gives the range 0-100 percent and requires the compiler
#'   to calculate it, and the 2019 Refinement resolves it into six
#'   leakage-and-storage classes spanning 1.00 to 13.17 percent.
#'   **Assumed, unverified.** Where a 2006 row is resolved per degree Celsius
#'   the value taken is not always the mid-point of the class: uncovered
#'   anaerobic lagoon temperate 73 percent is the 14 degree column, not the
#'   78 percent of 20 degrees, and liquid/slurry without crust and pit storage
#'   over one month take 35 percent for temperate, which is the 18 degree
#'   column rather than the 42 percent of 20 degrees. Tracked in whep#601.
#'
#' @examples
#' ipcc_2019_mcf_manure
"ipcc_2019_mcf_manure"

#' IPCC 2019 nitrogen excretion rates.
#'
#' @description
#' Default nitrogen excretion by animal category and region, stored as
#' annual excretion per head (kg N/head/yr). That is the form the Tier 1
#' manure N2O path consumes, and the same quantity the Tier 2 path
#' derives from the energy balance. Since whep#601 the manure engine reads
#' the sourced [ipcc_n_excretion_tier1] by default; this table is read only
#' under `nex_source = "as_shipped"` (see [manure_engine_options]) and as the
#' fallback only when `nex_missing = "as_shipped"` is explicitly requested.
#'
#' @format A tibble with `region`, `category`, `nex_kg_n_head_yr`.
#'
#' @source Unverified. IPCC 2019 Refinement, Vol 4, Ch 10, Table 10.19
#'   (Updated) publishes the excretion *rate* per 1000 kg animal mass per
#'   day, not an annual per-head amount, and the values stored here do not
#'   follow from it. Equation 10.30 (Updated) converts the rate with the
#'   typical animal mass of Table 10A.5 (New), and [ipcc_n_excretion_tier1]
#'   holds the result: 140 kg N/head/yr for North American dairy cattle
#'   (0.59 x 650 kg x 365 / 1000) against the 105 stored, 118 for Western
#'   Europe (100 stored), 84 for Eastern Europe (80), 128 for Oceania (80),
#'   72 for Latin America (50), 62 for Asia (50), 42 for Africa (40), 64 for
#'   the Middle East (40) and 68 for the Indian Subcontinent (50). Tracked in
#'   whep#601.
#'
#' @examples
#' ipcc_2019_n_excretion
"ipcc_2019_n_excretion"

#' IPCC Tier 1 nitrogen excretion per head, as published.
#'
#' @description
#' Annual nitrogen excretion per head (kg N/head/yr) by IPCC region and
#' animal category, derived exactly as the 2019 Refinement's Tier 1 says:
#' Equation 10.30 (Updated), \eqn{Nex = Nrate \times TAM / 1000 \times
#' 365}, with the default rate of Table 10.19 (Updated) and the default
#' typical animal mass of Table 10A.5 (New), to which the text under the
#' equation points. Both inputs are stored beside the product. Tier 1 manure
#' N2O reads this table by default; the `nex_source` manure-engine option
#' selects it (`"ipcc_2019"`), the 2006 Guidelines edition (`"ipcc_2006"`,
#' `whep_coef_table("ipcc_2006_n_excretion_tier1")`), or the older
#' [ipcc_2019_n_excretion] (`"as_shipped"`), see [manure_engine_options].
#'
#' Only the Tier 1 ("Mean") column is carried for the five regions that also
#' print high- and low-productivity values: footnote 1 of both tables says
#' those are for the Tier 1a method, which needs heads split by productivity
#' system. A value the tables merge across regions is repeated for each
#' region it spans. Buffalo has no North America or Oceania row (Table 10.19
#' prints NA, "these animal categories do not occur in these regions").
#' Horses and mules and asses share one rate row and take their own masses.
#'
#' Categories: `"Dairy Cattle"`, `"Other Cattle"`, `"Buffalo"`,
#' `"Swine - Market"` (Table 10.19 "Finishing"), `"Swine - Breeding"`,
#' `"Poultry - Layers"` ("Hens >/= 1 yr"), `"Poultry - Broilers"`,
#' `"Chickens"` (the chicken aggregate, for a chicken that is neither),
#' `"Turkeys"`, `"Ducks"`, `"Sheep"`, `"Goats"`, `"Horses"`,
#' `"Mules and Asses"` and `"Camels"`. Geese have no row in either table; a
#' missing coefficient aborts by default. Only an explicit
#' `nex_missing = "as_shipped"` requests a legacy value, stamped in
#' `method_manure_n2o` as `nex_as_shipped_fallback`.
#'
#' @format A tibble with one row per `edition`, `region` and `category`:
#'   - `edition`: `"ipcc_2019"`.
#'   - `region`: IPCC Tier 1 region.
#'   - `category`: animal category, as above.
#'   - `nex_kg_n_head_yr`: annual N excretion, kg N per head per year.
#'   - `nrate_kg_n_1000kg_day`: Table 10.19 (Updated) rate, kg N per
#'     1000 kg animal mass per day.
#'   - `tam_kg`: Table 10A.5 (New) typical animal mass, kg per head.
#'   - `ipcc_category`: the row the values were read from.
#'
#' @section Measured effect:
#' On FAOSTAT 2020 heads at national grain, Tier 1 N excretion goes from
#' 144.9 Tg N (as shipped) to 126.3 Tg N: cattle 64.1 to 72.2, buffalo 11.2
#' to 13.2, poultry 19.5 to 14.4, swine 14.4 to 12.8, sheep 15.4 to 5.1 and
#' goats 13.1 to 3.3 Tg N. Tier 1 manure N2O goes from 2.151 to 1.962 Tg. The
#' sheep and goat drop is the edition's: Table 10.19 (Updated) takes their
#' rates from GLEAM (0.32 to 0.46 kg N per 1000 kg per day), about a quarter
#' of the 2006 Table 10.19 rates outside North America (sheep 0.85 to 1.17,
#' goats 1.28 to 1.42). FAOSTAT's 2020 Tier 1 figures for the same heads are
#' 22.2 Tg N for sheep and 25.3 for goats, because FAOSTAT takes its rates
#' from the 2006 table (FAOSTAT Livestock Manure methodological note, 2025).
#' This historical comparison uses the explicitly selectable hybrid policy
#' `nex_missing = "as_shipped"`. Every row resolved an IPCC region; missing
#' coefficients were geese and 163 buffalo head in Oceania. The table also
#' lacks a North American buffalo coefficient, but this frozen population
#' contains no affected North American buffalo row.
#' The strict default now aborts on those rows, rather than returning a
#' partial total or silently choosing that hybrid.
#'
#' @section Why the 2019 sheep and goat rates are kept:
#' The default follows the package's 2019 edition precedent. The difference
#' from FAOSTAT is not a transcription error: FAOSTAT uses the 2006 rates.
#' External comparisons give class-specific support, not validation of a
#' global flock-average rate. Lazzari and Schlegel (2025, Agrarforschung
#' Schweiz 16:26-35 and 16:81-89, Table 3) model a 75 kg suckler ewe at
#' 9.55 kg N/yr and a 60 kg dairy goat at 9.26 kg N/yr. These imply 0.35 and
#' 0.42 kg N per 1000 kg per day. Decandia et al. (2011, Options
#' Mediterraneennes A 99:201-209, Table 2) report 15.5 g N/day at 50.6 kg
#' for dry ewes and 16.3 g N/day at 46.2 kg for dry goats (0.31 and 0.35).
#' The physiological scope matters: the same Lazzari sheep table models a
#' dairy ewe producing 500 kg milk annually at 16.07 kg N/yr and 75 kg live
#' weight, implying 0.587, above the Western European IPCC sheep rate 0.36.
#' The supporting sources do not establish regional flock composition.
#' Their corroboration therefore remains provisional and scope-limited,
#' separate from the edition precedent. See decision
#' `whep-tier1-n-excretion-ipcc-2019-rate-times-mass` (whep#601).
#'
#' @source
#'   IPCC. 2019. *2019 Refinement to the 2006 IPCC Guidelines for National
#'   Greenhouse Gas Inventories*, Vol 4, Ch 10, Equation 10.30 (Updated),
#'   p. 10.80, Table 10.19 (Updated), pp. 10.83-10.84, and Table 10A.5
#'   (New), pp. 10.117-10.118 (PDF md5 `c1784e747af9bb307e93f4170c12679a`,
#'   downloaded from `ipcc-nggip.iges.or.jp`). Every rate and mass is a
#'   transcription, read from both the PDF's text layer and its page images.
#'
#' @examples
#' ipcc_n_excretion_tier1
"ipcc_n_excretion_tier1"

#' IPCC 2019 direct N2O emission factors.
#'
#' @description
#' Table 10.21: EF3 values (kg N2O-N per kg N excreted) by manure
#' management system.
#'
#' @format A tibble with `system`, `ef_kg_n2o_n_per_kg_n`.
#'
#' @source Mixed, and not consistently the 2019 Refinement's Table 10.21.
#'   Verified against both editions of Vol 4, Ch 10, Table 10.21:
#'   - Matching both editions: liquid/slurry with crust 0.005, in-vessel
#'     composting 0.006, poultry with and without litter 0.001.
#'   - Matching the 2006 Guidelines but not the 2019 Refinement: solid
#'     storage 0.005 (2019: 0.010), static-pile composting 0.006
#'     (2019: 0.010), passive-windrow composting 0.01 (2019: 0.005),
#'     anaerobic digester 0 (2019: 0.0006).
#'   - Matching neither edition: daily spread 0.01 and liquid/slurry
#'     without crust 0.002 and uncovered anaerobic lagoon 0.001 (all three
#'     are 0 in both editions), dry lot 0.005 (0.02 in both),
#'     intensive-windrow composting 0.006 (2019: 0.005; 2006: 0.1).
#'   Pasture/range/paddock is not in Table 10.21 in either edition, which
#'   defers it to Ch 11. Its stored 0.01 is the 2006 Ch 11 Table 11.1
#'   EF3PRP,SO for sheep and other animals; the 2019 Refinement's Table 11.1
#'   (Updated) gives 0.004 for cattle, poultry and pigs and 0.003 for sheep
#'   and other animals.
#'   Four further rows are WHEP composite or fallback labels with no
#'   counterpart system in Table 10.21 of either edition, so no published
#'   value backs them: `"Liquid/Slurry"` 0.002 (the published liquid/slurry
#'   EF3 is 0.005 with a crust and 0 without; 0.002 is the pit-storage
#'   value), `"Solid Storage and Dry Lot"` 0.005 (the 2006 solid-storage
#'   value, while dry lot is 0.02 in both editions), `"Burned for Fuel"` 0
#'   (both editions give no EF3 here and report those emissions under fuel
#'   combustion or waste incineration instead) and `"Other"` 0.005.
#'   **Assumed, unverified.** Since whep#601 the manure engine reads the
#'   as-published 2019 EF3 in [ipcc_manure_ef3] by default; this table backs
#'   only that dataset's `"as_shipped"` edition.
#'
#' @examples
#' ipcc_2019_n2o_ef_direct
"ipcc_2019_n2o_ef_direct"

#' IPCC Tier 1 enteric emission factors, as published.
#'
#' @description
#' Tier 1 enteric fermentation emission factors (kg CH4/head/yr) as the 2019
#' Refinement publishes them, which the `ipcc_2019_enteric_ef_*` tables did
#' not hold (whep#601). Tier 1 enteric CH4 reads this table by default; the
#' `enteric_ef_source` manure-engine option selects it (`"ipcc_2019"`) or
#' the older tables (`"as_shipped"`), see [manure_engine_options].
#'
#' A category has one of three shapes:
#' - **regional** (`region` is an IPCC region, `productivity == "All"`):
#'   dairy cattle, other cattle and buffalo, Table 10.11 (Updated). Only the
#'   Tier 1 column is carried; the high/low productivity rows the table adds
#'   for five regions are Tier 1a, which needs the head count split by
#'   productivity system. North America and Oceania publish no buffalo
#'   factor ("no buffalo herds").
#' - **split by productivity** (`region == "All"`, `productivity` `"High"` or
#'   `"Low"`): sheep, goats and swine, Table 10.10 (Updated). Its footnote 1
#'   says that "for all regions other than North America, Europe and Oceania
#'   the Tier 1 default values are the low productivity EFs", so Tier 1 takes
#'   `"High"` in North America, Western Europe, Eastern Europe and Oceania
#'   and `"Low"` in every other IPCC region.
#' - **flat** (`region == "All"`, `productivity == "All"`): horses, camels,
#'   mules and asses, and the deer, ostrich and llama/alpaca rows of the same
#'   table.
#'
#' Poultry has no row: both editions say "insufficient data for
#' calculation". A row the edition prices at nothing -- poultry, buffalo in
#' North America or Oceania, or a regional or productivity-split species on a
#' row whose IPCC region does not resolve -- keeps the as-shipped factor, and
#' `method_enteric` says so (`enteric_ef_as_shipped_fallback`).
#'
#' @format A tibble with one row per `edition`, `region`, `category` and
#'   `productivity`:
#'   - `edition`: `"ipcc_2019"`.
#'   - `region`: IPCC Tier 1 region, or `"All"`.
#'   - `category`: `"Dairy Cattle"`, `"Other Cattle"`, `"Buffalo"` or a
#'     general species name.
#'   - `productivity`: `"All"`, `"High"` or `"Low"`.
#'   - `ef_kg_head_yr`: emission factor, kg CH4 per head per year.
#'   - `ipcc_table`: the table the value was read from.
#'
#' @section Measured effect:
#' On FAOSTAT 2020 heads at national grain, Tier 1 enteric CH4 goes from
#' 110.8 Tg (as shipped) to 125.3 Tg: cattle 78.58 to 90.98 Tg, buffalo
#' 11.21 to 16.55 Tg, sheep 10.30 to 7.31 Tg (low productivity outside the
#' four high regions), swine 1.41 to 1.08 Tg and goats 5.47 to 5.56 Tg.
#' Every row resolved an IPCC region; the only fallback rows were poultry
#' and 163 buffalo head in North America and Oceania.
#'
#' @source
#'   IPCC. 2019. *2019 Refinement to the 2006 IPCC Guidelines for National
#'   Greenhouse Gas Inventories*, Vol 4, Ch 10, Table 10.10 (Updated),
#'   p. 10.38, and Table 10.11 (Updated), pp. 10.40-10.43 (PDF md5
#'   `c1784e747af9bb307e93f4170c12679a`, downloaded from
#'   `ipcc-nggip.iges.or.jp` and checksummed on 2026-10-07). Every value is a
#'   transcription.
#'
#' @examples
#' ipcc_enteric_ef_tier1
"ipcc_enteric_ef_tier1"

#' IPCC direct manure N2O emission factors (EF3), by edition.
#'
#' @description
#' EF3 (kg N2O-N per kg N) for the six manure-management labels WHEP's
#' manure engine carries, in two editions. The `ef3_source` option of the
#' manure engine (see [manure_engine_options]) and of
#' [apply_management_losses()] selects one; `"ipcc_2019"` is the default.
#'
#' - `"ipcc_2019"`: the 2019 Refinement, Vol 4, Ch 10, Table 10.21
#'   (Updated): daily spread 0, solid storage 0.010, uncovered anaerobic
#'   lagoon 0, poultry manure with litter 0.001. Liquid/slurry is published
#'   as 0.005 with a natural crust, 0 without and 0.005 covered; the first
#'   two are carried as `"Liquid/Slurry - With Crust"` and
#'   `"Liquid/Slurry - No Crust"`, and the engine's single `"Liquid/Slurry"`
#'   label takes their mix at the crust share the `slurry_crust` option
#'   selects: `"half"` (default, 0.0025), `"none"` (0) or `"all"` (0.005).
#'   Half is GLEAM 2.0's assumption: Supplement S1 footnotes the
#'   "Liquid slurry*" of its pig and chicken tables (Tab. 4.8-4.11) "50% of
#'   this manure management system is assumed to present natural crust". Its
#'   cattle and buffalo tables (Tab. 4.2-4.6) state no share, so the half is
#'   extended to them by assumption. Pasture/range/paddock is
#'   deferred to Ch 11, whose Table 11.1 (Updated) gives the aggregated
#'   EF3PRP 0.004 for "cattle (dairy, non-dairy and buffalo), poultry and
#'   pigs" (`animal_class == "cattle_poultry_pigs"`) and 0.003 for "sheep
#'   and 'other animals'" (`"sheep_other"`), the chapter listing goats,
#'   horses, mules, donkeys, camels, reindeer and camelids as other animals.
#'   Its disaggregated wet/dry pair (0.006 / 0.002) needs a moisture regime
#'   per row and is not carried.
#' - `"as_shipped"`: the values the engine read before whep#601, a crosswalk
#'   onto [ipcc_2019_n2o_ef_direct], which holds 2006 and unpublished values
#'   (see its `@source`). Its `"Liquid/Slurry"` 0.002 is not the no-crust
#'   value (both editions print 0 for that) but the EF3 of pit storage below
#'   animal confinements. `slurry_crust` does not apply to it. Kept so earlier
#'   figures stay reproducible.
#'
#' `"Solid Storage"` also carries GLEAM's dry-lot shares (see
#' [regional_mms_distribution]), which Table 10.21 prices at 0.02, not 0.010.
#'
#' @format A tibble with one row per `edition`, `mms_type` and
#'   `animal_class`:
#'   - `edition`: `"ipcc_2019"` or `"as_shipped"`.
#'   - `mms_type`: manure-management system label, plus the two published
#'     liquid/slurry crust rows of the 2019 edition.
#'   - `animal_class`: `"all"`, or for 2019 pasture `"cattle_poultry_pigs"`
#'     or `"sheep_other"`.
#'   - `ef3`: kg N2O-N per kg N.
#'   - `ipcc_system`: the published row (or the shipped table's row) the
#'     value was read from.
#'
#' @section Measured effect:
#' On FAOSTAT 2020 heads at national grain, Tier 1 direct manure N2O goes
#' from 1.523 Tg (as shipped) to 1.178 Tg, almost all of it the pasture
#' factor (0.010 to 0.004 / 0.003): keeping pasture at 0.010 would give
#' 1.830 Tg. The liquid/slurry crust share moves it between 1.120 Tg
#' (`"none"`) and 1.236 Tg (`"all"`). In [apply_management_losses()], which
#' carries no management N2O on the grazing stream, the 2019 edition moves
#' the nitrogen applied to land by -1.4 to +0.6 percent per species under
#' the Global split.
#'
#' @source
#'   IPCC. 2019. *2019 Refinement to the 2006 IPCC Guidelines for National
#'   Greenhouse Gas Inventories*, Vol 4, Ch 10, Table 10.21 (Updated),
#'   pp. 10.91-10.93 (PDF md5 `c1784e747af9bb307e93f4170c12679a`), and Vol 4,
#'   Ch 11, Table 11.1 (Updated), p. 11.13 (PDF md5
#'   `06c11d4f5a2b729564f8b3bd1ba11824`). Both downloaded from
#'   `ipcc-nggip.iges.or.jp` and checksummed on 2026-10-07.
#'
#' @examples
#' ipcc_manure_ef3
"ipcc_manure_ef3"

#' IPCC Ym values.
#'
#' @description
#' Methane conversion rate (% GE) by species and feed situation.
#' - Cattle feedlot (>90% concentrate): 3.0%.
#' - Sheep: a single 6.7%, irrespective of feed quality (no
#'   body-weight split).
#'
#' @format A tibble with `category`, `feed_situation`,
#'   `ym_percent`, `ym_uncertainty`.
#'
#' @source Mixed across editions.
#'   - Sheep 6.7% and goats 5.5% are the 2019 Refinement, Vol 4, Ch 10,
#'     Table 10.13 (Updated).
#'   - Cattle and buffalo 6.5% on pasture/range and mixed rations are the
#'     2006 Guidelines Table 10.12, which gives 6.5% for every non-feedlot
#'     cattle and buffalo class. The 2019 Refinement's Table 10.12 (Updated)
#'     resolves cattle and buffalo Ym by production level and feed
#'     digestibility instead: 5.7 / 6.0 / 6.3 / 6.5 for dairy cows by yield
#'     class, 7.0 for >75 percent forage non-dairy, 6.3 for mixed rations,
#'     4.0 for grain feedlots and 3.0 for steam-flaked-corn feedlots. The
#'     stored feedlot 3.0% is therefore the 2006 ">=90 percent concentrate"
#'     value, which in the 2019 Refinement applies only to the
#'     steam-flaked-corn case.
#'   - Camels 5.0% appears in no IPCC table. Both editions instead direct
#'     compilers to reuse the other-cattle or buffalo Ym for camels, which
#'     would be 6.5%. **Assumed, unverified.**
#'   Tracked in whep#601.
#'
#' @examples
#' ipcc_2019_ym
"ipcc_2019_ym"

#' IPCC 2019 Bo values (Table 10.16A).
#'
#' @description
#' Maximum CH4 producing capacity of manure
#' (m3 CH4/kg VS). Dairy cattle (0.24) differs from
#' other cattle (0.18).
#'
#' @format A tibble with `category`, `bo_m3_kg_vs`.
#'
#' @source IPCC 2019 Refinement, Vol 4, Ch 10, Table 10.16A (Updated). That
#'   edition has no Table 10.16: its list of tables jumps from Table 10.15
#'   (Updated), the per-head manure CH4 factors for deer, reindeer, rabbits,
#'   ostrich and fur-bearing animals, straight to Table 10.16A. Table 10.16
#'   is the 2006 Guidelines' number for that deer/reindeer/rabbit/fur-bearing
#'   table (0.22/0.36/0.08/0.68 kg CH4 head-1 yr-1, no ostrich row), and the
#'   2006 edition has no Bo table at all -- its Bo defaults live in Annex
#'   10A.2. Every row matches its high-productivity column except
#'   `"Swine - Breeding"` 0.27: Table 10.16A publishes one swine Bo
#'   (0.48 North America, 0.45 other high-productivity regions, 0.29 low
#'   productivity) and the 2006 Annex 10A.2 derivation tables give breeding
#'   swine the same Bo as market swine, so 0.27 appears in neither edition;
#'   it coincides with the North American *market swine volatile-solids
#'   rate* of 0.27 kg VS head-1 day-1 in 2006 Annex 10A.2. `"Other Cattle"`
#'   0.18 is the Western European non-dairy column (North America is 0.19,
#'   Eastern Europe and Oceania 0.17). Tracked in whep#601.
#'
#' @examples
#' ipcc_2019_bo
"ipcc_2019_bo"

#' IPCC 2019 Cfi values (Table 10.4).
#'
#' @description
#' Net energy maintenance coefficients (MJ/day/kg^0.75).
#' Dairy (lactating) cattle use 0.386; non-dairy 0.322.
#'
#' @format A tibble with `category`, `subcategory`,
#'   `cfi_mj_day_kg075`.
#'
#' @source IPCC 2019 Refinement, Vol 4, Ch 10, Table 10.4 (Updated), which
#'   repeats the 2006 Guidelines values and adds the goat row (0.315). Two
#'   rows published in both editions are absent here, and the
#'   `"Non-lactating/Bulls"` row conflates them: intact bulls take 0.370,
#'   not the 0.322 of non-lactating cows, steers and juveniles, and lambs
#'   under one year take 0.236 rather than the 0.217 of mature sheep.
#'   Tracked in whep#601.
#'
#' @examples
#' ipcc_2019_cfi
"ipcc_2019_cfi"

# IPCC 2006 Tables ----

#' IPCC 2006 Tier 1 enteric emission factors.
#'
#' @description
#' Table 10.11 (2006): Tier 1 regional EFs for enteric
#' fermentation, with the non-cattle species of Table 10.10 appended
#' under a `"Global"` region.
#'
#' @format A tibble with `region`, `category`,
#'   `ef_kg_head_yr`.
#'
#' @source IPCC 2006, Vol 4, Ch 10, Table 10.11 for cattle and Table 10.10
#'   (developed-countries column) for the non-cattle rows. Two departures
#'   from the published table: Oceania dairy cattle is stored as 90 where
#'   Table 10.11 gives 100, and the published table groups Africa **and**
#'   the Middle East in one row (46 dairy / 31 other) which is repeated here
#'   as two regions. The Indian Subcontinent row of Table 10.11
#'   (58 dairy / 27 other) is absent. Tracked in whep#601.
#'
#' @examples
#' ipcc_2006_enteric_ef
"ipcc_2006_enteric_ef"

#' IPCC 2006 Tier 1 manure emission factors.
#'
#' @description
#' Table 10.14 (2006): Tier 1 regional EFs for manure CH4.
#'
#' @format A tibble with `region`, `category`,
#'   `ef_kg_head_yr`, `temp_zone`.
#'
#' @source IPCC 2006, Vol 4, Ch 10, Table 10.14 for cattle, swine and
#'   buffalo and Table 10.15 for sheep, goats and poultry. Table 10.14 is
#'   resolved per degree Celsius, and the value taken for a `temp_zone` is
#'   not always the bound of that class, nor always present in the row:
#'   North American dairy cows 53 is the 12 degree column rather than the 48
#'   of the cool class, North American other cattle 2 is the 15 degree value
#'   where the whole cool class of that row is 1, Asian dairy cows 16 is the
#'   18 degree column rather than the 31 of the warm class, Latin American
#'   dairy cows 1 is the cool value where the warm class gives 2, and Western
#'   European dairy cows 20 appears in no column of that row (its cool value
#'   is 21).
#'   Tracked in whep#601.
#'
#' @examples
#' ipcc_2006_manure_ef
"ipcc_2006_manure_ef"

#' IPCC 2006 MCF by temperature.
#'
#' @description
#' Table 10.17 (2006): MCF values by MMS type and
#' annual temperature.
#'
#' @format A tibble with `system`, `temp_c`, `mcf_percent`.
#'
#' @source Loosely IPCC 2006, Vol 4, Ch 10, Table 10.17, but re-resolved
#'   onto a 10/15/20/25 degree Celsius grid the published table does not
#'   use, and the `temp_c == 25` value of every one of the four rows appears
#'   in no column of Table 10.17. Verified against the published table:
#'   - Liquid/slurry is the only row Table 10.17 resolves per degree, as
#'     17/19/20/22/25/27 percent for 10 to 15 degrees rising to 65 percent
#'     at 25 (without a natural crust cover). Stored 17 is its 10 degree
#'     column, but 25 is the 14 degree column rather than the 27 of 15
#'     degrees, 35 is the 18 degree column rather than the 42 of 20 degrees,
#'     and 48 is in no column at all (46 at 21 degrees, 50 at 22).
#'   - Pasture/range/paddock, daily spread and solid storage are published
#'     only by climate class -- 1.0/1.5/2.0, 0.1/0.5/1.0 and 2.0/4.0/5.0
#'     percent for cool/temperate/warm. Stored 10 and 15 degrees take the
#'     cool and temperate figures, but 20 degrees takes the warm figure
#'     although 20 degrees falls inside the published temperate class, and
#'     25 degrees takes 2.5, 1.5 and 6 percent, none of which the table
#'     publishes. **Assumed, unverified.**
#'   No function in `R/` reads this object -- the Tier 2 manure path uses
#'   [climate_mcf] and the Tier 1 path [ipcc_2019_mcf_manure] -- so nothing
#'   published depends on it. Tracked in whep#601.
#'
#' @examples
#' ipcc_2006_mcf_temp
"ipcc_2006_mcf_temp"

# IPCC Tier 2 Parameters ----

#' Tier 2 energy coefficients.
#'
#' @description
#' Coefficients for IPCC Tier 2 GE calculation including
#' Cfi (maintenance), Ca (activity), Cp (pregnancy),
#' Cw (work), and energy content of weight gain. Now
#' includes `subcategory` column to differentiate dairy
#' (lactating) vs non-dairy cattle.
#'
#' @format A tibble with columns:
#' \describe{
#'   \item{category}{Species (Cattle, Buffalo, Sheep, etc.).}
#'   \item{subcategory}{Dairy, Non-Dairy, or All.}
#'   \item{cfi_mj_day_kg075}{NEm coefficient (MJ/day/kg^0.75).}
#'   \item{ca_pasture}{Activity coefficient for grazing.}
#'   \item{ca_feedlot}{Activity coefficient for confined.}
#'   \item{cp}{Pregnancy coefficient.}
#'   \item{cw}{Work coefficient.}
#'   \item{energy_content_gain_mj_kg}{Energy per kg gain.}
#' }
#'
#' @source IPCC 2019 Refinement, Vol 4, Ch 10, Eq 10.3-10.16, with
#'   `cfi_mj_day_kg075` from Table 10.4 (Updated) and `ca_pasture` from
#'   Table 10.5 (Updated). Sheep and goats take their own rows in both
#'   tables and must not be conflated: Cfi is 0.217 for sheep older than
#'   one year and 0.315 for goats, and Ca is 0.0107 for sheep grazing flat
#'   pasture and 0.019 for lowland goats. Neither goat value exists in the
#'   2006 Guidelines, whose Table 10.4 has no goat row at all. `ca_pasture`
#'   takes the lowland/flat-pasture value as the global default; the
#'   published hill and mountain goat coefficient (0.024) is not stored and
#'   must be supplied per row by the caller.
#'
#' @examples
#' ipcc_tier2_energy_coefs
"ipcc_tier2_energy_coefs"

#' Tier 2 Ym values.
#'
#' @description
#' Methane conversion rate by species and feed situation
#' for Tier 2 enteric CH4. Includes feedlot distinction
#' and sheep body weight differentiation.
#'
#' @format A tibble with `category`, `feed_situation`,
#'   `ym_percent`.
#'
#' @source IPCC 2019 Refinement, Vol 4, Ch 10, Table 10.12.
#'
#' @examples
#' ipcc_tier2_ym_values
"ipcc_tier2_ym_values"

#' Tier 2 Bo values.
#'
#' @description
#' Maximum CH4 producing capacity by detailed category.
#' Dairy cattle 0.24 vs other cattle 0.18. Under the default
#' `mcf_source = "ipcc_2019"` these price every manure stream except
#' pasture/range/paddock, which takes the 0.19 the Refinement pairs with its
#' pasture MCF (see [climate_mcf_ipcc], whep#1137).
#'
#' @format A tibble with `category`, `bo_m3_kg_vs`.
#'
#' @source IPCC 2019 Refinement, Vol 4, Ch 10, Table 10.16.
#'
#' @examples
#' ipcc_tier2_bo_values
"ipcc_tier2_bo_values"

#' Tier 2 manure ash content.
#'
#' @description
#' Ash content of manure as percent of dry matter,
#' used in VS calculation (Eq 10.24).
#'
#' @format A tibble with `category`, `ash_percent`.
#'
#' @source IPCC 2019 Refinement, Vol 4, Ch 10.
#'
#' @examples
#' ipcc_tier2_manure_ash
"ipcc_tier2_manure_ash"

#' Tier 2 nitrogen retention fractions.
#'
#' @description
#' Fraction of N intake retained in animal products.
#' Dairy cattle 0.20 vs other cattle 0.07.
#'
#' @format A tibble with `category`, `n_retention_frac`.
#'
#' @source IPCC 2019 Refinement, Vol 4, Ch 10, Table 10.20.
#'
#' @examples
#' ipcc_tier2_n_retention
"ipcc_tier2_n_retention"

#' Default production parameters.
#'
#' @description
#' Default values for fat%, protein%, lactose%, weight gain,
#' work hours, and pregnancy fraction by species.
#'
#' [estimate_energy_demand()] applies the weight gain to growing cohorts only
#' and the pregnancy fraction to mature-female cohorts only: following IPCC
#' 2019 Vol 4 Ch 10 (pp. 10.18, 10.28), mature animals have no net weight
#' gain over a year and only mature females gestate. Beef breeding cows take
#' the regional IPCC 2019 Table 10A.2 rate instead of the `"Other Cattle"`
#' value of 0. The `cohort_life_stage` and `method_pregnancy` columns of its
#' output record which rule applied.
#'
#' @format A tibble with columns:
#' \describe{
#'   \item{category}{Species or animal class.}
#'   \item{fat_percent}{Milk fat content (percent).}
#'   \item{protein_percent}{Milk protein content (percent).}
#'   \item{lactose_percent}{Milk lactose content (percent).}
#'   \item{weight_gain_kg_day}{Average daily weight gain of a growing
#'     animal (kg/day).}
#'   \item{work_hours_day}{Hours of draft work per day.}
#'   \item{pregnant_fraction}{Fraction of mature females giving birth in a
#'     year.}
#' }
#'
#' @source NRC 2001; IPCC 2019, Vol 4, Ch 10.
#'
#' @examples
#' livestock_production_defaults
"livestock_production_defaults"

#' Feed characteristics by diet quality.
#'
#' @description
#' DE%, NDF%, GE content, and crude protein percentage
#' for High/Medium/Low diet quality levels.
#'
#' @format A tibble with `diet_quality`, `de_percent`,
#'   `ndf_percent`, `ge_content_mj_kg_dm`, `cp_percent`.
#'
#' @source IPCC 2019, Vol 4, Ch 10.
#'
#' @examples
#' feed_characteristics
"feed_characteristics"

#' Climate-zone MCF values.
#'
#' @description
#' Methane Conversion Factors by MMS type and climate zone
#' (Cool/Temperate/Warm).
#'
#' @format A tibble with `mms_type`, `climate_zone`,
#'   `mcf_percent`.
#'
#' @source Predominantly the 2006 Guidelines, Vol 4, Ch 10, Table 10.17,
#'   **not** the 2019 Refinement, and with the same provenance profile as
#'   [ipcc_2019_mcf_manure], which holds the same values under the Tier 1
#'   system labels. Since whep#1022 this object is **no longer the default**
#'   the Tier 2 path reads: `.calc_manure_ch4_tier2()` weights the
#'   `edition == "ipcc_2019"` rows of [climate_mcf_ipcc] by the manure-system
#'   mix, and this table is reached only with `mcf_source = "as_shipped"`.
#'   Verified against both editions:
#'   - Matching both: daily spread 0.1/0.5/1.0, solid storage 2.0/4.0/5.0,
#'     poultry manure 1.5 and burned for fuel 10.
#'   - The 2006 edition only: pasture/range/paddock 1.0/1.5/2.0, against a
#'     single 0.47 percent in the 2019 Refinement.
#'   - Derived from the 2006 per-degree rows, but not at the class midpoints
#'     (`12`/`20`/`27` C in [climate_mcf_ipcc]): liquid/slurry 17/35/80 uses
#'     the `<=10`, `18`, and `>=28` C columns (rather than 20/42/78), and
#'     anaerobic lagoon 66/73/80 uses the `<=10`, `14`, and `>=27` C columns
#'     (rather than 70/78/80).
#'   - Matching neither edition: dry lot 1.5/2.5/4.0 (both give 1.0/1.5/2.0)
#'     and the single all-climate values for intensive-windrow composting
#'     0.5 and passive-windrow composting 1.0, which both editions resolve
#'     by climate (2006 gives 0.5/1.0/1.5 for each; the 2019 Refinement
#'     0.5/1.0/1.5 and 1.0/2.0/2.5). `"Anaerobic Digester"` 0 is published
#'     by neither: 2006 gives the range 0-100 percent and requires a
#'     calculation, the 2019 Refinement six leakage-and-storage classes
#'     spanning 1.00 to 13.17 percent. **Assumed, unverified.**
#'
#'   Only six of the eleven systems here are reachable on the live path:
#'   [regional_mms_distribution] routes manure to daily spread, solid storage,
#'   liquid/slurry, the anaerobic lagoon, pasture/range/paddock and poultry
#'   manure, and `.calc_weighted_mcf()` aborts on any label outside that set.
#'   So the dry-lot, composting, burned-for-fuel, and anaerobic-digester cells
#'   enter no published number today, and the four rows keyed `climate_zone`
#'   `"All"` are unreachable for a second reason: the MCF join is on
#'   `(mms_type, climate_zone)` and never asks for `"All"`. The cells that both
#'   are live and depend on the edition are pasture/range/paddock,
#'   liquid/slurry and the anaerobic lagoon. [climate_mcf_ipcc] carries the
#'   as-published alternative for each and now supplies the default.
#'
#'   Tracked in whep#601 and whep#1022.
#'
#' @examples
#' climate_mcf
"climate_mcf"

#' As-published MCF alternatives to [climate_mcf].
#'
#' @description
#' Methane conversion factors transcribed from Table 10.17 of each IPCC
#' edition, over the same `mms_type` / `climate_zone` key space as
#' [climate_mcf] so that either can be substituted for it. Selected with the
#' `mcf_source` manure-engine option (see [manure_engine_options]). Since
#' whep#1022 the `edition == "ipcc_2019"` rows are the **default**: the 2019
#' Refinement is the current IPCC guidance, and the six cells of
#' [climate_mcf] whose provenance could not be established should not be what
#' ships. [climate_mcf] stays reachable as `mcf_source = "as_shipped"` so an
#' older run can be reproduced.
#'
#' Six cells of [climate_mcf] match no published IPCC value, and all four
#' `mms_type` labels that carry them (dry lot, both composting rows, and the
#' anaerobic digester) are unreachable on the live Tier 2 path, because
#' [regional_mms_distribution] routes manure to only six systems and none of
#' them is one of those. The cells that *are* live and edition-dependent are
#' pasture/range/paddock, liquid/slurry and the anaerobic lagoon, and it is
#' those three that the default change moves.
#'
#' @format A tibble with columns:
#' \describe{
#'   \item{edition}{`"ipcc_2006"` or `"ipcc_2019"`, the two values the
#'     `mcf_source` option takes.}
#'   \item{mms_type}{Manure-management system, in the [climate_mcf]
#'     vocabulary, plus the six 2019 anaerobic-digester classes.}
#'   \item{climate_zone}{`"Cool"`, `"Temperate"` or `"Warm"`.}
#'   \item{mcf_percent}{Methane conversion factor (percent of `Bo`
#'     achieved). `NA` where the edition publishes no default -- the 2006
#'     anaerobic digester, which is "0-100 percent, calculate".}
#'   \item{paired_bo_m3_kg_vs}{The methane potential (`Bo`, m3 CH4 per kg
#'     volatile solids) the edition publishes this MCF together with, or `NA`
#'     where it publishes none and the animal-category `Bo` of
#'     [ipcc_tier2_bo_values] applies. Only the three 2019
#'     pasture/range/paddock rows carry one, 0.19 (whep#1137).}
#' }
#'
#' @section Collapse rules:
#' Neither edition publishes exactly three numbers for every system, so two
#' collapse rules are applied. Both are WHEP choices, stated here because
#' they are not IPCC statements -- and because the 2019 edition is now the
#' default, the second of them is live on every Tier 2 run:
#'
#' * **2006 per-degree rows** (liquid/slurry, uncovered anaerobic lagoon) are
#'   read at the middle column of each temperature class. Table 10.15 of the
#'   same chapter defines the classes as Cool below 15 C, Temperate 15 to
#'   25 C and Warm above 25 C, and Table 10.17 groups its 19 per-degree
#'   columns the same way, so the middle columns are 12 C, 20 C and 27 C.
#'   Liquid/slurry takes the "without natural crust cover" series and the
#'   optional 40 percent crust reduction is not applied.
#' * **2019 sub-zone rows** are the unweighted mean over the sub-zones the
#'   Refinement itself groups into each of Cool (Cool Temperate Moist, Cool
#'   Temperate Dry, Boreal Moist, Boreal Dry), Temperate (Warm Temperate
#'   Moist, Warm Temperate Dry) and Warm (Tropical Montane, Tropical Wet,
#'   Tropical Moist, Tropical Dry). Liquid/slurry is read at the 6-month
#'   retention time, which is the Refinement's own default where retention
#'   time is unknown (Table 10.17 footnote 1).
#'
#' @section The 2019 pasture value is half of a pair:
#' The Refinement's single 0.47 percent for pasture, range and paddock is
#' **not** a drop-in replacement for the 2006 triple. Section 10.4.2 of the
#' same chapter (p. 10.66) states that it "must be used in conjunction with a
#' single B0 value of 0.19 m3 CH4 kg-1 of VS excreted", and that this pair
#' "was judged by the expert panel to be more accurate than emission factors
#' estimated from regionally based MCFs and animal category based B0";
#' footnote 2 of Table 10.17 (Updated) (p. 10.70) repeats that pasture MCFs
#' "must always be used in conjunction with a B0 value of 0.19", and Annex
#' 10B.6 (p. 10.164) derives the pair from grazing measurements on cattle and
#' sheep, finding no significant difference by climate zone or animal
#' category. The pair is carried in `paired_bo_m3_kg_vs`.
#'
#' Since whep#1137 the Tier 2 kernel honours it by default: the
#' `pasture_bo = "paired"` manure-engine option (see [manure_engine_options])
#' prices the pasture stream at 0.19 and every other stream at the
#' animal-category `Bo`, and `pasture_bo = "species"` restores the single
#' per-species `Bo` -- the hybrid the Refinement rejects -- for
#' reproducibility and sensitivity. `method_manure_ch4` records which.
#'
#' Measured on FAOSTAT 2020 heads, national grain, the Temperate default and
#' the Global GLEAM 2.0 manure-management split, the pairing moves global
#' Tier 2 manure CH4 by **+0.033 percent** (14.3353 to 14.3401 Tg): goats
#' +1.1 percent (`Bo` 0.18, pasture a fifth of their weighted MCF), buffalo
#' +0.84 percent (`Bo` 0.10, pasture under 1 percent of theirs), cattle
#' -0.07 percent and sheep unchanged (`Bo` 0.19 already). Horses, mules and
#' asses and camels, whose `Bo` is furthest from 0.19, reach no Tier 2 CH4
#' in that run. The +30.5 percent buffalo figure first quoted in whep#1137
#' was measured under the placeholder split that whep#958 replaced, which
#' sent 60 percent of buffalo manure to pasture.
#'
#' @section What the table cannot hold:
#' The 2019 Refinement resolves the anaerobic digester into **six**
#' leakage-and-storage classes spanning 1.00 to 13.17 percent, so no single
#' `"Anaerobic Digester"` MCF exists to ship. They are carried as six
#' distinct `mms_type` values rather than flattened to one number, and no
#' shipped MMS vocabulary selects one: which class a country's digesters
#' belong to is an inventory input WHEP does not have (whep#1022). In the
#' ingested GLEAM 2.0 Supplement S1 tables (Tables 4.2 to 4.11), non-zero
#' anaerobic digester shares appear only for swine, which takes Tier 1 CH4 in
#' WHEP and does not read this table, and are zero for cattle, buffalo, sheep,
#' goats, and poultry. The 2006 digester is `NA` for the same reason: that
#' edition publishes a 0 to 100 percent range and requires the compiler to
#' evaluate its Formula 1.
#'
#' @source
#'   IPCC. 2006. *2006 IPCC Guidelines for National Greenhouse Gas
#'   Inventories*, Vol 4, Ch 10, Table 10.17 "MCF values by temperature for
#'   manure management systems", pp. 10.44-10.47 (PDF md5
#'   `97b97e8d0e4ca101c77fac2d63a0cb86`).
#'
#'   IPCC. 2019. *2019 Refinement to the 2006 IPCC Guidelines for National
#'   Greenhouse Gas Inventories*, Vol 4, Ch 10, Table 10.17 (Updated)
#'   "Methane conversion factors for manure management systems",
#'   pp. 10.68-10.70 (PDF md5 `c1784e747af9bb307e93f4170c12679a`).
#'
#'   Both PDFs re-downloaded from `ipcc-nggip.iges.or.jp` and checksummed on
#'   2026-09-08. Every cell here was read off them; the collapse rules above
#'   are the only step that is not a transcription.
#'
#' @examples
#' climate_mcf_ipcc
"climate_mcf_ipcc"

#' Regional MMS distribution.
#'
#' @description
#' Fraction of manure managed in each manure-management system (MMS) by region
#' and species, in two selectable halves: the GLEAM 2.0 ingest that the manure
#' engines read by default, and the unsourced placeholder it replaced.
#'
#' @format A tibble with `source`, `region`, `species`, `mms_type`, `fraction`
#'   and `reference`. `source` is either "gleam_2_0" or "placeholder", and is
#'   the value the manure engines' MMS-shares option takes (see
#'   [manure_engine_options]). `reference` cites each row. `fraction` sums to
#'   one within every `(source, region, species)`. `region` is the IPCC label
#'   vocabulary `.add_ipcc_region()` emits, plus a "Global" fallback.
#'
#' @source
#' `source == "gleam_2_0"` is ingested from Tables 4.2-4.11 of Supplement S1
#'   to FAO. 2018. *GLEAM Model description, Version 2.0, Revision 5*, July
#'   2018, data reference year 2010 (workbook
#'   <https://www.fao.org/fileadmin/user_upload/gleam/docs/GLEAM_2.0_Supplement_S1.xlsx>,
#'   219715 bytes, md5 `72fd2ea477dfe8b30cd3657b2baa4af1`, re-downloaded from
#'   FAO and verified 2026-09-09; FAO issues no DOI). Those ten tables are the
#'   only published regional MMS shares in any GLEAM release: version 3.0
#'   dropped the family, and its Supplement S1 carries MMS *definitions* only.
#'   The read and the crosswalk are in `data-raw/livestock_coefficients.R`.
#'
#'   The published grain is finer than this table's on three axes at once, so
#'   the ingest is a crosswalk and each of its four choices moves numbers
#'   (whep#958). Stated here, and at the point of use in the builder:
#'
#'   1. **Species collapse.** GLEAM publishes one table per production system;
#'      this table is keyed on `species_gen`. Systems are averaged
#'      **unweighted** within a species and region, counting only the systems
#'      the source publishes a column for. A herd- or manure-weighted mean
#'      would be better and is **not available from the source**: Supplement
#'      S1 publishes herd *parameters* (Tab. 2.4-2.21) and no regional animal
#'      numbers or system shares anywhere. Tab. 4.4 (feedlot cattle) is not
#'      read: GLEAM models the feedlot as a sub-system of the beef herd, so
#'      reading it would give a minority system a third of all cattle manure.
#'      The equal-weight collapse is coarsest for poultry, where the flat
#'      backyard assumption (50 percent pasture, 50 percent daily spread,
#'      identical in all ten regions) gets a third of the weight.
#'   2. **Region collapse.** GLEAM's 10 regions are mapped onto the IPCC
#'      labels `.add_ipcc_region()` emits. Only one pair collides -- the
#'      Russian Federation and Eastern Europe both map to `"Eastern Europe"`
#'      -- and those two published columns are averaged unweighted.
#'   3. **The `Global` row.** GLEAM publishes no global row, and most WHEP
#'      output resolves to `"Global"` (whep#678), so the row carrying the most
#'      weight is the one with no published value. It is the unweighted mean
#'      over the 10 GLEAM regions of the species-collapsed distributions,
#'      counting a region only where the source publishes one, and taken over
#'      the 10 published regions rather than the 9 IPCC labels so that the
#'      Russian Federation and Eastern Europe keep one vote each. **This row
#'      is WHEP-derived, not FAO-published**, and its `reference` says so.
#'   4. **MMS vocabulary.** GLEAM names 14 systems; WHEP's manure chain serves
#'      six labels and only six, in all four tables it reads by MMS name.
#'      Pasture, daily spread, solid storage, liquid slurry, uncovered
#'      anaerobic lagoon and poultry manure with litter map by identity.
#'      Drylot maps to `"Solid Storage"`, following IPCC's own combined "solid
#'      storage and dry lot" category, which [ipcc_2019_n2o_ef_direct] carries
#'      at the same EF3; a separate `"Dry Lot"` label would give a *lower*
#'      methane conversion factor (2.5 against 4.0 percent, Temperate). Pit
#'      storage maps to `"Poultry Manure"` for chickens (a layer deep pit is
#'      IPCC's poultry manure without litter, held at the same EF3 as the
#'      with-litter row) and to `"Liquid/Slurry"` otherwise -- **assumed,
#'      unverified**, as is intensive-windrow composting to `"Solid Storage"`.
#'      Burned for fuel and anaerobic digester are **excluded** and the rest
#'      renormalised: neither has a servable WHEP label, both being in
#'      [climate_mcf] only at the unjoinable `climate_zone == "All"` and in
#'      `manure_loss_fractions.csv` not at all. Excluding them says the
#'      excreted nitrogen passes through the systems that remain, which
#'      overstates those systems; it removes 18.5 percent of published buffalo
#'      shares (dung burnt for fuel), 5.2 percent of swine and 4.1 percent of
#'      cattle, and none of the others.
#'
#'   GLEAM 2.0 publishes no manure-management table for horses, camels or
#'   mules and asses. Those four rows are the placeholder's, retained so the
#'   engine still resolves a split for them, and flagged unsourced in
#'   `reference`.
#'
#' `source == "placeholder"` is the table WHEP shipped before whep#958:
#'   a hardcoded `tribble()` annotated "GLEAM 3.0 / FAO statistics
#'   (simplified)", round to the nearest 5 percentage points, matching no
#'   table of any GLEAM release (whep#921). It is kept selectable so the
#'   values published before the ingest stay reproducible and the sensitivity
#'   to the ingest stays measurable. It is **not** a defensible alternative
#'   estimate.
#'
#'   This object is result-affecting through `.resolve_mms_shares()`: it
#'   weights the Tier 2 manure CH4 methane conversion factor ([climate_mcf])
#'   and the manure direct-N2O emission factor ([ipcc_2019_n2o_ef_direct]) at
#'   both tiers.
#'
#' @examples
#' regional_mms_distribution
"regional_mms_distribution"

#' Temperature adjustment factors for NEm.
#'
#' @description
#' Adjustment multipliers for net energy maintenance
#' under cold stress, thermoneutral, and heat stress
#' conditions.
#'
#' @format A tibble with `temp_range`, `temp_min`,
#'   `temp_max`, `adjustment_factor`.
#'
#' @source NRC 2001; IPCC 2019.
#'
#' @examples
#' temperature_adjustment
"temperature_adjustment"

#' Indirect N2O emission factors.
#'
#' @description
#' Parameters for indirect N2O emissions from manure
#' management: EF4 (volatilization), EF5 (leaching),
#' FracGasMS, FracLeach, one block per IPCC edition. The manure engine reads
#' the block its `indirect_n2o_source` option names (see
#' [apply_management_losses()]); the default is `"ipcc_2019"`.
#'
#' Verified against both editions of Vol 4, Ch 11, Table 11.3 (whep#1245):
#' - `ef4_volatilization` 0.010 in both (aggregated value).
#' - `ef5_leaching` 0.011 in the 2019 Refinement, 0.0075 in the 2006
#'   Guidelines.
#' - `frac_leach` is FracLEACH-(H): 0.24 in the 2019 Refinement, 0.30 in the
#'   2006 Guidelines. Both editions apply it only where leaching occurs (wet
#'   climates in 2019; where the soil water-holding capacity is exceeded in
#'   2006) and take it as zero elsewhere; WHEP applies it everywhere.
#'
#' Until whep#1245 the table cited 2019 while holding the 2006 EF5 and
#' FracLEACH-(H).
#'
#' - `frac_gasm` is FracGASM, the volatilised fraction of organic N applied
#'   and of dung and urine deposited by grazing animals: 0.21 in the 2019
#'   Refinement, 0.20 in the 2006 Guidelines (whep#1365). The default
#'   per-MMS indirect manure N2O prices pasture N at it.
#'
#' `frac_gasms` 0.20 is the same in both blocks and is **assumed,
#' unverified**: Table 10.22 of either edition publishes FracGasMS per animal
#' category and manure system, not one number, and 0.20 equals the 2006
#' FracGASM of Table 11.3 (the 2019 FracGASM is 0.21). Since whep#1365 only
#' the `indirect_n2o_fractions = "single"` form reads it; the default reads
#' the per-system Table 10.22 values instead.
#'
#' @format A tibble with `edition` (`"ipcc_2019"` or `"ipcc_2006"`),
#'   `parameter`, `value`, `description`.
#'
#' @source IPCC 2019 Refinement, Vol 4, Ch 11, Table 11.3 (Updated),
#'   p. 11.26; IPCC 2006 Guidelines, Vol 4, Ch 11, Table 11.3, p. 11.24;
#'   Vol 4, Ch 10, Table 10.22 of either edition for FracGasMS.
#'
#' @examples
#' indirect_n2o_ef
"indirect_n2o_ef"

#' Uncertainty ranges for emission parameters.
#'
#' @description
#' Lower and upper multipliers for key emission
#' parameters (Ym, MCF, Bo, EF_N2O, Nex).
#'
#' @format A tibble with `parameter`, `lower_mult`,
#'   `upper_mult`, `distribution`.
#'
#' @source IPCC 2019 Refinement, Vol 4, Ch 10.
#'
#' @examples
#' uncertainty_ranges
"uncertainty_ranges"

#' Grazing energy coefficients.
#'
#' @description
#' Walking energy cost for grazing animals
#' (MJ/kg body weight/km).
#'
#' @format A tibble with `parameter`, `value_mj_kg_km`,
#'   `source`.
#'
#' @source NRC 2001 (0.00045 Mcal/kg/km converted to MJ).
#'
#' @examples
#' grazing_energy_coefs
"grazing_energy_coefs"

#' Livestock physical constants.
#'
#' @description
#' Named list of physical constants used in livestock
#' emission calculations:
#' - `energy_content_ch4_mj_kg`: 55.65 MJ/kg CH4.
#' - `ch4_density_kg_m3`: 0.67 kg/m3.
#' - `vs_energy_content_mj_kg`: 18.45 MJ/kg DM.
#' - `n_to_n2o`: 44/28 (N to N2O molecular mass ratio).
#' - `days_in_year`: 365.
#' - `default_de_percent`: 65%.
#' - `default_ue_fraction`: 0.04 (urinary energy as fraction of GE).
#' - `ev_wool_mj_kg`: 24.0 MJ/kg clean wool.
#'
#' @format A named list.
#'
#' @source IPCC 2019 Refinement, Vol 4, Ch 10.
#'
#' @examples
#' str(livestock_constants)
"livestock_constants"
