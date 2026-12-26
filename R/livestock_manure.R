#' Manure engine options
#'
#' @description
#' Shared description of the `options` list the IPCC manure engine takes,
#' documented once and inherited by the functions that accept it.
#'
#' @param options A named list of manure-engine options. All but ten
#'   defaults reproduce the behaviour in force before whep#949. The exceptions
#'   are `enteric_ef_source`, `ef3_source`, `slurry_crust` and `nex_source`,
#'   which since whep#601 read the 2019 Refinement's Tier 1 enteric factors,
#'   direct manure N2O EF3 and Tier 1 N excretion and move Tier 1 enteric
#'   CH4, both tiers' direct manure N2O and Tier 1 manure N2O, `mcf_source`, which moved from the shipped table to the 2019
#'   Refinement in whep#1022 and does move Tier 2 manure CH4, `mms_shares`,
#'   which moved from the unsourced placeholder table to the GLEAM 2.0 ingest
#'   in whep#958 and does move both tiers' manure N2O, `pasture_bo`, which
#'   since whep#1137 pairs the 2019 pasture MCF with its published `Bo` and
#'   moves Tier 2 manure CH4, and `tier2_uncovered`, which since whep#1028
#'   gives species with no Tier 2 method their Tier 1 values instead of `NA`,
#'   `indirect_n2o_source`, which since whep#1245 reads the 2019
#'   Refinement's leaching factors and moves both tiers' indirect manure N2O,
#'   and `indirect_n2o_fractions`, which since whep#1365 weights the Table
#'   10.22 fractions over the manure-management split and moves it again.
#'
#'   `indirect_n2o_source` selects the edition of [indirect_n2o_ef] the
#'   indirect manure N2O reads:
#'   * `"ipcc_2019"` (default): EF5 0.011 and FracLEACH-(H) 0.24, from Vol 4,
#'     Ch 11, Table 11.3 (Updated), p. 11.26 of the 2019 Refinement, the
#'     current IPCC guidance and the EF5 the nitrogen balance already uses.
#'   * `"ipcc_2006"`: EF5 0.0075 and FracLEACH-(H) 0.30, from Table 11.3,
#'     p. 11.24 of the 2006 Guidelines. These are the values WHEP shipped
#'     before whep#1245 under a 2019 citation, kept selectable so earlier
#'     figures stay reproducible.
#'
#'   EF4 (0.010) is the same under both. The edition also selects the Ch 11
#'   FracGASM (0.21 in 2019, 0.20 in 2006) the pasture stream is priced at.
#'
#'   `indirect_n2o_fractions` selects which nitrogen fractions the indirect
#'   manure N2O volatilises and leaches:
#'   * `"per_mms"` (default): IPCC 2019 Refinement, Vol 4, Ch 10, Eq. 10.26
#'     and 10.27 (Updated), pp. 10.76-10.77. `FracGasMS` and `FracLeachMS` per
#'     animal category and system, from Table 10.22 (Updated), pp.
#'     10.96-10.97, weighted over the row's own manure-management split, the
#'     same split the direct EF3 is weighted over. Pasture/range/paddock N,
#'     which Table 10.22 does not cover, is priced at the Ch 11 Table 11.3
#'     FracGASM and FracLEACH-(H) (Eq. 11.9 and 11.10) when
#'     `pasture_n2o = "include"`. [build_nitrogen_balance()] and
#'     [calculate_soil_n2o()] also price this grazing N on grassland excreta
#'     rows (`item_cbs_code == 3000`), whereas [build_crop_soil_n2o_extension()]
#'     omits `F_PRP` on purpose so WHEP's GHG footprint counts it once
#'     (whep#1524). The managed-system
#'     fractions are the 2019 table's under either edition, as in
#'     [apply_management_losses()]: the 2006 Table 10.22 leaves most pairs
#'     blank.
#'   * `"single"`: one FracGasMS 0.20 (assumed, unverified) and one
#'     FracLEACH-(H) on all excreted N, the form before whep#1365. Kept so
#'     earlier figures stay reproducible.
#'
#'   `method_manure_n2o` records both choices, e.g.
#'   `indirect_ipcc_2019_per_mms` or `indirect_ipcc_2006_single`.
#'
#'   `pasture_n2o` selects whether direct and indirect N2O from grazing
#'   deposition (`Pasture/Range/Paddock`) are included in `manure_n2o_direct`,
#'   `manure_n2o_indirect` and `manure_n2o_total` (whep#1524):
#'   * `"include"` (default): include the grazing share (priced at IPCC 2019
#'     Vol 4 Ch 11 Table 11.1 `EF3PRP` for direct N2O and Table 11.3
#'     `FracGASM` and `FracLEACH-(H)` for indirect N2O) inside the manure N2O
#'     totals, and also report it apart in `manure_n2o_direct_pasture` and
#'     `manure_n2o_indirect_pasture`. Keeps [build_livestock_ghg_extension()]
#'     complete because [build_crop_soil_n2o_extension()] omits `F_PRP`.
#'   * `"exclude"`: zero the `Pasture/Range/Paddock` share in direct and
#'     indirect manure N2O (`manure_n2o_direct_pasture = 0`,
#'     `manure_n2o_indirect_pasture = 0`) and stamp `pasture_n2o_excluded` in
#'     `method_manure_n2o`. The resulting totals cover managed manure systems
#'     only (IPCC Vol 4 Ch 10 categories `3A2` direct and `3C6` indirect;
#'     UNFCCC CRF `3.B.2`). Use this when combining livestock manure N2O with a
#'     managed-soils chain that prices grazing excreta under IPCC Ch 11
#'     (`3C4`/`3C5`; UNFCCC CRF `3.D`), such as [build_nitrogen_balance()] or
#'     [calculate_soil_n2o()], or when comparing against a
#'     manure-management-only inventory. Manure CH4 is unchanged because IPCC
#'     Ch 10 includes `Pasture/Range/Paddock` CH4 under Manure Management
#'     (`3A2`, CRF `3.B.1`).
#'
#'   `enteric_ef_source` selects the Tier 1 enteric CH4 emission factors.
#'   Although it sits among the manure-engine options, it governs the enteric
#'   path only:
#'   * `"ipcc_2019"` (default): [ipcc_enteric_ef_tier1], the 2019
#'     Refinement's Tables 10.10 and 10.11 (Updated) as published: cattle and
#'     buffalo by IPCC region, and sheep, goats and swine at the productivity
#'     system the Table 10.10 footnote assigns the region (high in North
#'     America, Europe and Oceania, low elsewhere). A row the edition prices
#'     at nothing keeps the as-shipped factor, stamped
#'     `enteric_ef_as_shipped_fallback`.
#'   * `"ipcc_2019_refinement"`: reads the same verified 2019 Refinement Tier 1
#'     factors directly from the versioned CSV
#'     `get_ipcc_2019_refinement_coefs("enteric_ef")` and stamps
#'     `enteric_ef_ipcc_2019_refinement`.
#'   * `"as_shipped"`: [ipcc_2019_enteric_ef_cattle] and
#'     [ipcc_2019_enteric_ef_other], the 2006 Guidelines' factors with four
#'     cells in neither edition, read before whep#601. Kept so earlier figures
#'     stay reproducible.
#'
#'   `method_enteric` records which (`enteric_ef_ipcc_2019`,
#'   `enteric_ef_ipcc_2019_refinement`, or `enteric_ef_as_shipped`). On
#'   FAOSTAT 2020 heads the default raises Tier 1 enteric CH4 from 110.8 to
#'   125.3 Tg. Taking high productivity everywhere instead would give
#'   134.2 Tg, low everywhere 124.2 Tg.
#'
#'   `ef3_source` selects the direct manure N2O emission factors, at both
#'   tiers: `"ipcc_2019"` (default), `"ipcc_2019_refinement"` (reading the
#'   verified CSV `get_ipcc_2019_refinement_coefs("n2o_ef3")`), or
#'   `"as_shipped"`, the legacy edition of [ipcc_manure_ef3].
#'
#'   `ef_edition` is an opt-in paired switch for Tier 1 enteric CH4 and direct
#'   manure N2O emission factors (`NULL` by default, leaving
#'   `enteric_ef_source` and `ef3_source` at their existing defaults). Setting
#'   `ef_edition = "legacy"` selects `"as_shipped"` for both, and
#'   `ef_edition = "ipcc_2019_refinement"` selects `"ipcc_2019_refinement"`
#'   for both; conflicting explicit `enteric_ef_source` or `ef3_source` values
#'   abort with class `whep_manure_options`.
#'
#'   `slurry_crust` sets the share of liquid slurry with a natural crust,
#'   which mixes the 2019 Table 10.21 (Updated) EF3 with a crust (0.005) and
#'   without one (0) into the engine's single `"Liquid/Slurry"` label:
#'   `"half"` (default, 0.0025, GLEAM 2.0's stated assumption for its pig and
#'   chicken slurry, extended to the other species), `"none"` (0) or `"all"`
#'   (0.005). It has no effect under `ef3_source = "as_shipped"`, whose
#'   0.002 is a single row.
#'
#'   `method_manure_n2o` records the EF3 choice (`ef3_ipcc_2019;
#'   slurry_crust_half`, `ef3_ipcc_2019_refinement; slurry_crust_half`, or
#'   `ef3_as_shipped`). On FAOSTAT 2020 heads the default lowers Tier 1 direct
#'   manure N2O from 1.523 to 1.178 Tg.
#'
#'   `nex_source` selects the Tier 1 N excretion per head, which both Tier 1
#'   manure N2O terms scale with:
#'   * `"ipcc_2019"` (default): [ipcc_n_excretion_tier1], the 2019
#'     Refinement's Equation 10.30 (Updated) over the Table 10.19 (Updated)
#'     rate and the Table 10A.5 (New) typical animal mass, by IPCC region. A
#'     missing coefficient aborts by default; see `nex_missing` below.
#'   * `"ipcc_2019_refinement"`: reads the same verified 2019 Refinement
#'     Equation 10.30 derivation directly from the versioned CSV
#'     `get_ipcc_2019_refinement_coefs("n_excretion")`, with explicit `NA` rows
#'     for North America and Oceania buffalo obeying `nex_missing`.
#'   * `"ipcc_2006"`: `whep_coef_table("ipcc_2006_n_excretion_tier1")`, the
#'     2006 Guidelines' Equation 10.30 (Vol. 4, Ch. 10, p. 10.57) over Table
#'     10.19 rates (p. 10.59; 8 regions, with Indian Subcontinent taking the
#'     Asia column) and Annex 10A.2 typical animal masses (Tables 10A-4 to
#'     10A-9, pp. 10.77-10.82), kept selectable for FAOSTAT comparability
#'     (whep#1589). Cells printed as `(not applicable)` (Buffalo in North
#'     America, Oceania and Africa) or `NR` (Developing Poultry in Table 10A-9)
#'     and omitted categories (aggregate Chickens, Geese) remain `NA` and
#'     follow `nex_missing`.
#'   * `"as_shipped"`: [ipcc_2019_n_excretion], per-head values no IPCC table
#'     publishes, read before whep#601. Kept so earlier figures stay
#'     reproducible.
#'
#'   `nex_missing` selects what happens when the selected IPCC table
#'   (`"ipcc_2019"`, `"ipcc_2019_refinement"`, or `"ipcc_2006"`) has no
#'   coefficient for a species and region:
#'   * `"error"` (default): abort with class `whep_missing_nex`; the condition's
#'     `missing_coefficients` tibble identifies input rows, species, region,
#'     category and available population context. No partial result is returned.
#'   * `"as_shipped"`: explicitly request the legacy coefficient for missing
#'     rows, stamped `nex_as_shipped_fallback`. This is a hybrid estimate,
#'     not a pure IPCC-edition result. Rows absent from both tables still abort.
#'
#'   `method_manure_n2o` records which (`nex_ipcc_2019`,
#'   `nex_ipcc_2019_refinement`, `nex_ipcc_2006` or `nex_as_shipped`). On
#'   FAOSTAT 2020 heads the 2019 hybrid lowers Tier 1 N excretion from 144.9
#'   to 126.3 Tg N and Tier 1 manure N2O from 2.151 to 1.962 Tg when
#'   `nex_missing = "as_shipped"` explicitly permits the missing geese and
#'   regional buffalo coefficients in that population.
#'
#'   `mms_shares` selects which half of [regional_mms_distribution] the
#'   split is read from: `"gleam_2_0"` (default) is the GLEAM 2.0 Supplement
#'   S1 Tab. 4.2-4.11 ingest, `"placeholder"` the unsourced table it replaced
#'   in whep#958. The placeholder stays selectable so the values WHEP
#'   published before that ingest remain reproducible and the sensitivity to
#'   it stays measurable; it is not a defensible alternative estimate.
#'
#'   `mms_region` selects how the manure-management split in
#'   [regional_mms_distribution] is keyed:
#'   * `"as_available"` (default): a row uses its own region when the frame
#'     already carries a `region` column, and the `region == "Global"` split
#'     otherwise. Tier 1 resolves a region for the (sourced) per-head
#'     N-excretion table and so takes the region-specific split; Tier 2 carries
#'     no region and so takes the Global one.
#'   * `"resolve"`: the IPCC region is resolved from `polity_code`,
#'     `reporting_polity_code`, or `iso3` (with legacy `area_code` resolved at
#'     Boundary 1) where it is missing, which makes the table's
#'     region-specific rows live on the Tier 2 path too. Opt-in because it
#'     changes which rows of the table apply, not because the rows are
#'     doubtful: since whep#958 they are the GLEAM 2.0 ingest.
#'   * `"global"`: every row takes the `region == "Global"` split, whatever
#'     region column it carries.
#'
#'   `mcf_source` selects which methane conversion factor table the Tier 2
#'   manure CH4 weighting reads:
#'   * `"ipcc_2019"` (default): the matching `edition` rows of
#'     [climate_mcf_ipcc], read off Table 10.17 (Updated) of the 2019
#'     Refinement, which is the current IPCC guidance.
#'   * `"ipcc_2006"`: the matching `edition` rows of [climate_mcf_ipcc], read
#'     off Table 10.17 of the 2006 Guidelines.
#'   * `"as_shipped"`: [climate_mcf], whose live rows are predominantly the
#'     2006 Guidelines Table 10.17 but with six cells that match no published
#'     IPCC value (whep#601, whep#1022). Kept selectable so an older run can
#'     be reproduced; it is no longer the default, because values whose
#'     provenance could not be established should not be what ships.
#'
#'   Neither edition publishes one number per Cool/Temperate/Warm zone for
#'   every system, so both as-published tables apply a stated collapse rule;
#'   see [climate_mcf_ipcc]. Both rules are WHEP's, not the IPCC's, and the
#'   default makes them live. `method_manure_ch4` records the table used.
#'
#'   `pasture_bo` selects the methane potential (`Bo`) the Tier 2 manure CH4
#'   prices the pasture/range/paddock stream at. The 2019 Refinement publishes
#'   its single 0.47 percent pasture MCF as half of a pair that "must always be
#'   used in conjunction with a B0 value of 0.19" (Vol 4, Ch 10, Table 10.17
#'   (Updated) footnote 2, p. 10.70; Section 10.4.2, p. 10.66); the pair is
#'   the `paired_bo_m3_kg_vs` column of [climate_mcf_ipcc] (whep#1137).
#'   * `"paired"` (default): a stream whose MCF row carries a paired `Bo` is
#'     priced at it, every other stream at the animal-category `Bo` of
#'     [ipcc_tier2_bo_values]. Only `mcf_source = "ipcc_2019"` publishes a
#'     pair, so under the other two sources this changes nothing.
#'   * `"species"`: every stream takes the animal-category `Bo`, the
#'     behaviour before whep#1137. Under `"ipcc_2019"` that is the hybrid the
#'     Refinement rejects; kept so the earlier figures stay reproducible and
#'     the sensitivity to the pairing stays measurable.
#'
#'   `method_manure_ch4` records per row which applied (`pasture_bo_paired` or
#'   `pasture_bo_species`) wherever the row has manure on a stream that
#'   carries a published pair.
#'
#'   `climate_source` selects where the climate zone the methane conversion
#'   factors in the MCF table are read at comes from. A `climate_zone` a row
#'   already carries is always used and stamped `climate_from_data`; the option
#'   governs only the rows left without one, whether that is a hole in a
#'   supplied column or a wholly absent column.
#'   * `"assumed"` (default): fill with `assumed_climate_zone`.
#'   * `"from_data"`: abort instead of assuming.
#'
#'   `assumed_climate_zone` is the zone `"assumed"` fills in: `"Cool"`,
#'   `"Temperate"` (default) or `"Warm"`. It is an assumption, not a
#'   measurement; `method_manure_ch4` records per row which of the sources
#'   applied, and this argument exists so the sensitivity to the assumption can
#'   be measured (whep#949).
#'
#'   `tier2_uncovered` says what the Tier 2 path does with a species WHEP has
#'   no Tier 2 method for. The energy balance needs the maintenance and
#'   activity coefficients of Tables 10.4 and 10.5, which
#'   [ipcc_tier2_energy_coefs] ships for cattle, buffalo, sheep and goats
#'   only; the 2019 Refinement itself suggests Tier 1 for camels, horses,
#'   mules and asses and swine and has no enteric method for poultry (Vol. 4
#'   Ch. 10, Table 10.9 (Updated)), and its Tier 2 manure equations for swine
#'   and poultry need a country-specific dry-matter intake (Equation 10.32A)
#'   that WHEP does not hold. Although it sits among the manure-engine
#'   options, it governs the enteric path too.
#'   * `"tier1"` (default): those species take the Tier 1 enteric CH4, manure
#'     CH4 and manure N2O, written into the Tier 2 output columns and stamped
#'     `"IPCC_2019_Tier1"` in `method_enteric`, `method_manure_ch4` and
#'     `method_manure_n2o`, with a message naming them. This is the IPCC's
#'     own suggested method for them, so a Tier 2 inventory keeps the whole
#'     herd rather than silently covering fewer animals than Tier 1.
#'   * `"leave_na"`: they keep `NA` emissions, the behaviour before
#'     whep#1028, with a warning naming them. Kept so a ruminant-only Tier 2
#'     figure stays reproducible.
#'   * `"abort"`: any such species aborts, naming it.
#'
#'   `camelid_mapping` selects how non-camel camelid items (`"Camelids, other"`,
#'   FAOSTAT item `1157` — llamas and alpacas) are mapped to `species_gen`
#'   (whep#1935):
#'   * `"legacy_camels"` (default): reproduces the historical mapping onto
#'     `"Camels"` (217 kg typical animal mass in IPCC Table 10A.5) so default
#'     published values stay unchanged under Policy 18, while warning once
#'     (`whep_camelid_borrowed_camels`) and stamping `camelid_borrowed_camels`
#'     in the `method_*` column on affected rows so the borrowing is no longer
#'     silent.
#'   * `"distinct"`: maps `"Camelids, other"` onto `"Camelids, other"` instead
#'     of `"Camels"`. Because IPCC Table 10.19 / 10A.5 publishes no Tier 1
#'     nitrogen excretion rate for other camelids, Tier 1 manure N2O aborts
#'     with class `whep_missing_nex` just like any other uncovered category.
#'     See [get_typical_animal_mass()] for the IPCC 2019 Table 10.10 (p. 10.38)
#'     65 kg liveweight for llamas and alpacas.
#'
#' @name manure_engine_options
#' @keywords internal
NULL

#' IPCC 2019 Tier 1 manure CH4.
#' @noRd
.calc_manure_ch4_tier1 <- function(data, options = list()) {
  opt <- .manure_options(options)
  data <- data |>
    dplyr::mutate(
      species_gen = .get_general_species(species, opt$camelid_mapping),
      method_manure_ch4 = "IPCC_2019_Tier1"
    ) |>
    .stamp_camelid_borrow("method_manure_ch4", opt$camelid_mapping)

  data <- .join_manure_ch4_ef_tier1(data)

  n_animals <- .animal_count(data)
  data |>
    dplyr::mutate(
      manure_ch4_tier1 = n_animals * manure_ef_kgch4
    )
}

#' IPCC 2019 Tier 1 manure N2O (direct + indirect).
#'
#' Uses default per-head nitrogen excretion (`options$nex_source` selects the
#' edition, see `.join_n_excretion_tier1()`) instead of the energy-balance N
#' intake, then reuses the Tier 2 direct and indirect N2O helpers (which need
#' only `n_excretion` and `heads`).
#' @noRd
.calc_manure_n2o_tier1 <- function(data, options = list()) {
  nex_options <- .manure_options(options)
  data <- data |>
    .resolve_species_gen(nex_options$camelid_mapping) |>
    dplyr::mutate(method_manure_n2o = "IPCC_2019_Tier1") |>
    .stamp_camelid_borrow("method_manure_n2o", nex_options$camelid_mapping) |>
    .join_n_excretion_tier1(nex_options$nex_source, nex_options$nex_missing) |>
    .calc_direct_n2o(options) |>
    .calc_indirect_n2o(options)
  data |>
    dplyr::mutate(
      manure_n2o_total = manure_n2o_direct + manure_n2o_indirect
    )
}

#' Join default per-head N excretion (kg N/head/yr) for Tier 1.
#'
#' `nex_source = "ipcc_2019"` (default) reads [ipcc_n_excretion_tier1], the
#' 2019 Refinement's Equation 10.30 (Updated) over its Table 10.19 rates and
#' Table 10A.5 typical masses, by IPCC region. `"ipcc_2006"` reads the
#' versioned CSV `whep_coef_table("ipcc_2006_n_excretion_tier1")`, derived from
#' IPCC (2006) Vol. 4 Ch. 10 Equation 10.30 over Table 10.19 and Annex 10A.2
#' Tables 10A-4 to 10A-9 (whep#1589). `"as_shipped"` reads
#' `ipcc_2019_n_excretion`, the unsourced per-head table WHEP read before
#' whep#601, kept so earlier figures stay reproducible.
#'
#' Missing coefficients abort unless `nex_missing = "as_shipped"` explicitly
#' requests a legacy coefficient, stamped `nex_as_shipped_fallback`. Under
#' `"ipcc_2019"` this covers unresolved regions, buffalo in North America and
#' Oceania, and geese; under `"ipcc_2006"` it additionally covers Africa
#' buffalo (`(not applicable)` in Table 10A-6), developing-region poultry
#' (`NR` in Table 10A-9), and aggregate chickens (absent from Table 10A-9). The
#' `region` this adds stays on the frame: the manure-management split keys on
#' it (see `mms_region` in [manure_engine_options]).
#' @noRd
.join_n_excretion_tier1 <- function(
  data,
  nex_source = "ipcc_2019",
  nex_missing = "error"
) {
  nex_source <- .nex_source_arg(nex_source)
  nex_missing <- rlang::arg_match(nex_missing, c("error", "as_shipped"))
  data$manure_category <- .nex_category_as_shipped(
    data$species,
    data$species_gen
  )
  if (!rlang::has_name(data, "region") && .has_gleam_region_key(data)) {
    data <- .add_ipcc_region(data)
  }
  region <- if (rlang::has_name(data, "region")) {
    as.character(data$region)
  } else {
    rep(NA_character_, nrow(data))
  }
  if (nex_source == "as_shipped") {
    selected <- .lookup_nex_as_shipped(data)
    .check_nex_supplied(data, selected, region, data$manure_category)
    data$n_excretion <- selected
    return(.stamp_assumption(data, "method_manure_n2o", "nex_as_shipped", TRUE))
  }

  nex <- .nex_tier1_table(nex_source)
  cat_tier1 <- .nex_category_ipcc_2019(data$species, data$species_gen)
  nex_edition <- .lve_map_pair(region, cat_tier1, function(r, c) {
    nex$nex_kg_n_head_yr[match(paste(r, c), paste(nex$region, nex$category))]
  })
  selected <- if (nex_missing == "as_shipped" && anyNA(nex_edition)) {
    dplyr::coalesce(nex_edition, .lookup_nex_as_shipped(data))
  } else {
    nex_edition
  }
  .check_nex_supplied(data, selected, region, cat_tier1)
  data$n_excretion <- selected
  if (nrow(data) == 0L && !rlang::has_name(data, "method_manure_n2o")) {
    data$method_manure_n2o <- character(0L)
  }
  data |>
    .stamp_assumption(
      "method_manure_n2o",
      paste0("nex_", nex_source),
      !is.na(nex_edition)
    ) |>
    .stamp_assumption(
      "method_manure_n2o",
      "nex_as_shipped_fallback",
      is.na(nex_edition)
    )
}

#' Tier 1 N-excretion table for a sourced IPCC edition.
#' @noRd
.nex_tier1_table <- function(nex_source) {
  if (identical(nex_source, "ipcc_2019")) {
    return(dplyr::filter(ipcc_n_excretion_tier1, edition == "ipcc_2019"))
  }
  if (identical(nex_source, "ipcc_2019_refinement")) {
    return(
      get_ipcc_2019_refinement_coefs("n_excretion") |>
        dplyr::rename(nex_kg_n_head_yr = "nex_kg_head_yr")
    )
  }
  whep_coef_table("ipcc_2006_n_excretion_tier1") |>
    dplyr::filter(edition == "ipcc_2006")
}


.check_nex_supplied <- function(data, nex, region, category) {
  missing <- which(is.na(nex))
  if (length(missing) == 0L) {
    return(invisible(NULL))
  }
  miss_ctx <- data[missing, , drop = FALSE]
  ctx <- dplyr::select(
    miss_ctx,
    dplyr::any_of(c(
      "heads",
      "year",
      "polity_code",
      "iso3",
      "reporting_polity_code"
    ))
  )
  if (!rlang::has_name(ctx, "polity_code")) {
    pol <- .resolve_livestock_polity(miss_ctx)
    if (any(!is.na(pol))) {
      ctx$polity_code <- pol
    }
  }
  missing_rows <- tibble::tibble(
    row = missing,
    species = data$species[missing],
    region = region[missing],
    category = category[missing]
  ) |>
    dplyr::bind_cols(ctx)
  cli::cli_abort(
    c(
      "No selected Tier 1 N-excretion coefficient for {length(missing)} row{?s}.",
      i = "Inspect the condition's {.field missing_coefficients} table.",
      i = "Supply supported species and regions, or explicitly request \
        {.code options = list(nex_missing = 'as_shipped')} where legacy \
        coefficients cover the missing rows."
    ),
    class = "whep_missing_nex",
    missing_coefficients = missing_rows
  )
}

#' The `ipcc_2019_n_excretion` category of each row.
#' @noRd
.nex_category_as_shipped <- function(species, species_gen) {
  .lve_map_pair(species, species_gen, function(sp, sg) {
    dplyr::case_when(
      .is_dairy(sp) & sg == "Cattle" ~ "Dairy Cattle",
      sg == "Cattle" ~ "Other Cattle",
      # `ipcc_2019_n_excretion` publishes swine as two rows, "Swine - Market"
      # (15) and "Swine - Breeding" (18) kg N head-1 yr-1. Until whep#1107
      # the herd arrived as one undifferentiated "Swine" key, which the
      # base-species augmentation in `.lookup_nex_as_shipped()` answered with
      # their mean (16.5) -- a rate no animal has. FAOSTAT reports the two
      # halves separately, so key each half on its own published row instead.
      sg == "Swine" & .is_breeding_swine(sp) ~ "Swine - Breeding",
      sg == "Swine" ~ "Swine - Market",
      TRUE ~ sg
    )
  })
}

#' The [ipcc_n_excretion_tier1] category of each row.
#'
#' Finer than the as-shipped one for poultry, because Table 10.19 publishes
#' laying hens, broilers, turkeys and ducks separately and FAOSTAT counts them
#' separately; a chicken that is neither layer nor broiler takes the chicken
#' aggregate row. Geese, and a bare `"Poultry"`, have no row.
#' @noRd
.nex_category_ipcc_2019 <- function(species, species_gen) {
  .lve_map_pair(species, species_gen, function(sp, sg) {
    dplyr::case_when(
      sg != "Poultry" ~ .nex_category_as_shipped(sp, sg),
      stringr::str_detect(sp, "(?i)layer|hen") ~ "Poultry - Layers",
      stringr::str_detect(sp, "(?i)broiler") ~ "Poultry - Broilers",
      stringr::str_detect(sp, "(?i)turkey") ~ "Turkeys",
      stringr::str_detect(sp, "(?i)duck") ~ "Ducks",
      stringr::str_detect(sp, "(?i)chicken") ~ "Chickens",
      .default = NA_character_
    )
  })
}

#' Per-head N excretion from the as-shipped `ipcc_2019_n_excretion`.
#'
#' Regional where the row has a region the table names (cattle only),
#' otherwise its `"Global"` row. The table is augmented with base-species rows
#' (mean over subcategories, e.g. "Poultry - Broilers"/"Poultry - Layers" ->
#' "Poultry") so a `species_gen` key with no exact subcategory still matches.
#' @noRd
.lookup_nex_as_shipped <- function(data) {
  nex_base <- ipcc_2019_n_excretion |>
    dplyr::mutate(
      cat_base = stringr::str_trim(stringr::str_extract(category, "^[^-]+"))
    ) |>
    dplyr::summarise(
      nex_kg_n_head_yr = mean(nex_kg_n_head_yr, na.rm = TRUE),
      .by = c(region, cat_base)
    ) |>
    dplyr::rename(category = cat_base)
  nex_all <- dplyr::bind_rows(ipcc_2019_n_excretion, nex_base) |>
    dplyr::distinct(region, category, .keep_all = TRUE)
  key <- data$manure_category
  global <- nex_all |>
    dplyr::filter(region == "Global")
  nex_global <- global$nex_kg_n_head_yr[match(key, global$category)]
  if (!rlang::has_name(data, "region")) {
    return(nex_global)
  }
  regional <- dplyr::filter(nex_all, region != "Global")
  nex_regional <- .lve_map_pair(data$region, key, function(r, k) {
    regional$nex_kg_n_head_yr[match(
      paste(r, k),
      paste(regional$region, regional$category)
    )]
  })
  dplyr::coalesce(nex_regional, nex_global)
}

#' IPCC 2019 Tier 2 manure CH4.
#' @noRd
.calc_manure_ch4_tier2 <- function(data, options = list()) {
  if (!rlang::has_name(data, "gross_energy")) {
    cli::cli_abort(
      "{.fun .calc_manure_ch4_tier2} requires {.var gross_energy}. \\
       Run {.fun estimate_energy_demand} first."
    )
  }
  .check_lve_cols(data, "de_percent", ".calc_manure_ch4_tier2")
  opt <- .manure_options(options)

  data <- data |>
    .resolve_species_gen(opt$camelid_mapping) |>
    .resolve_subcategory() |>
    dplyr::mutate(method_manure_ch4 = "IPCC_2019_Tier2") |>
    .stamp_camelid_borrow("method_manure_ch4", opt$camelid_mapping) |>
    .resolve_manure_region(opt$mms_region, opt$mms_shares)

  skip_na <- .lve_leave_na_mask(data, opt)
  .lve_apply_skip_na(data, skip_na, .manure_ch4_tier2_body, options)
}

#' Tier 2 manure CH4 calculation body for rows with active manure shares.
#' @noRd
.manure_ch4_tier2_body <- function(data, options) {
  data <- .calc_volatile_solids(data)
  data <- .join_bo(data)
  data <- .calc_weighted_mcf(data, options)

  ch4_density <- 0.67 # kg/m3 CH4 at STP

  # Streams with a published paired Bo (whep#1137) carry their own Bo x MCF
  # product in `paired_bo_mcf`; the rest take the animal-category Bo.
  n_animals <- .animal_count(data)
  data |>
    dplyr::mutate(
      manure_ch4_per_head = volatile_solids *
        365 *
        ch4_density *
        (methane_potential * unpaired_mcf + paired_bo_mcf),
      manure_ch4_tier2 = n_animals * manure_ch4_per_head
    ) |>
    dplyr::select(-unpaired_mcf, -paired_bo_mcf)
}

#' IPCC 2019 manure N2O (direct + indirect).
#' @noRd
.calc_manure_n2o <- function(data, options = list()) {
  if (!rlang::has_name(data, "gross_energy")) {
    cli::cli_abort(
      "{.fun .calc_manure_n2o} requires {.var gross_energy}. \\
       Run {.fun estimate_energy_demand} first."
    )
  }

  opt <- .manure_options(options)
  data <- data |>
    .resolve_species_gen(opt$camelid_mapping) |>
    .resolve_subcategory() |>
    dplyr::mutate(method_manure_n2o = "IPCC_2019_Tier2") |>
    .stamp_camelid_borrow("method_manure_n2o", opt$camelid_mapping)

  skip_na <- .lve_leave_na_mask(data, opt)
  .lve_apply_skip_na(data, skip_na, .manure_n2o_tier2_body, options)
}

#' Tier 2 manure N2O calculation body for rows with active manure shares.
#' @noRd
.manure_n2o_tier2_body <- function(data, options) {
  data <- .calc_n_excretion(data)
  data <- .calc_direct_n2o(data, options)
  data <- .calc_indirect_n2o(data, options)

  data |>
    dplyr::mutate(
      manure_n2o_total = manure_n2o_direct +
        manure_n2o_indirect
    )
}

#' Fill `subcategory` when absent or partially missing.
#' @noRd
.resolve_subcategory <- function(data) {
  if (!rlang::has_name(data, "subcategory")) {
    return(dplyr::mutate(data, subcategory = .get_subcategory(species)))
  }
  dplyr::mutate(
    data,
    subcategory = dplyr::coalesce(
      as.character(subcategory),
      .get_subcategory(species)
    )
  )
}

#' Abort cleanly when required columns are missing from a livestock table.
#' @noRd
.check_lve_cols <- function(data, cols, fn_name) {
  miss <- cols[!rlang::has_name(data, cols)]
  if (length(miss) > 0L) {
    cli::cli_abort(
      "{.fun {fn_name}} requires column{?s} {.var {miss}}.",
      class = "whep_missing_column"
    )
  }
  invisible(NULL)
}

#' Identify `tier2_uncovered = "leave_na"` rows absent from MMS tables.
#' @noRd
.lve_leave_na_mask <- function(data, opt) {
  if (!identical(opt$tier2_uncovered, "leave_na") || nrow(data) == 0L) {
    return(rep(FALSE, nrow(data)))
  }
  known_mms <- unique(c(
    .mms_global_shares(opt$mms_shares)$species,
    .assumed_species_neighbours()$species_gen
  ))
  !.has_tier2_method(data$species, opt$camelid_mapping) &
    is.na(data$gross_energy) &
    !(data$species_gen %in% known_mms)
}

#' Run a Tier 2 manure leg on active rows and leave skipped rows typed `NA`.
#' @noRd
.lve_apply_skip_na <- function(data, skip, fn, options) {
  if (!any(skip)) {
    return(fn(data, options))
  }
  keep_idx <- which(!skip)
  skip_idx <- which(skip)
  kept <- fn(vctrs::vec_slice(data, keep_idx), options)
  skipped <- vctrs::vec_slice(data, skip_idx)
  extra <- setdiff(names(kept), names(skipped))
  if (length(extra) > 0L) {
    skipped[extra] <- lapply(
      kept[extra],
      vctrs::vec_init,
      n = length(skip_idx)
    )
  }
  skipped <- skipped[names(kept)]
  ord <- order(c(keep_idx, skip_idx))
  out <- vctrs::vec_slice(dplyr::bind_rows(kept, skipped), ord)
  whep_carry_access(out, data, kept)
}

# Private helpers ----

#' Join Tier 1 manure CH4 emission factors.
#' @noRd
.join_manure_ch4_ef_tier1 <- function(data) {
  .check_lve_cols(
    data,
    c("species", "species_gen"),
    ".join_manure_ch4_ef_tier1"
  )
  n <- nrow(data)
  all_categories <- unique(c(
    # nolint: object_usage_linter.
    ipcc_2019_manure_ch4_ef_cattle$category,
    ipcc_2019_manure_ch4_ef_other$category
  ))

  manure_cat <- .lve_map_pair(
    data$species,
    data$species_gen,
    function(sp, sg) {
      dplyr::case_when(
        .is_dairy(sp) & sg == "Cattle" ~ "Dairy Cattle",
        sg == "Cattle" ~ "Other Cattle",
        sp %in% all_categories ~ sp,
        TRUE ~ sg
      )
    }
  )

  has_region <- rlang::has_name(data, "region")
  region_added <- !has_region && .has_gleam_region_key(data)
  use_regional <- has_region || region_added
  region <- if (has_region) {
    as.character(data$region)
  } else if (region_added) {
    .lve_ipcc_region_of(data)
  } else {
    rep(NA_character_, n)
  }

  key_tbl <- tibble::new_tibble(
    list(
      species_gen = data$species_gen,
      manure_category = manure_cat,
      region = region
    ),
    nrow = n
  )
  km <- .lve_key_index(key_tbl, c("species_gen", "manure_category", "region"))
  uk <- km$keys
  ef_u <- .lve_manure_ch4_ef_tier1(uk, use_regional)
  data$manure_ef_kgch4 <- ef_u[km$idx]

  if (use_regional && n > 1L) {
    is_cattle <- !is.na(data$species_gen) & data$species_gen == "Cattle"
    keep_c <- which(is_cattle)
    keep_o <- which(!is_cattle)
    ord <- c(keep_c, keep_o)
    if (!identical(ord, seq_len(n))) {
      data <- vctrs::vec_slice(data, ord)
    }
  }
  data
}

#' Resolve Tier 1 manure CH4 EFs on unique species, category, and region keys.
#' @noRd
.lve_manure_ch4_ef_tier1 <- function(uk, use_regional) {
  if (nrow(uk) == 0L) {
    return(numeric())
  }
  if (!use_regional) {
    all_ef <- dplyr::bind_rows(
      ipcc_2019_manure_ch4_ef_cattle |>
        dplyr::filter(region == "Global"),
      ipcc_2019_manure_ch4_ef_other
    ) |>
      dplyr::select(category, ef_kg_head_yr) |>
      dplyr::distinct(category, .keep_all = TRUE)
    return(
      uk |>
        .join_ef_with_subcategories(
          all_ef,
          "manure_category",
          "ef_kg_head_yr"
        ) |>
        dplyr::pull("ef_kg_head_yr")
    )
  }

  cattle_ef <- ipcc_2019_manure_ch4_ef_cattle |>
    dplyr::summarise(
      ef_kg_head_yr = mean(ef_kg_head_yr, na.rm = TRUE),
      .by = c(region, category)
    )
  global_cattle <- cattle_ef[cattle_ef$region == "Global", , drop = FALSE]
  other_ef <- ipcc_2019_manure_ch4_ef_other |>
    dplyr::select(category, ef_kg_head_yr)

  ef_out <- rep(NA_real_, nrow(uk))
  is_c <- !is.na(uk$species_gen) & uk$species_gen == "Cattle"
  if (any(is_c)) {
    reg_hit <- cattle_ef$ef_kg_head_yr[match(
      paste(uk$region[is_c], uk$manure_category[is_c], sep = "\r"),
      paste(cattle_ef$region, cattle_ef$category, sep = "\r")
    )]
    glob_hit <- global_cattle$ef_kg_head_yr[match(
      uk$manure_category[is_c],
      global_cattle$category
    )]
    ef_out[is_c] <- dplyr::coalesce(reg_hit, glob_hit)
  }
  is_o <- !is.na(uk$species_gen) & uk$species_gen != "Cattle"
  if (any(is_o)) {
    ef_out[is_o] <- uk[is_o, , drop = FALSE] |>
      .join_ef_with_subcategories(
        other_ef,
        "manure_category",
        "ef_kg_head_yr"
      ) |>
      dplyr::pull("ef_kg_head_yr")
  }
  ef_out
}

#' Calculate Volatile Solids (VS) - IPCC Eq 10.24.
#' @noRd
.calc_volatile_solids <- function(data) {
  .check_lve_cols(
    data,
    c("species_gen", "gross_energy", "de_percent"),
    ".calc_volatile_solids"
  )
  ue_factor <- livestock_constants$default_ue_fraction
  ge_content <- livestock_constants$vs_energy_content_mj_kg

  data$ash_percent <- ipcc_tier2_manure_ash$ash_percent[
    match(data$species_gen, ipcc_tier2_manure_ash$category)
  ]
  data <- .assume_missing_ash(data)
  # IPCC 2019 Eq 10.24:
  #   VS = GE * [(1 - DE/100) + UE] * (1 - ASH/100) / 18.45
  # UE is the urinary energy fraction of GE (default 0.04); it enters as an
  # additive term, not scaled again by DE.
  data$volatile_solids <- data$gross_energy *
    (1 - data$de_percent / 100 + ue_factor) *
    (1 - data$ash_percent / 100) /
    ge_content
  data
}

#' Declare the manure ash content of a species `ipcc_tier2_manure_ash` omits.
#'
#' The bare `coalesce(ash_percent, 8.0)` this replaces handed every such
#' species the ruminant ash content as if it had been looked up.
#' @noRd
.assume_missing_ash <- function(data) {
  .fill_assumed_param(
    data,
    col = "ash_percent",
    kind = "digestion_like",
    values = .named_values(ipcc_tier2_manure_ash, "category", "ash_percent"),
    quantity = "manure ash content",
    tag = "ash",
    method_col = "method_manure_ch4"
  )
}

#' Join Bo values differentiated by dairy/other.
#' @noRd
.join_bo <- function(data) {
  bo_category <- .get_bo_category(data$species, data$species_gen)
  data$methane_potential <- ipcc_tier2_bo_values$bo_m3_kg_vs[
    match(bo_category, ipcc_tier2_bo_values$category)
  ]
  .assume_missing_bo(data)
}

#' Declare the Bo of a species `ipcc_tier2_bo_values` omits.
#'
#' The bare `coalesce(methane_potential, 0.18)` this replaces handed every such
#' species Other Cattle's methane potential with nothing recording that it had
#' not been looked up. `uncertainty_ranges` puts Bo at 0.80-1.20 of its central
#' value; an assumed Bo is at least that uncertain, and the shipped values span
#' 0.10 (buffalo) to 0.45 (market swine).
#' @noRd
.assume_missing_bo <- function(data) {
  .fill_assumed_param(
    data,
    col = "methane_potential",
    kind = "digestion_like",
    values = .named_values(ipcc_tier2_bo_values, "category", "bo_m3_kg_vs"),
    quantity = "methane potential (Bo)",
    tag = "bo",
    method_col = "method_manure_ch4"
  )
}

#' Map species to Bo category.
#' @noRd
.get_bo_category <- function(species, species_gen) {
  .lve_map_pair(species, species_gen, function(sp, sg) {
    dplyr::case_when(
      .is_dairy(sp) & sg == "Cattle" ~ "Dairy Cattle",
      sg == "Cattle" ~ "Other Cattle",
      sg == "Swine" & .is_breeding_swine(sp) ~ "Swine - Breeding",
      sg == "Swine" ~ "Swine - Market",
      sg == "Poultry" & stringr::str_detect(sp, "(?i)Layer|Hen") ~
        "Poultry - Layers",
      sg == "Poultry" ~ "Poultry - Broilers",
      TRUE ~ sg
    )
  })
}

# Declared assumptions for species no IPCC table covers ------------------------

#' The nearest covered species for one the IPCC tables give no parameters for.
#'
#' `livestock_mapping.csv` carries three species whose `species_group` is
#' `"other"` -- Rabbits and hares, Rodents other and Animals live nes -- and
#' none of them is keyed in `ipcc_tier2_bo_values`, `ipcc_tier2_manure_ash`,
#' `ipcc_tier2_n_retention` or `regional_mms_distribution`. Their manure exists,
#' so the row is not refused and is not given a bare number either: it takes the
#' parameters of the nearest covered species and records that it did.
#'
#' The neighbour differs by what the parameter depends on, which is why there
#' are two columns:
#' - `digestion_like` sets the parameters the gut decides (Bo, manure ash).
#'   Rabbits and cavies are hindgut-fermenting herbivores on high-fibre diets,
#'   as horses and asses are, so the horse values are the nearest shipped ones.
#' - `husbandry_like` sets the parameters the housing decides (the
#'   manure-management split, and the share of nitrogen retained in product).
#'   Both are caged small stock kept over dry litter and slaughtered young,
#'   which is the poultry pattern rather than the horse one.
#'
#' ASSUMED, UNVERIFIED: neither the IPCC 2006 Guidelines nor the 2019 Refinement
#' publishes Tier 2 manure parameters for rabbits or rodents, so these are
#' arguments from the nearest covered species, not values read from a table.
#'
#' The table is also the closed list of species that may be filled at all. A
#' species that is not on it resolves no manure-management split and
#' `.check_mms_matched()` aborts on it (whep#950), because a split invented for
#' an animal nobody has argued a husbandry for is a guess, not an estimate.
#' `"Animals live nes"` is on the list with no neighbour in either column: it is
#' a residual FAOSTAT category with no single husbandry, so it takes the
#' unlisted-species fallbacks (`.fill_assumed_param()` for the gut parameters
#' and `.assumed_mms_fallback()` for the split) rather than a neighbour it
#' cannot be said to resemble. `animals_codes` and `livestock_mapping.csv`
#' spell the rodent category differently, so both spellings are listed.
#' @noRd
.assumed_species_neighbours <- function() {
  tibble::tribble(
    ~species_gen, ~digestion_like, ~husbandry_like,
    "Rabbits and hares", "Horses", "Poultry",
    "Rodents other", "Horses", "Poultry",
    "Rodents, other", "Horses", "Poultry",
    "Animals live nes", NA_character_, NA_character_
  )
}

#' The neighbour of each row's species for one kind of parameter, `NA` when the
#' species is not one the table above argues a neighbour for.
#' @noRd
.assumed_neighbour_of <- function(species_gen, kind) {
  neighbours <- .assumed_species_neighbours()
  neighbours[[kind]][match(species_gen, neighbours$species_gen)]
}

#' A shipped coefficient table as a named vector, keyed by its category.
#' @noRd
.named_values <- function(tbl, key_col, value_col) {
  stats::setNames(tbl[[value_col]], tbl[[key_col]])
}

#' Fill one per-species manure parameter that resolved no value, and say so.
#'
#' Three states, and only the third is acceptable here: a bare default is
#' indistinguishable from a measurement once downstream, and an abort excludes
#' manure that exists. So the row keeps a value, takes it from the nearest
#' covered species where one is argued (`.assumed_species_neighbours()`) and
#' otherwise from the unweighted mean over the categories the shipped table does
#' cover, and carries the basis in its `method_*` column so a consumer can
#' filter assumed rows from measured ones.
#'
#' ASSUMED, UNVERIFIED: the mean of a coefficient table is a central estimate
#' for an animal the IPCC does not parameterise, not an IPCC value. Its
#' uncertainty is at least the spread of the table it is drawn from.
#' @noRd
.fill_assumed_param <- function(
  data,
  col,
  kind,
  values,
  quantity,
  tag,
  method_col
) {
  gap <- is.na(data[[col]])
  if (!any(gap)) {
    return(data)
  }
  neighbour <- .assumed_neighbour_of(data$species_gen, kind)
  from_neighbour <- unname(values[match(neighbour, names(values))])
  basis <- dplyr::if_else(
    is.na(from_neighbour),
    "table_mean",
    stringr::str_replace_all(tolower(neighbour), " ", "_")
  )
  filled <- dplyr::coalesce(from_neighbour, mean(values, na.rm = TRUE))
  data[[col]][gap] <- filled[gap]
  .warn_assumed(data$species_gen[gap], quantity, basis[gap])
  .stamp_assumption(data, method_col, paste0(tag, "_assumed_", basis), gap)
}

#' Say out loud which species took a declared assumption, and from what.
#' @noRd
.warn_assumed <- function(species, quantity, basis) {
  species <- sort(unique(species[!is.na(species)]))
  cli::cli_warn(c(
    "!" = "No {quantity} in the IPCC tables for {.val {species}}.",
    i = "Assumed from {.val {sort(unique(basis))}} and stamped in the method
         column: a declared assumption, not a measured value."
  ))
}

#' Append an assumption tag to a method column, on the assumed rows only.
#'
#' The column is created when a caller did not supply one, so a helper called
#' on its own still returns its assumptions rather than dropping them. `tag` may
#' be one label or one per row; `where` selects the rows that actually took the
#' assumption, so a measured row is never stamped.
#' @noRd
.stamp_assumption <- function(data, col, tag, where) {
  n <- nrow(data)
  if (n == 0L) {
    has_tag <- length(tag) > 0L && !(length(tag) == 1L && is.na(tag))
    if (
      length(where) == 1L &&
        isTRUE(where) &&
        has_tag &&
        !rlang::has_name(data, col)
    ) {
      data[[col]] <- character(0L)
    }
    return(data)
  }
  if (length(tag) == 0L) {
    return(data)
  }
  if (length(where) == 1L) {
    if (is.na(where) || !where) {
      return(data)
    }
    all_where <- TRUE
  } else {
    if (length(where) != n) {
      where <- rep_len(where, n)
    }
    where <- !is.na(where) & where
    if (!any(where)) {
      return(data)
    }
    all_where <- all(where)
  }
  if (length(tag) == 1L) {
    if (is.na(tag)) {
      return(data)
    }
    tag_chr <- as.character(tag)
    if (!rlang::has_name(data, col)) {
      data[[col]] <- rep(NA_character_, n)
    }
    current <- as.character(data[[col]])
    sub <- if (all_where) current else current[where]
    u <- unique(sub)
    u_stamped <- dplyr::if_else(is.na(u), tag_chr, paste0(u, "; ", tag_chr))
    if (all_where) {
      data[[col]] <- u_stamped[match(current, u)]
    } else {
      current[where] <- u_stamped[match(sub, u)]
      data[[col]] <- current
    }
  } else {
    if (length(tag) != n) {
      tag <- rep_len(tag, n)
    }
    tag_chr <- as.character(tag)
    if (all_where) {
      where <- rep(TRUE, n)
    }
    where <- where & !is.na(tag_chr)
    if (!any(where)) {
      return(data)
    }
    all_where <- all(where)
    if (!rlang::has_name(data, col)) {
      data[[col]] <- rep(NA_character_, n)
    }
    current <- as.character(data[[col]])
    if (all_where) {
      data[[col]] <- dplyr::if_else(
        is.na(current),
        tag_chr,
        paste0(current, "; ", tag_chr)
      )
    } else {
      sub_c <- current[where]
      sub_t <- tag_chr[where]
      current[where] <- dplyr::if_else(
        is.na(sub_c),
        sub_t,
        paste0(sub_c, "; ", sub_t)
      )
      data[[col]] <- current
    }
  }
  data
}

#' Deduplicate key columns and return unique rows plus row-to-key indices.
#' @noRd
.lve_key_index <- function(data, cols) {
  if (!is.data.frame(data)) {
    cli::cli_abort(
      "{.arg data} must be a data frame, not {.obj_type_friendly {data}}.",
      class = "whep_invalid_data"
    )
  }
  .check_lve_cols(data, cols, ".lve_key_index")
  n <- nrow(data)
  key_cols <- unclass(data)[cols]
  bad_len <- vapply(key_cols, vctrs::vec_size, integer(1L)) != n
  if (any(bad_len)) {
    cli::cli_abort(
      "Key column{?s} {.val {cols[bad_len]}} must have length {n}.",
      class = "whep_invalid_key_length"
    )
  }
  if (n == 0L) {
    return(list(
      keys = tibble::new_tibble(key_cols, nrow = 0L),
      idx = integer()
    ))
  }
  key_df <- tibble::new_tibble(key_cols, nrow = n)
  grp <- vctrs::vec_group_id(key_df)
  n_groups <- attr(grp, "n")
  first_pos <- match(seq_len(n_groups), grp)
  list(
    keys = vctrs::vec_slice(key_df, first_pos),
    idx = as.integer(grp)
  )
}

#' Evaluate a two-vector classifier on unique `(x, y)` pairs only.
#' @noRd
.lve_map_pair <- function(x, y, fn) {
  if (is.null(x) || is.null(y)) {
    cli::cli_abort(
      "{.arg x} and {.arg y} must be non-NULL vectors of equal length.",
      class = "whep_invalid_pair_length"
    )
  }
  nx <- vctrs::vec_size(x)
  ny <- vctrs::vec_size(y)
  if (nx != ny) {
    cli::cli_abort(
      "{.arg x} (length {nx}) and {.arg y} (length {ny}) must have equal \\
       length.",
      class = "whep_invalid_pair_length"
    )
  }
  if (nx == 0L) {
    return(fn(x, y))
  }
  km <- .lve_key_index(
    tibble::new_tibble(list(x = x, y = y), nrow = nx),
    c("x", "y")
  )
  fn(km$keys$x, km$keys$y)[km$idx]
}

#' Convert a `data.table` to a plain tibble without `.internal.selfref`.
#' @noRd
.lve_dt_to_tibble <- function(dt) {
  lst <- as.list(dt)
  attr(lst, ".internal.selfref") <- NULL
  out <- tibble::new_tibble(lst, nrow = nrow(dt))
  attr(out, ".internal.selfref") <- NULL
  whep_carry_access(out, dt)
}

#' The manure-management split assumed for a species with no shipped one.
#'
#' Every fraction still comes from `regional_mms_distribution`: what is assumed
#' is only which covered species the row is managed like
#' (`.assumed_species_neighbours()`), so the split cannot drift from the shipped
#' table. A species that argues no neighbour takes `.assumed_mms_fallback()`.
#'
#' `mms_shares` must be the same half the borrowing row was resolved under, and
#' the lookup goes through `.mms_global_shares()` rather than filtering the
#' table here. Since whep#958 the table holds two `source` halves over the same
#' `(region, species)` key space, so a filter on `region == "Global"` alone
#' matches both and hands the borrowing species fractions summing to two --
#' mass the engine multiplies straight into its emissions, while every group in
#' the table still sums to one when checked on its own.
#' @noRd
.assumed_mms_shares <- function(species_gen, mms_shares = "gleam_2_0") {
  wanted <- tibble::tibble(species_gen = unique(species_gen))
  mapped <- wanted |>
    dplyr::inner_join(.assumed_species_neighbours(), by = "species_gen") |>
    dplyr::inner_join(
      .mms_global_shares(mms_shares),
      by = c("husbandry_like" = "species"),
      relationship = "many-to-many"
    ) |>
    dplyr::transmute(
      species_gen,
      mms_type,
      fraction,
      mms_basis = tolower(husbandry_like)
    )
  dplyr::bind_rows(
    mapped,
    dplyr::cross_join(
      dplyr::anti_join(wanted, mapped, by = "species_gen"),
      .assumed_mms_fallback()
    )
  )
}

#' Where the manure of an unlisted species is assumed to go.
#'
#' Every minor species `regional_mms_distribution` does cover is predominantly
#' pasture/range/paddock -- Sheep, Goats, Camels and Mules and Asses at 100 %,
#' Horses at 80 % -- so deposited-where-it-falls is the shipped table's own
#' treatment of minor livestock, and the nearest defensible basis for a minor
#' species it omits. ASSUMED, UNVERIFIED: no IPCC table assigns a management
#' split to these species.
#' @noRd
.assumed_mms_fallback <- function() {
  tibble::tibble(
    mms_type = "Pasture/Range/Paddock",
    fraction = 1,
    mms_basis = "pasture"
  )
}

#' Replace unresolved manure-management shares with the declared assumption.
#'
#' `regional_mms_distribution` covers nine species. WHEP's livestock vocabulary
#' carries four more with manure -- rabbits, rodents (two spellings) and the
#' residual `"Animals live nes"` -- and the IPCC publishes no split for any of
#' them. That is an absent quantity, not an absent contract: the manure exists,
#' no maintainer can fix it by editing a table, and refusing the row would drop
#' it out of the balance. So those species, and only those species, take the
#' argued split of `.assumed_species_neighbours()`; `mms_basis` names it and is
#' `NA` on every measured row.
#'
#' Anything else keeps its unresolved rows and reaches `.check_mms_matched()`,
#' which aborts (whep#950). That is deliberate: an unknown species arriving here
#' is a vocabulary defect the maintainer can and should fix, and inventing a
#' split for it would hide exactly the failure this fill exists to make visible.
#' @noRd
.fill_assumed_mms_shares <- function(
  shares,
  mms_shares = "gleam_2_0",
  warn = TRUE
) {
  shares <- dplyr::mutate(shares, mms_basis = NA_character_)
  gap <- (is.na(shares$mms_type) | is.na(shares$fraction)) &
    shares$species_gen %in% .assumed_species_neighbours()$species_gen
  if (!any(gap)) {
    return(shares)
  }
  assumed <- shares[gap, ] |>
    dplyr::select(-dplyr::any_of(c("mms_type", "fraction", "mms_basis"))) |>
    dplyr::left_join(
      .assumed_mms_shares(shares$species_gen[gap], mms_shares),
      by = "species_gen",
      relationship = "many-to-many"
    )
  if (warn) {
    .warn_assumed(
      assumed$species_gen,
      "manure management distribution",
      assumed$mms_basis
    )
  }
  dplyr::bind_rows(shares[!gap, ], assumed)
}

#' Calculate weighted MCF across MMS types.
#'
#' Every row's MCF is the mean over its own MMS distribution, so an MMS type
#' with no `climate_mcf` row for the row's climate zone aborts rather than
#' taking a flat default: it means the MMS vocabulary and the MCF table have
#' drifted apart, which is a defect in the tables, not a modelling choice
#' (whep#950).
#'
#' The four species `regional_mms_distribution` omits but WHEP's livestock
#' vocabulary carries are the one exception, and they are handled before that
#' abort by `.fill_assumed_mms_shares()`: their manure exists and no table
#' publishes its split, so the row takes an argued one and says so in
#' `method_manure_ch4` rather than being refused.
#' @noRd
.calc_weighted_mcf <- function(data, options = list()) {
  opt <- .manure_options(options)
  .check_lve_cols(data, "species_gen", ".calc_weighted_mcf")
  data <- .resolve_manure_region(data, opt$mms_region, opt$mms_shares)
  data <- .apply_climate_zone(data, opt)
  data <- .stamp_assumption(
    data,
    "method_manure_ch4",
    paste0("mcf_", opt$mcf_source),
    TRUE
  )

  mcf_tbl <- .mcf_table(opt$mcf_source)
  reg_col <- .mms_region_col(opt$mms_region)
  key_cols <- c(
    "species_gen",
    "climate_zone",
    if (!is.null(reg_col) && rlang::has_name(data, reg_col)) reg_col
  )
  km <- .lve_key_index(data, key_cols)
  keys <- km$keys
  keys$row_id <- seq_len(nrow(keys))

  mcf_rows <- keys |>
    .resolve_mms_shares(reg_col, shares = opt$mms_shares) |>
    .fill_assumed_mms_shares(opt$mms_shares) |>
    dplyr::left_join(
      mcf_tbl,
      by = c("mms_type", "climate_zone")
    ) |>
    .check_mms_matched("mcf_percent")

  mms_joined <- mcf_rows |>
    .split_paired_bo(opt$pasture_bo) |>
    dplyr::summarise(
      weighted_mcf = sum(fraction * mcf_percent / 100),
      unpaired_mcf = sum(fraction * mcf_percent / 100 * is.na(paired_bo)),
      paired_bo_mcf = sum(
        fraction * mcf_percent / 100 * dplyr::coalesce(paired_bo, 0)
      ),
      has_pair = any(published_pair & fraction > 0),
      mms_basis = dplyr::first(mms_basis),
      .by = row_id
    )

  key_pos <- match(seq_len(nrow(keys)), mms_joined$row_id)
  row_pos <- key_pos[km$idx]
  data$weighted_mcf <- mms_joined$weighted_mcf[row_pos]
  data$unpaired_mcf <- mms_joined$unpaired_mcf[row_pos]
  data$paired_bo_mcf <- mms_joined$paired_bo_mcf[row_pos]
  mms_basis <- mms_joined$mms_basis[row_pos]
  has_pair <- mms_joined$has_pair[row_pos]
  .check_weighted_mcf(data)
  if (any(!is.na(mms_basis))) {
    data <- .stamp_assumption(
      data,
      "method_manure_ch4",
      paste0("mms_assumed_", mms_basis),
      !is.na(mms_basis)
    )
  }
  .stamp_assumption(
    data,
    "method_manure_ch4",
    paste0("pasture_bo_", opt$pasture_bo),
    has_pair
  )
}

#' Keep or decline the Bo an MCF row is published with.
#'
#' `published_pair` records that the table carries a pair whatever the option,
#' so a declined pair is still stamped; `paired_bo` is what the kernel prices
#' the stream at, `NA` meaning the animal-category Bo (whep#1137).
#' @noRd
.split_paired_bo <- function(mcf_rows, pasture_bo) {
  mcf_rows |>
    dplyr::mutate(
      published_pair = !is.na(paired_bo_m3_kg_vs),
      paired_bo = if (identical(pasture_bo, "paired")) {
        paired_bo_m3_kg_vs
      } else {
        NA_real_
      }
    ) |>
    dplyr::select(-paired_bo_m3_kg_vs)
}

#' The climate zones `climate_mcf` actually keys.
#'
#' `"All"` is the wildcard row for systems whose MCF does not vary with climate
#' (anaerobic digester, burned for fuel, composting), not a label a row can
#' carry, so it is not a zone a caller may supply. Derived from the shipped
#' table rather than written down, so the two cannot drift apart.
#' @noRd
.climate_mcf_zones <- function() {
  setdiff(sort(unique(climate_mcf$climate_zone)), "All")
}

#' Fail closed on a climate-zone label `climate_mcf` does not key.
#'
#' A label like `"Boreal"` finds no MCF, and the `coalesce()` that used to sit
#' below would hand it the 2% default of a liquid/slurry system regardless of
#' what the animal's manure actually goes to. This is the one case that is not
#' an absence: the caller supplied a zone, from a vocabulary that is not the
#' one `climate_mcf` keys, and mapping it onto Cool/Temperate/Warm would be
#' guessing at a measurement rather than estimating an absent one. A `NA` zone
#' is absence and takes the declared assumption above instead.
#' @noRd
.check_climate_zone <- function(data) {
  known <- .climate_mcf_zones()
  unknown <- setdiff(unique(data$climate_zone), known)
  if (length(unknown) == 0L) {
    return(invisible(NULL))
  }
  cli::cli_abort(c(
    "{length(unknown)} {.field climate_zone} label{?s} not keyed in
     {.var climate_mcf}: {.val {unknown}}.",
    x = "Such a label matches no methane conversion factor, and used to take
         the 2% liquid/slurry default with no warning and no method stamp.",
    i = "Keyed zones: {.val {known}}.",
    i = "{.fun build_cell_climate_zone} emits exactly those; a
         caller-supplied {.arg cell_climate} must use the same vocabulary."
  ))
}

#' Fail closed on a row that resolved no weighted MCF.
#'
#' Every species now resolves a distribution and every distribution an MCF, so
#' this is the assertion that they do: it turns a future gap into a named abort
#' instead of an `NA` that a downstream `na.rm` sum would read as zero.
#' @noRd
.check_weighted_mcf <- function(data) {
  n_na <- sum(is.na(data$weighted_mcf))
  if (n_na == 0L) {
    return(invisible(NULL))
  }
  cli::cli_abort(c(
    "{n_na} row{?s} resolved no {.field weighted_mcf}.",
    i = "Every row should have been caught by the climate-zone, MMS-share or
         MCF check above, so this is a gap none of them covers."
  ))
}

#' Calculate nitrogen excretion (n_excretion).
#' @noRd
.calc_n_excretion <- function(data) {
  ge_content <- livestock_constants$vs_energy_content_mj_kg

  # Get CP% from feed_characteristics where missing (not hardcoded)
  if (!rlang::has_name(data, "cp_percent") || anyNA(data$cp_percent)) {
    data <- .join_diet_cp(data)
  }

  data <- data |>
    .assume_missing_cp() |>
    .join_n_retention() |>
    .assume_missing_n_retention()
  n_intake <- (data$gross_energy / ge_content) * (data$cp_percent / 100) / 6.25
  data$n_intake <- n_intake
  data$n_excretion <- n_intake *
    (1 - data$n_retention_frac) *
    livestock_constants$days_in_year
  data
}

#' Attach the crude protein of each row's own diet, where it has one.
#' @noRd
.join_diet_cp <- function(data) {
  if (!rlang::has_name(data, "diet_quality")) {
    if (!rlang::has_name(data, "cp_percent")) {
      data$cp_percent <- rep(NA_real_, nrow(data))
    }
    return(data)
  }
  diet_cp <- feed_characteristics$cp_percent[
    match(data$diet_quality, feed_characteristics$diet_quality)
  ]
  if (rlang::has_name(data, "cp_percent")) {
    data$cp_percent <- dplyr::coalesce(as.numeric(data$cp_percent), diet_cp)
  } else {
    data$cp_percent <- diet_cp
  }
  data
}

#' Declare the crude protein assumed for a row whose diet resolved none.
#'
#' The bare 12 this replaces is not a free-standing number: it is the Medium
#' diet's `cp_percent` in `feed_characteristics`. Reading it from there says
#' which diet the row was assumed to eat, and the stamp says that it was
#' assumed rather than resolved -- nitrogen intake, and so Tier 2 manure N2O,
#' scales linearly with it.
#' @noRd
.assume_missing_cp <- function(data) {
  gap <- is.na(data$cp_percent)
  if (!any(gap)) {
    return(data)
  }
  assumed <- .assumed_diet_cp()
  data$cp_percent[gap] <- assumed
  cli::cli_warn(c(
    "!" = "{sum(gap)} row{?s} {?has/have} no diet to take a crude protein
       content from.",
    i = "Assumed the {.val Medium} diet's {assumed}% and stamped it in
         {.field method_manure_n2o}."
  ))
  .stamp_assumption(data, "method_manure_n2o", "cp_assumed_medium_diet", gap)
}

#' The crude protein assumed when a row carries no diet.
#' @noRd
.assumed_diet_cp <- function() {
  feed_characteristics$cp_percent[
    feed_characteristics$diet_quality == "Medium"
  ]
}

#' Join the retained-nitrogen fraction, by subcategory then by species.
#'
#' `.get_bo_category()` keys swine and poultry by subcategory
#' (`"Swine - Market"`, `"Poultry - Layers"`) while `ipcc_tier2_n_retention`
#' keys them by species, so the exact join never matched for either and both
#' silently took the bare 0.07 that used to sit below -- Other Cattle's
#' retention, which inflated their nitrogen excretion by
#' `(1 - 0.07) / (1 - 0.30)` = 33%. The base-category leg below is what makes
#' the shipped 0.30 reachable.
#' @noRd
.join_n_retention <- function(data) {
  n_ret_tbl <- ipcc_tier2_n_retention
  n_ret_cat <- .get_bo_category(data$species, data$species_gen)
  exact <- n_ret_tbl$n_retention_frac[match(n_ret_cat, n_ret_tbl$category)]
  miss <- is.na(exact)
  if (any(miss)) {
    base_cat <- .base_category(n_ret_cat[miss])
    exact[miss] <- n_ret_tbl$n_retention_frac[
      match(base_cat, n_ret_tbl$category)
    ]
  }
  data$n_retention_frac <- exact
  data
}

#' The species part of a subcategory label ("Swine - Market" -> "Swine").
#' @noRd
.base_category <- function(category) {
  if (length(category) == 0L) {
    return(character())
  }
  u <- unique(category)
  mapped <- stringr::str_trim(stringr::str_extract(u, "^[^-]+"))
  mapped[match(category, u)]
}

#' Declare the retained-nitrogen fraction of a species IPCC omits.
#' @noRd
.assume_missing_n_retention <- function(data) {
  .fill_assumed_param(
    data,
    col = "n_retention_frac",
    kind = "husbandry_like",
    values = .named_values(
      ipcc_tier2_n_retention,
      "category",
      "n_retention_frac"
    ),
    quantity = "nitrogen retention fraction",
    tag = "n_retention",
    method_col = "method_manure_n2o"
  )
}

#' Calculate direct N2O from manure management.
#'
#' EF3 is always the mean over the row's own MMS distribution. Before whep#949
#' this branched on a `region` column being present, and a frame without one
#' (every Tier 2 frame) took the pasture EF3 for its whole manure stream,
#' liquid slurry and lagoons included. The MMS resolver needs no region: with
#' none it returns the `region == "Global"` split, which is the right
#' distribution to weight over, not a reason to abandon the weighting.
#' @noRd
.calc_direct_n2o <- function(data, options = list()) {
  opt <- .manure_options(options)
  data <- .resolve_manure_region(data, opt$mms_region, opt$mms_shares)
  data |>
    .calc_weighted_direct_n2o(
      .manure_ef3(opt$ef3_source, opt$slurry_crust),
      livestock_constants$n_to_n2o,
      opt$mms_region,
      opt$mms_shares,
      opt$pasture_n2o
    ) |>
    .stamp_assumption(
      "method_manure_n2o",
      paste0("ef3_", .ef3_method_tag(opt$ef3_source, opt$slurry_crust)),
      TRUE
    ) |>
    .stamp_pasture_excluded(opt$pasture_n2o)
}

#' Direct N2O weighted over the row's manure-management distribution.
#'
#' `ef3_tbl` is `.manure_ef3()`, the `ipcc_manure_ef3` rows of one edition for
#' the six MMS labels the engine carries, keyed on the pasture animal class as
#' well (see `.ef3_animal_class()`). An unresolved label aborts: it used to silently take the table's 0.005 `Other`
#' value, which is what put 80% of poultry manure on 0.005 where the litter
#' rows give 0.001 (whep#950).
#'
#' A species with no shipped split is the separate case, and the separate rule:
#' `.fill_assumed_mms_shares()` gives the four WHEP carries and the IPCC omits
#' an argued split first, and everything else still reaches the abort.
#' @noRd
.calc_weighted_direct_n2o <- function(
  data,
  ef3_tbl,
  n2o_to_n,
  mms_region = "as_available",
  mms_shares = "gleam_2_0",
  pasture_n2o = "include"
) {
  exclude_pasture <- identical(pasture_n2o, "exclude")
  reg_col <- .mms_region_col(mms_region)
  key_cols <- c(
    "species_gen",
    if (!is.null(reg_col) && rlang::has_name(data, reg_col)) reg_col
  )
  km <- .lve_key_index(data, key_cols)
  keys <- km$keys
  keys$row_id_n2o <- seq_len(nrow(keys))

  n2o_weighted <- keys |>
    .resolve_mms_shares(reg_col, shares = mms_shares) |>
    .fill_assumed_mms_shares(mms_shares) |>
    dplyr::mutate(ef3_class = .ef3_animal_class(species_gen)) |>
    dplyr::left_join(ef3_tbl, by = c("mms_type", "ef3_class")) |>
    .check_mms_matched("ef3") |>
    dplyr::summarise(
      weighted_ef3 = if (exclude_pasture) {
        sum(fraction * ef3 * !.is_pasture_mms(mms_type))
      } else {
        sum(fraction * ef3)
      },
      weighted_ef3_pasture = if (exclude_pasture) {
        0
      } else {
        sum(fraction * ef3 * .is_pasture_mms(mms_type))
      },
      mms_basis = dplyr::first(mms_basis),
      .by = row_id_n2o
    )

  key_pos <- match(seq_len(nrow(keys)), n2o_weighted$row_id_n2o)
  row_pos <- key_pos[km$idx]
  weighted_ef3 <- n2o_weighted$weighted_ef3[row_pos]
  weighted_ef3_pasture <- n2o_weighted$weighted_ef3_pasture[row_pos]
  mms_basis <- n2o_weighted$mms_basis[row_pos]
  .check_weighted_ef3(list(weighted_ef3 = weighted_ef3))

  n_animals <- .animal_count(data)
  n_excr <- data$n_excretion
  data$manure_n2o_direct <- n_animals * n_excr * weighted_ef3 * n2o_to_n
  data$manure_n2o_direct_pasture <- n_animals *
    n_excr *
    weighted_ef3_pasture *
    n2o_to_n
  if (any(!is.na(mms_basis))) {
    data <- .stamp_assumption(
      data,
      "method_manure_n2o",
      paste0("mms_assumed_", mms_basis),
      !is.na(mms_basis)
    )
  }
  data
}

#' Whether a manure-management label is the grazing stream.
#'
#' Pasture/range/paddock N is the one stream the IPCC reports under managed
#' soils (2019 Refinement Vol 4 Ch 11, F_PRP, EF3PRP) rather than manure
#' management (Ch 10). WHEP prices it in this chain, and reports that part
#' apart as `manure_n2o_direct_pasture` and `manure_n2o_indirect_pasture`
#' (whep#1524).
#' @noRd
.is_pasture_mms <- function(mms_type) {
  mms_type == "Pasture/Range/Paddock"
}

#' Stamp `pasture_n2o_excluded` once into `method_manure_n2o` when active.
#' @noRd
.stamp_pasture_excluded <- function(data, pasture_n2o) {
  if (!identical(pasture_n2o, "exclude")) {
    return(data)
  }
  already <- if (rlang::has_name(data, "method_manure_n2o")) {
    grepl("pasture_n2o_excluded", data$method_manure_n2o, fixed = TRUE)
  } else {
    rep(FALSE, nrow(data))
  }
  .stamp_assumption(
    data,
    "method_manure_n2o",
    "pasture_n2o_excluded",
    !already
  )
}

#' Fail closed on a row that resolved no weighted EF3.
#'
#' Every species now resolves a distribution and every system an EF3, so this
#' is the assertion that they do: it turns a future gap into a named abort
#' rather than the bare 0.005 that used to stand in for one.
#' @noRd
.check_weighted_ef3 <- function(data) {
  n_na <- sum(is.na(data$weighted_ef3))
  if (n_na == 0L) {
    return(invisible(NULL))
  }
  cli::cli_abort(c(
    "{n_na} row{?s} resolved no {.field weighted_ef3}.",
    i = "Every row should have taken either a shipped or a declared manure
         management distribution, so this is a gap neither covers."
  ))
}

#' Calculate indirect N2O (volatilization + leaching).
#'
#' Reads the `indirect_n2o_source` edition rows of `indirect_n2o_ef` -- no
#' hardcoded values -- and stamps the edition and the fraction form into
#' `method_manure_n2o` (whep#1245, whep#1365).
#'
#' Under `indirect_n2o_fractions = "per_mms"` (default) the volatilised and
#' leached fractions are weighted over the row's own manure-management split,
#' the same split the direct EF3 is weighted over: Table 10.22 (Updated)
#' `FracGasMS` and `FracLeachMS` for the managed systems (2019 Refinement,
#' Vol 4, Ch 10, Eq. 10.26 and 10.27 (Updated), pp. 10.76-10.77), and the
#' Ch 11 Table 11.3 `FracGASM` and `FracLEACH-(H)` for the pasture stream,
#' whose N the IPCC prices under managed soils (Eq. 11.9 and 11.10). See
#' `.indirect_mms_fractions()`. `"single"` is the form before whep#1365.
#' @noRd
.calc_indirect_n2o <- function(data, options = list()) {
  opt <- .manure_options(options)
  n2o_to_n <- 44 / 28
  edition <- opt$indirect_n2o_source

  ef4 <- .get_indirect_param("ef4_volatilization", edition)
  ef5 <- .get_indirect_param("ef5_leaching", edition)
  fracs <- .indirect_n2o_fractions(data, opt)

  n_animals <- .animal_count(data)
  n_excr <- data$n_excretion
  n2o_vol <- n_animals * n_excr * fracs$frac_gas * ef4 * n2o_to_n
  n2o_leach <- n_animals * n_excr * fracs$frac_leach * ef5 * n2o_to_n
  data$manure_n2o_indirect <- n2o_vol + n2o_leach
  data$manure_n2o_indirect_pasture <- n_animals *
    n_excr *
    (fracs$frac_gas_pasture * ef4 + fracs$frac_leach_pasture * ef5) *
    n2o_to_n
  data |>
    .stamp_assumption(
      "method_manure_n2o",
      paste0("indirect_", edition, "_", opt$indirect_n2o_fractions),
      TRUE
    ) |>
    .stamp_pasture_excluded(opt$pasture_n2o)
}

#' The volatilised and leached N fractions of each row, in row order.
#'
#' `frac_gas` and `frac_leach` price all the row's N (or managed manure only
#' when `pasture_n2o = "exclude"`); `frac_gas_pasture` and
#' `frac_leach_pasture` are the part of them carried by its
#' Pasture/Range/Paddock share, so the grazing N2O can be reported apart
#' (whep#1524).
#'
#' `"single"` gives every row the `frac_gasms` and `frac_leach` of
#' `indirect_n2o_ef`, the form before whep#1365: one Ch 11 fraction applied to
#' all excreted N, pasture and stored manure alike. Kept so earlier figures
#' stay reproducible; `frac_gasms` 0.20 is assumed, unverified.
#' @noRd
.indirect_n2o_fractions <- function(data, opt) {
  .check_lve_cols(data, c("species", "species_gen"), ".indirect_n2o_fractions")
  reg_col <- .mms_region_col(opt$mms_region)
  region_vec <- if (is.null(reg_col)) {
    NULL
  } else if (rlang::has_name(data, reg_col)) {
    data[[reg_col]]
  } else if (identical(opt$mms_region, "resolve")) {
    resolved <- .resolve_manure_region(data, opt$mms_region, opt$mms_shares)
    if (rlang::has_name(resolved, reg_col)) resolved[[reg_col]] else NULL
  } else {
    NULL
  }
  key_cols <- c("species_gen", "loss_category")
  key_list <- list(
    species_gen = data$species_gen,
    loss_category = .indirect_loss_category(data$species, data$species_gen)
  )
  if (!is.null(region_vec)) {
    key_list[[reg_col]] <- region_vec
    key_cols <- c(key_cols, reg_col)
  }
  km <- .lve_key_index(
    tibble::new_tibble(key_list, nrow = nrow(data)),
    key_cols
  )
  keys <- km$keys
  keys$row_id_indirect <- seq_len(nrow(keys))
  split <- keys |>
    .resolve_mms_shares(reg_col, shares = opt$mms_shares) |>
    .fill_assumed_mms_shares(opt$mms_shares, warn = FALSE) |>
    .check_mms_matched("fraction")
  fracs_u <- if (identical(opt$indirect_n2o_fractions, "single")) {
    .single_indirect_fractions(split, opt$indirect_n2o_source, opt$pasture_n2o)
  } else {
    .weighted_indirect_fractions(
      split,
      opt$indirect_n2o_source,
      opt$pasture_n2o
    )
  }
  tibble::new_tibble(
    list(
      frac_gas = fracs_u$frac_gas[km$idx],
      frac_leach = fracs_u$frac_leach[km$idx],
      frac_gas_pasture = fracs_u$frac_gas_pasture[km$idx],
      frac_leach_pasture = fracs_u$frac_leach_pasture[km$idx]
    ),
    nrow = nrow(data)
  )
}

#' One fraction on all of a row's N; its pasture part is the pasture share.
#' @noRd
.single_indirect_fractions <- function(
  split,
  edition,
  pasture_n2o = "include"
) {
  exclude_pasture <- identical(pasture_n2o, "exclude")
  gas <- .get_indirect_param("frac_gasms", edition)
  leach <- .get_indirect_param("frac_leach", edition)
  split |>
    dplyr::summarise(
      pasture = sum(fraction * .is_pasture_mms(mms_type)),
      frac_gas = if (exclude_pasture) {
        gas * sum(fraction * !.is_pasture_mms(mms_type))
      } else {
        gas
      },
      frac_leach = if (exclude_pasture) {
        leach * sum(fraction * !.is_pasture_mms(mms_type))
      } else {
        leach
      },
      .by = row_id_indirect
    ) |>
    dplyr::arrange(row_id_indirect) |>
    dplyr::transmute(
      frac_gas = .data$frac_gas,
      frac_leach = .data$frac_leach,
      frac_gas_pasture = if (exclude_pasture) 0 else gas * .data$pasture,
      frac_leach_pasture = if (exclude_pasture) 0 else leach * .data$pasture
    )
}

#' Table 10.22 fractions weighted over each row's manure-management split.
#' @noRd
.weighted_indirect_fractions <- function(
  split,
  edition,
  pasture_n2o = "include"
) {
  exclude_pasture <- identical(pasture_n2o, "exclude")
  split |>
    dplyr::left_join(
      .indirect_mms_fractions(edition),
      by = c("mms_type", "loss_category")
    ) |>
    .check_indirect_matched() |>
    dplyr::mutate(pasture = .is_pasture_mms(mms_type)) |>
    dplyr::summarise(
      frac_gas = if (exclude_pasture) {
        sum(fraction * frac_gas_ms * !pasture)
      } else {
        sum(fraction * frac_gas_ms)
      },
      frac_leach = if (exclude_pasture) {
        sum(fraction * frac_leach_ms * !pasture)
      } else {
        sum(fraction * frac_leach_ms)
      },
      frac_gas_pasture = if (exclude_pasture) {
        0
      } else {
        sum(fraction * frac_gas_ms * pasture)
      },
      frac_leach_pasture = if (exclude_pasture) {
        0
      } else {
        sum(fraction * frac_leach_ms * pasture)
      },
      .by = row_id_indirect
    ) |>
    dplyr::arrange(row_id_indirect) |>
    dplyr::select(-row_id_indirect)
}

#' The Table 10.22 animal category of each row.
#'
#' Table 10.22 publishes five categories: Swine, Dairy Cow, Poultry, Other
#' Cattle and Other animals. Buffalo, which it does not name, is priced as
#' Other Cattle: `species_taxonomy_bridge.csv` already folds buffalo into
#' `Cattle_meat` and so into the `Other Cattle` loss category of
#' [apply_management_losses()]. A species managed like another
#' (`.assumed_species_neighbours()`) takes that neighbour's category, so its
#' borrowed split (Poultry Manure included) meets a published row; everything
#' else is the table's own residual, Other animals.
#' @noRd
.indirect_loss_category <- function(species, species_gen) {
  .lve_map_pair(species, species_gen, function(sp, sg) {
    gen <- dplyr::coalesce(
      .assumed_neighbour_of(sg, "husbandry_like"),
      sg
    )
    dplyr::case_when(
      gen == "Cattle" & .is_dairy(sp) ~ "Dairy Cattle",
      gen %in% c("Cattle", "Buffalo") ~ "Other Cattle",
      gen %in% c("Swine", "Poultry") ~ gen,
      TRUE ~ "Other animals"
    )
  })
}

#' Volatilised and leached N fractions per (system, Table 10.22 category).
#'
#' The managed systems take the 2019 Table 10.22 (Updated) base-variant values
#' shipped in `manure_loss_fractions.csv`, the same rows
#' [apply_management_losses()] nets off the stored N, under either edition:
#' the 2006 Table 10.22 publishes FracGasMS for only some
#' system-category pairs (no daily spread outside dairy, no liquid/slurry
#' outside swine and dairy) and no FracLeachMS at all. The edition selects
#' EF4 and EF5 and the pasture fractions.
#'
#' Pasture/range/paddock N is not stored, so its CSV rows are zero. The IPCC
#' prices its volatilisation and leaching under managed soils, at FracGASM and
#' FracLEACH-(H) of Ch 11 Table 11.3 (2019 Refinement Eq. 11.9 and 11.10;
#' 0.21 and 0.24, or 0.20 and 0.30 in the 2006 Guidelines). The direct path
#' prices the same N at EF3_PRP. `build_crop_soil_n2o_extension()` prices
#' only manure applied to soils so the GHG footprint counts it once here, while
#' `build_nitrogen_balance()` also prices grazing excreta on grassland item 3000
#' (whep#1524; set `options = list(pasture_n2o = "exclude")` to exclude it here).
#' Like the single form before whep#1365, FracLEACH-(H) is applied in every
#' climate, though both editions take it as zero in dry ones.
#' @noRd
.indirect_mms_fractions <- function(edition) {
  gasm <- .get_indirect_param("frac_gasm", edition)
  leach <- .get_indirect_param("frac_leach", edition)
  .manure_loss_fractions() |>
    dplyr::transmute(
      mms_type,
      loss_category = animal_category,
      frac_gas_ms = dplyr::if_else(
        mms_type == "Pasture/Range/Paddock",
        gasm,
        frac_gas_ms
      ),
      frac_leach_ms = dplyr::if_else(
        mms_type == "Pasture/Range/Paddock",
        leach,
        frac_leach_ms
      )
    )
}

#' Fail closed on a (system, category) pair Table 10.22 has no row for.
#' @noRd
.check_indirect_matched <- function(joined) {
  bad <- joined |>
    dplyr::filter(is.na(frac_gas_ms) | is.na(frac_leach_ms)) |>
    dplyr::distinct(mms_type, loss_category)
  if (nrow(bad) == 0) {
    return(joined)
  }
  pairs <- paste(bad$mms_type, bad$loss_category, sep = " / ")
  cli::cli_abort(
    c(
      "No Table 10.22 nitrogen-loss fraction for {.val {pairs}}.",
      i = "Add the row to {.file inst/extdata/manure/manure_loss_fractions.csv}."
    ),
    class = "whep_missing_indirect_fraction"
  )
}

#' Get one edition's parameter value from the indirect_n2o_ef table.
#'
#' Aborts unless exactly one row matches, so a parameter an edition lacks
#' cannot silently become a zero-length factor.
#' @noRd
.get_indirect_param <- function(param_name, edition) {
  value <- indirect_n2o_ef$value[
    indirect_n2o_ef$parameter == param_name &
      indirect_n2o_ef$edition == edition
  ]
  if (length(value) != 1L) {
    cli::cli_abort(
      "{.val {param_name}} has {length(value)} {.val {edition}} row{?s} in
       {.field indirect_n2o_ef}; expected 1."
    )
  }
  value
}

#' Join EF table handling subcategories by aggregation.
#'
#' Falls back to mean EF across subcategories (e.g.
#' "Swine - Market" / "Swine - Breeding") when an exact
#' match on the join column is not found.
#' @noRd
.join_ef_with_subcategories <- function(
  data,
  ef_tbl,
  join_col,
  ef_col
) {
  ef_agg <- ef_tbl |>
    dplyr::mutate(
      species_base = stringr::str_extract(
        category,
        "^[^-]+"
      ) |>
        stringr::str_trim()
    ) |>
    dplyr::summarise(
      ef_agg = mean(.data[[ef_col]], na.rm = TRUE),
      .by = species_base
    )

  data |>
    dplyr::left_join(
      ef_tbl,
      by = stats::setNames("category", join_col)
    ) |>
    dplyr::left_join(
      ef_agg,
      by = stats::setNames("species_base", join_col)
    ) |>
    dplyr::mutate(
      !!rlang::sym(ef_col) := dplyr::coalesce(
        .data[[ef_col]],
        ef_agg
      )
    ) |>
    dplyr::select(-ef_agg)
}

# Manure engine options ----

#' Validate and default the manure engine's options.
#'
#' The `mms_region` and climate defaults reproduce the behaviour in force
#' before whep#949 exactly: the `region == "Global"` MMS split on any frame
#' that does not already carry a `region` column, and an assumed Temperate
#' climate zone. Five defaults do not: whep#1022 moved `mcf_source` off the
#' shipped MCF table onto the 2019 Refinement, whep#958 moved `mms_shares`
#' off the unsourced placeholder table onto the GLEAM 2.0 ingest,
#' whep#1137 made `pasture_bo` honour the Bo the Refinement pairs with its
#' pasture MCF, and whep#1028 made `tier2_uncovered` fill species with no
#' Tier 2 method from Tier 1 instead of leaving them `NA`, and whep#1245 made
#' `indirect_n2o_source` read the 2019 Table 11.3 EF5 and FracLEACH-(H) that
#' the shipped table had cited while holding the 2006 values. whep#601 moved
#' `enteric_ef_source`, `ef3_source` and `nex_source` off tables that held
#' 2006, mixed or unpublished values under a 2019 name onto the 2019
#' Refinement.
#' @noRd
.manure_options <- function(options = list()) {
  defaults <- list(
    mms_shares = "gleam_2_0",
    mms_region = "as_available",
    mcf_source = "ipcc_2019",
    climate_source = "assumed",
    assumed_climate_zone = "Temperate",
    tier2_uncovered = "tier1",
    pasture_bo = "paired",
    indirect_n2o_source = "ipcc_2019",
    enteric_ef_source = "ipcc_2019",
    ef3_source = "ipcc_2019",
    ef_edition = NULL,
    slurry_crust = "half",
    indirect_n2o_fractions = "per_mms",
    pasture_n2o = "include",
    nex_source = "ipcc_2019",
    nex_missing = "error",
    camelid_mapping = "legacy_camels"
  )
  if (!is.list(options) || is.data.frame(options)) {
    cli::cli_abort(
      "Manure {.arg options} must be a named list, not \\
       {.obj_type_friendly {options}}.",
      class = "whep_manure_options"
    )
  }
  if (length(options) > 0L) {
    nms <- names(options)
    if (is.null(nms) || anyNA(nms) || any(!nzchar(nms))) {
      cli::cli_abort(
        "Every entry in manure {.arg options} must be named.",
        class = "whep_manure_options"
      )
    }
  }
  unknown <- setdiff(names(options), names(defaults))
  if (length(unknown) > 0) {
    cli::cli_abort(
      "Unknown manure {.arg options}: {.val {unknown}}. \\
       Valid names are {.val {names(defaults)}}.",
      class = "whep_manure_options"
    )
  }
  # rlang::arg_match() needs a symbol, so each option is bound to one first.
  opt <- utils::modifyList(defaults, options, keep.null = TRUE)
  mms_shares <- opt$mms_shares
  mms_region <- opt$mms_region
  mcf_source <- opt$mcf_source
  climate_source <- opt$climate_source
  assumed_climate_zone <- opt$assumed_climate_zone
  tier2_uncovered <- opt$tier2_uncovered
  pasture_bo <- opt$pasture_bo
  indirect_n2o_source <- opt$indirect_n2o_source
  ef_resolved <- .resolve_ef_edition(options, opt)
  slurry_crust <- opt$slurry_crust
  indirect_n2o_fractions <- opt$indirect_n2o_fractions
  pasture_n2o <- opt$pasture_n2o
  nex_source <- opt$nex_source
  nex_missing <- opt$nex_missing
  camelid_mapping <- opt$camelid_mapping
  list(
    mms_shares = .mms_shares_arg(mms_shares),
    mms_region = rlang::arg_match(
      mms_region,
      c("as_available", "resolve", "global")
    ),
    mcf_source = rlang::arg_match(
      mcf_source,
      c("ipcc_2019", "ipcc_2006", "as_shipped")
    ),
    climate_source = rlang::arg_match(
      climate_source,
      c("assumed", "from_data")
    ),
    assumed_climate_zone = rlang::arg_match(
      assumed_climate_zone,
      c("Cool", "Temperate", "Warm")
    ),
    tier2_uncovered = rlang::arg_match(
      tier2_uncovered,
      c("tier1", "leave_na", "abort")
    ),
    pasture_bo = rlang::arg_match(pasture_bo, c("paired", "species")),
    indirect_n2o_source = rlang::arg_match(
      indirect_n2o_source,
      c("ipcc_2019", "ipcc_2006")
    ),
    enteric_ef_source = ef_resolved$enteric_ef_source,
    ef3_source = ef_resolved$ef3_source,
    ef_edition = ef_resolved$ef_edition,
    slurry_crust = .slurry_crust_arg(slurry_crust),
    indirect_n2o_fractions = rlang::arg_match(
      indirect_n2o_fractions,
      c("per_mms", "single")
    ),
    pasture_n2o = rlang::arg_match(pasture_n2o, c("include", "exclude")),
    nex_source = .nex_source_arg(nex_source),
    nex_missing = rlang::arg_match(nex_missing, c("error", "as_shipped")),
    camelid_mapping = .camelid_mapping_arg(camelid_mapping)
  )
}

#' Validate the `camelid_mapping` option.
#' @noRd
.camelid_mapping_arg <- function(camelid_mapping) {
  rlang::arg_match(camelid_mapping, c("legacy_camels", "distinct"))
}

#' Resolve `species_gen` respecting `camelid_mapping`.
#' @noRd
.resolve_species_gen <- function(data, camelid_mapping) {
  if (!rlang::has_name(data, "species_gen")) {
    return(dplyr::mutate(
      data,
      species_gen = .get_general_species(species, camelid_mapping)
    ))
  }
  if (identical(camelid_mapping, "distinct")) {
    rekey <- !is.na(data$species) & .is_other_camelid(data$species)
    data$species_gen[rekey] <- "Camelids, other"
  }
  dplyr::mutate(
    data,
    species_gen = dplyr::coalesce(
      species_gen,
      .get_general_species(species, camelid_mapping)
    )
  )
}

#' TRUE when any emission method column already carries the camelid-borrow tag.
#' @noRd
.has_camelid_borrow_stamp <- function(data) {
  cols <- intersect(
    c("method_enteric", "method_manure_ch4", "method_manure_n2o"),
    names(data)
  )
  for (col in cols) {
    if (any(grepl("camelid_borrowed_camels", data[[col]], fixed = TRUE))) {
      return(TRUE)
    }
  }
  FALSE
}

#' Stamp and warn once when legacy camelid mapping borrows Camels coefficients.
#' @noRd
.stamp_camelid_borrow <- function(data, method_col, camelid_mapping) {
  if (!identical(camelid_mapping, "legacy_camels") || nrow(data) == 0L) {
    return(data)
  }
  borrowed <- !is.na(data$species) &
    .is_other_camelid(data$species) &
    !is.na(data$species_gen) &
    data$species_gen == "Camels"
  if (!any(borrowed)) {
    return(data)
  }
  if (!.has_camelid_borrow_stamp(data)) {
    sp <- sort(unique(data$species[borrowed]))
    cli::cli_warn(
      c(
        "!" = "Legacy {.arg camelid_mapping} = {.val legacy_camels} maps \\
               {.val {sp}} onto {.val Camels} (217 kg TAM).",
        i = "Stamped {.val camelid_borrowed_camels} in the method column; pass \\
             {.code options = list(camelid_mapping = 'distinct')} to keep \\
             other camelids separate."
      ),
      class = "whep_camelid_borrowed_camels"
    )
  }
  already <- if (rlang::has_name(data, method_col)) {
    grepl("camelid_borrowed_camels", data[[method_col]], fixed = TRUE)
  } else {
    rep(FALSE, nrow(data))
  }
  .stamp_assumption(
    data,
    method_col,
    "camelid_borrowed_camels",
    borrowed & !already
  )
}

#' Resolve optional paired `ef_edition` switch against explicit EF options.
#' @noRd
.resolve_ef_edition <- function(options, opt) {
  ef_edition <- opt$ef_edition
  if (is.null(ef_edition)) {
    return(list(
      ef_edition = NULL,
      enteric_ef_source = .enteric_ef_source_arg(opt$enteric_ef_source),
      ef3_source = .ef3_source_arg(opt$ef3_source)
    ))
  }
  ef_edition <- rlang::arg_match(
    ef_edition,
    c("legacy", "ipcc_2019_refinement")
  )
  target <- if (identical(ef_edition, "legacy")) {
    "as_shipped"
  } else {
    "ipcc_2019_refinement"
  }
  for (field in c("enteric_ef_source", "ef3_source")) {
    if (field %in% names(options) && !identical(options[[field]], target)) {
      cli::cli_abort(
        "Conflicting options: {.arg ef_edition} {.val {ef_edition}} requires \\
         {.arg {field}} {.val {target}}, not {.val {options[[field]]}}.",
        class = "whep_manure_options"
      )
    }
  }
  list(
    ef_edition = ef_edition,
    enteric_ef_source = target,
    ef3_source = target
  )
}

#' Validate the `enteric_ef_source` option.
#' @noRd
.enteric_ef_source_arg <- function(enteric_ef_source) {
  rlang::arg_match(
    enteric_ef_source,
    c("ipcc_2019", "ipcc_2019_refinement", "as_shipped")
  )
}

#' Validate the `nex_source` option.
#' @noRd
.nex_source_arg <- function(nex_source) {
  rlang::arg_match(
    nex_source,
    c("ipcc_2019", "ipcc_2019_refinement", "ipcc_2006", "as_shipped")
  )
}

#' Validate the `ef3_source` option, shared with [apply_management_losses()].
#' @noRd
.ef3_source_arg <- function(ef3_source) {
  rlang::arg_match(
    ef3_source,
    c("ipcc_2019", "ipcc_2019_refinement", "as_shipped")
  )
}

#' Validate the `slurry_crust` option, shared with [apply_management_losses()].
#' @noRd
.slurry_crust_arg <- function(slurry_crust) {
  rlang::arg_match(slurry_crust, c("half", "none", "all"))
}

#' Which column `.resolve_mms_shares()` keys the MMS split on.
#'
#' `NULL` makes it use the `region == "Global"` rows for every row.
#' @noRd
.mms_region_col <- function(mms_region) {
  if (identical(mms_region, "global")) NULL else "region"
}

#' Which MCF table `.calc_weighted_mcf()` reads.
#'
#' `"ipcc_2019"` is the default: it is the current IPCC guidance, and the
#' shipped table it replaces carries six cells that match no column of either
#' edition (whep#601), so its provenance could not be established. Relative to
#' `"as_shipped"` the default changes three live rows -- the
#' pasture/range/paddock triple becomes the Refinement's single 0.47 percent,
#' and liquid/slurry and the anaerobic lagoon become the Refinement's own
#' sub-zone values instead of an off-class column of the 2006 per-degree row.
#' `"ipcc_2006"` differs from `"as_shipped"` in the latter two only, and
#' `"as_shipped"` stays selectable so an older run can be reproduced.
#'
#' Each also returns `paired_bo_m3_kg_vs`, the `Bo` an MCF is published with
#' where the edition pairs one (only the 2019 pasture row; whep#1137), `NA`
#' elsewhere and throughout `"as_shipped"`.
#'
#' All three keep `climate_mcf`'s key space, so the join in
#' `.calc_weighted_mcf()` is unchanged and an MMS label no table carries
#' still aborts in `.check_mms_matched()`.
#' @noRd
.mcf_table <- function(mcf_source) {
  if (identical(mcf_source, "as_shipped")) {
    return(
      climate_mcf |>
        dplyr::select(mms_type, climate_zone, mcf_percent) |>
        dplyr::mutate(paired_bo_m3_kg_vs = NA_real_)
    )
  }
  climate_mcf_ipcc |>
    dplyr::filter(edition == mcf_source) |>
    dplyr::select(mms_type, climate_zone, mcf_percent, paired_bo_m3_kg_vs)
}

#' Resolve the IPCC region the MMS split is keyed on, and record which split
#' the frame will take.
#'
#' `"resolve"` is opt-in because the only thing a region changes here is which
#' rows of `regional_mms_distribution` apply, and turning it on moves numbers
#' on every Tier 2 frame at once; that is a decision for the maintainer, not a
#' wiring cleanup (whep#949). Before whep#958 there was a second reason -- the
#' region-specific rows were an unsourced placeholder (whep#921) -- which the
#' GLEAM 2.0 ingest removed. This mirrors `split_manure_management()`, whose
#' `mms_source` defaults to the Global rows.
#'
#' A `"resolve"` request that cannot be honoured -- no `polity_code`,
#' `reporting_polity_code`, or `iso3` (or legacy `area_code`) to resolve a
#' region from -- warns rather than aborting,
#' because a frame with no territory (a global aggregate, a toy example) is a
#' legitimate input; `method_mms` then records the split actually used. The CH4
#' and N2O legs both pass through here, so an existing `method_mms` means the
#' frame has already been resolved and warned about once.
#'
#' `method_mms` names both halves of the choice, `"<shares>/<source>"`, the
#' same string `split_manure_management()` stamps: which half of
#' `regional_mms_distribution` was read, then how it was keyed. Recording only
#' the keying would leave the sourced-vs-placeholder choice invisible in the
#' extension output that carries this column downstream (whep#958, whep#1029).
#' @noRd
.resolve_manure_region <- function(data, mms_region, mms_shares) {
  resolved_before <- rlang::has_name(data, "method_mms")
  if (identical(mms_region, "resolve") && !rlang::has_name(data, "region")) {
    if (.has_gleam_region_key(data)) {
      data <- .add_ipcc_region(data)
    } else if (!resolved_before) {
      cli::cli_warn(
        c(
          "{.arg mms_region} {.val resolve} needs {.var polity_code}, \\
           {.var reporting_polity_code}, or {.var iso3}; the frame carries \\
           none.",
          i = "Using the {.val Global} MMS split; {.var method_mms} records it."
        ),
        class = "whep_no_region_key"
      )
    }
  }
  regional <- !identical(mms_region, "global") &&
    rlang::has_name(data, "region")
  keying <- if (regional) "region_specific" else "regional_default"
  dplyr::mutate(data, method_mms = paste0(mms_shares, "/", keying))
}

#' Attach the climate zone the MCF is read at, and record where it came from.
#'
#' `climate_source` is the one place the question "where does the zone come
#' from" is answered, and it is answered per row rather than per frame. A zone
#' the frame already carries always wins, so nothing supplied upstream is
#' discarded and those rows are stamped `climate_from_data`. Only the rows left
#' without one reach `climate_source`, which is why a hole inside a supplied
#' column and a wholly absent column are the same case here: both are an absent
#' quantity, and refusing either would drop an animal whose manure exists out of
#' the balance.
#'
#' `"from_data"` refuses to fill and aborts. `"assumed"` fills with
#' `assumed_climate_zone`, which is ASSUMED, UNVERIFIED for any particular row:
#' `"Temperate"` is the middle of the three zones `climate_mcf` keys, so it is
#' the least-committal choice, not a measurement, and `assumed_climate_zone`
#' exists so the sensitivity to it can be measured (whep#949). A gap inside a
#' supplied column also warns, because there the caller meant to resolve the
#' zone and a row got away; a wholly absent column is the documented default and
#' stamps without warning.
#'
#' An unknown *label* is not an absence and is not filled: see
#' `.check_climate_zone()`.
#' @noRd
.apply_climate_zone <- function(data, opt) {
  supplied <- rlang::has_name(data, "climate_zone")
  if (!supplied) {
    data <- dplyr::mutate(data, climate_zone = NA_character_)
  }
  gap <- is.na(data$climate_zone)
  data <- .stamp_assumption(
    data,
    "method_manure_ch4",
    "climate_from_data",
    !gap
  )
  if (any(gap)) {
    data <- .fill_climate_zone(data, gap, opt, warn = supplied)
  }
  .check_climate_zone(data)
  data
}

#' Fill the rows that carry no climate zone, the way `climate_source` says.
#' @noRd
.fill_climate_zone <- function(data, gap, opt, warn) {
  if (identical(opt$climate_source, "from_data")) {
    cli::cli_abort(
      "{.arg climate_source} {.val from_data} needs a {.var climate_zone} \\
       column holding one of {.val {c('Cool', 'Temperate', 'Warm')}} for \\
       every row; {sum(gap)} row{?s} {?has/have} none.",
      class = "whep_missing_climate_zone"
    )
  }
  zone <- opt$assumed_climate_zone
  if (warn) {
    cli::cli_warn(c(
      "!" = "{sum(gap)} row{?s} {?has/have} no {.field climate_zone}.",
      i = "Assumed {.val {zone}} and stamped in {.field method_manure_ch4};
           resolve it upstream and pass it in {.field climate_zone}."
    ))
  }
  if (!is.character(data$climate_zone)) {
    data$climate_zone <- as.character(data$climate_zone)
  }
  data$climate_zone[gap] <- zone
  .stamp_assumption(
    data,
    "method_manure_ch4",
    paste0("climate_assumed_", tolower(zone)),
    gap
  )
}

#' Abort when the MMS split did not resolve a coefficient for every row.
#'
#' Both manure coefficient joins are by MMS label, and an unmatched label used
#' to take a flat default -- 2.0% for the MCF, 0.005 (IPCC's `Other`) for EF3
#' -- indistinguishable in the output from a real table hit. That is what hid
#' whep#950 for as long as it hid. A label the tables do not carry, or a
#' species `regional_mms_distribution` has no rows for, is a vocabulary defect
#' in the shipped tables: the user cannot work around it and no alternative
#' value is defensible, so it aborts naming what is missing. This is also what
#' `split_manure_management()` and `apply_management_losses()` do on the same
#' tables.
#' @noRd
.check_mms_matched <- function(joined, coef_col) {
  missing_species <- unique(joined$species_gen[is.na(joined$mms_type)])
  if (length(missing_species) > 0) {
    cli::cli_abort(
      "No {.var regional_mms_distribution} rows for species \\
       {.val {missing_species}}.",
      class = "whep_missing_mms_species"
    )
  }
  bad <- joined |>
    dplyr::filter(is.na(.data[[coef_col]])) |>
    dplyr::distinct(mms_type, dplyr::across(dplyr::any_of("climate_zone")))
  if (nrow(bad) == 0) {
    return(joined)
  }
  if (identical(coef_col, "ef3")) {
    cli::cli_abort(
      c(
        "No EF3 for manure-management system{?s} {.val {bad$mms_type}}.",
        i = "Add its row to {.field ipcc_manure_ef3} for the edition in \\
             use."
      ),
      class = "whep_missing_ef3"
    )
  }
  if (identical(coef_col, "fraction")) {
    cli::cli_abort(
      c(
        "No MMS fraction for system{?s} {.val {bad$mms_type}}.",
        i = "Every row in {.var regional_mms_distribution} needs a \\
             non-missing {.field fraction}."
      ),
      class = "whep_missing_mms_fraction"
    )
  }
  pairs <- paste(bad$mms_type, bad$climate_zone, sep = " / ")
  cli::cli_abort(
    c(
      "No {.var climate_mcf} row for system / climate zone \\
       {.val {pairs}}.",
      i = "Every MMS type in {.var regional_mms_distribution} needs an MCF at \\
           the climate zone in use."
    ),
    class = "whep_missing_mcf"
  )
}
