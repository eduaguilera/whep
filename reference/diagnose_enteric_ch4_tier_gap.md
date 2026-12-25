# Diagnose Tier 2 versus Tier 1 enteric CH4 emission gaps

Decomposes the difference between IPCC Tier 2 and Tier 1 enteric methane
(`CH4`) emissions across polities, species, and IPCC regions into five
exact, telescoping additive attributions and matching multiplicative
ratios (`eduaguilera/whep#1127`).

For every `(territory, [year,] species)` key, the diagnostic builds six
checkpoints from the Tier 1 comparator `C0` to the evaluated Tier 2 run
`C5`:

- `C0` (`tier1_ref_ch4`): Tier 1 comparator emissions, either supplied
  in `tier1_ref` (such as pinned FAOSTAT IPCC 2006 Tier 1) or computed
  from `data` using `tier1_source`.

- `C1` (`tier1_2019_ref_heads_ch4`): IPCC (2019) Refinement Tier 1
  emissions evaluated at the comparator's head count `heads_tier1`.

- `C2` (`tier1_2019_ch4`): IPCC (2019) Refinement Tier 1 emissions
  evaluated at the Tier 2 head count `heads_tier2`.

- `C3` (`tier2_canonical_ch4`): Canonical Tier 2 emissions using
  `method_cohorts = "milk_animals"` (FAOSTAT dairy cattle routed to
  milking cows, `whep#1446`) and zero weight gain on mature cohorts
  (IPCC 2019 Refinement Vol. 4 Ch. 10 p. 10.18, `whep#1471`).

- `C4` (`tier2_cohort_ch4`): Tier 2 emissions under the evaluated cohort
  split (`tier2_config$method_cohorts` or supplied `cohort` rows) with
  zero weight gain on mature cohorts.

- `C5` (`tier2_ch4`): Evaluated Tier 2 emissions under both the
  evaluated cohort split and `tier2_config$adult_weight_gain`.

From these six checkpoints, five disjoint additive deltas sum
identically to `total_gap = C5 - C0` to double-precision accuracy:

1.  `delta_comparator_edition = C1 - C0`: Tier 1 edition / comparator
    shift (for example IPCC 2006 Guidelines Tables 10.10 and 10.11
    versus IPCC 2019 Refinement Tables 10.10 and 10.11 Updated).

2.  `delta_head_count = C2 - C1`: Head-count mismatch between the Tier 2
    input and the Tier 1 comparator, priced at the IPCC 2019 Tier 1 EF.

3.  `delta_ge_ym_residual = C3 - C2`: Remaining Tier 2 biophysical
    energy balance versus IPCC 2019 Tier 1 EF difference (live weights,
    milk yield lactation energy `NEl`, growing-cohort `NEg`, activity,
    pregnancy, ambient temperature, diet digestible energy `DE%`, and
    `Ym`).

4.  `delta_cohort_split = C4 - C3`: Cohort-split distortion relative to
    canonical `milk_animals` dairy routing (negative for dairy cattle
    when cows are split uniformly across six cohorts).

5.  `delta_adult_weight_gain = C5 - C4`: Net energy for growth (`NEg`,
    IPCC Eq. 10.6) booked on mature cohorts (`"Adult Female"`,
    `"Adult Male"`, `"Adult"`, `"Sows"`, `"Boars"`, `"Layers"`).

Whenever all checkpoints are strictly positive, the five corresponding
multiplicative ratios (`ratio_comparator_edition = C1 / C0`,
`ratio_head_count = C2 / C1`, `ratio_ge_ym_residual = C3 / C2`,
`ratio_cohort_split = C4 / C3`, `ratio_adult_weight_gain = C5 / C4`)
multiply identically to `total_ratio = C5 / C0`.

Rows with missing (`NA`) checkpoint values (for example an unresolved
external comparator row or an uncovered species under
`options$tier2_uncovered = "leave_na"`) stay `NA` in `by_polity_species`
and are excluded jointly from both sides of the rolled-up totals in
`by_species`, `by_region`, and `summary`, with their count recorded in
`n_na_rows` so incomplete rows never turn into zeros or break paired
totals.

This function is a pure offline diagnostic and leaves all default WHEP
emission pipelines unchanged (Policy 18).

## Usage

``` r
diagnose_enteric_ch4_tier_gap(
  data,
  tier1_ref = NULL,
  tier1_source = c("ipcc_2019", "as_shipped", "ipcc_2019_refinement"),
  tier2_config = list(),
  unit = c("kt", "kg"),
  options = list()
)
```

## Arguments

- data:

  Data frame or tibble of livestock herds carrying `species`, `heads`
  (or `cohort_heads` when already expanded with `cohort`), and a
  territorial key (`polity_code`, `reporting_polity_code`, `iso3`, or
  `region`). Optional columns include `year`, `diet_quality`,
  `milk_yield_kg_day`, `weight_gain_kg_day`, `weight`, `temperature_c`,
  `pregnant_fraction`, `fat_percent`, `protein_percent`,
  `lactose_percent`, and `system`. Missing or absent `diet_quality`
  entries are explicitly set to `"Medium"` for the diagnostic run and
  recorded in `summary`.

- tier1_ref:

  Optional data frame or tibble giving external Tier 1 comparator
  enteric CH4 emissions (for example pinned FAOSTAT IPCC 2006 Tier 1
  from `spatialize-livestock-country-data`). Must carry the same
  territorial key column as `data`, `species` (or unambiguous
  single-species `species_group`), optional `year`, an emission column
  (`enteric_ch4_kt`, `enteric_ch4_tier1`, or `enteric_ch4_kg`), and
  optional `heads` (or `heads_ref`). When `NULL` (default), Tier 1
  comparator emissions are computed from `data` using `tier1_source`.

- tier1_source:

  Character scalar selecting the WHEP Tier 1 emission factor source when
  `tier1_ref` is `NULL`: `"ipcc_2019"` (default, current WHEP Tier 1
  default from
  [ipcc_enteric_ef_tier1](https://eduaguilera.github.io/whep/reference/ipcc_enteric_ef_tier1.md)),
  `"as_shipped"` (legacy pre-`whep#601` tables predominantly holding
  IPCC 2006 Tables 10.10 and 10.11), or `"ipcc_2019_refinement"`
  (verified CSV table from
  [`get_ipcc_2019_refinement_coefs()`](https://eduaguilera.github.io/whep/reference/get_ipcc_2019_refinement_coefs.md)).
  Ignored when `tier1_ref` is supplied.

- tier2_config:

  Optional named list configuring the evaluated Tier 2 run and optional
  counterfactual sensitivities:

  - `method_cohorts`: `"milk_animals"` (default, routes
    `"Cattle, dairy"` to `"Adult Female"`) or `"uniform"` (equal split
    across cohorts).

  - `adult_weight_gain`: `"zero_mature"` (default, zero `NEg` on mature
    cohorts per IPCC 2019 p. 10.18), `"species_default"` (applies
    species default or supplied `weight_gain_kg_day` to mature cohorts
    to reproduce pre-`whep#1471` behavior), or `"as_supplied"` (retains
    caller-supplied `weight_gain_kg_day` verbatim on mature cohorts).

  - `system_shares`: Optional custom system-share tibble passed to
    [`calculate_cohorts_systems()`](https://eduaguilera.github.io/whep/reference/calculate_cohorts_systems.md).
    Default `NULL`.

  - `include_sensitivity`: Logical scalar. If `TRUE` (default), returns
    one-at-a-time counterfactual sensitivities (`uniform_cohorts`,
    `adult_weight_gain`, `zero_milk_yield`, `diet_low`, `diet_high`) in
    `sensitivity`.

- unit:

  Character scalar giving the output emission unit: `"kt"` (default,
  kilotonnes CH4, where `1 kt = 1e6 kg`) or `"kg"` (kilograms CH4).

- options:

  A named list of manure-engine options. All but ten defaults reproduce
  the behaviour in force before whep#949. The exceptions are
  `enteric_ef_source`, `ef3_source`, `slurry_crust` and `nex_source`,
  which since whep#601 read the 2019 Refinement's Tier 1 enteric
  factors, direct manure N2O EF3 and Tier 1 N excretion and move Tier 1
  enteric CH4, both tiers' direct manure N2O and Tier 1 manure N2O,
  `mcf_source`, which moved from the shipped table to the 2019
  Refinement in whep#1022 and does move Tier 2 manure CH4, `mms_shares`,
  which moved from the unsourced placeholder table to the GLEAM 2.0
  ingest in whep#958 and does move both tiers' manure N2O, `pasture_bo`,
  which since whep#1137 pairs the 2019 pasture MCF with its published
  `Bo` and moves Tier 2 manure CH4, and `tier2_uncovered`, which since
  whep#1028 gives species with no Tier 2 method their Tier 1 values
  instead of `NA`, `indirect_n2o_source`, which since whep#1245 reads
  the 2019 Refinement's leaching factors and moves both tiers' indirect
  manure N2O, and `indirect_n2o_fractions`, which since whep#1365
  weights the Table 10.22 fractions over the manure-management split and
  moves it again.

  `indirect_n2o_source` selects the edition of
  [indirect_n2o_ef](https://eduaguilera.github.io/whep/reference/indirect_n2o_ef.md)
  the indirect manure N2O reads:

  - `"ipcc_2019"` (default): EF5 0.011 and FracLEACH-(H) 0.24, from Vol
    4, Ch 11, Table 11.3 (Updated), p. 11.26 of the 2019 Refinement, the
    current IPCC guidance and the EF5 the nitrogen balance already uses.

  - `"ipcc_2006"`: EF5 0.0075 and FracLEACH-(H) 0.30, from Table
    11.3, p. 11.24 of the 2006 Guidelines. These are the values WHEP
    shipped before whep#1245 under a 2019 citation, kept selectable so
    earlier figures stay reproducible.

  EF4 (0.010) is the same under both. The edition also selects the Ch 11
  FracGASM (0.21 in 2019, 0.20 in 2006) the pasture stream is priced at.

  `indirect_n2o_fractions` selects which nitrogen fractions the indirect
  manure N2O volatilises and leaches:

  - `"per_mms"` (default): IPCC 2019 Refinement, Vol 4, Ch 10, Eq. 10.26
    and 10.27 (Updated), pp. 10.76-10.77. `FracGasMS` and `FracLeachMS`
    per animal category and system, from Table 10.22 (Updated), pp.
    10.96-10.97, weighted over the row's own manure-management split,
    the same split the direct EF3 is weighted over.
    Pasture/range/paddock N, which Table 10.22 does not cover, is priced
    at the Ch 11 Table 11.3 FracGASM and FracLEACH-(H) (Eq. 11.9 and
    11.10) when `pasture_n2o = "include"`.
    [`build_nitrogen_balance()`](https://eduaguilera.github.io/whep/reference/build_nitrogen_balance.md)
    and
    [`calculate_soil_n2o()`](https://eduaguilera.github.io/whep/reference/calculate_soil_n2o.md)
    also price this grazing N on grassland excreta rows
    (`item_cbs_code == 3000`), whereas
    [`build_crop_soil_n2o_extension()`](https://eduaguilera.github.io/whep/reference/build_crop_soil_n2o_extension.md)
    omits `F_PRP` on purpose so WHEP's GHG footprint counts it once
    (whep#1524). The managed-system fractions are the 2019 table's under
    either edition, as in
    [`apply_management_losses()`](https://eduaguilera.github.io/whep/reference/apply_management_losses.md):
    the 2006 Table 10.22 leaves most pairs blank.

  - `"single"`: one FracGasMS 0.20 (assumed, unverified) and one
    FracLEACH-(H) on all excreted N, the form before whep#1365. Kept so
    earlier figures stay reproducible.

  `method_manure_n2o` records both choices, e.g.
  `indirect_ipcc_2019_per_mms` or `indirect_ipcc_2006_single`.

  `pasture_n2o` selects whether direct and indirect N2O from grazing
  deposition (`Pasture/Range/Paddock`) are included in
  `manure_n2o_direct`, `manure_n2o_indirect` and `manure_n2o_total`
  (whep#1524):

  - `"include"` (default): include the grazing share (priced at IPCC
    2019 Vol 4 Ch 11 Table 11.1 `EF3PRP` for direct N2O and Table 11.3
    `FracGASM` and `FracLEACH-(H)` for indirect N2O) inside the manure
    N2O totals, and also report it apart in `manure_n2o_direct_pasture`
    and `manure_n2o_indirect_pasture`. Keeps
    [`build_livestock_ghg_extension()`](https://eduaguilera.github.io/whep/reference/build_livestock_ghg_extension.md)
    complete because
    [`build_crop_soil_n2o_extension()`](https://eduaguilera.github.io/whep/reference/build_crop_soil_n2o_extension.md)
    omits `F_PRP`.

  - `"exclude"`: zero the `Pasture/Range/Paddock` share in direct and
    indirect manure N2O (`manure_n2o_direct_pasture = 0`,
    `manure_n2o_indirect_pasture = 0`) and stamp `pasture_n2o_excluded`
    in `method_manure_n2o`. The resulting totals cover managed manure
    systems only (IPCC Vol 4 Ch 10 categories `3A2` direct and `3C6`
    indirect; UNFCCC CRF `3.B.2`). Use this when combining livestock
    manure N2O with a managed-soils chain that prices grazing excreta
    under IPCC Ch 11 (`3C4`/`3C5`; UNFCCC CRF `3.D`), such as
    [`build_nitrogen_balance()`](https://eduaguilera.github.io/whep/reference/build_nitrogen_balance.md)
    or
    [`calculate_soil_n2o()`](https://eduaguilera.github.io/whep/reference/calculate_soil_n2o.md),
    or when comparing against a manure-management-only inventory. Manure
    CH4 is unchanged because IPCC Ch 10 includes `Pasture/Range/Paddock`
    CH4 under Manure Management (`3A2`, CRF `3.B.1`).

  `enteric_ef_source` selects the Tier 1 enteric CH4 emission factors.
  Although it sits among the manure-engine options, it governs the
  enteric path only:

  - `"ipcc_2019"` (default):
    [ipcc_enteric_ef_tier1](https://eduaguilera.github.io/whep/reference/ipcc_enteric_ef_tier1.md),
    the 2019 Refinement's Tables 10.10 and 10.11 (Updated) as published:
    cattle and buffalo by IPCC region, and sheep, goats and swine at the
    productivity system the Table 10.10 footnote assigns the region
    (high in North America, Europe and Oceania, low elsewhere). A row
    the edition prices at nothing keeps the as-shipped factor, stamped
    `enteric_ef_as_shipped_fallback`.

  - `"ipcc_2019_refinement"`: reads the same verified 2019 Refinement
    Tier 1 factors directly from the versioned CSV
    `get_ipcc_2019_refinement_coefs("enteric_ef")` and stamps
    `enteric_ef_ipcc_2019_refinement`.

  - `"as_shipped"`:
    [ipcc_2019_enteric_ef_cattle](https://eduaguilera.github.io/whep/reference/ipcc_2019_enteric_ef_cattle.md)
    and
    [ipcc_2019_enteric_ef_other](https://eduaguilera.github.io/whep/reference/ipcc_2019_enteric_ef_other.md),
    the 2006 Guidelines' factors with four cells in neither edition,
    read before whep#601. Kept so earlier figures stay reproducible.

  `method_enteric` records which (`enteric_ef_ipcc_2019`,
  `enteric_ef_ipcc_2019_refinement`, or `enteric_ef_as_shipped`). On
  FAOSTAT 2020 heads the default raises Tier 1 enteric CH4 from 110.8 to
  125.3 Tg. Taking high productivity everywhere instead would give 134.2
  Tg, low everywhere 124.2 Tg.

  `ef3_source` selects the direct manure N2O emission factors, at both
  tiers: `"ipcc_2019"` (default), `"ipcc_2019_refinement"` (reading the
  verified CSV `get_ipcc_2019_refinement_coefs("n2o_ef3")`), or
  `"as_shipped"`, the legacy edition of
  [ipcc_manure_ef3](https://eduaguilera.github.io/whep/reference/ipcc_manure_ef3.md).

  `ef_edition` is an opt-in paired switch for Tier 1 enteric CH4 and
  direct manure N2O emission factors (`NULL` by default, leaving
  `enteric_ef_source` and `ef3_source` at their existing defaults).
  Setting `ef_edition = "legacy"` selects `"as_shipped"` for both, and
  `ef_edition = "ipcc_2019_refinement"` selects `"ipcc_2019_refinement"`
  for both; conflicting explicit `enteric_ef_source` or `ef3_source`
  values abort with class `whep_manure_options`.

  `slurry_crust` sets the share of liquid slurry with a natural crust,
  which mixes the 2019 Table 10.21 (Updated) EF3 with a crust (0.005)
  and without one (0) into the engine's single `"Liquid/Slurry"` label:
  `"half"` (default, 0.0025, GLEAM 2.0's stated assumption for its pig
  and chicken slurry, extended to the other species), `"none"` (0) or
  `"all"` (0.005). It has no effect under `ef3_source = "as_shipped"`,
  whose 0.002 is a single row.

  `method_manure_n2o` records the EF3 choice
  (`ef3_ipcc_2019; slurry_crust_half`,
  `ef3_ipcc_2019_refinement; slurry_crust_half`, or `ef3_as_shipped`).
  On FAOSTAT 2020 heads the default lowers Tier 1 direct manure N2O from
  1.523 to 1.178 Tg.

  `nex_source` selects the Tier 1 N excretion per head, which both Tier
  1 manure N2O terms scale with:

  - `"ipcc_2019"` (default):
    [ipcc_n_excretion_tier1](https://eduaguilera.github.io/whep/reference/ipcc_n_excretion_tier1.md),
    the 2019 Refinement's Equation 10.30 (Updated) over the Table 10.19
    (Updated) rate and the Table 10A.5 (New) typical animal mass, by
    IPCC region. A missing coefficient aborts by default; see
    `nex_missing` below.

  - `"ipcc_2019_refinement"`: reads the same verified 2019 Refinement
    Equation 10.30 derivation directly from the versioned CSV
    `get_ipcc_2019_refinement_coefs("n_excretion")`, with explicit `NA`
    rows for North America and Oceania buffalo obeying `nex_missing`.

  - `"ipcc_2006"`: `whep_coef_table("ipcc_2006_n_excretion_tier1")`, the
    2006 Guidelines' Equation 10.30 (Vol. 4, Ch. 10, p. 10.57) over
    Table 10.19 rates (p. 10.59; 8 regions, with Indian Subcontinent
    taking the Asia column) and Annex 10A.2 typical animal masses
    (Tables 10A-4 to 10A-9, pp. 10.77-10.82), kept selectable for
    FAOSTAT comparability (whep#1589). Cells printed as
    `(not applicable)` (Buffalo in North America, Oceania and Africa) or
    `NR` (Developing Poultry in Table 10A-9) and omitted categories
    (aggregate Chickens, Geese) remain `NA` and follow `nex_missing`.

  - `"as_shipped"`:
    [ipcc_2019_n_excretion](https://eduaguilera.github.io/whep/reference/ipcc_2019_n_excretion.md),
    per-head values no IPCC table publishes, read before whep#601. Kept
    so earlier figures stay reproducible.

  `nex_missing` selects what happens when the selected IPCC table
  (`"ipcc_2019"`, `"ipcc_2019_refinement"`, or `"ipcc_2006"`) has no
  coefficient for a species and region:

  - `"error"` (default): abort with class `whep_missing_nex`; the
    condition's `missing_coefficients` tibble identifies input rows,
    species, region, category and available population context. No
    partial result is returned.

  - `"as_shipped"`: explicitly request the legacy coefficient for
    missing rows, stamped `nex_as_shipped_fallback`. This is a hybrid
    estimate, not a pure IPCC-edition result. Rows absent from both
    tables still abort.

  `method_manure_n2o` records which (`nex_ipcc_2019`,
  `nex_ipcc_2019_refinement`, `nex_ipcc_2006` or `nex_as_shipped`). On
  FAOSTAT 2020 heads the 2019 hybrid lowers Tier 1 N excretion from
  144.9 to 126.3 Tg N and Tier 1 manure N2O from 2.151 to 1.962 Tg when
  `nex_missing = "as_shipped"` explicitly permits the missing geese and
  regional buffalo coefficients in that population.

  `mms_shares` selects which half of
  [regional_mms_distribution](https://eduaguilera.github.io/whep/reference/regional_mms_distribution.md)
  the split is read from: `"gleam_2_0"` (default) is the GLEAM 2.0
  Supplement S1 Tab. 4.2-4.11 ingest, `"placeholder"` the unsourced
  table it replaced in whep#958. The placeholder stays selectable so the
  values WHEP published before that ingest remain reproducible and the
  sensitivity to it stays measurable; it is not a defensible alternative
  estimate.

  `mms_region` selects how the manure-management split in
  [regional_mms_distribution](https://eduaguilera.github.io/whep/reference/regional_mms_distribution.md)
  is keyed:

  - `"as_available"` (default): a row uses its own region when the frame
    already carries a `region` column, and the `region == "Global"`
    split otherwise. Tier 1 resolves a region for the (sourced) per-head
    N-excretion table and so takes the region-specific split; Tier 2
    carries no region and so takes the Global one.

  - `"resolve"`: the IPCC region is resolved from `polity_code`,
    `reporting_polity_code`, or `iso3` (with legacy `area_code` resolved
    at Boundary 1) where it is missing, which makes the table's
    region-specific rows live on the Tier 2 path too. Opt-in because it
    changes which rows of the table apply, not because the rows are
    doubtful: since whep#958 they are the GLEAM 2.0 ingest.

  - `"global"`: every row takes the `region == "Global"` split, whatever
    region column it carries.

  `mcf_source` selects which methane conversion factor table the Tier 2
  manure CH4 weighting reads:

  - `"ipcc_2019"` (default): the matching `edition` rows of
    [climate_mcf_ipcc](https://eduaguilera.github.io/whep/reference/climate_mcf_ipcc.md),
    read off Table 10.17 (Updated) of the 2019 Refinement, which is the
    current IPCC guidance.

  - `"ipcc_2006"`: the matching `edition` rows of
    [climate_mcf_ipcc](https://eduaguilera.github.io/whep/reference/climate_mcf_ipcc.md),
    read off Table 10.17 of the 2006 Guidelines.

  - `"as_shipped"`:
    [climate_mcf](https://eduaguilera.github.io/whep/reference/climate_mcf.md),
    whose live rows are predominantly the 2006 Guidelines Table 10.17
    but with six cells that match no published IPCC value (whep#601,
    whep#1022). Kept selectable so an older run can be reproduced; it is
    no longer the default, because values whose provenance could not be
    established should not be what ships.

  Neither edition publishes one number per Cool/Temperate/Warm zone for
  every system, so both as-published tables apply a stated collapse
  rule; see
  [climate_mcf_ipcc](https://eduaguilera.github.io/whep/reference/climate_mcf_ipcc.md).
  Both rules are WHEP's, not the IPCC's, and the default makes them
  live. `method_manure_ch4` records the table used.

  `pasture_bo` selects the methane potential (`Bo`) the Tier 2 manure
  CH4 prices the pasture/range/paddock stream at. The 2019 Refinement
  publishes its single 0.47 percent pasture MCF as half of a pair that
  "must always be used in conjunction with a B0 value of 0.19" (Vol 4,
  Ch 10, Table 10.17 (Updated) footnote 2, p. 10.70; Section 10.4.2, p.
  10.66); the pair is the `paired_bo_m3_kg_vs` column of
  [climate_mcf_ipcc](https://eduaguilera.github.io/whep/reference/climate_mcf_ipcc.md)
  (whep#1137).

  - `"paired"` (default): a stream whose MCF row carries a paired `Bo`
    is priced at it, every other stream at the animal-category `Bo` of
    [ipcc_tier2_bo_values](https://eduaguilera.github.io/whep/reference/ipcc_tier2_bo_values.md).
    Only `mcf_source = "ipcc_2019"` publishes a pair, so under the other
    two sources this changes nothing.

  - `"species"`: every stream takes the animal-category `Bo`, the
    behaviour before whep#1137. Under `"ipcc_2019"` that is the hybrid
    the Refinement rejects; kept so the earlier figures stay
    reproducible and the sensitivity to the pairing stays measurable.

  `method_manure_ch4` records per row which applied (`pasture_bo_paired`
  or `pasture_bo_species`) wherever the row has manure on a stream that
  carries a published pair.

  `climate_source` selects where the climate zone the methane conversion
  factors in the MCF table are read at comes from. A `climate_zone` a
  row already carries is always used and stamped `climate_from_data`;
  the option governs only the rows left without one, whether that is a
  hole in a supplied column or a wholly absent column.

  - `"assumed"` (default): fill with `assumed_climate_zone`.

  - `"from_data"`: abort instead of assuming.

  `assumed_climate_zone` is the zone `"assumed"` fills in: `"Cool"`,
  `"Temperate"` (default) or `"Warm"`. It is an assumption, not a
  measurement; `method_manure_ch4` records per row which of the sources
  applied, and this argument exists so the sensitivity to the assumption
  can be measured (whep#949).

  `tier2_uncovered` says what the Tier 2 path does with a species WHEP
  has no Tier 2 method for. The energy balance needs the maintenance and
  activity coefficients of Tables 10.4 and 10.5, which
  [ipcc_tier2_energy_coefs](https://eduaguilera.github.io/whep/reference/ipcc_tier2_energy_coefs.md)
  ships for cattle, buffalo, sheep and goats only; the 2019 Refinement
  itself suggests Tier 1 for camels, horses, mules and asses and swine
  and has no enteric method for poultry (Vol. 4 Ch. 10, Table 10.9
  (Updated)), and its Tier 2 manure equations for swine and poultry need
  a country-specific dry-matter intake (Equation 10.32A) that WHEP does
  not hold. Although it sits among the manure-engine options, it governs
  the enteric path too.

  - `"tier1"` (default): those species take the Tier 1 enteric CH4,
    manure CH4 and manure N2O, written into the Tier 2 output columns
    and stamped `"IPCC_2019_Tier1"` in `method_enteric`,
    `method_manure_ch4` and `method_manure_n2o`, with a message naming
    them. This is the IPCC's own suggested method for them, so a Tier 2
    inventory keeps the whole herd rather than silently covering fewer
    animals than Tier 1.

  - `"leave_na"`: they keep `NA` emissions, the behaviour before
    whep#1028, with a warning naming them. Kept so a ruminant-only Tier
    2 figure stays reproducible.

  - `"abort"`: any such species aborts, naming it.

  `camelid_mapping` selects how non-camel camelid items
  (`"Camelids, other"`, FAOSTAT item `1157` — llamas and alpacas) are
  mapped to `species_gen` (whep#1935):

  - `"legacy_camels"` (default): reproduces the historical mapping onto
    `"Camels"` (217 kg typical animal mass in IPCC Table 10A.5) so
    default published values stay unchanged under Policy 18, while
    warning once (`whep_camelid_borrowed_camels`) and stamping
    `camelid_borrowed_camels` in the `method_*` column on affected rows
    so the borrowing is no longer silent.

  - `"distinct"`: maps `"Camelids, other"` onto `"Camelids, other"`
    instead of `"Camels"`. Because IPCC Table 10.19 / 10A.5 publishes no
    Tier 1 nitrogen excretion rate for other camelids, Tier 1 manure N2O
    aborts with class `whep_missing_nex` just like any other uncovered
    category. See
    [`get_typical_animal_mass()`](https://eduaguilera.github.io/whep/reference/get_typical_animal_mass.md)
    for the IPCC 2019 Table 10.10 (p. 10.38) 65 kg liveweight for llamas
    and alpacas.

## Value

A named list of tibbles, each preserving restricted-input provenance via
[`whep_carry_access()`](https://eduaguilera.github.io/whep/reference/whep_carry_access.md):

- `by_polity_species`: One row per `(territory, [year,] species)` with
  head counts, all six checkpoints (`tier1_ref_ch4` through
  `tier2_ch4`), `total_gap`, `total_ratio`, `total_pct_gap`, the five
  additive deltas (`delta_comparator_edition`, `delta_head_count`,
  `delta_cohort_split`, `delta_adult_weight_gain`,
  `delta_ge_ym_residual`), `component_sum`, `conservation_err`, the five
  multiplicative ratios and `ratio_product_err`, plus biophysical
  diagnostics (`ef_tier1_ref_kg_head`, `ef_tier1_2019_kg_head`,
  `ef_tier2_kg_head`, `tier2_ge_mj_head_day`, `tier2_ym_pct`,
  `tier2_adult_neg_mj_day`, `tier2_milk_kg_head_day`).

- `by_species`: Exact aggregation across polities by `species`.

- `by_region`: Exact aggregation by IPCC region (`ipcc_region`).

- `summary`: One-row global summary including configuration metadata and
  `max_row_conservation_err`.

- `sensitivity`: Counterfactual sensitivity table by
  `(scenario, species)` when `tier2_config$include_sensitivity` is
  `TRUE`, otherwise `NULL`.

## See also

[`calculate_enteric_ch4()`](https://eduaguilera.github.io/whep/reference/calculate_enteric_ch4.md),
[`calculate_cohorts_systems()`](https://eduaguilera.github.io/whep/reference/calculate_cohorts_systems.md),
[`estimate_energy_demand()`](https://eduaguilera.github.io/whep/reference/estimate_energy_demand.md),
[`diagnose_ipcc_2019_divergence()`](https://eduaguilera.github.io/whep/reference/diagnose_ipcc_2019_divergence.md)

## Examples

``` r
herd <- tibble::tribble(
  ~polity_code,    ~year, ~species,            ~heads, ~milk_yield_kg_day,
  "DEU-1990-2025", 2020L, "Cattle, dairy",     4e6,    22,
  "DEU-1990-2025", 2020L, "Cattle, non-dairy", 7e6,    NA_real_,
  "IND-1949-2025", 2020L, "Buffalo",           1e7,    5
)
diag <- diagnose_enteric_ch4_tier_gap(
  herd,
  tier1_source = "as_shipped",
  tier2_config = list(
    method_cohorts = "uniform",
    adult_weight_gain = "species_default"
  )
)
diag$by_species[, c(
  "species",
  "total_gap",
  "delta_comparator_edition",
  "delta_cohort_split",
  "delta_adult_weight_gain",
  "delta_ge_ym_residual",
  "conservation_err"
)]
#> # A tibble: 3 × 7
#>   species           total_gap delta_comparator_edition delta_cohort_split
#>   <chr>                 <dbl>                    <dbl>              <dbl>
#> 1 Buffalo               268.                       300                0  
#> 2 Cattle, dairy          92.0                       36              -97.4
#> 3 Cattle, non-dairy     131.                       -35                0  
#> # ℹ 3 more variables: delta_adult_weight_gain <dbl>,
#> #   delta_ge_ym_residual <dbl>, conservation_err <dbl>
```
