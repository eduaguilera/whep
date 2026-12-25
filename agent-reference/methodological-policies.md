# WHEP agent reference — standing methodological policies

Read before pausing to ask the maintainer about territorial keys, country
splits, model resolution, pre-CRAN breaking refactors, stale frozen pins,
statistical gapfilling/backcasting defaults, uncertainty handling, mass-balance
reconciliation, pre-1961 covariate completeness, sole `polity_code` output
schemas, graph-driven territorial nesting, active-set spatialization cell
shares, trailing archive cutoffs and scenario provenance, mass-conserving
spatial pooling, continuous historical soil carbon marches, validation-gated
science defaults and pin catch-ups, or autonomous merging of policy-compliant
changes.

Policies 1 through 11 were locked by the maintainer on 2026-12-13, Policies 12
through 13 on 2026-12-14, and Policies 14 through 18 on 2026-12-23 so agents
can resolve recurring methodological forks consistently without blocking on
repeated questions.

---

## 1. Single territorial truth (`whep-polities`)

- `whep-polities` is the single source of truth for territorial identities,
  FAOSTAT area-to-polity mappings, label aliases, containment, and succession.
- Do **not** silently invent heuristic crosswalk mappings inside `whep` (such
  as ISO3-prefix guessing outside upstream windows) that cause `whep` to drift
  from `whep-polities`.
- When real external data contain an area-year missing from `whep-polities`,
  **surface or abort loudly at Boundary 1 (ingest)** so the missing mapping is
  identified and added upstream in `whep-polities`. Once upstream ships the
  mapping, remove the `whep`-side workaround.
- Pre-1961 `area_code` back-casts follow `whep-polities#200`: do not fabricate
  pre-1961 `area_code` crosswalk rows (`prefix_outside_map` is retired); label
  back-casts with their unique reporting-era anchor (`backcast_anchor`), and
  resolve genuine pre-1961 observations directly against `whep::polities` /
  `whep::polity_label_aliases`.

## 2. Real historical polities, never artificial combined buckets

- Do **not** glue real post-split countries back together into artificial
  combined buckets (such as FABIO Rest-of-World `999` / `ROW-1850-2025`,
  Sudan former `206` / `F206-2011-2025` after 2011, or Ethiopia `238`).
- Represent real historical polities as they actually existed in each year
  (for example `SUD-1956-2011` through 2011, then `SDN-2011-2025` and
  `SSD-2011-2025` from 2012 onward).
- When un-folding a bucket exposes a derived or secondary input that only has
  rows for the old combined unit (as measured in `#680` for Sudan forage and
  layer chickens), **fix the missing downstream rows via explicit predecessor
  inheritance or mass-conserving allocation** before removing the fold so zero
  historical tonnage is silently dropped.

## 3. Native `polity_code` resolution for all computation

- Every internal computation (production, CBS, trade, livestock, feed,
  nitrogen, carbon/SOC, water, spatialization, and MRIO / Leontief footprint
  inversion) runs at **full native `polity_code` resolution**.
- All regional and supranational groupings (`region`, `region_krausmann`,
  `region_hanpp`, `region_un_sub`, `adb_region`, `eu27`, `food_loss_region`,
  `gleam_region`, `emep_core`) are attributes keyed on `polity_code` via
  `whep::polity_regions` (`add_polity_region()`), never territorial keys.
- External bucketing (such as FABIO `999` / `206` projection via
  `.project_to_fabio_regions()` / `project_fabio = TRUE`) and FAOSTAT/UN
  comparisons (`validation/`) happen **strictly at the export boundary** after
  solving, never baked into ingest or pre-inversion matrices.

## 4. Clean breaks while pre-CRAN (`0.x`)

- While `whep` is pre-CRAN (`0.x`), make **clean breaks immediately**: migrate
  callers and tests inside the repo onto the target `polity_code` schema and
  delete legacy `area_code` fallback arms, retired tables (`regions_full`,
  legacy fold scaffolding), and redundant compatibility aliases in one wave.
- Do not preserve throwaway dual-path compatibility layers that reintroduce
  code slop.

## 5. Live rigorous calculations over stale frozen pins

- When a newer, more rigorous calculation in `whep` improves on a stale frozen
  pin (for example replacing the frozen 2025 `crop_residues` pin in
  `get_primary_residues()`), **switch the default to the newer calculation**
  once mass-balance and validation invariants pass.
- Record the measured before/after numeric magnitude in the PR body and commit
  message. Keep the legacy pin selectable via an explicit `method =` argument
  only when useful for sensitivity comparison, never as a silent fallback.

## 6. Autonomy on policy-compliant changes

- If a change strictly follows Policies 1 through 18, passes mass-balance and
  domain invariants, and passes CI, agents may **implement, measure before and
  after numeric diffs, merge once green, and report the numeric deltas
  afterward** without blocking on maintainer pre-approval.
- Still pause and ask for:
  - **Irreversible external writes**: publishing or overwriting pins on a
    remote board (except mechanical pin catch-ups explicitly authorized by
    Policy 18), force-pushing shared branches, deleting external data.
  - **Novel science choices not settled by Policies 1 through 18**: new
    biophysical coefficients, emission factors, competing estimation formulas
    where two rigorous scientific methods disagree without empirical holdout
    proof, or validation-gated default flips held under Policy 18.

## 7. Empirical statistical defaults (gapfilling, backcasting, reconciliation)

- When a new statistical gapfilling, backcasting, or reconciliation method
  (such as `ssm_proxy` backcasting, precision-weighted source pooling, or
  Stone-Byron reconciliation) demonstrably beats the legacy heuristic on
  empirical holdout benchmarks and passes mass-balance invariants, **switch the
  default to the empirically superior method**.
- Always keep the legacy heuristic selectable via an explicit `method =`
  argument (never a silent fallback) and report the measured holdout accuracy
  and before/after published totals in the PR body.

## 8. Observed-data fidelity and opt-in uncertainty metadata

- Keep raw observed data values intact (do not overwrite published official
  observations by default).
- For **pre-1961 backcasting anchors**, allow **flag-weighted / multi-year
  robust anchoring** (e.g., 1961–1965 de-trended level or down-weighting
  flagged `E`/`I` / anomaly points) so single-year shocks such as the 1961
  China Great Leap Forward famine or the 1961 Spain drought do not distort the
  entire 1850–1960 trajectory.
- Keep per-row uncertainty columns (`imputation_status`, `value_sd_log`,
  `value_lower`, `value_upper`) **opt-in** (`include_uncertainty = FALSE` by
  default) so standard table schemas stay lean while full uncertainty
  propagation remains one flag away.

## 9. Variance-weighted soft mass-balance reconciliation

- Across CBS supply-use, bilateral trade mirrors, and nutrient/carbon balances,
  default to **variance-weighted soft reconciliation (Stone-Byron GLS/QP)**
  with an **explicit discrepancy / residual row** whenever imbalances exceed
  tolerance so real accounting gaps remain visible rather than silently
  absorbed.
- Expose exact hard zero-residual closure explicitly via `closure = "exact"`
  (bounded variance-weighted QP), and keep legacy deterministic sequential
  balancing selectable as a baseline via `method =`.

## 10. Pre-1961 completeness and empirical historical calibration

- Maximize real-world historical completeness before 1961: automatically use
  available historical covariates (such as successor-union LUH2 land and native
  `SUN`/`CSK`/`YUG` series in `gdp-population`) rather than leaving dissolved
  federations un-backcast by default.
- Calibrate pre-1950 backcasting elasticities (`beta`) empirically against
  genuine pre-1961 historical national statistics (e.g., Mitchell, USDA,
  European historical series in WHEP) whenever available, recording the
  measured calibration evidence in code/tests.

## 11. Sole `polity_code` key across internal and exported WHEP tables

- Compute **100% internally on `polity_code`** across all upstream and
  downstream builders (production, population, arable/permanent land, CBS,
  supply-use, trade, livestock, feed, N/C/water balances, spatialization, and
  IO/footprints).
- Converge WHEP outputs onto **`polity_code` as the sole primary geographic
  key** (retiring `area_code` from internal computations and core output
  schemas, deleting `.geo_key_col()` / dual-key `area_code` fallback arms and
  `R/polity_identity_carry.R`).
- Attach numeric `area_code` / `fabio_code` **only at external FAOSTAT / FABIO
  ingest and export boundaries** via explicit boundary helpers.

## 12. Graph-driven nesting; `polity_type` descriptive only

- Territorial nesting and containment are read **exclusively from
  `whep::polity_containment`** (a transitive, valid-time directed acyclic
  graph with half-open `[start_year, end_year)` intervals), never inferred from
  `polity_type`.
- `polity_type` values (`colonial`, `territory`, `city-territory`, `disputed`,
  etc.) are descriptive metadata only and carry zero functional meaning for
  containment, allocation precedence, or overlap resolution.

## 13. Active-set spatialization and containment conflict guard (`#1310`)

- When computing `cell_area_frac` from `polycell_support` for a given year `y`,
  compute `cell_land_ha = sum(land_area_ha)` over **only the active polities
  present in that run or dataset** when an active polity set is passed or
  known, never over every polity in the entire `polycell_support` pin.
- For example, in 1970 a FAOSTAT run carrying `DEU-1949-1990` and zero rows for
  `F77-1949-1990` or `F78-1949-1990` produces `cell_area_frac = 1.000` inside
  `DEU-1949-1990` rather than halving it to `0.500`.
- **Containment conflict guard**: validate active polities against
  `whep::polity_containment` (transitive closure of edges active in year `y`).
  If the active set simultaneously contains both a container and any of its
  direct or transitive descendants in year `y` (which would double-count
  ground), **abort loudly** (`whep_error_containment_overlap`) rather than
  silently halving both.
- **Non-nested neighbor border slivers**: two disjoint neighbors whose polygons
  overlap slightly along a shared border (for example China and Myanmar) split
  proportionally (`land_area_ha / sum(land_area_ha)`) so cell shares cleanly
  sum to `1.0`.

## 14. Polity-code-as-ID priority (`#458`)

- Converge every territorial identity, internal join, and data pin onto
  `polity_code` (epic `#458`). That work stays top priority alongside
  end-to-end stability of global gridded nitrogen and carbon runs.
- Retire remaining legacy `area_code` shims (including `.spatial_geo_key()`
  call sites and `area_code`-keyed spatialization pins) before lower-priority
  cleanups.

## 15. Trailing cutoffs and scenario provenance (`#1815`, `#1822`)

- Fail loudly by default when an external archive ends before a requested year.
  Never silently carry forward an earlier slice or mix scenario projections
  with historical observations under one label.
- Tag scenario years explicitly in `method_*` provenance columns, such as
  `"hani_ssp585"` for the 2015-2020 SSP5-8.5 tail of HaNi nitrogen deposition
  instead of `"hani"`.
- Where no historical observation exists past an archive's end year, expose an
  opt-in `hold_last` carry-forward mode that stamps provenance on every carried
  row instead of silent clamping.
- Prefer newer observed releases (such as `LUH2-GCB2026`) over permanent
  carry-forward once a measured before/after diff passes review.

## 16. Mass-conserving spatial pooling on edge gaps (`#1704`, `#1833`)

- Conserve 100% of national mass by default on trace-cropland and minor-crop
  spatial gaps rather than creating unphysical per-hectare blow-ups or dropping
  mass silently.
- Default gridded nitrogen manure allocation to
  `disposal_method = "polity_room"` to match the soil carbon path (`#1703`).
  Keep `disposal_method = "over_apply_local"` selectable for sensitivity runs.
- Default `inst/scripts/run_nitrogen_balance.R` to
  `component_policy = "pool_missing"`. Pool only `missing_component` spatial
  gaps with a warning and provenance stamp, and still abort on structural
  mapping or target faults.

## 17. Continuous soil carbon march for multi-year gridded N (`#1826`)

- Default multi-year gridded nitrogen series to one continuous historical soil
  carbon march in `build_carbon_balance()`. One shared equilibrium start gives
  consistent year-to-year soil carbon changes and runs ~20x faster than
  per-year spin-ups.
- Keep independent 30-year rolling spin-ups selectable via an explicit option
  for sensitivity comparison against earlier single-year builds.

## 18. Validation-gated defaults and mechanical pin catch-ups (`#1773`, `#1588`)

- Keep legacy defaults untouched on shipped science upgrades (`#1773`
  statistical gapfilling and reconciliation defaults, `#1588` IPCC 2019 Tier 1
  N excretion) until the maintainer reviews the validation diffs.
- Close clearly superseded draft PRs and autonomously rebuild and upload pins
  whose upstream mapping fixes are already merged on `main`.
- Leave active older science PRs untouched so ongoing domain work stays intact.
