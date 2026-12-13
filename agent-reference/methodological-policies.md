# WHEP agent reference — standing methodological policies

Read before pausing to ask the maintainer about territorial keys, country
splits, model resolution, pre-CRAN breaking refactors, stale frozen pins, or
autonomous merging of policy-compliant changes.

These six project-wide policies were locked by the maintainer on 2026-12-13 so
agents can resolve recurring methodological forks consistently without blocking
on repeated questions.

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

- If a change strictly follows Policies 1 through 5, passes mass-balance and
  domain invariants, and passes CI, agents may **implement, measure before and
  after numeric diffs, merge once green, and report the numeric deltas
  afterward** without blocking on maintainer pre-approval.
- Still pause and ask for:
  - **Irreversible external writes**: publishing or overwriting pins on a
    remote board, force-pushing shared branches, deleting external data.
  - **Novel science choices not settled by Policies 1 through 5**: new
    biophysical coefficients, emission factors, or competing estimation
    formulas where two rigorous scientific methods disagree.
