# Build gridded landuse dataset

Disaggregate country-level FAOSTAT crop harvested areas to a 0.5-degree
grid. This reproduces the core spatialization workflow of the
[LandInG](https://github.com/PIK-LPJmL/LandInG) toolbox, adapted to WHEP
conventions and tidy data structures.

The algorithm follows three main steps:

1.  Each crop's country total is distributed to grid cells
    proportionally to a spatial reference pattern (e.g. Monfreda)
    weighted by gridded cropland extent (e.g. LUH2/HYDE).

2.  If total allocated harvested area in any cell exceeds its capacity
    (cropland times multi-cropping suitability), excess is iteratively
    redistributed using a logit-based transformation.

3.  Individual crops are aggregated into crop functional types (CFTs).

## Usage

``` r
build_gridded_landuse(
  country_areas,
  crop_patterns,
  gridded_cropland,
  country_grid,
  config = list(),
  expansion_mode = c("none", "expand_after_threshold")
)
```

## Arguments

- country_areas:

  A tibble with country-level crop harvested areas. Expected columns:

  - `year`: Integer year.

  - `area_code`: Country code (numeric, matching WHEP polities).

  - `item_prod_code`: FAOSTAT item code for the crop.

  - `harvested_area_ha`: Total harvested area in hectares.

  - `irrigated_area_ha`: Irrigated harvested area in hectares (optional,
    defaults to 0).

- crop_patterns:

  A tibble with per-cell spatial crop patterns. Expected columns:

  - `lon`: Longitude of cell centre.

  - `lat`: Latitude of cell centre.

  - `item_prod_code`: FAOSTAT item code.

  - `harvest_fraction`: Cropping intensity (Monfreda area divided by
    reference cropland).

- gridded_cropland:

  A tibble with per-cell cropland extent. Expected columns:

  - `lon`: Longitude of cell centre.

  - `lat`: Latitude of cell centre.

  - `year`: Integer year.

  - `cropland_ha`: Total cropland area in hectares.

  - `irrigated_ha`: Irrigated cropland in hectares (optional, defaults
    to 0).

- country_grid:

  A tibble mapping grid cells to countries. Expected columns:

  - `lon`: Longitude of cell centre.

  - `lat`: Latitude of cell centre.

  - `area_code`: Country code.

  - `cell_area_frac` (or `polity_frac`, `area_frac`, `country_frac`):
    This polity compartment's share of the physical cell, a partition
    summing to 1 over the polities that overlap the cell. Required: a
    grid carrying no share is refused, because defaulting it to 1 gives
    a border cell wholly to one polity. Pass 1 only where the polity
    does own the whole cell. A land fraction (`landfrac`) is a different
    quantity and is refused rather than reinterpreted. Optional columns:

  - `polycell_id`, `cell_id`: Stable compartment/cell identifiers
    preserved in outputs when present.

  - `year` or validity intervals (`valid_from`/`valid_to`,
    `start_year`/`end_year`, `from_year`/`to_year`) for historical,
    time-varying polity overlays. The start bound is inclusive; the end
    bound is **exclusive at a succession** and **inclusive at the open
    end**, so 2014 selects `"RUS-2014-2025"` and not `"RUS-1991-2014"`,
    while 2025 still selects `"RUS-2014-2025"` because no later interval
    of that compartment follows it. See
    [polities](https://eduaguilera.github.io/whep/reference/polities.md)
    for the full rule.

- config:

  Named list of optional extras. Unknown keys raise an error. Recognised
  keys:

  - `years`: Integer vector of years to spatialize. If `NULL` (default),
    all years present in `country_areas` are processed. When supplied,
    `country_areas`, `gridded_cropland`, and `type_cropland` are
    filtered to this set before processing.

  - `cft_mapping`: A tibble mapping FAOSTAT items to CFT names
    (`item_prod_code`, `cft_name`). If `NULL`, no CFT aggregation is
    performed and individual crop results are returned.

  - `type_cropland`: A tibble with per-cell, per-year, per-type cropland
    (`lon`, `lat`, `year`, `luh2_type`, `type_ha`, `type_irrig_ha`).
    When provided alongside `type_mapping`, each crop is allocated only
    into cells containing its LUH2 type. If `NULL`, falls back to total
    cropland.

  - `type_mapping`: A tibble (`item_prod_code`, `luh2_type`) that maps
    each crop to its LUH2 type. If `NULL`, type-aware allocation is
    disabled even when `type_cropland` is provided.

  - `multicropping`: A tibble with per-cell multi-cropping suitability
    factors. Required columns: `lon`, `lat`, `mc_rainfed`,
    `mc_irrigated`. An optional `year` column keys factors to year (one
    row per cell per year); when present, the table is filtered to the
    current year before the capacity constraint is applied. When absent,
    the table is treated as a static spatial layer applied to every
    year. If `NULL` (default), the capacity constraint still runs with
    `mc_rainfed = mc_irrigated = 1` (harvested area capped at physical
    cropland).

  - `max_iterations`: Maximum iterations for the redistribution loop.
    Default: `1000L`.

  - `polity_support`: the unfolded polity support, used to reconcile
    `country_areas`' polity vintage with a year-aware `country_grid`'s.
    Absent, the reconciliation is skipped, which is correct for a
    snapshot grid. See
    [`read_polycell_support()`](https://eduaguilera.github.io/whep/reference/read_polycell_support.md).

  - `pattern_signal_floor`: The `harvest_fraction` below which a
    `crop_patterns` cell is treated as float underflow rather than an
    allocated area, and zeroed before the placement weights are formed.
    Default `1e-12`, argued from EarthStat's own float32 precision in
    `.crop_pattern_signal_floor()`. `0` restores the untoleranced
    behaviour of whep#1070, in which a (country, crop) whose whole
    pattern is underflow is placed proportional to that underflow
    instead of uniformly.

  - `expansion_mode`: Cell-expansion policy when a crop's pattern cells
    cannot hold its target after redistribution, `"none"` (default) or
    `"expand_after_threshold"`. Can also be passed directly via the
    top-level `expansion_mode` argument.

  - `expansion_threshold`: Under `expansion_mode = "none"` (default),
    defunct and dropped with a warning (whep#1001) so legacy runs stay
    unchanged. Under `expansion_mode = "expand_after_threshold"`, the
    positive integer iteration after which remaining capacity overflow
    expands into same-polity cells with remaining cropland capacity
    headroom (default `100L`, matching LandInG's `redist_exp_thresh`).

  - `area_key`: Which area code the output is keyed on, `"grid"`
    (default) or `"polity_area"`. See *Which area code the output is
    keyed on*.

  - `mc_factor`: Which multi-cropping factor sets the capacity ceiling
    of a granted-depth compartment, `"unit"` (default) or `"national"`.
    See *The capacity ceiling and its breach*. A grid with no
    `level_polity_code` has no unit, so the two are the same table there
    and a level-0 run is unaffected.

  - `pattern_extension`: `"none"` (default) or `"granted_units"`. Under
    `"granted_units"`, a granted-depth compartment carrying no
    `crop_patterns` row for an item the national table gives it a target
    for gains one at `harvest_fraction = 0`, so the crop is placed
    uniformly over that unit's cropland of its LUH2 type instead of
    being dropped. Level-0 rows are never extended.

- expansion_mode:

  Character scalar selecting whether crops may expand beyond their
  `crop_patterns` cells when capacity ceilings bind: `"none"` (default,
  bit-for-bit legacy behaviour where pattern cells keep the crop and
  overloaded ceilings give way) or `"expand_after_threshold"` (after
  `expansion_threshold` iterations, remaining overflow expands into
  same-polity cells with positive cropland capacity headroom). Validated
  with
  [`rlang::arg_match()`](https://rlang.r-lib.org/reference/arg_match.html).

## Value

A tibble with gridded crop (or CFT) harvested areas. Columns:

- `lon`, `lat`: Cell centre coordinates.

- `year`: Integer year.

- `area_code`: WHEP polity code for this cell compartment.

- `polity_area_code`, `reporting_polity_code`, `reporting_polity_name`,
  `reporting_polity_has_geometry`: Polity metadata for `area_code`.

- `grid_area_code`: Only under `area_key = "polity_area"`; the reporting
  code the engine allocated on.

- `polycell_id`, `cell_id`: Preserved when supplied in `country_grid`.

- `crop_name` or `cft_name`: Crop or CFT identifier.

- `rainfed_ha`: Rainfed harvested area in the cell.

- `irrigated_ha`: Irrigated harvested area in the cell.

The per-compartment capacity breach is a second table and is therefore
**not** returned here: this function's return value is a contract two
in-package consumers and every
[`run_spatialize()`](https://eduaguilera.github.io/whep/reference/run_spatialize.md)
caller already depend on, and an attribute would ride through every
dplyr verb into comparisons that are about the allocation. Allocate at a
granted depth with
[`allocate_level_crops()`](https://eduaguilera.github.io/whep/reference/allocate_level_crops.md),
which returns the breach beside the allocation. See *The capacity
ceiling and its breach*.

## The capacity ceiling and its breach

The ceiling is soft: `.redistribute_country_dt()` rescales every crop
back to its target after the logit passes, so where a compartment's
cells cannot hold the target the target wins and the ceiling gives way.
That excess is measured rather than absorbed, and returned as the
`breach` table of
[`allocate_level_crops()`](https://eduaguilera.github.io/whep/reference/allocate_level_crops.md):
one row per compartment, cell, item and `mc_basis`, with `rf_over` and
`ir_over` in hectares, which T14's reconciliation consumes as a table
and never as warning text. A cell's ceiling is shared by every item in
it, so the cell's excess is attributed to items **pro rata by their
allocated area** – no other split is available, and summing the rows of
a cell recovers its excess exactly.

`mc_basis` records which multi-cropping factor the row was scored
against. Rows carrying a `level_polity_code` are scored twice: at
`"national"`, the factor the `multicropping` layer supplies (which is a
national figure broadcast to every cell, so it inflates a unit's breach
by construction), and at `"unit"`, the unit's own implied intensity –
its whole allocated harvested area over the same physical cropland the
ceiling uses, floored at 1 because a factor below 1 would forbid single
cropping on land that exists. `in_force` marks the basis `mc_factor`
selected, which is the one the redistribution ran against.

The unit factor makes a unit's *aggregate* ceiling equal its own
allocation by construction, so a breach at `"unit"` is always a
within-unit concentration, never a shortfall of the unit as a whole;
that is the difference the pair of bases exists to show. The plan
phrases the unit factor as unit harvested over unit *herbaceous* LUH2
cropland; the ceiling carries no LUH2 type split, so it is computed over
the same cropland the ceiling itself multiplies, and a herbaceous-only
denominator would leave the two inconsistent.

## Polity-native geographic matching

When both `country_areas` and `country_grid` supply `polity_code`, the
engine matches exact polity strings, without requiring `area_code`.
Numeric `area_code` columns, if also present, are source metadata and
are excluded from allocation. The output retains `polity_code` and does
not reconstruct identity from a numeric aggregation bucket.

Native outputs record `method_weight_rainfed` and
`method_weight_irrigated` for the initial weighting before capacity
redistribution: `"crop_pattern"`, `"cropland_proportional"` when pattern
potential is zero, or `"no_land"` when that regime has no allocatable
land. A supplied `method_irrigation` is retained. CFT aggregation lists
distinct constituent method labels, sorted and separated by semicolons;
it does not select a new method.

Polity targets must be unique per polity, year and crop. Missing
identity, mixed native/legacy inputs, duplicate polity cells in a year
and targets with no support in their year abort explicitly.
Harvested-area targets must be finite and nonnegative. Native grids may
be static or carry explicit years or one complete validity-interval
pair; supplied dates must be finite whole years, and annual dates must
fall inside any supplied half-open interval. Missing bounds cannot
silently extend native support. A predecessor relationship alone never
moves a target onto a different polity's cells. Resolve source geography
to its faithful reporting territory before calling the engine.

Numeric targets with a numeric grid retain the legacy path even when the
grid also carries polity labels as metadata. Supplying `polity_code` on
the targets opts into native identity and requires it on the grid too.

This native path currently supports level-0 allocation and
`config$area_key = "grid"` only. The numeric-key path remains available
for legacy inputs; its vintage reconciliation is not applied to native
inputs. Regional and subnational pipeline migration is tracked in WHEP
issues 458 and 1483.

## Which area code the output is keyed on

The chain allocates *from* a national table keyed on `area_code` and
*into* a `country_grid` keyed the same way, so both sides speak the raw
reporting vocabulary the grid was rasterized in. WHEP's polity-keyed
national tables are aggregated on `polity_area_code` instead, a bucket
that a reporting code need not equal: `276` Sudan and `277` South Sudan
both fall in bucket `206`. Every such output row therefore carries two
territorial keys that disagree, and whether a consumer joins on
`area_code` or on `polity_area_code` decides whether Sudan exists in its
result (whep#582).

`area_key` selects which of the two the output carries. It is not a
fallback: `"grid"` is the default, reproduces today's codes bit-for-bit,
and warns naming the codes that cannot join; `"polity_area"` resolves
each code through
[polity_area_crosswalk](https://eduaguilera.github.io/whep/reference/polity_area_crosswalk.md)
before the polity columns are attached, so `area_code` and
`polity_area_code` agree in every row.

Under `"polity_area"` the raw reporting code is **carried, not
replaced**: the output gains `grid_area_code`, joined with `+` where two
reporting areas of one bucket meet in a cell and their rows collapse. So
the fold stays recoverable at the join rather than baked into the
output, the shape
[`build_cell_polity()`](https://eduaguilera.github.io/whep/reference/build_cell_polity.md)
adopted for the same reason (whep#579).

## Methodology

This function reimplements the spatial crop allocation from the LandInG
toolbox (Ostberg et al. 2023, doi:10.5194/gmd-16-3375-2023) with the
following extensions:

- LUH2 crop-functional-type constraints (`type_cropland` +
  `type_mapping` parameters) restrict each crop to cells containing its
  LUH2 type (c3ann, c4ann, c3per, c3nfx). LandInG allocates to total
  cropland without type constraints.

- MIRCA2000 crop-specific irrigated fractions (Portmann et al. 2010) for
  irrigation distribution, falling back to LUH2-proportional allocation.

## Data sources

- Country areas: FAOSTAT QCL via
  [`build_primary_production`](https://eduaguilera.github.io/whep/reference/build_primary_production.md)

- Crop patterns: EarthStat / Monfreda et al. (2008)

- Gridded cropland: LUH2 v2h (Hurtt et al. 2020)

- Irrigation: MIRCA2000 (Portmann et al. 2010) + LUH2

## Examples

``` r
# Minimal example with toy data
country_areas <- tibble::tribble(
  ~year, ~polity_code, ~item_prod_code, ~harvested_area_ha,
  2000L, "ARM-1991-2025", 15L, 1000
)
crop_patterns <- tibble::tribble(
  ~lon, ~lat, ~item_prod_code, ~harvest_fraction,
  0.25, 50.25, 15L, 0.6,
  0.75, 50.25, 15L, 0.4
)
gridded_cropland <- tibble::tribble(
  ~lon, ~lat, ~year, ~cropland_ha,
  0.25, 50.25, 2000L, 800,
  0.75, 50.25, 2000L, 500
)
country_grid <- tibble::tribble(
  ~lon, ~lat, ~polity_code, ~cell_area_frac,
  0.25, 50.25, "ARM-1991-2025", 1,
  0.75, 50.25, "ARM-1991-2025", 1
)
build_gridded_landuse(
  country_areas, crop_patterns, gridded_cropland, country_grid,
  config = list(years = 2000L)
)
#> →   Year 2000: 2 rows (alloc 0.03s, cap 0.04s)
#> # A tibble: 2 × 9
#>    year polity_code     lon   lat item_prod_code rainfed_ha irrigated_ha
#>   <int> <chr>         <dbl> <dbl>          <int>      <dbl>        <dbl>
#> 1  2000 ARM-1991-2025  0.25  50.2             15       706.            0
#> 2  2000 ARM-1991-2025  0.75  50.2             15       294.            0
#> # ℹ 2 more variables: method_weight_rainfed <chr>,
#> #   method_weight_irrigated <chr>
```
