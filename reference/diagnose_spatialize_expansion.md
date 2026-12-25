# Diagnose capacity-overflow cell expansion in gridded landuse spatialization

Compares
[`build_gridded_landuse()`](https://eduaguilera.github.io/whep/reference/build_gridded_landuse.md)
under `expansion_mode = "none"` (the legacy default, where crops stay
strictly inside their `crop_patterns` cells and overloaded ceilings give
way) against `expansion_mode = "expand_after_threshold"` (where
remaining capacity overflow after `expansion_threshold` redistribution
iterations expands into same-polity cells with remaining cropland
capacity headroom).

Returns one row per `(year, polity/area, [unit,] item_prod_code)` with
baseline and post-expansion capacity overflow, area recovered, cells
added, and relocated hectares, plus a global summary in
`attr(x, "summary")`.

The default `expansion_threshold = 100L` follows LandInG's
`redist_exp_thresh = 100` (Ostberg et al. 2023, GMD 16, 3375-3406,
doi:10.5194/gmd-16-3375-2023).

## Usage

``` r
diagnose_spatialize_expansion(
  country_areas,
  crop_patterns,
  gridded_cropland,
  country_grid,
  config = list(),
  expansion_threshold = 100L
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

  Named list of optional engine settings forwarded to
  [`build_gridded_landuse()`](https://eduaguilera.github.io/whep/reference/build_gridded_landuse.md).
  Must not set `cft_mapping`, `expansion_mode`, or `expansion_threshold`
  (pass `expansion_threshold` directly).

- expansion_threshold:

  Positive integer iteration count after which remaining capacity
  overflow is expanded into same-polity headroom cells under
  `expansion_mode = "expand_after_threshold"`. Defaults to `100L`.

## Value

A
[`tibble::tibble()`](https://tibble.tidyverse.org/reference/tibble.html)
with one row per `(year, polity/area, item)` (plus `level_polity_code`
when unit-keyed), containing:

- `year`, `polity_code` or `area_code`, optional `level_polity_code`,
  `item_prod_code`: Grouping keys.

- `target_ha`: Total allocated harvested area (rainfed plus irrigated).

- `overflow_none_rf_ha`, `overflow_none_ir_ha`, `overflow_none_ha`:
  In-force capacity breach attributed to the crop under `"none"`.

- `overflow_expanded_rf_ha`, `overflow_expanded_ir_ha`,
  `overflow_expanded_ha`: Residual capacity breach under
  `"expand_after_threshold"`.

- `area_recovered_rf_ha`, `area_recovered_ir_ha`, `area_recovered_ha`:
  Capacity breach relieved by expansion
  (`overflow_none - overflow_expanded`).

- `n_cells_none`, `n_cells_expanded`, `n_cells_added`: Distinct positive
  cells before and after expansion, and newly entered cells.

- `area_expanded_cells_ha`: Harvested area placed into newly entered
  cells.

- `area_relocated_ha`: Half the cell-level L1 shift across all cells and
  both water regimes.

- `status`: One of `"no_overflow"`, `"fully_recovered"`,
  `"partially_recovered"`, or `"unrecoverable"`.

Carries a named list in `attr(x, "summary")` with global totals,
recovery fraction, distinct expanded cells, and mass-conservation flags.

## Examples

``` r
country_areas <- tibble::tribble(
  ~year, ~polity_code,    ~item_prod_code, ~harvested_area_ha,
  2000L, "ARM-1991-2025", 15L,             900
)
crop_patterns <- tibble::tribble(
  ~lon,  ~lat,  ~item_prod_code, ~harvest_fraction,
  0.25,  50.25, 15L,             1
)
gridded_cropland <- tibble::tribble(
  ~lon,  ~lat,  ~year, ~cropland_ha,
  0.25,  50.25, 2000L, 500,
  0.75,  50.25, 2000L, 500
)
country_grid <- tibble::tribble(
  ~lon,  ~lat,  ~polity_code,    ~cell_area_frac,
  0.25,  50.25, "ARM-1991-2025", 1,
  0.75,  50.25, "ARM-1991-2025", 1
)
diag <- diagnose_spatialize_expansion(
  country_areas, crop_patterns, gridded_cropland, country_grid,
  expansion_threshold = 5L
)
#> →   Year 2000: 1 rows (alloc 0.01s, cap 0.12s)
#> →   Year 2000: 2 rows (alloc 0.01s, cap 0.12s)
diag[, c("polity_code", "overflow_none_ha", "area_recovered_ha", "status")]
#> # A tibble: 1 × 4
#>   polity_code   overflow_none_ha area_recovered_ha status         
#>   <chr>                    <dbl>             <dbl> <chr>          
#> 1 ARM-1991-2025              400               400 fully_recovered
attr(diag, "summary")[c("total_overflow_none_ha", "total_area_recovered_ha")]
#> $total_overflow_none_ha
#> [1] 400
#> 
#> $total_area_recovered_ha
#> [1] 400
#> 
```
