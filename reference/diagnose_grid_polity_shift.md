# Diagnose area shifts and polity coverage between centroid and fraction grids

Offline diagnostic comparing a centroid cell-to-polity crosswalk
(`cell_area_frac = 1`, where each border cell belongs wholly to one
polity) against a fractional cell-to-polity crosswalk (such as the
`spatialize-cell-polity-fraction` pin, where border cells split across
polities by `polity_frac` or `cell_area_frac`).

Two diagnostic bases are supported (`whep#1334`):

- `"cell"`: `area_tbl` carries physical gridded cell areas (`lon`,
  `lat`, and a numeric area column such as `cropland_ha`, `pasture_ha`,
  or `rangeland_ha`). Each cell's area is attributed to polities by `1`
  on `centroid_grid` and by the polity share on `fraction_grid`. On
  cells shared by both grids whose shares sum to 1, global mass is
  conserved and the diagnostic quantifies the exact area reattributed
  across polities at border cells.

- `"polity"`: `area_tbl` carries national/polity totals (the grid's
  territorial key, `polity_code` or `area_code`, and a numeric area
  column such as `harvested_area_ha`). Each polity's total is
  distributed across its cells in proportion to `cell_weights * share`
  (or uniform cell weights when `cell_weights = NULL`), quantifying
  coverage gains and losses (including zero-cell areas per `whep#695`)
  and the area relocated across border and interior cells while
  conserving each covered polity's total.

## Usage

``` r
diagnose_grid_polity_shift(
  area_tbl,
  centroid_grid,
  fraction_grid,
  area_col = NULL,
  basis = c("auto", "cell", "polity"),
  cell_weights = NULL,
  reporting_polities = NULL,
  tol = 1e-06
)
```

## Arguments

- area_tbl:

  Data frame of cell-level or polity-level areas for a single year (or
  year-less). Multiple rows per cell or per polity within one year are
  summed. Multi-year tables abort so years are never summed silently.

- centroid_grid:

  Data frame representing the centroid crosswalk with `lon`, `lat`, and
  either `polity_code` or `area_code`. Each `(lon, lat)` cell must
  appear at most once. If a share column is absent, `1` is used
  explicitly; if present, every share must equal `1` within `tol`.

- fraction_grid:

  Data frame representing the fractional crosswalk with `lon`, `lat`,
  the same territorial key as `centroid_grid`, and a polity share column
  (`cell_area_frac`, `polity_frac`, `area_frac`, or `country_frac`) with
  values in `[0, 1]`.

- area_col:

  Optional character scalar naming the numeric non-negative area column
  in `area_tbl`. When `NULL`, auto-detects a unique match among
  `harvested_area_ha`, `cropland_ha`, `pasture_ha`, `rangeland_ha`,
  `grass_ha`, and `area_ha`.

- basis:

  Character scalar selecting the diagnostic basis: `"auto"` (default,
  inferred from `area_tbl` columns), `"cell"`, or `"polity"`.

- cell_weights:

  Optional data frame with `lon`, `lat`, and one numeric non-negative
  weight column used only under `basis = "polity"` to weight each
  polity's cells before share scaling. Must be `NULL` under
  `basis = "cell"`.

- reporting_polities:

  Optional vector of reporting polity codes (same type as the grid key)
  to include in coverage accounting so zero-cell reporting areas appear
  with `coverage_status = "zero_both"`.

- tol:

  Positive finite numeric tolerance for mass-conservation and per-cell
  share-sum checks. Defaults to `1e-6`.

## Value

A
[`tibble::tibble()`](https://tibble.tidyverse.org/reference/tibble.html)
with one row per polity across the union of `centroid_grid`,
`fraction_grid`, `area_tbl` (under `"polity"`), and
`reporting_polities`, containing the territorial key (`polity_code` or
`area_code`), `coverage_status` (`"both"`, `"gained"`, `"lost"`, or
`"zero_both"`), `n_cells_centroid`, `n_cells_fraction`,
`equiv_cells_fraction`, `n_split_cells`, `reported_area`,
`area_centroid`, `area_fraction`, `area_delta`, `area_rel_delta`,
`border_area_centroid`, `border_area_fraction`, `border_area_delta`, and
`cell_abs_shift`. Carries a `summary` attribute (`attr(x, "summary")`)
with global totals, split-border-cell counts, shifted-area totals,
coverage vectors, and mass-conservation flags (`mass_conserved`,
`shared_cell_mass_conserved`).

## Examples

``` r
area_ex <- tibble::tribble(
  ~lon,  ~lat,  ~cropland_ha,
  0.25,  50.25, 1000,
  0.75,  50.25, 500,
  1.25,  50.25, 800
)
cent_ex <- tibble::tribble(
  ~lon,  ~lat,  ~polity_code,
  0.25,  50.25, "AAA-1900-2025",
  0.75,  50.25, "AAA-1900-2025",
  1.25,  50.25, "BBB-1900-2025"
)
frac_ex <- tibble::tribble(
  ~lon,  ~lat,  ~polity_code,    ~polity_frac,
  0.25,  50.25, "AAA-1900-2025", 1.0,
  0.75,  50.25, "AAA-1900-2025", 0.6,
  0.75,  50.25, "BBB-1900-2025", 0.4,
  1.25,  50.25, "BBB-1900-2025", 1.0
)
diag <- diagnose_grid_polity_shift(area_ex, cent_ex, frac_ex)
diag[, c("polity_code", "area_centroid", "area_fraction", "area_delta")]
#> # A tibble: 2 × 4
#>   polity_code   area_centroid area_fraction area_delta
#>   <chr>                 <dbl>         <dbl>      <dbl>
#> 1 AAA-1900-2025          1500          1300       -200
#> 2 BBB-1900-2025           800          1000        200
attr(diag, "summary")[c("n_split_border_cells", "total_shifted_area")]
#> $n_split_border_cells
#> [1] 1
#> 
#> $total_shifted_area
#> [1] 200
#> 
```
