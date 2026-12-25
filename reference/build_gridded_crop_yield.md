# Build mass-conserving gridded crop yields

Reconcile a spatial yield-index surface onto a gridded crop-area layer
while conserving national crop production tonnage exactly per polity,
year, and production item. Any spatial pattern source can supply the
dimensionless relative yield index: EarthStat (Monfreda et al. 2008),
SPAM2010 (Yu et al. 2020), LPJmL per-stand yields, or subnational yield
statistics.

Under `method = "index_renormalized"` (default), each cell receives a
bounded relative yield index \\\tilde{I}\_k\\ clamped to `index_bounds`.
Cells whose raw index is missing, non-finite, or non-positive receive
the polity-year-item area-weighted mean \\\bar{I}\_V\\ of the valid
bounded indices (or `1` when every positive-area cell in the group lacks
a valid index). Cell yields are then renormalized directly against
national tonnage \\P_g\\:

\$\$ y_k = \frac{P_g \tilde{I}\_k}{\sum\_{j \in g} A_j \tilde{I}\_j},
\qquad \sum\_{k \in g} A_k y_k = P_g \$\$

where \\A_k\\ is `cell_area_ha` and \\g\\ indexes each
`(polity_code, year, item_prod_code)` group. Setting missing cells to
\\\bar{I}\_V\\ gives those cells the exact polity mean yield \\P_g /
\sum\_{j \in g} A_j\\ without distorting valid cell ratios or losing
national tonnage. Cells with `cell_area_ha == 0` receive
`yield_t_ha = 0` and `production_t = 0`.

Under `method = "uniform_national"`, every positive-area cell in a
`(polity_code, year, item_prod_code)` group receives the uniform
national yield \\P_g / \sum\_{j \in g} A_j\\, which matches
`method = "index_renormalized"` with a constant index of `1`.

## Usage

``` r
build_gridded_crop_yield(
  gridded_areas,
  national_production,
  spatial_yield_index = NULL,
  method = c("index_renormalized", "uniform_national"),
  index_bounds = c(0.1, 5)
)
```

## Source

Monfreda, C., Ramankutty, N., and Foley, J. A. (2008). Farming the
planet: 2. Geographic distribution of crop areas, yields, physiological
types, and net primary production in the year 2000. *Global
Biogeochemical Cycles*, 22, GB1022.
[doi:10.1029/2007GB002947](https://doi.org/10.1029/2007GB002947) .

Yu, Q. et al. (2020). A cultivated planet in 2010 – Part 2: The global
gridded agricultural-production maps. *Earth System Science Data*, 12,
3545-3572.
[doi:10.5194/essd-12-3545-2020](https://doi.org/10.5194/essd-12-3545-2020)
.

## Arguments

- gridded_areas:

  A data frame or tibble of gridded crop harvested areas keyed on `lon`,
  `lat`, `polity_code`, `year`, and `item_prod_code`. Supply harvested
  area in one of two schemas:

  - Wide rainfed/irrigated columns: `rainfed_ha` and `irrigated_ha` (as
    returned by
    [`build_gridded_landuse()`](https://eduaguilera.github.io/whep/reference/build_gridded_landuse.md)),
    combined into `cell_area_ha = rainfed_ha + irrigated_ha` at cell
    grain or pivoted to long `regime` rows when `spatial_yield_index`
    carries a `regime` column.

  - Single area column: `cell_area_ha` (or `area_ha`), optionally paired
    with a `regime` column (for example `"rainfed"` and `"irrigated"`).

  Keys must be unique per
  `(lon, lat, polity_code, year, item_prod_code)` (plus `regime` when
  present). All areas must be finite and nonnegative.

- national_production:

  A data frame or tibble with national crop production totals:
  `polity_code`, `year`, `item_prod_code`, and `production_t` (finite,
  nonnegative tonnes). Keys must be unique per
  `(polity_code, year, item_prod_code)`. Extra rows not present in
  `gridded_areas` are ignored; every
  `(polity_code, year, item_prod_code)` present in `gridded_areas` must
  have a matching row here.

- spatial_yield_index:

  A data frame or tibble providing dimensionless relative spatial yield
  indices, required when `method = "index_renormalized"` and ignored
  (with a warning) when `method = "uniform_national"`. Required columns:
  `lon`, `lat`, `item_prod_code`, and `yield_index`. Optional key
  columns:

  - `year`: enables time-varying yield surfaces (such as LPJmL).

  - `polity_code`: only valid alongside `year` (year-aware territorial
    key).

  - `regime`: enables joint rainfed/irrigated renormalization (such as
    SPAM2010 or LPJmL per-stand yields).

  Missing, non-finite, or non-positive `yield_index` values trigger the
  polity-mean fallback and are recorded in `index_status`.

- method:

  Yield spatialization method, validated with
  [`rlang::arg_match()`](https://rlang.r-lib.org/reference/arg_match.html):

  - `"index_renormalized"` (default): apply `spatial_yield_index`, clamp
    to `index_bounds`, impute missing cells with the polity
    area-weighted mean, and renormalize to conserve `production_t`.

  - `"uniform_national"`: assign uniform polity yield
    `production_t / sum(cell_area_ha)` to every positive-area cell.

- index_bounds:

  Length-2 numeric vector `c(low, high)` clamping valid positive
  `yield_index` values before renormalization, with `0 < low <= high`
  and finite `low`. Defaults to `c(0.1, 5)`, matching the EarthStat
  bounds used in `prepare_spatialize_all.R`. Pass `NULL` to disable
  clipping.

## Value

A tibble with one row per cell (or per cell and `regime` when
regime-resolved) carrying:

- `lon`, `lat`, `polity_code`, `year`, `item_prod_code`: key columns
  (plus `regime` when regime-resolved).

- `rainfed_ha`, `irrigated_ha`: preserved when wide input stays at cell
  grain.

- `cell_area_ha`: harvested area in hectares for the row.

- `yield_t_ha`: mass-conserving crop yield in tonnes per hectare (`0`
  where `cell_area_ha == 0`).

- `production_t`: implied cell crop production
  (`cell_area_ha * yield_t_ha`), summing to
  `national_production$production_t` per
  `(polity_code, year, item_prod_code)` to machine precision.

- `yield_index_raw`: matched raw index value (`NA_real_` if unmatched or
  under `"uniform_national"`).

- `yield_index_used`: bounded or fallback index used in renormalization.

- `renorm_factor`: group multiplier
  `sum(cell_area_ha) / sum(cell_area_ha * yield_index_used)`.

- `index_status`: per-row provenance (`"observed"`, `"clipped_low"`,
  `"clipped_high"`, `"missing_fallback_mean"`, `"all_missing_uniform"`,
  or `"uniform"`).

- `method_crop_yield`: selected `method` (`"index_renormalized"` or
  `"uniform_national"`).

## Examples

``` r
areas <- tibble::tribble(
  ~lon, ~lat, ~polity_code, ~year, ~item_prod_code, ~rainfed_ha,
  ~irrigated_ha,
  -3.75, 40.25, "ESP-1800-2025", 2010L, 15L, 800, 200,
  -1.25, 41.75, "ESP-1800-2025", 2010L, 15L, 500, 500
)
prod <- tibble::tribble(
  ~polity_code, ~year, ~item_prod_code, ~production_t,
  "ESP-1800-2025", 2010L, 15L, 6000
)
idx <- tibble::tribble(
  ~lon, ~lat, ~item_prod_code, ~yield_index,
  -3.75, 40.25, 15L, 0.8,
  -1.25, 41.75, 15L, 1.2
)

out <- build_gridded_crop_yield(areas, prod, idx)
out
#> # A tibble: 2 × 15
#>     lon   lat polity_code    year item_prod_code rainfed_ha irrigated_ha
#>   <dbl> <dbl> <chr>         <int>          <int>      <dbl>        <dbl>
#> 1 -3.75  40.2 ESP-1800-2025  2010             15        800          200
#> 2 -1.25  41.8 ESP-1800-2025  2010             15        500          500
#> # ℹ 8 more variables: cell_area_ha <dbl>, yield_t_ha <dbl>, production_t <dbl>,
#> #   yield_index_raw <dbl>, yield_index_used <dbl>, renorm_factor <dbl>,
#> #   index_status <chr>, method_crop_yield <chr>
sum(out$cell_area_ha * out$yield_t_ha)
#> [1] 6000
```
