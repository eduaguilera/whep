# Diagnose humified-fraction weighting on historical polity merges

Compares legacy area-weighted (`"area"`) versus carbon-mass-weighted
(`"c_mass"`) aggregation of `humified_fraction` across multi-row
historical-polity cells pooled in `.cb_align_pool_stage()` (whep#2002).

When multiple historical polities collapse onto a single fixed march
cell `(lon, lat, year, class_key, land_use)` with pool weights `w_i`,
carbon inputs `c_i`, and humification fractions `h_i`, the pooled carbon
density is `c_agg = sum(c_i * w_i) / sum(w_i)`. Legacy `"area"`
weighting computes `h_area = sum(h_i * w_i) / sum(w_i)`, which leaks
humified carbon whenever `h_i` and `c_i` covary across fragments:
`sum(h_i * c_i * w_i) - h_area * c_agg * sum(w_i) = sum(w_i) * Cov_w(h, c)`.
Carbon-mass weighting (`"c_mass"`) computes
`h_cmass = sum(h_i * c_i * w_i) / sum(c_i * w_i)` when
`sum(c_i * w_i) > 0` (falling back to the area-weighted mean when total
carbon mass is zero), strictly conserving `sum(h_i * c_i * w_i)`.

## Usage

``` r
diagnose_humified_weighting(
  c_inputs,
  cell_polity_march,
  model = NULL,
  climate = NULL,
  clay = NULL
)
```

## Arguments

- c_inputs:

  Data frame or tibble of per-cell carbon inputs carrying `lon`, `lat`,
  `polity_code` (or `area_code`), `year`, `land_use`,
  `c_input_mgc_ha_yr`, and `humified_fraction`, plus optional
  `group_area_ha` and `input_cn`.

- cell_polity_march:

  Data frame or tibble defining the fixed march target grid: either a
  full `land_use` table
  `(lon, lat, polity_code, year, land_use, area_ha)` or a static
  cell-polity table `(lon, lat, polity_code)` with optional
  `land_area_ha` or `area_ha`.

- model:

  Optional SOC turnover model passed to
  [`build_carbon_balance()`](https://eduaguilera.github.io/whep/reference/build_carbon_balance.md)
  when `climate` is supplied: one of `"hsoc"`, `"rothc"`, `"icbm"`,
  `"amg"`, `"century"`, or `"lpjml"`. Defaults to `NULL` (resolved to
  `"hsoc"` when `climate` is supplied).

- climate:

  Optional climate table passed to
  [`build_carbon_balance()`](https://eduaguilera.github.io/whep/reference/build_carbon_balance.md)
  to evaluate downstream SOC stock, rate, and SON shifts. When `NULL`
  (default), only alignment-stage humified carbon inputs are compared
  and `soc_comparison` is `NULL`.

- clay:

  Optional per-cell clay table `(lon, lat, clay_pct)` forwarded to
  [`build_carbon_balance()`](https://eduaguilera.github.io/whep/reference/build_carbon_balance.md)
  when `climate` is supplied without a `clay_pct` column. Defaults to
  `NULL`.

## Value

A named list with four elements:

- `summary`: One-row tibble with affected cell and group counts
  (`n_total_input_cells`, `n_multi_row_groups`, `n_multi_row_cells`,
  `n_affected_groups`, `n_affected_cells`, `n_affected_cell_years`),
  `humified_fraction` shifts (`max_abs_hf_diff`, `mean_abs_hf_diff`,
  `mean_hf_diff`), per-hectare humified carbon shifts in
  `Mg C / ha / yr` (`max_abs_hc_diff_mgc_ha_yr`,
  `mean_abs_hc_diff_mgc_ha_yr`, `mean_hc_diff_mgc_ha_yr`), pool-weight
  conservation discrepancies (`total_discrepancy_area_w`,
  `max_abs_discrepancy_area_w`, `max_abs_discrepancy_cmass_w`), and
  physical mass shifts in `Tg C / yr` (`net_hc_diff_tgc_yr`,
  `abs_hc_diff_tgc_yr`, `max_abs_cell_hc_diff_tgc_yr`,
  `mean_annual_net_hc_tgc_yr`, `mean_annual_abs_hc_tgc_yr`).

- `by_land_use`: Tibble with the same shift and discrepancy metrics
  broken down by `land_use`.

- `cells`: Per-group tibble of all multi-row historical-polity pool
  groups with `humified_frac_area`, `humified_frac_cmass`,
  `humified_frac_diff`, `humified_c_true_w`, `humified_c_area_w`,
  `humified_c_cmass_w`, `discrepancy_area_w`, `discrepancy_cmass_w`,
  `humified_c_area_mgc_ha_yr`, `humified_c_cmass_mgc_ha_yr`,
  `humified_c_diff_mgc_ha_yr`, `humified_c_diff_mgc_yr`,
  `humified_c_diff_tgc_yr`, and `affected`.

- `soc_comparison`: `NULL` when `climate` is `NULL`, otherwise a list
  with `model`, `summary`, and `rows` comparing
  [`build_carbon_balance()`](https://eduaguilera.github.io/whep/reference/build_carbon_balance.md)
  under `"area"` and `"c_mass"`.

## Details

`cell_polity_march` may be either a full yearly land-use table
`(lon, lat, polity_code, year, land_use, area_ha)` as accepted by
[`build_carbon_balance()`](https://eduaguilera.github.io/whep/reference/build_carbon_balance.md),
or a static cell-polity march grid `(lon, lat, polity_code)` with
optional `land_area_ha` or `area_ha`. When `cell_polity_march` carries
`land_use` and `area_ha`, `target_area_ha` is the exact marched area per
`(lon, lat, year, land_use)` on Stage-3 pool target polities (after
splitting cropland across crop groups when grouped). When
`cell_polity_march` lacks `land_use`, `target_area_ha` uses the pooled
`group_area_ha` sum where positive and otherwise the march cell's
`land_area_ha` / `area_ha` (or `NA_real_` if no area column was
supplied).

When `climate` is supplied, the diagnostic also runs
[`build_carbon_balance()`](https://eduaguilera.github.io/whep/reference/build_carbon_balance.md)
under `humified_weighting = "area"` and `humified_weighting = "c_mass"`
and reports per-row and summary SOC stock, rate, and SON shifts in
`soc_comparison`.

## See also

[`build_carbon_balance()`](https://eduaguilera.github.io/whep/reference/build_carbon_balance.md)

## Examples

``` r
ci <- tibble::tribble(
  ~lon,  ~lat,  ~polity_code,    ~year, ~land_use,  ~c_input_mgc_ha_yr,
  ~humified_fraction, ~group_area_ha,
  10.25, 51.25, "F78-1949-1990", 1989L, "cropland", 1.0, 0.10, 600,
  10.25, 51.25, "F77-1949-1990", 1989L, "cropland", 5.0, 0.35, 400
)
march <- tibble::tibble(
  lon = 10.25,
  lat = 51.25,
  polity_code = "DEU-1990-2025",
  year = 1989L,
  land_use = "cropland",
  area_ha = 1000
)
diag <- diagnose_humified_weighting(ci, march)
diag$summary[, c(
  "n_affected_cells",
  "max_abs_hf_diff",
  "max_abs_hc_diff_mgc_ha_yr",
  "max_abs_discrepancy_cmass_w"
)]
#> # A tibble: 1 × 4
#>   n_affected_cells max_abs_hf_diff max_abs_hc_diff_mgc_…¹ max_abs_discrepancy_…²
#>              <int>           <dbl>                  <dbl>                  <dbl>
#> 1                1          0.0923                   0.24               1.14e-13
#> # ℹ abbreviated names: ¹​max_abs_hc_diff_mgc_ha_yr, ²​max_abs_discrepancy_cmass_w
```
