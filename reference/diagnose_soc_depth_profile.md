# Diagnose topsoil-fraction and subsoil-depth SOC sensitivity.

Compare the baseline 0-30 cm soil-organic-carbon ledger of
[`build_carbon_balance`](https://eduaguilera.github.io/whep/reference/build_carbon_balance.md)
(which applies 100% of total carbon input to the 0-30 cm layer) against
an explicit user-supplied topsoil input share (`topsoil_input_share`)
and optional 0-30 cm profile stock ratios (`depth_stock_ratios`).

For every row, the diagnostic reports:

- Topsoil vs. subsoil carbon input split and the baseline topsoil
  carbon-input over-allocation ratio (`1 / topsoil_input_share`).

- Steady-state equilibrium stock shift under either first-order linear
  decay (`kinetics = "first_order"`, matching
  [`build_carbon_balance`](https://eduaguilera.github.io/whep/reference/build_carbon_balance.md)'s
  annual march kinetics where
  `adjusted_eq_stock_mgc_ha = topsoil_input_share * baseline_eq_stock_mgc_ha`)
  or RothC five-pool kinetics (`kinetics = "rothc"`, matching
  [`calculate_soc_rothc`](https://eduaguilera.github.io/whep/reference/calculate_soc_rothc.md)
  with fixed Falloon 1998 inert organic matter).

- Multi-year transient stock trajectory shift along each time series
  when a year column is present.

- Unmodelled subsoil carbon pool magnitude implied by
  `depth_stock_ratios` (for example 0-30 cm share of a 0-100 cm or 0-300
  cm profile), plus area-integrated carbon masses in Mg C when `area_ha`
  is present.

Neither `topsoil_input_share` nor `depth_stock_ratios` carries an
unverified default: both are explicit user-selectable sensitivity
parameters. Under `topsoil_input_share = 1`, adjusted stocks and steady
states reproduce the baseline identically with zero shift.

## Usage

``` r
diagnose_soc_depth_profile(
  soc_tbl,
  topsoil_input_share,
  depth_stock_ratios = NULL,
  kinetics = c("first_order", "rothc"),
  options = list()
)
```

## Source

Topsoil model depth: Aguilera, E., Guzman, G. I., Alvaro-Fuentes, J.,
Infante-Amate, J., Garcia-Ruiz, R., Carranza-Gallego, G., Soto, D. &
Gonzalez de Molina, M. (2018). A historical perspective on soil organic
carbon in Mediterranean cropland (Spain, 1900-2008). *Science of the
Total Environment*, 621, 634-648.
[doi:10.1016/j.scitotenv.2017.11.243](https://doi.org/10.1016/j.scitotenv.2017.11.243)
; RothC kinetics: Coleman, K. & Jenkinson, D. S. (1996).
[doi:10.1007/978-3-642-61094-3_17](https://doi.org/10.1007/978-3-642-61094-3_17)
and Falloon, P. et al. (1998).
[doi:10.1016/S0038-0717(97)00256-3](https://doi.org/10.1016/S0038-0717%2897%2900256-3)
; vertical profile distribution and LPJmL `c_shift` routing: Jobbagy, E.
G. & Jackson, R. B. (2000).
[doi:10.1890/1051-0761(2000)010\[0423:TVDOSO\]2.0.CO;2](https://doi.org/10.1890/1051-0761%282000%29010%5B0423%3ATVDOSO%5D2.0.CO%3B2)
and Schaphoff, S. et al. (2018).
[doi:10.5194/gmd-11-1343-2018](https://doi.org/10.5194/gmd-11-1343-2018)
, Sect. 2.5 and Eqs. 98-100.

## Arguments

- soc_tbl:

  A data frame or tibble of 0-30 cm baseline SOC rows, such as the
  output of
  [`build_carbon_balance`](https://eduaguilera.github.io/whep/reference/build_carbon_balance.md).
  Must contain the stock and carbon-input columns configured in
  `options` (by default `stock_mgc_ha` and `c_input_mgc_ha`), plus
  either `mineralization_mgc_ha` or `decay_rate_yr` (or
  `options$decay_rate`) when `kinetics = "first_order"`, or `clay_pct`
  (or `options$clay_pct`) when `kinetics = "rothc"`.

- topsoil_input_share:

  Explicit user-selectable sensitivity parameter in `(0, 1]` giving the
  fraction of total carbon input entering the 0-30 cm topsoil pool (the
  remainder `1 - topsoil_input_share` is routed below 30 cm). Accepts
  either a single numeric scalar applied to all rows or a named numeric
  vector keyed by land-use class in `options$land_use_col`. Illustrative
  value from LPJmL 6.1.1 `c_shift` routing discussed in
  `eduaguilera/whep#902`: roughly `0.42` (~58% routed below 30 cm).

- depth_stock_ratios:

  Optional user-selectable ratio(s) in `(0, 1]` giving the 0-30 cm share
  of a deeper reference soil profile (`stock_0_30 / stock_profile`),
  used to quantify the unmodelled subsoil pool
  `stock_0_30 * (1 / r - 1)`. Accepts:

  - `NULL` (default): subsoil extrapolation columns are `NA`.

  - A single unnamed numeric scalar in `(0, 1]` applied to all rows (for
    example `0.451` for the LPJmL 6.1.1 0-30 cm / 0-300 cm all-cell mean
    recorded in `eduaguilera/whep#902`).

  - A named numeric vector in `(0, 1]` keyed by land-use class (for
    example `c(cropland = 0.470, grassland = 0.453, natural = 0.448)`
    from LPJmL 6.1.1 `soilc_layer.nc` in `eduaguilera/whep#902`).

  - A data frame with columns `profile_depth` (character label such as
    `"0-100 cm"` or `"0-300 cm"`), `topsoil_stock_ratio` (numeric in
    `(0, 1]`), and optionally the land-use column for class-specific
    multi-depth comparison.

- kinetics:

  Turnover kinetics used to evaluate the steady-state and multi-year
  stock shift: `"first_order"` (default, matching
  [`build_carbon_balance`](https://eduaguilera.github.io/whep/reference/build_carbon_balance.md)'s
  annual effective-rate march) or `"rothc"` (matching
  [`calculate_soc_rothc`](https://eduaguilera.github.io/whep/reference/calculate_soc_rothc.md)'s
  monthly five-pool kinetics). Recorded in `method_depth_kinetics`.

- options:

  Optional named list overriding column names, opening-stock assumption,
  or kinetic drivers. Recognised entries:

  - `init_mode`: `"fixed_opening"` (default, opens baseline and
    sensitivity trajectories at the same initial 0-30 cm stock so the
    transient divergence from reduced topsoil input is isolated) or
    `"scaled_equilibrium"` (scales opening active stock by
    `topsoil_input_share`, matching an equilibrium spin-up). Recorded in
    `method_depth_init`.

  - `stock_col`, `input_col`, `mineralization_col`, `land_use_col`,
    `year_col`: column names in `soc_tbl` (defaults `"stock_mgc_ha"`,
    `"c_input_mgc_ha"`, `"mineralization_mgc_ha"`, `"land_use"`,
    `"year"`).

  - `group_cols`: optional character vector naming the columns that
    define independent time series when `year_col` is present. When
    `NULL` (default), uses whichever of
    `c("lon", "lat", "polity_code", "area_code", land_use_col)` exist in
    `soc_tbl`. Duplicate years within a series abort loudly.

  - `decay_rate`: optional numeric scalar in `(0, 1]` supplying an
    explicit uniform first-order annual decay rate (`1/yr`) under
    `kinetics = "first_order"`; takes precedence over `decay_rate_yr`
    and `mineralization_col / stock_col`.

  - `clay_pct`: optional numeric scalar in `[0, 100]` supplying clay
    content for `kinetics = "rothc"` when `soc_tbl` carries no
    `clay_pct` column.

  - `climate_modifier`: optional positive numeric scalar supplying the
    annual climate rate modifier for `kinetics = "rothc"` when `soc_tbl`
    carries no `climate_modifier` column (defaults to neutral `1`
    matching
    [`calculate_soc_rothc`](https://eduaguilera.github.io/whep/reference/calculate_soc_rothc.md)).

## Value

A tibble preserving all columns of `soc_tbl` (expanded per
`profile_depth` when `depth_stock_ratios` is a multi-depth data frame)
plus diagnostic columns: `topsoil_input_share`,
`topsoil_c_input_mgc_ha`, `subsoil_c_input_mgc_ha`,
`input_overallocation_ratio`, `decay_rate_yr`,
`baseline_eq_stock_mgc_ha`, `adjusted_eq_stock_mgc_ha`,
`eq_stock_shift_mgc_ha`, `eq_stock_shift_pct`, `adjusted_stock_mgc_ha`,
`stock_shift_mgc_ha`, `stock_shift_pct`, `profile_depth`,
`topsoil_stock_ratio`, `implied_profile_stock_mgc_ha`,
`unmodelled_subsoil_mgc_ha`, optional area-weighted mass columns
(`baseline_stock_mgc`, `adjusted_stock_mgc`, `stock_shift_mgc`,
`unmodelled_subsoil_mgc`) when `area_ha` is present, and provenance
columns `method_depth_kinetics`, `method_depth_init`, and
`method_decay_rate`.

## Examples

``` r
bal <- build_carbon_balance(example = TRUE)
diagnose_soc_depth_profile(
  bal,
  topsoil_input_share = 0.42,
  depth_stock_ratios = c(Cropland = 0.470, NonCropland = 0.451)
)
#> # A tibble: 6 × 42
#>    year polity_code   reporting_polity_code reporting_polity_name
#>   <int> <chr>         <chr>                 <chr>                
#> 1  2000 ARM-1991-2025 ARM-1991-2025         Armenia              
#> 2  2000 ARM-1991-2025 ARM-1991-2025         Armenia              
#> 3  2001 ARM-1991-2025 ARM-1991-2025         Armenia              
#> 4  2001 ARM-1991-2025 ARM-1991-2025         Armenia              
#> 5  2002 ARM-1991-2025 ARM-1991-2025         Armenia              
#> 6  2002 ARM-1991-2025 ARM-1991-2025         Armenia              
#> # ℹ 38 more variables: reporting_polity_has_geometry <lgl>, lon <dbl>,
#> #   lat <dbl>, land_use <chr>, area_ha <dbl>, stock_mgc_ha <dbl>,
#> #   mineralization_mgc_ha <dbl>, c_input_mgc_ha <dbl>,
#> #   luc_transfer_mgc_ha <dbl>, method_class_water <chr>,
#> #   luc_transfer_mgc <dbl>, rate_mgc_ha <dbl>, son_change_kgn_ha <dbl>,
#> #   method_soc <chr>, method_soc_init <chr>, topsoil_input_share <dbl>,
#> #   topsoil_c_input_mgc_ha <dbl>, subsoil_c_input_mgc_ha <dbl>, …
```
