# Build pre-1961 backcast driver candidates on polity-year panels

Constructs up to five strictly positive, unit-invariant backcast driver
candidates on native `polity_code` (or caller-specified `.by`) keys for
head-to-head evaluation in
[`benchmark_driver_candidates()`](https://eduaguilera.github.io/whep/reference/benchmark_driver_candidates.md)
and state-space backcasting via
[`impute_whep_panel()`](https://eduaguilera.github.io/whep/reference/impute_whep_panel.md):

- `"luh2_baseline"`: Baseline LUH2 land driver (`luh2_cropland` when
  `domain = "crops"`, or `luh2_pasture` / `luh2_grassland` when
  `domain = "grazing"`).

- `"per_capita_land"`: Population-modulated land intensity driver
  \\L^{1 - \alpha} P^{\alpha} = P (L / P)^{1 - \alpha}\\ where
  \\\alpha\\ is `options$pop_elasticity` (default `0.5`, matching WHEP's
  `pop^0.50` and geometric-mean land-population scaling in
  `R/production_backcast.R`).

- `"grazing_driver"`: Composite pasture and grazing-intensity driver
  combining `luh2_pasture` / `luh2_grassland` with optional
  `stock_driver` / `ruminant_heads` and `population` via weighted
  geometric mean (plus optional `yield_driver^grazing_yield_exp`,
  default exponent `0.25`).

- `"anchor_backcast"`: Multi-anchor ratio backcast driver that scales
  `luh2_baseline` by smoothly interpolated log anchor ratios \\\log(A /
  B)\\ from sparse historical census anchors (`anchor_value`, plus
  optional `ref_col`), reproducing every historical anchor exactly.

- `"hist_trend_model_var"`: Damped secular log-trend and time-varying
  covariate elasticity driver carrying explicit step-level model
  uncertainty in `driver_sd_log` (finite and non-negative, growing with
  backcast horizon; honors Policy 8).

## Usage

``` r
build_backcast_drivers(
  data,
  time_col = year,
  .by = "polity_code",
  candidates = c("luh2_baseline", "per_capita_land", "grazing_driver", "anchor_backcast",
    "hist_trend_model_var"),
  options = list()
)
```

## Arguments

- data:

  A data frame or tibble containing one row per `(.by, time_col)` key
  and the required covariate columns for `candidates`.

- time_col:

  Unquoted column name of the integer year column. Default: `year`.

- .by:

  Optional character vector of grouping columns identifying individual
  time series. Default: `"polity_code"`.

- candidates:

  Character vector of driver candidates to build. Must be a non-empty
  subset of
  `c("luh2_baseline", "per_capita_land", "grazing_driver", "anchor_backcast", "hist_trend_model_var")`.

- options:

  Named list of driver construction options. Recognised entries:

  - `domain`: `"crops"` (default) or `"grazing"`, selecting the baseline
    land covariate used by `"luh2_baseline"`, `"per_capita_land"`,
    `"anchor_backcast"`, and `"hist_trend_model_var"`.

  - `cropland_col`: Character column name for cropland area. Default:
    `"luh2_cropland"`.

  - `pasture_col`: Optional character column name for pasture/grassland
    area. When `NULL` (default), resolves `"luh2_pasture"` then
    `"luh2_grassland"`.

  - `population_col`: Character column name for population. Default:
    `"population"`.

  - `stock_col`: Optional character column name for ruminant/livestock
    stock. When `NULL` (default), uses `"stock_driver"` or
    `"ruminant_heads"` if present in `data`.

  - `yield_col`: Optional character column name for grazing/forage yield
    or accessibility intensity. When `NULL` (default), uses
    `"yield_driver"` if present in `data`.

  - `anchor_col`: Optional character column name for sparse historical
    census anchors. When `NULL` (default), resolves `"anchor_value"`.

  - `ref_col`: Optional character column name of observed reference
    values (for example post-1961 training observations) used by
    `"anchor_backcast"` as boundary anchors and by
    `"hist_trend_model_var"` to estimate covariate elasticity and
    secular log-trend. Default: `NULL`.

  - `pop_elasticity`: Numeric elasticity in `[0, 1]` on population in
    `"per_capita_land"`. Default: `0.5`.

  - `grazing_weights`: Named non-negative numeric vector with entries
    for `pasture` (strictly positive), `stock`, and `population`
    normalized over available grazing components. Default:
    `c(pasture = 0.5, stock = 0.5, population = 0.5)`.

  - `grazing_yield_exp`: Non-negative numeric exponent applied to
    `yield_col` when present in `"grazing_driver"`. Default: `0.25`.

  - `anchor_interp`: Log-ratio interpolation rule for
    `"anchor_backcast"`: `"linear"` (default) or `"monotone_cubic"`.

  - `trend_half_life`: Positive numeric damping half-life in years for
    `"hist_trend_model_var"`. Default: `30`.

  - `trend_prior_sd`: Positive numeric minimum step-level log SD prior
    for `"hist_trend_model_var"`. Default: `0.02`.

  - `format`: Output layout, `"long"` (default) or `"wide"`.

## Value

When `options$format == "long"` (default), an ungrouped tibble sorted by
`c("candidate", .by, time_col)` with columns
`c(.by, time_col, "candidate", "driver_value", "driver_sd_log", "driver_basis")`.
When `options$format == "wide"`, an ungrouped tibble sorted by
`c(.by, time_col)` with one numeric column per candidate (plus
`"driver_sd_log"` when `"hist_trend_model_var"` is requested).

## Examples

``` r
yrs <- 1951:1970
t_idx <- seq_along(yrs) - 1L
panel <- tibble::tibble(
  polity_code = rep("ESP-1800-2025", length(yrs)),
  year = yrs,
  luh2_cropland = 100 * exp(0.005 * t_idx),
  luh2_pasture = 80 * exp(0.002 * t_idx),
  population = 200 * exp(0.02 * t_idx),
  anchor_value = ifelse(yrs %in% c(1951L, 1961L), c(120, 160), NA_real_)
)
build_backcast_drivers(panel, .by = "polity_code")
#> # A tibble: 100 × 6
#>    polity_code    year candidate       driver_value driver_sd_log driver_basis  
#>    <chr>         <int> <chr>                  <dbl>         <dbl> <chr>         
#>  1 ESP-1800-2025  1951 anchor_backcast         120             NA anchor_ratio_…
#>  2 ESP-1800-2025  1952 anchor_backcast         120.            NA anchor_ratio_…
#>  3 ESP-1800-2025  1953 anchor_backcast         120.            NA anchor_ratio_…
#>  4 ESP-1800-2025  1954 anchor_backcast         120.            NA anchor_ratio_…
#>  5 ESP-1800-2025  1955 anchor_backcast         120.            NA anchor_ratio_…
#>  6 ESP-1800-2025  1956 anchor_backcast         120             NA anchor_ratio_…
#>  7 ESP-1800-2025  1957 anchor_backcast         120             NA anchor_ratio_…
#>  8 ESP-1800-2025  1958 anchor_backcast         120             NA anchor_ratio_…
#>  9 ESP-1800-2025  1959 anchor_backcast         120             NA anchor_ratio_…
#> 10 ESP-1800-2025  1960 anchor_backcast         120             NA anchor_ratio_…
#> # ℹ 90 more rows
```
