# Benchmark pre-1961 driver candidates head-to-head via benchmark_panel_model

Scores candidate pre-1961 backcast drivers (`"luh2_baseline"`,
`"per_capita_land"`, `"grazing_driver"`, `"anchor_backcast"`, and
`"hist_trend_model_var"`) head-to-head against a baseline candidate
(default `"luh2_baseline"`) through the exact masked-truth
[`benchmark_panel_model()`](https://eduaguilera.github.io/whep/reference/benchmark_panel_model.md)
engine on `"backcast"` and `"long_interior"` regimes (configurable via
`options$scenarios`). Accepts pre-built long or wide tables from
[`build_backcast_drivers()`](https://eduaguilera.github.io/whep/reference/build_backcast_drivers.md),
raw covariate tables, or `drivers = NULL` when candidate or covariate
columns already live in `data`. When building target-aware drivers
(`"anchor_backcast"`, `"hist_trend_model_var"`) from raw covariates,
fits strictly on unmasked training rows per scenario so no masked truth
leaks into the driver.

## Usage

``` r
benchmark_driver_candidates(
  data,
  value_col,
  drivers = NULL,
  time_col = year,
  .by = "polity_code",
  candidates = c("luh2_baseline", "per_capita_land", "grazing_driver", "anchor_backcast",
    "hist_trend_model_var"),
  base_method = "ssm_proxy",
  options = list()
)
```

## Arguments

- data:

  A data frame or tibble containing one row per `(.by, time_col)` key
  and `value_col`.

- value_col:

  Unquoted column name of the numeric target series to benchmark.

- drivers:

  Optional driver table: either long output from
  [`build_backcast_drivers()`](https://eduaguilera.github.io/whep/reference/build_backcast_drivers.md)
  (columns `candidate`, `driver_value`, and optional `driver_sd_log`), a
  wide table containing one column per requested candidate, a raw
  covariate table joined on `c(.by, time_col)`, or `NULL` (default) to
  read drivers or covariates directly from `data`.

- time_col:

  Unquoted column name of the integer year column. Default: `year`.

- .by:

  Optional character vector of grouping columns identifying individual
  time series. Default: `"polity_code"`.

- candidates:

  Character vector of driver candidates to compare. Must be a non-empty
  subset of
  `c("luh2_baseline", "per_capita_land", "grazing_driver", "anchor_backcast", "hist_trend_model_var")`.

- base_method:

  Character scalar naming the proxy-consuming
  [`benchmark_panel_model()`](https://eduaguilera.github.io/whep/reference/benchmark_panel_model.md)
  method. Default: `"ssm_proxy"`.

- options:

  Named list of benchmark options. Recognised entries include all
  [`benchmark_panel_model()`](https://eduaguilera.github.io/whep/reference/benchmark_panel_model.md)
  options (with `scenarios` defaulting to
  `c("backcast", "long_interior")`), plus:

  - `baseline`: Character scalar naming the baseline candidate for
    `delta_vs_baseline`. Default: `"luh2_baseline"`.

  - `driver_options`: Named list forwarded to
    [`build_backcast_drivers()`](https://eduaguilera.github.io/whep/reference/build_backcast_drivers.md)
    when `drivers` (or `data`) supplies raw covariates. Default:
    [`list()`](https://rdrr.io/r/base/list.html).

  - `use_driver_sd`: Logical scalar; if `TRUE` (default), forwards
    finite `driver_sd_log` via `proxy_sd_col` to
    [`impute_whep_panel()`](https://eduaguilera.github.io/whep/reference/impute_whep_panel.md).

## Value

A list of class `c("whep_driver_benchmark", "whep_panel_benchmark")`
containing five tibbles:

- `summary`: Per-`(scenario, candidate)` point accuracy, bias, CRPS,
  coverage, and width metrics sorted by `(scenario, mean_mae_log)`.

- `by_distance`: Per-`(scenario, candidate, distance)` error and
  coverage profiles with `within_tolerance`.

- `horizon_caps`: Per-`(scenario, candidate)` maximum consecutive
  distance staying within `tolerance_log`.

- `delta_vs_baseline`: Per-`(scenario, candidate)` metric differences
  relative to `options$baseline` (`0` for the baseline candidate
  itself).

- `cell_errors`: Masked-cell errors with `method = candidate` for direct
  interoperability with
  [`calibrate_panel_sd()`](https://eduaguilera.github.io/whep/reference/calibrate_panel_sd.md).

## Examples

``` r
yrs <- 1951:1975
t_idx <- seq_along(yrs) - 1L
panel <- tibble::tibble(
  polity_code = rep(c("ESP-1800-2025", "FRA-1800-2025"), each = length(yrs)),
  year = rep(yrs, times = 2L),
  luh2_cropland = c(100 * exp(0.005 * t_idx), 150 * exp(0.004 * t_idx)),
  luh2_pasture = c(80 * exp(0.002 * t_idx), 110 * exp(0.002 * t_idx)),
  population = c(200 * exp(0.03 * t_idx), 300 * exp(0.025 * t_idx))
)
panel$value <- 2 * sqrt(panel$luh2_cropland * panel$population)
bench <- benchmark_driver_candidates(
  panel,
  value,
  .by = "polity_code",
  candidates = c("luh2_baseline", "per_capita_land"),
  options = list(scenarios = "backcast", backcast_len = 8L, seed = 1L)
)
bench$delta_vs_baseline
#> # A tibble: 2 × 9
#>   scenario candidate       baseline      delta_mean_mae_log delta_med_mae_log
#>   <chr>    <chr>           <chr>                      <dbl>             <dbl>
#> 1 backcast per_capita_land luh2_baseline            -0.0641           -0.0636
#> 2 backcast luh2_baseline   luh2_baseline             0                 0     
#> # ℹ 4 more variables: delta_med_mase <dbl>, delta_mean_crps <dbl>,
#> #   delta_horizon_cap <int>, rel_mae_change_pct <dbl>
```
