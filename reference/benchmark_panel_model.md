# Benchmark panel imputation methods via real-data masking

Evaluates
[`impute_whep_panel()`](https://eduaguilera.github.io/whep/reference/impute_whep_panel.md)
methods by masking observed positive blocks under four regimes
(`"short_interior"`, `"long_interior"`, `"backcast"`, and
`"mnar_trough"`) and scoring point accuracy, bias, log-scale Gaussian
CRPS, interval coverage, and empirical horizon caps strictly on masked
truth cells.

## Usage

``` r
benchmark_panel_model(
  data,
  value_col,
  time_col = year,
  .by = NULL,
  methods = c("ssm_local", "interp_log", "carry_last"),
  options = list()
)
```

## Arguments

- data:

  A data frame or tibble containing one observation per
  `(.by, time_col)` key.

- value_col:

  Unquoted column name of the numeric quantity to benchmark.

- time_col:

  Unquoted column name of the integer year column. Default: `year`.

- .by:

  Optional character vector of grouping columns identifying individual
  time series (for example `c("polity_code", "item_code")`). Default:
  `NULL`.

- methods:

  Character vector of imputation methods to compare. Each entry must be
  one of `"ssm_peer"`, `"ssm_local"`, `"ssm_proxy"`, `"kalman_llt"`,
  `"monotone_cubic"`, `"donor_share"`, `"interp_log"`,
  `"interp_linear"`, `"carry_last"`, or `"leave_open"`. Default:
  `c("ssm_local", "interp_log", "carry_last")`.

- options:

  Named list of benchmark options. Recognised entries:

  - `scenarios`: Subset of
    `c("short_interior", "long_interior", "backcast", "mnar_trough")`.
    Default: all four.

  - `short_len`: Integer mask length for `"short_interior"`. Default:
    `3L`.

  - `long_len`: Integer mask length for `"long_interior"`. Default:
    `10L`.

  - `backcast_len`: Integer mask length for `"backcast"`. Default:
    `10L`.

  - `mnar_len`: Integer mask length for `"mnar_trough"`. Default: `5L`.

  - `min_obs`: Minimum observed positive rows required for a series to
    be eligible (at least `6L` positive observations must remain
    unmasked). Default: `12L`.

  - `level`: Nominal interval coverage in `(0, 1)`. Default: `0.90`.

  - `tolerance_log`: Positive median absolute log-error threshold used
    to compute `horizon_cap`. Default: `0.25`.

  - `model_options`: Named list forwarded to
    [`impute_whep_panel()`](https://eduaguilera.github.io/whep/reference/impute_whep_panel.md)
    as `options`. Default: [`list()`](https://rdrr.io/r/base/list.html).

  - `seed`: Optional deterministic seed, scoped with
    [`withr::with_preserve_seed()`](https://withr.r-lib.org/reference/with_seed.html)
    so the caller's `.Random.seed` is preserved. Default: `NULL`.

  - `max_series`: Optional positive integer cap to subsample eligible
    series per scenario. Default: `NULL`.

## Value

A list of class `"whep_panel_benchmark"` containing four tibbles:

- `summary`: Per-`(scenario, method)` accuracy, bias, CRPS, coverage,
  and interval width metrics, sorted by `(scenario, mean_mae_log)`.

- `by_distance`: Per-`(scenario, method, distance)` error and coverage
  profiles with `within_tolerance`.

- `horizon_caps`: Per-`(scenario, method)` maximum consecutive distance
  staying within `tolerance_log`.

- `cell_errors`: Masked-cell errors and intervals consumed by
  [`calibrate_panel_sd()`](https://eduaguilera.github.io/whep/reference/calibrate_panel_sd.md).

## Examples

``` r
yrs <- 2001:2020
t_idx <- seq_along(yrs) - 1L
panel <- tibble::tibble(
  polity_code = rep(c("A", "B", "C", "D"), each = length(yrs)),
  year = rep(yrs, times = 4L),
  value = c(
    100 * exp(0.04 * t_idx),
    150 * exp(0.03 * t_idx),
    80 * exp(0.05 * t_idx),
    120 * exp(0.02 * t_idx)
  )
)
bench <- benchmark_panel_model(
  panel,
  value,
  .by = "polity_code",
  methods = c("ssm_local", "interp_log", "carry_last"),
  options = list(scenarios = c("short_interior", "backcast"), seed = 1L)
)
bench$summary
#> # A tibble: 6 × 11
#>   scenario       method     n_cells n_series med_mase mean_mae_log med_mae_log
#>   <chr>          <chr>        <int>    <int>    <dbl>        <dbl>       <dbl>
#> 1 backcast       interp_log      40        4 5.50e+ 0     1.93e- 1   0.17     
#> 2 backcast       carry_last      40        4 5.50e+ 0     1.93e- 1   0.17     
#> 3 backcast       ssm_local       40        4 6.42e+ 0     2.18e- 1   0.196    
#> 4 short_interior interp_log      12        4 8.73e-15     2.96e-16   0        
#> 5 short_interior ssm_local       12        4 2.10e- 3     6.04e- 5   0.0000196
#> 6 short_interior carry_last      12        4 1.68e+ 0     7.00e- 2   0.0600   
#> # ℹ 4 more variables: med_bias_log <dbl>, mean_crps <dbl>, coverage <dbl>,
#> #   mean_width_log <dbl>
```
