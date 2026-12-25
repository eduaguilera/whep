# Diagnose ammonia-volatilisation sensitivity to LPJmL windspeed.

Quantifies windspeed coverage, unmatched cells, MANNER windspeed-class
shares and ammonia-N volatilisation differences across `"manner"`,
`"manner_default"` and `"ipcc_tier1"`
(`calculate_nh3(method = "ipcc")`), comparing gridded LPJmL windspeed
against missing wind defaulting to MANNER's `"nowind"` class (`0 m/s`,
factor `1.0`) and constant-wind baselines (`constant_wind_ms`).

## Usage

``` r
diagnose_nh3_wind_driver(
  x = NULL,
  wind = NULL,
  constant_wind_ms = c(2, 5, 9),
  options = list(),
  wind_dir = NULL,
  example = FALSE
)
```

## Arguments

- x:

  A data frame or tibble carrying `lon`, `lat`, `year`, `n_input_t` and
  `fert_type`, plus the non-wind MANNER driver columns needed for the
  methods being compared (and `month` when
  `options$aggregation == "monthly"`).

- wind:

  Optional pre-loaded monthly windspeed tibble matching
  [`read_lpjml_wind()`](https://eduaguilera.github.io/whep/reference/read_lpjml_wind.md).
  When `NULL`,
  [`read_lpjml_wind()`](https://eduaguilera.github.io/whep/reference/read_lpjml_wind.md)
  is called.

- constant_wind_ms:

  Numeric vector of non-negative constant wind speeds (m/s) used as
  comparison baselines. Defaults to `c(2, 5, 9)`, spanning MANNER's
  `"nowind"` (`<= 4`), `"moderawind"` (`4-8`) and `"strongwind"` (`> 8`)
  classes.

- options:

  Named list of wiring options forwarded to
  [`attach_nh3_windspeed()`](https://eduaguilera.github.io/whep/reference/attach_nh3_windspeed.md)
  (`missing_policy` is forced to `"keep_na"` and `overwrite` to `TRUE`
  during diagnosis).

- wind_dir:

  Optional directory path forwarded to
  [`read_lpjml_wind()`](https://eduaguilera.github.io/whep/reference/read_lpjml_wind.md)
  when `wind` is `NULL`.

- example:

  If `TRUE`, return a small self-contained diagnostic result without
  reading external data. Defaults to `FALSE`.

## Value

A named list of four tibbles:

- `coverage`: one-row summary of row and cell match counts, organic
  versus synthetic counts, MANNER windspeed-class shares and windspeed
  quantiles.

- `comparison`: per-`(method, scope, wind_scenario)` ammonia-N totals,
  implied emission factors, and deltas relative to `"lpjml_wind"` and
  `"ipcc_tier1"`.

- `by_wind_class`: per-MANNER windspeed class (`"nowind"`,
  `"moderawind"`, `"strongwind"`, `"missing"`) counts, N-input shares
  and wind factors.

- `unmatched`: distinct unmatched cells with affected row counts and N
  mass (`n_input_t`), ordered by descending `n_input_t`.

## Details

Attaches LPJmL windspeed via
[`attach_nh3_windspeed()`](https://eduaguilera.github.io/whep/reference/attach_nh3_windspeed.md)
with `missing_policy = "keep_na"` and `overwrite = TRUE` so unmatched
cells are measured and returned in `unmatched` rather than aborting.
Method comparisons are evaluated on matched rows only so every wind
scenario covers the exact same nitrogen mass. `"manner"` is evaluated
whenever the required non-wind MANNER columns exist on `x`;
`"manner_default"` is evaluated on organic rows whenever its non-wind
driver columns exist; `"ipcc_tier1"` is always evaluated on the matching
scope (`"all"` and, for mixed synthetic/organic inputs, `"organic"`).

## See also

[`attach_nh3_windspeed()`](https://eduaguilera.github.io/whep/reference/attach_nh3_windspeed.md),
[`calculate_nh3()`](https://eduaguilera.github.io/whep/reference/calculate_nh3.md),
[`read_lpjml_wind()`](https://eduaguilera.github.io/whep/reference/read_lpjml_wind.md).

## Examples

``` r
diag <- diagnose_nh3_wind_driver(example = TRUE)
diag$comparison
#> # A tibble: 11 × 11
#>    method         scope   wind_scenario      n_rows n_input_t nh3_n_t implied_ef
#>    <chr>          <chr>   <chr>               <int>     <dbl>   <dbl>      <dbl>
#>  1 ipcc_tier1     organic wind_invariant          3        30    6.3       0.21 
#>  2 manner         organic lpjml_wind              3        30    7.04      0.235
#>  3 manner         organic missing_wind_nowi…      3        30    5.56      0.185
#>  4 manner         organic constant_2ms            3        30    5.56      0.185
#>  5 manner         organic constant_5ms            3        30    6.67      0.222
#>  6 manner         organic constant_9ms            3        30    8.89      0.296
#>  7 manner_default organic lpjml_wind              3        30    4.99      0.166
#>  8 manner_default organic missing_wind_nowi…      3        30    3.94      0.131
#>  9 manner_default organic constant_2ms            3        30    3.94      0.131
#> 10 manner_default organic constant_5ms            3        30    4.73      0.158
#> 11 manner_default organic constant_9ms            3        30    6.31      0.210
#> # ℹ 4 more variables: delta_vs_lpjml_t <dbl>, pct_vs_lpjml <dbl>,
#> #   delta_vs_ipcc_t <dbl>, pct_vs_ipcc <dbl>
```
