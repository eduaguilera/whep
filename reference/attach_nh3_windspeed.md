# Attach gridded LPJmL windspeed to nitrogen-loss records.

Joins GSWP3-W5E5 monthly windspeed (`windspeed_ms`, m/s) from
[`read_lpjml_wind()`](https://eduaguilera.github.io/whep/reference/read_lpjml_wind.md)
onto a gridded table of nitrogen-loss or driver rows on
`(lon, lat, year)` (or `(lon, lat, year, month)` when monthly matching
is selected), appending `windspeed_ms`, `method_windspeed` and
`wind_fill_km`.

Three modelling choices from `eduaguilera/whep#1078` are exposed
explicitly through `options` and stamped into `method_windspeed` rather
than hidden as silent defaults:

1.  **Temporal aggregation (`aggregation`)**: `"annual_mean"` (default)
    averages all available months per `(lon, lat, year)`; `"monthly"`
    joins on `(lon, lat, year, month)` and requires a `month` column on
    `x`; `"months_mean"` averages over the calendar months named in
    `options$months` (an integer vector in `1:12`).

2.  **Out-of-record years (`year_policy`)**: `"abort"` (default,
    Policy 15) refuses any year in `x` absent from the wind archive;
    `"nearest_year"` maps uncovered years to the nearest available year
    in the wind table (ties toward the earlier year) and stamps
    `year_hold_last=<yr>`, `year_hold_first=<yr>` or
    `year_nearest=<yr>`; `"climatology"` averages across all available
    years in the wind table for uncovered years and stamps
    `year_climatology=<min>-<max>`.

3.  **Unmatched cells (`missing_policy`)**: `"abort"` (default) refuses
    any row without a finite windspeed so missing values never fall
    silently into MANNER's `"nowind"` class; `"nearest_cell"` fills
    unmatched coordinates from the nearest valid wind cell in the
    matched period by great-circle distance, stamping
    `nearest_wind_cell=<km>km` and recording distance in `wind_fill_km`;
    `"keep_na"` retains `NA_real_` stamped `"missing_wind"` for coverage
    diagnostics.

## Usage

``` r
attach_nh3_windspeed(
  x = NULL,
  wind = NULL,
  options = list(),
  wind_dir = NULL,
  example = FALSE
)
```

## Arguments

- x:

  A data frame or tibble carrying `lon`, `lat` and `year` (plus `month`
  when `options$aggregation == "monthly"`).

- wind:

  Optional pre-loaded monthly windspeed tibble with `lon`, `lat`,
  `year`, `month` and `windspeed_ms` (the schema of
  [`read_lpjml_wind()`](https://eduaguilera.github.io/whep/reference/read_lpjml_wind.md)).
  When `NULL` (default),
  [`read_lpjml_wind()`](https://eduaguilera.github.io/whep/reference/read_lpjml_wind.md)
  is called for the needed years.

- options:

  Named list of wiring choices: `aggregation` (`"annual_mean"`,
  `"monthly"`, `"months_mean"`), `months` (integer vector in `1:12`,
  required when `aggregation == "months_mean"`), `year_policy`
  (`"abort"`, `"nearest_year"`, `"climatology"`), `missing_policy`
  (`"abort"`, `"nearest_cell"`, `"keep_na"`), `reference_years`
  (optional integer vector read alongside `x`'s years when `wind` is
  `NULL`), `overwrite` (logical, default `FALSE`) and `wind_dir`
  (optional directory override when the `wind_dir` argument is `NULL`).

- wind_dir:

  Optional directory path forwarded to
  [`read_lpjml_wind()`](https://eduaguilera.github.io/whep/reference/read_lpjml_wind.md)
  when `wind` is `NULL`.

- example:

  If `TRUE`, return a small self-contained example output without
  reading external data. Defaults to `FALSE`.

## Value

`x` with `windspeed_ms`, `method_windspeed` and `wind_fill_km` attached,
preserving row count and row order.

## Details

Coordinates are matched at two decimal places (`round(lon, 2)`,
`round(lat, 2)`), preserving the caller's original `lon` and `lat`
values. When `wind` is `NULL` and `year_policy` is `"nearest_year"` or
`"climatology"`, supply `options$reference_years` (for example `2019L`
for post-2019 hold-last or `1990:2019` for a 30-year climatology)
whenever `x` requests years outside the archive, avoiding loading all
119 global monthly grids into memory.

When `x` already carries `windspeed_ms` and `options$overwrite` is
`FALSE` (the default), finite non-negative supplied values are preserved
(stamped `"supplied"`, `wind_fill_km = 0`) and only missing rows are
filled from LPJmL. Setting `options$overwrite = TRUE` replaces all rows
from LPJmL.

## See also

[`read_lpjml_wind()`](https://eduaguilera.github.io/whep/reference/read_lpjml_wind.md),
[`calculate_nh3()`](https://eduaguilera.github.io/whep/reference/calculate_nh3.md),
[`diagnose_nh3_wind_driver()`](https://eduaguilera.github.io/whep/reference/diagnose_nh3_wind_driver.md).

## Examples

``` r
attach_nh3_windspeed(example = TRUE)
#> # A tibble: 2 × 8
#>     lon   lat  year n_input_t fert_type windspeed_ms method_windspeed 
#>   <dbl> <dbl> <int>     <dbl> <chr>            <dbl> <chr>            
#> 1 -3.75  40.2  2010        10 Liquid             3   lpjml_annual_mean
#> 2  0.25  52.2  2010        10 Liquid             5.6 lpjml_annual_mean
#> # ℹ 1 more variable: wind_fill_km <dbl>
```
