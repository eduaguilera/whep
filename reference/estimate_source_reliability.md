# Estimate empirical log-scale reliability between two sources or vintages

Matches two data frames on key columns `by` and quantifies their
empirical log-scale disagreement on finite positive pairs
(`> min_value`). The implied single-source log standard deviation
`mad_sd` equals `stats::mad(log(a / b)) / sqrt(2)` under equal
independent log-scale errors.

## Usage

``` r
estimate_source_reliability(
  data_a,
  data_b,
  value_col,
  by,
  stratum = NULL,
  min_value = 0,
  cap_log_diff = 2
)
```

## Arguments

- data_a:

  A data frame for the first source or vintage.

- data_b:

  A data frame for the second source or vintage.

- value_col:

  Numeric value column to compare (unquoted or string).

- by:

  Non-empty character vector of join key column names present in both
  `data_a` and `data_b`.

- stratum:

  Optional character vector of stratification column names present in
  `data_a`. When `NULL` (default), computes overall statistics.

- min_value:

  Non-negative numeric threshold; only matched rows with both values
  strictly greater than `min_value` are compared. Default: `0`.

- cap_log_diff:

  Positive numeric cap applied to `|log(a / b)|` when computing
  `rms_log_diff` so isolated unit errors do not dominate the RMS.
  Default: `2`.

## Value

A tibble with `stratum` columns (if supplied) plus `n` (integer),
`pct_changed` (numeric percentage with `|log(a / b)| > 1e-4`),
`med_log_diff`, `p75_log_diff`, `p90_log_diff`, `mad_sd`, and
`rms_log_diff`.

## Examples

``` r
vintage_a <- tibble::tibble(
  polity = c("ESP", "ESP", "FRA", "FRA"),
  year = c(2019, 2020, 2019, 2020),
  value = c(100, 110, 200, 210)
)
vintage_b <- tibble::tibble(
  polity = c("ESP", "ESP", "FRA", "FRA"),
  year = c(2019, 2020, 2019, 2020),
  value = c(100, 115, 195, 220)
)
estimate_source_reliability(
  vintage_a,
  vintage_b,
  value,
  by = c("polity", "year")
)
#> # A tibble: 1 × 7
#>       n pct_changed med_log_diff p75_log_diff p90_log_diff mad_sd rms_log_diff
#>   <int>       <dbl>        <dbl>        <dbl>        <dbl>  <dbl>        <dbl>
#> 1     4          75       0.0349       0.0450       0.0459 0.0244       0.0346
```
