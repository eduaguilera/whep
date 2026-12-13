# Pool multiple data sources using inverse-variance precision weights

Combines multiple source reports for the same `(.by, time_col)` cell
using inverse-variance weights \\w_i = 1 / \sigma_i^2\\ on either the
log scale (default, for positive quantities) or the linear scale. Flags
inter-source conflicts whenever the maximum standardized pairwise
discrepancy exceeds `options$conflict_z`.

## Usage

``` r
pool_sources_precision(
  data,
  value_col,
  source_col,
  time_col = year,
  .by = NULL,
  options = list()
)
```

## Arguments

- data:

  A data frame containing multi-source observations.

- value_col:

  Numeric value column to pool (unquoted or string).

- source_col:

  Column identifying the data source (unquoted or string).

- time_col:

  Time index column (unquoted or string). Default: `year`.

- .by:

  Optional character vector of cell grouping columns.

- options:

  Named list of optional pooling settings:

  - `sd_col`: Optional column name of per-row observation SDs.

  - `flag_col`: Optional column name of observation flags mapped via
    `reliability`.

  - `reliability`: Flag-to-SD lookup tibble (default
    [`default_flag_reliability()`](https://eduaguilera.github.io/whep/reference/default_flag_reliability.md)).

  - `scale`: Pooling scale, `"log"` (default) or `"linear"`.

  - `conflict_z`: Positive z-score threshold flagging conflict (default
    `3`).

  - `default_sd`: Fallback observation SD for unmapped rows (default
    `0.20`).

## Value

An ungrouped tibble with one row per `(.by, time_col)` cell sorted by
`c(.by, time_col)`, containing the cell keys, the pooled value column
named `value_col`, `sd_log` (when `scale == "log"`) or `sd` (when
`scale == "linear"`), `n_sources`, `sources`, `conflict`, and `max_z`.

## Examples

``` r
multi <- tibble::tibble(
  polity = c("ESP", "ESP", "ESP", "ESP"),
  year = c(2020, 2020, 2021, 2021),
  source = c("official", "estimate", "official", "estimate"),
  flag = c("A", "E", "A", "E"),
  value = c(100, 105, 110, 200)
)
pool_sources_precision(
  multi,
  value,
  source,
  .by = "polity",
  options = list(flag_col = "flag")
)
#> # A tibble: 2 × 8
#>   polity  year value sd_log n_sources sources           conflict max_z
#>   <chr>  <dbl> <dbl>  <dbl>     <int> <chr>             <lgl>    <dbl>
#> 1 ESP     2020  100. 0.0294         2 estimate,official FALSE    0.319
#> 2 ESP     2021  113. 0.0294         2 estimate,official TRUE     3.91 
```
