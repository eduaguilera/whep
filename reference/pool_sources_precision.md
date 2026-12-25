# Pool multiple data sources using inverse-variance precision weights

Combines multiple source reports for the same `(.by, time_col)` cell
using inverse-variance weights \\w_i = 1 / \sigma_i^2\\ on either the
log scale (default, for positive quantities) or the linear scale. Flags
inter-source conflicts whenever the maximum standardized pairwise
discrepancy exceeds `options$conflict_z`.

When opt-in `source_correlation` is supplied (`eduaguilera/whep#1773`,
Decision J4), correlated pairs share off-diagonal correlation
\\\rho\_{ij}\\ in `[0, 0.99]` and pooling uses generalized least squares
(GLS) over \\\Sigma = \mathrm{diag}(\sigma) R \mathrm{diag}(\sigma)\\
with weights \\w = \Sigma^{-1} \mathbf{1} / (\mathbf{1}^\top \Sigma^{-1}
\mathbf{1})\\, pooled mean \\\mu = \sum_i w_i y_i\\, pooled variance \\1
/ (\mathbf{1}^\top \Sigma^{-1} \mathbf{1})\\, and pairwise conflict
denominator \\\sqrt{\sigma_i^2 + \sigma_j^2 -
2\rho\_{ij}\sigma_i\sigma_j}\\. Leaving `source_correlation = NULL`
(default) assumes independent sources (`rho = 0`) and preserves legacy
behavior bit-for-bit.

Note that under unconstrained GLS with strongly unequal observation SDs
(\\\rho \> \sigma\_{\min} / \sigma\_{\max}\\), the noisier correlated
source receives a negative weight to cancel shared error; use
[`diagnose_precision_pooling()`](https://eduaguilera.github.io/whep/reference/diagnose_precision_pooling.md)
to inspect point shifts and SD inflation before adopting a correlation
setting.

## Usage

``` r
pool_sources_precision(
  data,
  value_col,
  source_col,
  time_col = year,
  .by = NULL,
  options = list(),
  source_correlation = NULL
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

  - `source_correlation`: Optional fallback location for
    `source_correlation` when the top-level argument is `NULL`.

- source_correlation:

  Optional pairwise error correlation specification for derived source
  pairs: `NULL` (default, independent `rho = 0`), a data frame or tibble
  with columns `source_a`, `source_b`, and `rho` (such as
  [`default_source_correlations()`](https://eduaguilera.github.io/whep/reference/default_source_correlations.md)),
  or a list of `(source_a, source_b, rho)` entries. Every `rho` must lie
  in `[0, 0.99]` and imply a strictly positive definite correlation
  matrix.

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
