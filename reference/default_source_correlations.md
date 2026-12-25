# Return default derived-vintage source correlations for precision pooling

Returns a curated sensitivity table of assumed pairwise error
correlations (`rho`) among derived FAOSTAT Food Balance Sheet (FBS)
vintages that share underlying country reporting or deterministic
scaling and rebasing steps (`eduaguilera/whep#1773`, Decision J4).

Every `rho` entry is an explicit **assumed sensitivity parameter**, not
an empirically estimated correlation. Pass this table (or a custom
override via `rho`) to
[`pool_sources_precision()`](https://eduaguilera.github.io/whep/reference/pool_sources_precision.md),
[`consolidate_sources()`](https://eduaguilera.github.io/whep/reference/consolidate_sources.md),
or
[`diagnose_precision_pooling()`](https://eduaguilera.github.io/whep/reference/diagnose_precision_pooling.md)
to quantify how accounting for derived-source dependence changes pooled
point estimates and posterior log standard deviations.

## Usage

``` r
default_source_correlations(rho = NULL)
```

## Arguments

- rho:

  Optional single finite numeric correlation in `[0, 0.99]`. When `NULL`
  (default), returns the hierarchical sensitivity defaults (`0.5`
  cross-vintage, `0.8` within-vintage transforms). When supplied, sets
  every pair's `rho` to that scalar for sensitivity sweeps.

## Value

A tibble with columns `source_a` (character), `source_b` (character),
`rho` (numeric), `relationship` (character), and `basis` (character).

## Details

The 5-source FAOSTAT FBS family (`FAOSTAT_FBS_New`,
`FAOSTAT_FBS_New_rebased`, `FAOSTAT_FBS_Old`, `FAOSTAT_FBS_Old_scaled`,
`FAOSTAT_FBS_Old_rebased`) is parameterized as a two-block hierarchical
correlation structure so the implied 5 x 5 correlation matrix is
strictly positive definite:

- Cross-vintage pairs linking old and new FBS vintages (for example
  `FAOSTAT_FBS_Old_rebased` vs `FAOSTAT_FBS_New`) default to
  `rho = 0.5`.

- Within-vintage transform pairs linking a vintage to its scaled or
  rebased derivative (for example `FAOSTAT_FBS_New_rebased` vs
  `FAOSTAT_FBS_New`) default to `rho = 0.8`.

With cross-vintage `rho_c = 0.5` and within-vintage `rho_w = 0.8`, the
minimum eigenvalue of the 5 x 5 block correlation matrix is
`1 - rho_w = 0.20 > 0`. Passing a scalar `rho` in `[0, 0.99]` overrides
all pairs uniformly, yielding an equicorrelated positive-definite block
with minimum eigenvalue `1 - rho >= 0.01`.

## Examples

``` r
default_source_correlations()
#> # A tibble: 10 × 5
#>    source_a                source_b                  rho relationship      basis
#>    <chr>                   <chr>                   <dbl> <chr>             <chr>
#>  1 FAOSTAT_FBS_Old_rebased FAOSTAT_FBS_New           0.5 cross_vintage_fbs assu…
#>  2 FAOSTAT_FBS_Old_rebased FAOSTAT_FBS_New_rebased   0.5 cross_vintage_fbs assu…
#>  3 FAOSTAT_FBS_Old_scaled  FAOSTAT_FBS_New           0.5 cross_vintage_fbs assu…
#>  4 FAOSTAT_FBS_Old_scaled  FAOSTAT_FBS_New_rebased   0.5 cross_vintage_fbs assu…
#>  5 FAOSTAT_FBS_Old         FAOSTAT_FBS_New           0.5 cross_vintage_fbs assu…
#>  6 FAOSTAT_FBS_Old         FAOSTAT_FBS_New_rebased   0.5 cross_vintage_fbs assu…
#>  7 FAOSTAT_FBS_New_rebased FAOSTAT_FBS_New           0.8 within_vintage_t… assu…
#>  8 FAOSTAT_FBS_Old_rebased FAOSTAT_FBS_Old_scaled    0.8 within_vintage_t… assu…
#>  9 FAOSTAT_FBS_Old_rebased FAOSTAT_FBS_Old           0.8 within_vintage_t… assu…
#> 10 FAOSTAT_FBS_Old_scaled  FAOSTAT_FBS_Old           0.8 within_vintage_t… assu…
default_source_correlations(rho = 0.8)
#> # A tibble: 10 × 5
#>    source_a                source_b                  rho relationship      basis
#>    <chr>                   <chr>                   <dbl> <chr>             <chr>
#>  1 FAOSTAT_FBS_Old_rebased FAOSTAT_FBS_New           0.8 cross_vintage_fbs assu…
#>  2 FAOSTAT_FBS_Old_rebased FAOSTAT_FBS_New_rebased   0.8 cross_vintage_fbs assu…
#>  3 FAOSTAT_FBS_Old_scaled  FAOSTAT_FBS_New           0.8 cross_vintage_fbs assu…
#>  4 FAOSTAT_FBS_Old_scaled  FAOSTAT_FBS_New_rebased   0.8 cross_vintage_fbs assu…
#>  5 FAOSTAT_FBS_Old         FAOSTAT_FBS_New           0.8 cross_vintage_fbs assu…
#>  6 FAOSTAT_FBS_Old         FAOSTAT_FBS_New_rebased   0.8 cross_vintage_fbs assu…
#>  7 FAOSTAT_FBS_New_rebased FAOSTAT_FBS_New           0.8 within_vintage_t… assu…
#>  8 FAOSTAT_FBS_Old_rebased FAOSTAT_FBS_Old_scaled    0.8 within_vintage_t… assu…
#>  9 FAOSTAT_FBS_Old_rebased FAOSTAT_FBS_Old           0.8 within_vintage_t… assu…
#> 10 FAOSTAT_FBS_Old_scaled  FAOSTAT_FBS_Old           0.8 within_vintage_t… assu…
```
