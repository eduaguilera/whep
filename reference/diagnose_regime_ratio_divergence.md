# Diagnose divergence between carbon and nitrogen regime yield ratios

Compares two cell-crop-year irrigated:rainfed yield-ratio tables –
typically one built on the soil-carbon chain's crop-cell support and one
built on the nitrogen-balance chain's NPP support – to quantify coverage
mismatches and ratio disagreements on shared keys
(`eduaguilera/whep#1537`).

Both tables must be keyed on `(lon, lat, polity_code, year)` plus a
shared item column: `item_prod_code` when both tables carry it (the
native grain of
[`build_regime_yield_ratio()`](https://eduaguilera.github.io/whep/reference/build_regime_yield_ratio.md)
and
[`split_regime_yield()`](https://eduaguilera.github.io/whep/reference/split_regime_yield.md)),
or `item_cbs_code` when comparing CBS-level ratio tables. Coordinates
are rounded to two decimal places to match
[`build_regime_yield_ratio()`](https://eduaguilera.github.io/whep/reference/build_regime_yield_ratio.md).
Duplicate keys in either table abort rather than fanning out the join.

Relative divergence on finite shared pairs is computed as
`abs(ratio_carbon - ratio_nitrogen) / abs(ratio_carbon)` (`0` when both
values are `0`, `NA_real_` when `ratio_carbon == 0` and
`ratio_nitrogen != 0`). A shared key counts as divergent when
`abs_diff > tol` or when exactly one chain carries a finite ratio and
the other carries `NA` or a non-finite value.

## Usage

``` r
diagnose_regime_ratio_divergence(
  carbon_ratio,
  nitrogen_ratio,
  ratio_col = NULL,
  tol = 1e-12
)
```

## Arguments

- carbon_ratio:

  Data frame or tibble of regime yield ratios from the carbon chain,
  carrying `lon`, `lat`, `polity_code`, `year`, either `item_prod_code`
  or `item_cbs_code`, and a numeric ratio column.

- nitrogen_ratio:

  Data frame or tibble of regime yield ratios from the nitrogen chain on
  the same key grain as `carbon_ratio`.

- ratio_col:

  Optional single character string naming the numeric ratio column to
  compare on both tables. When `NULL` (default), auto-detects the shared
  column in priority order
  `c("ratio", "ratio_unbounded", "regime_ratio")`, or the first
  available candidate on each table (allowing direct comparison of
  `regime_ratio` against `ratio`).

- tol:

  Single finite non-negative numeric tolerance above which a finite
  paired `abs_diff` counts as divergent. Defaults to `1e-12`.

## Value

A named list of three tibbles:

- `summary`: one-row tibble with `item_key`, `ratio_col_carbon`,
  `ratio_col_nitrogen`, `n_carbon`, `n_nitrogen`, `n_union`, `n_shared`,
  `n_carbon_only`, `n_nitrogen_only`, `n_compared`, `n_na_mismatch`,
  `n_divergent`, `share_shared`, `share_divergent`, `median_abs_diff`,
  `p95_abs_diff`, `max_abs_diff`, `median_rel_diff`, `p95_rel_diff`, and
  `max_rel_diff`.

- `by_group`: per-`(polity_code, <item_key>, year)` tibble carrying the
  same coverage counts and divergence quantiles, ordered by descending
  `max_rel_diff` and `n_divergent`.

- `cells`: cell-level tibble keyed by
  `(lon, lat, polity_code, <item_key>, year)` with `coverage`
  (`"shared"`, `"carbon_only"`, or `"nitrogen_only"`), `ratio_carbon`,
  `ratio_nitrogen`, `signed_diff`, `abs_diff`, `rel_diff`, and
  `divergent`.

## Examples

``` r
carbon_ratio <- tibble::tribble(
  ~lon, ~lat,  ~polity_code,    ~item_prod_code, ~year, ~ratio_unbounded,
  0.25, 40.25, "ESP-1800-2025", 15L,             2010L, 1.8,
  0.75, 40.25, "ESP-1800-2025", 15L,             2010L, 1.5
)
nitrogen_ratio <- tibble::tribble(
  ~lon, ~lat,  ~polity_code,    ~item_prod_code, ~year, ~ratio_unbounded,
  0.25, 40.25, "ESP-1800-2025", 15L,             2010L, 1.6,
  0.75, 40.25, "ESP-1800-2025", 15L,             2010L, 1.5
)
diag <- diagnose_regime_ratio_divergence(carbon_ratio, nitrogen_ratio)
diag$summary
#> # A tibble: 1 × 20
#>   item_key       ratio_col_carbon ratio_col_nitrogen n_carbon n_nitrogen n_union
#>   <chr>          <chr>            <chr>                 <int>      <int>   <int>
#> 1 item_prod_code ratio_unbounded  ratio_unbounded           2          2       2
#> # ℹ 14 more variables: n_shared <int>, n_carbon_only <int>,
#> #   n_nitrogen_only <int>, n_compared <int>, n_na_mismatch <int>,
#> #   n_divergent <int>, share_shared <dbl>, share_divergent <dbl>,
#> #   median_abs_diff <dbl>, p95_abs_diff <dbl>, max_abs_diff <dbl>,
#> #   median_rel_diff <dbl>, p95_rel_diff <dbl>, max_rel_diff <dbl>
```
