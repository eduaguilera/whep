# Diagnose irrigated-to-rainfed ratio coverage across crop items

Non-mutating diagnostic reporting how every row of `cft_mapping`
resolves against `irrig_rf_ratios` under a given mapping `method`,
without dropping unmapped items or aborting on missing matches. Use this
to quantify the granular crop items dropped under `"legacy"` versus
recovered under `"cft_lpjml"` (`whep#1917`).

## Usage

``` r
diagnose_irrig_rf_coverage(
  cft_mapping = whep::cft_mapping,
  irrig_rf_ratios = default_irrig_rf_ratios(),
  method = c("legacy", "cft_lpjml")
)
```

## Arguments

- cft_mapping:

  Data frame mapping FAOSTAT `item_prod_code` to `cft_name` (and
  `cft_lpjml` plus `luh2_type` when `method = "cft_lpjml"`). Defaults to
  [cft_mapping](https://eduaguilera.github.io/whep/reference/cft_mapping.md).

- irrig_rf_ratios:

  Data frame with columns `cft_name`, `yield_ratio`, and `n_rate_ratio`.
  Defaults to
  [`default_irrig_rf_ratios()`](https://eduaguilera.github.io/whep/reference/default_irrig_rf_ratios.md).

- method:

  Character scalar selecting the mapping policy: `"legacy"` (default) or
  `"cft_lpjml"`.

## Value

A
[`tibble::tibble()`](https://tibble.tidyverse.org/reference/tibble.html)
with one row per row of `cft_mapping` and columns `item_prod_code`,
`item_prod_name`, `cft_name`, `cft_lpjml`, `luh2_type`, `matched`,
`match_source`, `ratio_cft`, `yield_ratio`, `n_rate_ratio`,
`unmapped_reason`, and `method_irrig_rf_map`. Carries a `summary`
attribute (`attr(x, "summary")`) listing item counts, CFT class counts,
and the sorted dropped CFT names, item codes, and item names.

## Examples

``` r
diag <- diagnose_irrig_rf_coverage(method = "legacy")
attr(diag, "summary")[c("n_items", "n_matched", "n_dropped")]
#> $n_items
#> [1] 159
#> 
#> $n_matched
#> [1] 54
#> 
#> $n_dropped
#> [1] 105
#> 
```
