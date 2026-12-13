# Compare two footprint estimates.

Align two consumption-based footprint estimates (for example the
Leontief and land-balance methods) by consuming polity and item and
report their difference. Disagreement is diagnostic: it localises where
a method's assumptions matter most.

## Usage

``` r
compare_footprint_methods(method_a, method_b)
```

## Arguments

- method_a, method_b:

  Tibbles with `polity_code`, `item_cbs_code` and `value` (consumption
  footprint).

## Value

A tibble with `polity_code`, `item_cbs_code`, `value_a`, `value_b`,
`abs_diff` and `rel_diff` (relative to the larger of the two), ordered
by descending `abs_diff`. A cell missing from one method counts as zero
there; a cell present with an `NA` value stays `NA`, so its differences
are `NA` too.

## Examples

``` r
a <- tibble::tibble(
  polity_code = "ESP-1800-2025",
  item_cbs_code = 10L,
  value = 30
)
b <- tibble::tibble(
  polity_code = "ESP-1800-2025",
  item_cbs_code = 10L,
  value = 25
)
compare_footprint_methods(a, b)
#> # A tibble: 1 × 6
#>   polity_code   item_cbs_code value_a value_b abs_diff rel_diff
#>   <chr>                 <int>   <dbl>   <dbl>    <dbl>    <dbl>
#> 1 ESP-1800-2025            10      30      25        5    0.167
```
