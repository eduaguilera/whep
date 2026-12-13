# Build a consumption land footprint by physical trade balance.

End-to-end land-balance footprint for one year on real WHEP data:
assemble production (primary crop production plus grass dry-matter
derived from grassland area times yield), the bilateral trade network,
and the crop-plus-grassland direct-land extension, then trace land to
consumers with
[`compute_footprint_balance()`](https://eduaguilera.github.io/whep/reference/compute_footprint_balance.md).
This is the independent, non-Leontief estimator for stress-testing the
multi-regional input-output footprint via
[`compare_footprint_methods()`](https://eduaguilera.github.io/whep/reference/compare_footprint_methods.md).

The crop side is
[`build_fao_arable_fallow_extension()`](https://eduaguilera.github.io/whep/reference/build_fao_arable_fallow_extension.md)
with `unsupported_target = "unallocated"`, pinned explicitly: FAO land
that no crop can be named for arrives on an `item_cbs_code` of `NA`,
which the balance cannot route, so it is reported by the orphan-land
warning rather than folded into a crop (whep#1026).

Its temporary-grassland netting basis is pinned explicitly too, to
`temp_grassland_basis = "modelled"`: modelled CBS 3002 covers 26 EU
polities over 2001-2019 only, so for any other country, and for every
country from 2020, nothing is netted and the arable land keeps FAO's
temporary meadows (whep#937). The balance output does not carry that
provenance per row; read `temp_grassland_source` in
[`build_fao_arable_fallow_extension()`](https://eduaguilera.github.io/whep/reference/build_fao_arable_fallow_extension.md)'s
output, or
[`check_arable_composition()`](https://eduaguilera.github.io/whep/reference/check_arable_composition.md),
to see which country-years were netted.

Grass items (`item_cbs_code` 3000 and 3002) are barely traded, so their
land stays with the producing country: the balance, unlike the
input-output model, does not route grass through the grass-to-livestock
chain. Any `production`, `trade` or `extension` supplied explicitly is
used as-is instead of being built, which is useful for reusing cached
inputs or for testing.

## Usage

``` r
build_land_balance_footprint(
  year,
  production = NULL,
  trade = NULL,
  extension = NULL,
  example = FALSE
)
```

## Arguments

- year:

  Year to build the footprint for.

- production:

  Optional production tibble (`polity_code`, `item_cbs_code`, `value`);
  built when `NULL`.

- trade:

  Optional trade tibble (`polity_code`, `partner_polity_code`,
  `item_cbs_code`, `value`); built when `NULL`.

- extension:

  Optional direct-land tibble (`polity_code`, `item_cbs_code`, `value`);
  built when `NULL`.

- example:

  If `TRUE`, return a small example output without downloading remote
  data. Default is `FALSE`.

## Value

A tibble as returned by
[`compute_footprint_balance()`](https://eduaguilera.github.io/whep/reference/compute_footprint_balance.md).

## Examples

``` r
build_land_balance_footprint(example = TRUE)
#> # A tibble: 10 × 4
#>    area_code item_cbs_code        value method      
#>        <int>         <int>        <dbl> <chr>       
#>  1        10          3000 328899491    land_balance
#>  2        41          3000 391524410    land_balance
#>  3       101          2615    109730    land_balance
#>  4       114           772       962    land_balance
#>  5       122          2520      3865    land_balance
#>  6       126          2617      6491    land_balance
#>  7       137          2613        40.6  land_balance
#>  8       179          2514      5009    land_balance
#>  9       188          2535         1.83 land_balance
#> 10       236          2537      1304    land_balance
```
