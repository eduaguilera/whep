# Return the curated aggregate and non-territory drop-list

Return WHEP's explicit default drop-list of non-territory labels
(continents, macro-regions, world totals, economic/climate country
groups, international bunkers, unallocated placeholders, and blank/`NA`
entries) used by
[`harmonize_polity_keys()`](https://eduaguilera.github.io/whep/reference/harmonize_polity_keys.md).
None of these entries collide with any live territory name, ISO3 code,
or curated alias in
[polities](https://eduaguilera.github.io/whep/reference/polities.md) or
[polity_label_aliases](https://eduaguilera.github.io/whep/reference/polity_label_aliases.md).

## Usage

``` r
polity_aggregate_drop_list(extra = NULL)
```

## Arguments

- extra:

  Optional caller-supplied entries to append to the default list.
  Accepts `NULL` (default), a character vector (named
  `c("Label" = "reason")` or unnamed), or a data frame with column
  `label` and optional columns `reason` and `source`. When an `extra`
  entry shares a normalised key with a default entry, the `extra` entry
  overrides it.

## Value

A tibble with columns `label`, `reason`, and `source`.

## See also

[`harmonize_polity_keys()`](https://eduaguilera.github.io/whep/reference/harmonize_polity_keys.md),
[`validate_polity_keys()`](https://eduaguilera.github.io/whep/reference/validate_polity_keys.md).

## Examples

``` r
drops <- polity_aggregate_drop_list()
dplyr::count(drops, reason, sort = TRUE)
#> # A tibble: 7 × 2
#>   reason                      n
#>   <chr>                   <int>
#> 1 country_group              64
#> 2 macro_region               37
#> 3 bunker_non_territorial     21
#> 4 unallocated_placeholder    15
#> 5 world_total                11
#> 6 continent                   8
#> 7 missing_or_blank            2

polity_aggregate_drop_list(extra = c("Custom Bloc" = "country_group")) |>
  tail(3)
#> # A tibble: 3 × 3
#>   label         reason           source      
#>   <chr>         <chr>            <chr>       
#> 1 ""            missing_or_blank whep_default
#> 2  NA           missing_or_blank whep_default
#> 3 "Custom Bloc" country_group    user        
```
