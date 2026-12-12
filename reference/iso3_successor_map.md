# Historical ISO3-to-polity successor map

Published upstream lookup from `whep-polities`
(`data/final/iso3_successor_map.csv`) mapping a modern ISO 3166-1
alpha-3 country code and historical calendar year onto the predecessor
WHEP `polity_code` covering that territory in that year, together with
the lineage `hop_depth`.

## Usage

``` r
iso3_successor_map
```

## Format

A tibble with one row per `(modern_iso3, year, polity_code)` entry and 6
columns:

- `modern_iso3`: Modern ISO 3166-1 alpha-3 country code (character).

- `year`: Calendar year (integer).

- `polity_code`: Historical WHEP `polity_code` covering `modern_iso3` in
  `year` (character; every value is a live code in
  [polities](https://eduaguilera.github.io/whep/reference/polities.md)).

- `polity_iso3`: ISO3 code carried by `polity_code`, or `NA_character_`.

- `polity_name`: Name of `polity_code` (character).

- `hop_depth`: Number of lineage hops from the modern state to
  `polity_code` (integer).

## Source

Published by `whep-polities` (`data/final/iso3_successor_map.csv`) and
imported in `data-raw/table_mappings.R`.

## See also

[polities](https://eduaguilera.github.io/whep/reference/polities.md),
[polity_regions](https://eduaguilera.github.io/whep/reference/polity_regions.md),
[`resolve_polity_lineage()`](https://eduaguilera.github.io/whep/reference/resolve_polity_lineage.md).

## Examples

``` r
head(iso3_successor_map)
#> # A tibble: 6 × 6
#>   modern_iso3  year polity_code   polity_iso3 polity_name      hop_depth
#>   <chr>       <int> <chr>         <chr>       <chr>                <int>
#> 1 AGO          1850 ANG-1800-1890 ANG         Angola (to 1890)         3
#> 2 AGO          1851 ANG-1800-1890 ANG         Angola (to 1890)         3
#> 3 AGO          1852 ANG-1800-1890 ANG         Angola (to 1890)         3
#> 4 AGO          1853 ANG-1800-1890 ANG         Angola (to 1890)         3
#> 5 AGO          1854 ANG-1800-1890 ANG         Angola (to 1890)         3
#> 6 AGO          1855 ANG-1800-1890 ANG         Angola (to 1890)         3
```
