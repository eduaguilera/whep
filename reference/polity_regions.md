# Polity-keyed regional and supranational groupings

Reference table attaching all WHEP regional and supranational groupings
directly to canonical `polity_code` identities from
[polities](https://eduaguilera.github.io/whep/reference/polities.md),
with exactly one row per live polity in the same row order as
[polities](https://eduaguilera.github.io/whep/reference/polities.md).
This removes the need to bounce through FAOSTAT `area_code` or `iso3c`
when grouping polity-keyed outputs.

For the six groupings inherited from
[regions_full](https://eduaguilera.github.io/whep/reference/regions_full.md)
(`region`, `region_krausmann`, `region_hanpp`, `region_un_sub`,
`adb_region`, `eu27`), each polity is resolved by row-level precedence:
(1) direct match on `reporting_polity_code` (using canonical
`code == 999` for `ROW-1850-2025`), (2) unambiguous match via
[polity_area_crosswalk](https://eduaguilera.github.io/whep/reference/polity_area_crosswalk.md),
and (3) unambiguous match via `iso3c` so historical epochs carry their
territory's regional group. Missing and spreadsheet-sentinel values
(`""`, `"NA"`, `"N/A"`, `"#N/A"`) are normalized to `NA`.

## Usage

``` r
polity_regions
```

## Format

A tibble with one row per live polity in
[polities](https://eduaguilera.github.io/whep/reference/polities.md)
(1,301 rows) and 13 columns:

- `polity_code`: Canonical periodized WHEP polity code (primary key,
  unique, non-`NA`).

- `polity_name`: Canonical WHEP polity name from
  [polities](https://eduaguilera.github.io/whep/reference/polities.md).

- `iso3c`: ISO 3166-1 alpha-3 (or legacy) code from
  [polities](https://eduaguilera.github.io/whep/reference/polities.md).

- `continent`: Continent label from
  [polities](https://eduaguilera.github.io/whep/reference/polities.md).

- `region`: General world region from
  [regions_full](https://eduaguilera.github.io/whep/reference/regions_full.md).

- `region_krausmann`: Krausmann regional grouping from
  [regions_full](https://eduaguilera.github.io/whep/reference/regions_full.md).

- `region_hanpp`: HANPP study regional grouping from
  [regions_full](https://eduaguilera.github.io/whep/reference/regions_full.md).

- `region_un_sub`: UN M49 sub-region from
  [regions_full](https://eduaguilera.github.io/whep/reference/regions_full.md).

- `adb_region`: Asian Development Bank region from
  [regions_full](https://eduaguilera.github.io/whep/reference/regions_full.md).

- `eu27`: Logical EU27 membership flag from
  [regions_full](https://eduaguilera.github.io/whep/reference/regions_full.md).

- `food_loss_region`: FAO (2011) food-loss region from
  `inst/extdata/coefs/food_loss_regions.csv`.

- `gleam_region`: GLEAM geographic region from
  [gleam_geographic_hierarchy](https://eduaguilera.github.io/whep/reference/gleam_geographic_hierarchy.md).

- `emep_core`: Logical flag (`TRUE`/`FALSE`) indicating whether the
  polity belongs to the 39 EMEP MSC-W core European countries used by
  [`correct_n_deposition()`](https://eduaguilera.github.io/whep/reference/correct_n_deposition.md).

## Source

Derived in `data-raw/table_mappings.R` from
[polities](https://eduaguilera.github.io/whep/reference/polities.md),
[polity_area_crosswalk](https://eduaguilera.github.io/whep/reference/polity_area_crosswalk.md),
`inst/extdata/harmonization/regions_full.csv`,
`inst/extdata/coefs/food_loss_regions.csv`,
[gleam_geographic_hierarchy](https://eduaguilera.github.io/whep/reference/gleam_geographic_hierarchy.md),
and the EMEP core country list in
[`correct_n_deposition()`](https://eduaguilera.github.io/whep/reference/correct_n_deposition.md).

## See also

[polities](https://eduaguilera.github.io/whep/reference/polities.md),
[`add_polity_region()`](https://eduaguilera.github.io/whep/reference/add_polity_region.md),
[`add_polity_name()`](https://eduaguilera.github.io/whep/reference/add_polity_name.md),
[regions_full](https://eduaguilera.github.io/whep/reference/regions_full.md),
[iso3_successor_map](https://eduaguilera.github.io/whep/reference/iso3_successor_map.md).

## Examples

``` r
head(polity_regions)
#> # A tibble: 6 × 13
#>   polity_code   polity_name iso3c continent region region_krausmann region_hanpp
#>   <chr>         <chr>       <chr> <chr>     <chr>  <chr>            <chr>       
#> 1 ABW-1800-2025 Aruba       ABW   North Am… Centr… Latin America a… Latin Ameri…
#> 2 ADC-1937-1967 Aden Colon… NA    Asia      NA     NA               NA          
#> 3 ADE-1839-1967 Aden Prote… NA    Asia      NA     NA               NA          
#> 4 ADS-1839-1937 Aden Settl… NA    Asia      NA     NA               NA          
#> 5 AEF-1910-1960 French Equ… AEF   Africa    NA     NA               NA          
#> 6 AFG-1800-1893 Afghanista… AFG   Asia      South… Southern Asia    South and C…
#> # ℹ 6 more variables: region_un_sub <chr>, adb_region <chr>, eu27 <lgl>,
#> #   food_loss_region <chr>, gleam_region <chr>, emep_core <lgl>
```
