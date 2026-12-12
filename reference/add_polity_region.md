# Get regional and supranational groupings from polity codes

Attach selected regional and supranational grouping columns from
[polity_regions](https://eduaguilera.github.io/whep/reference/polity_regions.md)
to a tibble keyed on `polity_code` (or a custom polity-code column such
as `reporting_polity_code`). Unmatched codes receive `NA`.

## Usage

``` r
add_polity_region(
  df,
  cols = c("region", "region_krausmann", "region_hanpp", "region_un_sub", "eu27"),
  polity_col = polity_code
)
```

## Arguments

- df:

  A data frame carrying a polity-code column.

- cols:

  Character vector of regional grouping columns to attach from
  [polity_regions](https://eduaguilera.github.io/whep/reference/polity_regions.md).
  Allowed values are `"continent"`, `"region"`, `"region_krausmann"`,
  `"region_hanpp"`, `"region_un_sub"`, `"adb_region"`, `"eu27"`,
  `"food_loss_region"`, `"gleam_region"`, and `"emep_core"`. Defaults to
  `c("region", "region_krausmann", "region_hanpp", "region_un_sub", "eu27")`.

- polity_col:

  Unquoted (or quoted) name of the column in `df` containing WHEP polity
  codes. Defaults to `polity_code`.

## Value

`df` with the requested grouping columns from
[polity_regions](https://eduaguilera.github.io/whep/reference/polity_regions.md)
joined on `polity_col`.

## See also

[polity_regions](https://eduaguilera.github.io/whep/reference/polity_regions.md),
[`add_polity_name()`](https://eduaguilera.github.io/whep/reference/add_polity_name.md),
[`add_polity_code()`](https://eduaguilera.github.io/whep/reference/add_polity_code.md).

## Examples

``` r
df <- tibble::tibble(
  polity_code = c("ESP-1800-2025", "BRA-1909-2025", "UNKNOWN-1900-2000")
)
add_polity_region(df)
#> # A tibble: 3 × 6
#>   polity_code       region     region_krausmann region_hanpp region_un_sub eu27 
#>   <chr>             <chr>      <chr>            <chr>        <chr>         <lgl>
#> 1 ESP-1800-2025     OECD Euro… Western Europe   West Europe  Southern Eur… TRUE 
#> 2 BRA-1909-2025     South Ame… Latin America a… Latin Ameri… Latin Americ… FALSE
#> 3 UNKNOWN-1900-2000 NA         NA               NA           NA            NA   
add_polity_region(df, cols = c("region", "food_loss_region", "emep_core"))
#> # A tibble: 3 × 4
#>   polity_code       region        food_loss_region emep_core
#>   <chr>             <chr>         <chr>            <lgl>    
#> 1 ESP-1800-2025     OECD Europe   europe           TRUE     
#> 2 BRA-1909-2025     South America latin_america    FALSE    
#> 3 UNKNOWN-1900-2000 NA            NA               NA       
```
