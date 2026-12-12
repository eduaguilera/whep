# Get polity names from polity codes

Attach the canonical WHEP polity name from
[polities](https://eduaguilera.github.io/whep/reference/polities.md) to
a tibble keyed on `polity_code` (or a custom polity-code column such as
`reporting_polity_code`). Unmatched codes receive `NA_character_`.

## Usage

``` r
add_polity_name(df, polity_col = polity_code, name_col = "polity_name")
```

## Arguments

- df:

  A data frame carrying a polity-code column.

- polity_col:

  Unquoted (or quoted) name of the column in `df` containing WHEP polity
  codes. Defaults to `polity_code`.

- name_col:

  Character string giving the name of the output column for polity
  names. Defaults to `"polity_name"`.

## Value

`df` with an additional column named `name_col` carrying polity names
from
[polities](https://eduaguilera.github.io/whep/reference/polities.md).

## See also

[polities](https://eduaguilera.github.io/whep/reference/polities.md),
[`add_polity_region()`](https://eduaguilera.github.io/whep/reference/add_polity_region.md),
[`add_polity_code()`](https://eduaguilera.github.io/whep/reference/add_polity_code.md).

## Examples

``` r
df <- tibble::tibble(
  polity_code = c("ESP-1800-2025", "FRA-1919-2025", "UNKNOWN-1900-2000")
)
add_polity_name(df)
#> # A tibble: 3 × 2
#>   polity_code       polity_name
#>   <chr>             <chr>      
#> 1 ESP-1800-2025     Spain      
#> 2 FRA-1919-2025     France     
#> 3 UNKNOWN-1900-2000 NA         

df |>
  dplyr::rename(reporting_polity_code = polity_code) |>
  add_polity_name(
    polity_col = reporting_polity_code,
    name_col = "reporting_polity_name"
  )
#> # A tibble: 3 × 2
#>   reporting_polity_code reporting_polity_name
#>   <chr>                 <chr>                
#> 1 ESP-1800-2025         Spain                
#> 2 FRA-1919-2025         France               
#> 3 UNKNOWN-1900-2000     NA                   
```
