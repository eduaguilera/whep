# Build processing coefficients

Extract the final calibrated processing coefficients from the CBS
building pipeline. These can be used independently for footprint
calculations.

## Usage

``` r
build_processing_coefs(
  cbs,
  start_year = 1850,
  end_year = 2023,
  example = FALSE
)
```

## Arguments

- cbs:

  A tibble of final CBS in long format (one row per `element`), as
  returned by
  [`build_commodity_balances()`](https://eduaguilera.github.io/whep/reference/build_commodity_balances.md).
  The legacy wide format, one column per element as returned by
  [`get_wide_cbs()`](https://eduaguilera.github.io/whep/reference/get_wide_cbs.md),
  is still accepted.

- start_year:

  Integer. First year to include. Default `1850`.

- end_year:

  Integer. Last year to include. Default `2023`.

- example:

  Logical. If `TRUE`, return a small hardcoded dataset for illustration
  without downloading data. Default `FALSE`.

## Value

A tibble with columns: `year`, `polity_code`,
`item_cbs_code_to_process`, `value_to_process`,
`item_cbs_code_processed`, `initial_conversion_factor`,
`initial_value_processed`, `conversion_factor_scaling`,
`final_conversion_factor`, `final_value_processed`, plus
`reporting_polity_*` columns.

## Examples

``` r
build_processing_coefs(example = TRUE)
#> # A tibble: 10 × 13
#>     year polity_code    reporting_polity_code reporting_polity_name           
#>    <dbl> <chr>          <chr>                 <chr>                           
#>  1  2012 NLD-1830-2025  NLD-1830-2025         Netherlands                     
#>  2  1968 POL-1945-2025  POL-1945-2025         Poland (1945-2025)              
#>  3  2015 NLD-1830-2025  NLD-1830-2025         Netherlands                     
#>  4  1885 F248-1947-1991 F248-1947-1991        Yugoslavia (1947-1991)          
#>  5  1896 VCT-1833-2025  VCT-1833-2025         Saint Vincent and the Grenadines
#>  6  1873 FIN-1944-2025  FIN-1944-2025         Finland (1944-2025)             
#>  7  1987 DEU-1949-1990  DEU-1949-1990         Germany (divided, 1949-1990)    
#>  8  2007 BOL-1938-2025  BOL-1938-2025         Bolivia                         
#>  9  1969 F51-1947-1993  F51-1947-1993         Czechoslovakia (1947-1993)      
#> 10  1984 PHL-1800-2025  PHL-1800-2025         Philippines                     
#> # ℹ 9 more variables: reporting_polity_has_geometry <lgl>,
#> #   item_cbs_code_to_process <dbl>, value_to_process <dbl>,
#> #   item_cbs_code_processed <dbl>, initial_conversion_factor <dbl>,
#> #   initial_value_processed <dbl>, conversion_factor_scaling <dbl>,
#> #   final_conversion_factor <dbl>, final_value_processed <dbl>
```
