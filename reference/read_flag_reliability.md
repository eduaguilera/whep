# Read the canonical flag-reliability prior registry

Reads `inst/extdata/flag_reliability.csv`, storing the log-scale
observation standard deviation priors (`obs_sd_log`) and tiers aligned
with
[`default_flag_reliability()`](https://eduaguilera.github.io/whep/reference/default_flag_reliability.md),
and computes exact inverse-variance weights
(`precision_weight = 1 / obs_sd_log^2`) for finite positive standard
deviations. Preserves the empty-string official FAOSTAT flag `""` rather
than coercing it to `NA`.

## Usage

``` r
read_flag_reliability(path = NULL)
```

## Arguments

- path:

  Optional character scalar giving an alternative CSV file path. When
  `NULL` (default), reads the bundled package registry from
  `inst/extdata/flag_reliability.csv`.

## Value

A tibble with columns `flag`, `obs_sd_log`, `tier`, `basis`, and
`precision_weight`.

## Examples

``` r
read_flag_reliability()
#> # A tibble: 16 × 5
#>    flag            obs_sd_log tier       basis                  precision_weight
#>    <chr>                <dbl> <chr>      <chr>                             <dbl>
#>  1 "A"                   0.03 official   FAOSTAT official (aud…          1111.  
#>  2 "Official"            0.03 official   WHEP/FAOSTAT official           1111.  
#>  3 ""                    0.03 official   Blank FAOSTAT official          1111.  
#>  4 "X"                   0.08 unofficial FAOSTAT unofficial / …           156.  
#>  5 "*"                   0.08 unofficial Legacy FAOSTAT unoffi…           156.  
#>  6 "E"                   0.15 estimated  FAOSTAT estimated (au…            44.4 
#>  7 "F"                   0.15 estimated  Legacy FAOSTAT estima…            44.4 
#>  8 "S"                   0.15 estimated  Standardized / derived            44.4 
#>  9 "SD"                  0.15 estimated  Derived balance estim…            44.4 
#> 10 "I"                   0.25 imputed    FAOSTAT imputed (audi…            16   
#> 11 "Im"                  0.25 imputed    Legacy FAOSTAT imputed            16   
#> 12 "Fc"                  0.25 imputed    FAOSTAT calculated / …            16   
#> 13 "P"                   0.25 imputed    Provisional figure                16   
#> 14 "carry_forward"       0.35 qc_weak    WHEP QC flat carry-fo…             8.16
#> 15 "spike"               0.35 qc_weak    WHEP QC isolated spike             8.16
#> 16 "M"                  NA    missing    FAOSTAT data unavaila…            NA   
```
