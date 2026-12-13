# Return default log-scale observation reliability by data flag

Returns the default mapping from FAOSTAT and WHEP observation flags to
log-scale relative observation standard deviations (`obs_sd_log`).
Defaults are grounded in empirical vintage-disagreement audits comparing
`faostat-production` against `faostat-production-old` (392k matched
cells) and `faostat-fbs-new` against `faostat-fbs-old` (238k matched
cells), complemented by WHEP quality-control weak-observation flags.

## Usage

``` r
default_flag_reliability()
```

## Value

A tibble with columns `flag` (character), `obs_sd_log` (numeric), `tier`
(character), and `basis` (character).

## Examples

``` r
default_flag_reliability()
#> # A tibble: 16 × 4
#>    flag            obs_sd_log tier       basis                     
#>    <chr>                <dbl> <chr>      <chr>                     
#>  1 "A"                   0.03 official   FAOSTAT official (audit)  
#>  2 "Official"            0.03 official   WHEP/FAOSTAT official     
#>  3 ""                    0.03 official   Blank FAOSTAT official    
#>  4 "X"                   0.08 unofficial FAOSTAT unofficial / intl 
#>  5 "*"                   0.08 unofficial Legacy FAOSTAT unofficial 
#>  6 "E"                   0.15 estimated  FAOSTAT estimated (audit) 
#>  7 "F"                   0.15 estimated  Legacy FAOSTAT estimate   
#>  8 "S"                   0.15 estimated  Standardized / derived    
#>  9 "SD"                  0.15 estimated  Derived balance estimate  
#> 10 "I"                   0.25 imputed    FAOSTAT imputed (audit)   
#> 11 "Im"                  0.25 imputed    Legacy FAOSTAT imputed    
#> 12 "Fc"                  0.25 imputed    FAOSTAT calculated / fcst 
#> 13 "P"                   0.25 imputed    Provisional figure        
#> 14 "carry_forward"       0.35 qc_weak    WHEP QC flat carry-forward
#> 15 "spike"               0.35 qc_weak    WHEP QC isolated spike    
#> 16 "M"                  NA    missing    FAOSTAT data unavailable  
```
