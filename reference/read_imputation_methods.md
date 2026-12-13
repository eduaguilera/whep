# Read the imputation source-to-method provenance registry

Reads `inst/extdata/imputation_methods.csv`, which maps every provenance
label in `inst/extdata/source_flags.csv` to its canonical WHEP method
identifier, method class, estimation method, data tier (`"Observed"` or
`"Imputed"`), logical observed indicator, and reliability class aligned
with
[`read_flag_reliability()`](https://eduaguilera.github.io/whep/reference/read_flag_reliability.md).

## Usage

``` r
read_imputation_methods(path = NULL)
```

## Arguments

- path:

  Optional character scalar giving an alternative CSV file path. When
  `NULL` (default), reads the bundled package registry from
  `inst/extdata/imputation_methods.csv`.

## Value

A tibble with columns `source`, `method_id`, `method_class`,
`estimation_method`, `data_tier`, `is_observed`, `reliability_class`,
and `notes`.

## Examples

``` r
read_imputation_methods()
#> # A tibble: 27 × 8
#>    source         method_id method_class estimation_method data_tier is_observed
#>    <chr>          <chr>     <chr>        <chr>             <chr>     <lgl>      
#>  1 FAOSTAT_prod   observed  observed     observed          Observed  TRUE       
#>  2 EuropeAgriDB   observed  observed     observed          Observed  TRUE       
#>  3 DM_yield_esti… ratio_to… derived      derived           Imputed   FALSE      
#>  4 fill_linear    linear    interpolated interpolated      Imputed   FALSE      
#>  5 imputed_yield  identity  derived      derived           Imputed   FALSE      
#>  6 imputed_yield… linear    interpolated interpolated      Imputed   FALSE      
#>  7 imputed_yield… carry_la… interpolated carried           Imputed   FALSE      
#>  8 imputed_yield… carry_la… interpolated carried           Imputed   FALSE      
#>  9 imputed_cbs_r… ratio_to… ratio        ratio_imputed     Imputed   FALSE      
#> 10 LUH2_cropland  luh2_bas… proxy        proxy_backcast    Imputed   FALSE      
#> # ℹ 17 more rows
#> # ℹ 2 more variables: reliability_class <chr>, notes <chr>
```
