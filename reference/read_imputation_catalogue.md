# Read the WHEP imputation method catalogue

Reads `inst/extdata/imputation_catalogue.csv`, listing WHEP imputation
methods (such as `"ssm_proxy"`, `"ssm_peer"`, `"ssm_local"`,
`"kalman_llt"`, `"proxy_growth"`, `"donor_share"`, `"monotone_cubic"`,
`"interp_log"`, `"linear"`, `"carry_last"`, `"temporal_disagg"`, and
`"leave_open"`) with their method family, implementing function,
implementation status, domain applicability, supported gap regimes,
required covariates, native uncertainty support, and verified
bibliographic references.

## Usage

``` r
read_imputation_catalogue(path = NULL, only_available = FALSE)
```

## Arguments

- path:

  Optional character scalar giving an alternative CSV file path. When
  `NULL` (default), reads the bundled package catalogue from
  `inst/extdata/imputation_catalogue.csv`.

- only_available:

  Logical scalar; if `TRUE`, filters to rows with
  `implementation_status == "available"`. Default: `FALSE`.

## Value

A tibble sorted by `default_priority` with columns `method_id`,
`method_family`, `whep_function`, `implementation_status`, `domains`,
`gap_regimes`, `required_covariates`, `native_uncertainty`,
`preserves_nonnegativity`, `polity_aware`, `default_priority`, and
`reference`.

## Examples

``` r
read_imputation_catalogue(only_available = TRUE)
#> # A tibble: 11 × 12
#>    method_id      method_family whep_function     implementation_status domains 
#>    <chr>          <chr>         <chr>             <chr>                 <chr>   
#>  1 ssm_proxy      state_space   impute_whep_panel available             product…
#>  2 ssm_peer       state_space   impute_whep_panel available             product…
#>  3 ssm_local      state_space   impute_whep_panel available             product…
#>  4 kalman_llt     state_space   impute_series     available             product…
#>  5 proxy_growth   proxy         fill_proxy_growth available             product…
#>  6 donor_share    donor         fill_donor_share  available             product…
#>  7 monotone_cubic interpolation impute_series     available             product…
#>  8 interp_log     interpolation impute_whep_panel available             product…
#>  9 linear         interpolation fill_linear       available             product…
#> 10 carry_last     interpolation impute_whep_panel available             product…
#> 11 leave_open     baseline      impute_series     available             product…
#> # ℹ 7 more variables: gap_regimes <chr>, required_covariates <chr>,
#> #   native_uncertainty <lgl>, preserves_nonnegativity <lgl>,
#> #   polity_aware <lgl>, default_priority <int>, reference <chr>
```
