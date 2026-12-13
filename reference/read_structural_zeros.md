# Read the documented structural-zero and not-applicable domain rules

Reads `inst/extdata/structural_zeros.csv`, containing curated,
polity-keyed (`polity_code`) structural-zero and element-inapplicable
rules (such as landlocked marine capture fisheries, sub-arctic tropical
perennial crop limits, and processed-oil seed inapplicability), each
paired with its explicit decision, rationale, provenance note, and
verification status.

## Usage

``` r
read_structural_zeros(path = NULL, domain = NULL, decision = NULL)
```

## Arguments

- path:

  Optional character scalar giving an alternative CSV file path. When
  `NULL` (default), reads the bundled package registry from
  `inst/extdata/structural_zeros.csv`.

- domain:

  Optional character vector restricting rows to matching `domain` values
  (for example `"production"` or `"cbs"`). Default: `NULL`.

- decision:

  Optional character vector restricting rows to matching `decision`
  values (`"structural_zero"` and/or `"not_applicable"`). Default:
  `NULL`.

## Value

A tibble with columns `rule_id`, `domain`, `polity_code`,
`item_code_type`, `item_code`, `element`, `start_year`, `end_year`,
`decision`, `rule_type`, `reason`, `evidence_source`, and
`verification_status`.

## Examples

``` r
read_structural_zeros(domain = "production")
#> # A tibble: 20 × 13
#>    rule_id domain     polity_code   item_code_type item_code element  start_year
#>    <chr>   <chr>      <chr>         <chr>          <chr>     <chr>         <int>
#>  1 SZ_031  production ISL-1800-2025 item_prod_code 254       product…       1850
#>  2 SZ_032  production ISL-1800-2025 item_prod_code 661       product…       1850
#>  3 SZ_033  production ISL-1800-2025 item_prod_code 656       product…       1850
#>  4 SZ_034  production ISL-1800-2025 item_prod_code 836       product…       1850
#>  5 SZ_035  production ISL-1800-2025 item_prod_code 249       product…       1850
#>  6 SZ_036  production NOR-1800-2025 item_prod_code 254       product…       1850
#>  7 SZ_037  production NOR-1800-2025 item_prod_code 661       product…       1850
#>  8 SZ_038  production NOR-1800-2025 item_prod_code 656       product…       1850
#>  9 SZ_039  production NOR-1800-2025 item_prod_code 836       product…       1850
#> 10 SZ_040  production NOR-1800-2025 item_prod_code 249       product…       1850
#> 11 SZ_041  production FIN-1944-2025 item_prod_code 254       product…       1944
#> 12 SZ_042  production FIN-1944-2025 item_prod_code 661       product…       1944
#> 13 SZ_043  production FIN-1944-2025 item_prod_code 656       product…       1944
#> 14 SZ_044  production FIN-1944-2025 item_prod_code 836       product…       1944
#> 15 SZ_045  production FIN-1944-2025 item_prod_code 249       product…       1944
#> 16 SZ_046  production SWE-1905-2025 item_prod_code 254       product…       1905
#> 17 SZ_047  production SWE-1905-2025 item_prod_code 661       product…       1905
#> 18 SZ_048  production SWE-1905-2025 item_prod_code 656       product…       1905
#> 19 SZ_049  production SWE-1905-2025 item_prod_code 836       product…       1905
#> 20 SZ_050  production SWE-1905-2025 item_prod_code 249       product…       1905
#> # ℹ 6 more variables: end_year <int>, decision <chr>, rule_type <chr>,
#> #   reason <chr>, evidence_source <chr>, verification_status <chr>
```
