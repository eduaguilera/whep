# Diagnose omitted FAOSTAT "Other birds" (item 1083) livestock gap

Quantifies the livestock accounting gap documented in
`eduaguilera/whep#1939` where FAOSTAT stocks of "Other birds" (item
`1083`, pigeons and others) are absent from
[animals_codes](https://eduaguilera.github.io/whep/reference/animals_codes.md)
and
[items_full](https://eduaguilera.github.io/whep/reference/items_full.md),
while their meat (item `1089`) is carried in
[items_prod](https://eduaguilera.github.io/whep/reference/items_prod.md)
and
[items_prod_full](https://eduaguilera.github.io/whep/reference/items_prod_full.md)
and live-bird trade of item `1083` is routed into `"Chickens, broilers"`
in `inst/extdata/harmonization/cbs_trade_codes.csv`.

This function is pure offline and leaves all live package catalogs
unchanged under standing methodological Policy 18 until expert sign-off.
It works on native `polity_code` (falling back to
`reporting_polity_code` or `(area_code, year)` via
[`add_polity_code()`](https://eduaguilera.github.io/whep/reference/add_polity_code.md)),
verifies explicit unit columns so `1000 An` or `1000 Head` counts are
never misread as single heads, and keeps unsourced mass, excretion,
feed, and whole-body nutrient coefficients explicitly `NA` in
`coef_gaps` rather than borrowing broiler values.

## Usage

``` r
diagnose_other_birds_gap(
  stocks_1083,
  meat_1089 = NULL,
  trade_1083 = NULL,
  broiler_trade = NULL,
  poultry_stocks = NULL
)
```

## Arguments

- stocks_1083:

  A data frame of FAOSTAT item `1083` ("Other birds") stocks. Must carry
  a territorial key (`polity_code`, `reporting_polity_code`, or
  `area_code`), numeric `year`, numeric `value`, and character `unit`
  (`"1000 An"`, `"1000 Head"`, `"An"`, or `"Head"`). May have zero rows.

- meat_1089:

  Optional data frame of FAOSTAT item `1089` ("Meat of pigeons and other
  birds n.e.c.") production with the same territorial key contract plus
  `year`, `value`, and mass `unit` (`"t"`, `"tonnes"`, `"1000 tonnes"`,
  `"kt"`, or `"kg"`). Default `NULL`.

- trade_1083:

  Optional data frame of live-bird trade for item `1083` currently
  routed into `"Chickens, broilers"`, with a territorial key, `year`,
  `value`, head-count `unit`, and optional `element` (`"import"`,
  `"export"`, `"Import Quantity"`, or `"Export Quantity"`). Default
  `NULL`.

- broiler_trade:

  Optional data frame of total current `"Chickens, broilers"` live trade
  (including routed item `1083`, so `broiler_trade >= trade_1083`),
  using the same schema as `trade_1083`. When both `trade_1083` and
  `broiler_trade` are supplied, either both or neither must include
  `element`. Default `NULL`.

- poultry_stocks:

  Optional data frame of existing WHEP poultry stocks (chickens, ducks,
  geese, turkeys; excluding item `1083`), using the same schema as
  `stocks_1083`. Default `NULL`.

## Value

A named list of four tibbles:

- `by_polity_year`:

  Per-polity-year table keyed by `(polity_code, year)` with
  `stocks_1083_heads`, `poultry_stocks_before_heads`,
  `poultry_stocks_after_heads`, `share_1083_of_poultry_heads`,
  `meat_1089_tonnes`, `meat_1089_lacks_1083_stocks`, `trade_1083_heads`,
  `trade_1083_import_heads`, `trade_1083_export_heads`,
  `broiler_trade_before_heads`, `broiler_trade_import_heads`,
  `broiler_trade_export_heads`, `broiler_trade_after_heads`,
  `share_1083_of_broiler_trade`, `share_1083_of_broiler_import`, and
  `share_1083_of_broiler_export`.

- `summary`:

  Per-year global totals and shares aggregated across all polities,
  including reporting-polity counts and `meat_1089` tonnage from
  polities with zero FAOSTAT `1083` stocks.

- `catalog_audit`:

  Live inspection of
  [animals_codes](https://eduaguilera.github.io/whep/reference/animals_codes.md),
  [items_full](https://eduaguilera.github.io/whep/reference/items_full.md),
  [items_prod](https://eduaguilera.github.io/whep/reference/items_prod.md),
  [items_prod_full](https://eduaguilera.github.io/whep/reference/items_prod_full.md),
  and `inst/extdata/harmonization/cbs_trade_codes.csv` for items `1083`
  and `1089`, flagging omitted stock entries and broiler-trade
  contamination.

- `coef_gaps`:

  Explicit audit table of required item `1083` livestock coefficients
  (live body weight, nitrogen excretion, volatile solids, dry-matter
  feed intake, and whole-body nutrients) kept `NA` with
  `borrowed_from = NA` until verified primary sources exist.

## Examples

``` r
stocks <- tibble::tribble(
  ~polity_code,    ~year, ~unit,     ~value,
  "EGY-1979-2025", 2020L, "1000 An", 12385,
  "HKG-1898-2025", 2020L, "1000 An",  6795
)
poultry <- tibble::tribble(
  ~polity_code,    ~year, ~unit,     ~value,
  "EGY-1979-2025", 2020L, "1000 An", 262683,
  "HKG-1898-2025", 2020L, "1000 An",   4629
)
meat <- tibble::tribble(
  ~polity_code,    ~year, ~unit, ~value,
  "EGY-1979-2025", 2020L, "t",   12850,
  "MAC-1800-2025", 2020L, "t",      13
)
diagnose_other_birds_gap(
  stocks_1083 = stocks,
  meat_1089 = meat,
  poultry_stocks = poultry
)
#> $by_polity_year
#> # A tibble: 3 × 18
#>   polity_code    year stocks_1083_heads poultry_stocks_before_heads
#>   <chr>         <int>             <dbl>                       <dbl>
#> 1 EGY-1979-2025  2020          12385000                   262683000
#> 2 HKG-1898-2025  2020           6795000                     4629000
#> 3 MAC-1800-2025  2020                 0                           0
#> # ℹ 14 more variables: poultry_stocks_after_heads <dbl>,
#> #   share_1083_of_poultry_heads <dbl>, meat_1089_tonnes <dbl>,
#> #   meat_1089_lacks_1083_stocks <lgl>, trade_1083_heads <dbl>,
#> #   trade_1083_import_heads <dbl>, trade_1083_export_heads <dbl>,
#> #   broiler_trade_before_heads <dbl>, broiler_trade_import_heads <dbl>,
#> #   broiler_trade_export_heads <dbl>, broiler_trade_after_heads <dbl>,
#> #   share_1083_of_broiler_trade <dbl>, share_1083_of_broiler_import <dbl>, …
#> 
#> $summary
#> # A tibble: 1 × 20
#>    year n_polities_1083_stocks stocks_1083_heads poultry_stocks_before_heads
#>   <int>                  <int>             <dbl>                       <dbl>
#> 1  2020                      2          19180000                   267312000
#> # ℹ 16 more variables: poultry_stocks_after_heads <dbl>,
#> #   share_1083_of_poultry_heads <dbl>, n_polities_1089_meat <int>,
#> #   meat_1089_tonnes <dbl>, meat_1089_no_1083_stocks_t <dbl>,
#> #   n_polities_1083_trade <int>, trade_1083_heads <dbl>,
#> #   trade_1083_import_heads <dbl>, trade_1083_export_heads <dbl>,
#> #   broiler_trade_before_heads <dbl>, broiler_trade_import_heads <dbl>,
#> #   broiler_trade_export_heads <dbl>, broiler_trade_after_heads <dbl>, …
#> 
#> $catalog_audit
#> # A tibble: 6 × 8
#>   catalog  faostat_item_code quantity present mapped_target broiler_contaminated
#>   <chr>                <int> <chr>    <lgl>   <chr>         <lgl>               
#> 1 animals…              1083 stocks   FALSE   NA            FALSE               
#> 2 items_f…              1083 stocks   FALSE   NA            FALSE               
#> 3 items_p…              1089 meat     TRUE    Meat of pige… FALSE               
#> 4 items_p…              1089 meat_pa… TRUE    Meat, Other … FALSE               
#> 5 cbs_tra…              1083 live_tr… TRUE    Chickens, br… TRUE                
#> 6 cbs_tra…              1089 meat_tr… TRUE    Meat, Other   FALSE               
#> # ℹ 2 more variables: issue_flag <lgl>, note <chr>
#> 
#> $coef_gaps
#> # A tibble: 5 × 9
#>   faostat_item_code item_label parameter value unit  status borrowed_from source
#>               <int> <chr>      <chr>     <dbl> <chr> <chr>  <chr>         <chr> 
#> 1              1083 Other bir… live_bod…    NA kg/h… missi… NA            NA    
#> 2              1083 Other bir… n_excret…    NA kg N… missi… NA            NA    
#> 3              1083 Other bir… volatile…    NA kg D… missi… NA            NA    
#> 4              1083 Other bir… feed_int…    NA kg D… missi… NA            NA    
#> 5              1083 Other bir… whole_bo…    NA kg/k… missi… NA            NA    
#> # ℹ 1 more variable: note <chr>
#> 
```
