# Build commodity balance sheets

Construct commodity balance sheets (CBS) from raw FAOSTAT data. This is
a convenience wrapper that chains the three pipeline steps:

1.  `.read_cbs()` — read & reformat FAOSTAT CBS data.

2.  `.fix_cbs()` — processing calibration, trade imputation, destiny
    filling, and final balancing.

3.  `.qc_cbs()` — flag data-quality anomalies.

## Usage

``` r
build_commodity_balances(
  primary_all,
  start_year = 1850,
  end_year = 2023,
  smooth_carry_forward = FALSE,
  example = FALSE,
  historical_data = NULL,
  format = c("long", "wide"),
  options = cbs_options(),
  .fixed_data = NULL
)
```

## Arguments

- primary_all:

  A tibble of primary production, as returned by
  [`build_primary_production()`](https://eduaguilera.github.io/whep/reference/build_primary_production.md).

- start_year:

  Integer. First year to include. Default `1850`.

- end_year:

  Integer. Last year to include. Default `2023`.

- smooth_carry_forward:

  Logical. If `TRUE`, carry-forward tails are replaced with a linear
  trend. Default `FALSE`.

- example:

  Logical. If `TRUE`, return a small hardcoded example tibble instead of
  reading remote data. Default `FALSE`.

- historical_data:

  Optional harmonized historical CBS or production rows to add before
  the CBS historical extension. May be a data frame or a path to a
  parquet/csv file. CBS-shaped rows should provide `year`, `value`, one
  of `area_code` or `polity_area_code`, one of `item_cbs_code` or
  `item_prod_code`, and preferably `element`. Production-shaped rows
  without `element` are accepted as `production` when their unit is
  tonnes. **Rice supplied here is assumed to be on a paddy (rough-rice)
  basis** and is multiplied by the paddy-to-milled extraction rate,
  matching
  [`build_primary_production()`](https://eduaguilera.github.io/whep/reference/build_primary_production.md);
  pre-divide by that rate if the series is already milled. Default
  `NULL`.

- format:

  One of `"long"` (default) or `"wide"`. `"long"` returns one row per
  element. `"wide"` pivots the elements into columns, adds the
  live-animal rows that the FAO sheet omits, and checks the supply-use
  identity. Both are the same dataset; `"wide"` is what the IO model and
  the extensions consume.

- options:

  Policy and methodology options created by
  [`cbs_options()`](https://eduaguilera.github.io/whep/reference/cbs_options.md).

- .fixed_data:

  Optional tibble with the same structure as the output of the internal
  `.read_cbs() |> .fix_cbs()` steps. When supplied, `primary_all` is
  ignored and the pipeline skips directly to `.qc_cbs()`. Its
  `source_accounts` attribute, or else its own `stock_variation`,
  `losses`, `residuals` and `tourist_consumption` rows, are the account
  observations `method_cbs_account` restores. Default `NULL`.

## Value

For `format = "long"`, a tibble with columns: `year`, legacy numeric
`area_code`, numeric `polity_area_code`, `reporting_polity_code`,
`reporting_polity_name`, `reporting_polity_has_geometry`,
`item_cbs_code`, `element` (e.g. `"production"`, `"import"`, `"food"`),
`value`, `source`, `fao_flag` and `method_cbs_account`. The elements
include `losses`, `residuals`, `tourist_consumption` and
`balance_discrepancy` under `method_cbs_account = "source"`; see that
argument for the identity they close. For `format = "wide"`, the
elements become one column each, `stock_variation` is split into the
non-negative `stock_addition` and `stock_withdrawal` (both `NA` where
the stock change is unobserved), and `domestic_supply` is total physical
use excluding `export`. The `source_accounts` attribute holds the
selected account observations; `input_accounts` the raw ones, in each
source's own code, unit, sign and pin version; and
`unmatched_source_accounts` any observation on a key the balance does
not carry. A `unit` column says each row's denomination: `"tonnes"`, or
`"heads"` for the live-animal rows (see
[`get_wide_cbs()`](https://eduaguilera.github.io/whep/reference/get_wide_cbs.md)).

The `palm_kernel_support` attribute records the queried old-vintage
history and annual new-vintage oil proxy support, including supplied
empty inputs, row counts and partial-member exclusions. Reading that
support does not expand the requested output years.

`fao_flag` is FAOSTAT's own observation-status code for the value, taken
from the source that `source` names (`"A"` official, `"E"` estimated,
`"I"` imputed, `"S"` standardized, `"SD"`, `"X"`). It is `NA` wherever
the number is not one FAOSTAT published under a flag: a WHEP-derived row
(the processing pathway, the destiny gap-fills, the pre-1961 historical
extension), a row whose source carries no flag, and a row summed or
averaged from parts whose flags disagree. The flag is a claim about the
value, so it is dropped rather than guessed when the parts do not agree.
Trade filled from a standalone record carries that record's source and
flag, including an unknown flag for the legacy FishStat input. A mixed
or partly unflagged trade sum has no single observation flag. Trade
derived from the balance is labelled `"trade_balance_residual"`; an
unsupported working zero is labelled `"trade_default_zero"`. Rows
sourced from `"FAOSTAT_prod"` are `NA` today because
[`build_primary_production()`](https://eduaguilera.github.io/whep/reference/build_primary_production.md)
does not carry the flag out of the production pin.

Both formats retain a `residue_feed_kgdm` attribute with the crop-mix
dry-matter content behind their residue feed, including the selected
historical back-cast. The feed allocator uses this provenance; formats
such as CSV that discard attributes cannot preserve it. Custom balances
without it retain the residue reader and warn on uncovered feed rows.

## Examples

``` r
build_commodity_balances(example = TRUE)
#> # A tibble: 10 × 11
#>     year area_code polity_area_code reporting_polity_code reporting_polity_name 
#>    <dbl>     <dbl>            <int> <chr>                 <chr>                 
#>  1  2010       120              120 LAO-1954-2025         Laos                  
#>  2  1981       222              222 TUN-1881-2025         Tunisia               
#>  3  1906       203              203 ESP-1800-2025         Spain                 
#>  4  1899       175              175 GNB-1886-1974         Guinea-Bissau (1886-1…
#>  5  2018        48               48 CRI-1800-2025         Costa Rica            
#>  6  1871        10               10 AUS-1901-2025         Australia             
#>  7  1938       226              226 UGA-1926-1962         Uganda (1926-1962)    
#>  8  1924        11               11 AUT-1919-2025         Austria               
#>  9  1928        96               96 HKG-1898-2025         Hong Kong (1898-2025) 
#> 10  1879       236              236 VEN-1830-2025         Venezuela             
#> # ℹ 6 more variables: reporting_polity_has_geometry <lgl>, item_cbs_code <dbl>,
#> #   element <chr>, value <dbl>, source <chr>, fao_flag <chr>
```
