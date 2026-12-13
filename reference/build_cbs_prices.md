# Build CBS item prices

Compute prices for all commodity balance sheet items, including
processed products and crop residues. Prices are derived from trade
data, with special handling for items without direct trade prices (palm
kernels, soy hulls, brans, etc.). Crop residue prices are estimated as a
fraction of the product price: only primary crops and grassland bear
residues, routed to straw (cereals and pulses), firewood (woody crops)
or other crop residues. Crops whose herbaceous/woody habit is unknown
take the herbaceous default and are reported in a warning.

## Usage

``` r
build_cbs_prices(
  cbs,
  trade_prices = NULL,
  residue_price_factor = 0.1,
  example = FALSE,
  imputation_method = c("legacy", "monotone_cubic", "kalman_llt", "ssm_peer"),
  max_gap = Inf,
  max_jump = Inf,
  breaks = NULL,
  include_uncertainty = FALSE
)
```

## Arguments

- cbs:

  A tibble of commodity balance sheets, as returned by
  [`build_commodity_balances()`](https://eduaguilera.github.io/whep/reference/build_commodity_balances.md)
  or
  [`get_wide_cbs()`](https://eduaguilera.github.io/whep/reference/get_wide_cbs.md).

- trade_prices:

  A tibble as returned by
  [`build_trade_prices()`](https://eduaguilera.github.io/whep/reference/build_trade_prices.md).
  If `NULL`, it is computed internally.

- residue_price_factor:

  Numeric. Relative price of crop residues compared to the product.
  Default `0.1`.

- example:

  Logical. If `TRUE`, return a small example tibble. Default `FALSE`.

- imputation_method:

  Character scalar selecting the price gap-filling method for both
  palm-kernel ratio back-filling and final CBS price interpolation. One
  of `"legacy"` (default;
  [`fill_linear()`](https://eduaguilera.github.io/whep/reference/fill_linear.md),
  bitwise identical to prior releases), `"monotone_cubic"`,
  `"kalman_llt"`, or `"ssm_peer"` (commodity-group peer-drift
  state-space model via
  [`impute_whep_panel()`](https://eduaguilera.github.io/whep/reference/impute_whep_panel.md)).
  Raw observed prices are never modified (Policy 8).

- max_gap:

  Numeric scalar maximum calendar-year interior gap or extrapolation
  distance allowed to be filled. Default `Inf` (unbounded).

- max_jump:

  Numeric scalar (`>= 1` or `Inf`) maximum allowed multiplicative ratio
  between bracketing anchors of an interior gap. Default `Inf`
  (unbounded).

- breaks:

  Optional numeric vector of finite regime boundary years across which
  interpolation and carry-forward/backward do not bridge. Default
  `NULL`.

- include_uncertainty:

  Logical scalar. If `FALSE` (default), return the standard 4-column
  schema. If `TRUE`, append Policy 8 metadata columns
  (`imputation_status`, `value_sd_log`, `value_lower`, `value_upper`).

## Value

A tibble with columns:

- `year`: Integer year.

- `element`: `"import"` or `"export"`.

- `item_cbs_code`: Numeric CBS item code.

- `price`: Price in KDollars per tonne.

- When `include_uncertainty = TRUE`: `imputation_status`,
  `value_sd_log`, `value_lower`, and `value_upper`.

## Examples

``` r
build_cbs_prices(example = TRUE)
#> # A tibble: 10 × 4
#>     year element item_cbs_code price
#>    <int> <chr>           <int> <dbl>
#>  1  2010 export           2511 0.292
#>  2  2010 import           2511 0.295
#>  3  2015 export           2807 0.422
#>  4  2015 import           2807 0.426
#>  5  2010 export           2536 0.255
#>  6  2010 import           2536 0.25 
#>  7  2018 export           2555 0.347
#>  8  2018 import           2555 0.344
#>  9  2015 export           2105 0.029
#> 10  2015 import           2105 0.03 
```
