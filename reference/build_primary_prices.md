# Build primary item prices

Compute prices for primary production items. Export trade prices are
preferred; when unavailable, production value prices (gross production
value divided by quantity) are used as fallback. Gaps are filled via
linear interpolation.

## Usage

``` r
build_primary_prices(
  primary_prod,
  value_of_production = NULL,
  trade_prices = NULL,
  example = FALSE,
  imputation_method = c("legacy", "monotone_cubic", "kalman_llt", "ssm_peer"),
  max_gap = Inf,
  max_jump = Inf,
  breaks = NULL,
  include_uncertainty = FALSE
)
```

## Arguments

- primary_prod:

  A tibble of primary production, as returned by
  [`build_primary_production()`](https://eduaguilera.github.io/whep/reference/build_primary_production.md)
  or
  [`get_primary_production()`](https://eduaguilera.github.io/whep/reference/get_primary_production.md).

- value_of_production:

  A data frame with FAOSTAT Value of Production data. Must contain
  columns `Item.Code` (or `item_code_prod`), `Element`, `Unit`, `Year`,
  `Value`, `Area.Code` (or `area_code`). If `NULL`, only trade prices
  are used.

- trade_prices:

  A tibble as returned by
  [`build_trade_prices()`](https://eduaguilera.github.io/whep/reference/build_trade_prices.md).
  If `NULL`, it is computed internally.

- example:

  Logical. If `TRUE`, return a small example tibble. Default `FALSE`.

- imputation_method:

  Character scalar selecting the price gap-filling method. One of
  `"legacy"` (default; linear interpolation and flat edge carry via
  [`fill_linear()`](https://eduaguilera.github.io/whep/reference/fill_linear.md),
  bitwise identical to prior releases), `"monotone_cubic"` (Hyman
  monotone cubic Hermite interpolation), `"kalman_llt"` (log-space local
  linear trend Kalman smoother), or `"ssm_peer"` (commodity-group
  peer-drift state-space model via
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

  Logical scalar. If `FALSE` (default), return the standard 3-column
  schema. If `TRUE`, append Policy 8 metadata columns
  (`imputation_status`, `value_sd_log`, `value_lower`, `value_upper`).

## Value

A tibble with columns:

- `year`: Integer year.

- `item_prod_code`: Production item code (character).

- `price`: Price in KDollars per tonne.

- When `include_uncertainty = TRUE`: `imputation_status`,
  `value_sd_log`, `value_lower`, and `value_upper`.

## Examples

``` r
build_primary_prices(example = TRUE)
#> # A tibble: 10 × 3
#>     year item_prod_code price
#>    <int> <chr>          <dbl>
#>  1  2010 15             0.292
#>  2  2015 15             0.21 
#>  3  2010 56             0.255
#>  4  2015 56             0.185
#>  5  2010 236            0.41 
#>  6  2015 236            0.347
#>  7  2010 31             0.395
#>  8  2015 31             0.422
#>  9  2018 406            0.33 
#> 10  2018 486            0.18 
```
