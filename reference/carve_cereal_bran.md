# Carve cereal milling bran from CBS food into Brans feed

Opt-in mass-conserving sensitivity transformation that separates cereal
milling bran out of non-rice cereal `food` into `Brans` (`2111`)
`production`, `domestic_supply`, and `feed`, and optionally adds
paddy-derived rice bran (`whep#1547`).

The default `method = "none"` leaves every balance-sheet row and value
unchanged per standing Policy 18 (FAO food-balance convention; FAO 2001,
*Food Balance Sheets: A Handbook*, ch. IV.1,
<https://www.fao.org/4/x9892e/x9892e04.htm>) and stamps
`method_cereal_bran = "none"`.

Under `method = "milling_rates"`:

- For each non-rice cereal (`cbs_mass_basis == "grain"`) with positive
  `food` and a non-missing `bran_fraction`,
  `bran = food * bran_fraction` is subtracted from that cereal's `food`
  row and added to its `processing` row so cereal supply-use balance
  (`domestic_supply == sum(uses)`) and grain-equivalent mass
  (`sum(cereal_food_before) == sum(cereal_food_after) + sum(bran)`) hold
  to machine precision.

- When `include_rice_bran = TRUE` (default), milled-basis rice (`2807`,
  `cbs_mass_basis == "milled_rice"`) adds
  `(rice_food / .rice_milled_extraction_rate()) * bran_fraction`
  directly to `Brans` (`2111`) without subtracting from milled rice
  `food`, because rice in WHEP is already stored net of bran and hulls
  (`0.67` of paddy).

- Total carved non-rice bran plus optional rice bran is added to `Brans`
  (`2111`) `production`, `domestic_supply`, and `feed`, preserving
  supply-use balance for `Brans` (`2111`).

Default per-cereal bran fractions come from
`whep_coef_table("cereal_bran_rates")` (FAO 2000, *Technical Conversion
Factors for Agricultural Commodities*, ESSB Commodity Trees No. 1 to 8,
pp. 722 to 729;
<https://www.fao.org/fileadmin/templates/ess/documents/methodology/tcf.pdf>).
Calling `method = "milling_rates"` on a CBS already stamped
`method_cereal_bran == "milling_rates"` aborts to prevent
double-carving.

## Usage

``` r
carve_cereal_bran(
  cbs,
  method = c("none", "milling_rates"),
  bran_rates = NULL,
  include_rice_bran = TRUE
)
```

## Arguments

- cbs:

  Data frame, tibble, or `data.table` in WHEP long CBS format with
  columns `year`, `item_cbs_code`, `element`, `value`, and a territorial
  key (`polity_code`, `reporting_polity_code`, or legacy `area_code`).

- method:

  Character scalar: `"none"` (default, leaves all CBS values unchanged
  per Policy 18) or `"milling_rates"` (carves milling bran using
  `bran_rates`).

- bran_rates:

  Optional data frame overriding `whep_coef_table("cereal_bran_rates")`.
  See
  [`diagnose_cereal_bran()`](https://eduaguilera.github.io/whep/reference/diagnose_cereal_bran.md).

- include_rice_bran:

  Logical scalar. When `TRUE` (default), adds paddy-derived rice bran
  for `Rice and products` (`2807`) to `Brans` (`2111`) without reducing
  milled rice `food`. When `FALSE`, carves non-rice cereals only.

## Value

A tibble in the same long CBS schema as `cbs` with provenance column
`method_cereal_bran` (`"none"` or `"milling_rates"`). Under
`method = "none"`, all input rows and values are returned unchanged.

## Examples

``` r
cbs_ex <- tibble::tribble(
  ~year, ~polity_code,    ~item_cbs_code, ~element,          ~value,
  2010L, "ESP-1800-2025", 2511L,          "production",       1000,
  2010L, "ESP-1800-2025", 2511L,          "domestic_supply",  1000,
  2010L, "ESP-1800-2025", 2511L,          "food",             1000,
  2010L, "ESP-1800-2025", 2807L,          "production",        670,
  2010L, "ESP-1800-2025", 2807L,          "domestic_supply",   670,
  2010L, "ESP-1800-2025", 2807L,          "food",              670
)
carved <- carve_cereal_bran(cbs_ex, method = "milling_rates")
carved[carved$item_cbs_code == 2111L, ]
#> # A tibble: 3 × 7
#>    year polity_code   item_cbs_code element     value .ic_int method_cereal_bran
#>   <int> <chr>                 <int> <chr>       <dbl>   <int> <chr>             
#> 1  2010 ESP-1800-2025          2111 production    260      NA milling_rates     
#> 2  2010 ESP-1800-2025          2111 domestic_s…   260      NA milling_rates     
#> 3  2010 ESP-1800-2025          2111 feed          260      NA milling_rates     
```
