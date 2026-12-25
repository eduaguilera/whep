# Diagnose cereal milling bran hidden in CBS food

Compares WHEP cereal `food` and `processing` tonnage, existing `Brans`
(`2111`) production and feed, implied milling bran from non-rice cereals
and paddy-derived rice bran, and optional FAOSTAT item `2600` (`Brans`)
balances per polity and year (`whep#1547`).

Non-rice cereals follow the FAO food-balance convention (FAO 2001, *Food
Balance Sheets: A Handbook*, ch. IV.1,
<https://www.fao.org/4/x9892e/x9892e04.htm>) and keep bran inside cereal
`food` in grain equivalent. `Rice and products` (`2807`) is stored on a
milled-rice basis (`.rice_milled_extraction_rate()`, `0.67` of paddy),
so implied paddy equivalent is `rice_milled_food / 0.67` and implied
rice bran is `rice_paddy_food_eq * bran_fraction`.

Default per-cereal bran extraction rates come from
`whep_coef_table("cereal_bran_rates")`, transcribed from FAO (2000),
*Technical Conversion Factors for Agricultural Commodities* (Provisional
issue), ESSB Commodity Trees No. 1 to 8 (pp. 722 to 729;
<https://www.fao.org/fileadmin/templates/ess/documents/methodology/tcf.pdf>):
Wheat `0.18` (Tree No. 1, p. 722), Rice `0.08` of paddy (Tree No. 2, p.
723), Barley `0.19` (Tree No. 3, p. 724), Maize `0.11` (Tree No. 4, p.
725), Rye `0.17` (Tree No. 5, p. 726), Oats `0.20` (Tree No. 6, p. 727),
Millet `0.10` (Tree No. 7, p. 728), and Sorghum `0.08` (Tree No. 8, p.
729). `Cereals, Other` (`2520`) has no composite world average in FAO
TCF (Trees No. 9 to 13, pp. 730 to 734) and is left `NA` by default so
no composite rate is assumed; its tonnage is reported in
`unrated_cereal_food`.

Non-mutating diagnostic; alters no published balance-sheet value.

## Usage

``` r
diagnose_cereal_bran(cbs, faostat_brans = NULL, bran_rates = NULL)
```

## Arguments

- cbs:

  Data frame, tibble, or `data.table` in WHEP long CBS format with
  columns `year`, `item_cbs_code`, `element`, `value`, and a territorial
  key (`polity_code`, `reporting_polity_code`, or legacy `area_code`
  resolved year-aware at Boundary 1).

- faostat_brans:

  Optional data frame carrying FAOSTAT item `2600` (`Brans`) rows in
  either WHEP normalized long format (`year`, `polity_code`/`area_code`,
  `element`, `value`, optional `item_cbs_code`) or raw
  `faostat-cbs-old-crops` layout (`Year`, `Area Code`, `Item Code`,
  `Element`, `Value`, optional `Unit`). Defaults to `NULL`.

- bran_rates:

  Optional data frame overriding `whep_coef_table("cereal_bran_rates")`.
  Must carry `item_cbs_code` and `bran_fraction` (values in `[0, 1]` or
  `NA`); optional `cbs_mass_basis` (`"grain"` or `"milled_rice"`,
  defaulting `2807` to `"milled_rice"` and all other codes to
  `"grain"`).

## Value

A tibble ordered by `(year, polity_code)` with columns:

- `year`: integer calendar year.

- `polity_code`: year-aware reporting polity code.

- `cereal_food`: total non-rice grain-basis cereal `food`.

- `rated_cereal_food`: non-rice cereal `food` with a non-missing
  `bran_fraction`.

- `unrated_cereal_food`: non-rice cereal `food` with `NA`
  `bran_fraction` (by default `Cereals, Other`, `2520`).

- `cereal_processing`: total `processing` across all cereals.

- `rice_milled_food`: `Rice and products` (`2807`) `food` (milled
  basis).

- `rice_paddy_food_eq`: paddy equivalent of milled rice `food`
  (`rice_milled_food / 0.67`).

- `existing_brans_prod`: existing WHEP `Brans` (`2111`) `production`.

- `existing_brans_feed`: existing WHEP `Brans` (`2111`) `feed`.

- `implied_non_rice_bran`: implied milling bran from non-rice cereal
  `food`.

- `implied_rice_bran`: implied paddy-derived rice bran.

- `implied_total_bran`: `implied_non_rice_bran + implied_rice_bran`.

- `total_bran_with_existing`:
  `existing_brans_prod + implied_total_bran`.

- `faostat_bran_prod`: FAOSTAT `2600` `production` (`NA` when absent).

- `faostat_bran_feed`: FAOSTAT `2600` `feed` (`NA` when absent).

- `faostat_bran_food`: FAOSTAT `2600` `food` (`NA` when absent).

- `faostat_bran_gap`: `implied_total_bran - faostat_bran_prod`.

- `implied_vs_faostat_ratio`: `implied_total_bran / faostat_bran_prod`.

Carries two attributes: `global_summary` (per-year global totals with
`n_polities` and `n_faostat_polities`) and `by_cereal` (per-year and
per-cereal breakdown).

## Examples

``` r
cbs_ex <- tibble::tribble(
  ~year, ~polity_code,    ~item_cbs_code, ~element,     ~value,
  2010L, "ESP-1800-2025", 2511L,          "food",       1000,
  2010L, "ESP-1800-2025", 2511L,          "processing",   50,
  2010L, "ESP-1800-2025", 2807L,          "food",        670,
  2010L, "ESP-1800-2025", 2111L,          "production",   10,
  2010L, "ESP-1800-2025", 2111L,          "feed",         10
)
diag <- diagnose_cereal_bran(cbs_ex)
diag[, c("polity_code", "implied_non_rice_bran", "implied_rice_bran")]
#> # A tibble: 1 × 3
#>   polity_code   implied_non_rice_bran implied_rice_bran
#>   <chr>                         <dbl>             <dbl>
#> 1 ESP-1800-2025                   180                80
```
