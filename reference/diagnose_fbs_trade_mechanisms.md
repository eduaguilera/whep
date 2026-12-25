# Diagnose mechanisms behind FBS global trade imbalances

Decomposes global import/export imbalances in a Food Balance Sheet table
(`fbs_new`) across constituent product-level trade classes (fresh versus
processed, starch, or derived forms), year-aware reporting polities
(`polity_code`), and balance-sheet destination elements (`food`, `feed`,
`processing`, and `other_uses`). Optionally compares overlap-year seams
and missing-polity dropouts against an earlier vintage (`fbs_old`) and
fits level and within-polity first-difference pass-through factors
against product-level trade (`trade_totals`). Non-mutating diagnostic;
alters no published balance-sheet value.

## Usage

``` r
diagnose_fbs_trade_mechanisms(
  fbs_new,
  fbs_old = NULL,
  trade_totals = NULL,
  trade_map = NULL,
  options = list()
)
```

## Arguments

- fbs_new:

  Data frame or tibble of new-vintage FBS rows with columns `year`,
  `item_cbs_code`, `element`, `value`, and `polity_code` (or
  `reporting_polity_code`). Optional `item_cbs` and `unit` columns are
  carried and checked.

- fbs_old:

  Optional earlier-vintage FBS table with the same required columns as
  `fbs_new`. Used to measure overlap-year seam jumps and missing-polity
  dropouts.

- trade_totals:

  Optional product-level trade table with columns `year`,
  `item_trade_code`, `element` (`"import"` or `"export"`), `value`, and
  `polity_code` (or `reporting_polity_code`).

- trade_map:

  Optional crosswalk mapping `item_trade_code` to `item_cbs_code` and
  `trade_class` (for example `"fresh"`, `"processed"`, or
  `"starch_derived"`). Defaults to a table derived from
  [cbs_trade_codes](https://eduaguilera.github.io/whep/reference/cbs_trade_codes.md)
  and
  [items_full](https://eduaguilera.github.io/whep/reference/items_full.md)
  when `trade_totals` is supplied.

- options:

  Optional named list of diagnostic thresholds and filters: `items`
  (integer vector of `item_cbs_code`, default `NULL` for all),
  `overlap_years` (integer vector, default `2010:2013`), `ratio_bounds`
  (numeric length-2 band, default `c(0.85, 1.15)`), `excess_threshold`
  (non-negative scalar in table units, default `1e6`), `spike_share`
  (single-polity share threshold in `(0, 1]`, default `0.50`),
  `non_food_share` (non-food destination share threshold in `(0, 1]`,
  default `0.50`), and `factor_ratio` (import/export factor asymmetry
  threshold `> 1`, default `1.35`).

## Value

Named list of four tibbles:

- `summary`: one row per `item_cbs_code` with global trade imbalance,
  seam comparisons, raw trade closure, trade-class conversion factors,
  polity concentration, missing-polity gaps, destination shares, and a
  `mechanism` label (`"balanced"`, `"export_excess"`,
  `"single_country_spike"`, `"import_excess_non_food"`,
  `"import_excess_fresh_asymmetry"`, `"processed_import_inflation"`, or
  `"import_excess_unclassified"`).

- `polities`: one row per `(item_cbs_code, year, polity_code)` carrying
  new/old/raw trade, destination elements, `non_food_share`, and
  `in_fbs_new`.

- `trade_classes`: one row per `(item_cbs_code, trade_class)` with raw
  closure and level / first-difference pass-through factors.

- `destinies`: one row per `(item_cbs_code, element)` across `food`,
  `feed`, `processing`, and `other_uses` with global and
  importer-weighted shares.

## Examples

``` r
fbs <- tibble::tribble(
  ~year, ~polity_code,    ~item_cbs_code, ~element,     ~value,
  2010L, "AAA-1900-2025", 2532L,          "import",     5e6,
  2010L, "AAA-1900-2025", 2532L,          "other_uses", 5e6,
  2010L, "BBB-1900-2025", 2532L,          "export",     2e6,
  2010L, "BBB-1900-2025", 2532L,          "food",       2e6,
  2010L, "AAA-1900-2025", 2518L,          "import",     1e6,
  2010L, "BBB-1900-2025", 2518L,          "export",     3e6
)
res <- diagnose_fbs_trade_mechanisms(fbs)
res$summary[, c("item_cbs_code", "pooled_ratio", "mechanism")]
#> # A tibble: 2 × 3
#>   item_cbs_code pooled_ratio mechanism           
#>           <int>        <dbl> <chr>               
#> 1          2532        2.5   single_country_spike
#> 2          2518        0.333 export_excess       
```
