# Diagnose product-weight versus live-weight FishStat trade

Compares net product-weight FishStat trade (`product_trade`, such as
`Q_tpw` observations from the legacy `fishstat-trade` pin or a
classified raw candidate) against a live-weight equivalent trade
reference (`live_trade`, such as `Q_tlw` or FAOSTAT Food Balance Sheet
fish trade) on matched `(year, polity_code, item_cbs_code, element)`
keys.

In FAO FishStat (`FI_Trade_2025.1.0`, `FSJ_UNIT.csv`), `Q_tpw` is
reported in tonnes of net product weight whereas `Q_tlw` and FAOSTAT
Fisheries Food Balance Sheets report tonnes of live-weight equivalent
(see the FAO SWS Fisheries SUA/FBS standardization methodology;
Taglioni, 2020). Because both quantities carry mass units (`"tonnes"` or
`"1000 t"`), a mass-only unit filter cannot detect a weight-basis
mismatch.

All live-to-product ratios and implied live-weight understatements are
computed empirically from the supplied tables. No conversion factor or
universal multiplier is assumed or applied, and no default WHEP pipeline
output is changed (`whep#1617`).

## Usage

``` r
diagnose_fishstat_weight_basis(
  product_trade,
  live_trade,
  basis_policy = c("flag", "abort"),
  years = NULL,
  items = NULL,
  ratio_bounds = c(0.95, 1.05)
)
```

## Arguments

- product_trade:

  Data frame or tibble of product-weight FishStat trade rows. Accepts
  either canonical WHEP columns (`year`, `polity_code` or
  `reporting_polity_code`, `item_cbs_code`, `element`, `value`, plus
  optional `unit`, `weight_basis`, `unit_basis`, `source_measure`,
  `coverage_status`, `classification_status`) or FishStat candidate
  Title Case columns (`Year`, `Polity Code`, `Item Code`, `Element`,
  `Value`, plus optional `Unit`, `Weight Basis`, `Source Measure`,
  `Coverage Status`, `Classification Status`). When `coverage_status` or
  `classification_status` is present, only `"adopted"` and
  `"classified"` rows enter the comparison; withheld row counts are
  recorded in `summary`.

- live_trade:

  Data frame or tibble of live-weight equivalent trade rows using the
  same column conventions as `product_trade`. Mass units in `"tonnes"`,
  `"1000 t"` / `"1000 tonnes"` / `"kt"`, or `"kg"` are scaled to tonnes;
  non-mass units abort. Non-trade balance elements (such as
  `"production"` or `"food"`) are ignored so full FBS tables can be
  passed directly.

- basis_policy:

  Character scalar controlling how declared or unverified weight-basis
  mismatches are handled. One of `"flag"` (default, returns the full
  diagnostic with explicit mismatch flags) or `"abort"` (aborts with
  class `whep_fishstat_weight_basis_mismatch` whenever weight bases
  disagree, mix within an input, or cannot be verified from metadata).

- years:

  Optional integer vector of calendar years to compare. When `NULL`
  (default), compares the overlapping years present in both
  `product_trade` and `live_trade`.

- items:

  Optional integer vector of `item_cbs_code` values to filter both
  tables to (for example `2761:2782` for CBS fish items). When `NULL`
  (default), compares all items present in the selected years.

- ratio_bounds:

  Numeric length-2 vector `c(lower, upper)` with `0 < lower < upper`
  defining the parity band around `1.0` for empirical
  `live_to_product_ratio`. Matched ratios outside `[lower, upper]` set
  `flag_unstandardized_ratio = TRUE`. Default `c(0.95, 1.05)`.

## Value

A named list of six tibbles (each preserving restricted-input provenance
from `product_trade` and `live_trade` via
[`whep_carry_access()`](https://eduaguilera.github.io/whep/reference/whep_carry_access.md)):

- `basis_check`: One-row audit of raw mass units, declared weight bases,
  source measures, `basis_status`, `basis_mismatch`, `basis_unverified`,
  and `equal_unit_different_basis`.

- `cells`: One row per `(year, polity_code, item_cbs_code, element)`
  with `item_cbs_name`, `product_weight_t`, `live_weight_t`,
  `cell_status`, `live_to_product_ratio`, `implied_understatement_t`,
  `implied_understatement_share`, `flag_unstandardized_ratio`, and
  `exposed_trade_fill`.

- `by_item`: Per-`(item_cbs_code, element)` summary of matched and
  all-cell totals, pooled and quantile empirical ratios
  (`median_cell_ratio`, `p25_cell_ratio`, `p75_cell_ratio`), share of
  cells with live weight exceeding product weight, implied
  understatement, and exposed trade-fill tonnage.

- `by_polity`: Per-`polity_code` summary over the comparison year window
  reporting both matched-cell totals and all-item pooled totals
  (canceling cross-item classification swaps across fish items), implied
  understatement, and exposed trade-fill tonnage.

- `by_year`: Annual global rollup of matched and all-cell product-weight
  versus live-weight tonnage, pooled ratio, understatement, and exposed
  trade-fill tonnage.

- `summary`: One-row headline summary of overlap counts, empirical ratio
  distribution, global understatement, exposed trade-fill exposure,
  withheld candidate counts, and basis-check flags.

## References

Taglioni, C. (2020). *Migration of Fishery SUA and FBS compilation into
the SWS* (section "Standardization to FBS"). Food and Agriculture
Organization of the United Nations (FAO), ESSD Methodological Innovation
Team (formerly hosted on FAO `SWS-Methodology` GitHub Pages; now
retired).

## Examples

``` r
prod_tbl <- tibble::tribble(
  ~year, ~polity_code,    ~item_cbs_code, ~element, ~value,  ~unit,    ~weight_basis,
  2017L, "PER-1942-2025", 2763L,          "export", 95380,   "tonnes", "net_product_weight",
  2017L, "PER-1942-2025", 2764L,          "export", 1253750, "tonnes", "net_product_weight",
  2017L, "PER-1942-2025", 2765L,          "export", 36420,   "tonnes", "net_product_weight",
  2017L, "PER-1942-2025", 2766L,          "export", 176062,  "tonnes", "net_product_weight"
)
live_tbl <- tibble::tribble(
  ~year, ~polity_code,    ~item_cbs_code, ~element, ~value, ~unit,    ~weight_basis,
  2017L, "PER-1942-2025", 2763L,          "export", 4532,   "1000 t", "live_weight_equivalent",
  2017L, "PER-1942-2025", 2764L,          "export", 0,      "1000 t", "live_weight_equivalent",
  2017L, "PER-1942-2025", 2765L,          "export", 39,     "1000 t", "live_weight_equivalent",
  2017L, "PER-1942-2025", 2766L,          "export", 284,    "1000 t", "live_weight_equivalent"
)
diag <- diagnose_fishstat_weight_basis(prod_tbl, live_tbl)
diag$basis_check[, c("basis_status", "basis_mismatch", "both_mass_units")]
#> # A tibble: 1 × 3
#>   basis_status      basis_mismatch both_mass_units
#>   <chr>             <lgl>          <lgl>          
#> 1 mismatch_declared TRUE           TRUE           
diag$summary[, c("pooled_ratio_both", "pooled_ratio_all", "exposed_fill_t")]
#> # A tibble: 1 × 3
#>   pooled_ratio_both pooled_ratio_all exposed_fill_t
#>               <dbl>            <dbl>          <dbl>
#> 1              15.8             3.11        1253750
```
