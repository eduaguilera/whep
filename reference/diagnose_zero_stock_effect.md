# Diagnose the effect of forcing zero stock variation in CBS

Quantifies how forcing `stock_variation = 0` alters apparent domestic
supply and interannual supply volatility in a commodity balance sheet
(`cbs`), without mutating any published balance-sheet value.

In WHEP commodity balance sheets, `stock_variation` follows the
`addition_positive` sign convention (closing minus opening stock,
matching `stock_addition - stock_withdrawal` in
[`get_wide_cbs()`](https://eduaguilera.github.io/whep/reference/get_wide_cbs.md)
and
[`check_supply_use_balance()`](https://eduaguilera.github.io/whep/reference/check_supply_use_balance.md)),
where `domestic_supply = production + import - export - stock_variation`
up to statistical `residuals` and `balance_discrepancy`. Setting
`stock_variation = 0` therefore yields counterfactual apparent supply
`domestic_supply_zero_stock = domestic_supply + stock_variation`. When
diagnosing raw FAOSTAT old balances (`faostat-fbs-old`,
`faostat-cbs-old-crops`, `faostat-cbs-old-animal`), set
`stock_convention = "withdrawal_positive"` (opening minus closing stock,
where
`domestic_supply = production + import - export + stock_variation`; FAO
2001, Food Balance Sheets Handbook, II.2); stock signs are negated to
canonical `addition_positive` before computing shifts.

Returns two complementary diagnostics:

1.  Level and shock shifts (`summary`, `by_group`, `by_item`,
    `by_polity`): share of rows with non-zero stock variation, gross
    stock additions and withdrawals, pooled relative shift
    `sum(abs(stock_variation)) / sum(domestic_supply)`, row-level mean,
    median, and 95th percentile absolute and relative shifts, and
    incidence of counterfactual negative supply or relative shifts above
    20%.

2.  Interannual volatility and production-shock pass-through
    (`volatility`): per `(polity_code, item_cbs_code)` consecutive-year
    first-difference SD, log-difference variance and SD, coefficient of
    variation, shock buffering ratio
    `buffer_ratio = sd(diff(ds_obs)) / sd(diff(ds_zero))` (values below
    1 show stocks buffer shocks; values above 1 show pro-cyclical or
    noisy stock accounting), and OLS production-shock pass-through
    slopes.

## Usage

``` r
diagnose_zero_stock_effect(
  cbs,
  years = 1961L:1980L,
  group_col = NULL,
  stock_convention = c("addition_positive", "withdrawal_positive"),
  items_full = whep::items_full
)
```

## Arguments

- cbs:

  Data frame or tibble in either wide CBS format (containing `year`,
  `item_cbs_code`, `domestic_supply`, and either `stock_variation` or
  both `stock_addition` and `stock_withdrawal`, plus optional
  `production`, `import`, `export`, and `unit`) or long CBS format
  (containing `year`, `item_cbs_code`, `element`, `value`, and optional
  `unit`). Must carry `polity_code`, `reporting_polity_code`, or
  `area_code`.

- years:

  Optional integer vector of years to retain, defaulting to
  `1961L:1980L` (the early FAOSTAT overlap window). Pass `NULL` to
  include all years present in `cbs`.

- group_col:

  Optional single column name used to group items in `by_group`.
  Defaults to `NULL`, which joins `Cat_1` from `items_full` on
  `item_cbs_code`. May name a column present in `cbs` or in `items_full`
  (for example `"comm_group"`).

- stock_convention:

  Sign convention of `stock_variation` in `cbs`: `"addition_positive"`
  (default, WHEP standard: positive builds stocks, negative withdraws
  from stocks) or `"withdrawal_positive"` (raw FAOSTAT old balances:
  positive withdraws from stocks). Ignored when wide `cbs` supplies
  unsigned `stock_addition` and `stock_withdrawal` columns without
  `stock_variation`.

- items_full:

  Item crosswalk table with `item_cbs_code`, `item_cbs`, and `Cat_1` (or
  `group_col`). Defaults to
  [items_full](https://eduaguilera.github.io/whep/reference/items_full.md).

## Value

Named list of five tibbles:

- `summary`: aggregate shift and volatility summary across filtered
  rows.

- `by_group`: shift and volatility summary per `item_group`.

- `by_item`: shift and volatility summary per `item_cbs_code`.

- `by_polity`: shift and volatility summary per `polity_code`.

- `volatility`: per `(polity_code, item_cbs_code)` interannual
  volatility, buffer ratios, and production-shock pass-through slopes.

## Examples

``` r
cbs_demo <- tibble::tribble(
  ~year, ~polity_code,    ~item_cbs_code, ~production, ~import, ~export,
  ~stock_variation, ~domestic_supply,
  1961L, "ESP-1800-2025", 2511L,          120,         0,       0,
  20,               100,
  1962L, "ESP-1800-2025", 2511L,          80,          0,       0,
  -20,              100,
  1963L, "ESP-1800-2025", 2511L,          115,         0,       0,
  15,               100,
  1964L, "ESP-1800-2025", 2511L,          85,          0,       0,
  -15,              100,
  1961L, "ESP-1800-2025", 2617L,          50,          0,       0,
  0,                50,
  1962L, "ESP-1800-2025", 2617L,          58,          0,       0,
  0,                58,
  1963L, "ESP-1800-2025", 2617L,          46,          0,       0,
  0,                46,
  1964L, "ESP-1800-2025", 2617L,          54,          0,       0,
  0,                54
)
res <- diagnose_zero_stock_effect(cbs_demo, years = 1961L:1964L)
res$by_group[, c("item_group", "pooled_rel_shift", "median_buffer_ratio")]
#> # A tibble: 2 × 3
#>   item_group pooled_rel_shift median_buffer_ratio
#>   <chr>                 <dbl>               <dbl>
#> 1 Cereals               0.175                   0
#> 2 Fruits                0                       1
```
