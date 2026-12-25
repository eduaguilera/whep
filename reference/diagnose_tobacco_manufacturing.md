# Diagnose tobacco leaf-to-product double-counting

Quantifies per-polity-year double-counting between unmanufactured
tobacco leaf (`826`) `other_uses` and manufactured tobacco products
(`828` cigarettes, `829` cigars and cheroots, `831` other manufactured
tobacco) in a `faostat-cbs-new`-shaped table (`whep#1390`). Because
downstream manufactured production is excluded from CBS supply
(`whep#1276`), leaf entering a factory is booked as `826` `other_uses`
while the resulting products are exported or consumed again, forcing the
aggregated Tobacco balance to close through a phantom stock withdrawal.

In addition to polity-years reporting positive `828`/`829`/`831`
`production` (`source_mechanism = "reported_production"`), FAOSTAT often
omits manufactured `production` and balances net manufactured exports
with negative `residuals`
(`source_mechanism = "unreported_net_outflow"`). By default the returned
rows cover reported manufacturing only, while the `summary` attribute
always records both mechanisms.

The default `leaf_ratio = 1` (one tonne of leaf per tonne of
manufactured product) is assumed, unverified: FAO's Technical Conversion
Factors for Agricultural Commodities omit tobacco, USDA ERS Agricultural
Handbook No. 697 reports leaf processing factors by tobacco class rather
than a global product ratio, and FABIO's two conversion tables disagree
without citing sources. Non-mutating diagnostic; alters no published
balance-sheet value.

## Usage

``` r
diagnose_tobacco_manufacturing(
  cbs_new,
  leaf_ratio = 1,
  min_year = 2014L,
  include_unreported = FALSE
)
```

## Arguments

- cbs_new:

  Data frame, tibble, or `data.table` containing
  `faostat-cbs-new`-shaped rows with columns `year`, `item_cbs_code`,
  `element`, `value`, and either `polity_code` or
  `reporting_polity_code`. An optional `unit` column is checked for
  mixed units.

- leaf_ratio:

  Positive finite numeric scalar giving tonnes of unmanufactured leaf
  (`826`) assumed per tonne of manufactured tobacco (`828`/`829`/`831`).
  Defaults to `1` (assumed, unverified mass-for-mass ratio).

- min_year:

  Optional finite numeric scalar giving the first year to include.
  Defaults to `2014L`, matching the `year > 2013` span that
  `.get_fiber_tobacco()` reads from `faostat-cbs-new`. Pass `NULL` to
  include all years present in `cbs_new`.

- include_unreported:

  Logical scalar. When `FALSE` (default), return only polity-years with
  positive reported `828`/`829`/`831` `production`. When `TRUE`, also
  include polity-years with zero reported manufactured production but
  positive net manufactured outflow
  (`export + other_uses - import > 0`).

## Value

A tibble ordered by `(year, polity_code)` with columns:

- `year`: integer calendar year.

- `polity_code`: year-aware reporting polity code.

- `leaf_production`: unmanufactured leaf (`826`) production.

- `leaf_other_uses`: unmanufactured leaf (`826`) `other_uses` before
  deduction.

- `manuf_production`: reported manufactured tobacco (`828`/`829`/`831`)
  production.

- `manuf_net_outflow`: manufactured `export + other_uses - import`.

- `deducted_other_uses`: leaf `other_uses` deducted at `leaf_ratio`,
  capped at `max(leaf_other_uses, 0)`.

- `uncovered_manuf_production`: excess of
  `manuf_production * leaf_ratio` above `max(leaf_other_uses, 0)`.

- `net_leaf_other_uses_after`: remaining leaf `other_uses` after
  deduction, floored at zero.

- `implied_phantom_withdrawal`: supply shortfall booked as stock
  withdrawal before deduction once `828`/`829`/`831` production is
  excluded from supply (`uses - supply`, positive for a withdrawal).

- `phantom_withdrawal_after`: remaining shortfall after subtracting
  `deducted_other_uses`.

- `manuf_codes`: comma-separated sorted manufactured item codes with
  positive reported production (`""` when none).

- `source_mechanism`: `"reported_production"` or
  `"unreported_net_outflow"`.

Carries a `summary` attribute (`attr(x, "summary")`) listing counts and
totals for both the returned rows and unreported manufactured outflows.

## Examples

``` r
cbs_ex <- tibble::tribble(
  ~year, ~polity_code,    ~item_cbs_code, ~element,     ~value,
  2019L, "NLD-1830-2025", 826L,           "import",     94,
  2019L, "NLD-1830-2025", 826L,           "export",     28,
  2019L, "NLD-1830-2025", 826L,           "other_uses", 66,
  2019L, "NLD-1830-2025", 831L,           "production", 54,
  2019L, "NLD-1830-2025", 831L,           "import",     10,
  2019L, "NLD-1830-2025", 831L,           "export",     64,
  2019L, "UKR-2014-2025", 826L,           "production", 2,
  2019L, "UKR-2014-2025", 826L,           "import",     28,
  2019L, "UKR-2014-2025", 826L,           "other_uses", 30,
  2019L, "UKR-2014-2025", 828L,           "production", 55,
  2019L, "UKR-2014-2025", 828L,           "export",     26,
  2019L, "UKR-2014-2025", 828L,           "other_uses", 29
)
diag <- diagnose_tobacco_manufacturing(cbs_ex)
diag[, c("polity_code", "deducted_other_uses", "uncovered_manuf_production")]
#> # A tibble: 2 × 3
#>   polity_code   deducted_other_uses uncovered_manuf_production
#>   <chr>                       <dbl>                      <dbl>
#> 1 NLD-1830-2025                  54                          0
#> 2 UKR-2014-2025                  30                         25
```
