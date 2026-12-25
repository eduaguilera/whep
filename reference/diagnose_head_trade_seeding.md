# Diagnose head-denominated bilateral trade seeding

Audits how bilateral trade `(year, item_cbs_code)` groups behave under
the three seed-unit policies of
[`get_bilateral_trade()`](https://eduaguilera.github.io/whep/reference/get_bilateral_trade.md)
(`"tonnes"`, `"match_single_unit"`, and `"target"`), quantifying
live-animal group drops, single-unit head recoveries, dual-unit
seed-to-margin mismatches, zero mixed-unit contamination,
export-weighted partner-share total-variation distance (TVD), and exact
column-share scale invariance under `.col_normalize()` and
`.item_trade_shares()` (`whep#1031`).

In the multi-regional input-output model
([`build_io_model()`](https://eduaguilera.github.io/whep/reference/build_io_model.md)),
every commodity trade matrix is converted to dimensionless column shares
by `.item_trade_shares()` via `.col_normalize()` after placing domestic
own-use on the diagonal. Any positive constant live weight `w` applied
uniformly to a head-denominated matrix and its head-denominated domestic
own-use cancels algebraically out of `.col_normalize()`, so a
homogeneous head-count seed balanced onto head-count margins requires no
live-weight conversion factor. Conversely, when a head-only group loses
every seed cell under `"tonnes"`, `.item_trade_shares()` falls back to
the identity matrix and attributes 100 percent of domestic supply to
domestic production.

This diagnostic is non-mutating and leaves every default in
[`get_bilateral_trade()`](https://eduaguilera.github.io/whep/reference/get_bilateral_trade.md)
and
[`build_io_model()`](https://eduaguilera.github.io/whep/reference/build_io_model.md)
unchanged.

## Usage

``` r
diagnose_head_trade_seeding(
  btd,
  cbs = NULL,
  live_animal_codes = NULL,
  scale_factor = 0.45,
  compute_matrices = !is.null(cbs)
)
```

## Arguments

- btd:

  Data frame or tibble of bilateral trade flows, in either the
  [`build_detailed_trade()`](https://eduaguilera.github.io/whep/reference/build_detailed_trade.md)
  / `bilateral_trade` pin schema (`year`, `polity_code` or
  `reporting_polity_code` or `area_code`, `partner_polity_code` or
  `area_code_partner`, `element`, `item_cbs_code`, `unit`, `value`) or
  the cleaned 6-column schema (`year`, `from_code`, `to_code`,
  `item_cbs_code`, `unit`, `value`). Unit labels `"Head"` and
  `"1000 Head"` are normalized to `"heads"` (multiplying `"1000 Head"`
  values by 1,000); monetary value rows (`"1000 USD"`, `"1000 US$"`) are
  dropped before classification.

- cbs:

  Optional wide CBS tibble with columns `year`, `item_cbs_code`,
  `polity_code`, `unit`, `export`, and `import` (and optionally
  `production` and `stock_withdrawal` for domestic own-use and IO
  import-share checks). Validated with `.abort_if_units_mixed()`.

- live_animal_codes:

  Optional integer vector of live-animal `item_cbs_code` values used to
  report live-animal-scoped totals alongside whole-table totals.
  Defaults to `.live_animal_cbs_codes()`.

- scale_factor:

  Positive finite numeric scalar (default `0.45`, representing a
  constant live weight in tonnes per head) used to verify exact
  column-share invariance under `.col_normalize()` and
  `.item_trade_shares()`.

- compute_matrices:

  Logical scalar. When `TRUE` (default whenever `cbs` is supplied),
  balances the CBS-anchored groups under all three seed policies to
  compute partner-share TVD, IO identity-fallback exposure, and
  `scale_invariance_max_diff`. Set `FALSE` for a lightweight census on
  large tables without running IPF.

## Value

Named list of four tibbles:

- `groups`: One row per `(year, item_cbs_code)` with unit regime,
  live-animal and CBS anchoring flags, observed cell counts and totals
  in tonnes and heads, seeding status and `seed_unit` under `"tonnes"`,
  `"match_single_unit"`, and `"target"`, recovery and mismatch flags,
  and `mixed_unit_contamination`.

- `by_item`: Per-`item_cbs_code` rollup of group regimes, year ranges,
  recovered groups, observed bilateral cells and head counts recovered,
  and dual-unit mismatches.

- `matrix_checks`: One row per evaluated `(year, item_cbs_code)` when
  `compute_matrices = TRUE` (0-row typed tibble otherwise), with matrix
  presence and `seed_unit` across policies, IO identity-fallback flags
  and lost import shares, export-weighted partner-share TVDs,
  `scale_invariance_max_diff`, and `mixed_unit_contamination`.

- `summary`: One-row overall summary of group counts, recovered cells
  and head counts (whole table and live-animal-scoped), seed-to-margin
  mismatches, `n_mixed_unit_contaminations`, IO identity fallbacks, and
  `max_scale_invariance_diff`.

## Examples

``` r
btd <- tibble::tribble(
  ~year, ~item_cbs_code, ~from_code,      ~to_code,        ~unit,    ~value,
  2010L, 2511L,          "DEU-1990-2025", "ESP-1800-2025", "tonnes", 100,
  2010L, 1049L,          "DEU-1990-2025", "ESP-1800-2025", "heads",  50000
)
cbs <- tibble::tribble(
  ~year, ~item_cbs_code, ~polity_code,    ~unit,    ~production, ~export, ~import,
  2010L, 2511L,          "DEU-1990-2025", "tonnes", 500,         100,     0,
  2010L, 2511L,          "ESP-1800-2025", "tonnes", 400,         0,       100,
  2010L, 1049L,          "DEU-1990-2025", "heads",  200000,      50000,   0,
  2010L, 1049L,          "ESP-1800-2025", "heads",  150000,      0,       50000
)
diag <- diagnose_head_trade_seeding(btd, cbs)
diag$summary[, c(
  "n_groups_dropped_tonnes",
  "n_groups_recovered_single_unit",
  "n_mixed_unit_contaminations",
  "max_scale_invariance_diff"
)]
#> # A tibble: 1 × 4
#>   n_groups_dropped_tonnes n_groups_recovered_single_unit n_mixed_unit_contamin…¹
#>                     <int>                          <int>                   <int>
#> 1                       1                              1                       0
#> # ℹ abbreviated name: ¹​n_mixed_unit_contaminations
#> # ℹ 1 more variable: max_scale_invariance_diff <dbl>
```
