# Diagnose cross-unit drops in bilateral trade mirror deduplication

Audits how export-preference mirror deduplication in
`.clean_bilateral_trade()` behaves under
`dedup_unit_policy = "legacy_unitless"` (the default under Policy 18)
versus `dedup_unit_policy = "by_unit"` (`whep#2000`).

Under `"legacy_unitless"`, `.flow_direction_key()` keys mirror pairs on
`(from_code, to_code, year, item_cbs_code)` without `unit`. When an
exporter reports a directed live-animal flow in `heads` and the importer
reports the same directed flow in `tonnes` (or vice versa), the export
row suppresses the cross-unit import row. Under `"by_unit"`,
`.flow_direction_key()` includes `unit` so cross-unit reports stay
distinct while same-unit export and import mirror reports still
deduplicate by export preference.

When `cbs` is supplied and `compute_ipf = TRUE`, the diagnostic also
balances both cleaned tables onto `cbs` under `method_seed_unit` using
the same `.nest_by_year_item_code()` and `.process_bilateral_trade()`
path as
[`get_bilateral_trade()`](https://eduaguilera.github.io/whep/reference/get_bilateral_trade.md),
reporting per-matrix L1 differences and export-weighted partner-share
total-variation distance (TVD).

This function is read-only and leaves all defaults in
[`get_bilateral_trade()`](https://eduaguilera.github.io/whep/reference/get_bilateral_trade.md)
unchanged.

## Usage

``` r
diagnose_bilateral_unit_dedup(
  btd,
  cbs = NULL,
  method_seed_unit = c("target", "tonnes", "match_single_unit"),
  live_animal_codes = NULL,
  compute_ipf = !is.null(cbs)
)
```

## Arguments

- btd:

  Data frame or tibble of pre-deduplication bilateral trade rows in the
  [`build_detailed_trade()`](https://eduaguilera.github.io/whep/reference/build_detailed_trade.md)
  / `bilateral_trade` pin schema (`year`, `polity_code` or
  `reporting_polity_code` or `area_code`, `partner_polity_code` or
  `area_code_partner`, `element`, `item_cbs_code`, `unit`, `value`).

- cbs:

  Optional wide CBS tibble with columns `year`, `item_cbs_code`,
  `polity_code` (or legacy `area_code`), `unit`, `export`, and `import`.
  Required only when `compute_ipf = TRUE`.

- method_seed_unit:

  Seed-unit policy passed to the downstream IPF comparison when
  `compute_ipf = TRUE`. One of `"target"` (default), `"tonnes"`, or
  `"match_single_unit"`.

- live_animal_codes:

  Optional numeric vector of live-animal `item_cbs_code` values used to
  separate live-animal and non-live items in the rollups. Defaults to
  `.live_animal_cbs_codes()`.

- compute_ipf:

  Logical scalar. When `TRUE` (default whenever `cbs` is supplied), runs
  downstream trade-matrix balancing under both deduplication policies to
  measure IPF partner-share shifts.

## Value

Named list of four tibbles:

- `by_year_item_unit`: One row per `(year, item_cbs_code, unit)` in the
  `"by_unit"` deduplicated table with `item_cbs_name`,
  `in_live_animal_codes`, row counts (`n_rows_legacy`, `n_rows_by_unit`,
  `n_rows_dropped`), summed quantities (`value_legacy`, `value_by_unit`,
  `value_dropped`), and `share_value_dropped`.

- `by_unit`: Per-`unit` rollup of affected items (total, live-animal,
  and non-live), dropped year range, row counts, and dropped quantities.

- `ipf_shifts`: One row per balanced `(year, item_cbs_code)` when
  `compute_ipf = TRUE` and `cbs` is supplied (0-row typed tibble
  otherwise), with matrix presence, seed units, `n_seed_rows_dropped`,
  total balanced flows, `max_abs_cell_diff`, `l1_diff`, `rel_l1_diff`,
  `export_weighted_tvd`, and `shares_shifted`.

- `summary`: One-row rollup of input, legacy, by-unit, and dropped row
  counts (overall and by `heads`, `tonnes`, and other units), dropped
  quantities in `heads` and `tonnes`, affected item counts, dropped year
  range, and IPF shift summary.

## Examples

``` r
btd <- tibble::tribble(
  ~year, ~polity_code,    ~partner_polity_code, ~element, ~item_cbs_code, ~unit,    ~value,
  2016L, "FRA-1919-2025", "DEU-1990-2025",      "export", 1053L,          "heads",  10000,
  2016L, "DEU-1990-2025", "FRA-1919-2025",      "import", 1053L,          "tonnes", 20,
  2016L, "FRA-1919-2025", "ESP-1800-2025",      "export", 1053L,          "tonnes", 30,
  2016L, "ESP-1800-2025", "FRA-1919-2025",      "import", 1053L,          "heads",  15000,
  2016L, "FRA-1919-2025", "NLD-1830-2025",      "export", 1053L,          "heads",  5000,
  2016L, "DEU-1990-2025", "ESP-1800-2025",      "export", 1053L,          "heads",  10000,
  2016L, "DEU-1990-2025", "NLD-1830-2025",      "export", 1053L,          "heads",  10000
)
cbs <- tibble::tribble(
  ~year, ~item_cbs_code, ~polity_code,    ~unit,   ~export, ~import,
  2016L, 1053L,          "FRA-1919-2025", "heads", 30000,   0,
  2016L, 1053L,          "DEU-1990-2025", "heads", 20000,   10000,
  2016L, 1053L,          "ESP-1800-2025", "heads", 0,       25000,
  2016L, 1053L,          "NLD-1830-2025", "heads", 0,       15000
)
diag <- diagnose_bilateral_unit_dedup(btd, cbs)
diag$summary[, c(
  "n_rows_dropped",
  "value_dropped_heads",
  "value_dropped_tonnes",
  "n_matrices_shifted"
)]
#> # A tibble: 1 × 4
#>   n_rows_dropped value_dropped_heads value_dropped_tonnes n_matrices_shifted
#>            <int>               <dbl>                <dbl>              <int>
#> 1              2               15000                   20                  1
```
