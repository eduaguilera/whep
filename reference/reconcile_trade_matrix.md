# Reconcile bilateral trade mirrors and world trade balances

Reconciles a polity-keyed bilateral trade table in two stages. First,
reporter exports (`X_ij`) and partner mirror imports converted to FOB
basis (`M_ji / cif_fob_ratio`) are merged per directed
`(polity_code, partner_polity_code)` pair using inverse-variance
precision weighting following Ten Cate (2014)
([doi:10.1515/jbnst-2014-0106](https://doi.org/10.1515/jbnst-2014-0106)
, *Journal of Economics and Statistics*, 234(1), 70-84), recovering
single-sided reports onto both sides of the bilateral pair and flagging
severe mirror discrepancies (`abs(mirror_z) > options$conflict_z`).
Second, non-negativity and world export-import balance per
`(year, item_cbs_code)` (and `unit`, when present) are reconciled with
[`reconcile_balance_block()`](https://eduaguilera.github.io/whep/reference/reconcile_balance_block.md).
Under `closure = "soft"` (default), unbalanced unspecified-partner flows
are adjusted softly by variance and any remaining world discrepancy is
recorded in `reconcile_residual` plus an explicit `"reconcile_residual"`
row. Under `closure = "exact"`, exact zero world residual
(`sum(exports) == sum(imports)`) is enforced.

## Usage

``` r
reconcile_trade_matrix(
  data,
  cif_fob_ratio = 1,
  closure = c("soft", "exact"),
  include_uncertainty = FALSE,
  options = list()
)
```

## Arguments

- data:

  A data frame or tibble keyed on `year`, `item_cbs_code`,
  `polity_code`, `partner_polity_code`, `element` (`"export"` or
  `"import"`), and non-negative numeric `value`, plus optional `unit`
  and reliability columns referenced in `options`.

- cif_fob_ratio:

  Positive finite numeric scalar converting partner CIF imports to FOB
  basis (`M_ji / cif_fob_ratio`). Defaults to `1.0` (physical quantities
  without transit shrinkage).

- closure:

  Reconciliation closure policy for world trade balance per
  `(year, item_cbs_code)` block: `"soft"` (default) applies
  variance-weighted soft Stone-Byron closure and appends an explicit
  `"reconcile_residual"` row whenever
  `abs(discrepancy) > options$residual_tol`; `"exact"` enforces exact
  zero world trade residual (`sum(exports) == sum(imports)`).

- include_uncertainty:

  Logical scalar. If `FALSE` (default), returns the lean reconciled
  schema. If `TRUE`, appends `value_sd_log`, `value_lower`,
  `value_upper`, `mirror_z`, `export_reported`, `import_reported_fob`,
  and `bound_active`.

- options:

  Named list of optional settings:

  - `sd_col`: Optional column name in `data` supplying per-row
    observation SDs (log-scale relative SD when `scale = "log"`, linear
    SD when `scale = "linear"`). Default `NULL`.

  - `flag_col`: Optional column name in `data` supplying observation
    flags mapped via `reliability`. When both `sd_col` and `flag_col`
    are `NULL`, auto-detects `"fao_flag"` then `"flag"` if present in
    `data`. Default `NULL`.

  - `reliability`: Data frame with columns `flag` and `obs_sd_log`.
    Defaults to
    [`default_flag_reliability()`](https://eduaguilera.github.io/whep/reference/default_flag_reliability.md).

  - `scale`: Mirror merge scale, `"log"` (default) or `"linear"`.

  - `conflict_z`: Positive numeric z-score threshold flagging mirror
    conflicts (`abs(mirror_z) > conflict_z`). Default `3`.

  - `default_sd`: Positive numeric fallback relative observation SD for
    unflagged or unmapped rows. Default `0.20`.

  - `discrepancy_rel_sd`: Positive numeric relative SD of the world
    statistical discrepancy under `closure = "soft"`. Default `0.05`.

  - `sd_floor`: Non-negative numeric minimum linear SD floor passed to
    [`reconcile_balance_block()`](https://eduaguilera.github.io/whep/reference/reconcile_balance_block.md).
    Default `1e-3`.

  - `level`: Interval coverage probability in `(0, 1)` used when
    `include_uncertainty = TRUE`. Default `0.90`.

  - `residual_tol`: Non-negative numeric threshold above which an
    explicit `"reconcile_residual"` row is appended under
    `closure = "soft"`. Default `1e-9`.

  - `unspecified_partners`: Character vector of `partner_polity_code`
    labels treated as unallocated (not mirror-paired). `NA` and `""` are
    always treated as unallocated. Default
    `c("UNSPECIFIED", "WORLD", "TOTAL", "UNALLOCATED")`.

## Value

A tibble with columns `year`, `item_cbs_code`, `unit` (if present in
`data`), `polity_code`, `partner_polity_code`, `element`, `value`,
`mirror_status`, `mirror_conflict`, `reconcile_residual`, and
`method_trade_reconcile`, plus uncertainty and mirror-audit columns when
`include_uncertainty = TRUE`.

## Examples

``` r
trade <- tibble::tribble(
  ~year, ~item_cbs_code, ~polity_code, ~partner_polity_code,
  ~element, ~value, ~fao_flag,
  2020L, 2511L, "ESP-1978-2025", "FRA-1958-2025", "export", 100, "A",
  2020L, 2511L, "FRA-1958-2025", "ESP-1978-2025", "import", 120, "E",
  2020L, 2511L, "ESP-1978-2025", "UNSPECIFIED",   "export",  80, "A",
  2020L, 2511L, "DEU-1990-2025", "UNSPECIFIED",   "import",  50, "E"
)
reconcile_trade_matrix(trade, closure = "soft")
#> # A tibble: 5 × 10
#>    year item_cbs_code polity_code    partner_polity_code element           value
#>   <int>         <int> <chr>          <chr>               <chr>             <dbl>
#> 1  2020          2511 ESP-1978-2025  FRA-1958-2025       export            101. 
#> 2  2020          2511 ESP-1978-2025  UNSPECIFIED         export             78.7
#> 3  2020          2511 DEU-1990-2025  UNSPECIFIED         import             62.9
#> 4  2020          2511 FRA-1958-2025  ESP-1978-2025       import            101. 
#> 5  2020          2511 WORLD_RESIDUAL NA                  reconcile_residu…  15.8
#> # ℹ 4 more variables: mirror_status <chr>, mirror_conflict <lgl>,
#> #   reconcile_residual <dbl>, method_trade_reconcile <chr>
reconcile_trade_matrix(trade, closure = "exact")
#> # A tibble: 4 × 10
#>    year item_cbs_code polity_code   partner_polity_code element value
#>   <int>         <int> <chr>         <chr>               <chr>   <dbl>
#> 1  2020          2511 ESP-1978-2025 FRA-1958-2025       export  101. 
#> 2  2020          2511 ESP-1978-2025 UNSPECIFIED         export   77.2
#> 3  2020          2511 DEU-1990-2025 UNSPECIFIED         import   77.2
#> 4  2020          2511 FRA-1958-2025 ESP-1978-2025       import  101. 
#> # ℹ 4 more variables: mirror_status <chr>, mirror_conflict <lgl>,
#> #   reconcile_residual <dbl>, method_trade_reconcile <chr>
```
