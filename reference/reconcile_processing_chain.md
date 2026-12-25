# Reconcile coupled commodity processing chains with bounded outer iterations

Solves joint supply-use and processing-coefficient reconciliation across
coupled primary-to-derived commodity chains (decision `J10` in
`whep#1773`). Primary commodity processing use feeds derived commodity
production via extraction coefficients in `coef_tbl`, creating a
bilinear coupling when coefficients carry uncertainty or an active-set
coupled system when coefficients are fixed.

For each `(year, polity)` connected processing chain, the solver runs
bounded outer fixed-point iterations alternating between:

1.  An active-set Schur-reduced Stone-Byron coupling update via
    [`reconcile_balance_multi()`](https://eduaguilera.github.io/whep/reference/reconcile_balance_multi.md)
    (with linearized sequential quadratic programming when extraction
    coefficients have positive prior standard deviation `coef_sd`),
    damped with backtracking if needed.

2.  An inner fixed-target Stone-Byron supply-use balance solve via
    [`reconcile_balance_block()`](https://eduaguilera.github.io/whep/reference/reconcile_balance_block.md)
    (with frozen prior element and discrepancy standard deviations
    matching
    [`reconcile_cbs_balances()`](https://eduaguilera.github.io/whep/reference/reconcile_cbs_balances.md))
    on primary and derived items so every row satisfies its supply-use
    accounting identity and non-negativity bounds.

When any chain does not satisfy relative coupling tolerance `outer_tol`
and step stationarity within `max_outer_iter`, the explicit
`non_convergence` policy governs the outcome:

- `"discrepancy"`: retain the best feasible iterate, book the remaining
  coupling residual in `processing_discrepancy`, and stamp
  `converged = FALSE` and `method_reconcile = "bilinear_discrepancy"`.

- `"abort"`: abort loudly with class `"whep_j10_non_convergence"`.

- `"legacy_fallback"`: revert unconverged chains explicitly to the
  single-pass fixed-coefficient
  [`reconcile_cbs_balances()`](https://eduaguilera.github.io/whep/reference/reconcile_cbs_balances.md)
  solution with `converged = FALSE`,
  `method_reconcile = "legacy_fallback"`, and a visible warning of class
  `"whep_j10_legacy_fallback"`.

Existing CBS pipeline defaults remain unchanged (Policy 18); this
function is strictly opt-in.

## Usage

``` r
reconcile_processing_chain(
  cbs_tbl,
  coef_tbl,
  max_outer_iter = 10L,
  outer_tol = 1e-04,
  non_convergence = c("discrepancy", "abort", "legacy_fallback"),
  closure = c("discrepancy", "exact"),
  ...
)
```

## Arguments

- cbs_tbl:

  Wide commodity balance sheet tibble containing `item_cbs_code`, at
  least one recognized supply column, and at least one recognized use
  column (matching
  [`reconcile_cbs_balances()`](https://eduaguilera.github.io/whep/reference/reconcile_cbs_balances.md)).
  Optional `year` and territorial key (`polity_code`,
  `reporting_polity_code`, or `area_code`) scope chains strictly within
  each `(year, polity)` slice.

- coef_tbl:

  Processing coefficient tibble linking primary items
  (`item_cbs_code_to_process`) to derived items
  (`item_cbs_code_processed`) with non-negative extraction rates in
  `conversion_factor`, `final_conversion_factor`, or `extraction_rate`.
  Optional columns `coef_sd`, `coef_lower`, and `coef_upper` control
  bilinear coefficient adjustment; optional `year` and territorial key
  columns match edges to specific slices.

- max_outer_iter:

  Positive integer maximum number of outer coupling iterations per
  chain. Defaults to `10L`.

- outer_tol:

  Positive finite numeric relative convergence tolerance on coupling
  residual and iterate step size. Defaults to `1e-4`.

- non_convergence:

  Character scalar policy when outer iterations do not converge within
  `max_outer_iter`: `"discrepancy"`, `"abort"`, or `"legacy_fallback"`.

- closure:

  Supply-use reconciliation closure forwarded to
  [`reconcile_cbs_balances()`](https://eduaguilera.github.io/whep/reference/reconcile_cbs_balances.md):
  `"discrepancy"` (default) or `"exact"`.

- ...:

  Optional named arguments:

  - `sd_rel`: Named numeric vector of relative prior standard deviations
    forwarded to
    [`reconcile_cbs_balances()`](https://eduaguilera.github.io/whep/reference/reconcile_cbs_balances.md).

  - `options`: Named list of options forwarded to
    [`reconcile_cbs_balances()`](https://eduaguilera.github.io/whep/reference/reconcile_cbs_balances.md)
    (`discrepancy_rel_sd`, `sd_floor`, `mc_draws`, `seed`).

  - `damping`: Numeric relaxation factor in `(0, 1]` for outer updates
    (default `1`).

  - `coef_sd_rel`: Non-negative numeric default relative standard
    deviation for extraction coefficients lacking an explicit `coef_sd`
    column (default `0`, keeping coefficients fixed).

## Value

A tibble matching `cbs_tbl` with reconciled CBS element columns, the
balance diagnostics from
[`reconcile_cbs_balances()`](https://eduaguilera.github.io/whep/reference/reconcile_cbs_balances.md),
and processing reconciliation columns `processing_chain_id`,
`processing_iter`, `processing_discrepancy`, `converged`, and
`method_reconcile` (`"bilinear_converged"`, `"bilinear_discrepancy"`, or
`"legacy_fallback"`). Carries attribute `"reconciled_coefs"` containing
the active edges with initial and final extraction coefficients.

## Examples

``` r
cbs_ex <- tibble::tribble(
  ~year, ~polity_code,    ~item_cbs_code, ~production, ~food, ~processing,
  2010L, "ESP-1800-2025", 2511L,          1000,        200,   800,
  2010L, "ESP-1800-2025", 2512L,           500,        500,     0
)
coef_ex <- tibble::tibble(
  item_cbs_code_to_process = 2511L,
  item_cbs_code_processed = 2512L,
  conversion_factor = 0.78
)
rec <- reconcile_processing_chain(cbs_ex, coef_ex, closure = "exact")
rec[, c(
  "item_cbs_code", "production", "processing",
  "processing_discrepancy", "converged", "method_reconcile"
)]
#> # A tibble: 2 × 6
#>   item_cbs_code production processing processing_discrepancy converged
#>           <int>      <dbl>      <dbl>                  <dbl> <lgl>    
#> 1          2511       904.    6.77e+2               0        TRUE     
#> 2          2512       528.    1.74e-8               3.41e-13 TRUE     
#> # ℹ 1 more variable: method_reconcile <chr>
```
