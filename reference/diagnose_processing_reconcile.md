# Diagnose bilinear processing reconciliation and convergence policies

Runs
[`reconcile_processing_chain()`](https://eduaguilera.github.io/whep/reference/reconcile_processing_chain.md)
under both `"discrepancy"` and `"legacy_fallback"` non-convergence
policies and compares them against the uncoupled fixed-coefficient
[`reconcile_cbs_balances()`](https://eduaguilera.github.io/whep/reference/reconcile_cbs_balances.md)
baseline (decision `J10` in `whep#1773`). Reports convergence rates,
iteration counts, primary-versus-derived coupling discrepancies before
and after outer iterations, and row-level policy differences.

## Usage

``` r
diagnose_processing_reconcile(
  cbs_tbl,
  coef_tbl,
  max_outer_iter = 10L,
  outer_tol = 1e-04,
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

A list of class `"whep_processing_reconcile_diag"` with four tibbles:

- `summary`: One-row dataset summary covering chain counts, convergence
  rate, iteration statistics, coupling discrepancies before and after,
  and maximum policy divergence.

- `by_policy`: Two-row comparison across `"discrepancy"` and
  `"legacy_fallback"` policies.

- `by_chain`: Per-chain convergence, iteration count, before/after
  discrepancies, and policy divergence.

- `policy_diff`: Row-level element and discrepancy differences wherever
  `"discrepancy"` and `"legacy_fallback"` diverge.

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
diag <- diagnose_processing_reconcile(cbs_ex, coef_ex, closure = "exact")
diag$summary
#> # A tibble: 1 × 19
#>   n_rows n_chains n_converged n_unconverged convergence_rate median_iter
#>    <int>    <int>       <int>         <int>            <dbl>       <int>
#> 1      2        1           1             0                1           2
#> # ℹ 13 more variables: max_iter_used <int>, total_abs_disc_before <dbl>,
#> #   total_abs_disc_discrepancy <dbl>, total_abs_disc_legacy <dbl>,
#> #   max_abs_disc_before <dbl>, max_abs_disc_discrepancy <dbl>,
#> #   max_abs_disc_legacy <dbl>, n_rows_policy_diff <int>,
#> #   max_abs_policy_diff <dbl>, legacy_fallback_triggered <lgl>, closure <chr>,
#> #   max_outer_iter <int>, outer_tol <dbl>
diag$by_policy
#> # A tibble: 2 × 17
#>   policy          n_chains n_converged n_unconverged convergence_rate
#>   <chr>              <int>       <int>         <int>            <dbl>
#> 1 discrepancy            1           1             0                1
#> 2 legacy_fallback        1           1             0                1
#> # ℹ 12 more variables: n_bilinear_converged <int>,
#> #   n_bilinear_discrepancy <int>, n_legacy_fallback <int>,
#> #   total_abs_disc_before <dbl>, total_abs_disc_after <dbl>,
#> #   max_abs_disc_after <dbl>, disc_reduction_pct <dbl>,
#> #   total_abs_balance_disc <dbl>, max_abs_balance_res <dbl>, median_iter <int>,
#> #   max_iter_used <int>, max_abs_shift_from_base <dbl>
```
