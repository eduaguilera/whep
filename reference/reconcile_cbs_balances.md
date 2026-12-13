# Reconcile commodity balance sheet rows with Stone-Byron GLS.

Reconciles supply-use identities row by row on a wide WHEP commodity
balance sheet tibble using
[`reconcile_balance_block()`](https://eduaguilera.github.io/whep/reference/reconcile_balance_block.md).
Recognizes the standard supply columns (`production`, `import`,
`stock_withdrawal`), use columns (`export`, `food`, `feed`, `seed`,
`processing`, `processing_primary`, `other_uses`, `losses`,
`tourist_consumption`, `stock_addition`), and signed `stock_variation`
(when neither `stock_withdrawal` nor `stock_addition` is present).
Element standard deviations are taken from explicit `<element>_sd`
columns when present and non-missing, or derived from `sd_rel` with a
lower floor `options$sd_floor`.

## Usage

``` r
reconcile_cbs_balances(
  cbs,
  closure = c("exact", "discrepancy"),
  sd_rel = NULL,
  options = list()
)
```

## Arguments

- cbs:

  Wide commodity balance sheet tibble containing at least one recognized
  supply column and one recognized use or signed stock column.

- closure:

  Reconciliation closure policy: `"exact"` enforces zero statistical
  discrepancy (`supply == use`); `"discrepancy"` introduces an explicit
  signed `balance_discrepancy` term scaled by
  `options$discrepancy_rel_sd * supply_scale`.

- sd_rel:

  Optional named numeric vector of relative prior standard deviations
  overriding the empirical defaults per CBS element.

- options:

  Named list of reconciliation options:

  - `discrepancy_rel_sd`: Positive numeric relative standard deviation
    for the statistical discrepancy under `closure = "discrepancy"`
    (default `0.05`).

  - `sd_floor`: Non-negative numeric minimum prior standard deviation
    for elements without an explicit `<element>_sd` column (default
    `1e-3`).

  - `mc_draws`: Non-negative integer Monte Carlo draws per row (default
    `0L`). When positive, appends `<element>_sd_mc` columns.

  - `seed`: Optional scalar RNG seed scoped across the call with
    [`withr::with_preserve_seed()`](https://withr.r-lib.org/reference/with_seed.html)
    (default `NULL`).

## Value

A tibble matching `cbs` with reconciled element columns plus
`balance_discrepancy`, `balance_residual`, `balance_bound_active`,
`balance_feasible`, and `method_balance` (and `<element>_sd_mc` columns
when `options$mc_draws > 0L`).

## Examples

``` r
cbs <- tibble::tribble(
  ~year, ~area_code, ~item_cbs_code,
  ~production, ~import, ~stock_withdrawal,
  ~export, ~food, ~feed, ~seed, ~processing, ~other_uses,
  ~stock_addition,
  2000L, 68L, 2514L, 3000, 500, 0, 200, 2000, 800, 100, 200, 100, 0
)
reconciled <- reconcile_cbs_balances(cbs, closure = "exact")
check_supply_use_balance(reconciled)
#> # A tibble: 1 × 12
#>    year area_code item_cbs_code supply   use abs_diff rel_diff balanced
#>   <int>     <int>         <int>  <dbl> <dbl>    <dbl>    <dbl> <lgl>   
#> 1  2000        68          2514  3486. 3486.        0        0 TRUE    
#> # ℹ 4 more variables: residuals <dbl>, balance_discrepancy <dbl>,
#> #   accounting_diff <dbl>, accounting_balanced <lgl>
```
