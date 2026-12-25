# Diagnose post-balance truncation uncertainty on commodity balance sheets.

Quantifies how binding non-negativity constraints
(`bound_active == TRUE`) shift post-balance uncertainty when switching
from closed-form active-set Stone-Byron GLS (`mc_policy = "manual"`,
`mc_draws = 0L`) to opt-in targeted Monte Carlo truncation uncertainty
(`mc_policy = "auto_bound_active"`).

Under closed-form active-set GLS, any element clamped at a bound
receives zero posterior variance (`sd_post = 0`), hiding positive upward
spread on near-zero flows and distorting variance transfer to sibling
elements (`whep#1773`, J11). Targeted Monte Carlo draws propagate prior
uncertainty through the exact bounded solver only on bound-active
blocks, leaving reconciled point estimates (`value`) invariant and
unconstrained blocks on fast closed-form GLS.

## Usage

``` r
diagnose_balance_truncation(
  cbs,
  closure = c("exact", "discrepancy"),
  sd_rel = NULL,
  options = list()
)
```

## Arguments

- cbs:

  Wide commodity balance sheet tibble accepted by
  [`reconcile_cbs_balances()`](https://eduaguilera.github.io/whep/reference/reconcile_cbs_balances.md).

- closure:

  Reconciliation closure policy: `"exact"` or `"discrepancy"`.

- sd_rel:

  Optional named numeric vector of relative prior standard deviations
  passed to
  [`reconcile_cbs_balances()`](https://eduaguilera.github.io/whep/reference/reconcile_cbs_balances.md).

- options:

  Named list of diagnostic options:

  - `discrepancy_rel_sd`: Positive numeric relative standard deviation
    for the statistical discrepancy under `closure = "discrepancy"`
    (default `0.05`).

  - `sd_floor`: Non-negative numeric minimum prior standard deviation
    (default `1e-3`).

  - `auto_mc_draws`: Integer `>= 2L` number of Monte Carlo draws run on
    bound-active blocks (default `200L`).

  - `seed`: Optional scalar RNG seed (default `NULL`; falls back to
    `2026L` for deterministic comparisons).

  - `mc_seed`: Optional alias for `seed` (default `NULL`).

## Value

A list of class `"whep_truncation_diag"` with components:

- `summary`: One-row tibble with block counts,
  `frac_bound_active_blocks`, `max_abs_point_diff`, `point_invariant`,
  `n_gls_zero_mc_pos`, median/p90/max relative shifts in posterior SD
  and 90% interval width on bound-active vs non-bound-active cells, and
  wall-clock timings `elapsed_closed_sec` and `elapsed_auto_mc_sec`.

- `by_stratum`: Four-row tibble comparing `"bound_active_block"`,
  `"bound_active_cell"`, `"bound_active_sibling"`, and
  `"non_bound_active"` cells.

- `by_element`: Per-CBS-element tibble summarizing clamping counts and
  SD / 90% width shifts across feasible blocks.

- `cells`: Cell-level tibble for every feasible present
  `(row_id, element)` with closed-form vs targeted-MC SDs, 90% widths,
  point differences, and relative shifts.

- `reconciled_closed`: Output of
  [`reconcile_cbs_balances()`](https://eduaguilera.github.io/whep/reference/reconcile_cbs_balances.md)
  under `mc_policy = "manual"` (`mc_draws = 0L`).

- `reconciled_mc`: Output of
  [`reconcile_cbs_balances()`](https://eduaguilera.github.io/whep/reference/reconcile_cbs_balances.md)
  under `mc_policy = "auto_bound_active"`.

## Examples

``` r
cbs <- tibble::tribble(
  ~year, ~polity_code,    ~item_cbs_code, ~production, ~import, ~food, ~feed,
  2010L, "ESP-1800-2025", 2511L,          500,         100,     420,   160,
  2010L, "FRA-1945-2025", 2514L,           85,           0,     100,    10
)
diag <- diagnose_balance_truncation(
  cbs,
  closure = "exact",
  options = list(auto_mc_draws = 80L, mc_seed = 42L)
)
diag$summary[, c("frac_bound_active_blocks", "max_abs_point_diff")]
#> # A tibble: 1 × 2
#>   frac_bound_active_blocks max_abs_point_diff
#>                      <dbl>              <dbl>
#> 1                        0                  0
diag$by_stratum[, c("stratum", "n_cells", "median_rel_shift_sd")]
#> # A tibble: 4 × 3
#>   stratum              n_cells median_rel_shift_sd
#>   <chr>                  <int>               <dbl>
#> 1 bound_active_block         0                  NA
#> 2 bound_active_cell          0                  NA
#> 3 bound_active_sibling       0                  NA
#> 4 non_bound_active           8                   0
```
