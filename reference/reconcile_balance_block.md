# Reconcile a single linear accounting balance with box bounds.

Solves the reliability-weighted Stone-Byron generalized least-squares
balance problem for a single linear accounting identity
`sum(g * x) = rhs` subject to box bounds `lower <= x <= upper`,
minimizing `0.5 * sum((x - x0)^2 / sd^2)`. When `options$discrepancy_sd`
is supplied, the identity is augmented with an unbounded signed
statistical discrepancy term `d` (`sum(g * x) - d = rhs`) with prior
mean zero and standard deviation `discrepancy_sd`, sharing the imbalance
proportionally by variance. Uses an exact piecewise-linear dual root
algorithm with zero external solver dependencies.

## Usage

``` r
reconcile_balance_block(x0, sd, g, rhs = 0, options = list())
```

## Arguments

- x0:

  Numeric vector of initial (prior) element values.

- sd:

  Numeric vector of prior standard deviations matching `x0`
  (non-negative; `0` fixes an element at `x0`).

- g:

  Numeric vector of constraint coefficients matching `x0` (for example
  `+1` for supply elements and `-1` for use elements).

- rhs:

  Finite numeric scalar right-hand side of the identity
  `sum(g * x) = rhs`. Defaults to `0`.

- options:

  Named list of solver options:

  - `lower`: Numeric lower bound, scalar or length `length(x0)` (default
    `0`).

  - `upper`: Numeric upper bound, scalar or length `length(x0)` (default
    `Inf`).

  - `discrepancy_sd`: Optional positive finite scalar standard deviation
    for an explicit signed statistical discrepancy term (default `NULL`
    for exact closure).

  - `mc_draws`: Non-negative integer number of Monte Carlo prior draws
    propagated through the exact bounded solver to compute empirical
    `sd_mc`, `q05`, and `q95` when `mc_policy = "manual"` (default
    `0L`).

  - `mc_policy`: Truncation uncertainty policy: `"manual"` (default,
    reproducing closed-form active-set GLS when `mc_draws = 0L` or
    running `mc_draws` draws on every block) or `"auto_bound_active"`
    (opt-in; automatically triggers deterministic seeded Monte Carlo
    draws of size `auto_mc_draws` only when `any(bound_active)` is
    `TRUE`, keeping fast closed-form GLS on unconstrained blocks without
    altering `value`).

  - `auto_mc_draws`: Integer `>= 2L` number of Monte Carlo draws used
    when `mc_policy = "auto_bound_active"` triggers on a bound-active
    block (default `200L`).

  - `seed`: Optional scalar RNG seed for reproducible Monte Carlo draws,
    scoped with
    [`withr::with_preserve_seed()`](https://withr.r-lib.org/reference/with_seed.html)
    (default `NULL`; under `mc_policy = "auto_bound_active"`, defaults
    to `2026L` when neither `seed` nor `mc_seed` is provided).

  - `mc_seed`: Optional alias for `seed` (default `NULL`).

## Value

A list of class `"whep_balance_fit"` with components:

- `elements`: A tibble with columns `index`, `x0`, `value`,
  `adjustment`, `sd_prior`, `sd_post`, and `bound_active`, plus `sd_mc`,
  `q05`, and `q95` when `options$mc_draws > 0L`. Under
  `options$mc_policy = "auto_bound_active"`, also includes
  `sd_post_gls`, `sd_mc`, `q05`, `q95`, `mc_triggered`, and
  `uncertainty_method`, with `sd_post` set to `sd_mc` on triggered
  bound-active blocks and closed-form GLS on unconstrained blocks.

- `discrepancy`: Numeric scalar statistical discrepancy (`0` when
  `discrepancy_sd` is `NULL`).

- `feasible`: Logical scalar indicating whether the bounded problem is
  feasible.

- `residual`: Numeric scalar constraint residual
  `sum(g * value) - discrepancy - rhs`.

- `lambda`: Numeric scalar dual multiplier (`NA_real_` if infeasible).

- `mc_triggered`, `uncertainty_method`, `mc_draws_used`: Provenance
  fields appended when `options$mc_policy = "auto_bound_active"`.

## Examples

``` r
fit <- reconcile_balance_block(
  x0 = c(100, 10, 100),
  sd = c(2, 6, 3),
  g = c(1, -1, -1)
)
fit$elements
#> # A tibble: 3 × 7
#>   index    x0  value adjustment sd_prior sd_post bound_active
#>   <int> <dbl>  <dbl>      <dbl>    <dbl>   <dbl> <lgl>       
#> 1     1   100 101.        0.816        2    1.92 FALSE       
#> 2     2    10   2.65     -7.35         6    3.09 FALSE       
#> 3     3   100  98.2      -1.84         3    2.71 FALSE       
fit$residual
#> [1] -6.217249e-15
```
