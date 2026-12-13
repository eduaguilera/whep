# Reconcile multiple coupled linear balances with box bounds.

Solves the reliability-weighted Stone-Byron generalized least-squares
balance problem for a system of linear accounting constraints
`g_mat %*% x = rhs` subject to box bounds `lower <= x <= upper`,
minimizing `0.5 * sum((x - x0)^2 / sd^2)`. Accepts dense matrices or
sparse [Matrix::Matrix](https://rdrr.io/pkg/Matrix/man/Matrix.html)
constraints and uses damped semismooth Newton on the dual objective
initialized at the unconstrained Stone-Byron solution.

## Usage

``` r
reconcile_balance_multi(x0, sd, g_mat, rhs = NULL, options = list())
```

## Arguments

- x0:

  Numeric vector of initial (prior) element values.

- sd:

  Numeric vector of prior standard deviations matching `x0`
  (non-negative; `0` fixes an element at `x0`).

- g_mat:

  Numeric matrix or
  [Matrix::Matrix](https://rdrr.io/pkg/Matrix/man/Matrix.html) of
  constraint coefficients with `ncol(g_mat) == length(x0)`.

- rhs:

  Numeric vector of right-hand sides of length `nrow(g_mat)`. Defaults
  to `NULL`, which sets `rhs` to all zeros.

- options:

  Named list of solver options:

  - `lower`: Numeric lower bound, scalar or length `length(x0)` (default
    `0`).

  - `upper`: Numeric upper bound, scalar or length `length(x0)` (default
    `Inf`).

  - `max_iter`: Positive integer maximum number of semismooth Newton
    iterations (default `50L`).

  - `tol`: Positive numeric primal residual tolerance (default `1e-9`).

## Value

A list with components:

- `value`: Numeric vector of reconciled element values.

- `adjustment`: Numeric vector `value - x0`.

- `sd_post`: Numeric vector of active-set posterior standard deviations.

- `bound_active`: Logical vector marking elements clamped at a bound.

- `converged`: Logical scalar indicating whether `max_residual <= tol`.

- `iterations`: Integer count of solver iterations taken.

- `max_residual`: Numeric scalar `max(abs(g_mat %*% value - rhs))`.

## Examples

``` r
g_mat <- matrix(
  c(1, -1, 0, 0,
    -1, 0, 1, 1),
  nrow = 2,
  byrow = TRUE
)
fit <- reconcile_balance_multi(
  x0 = c(100, 92, 60, 45),
  sd = c(5, 8, 6, 6),
  g_mat = g_mat
)
fit$converged
#> [1] TRUE
fit$max_residual
#> [1] 0
```
