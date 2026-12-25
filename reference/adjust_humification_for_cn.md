# Adjust humification fractions for litter C:N drift

Maps baseline humification fractions (`h_base`) under a reference litter
C:N ratio (`cn_ref`) to adjusted humification fractions under
time-varying litter C:N ratios (`cn_ratio`) using an explicit
user-supplied `sensitivity`.

WHEP currently holds humification fractions constant in
[residue_humification](https://eduaguilera.github.io/whep/reference/residue_humification.md)
and
[`build_carbon_balance()`](https://eduaguilera.github.io/whep/reference/build_carbon_balance.md)
because no universal empirical humification-C:N elasticity is
established in the package (whep#903). This function therefore takes
`sensitivity` with no default value so every sensitivity assumption
stays explicit at the call site.

Two response forms are supported:

- `"power"`: `h_raw = h_base * (cn_ratio / cn_ref)^sensitivity`.

- `"linear"`:
  `h_raw = h_base * (1 + sensitivity * (cn_ratio / cn_ref - 1))`.

Under both forms, `sensitivity = 0` or `cn_ratio == cn_ref` returns
exact identity (`h_adjusted == h_base`) whenever `h_base` lies within
`bounds`. Negative `sensitivity` lowers humification when
`cn_ratio > cn_ref`; positive `sensitivity` raises humification when
`cn_ratio > cn_ref`. Values outside `bounds` are clamped and flagged in
`clamped`.

## Usage

``` r
adjust_humification_for_cn(
  h_base,
  cn_ratio,
  cn_ref,
  sensitivity,
  response = c("power", "linear"),
  bounds = c(0, 1)
)
```

## Arguments

- h_base:

  Numeric vector of baseline humification fractions in `[0, 1]`
  (dimensionless, kg humified C per kg input C).

- cn_ratio:

  Numeric vector of strictly positive litter C:N mass ratios
  (dimensionless, g C per g N).

- cn_ref:

  Numeric scalar or vector of strictly positive reference litter C:N
  mass ratios corresponding to `h_base`.

- sensitivity:

  Explicit finite numeric scalar or vector giving the elasticity
  (`response = "power"`) or relative slope (`response = "linear"`) of
  humification with respect to relative C:N change. Required with no
  default.

- response:

  Functional form: `"power"` (default) or `"linear"`.

- bounds:

  Numeric vector of length 2 giving `[lower, upper]` clamping bounds for
  `h_adjusted`, with `0 <= bounds[1] <= bounds[2] <= 1`. Defaults to
  `c(0, 1)`.

## Value

A tibble with one row per recycled input element and columns:

- `h_base`: Recycled baseline humification fraction.

- `cn_ratio`: Recycled litter C:N ratio.

- `cn_rel_change`: Relative C:N shift `(cn_ratio - cn_ref) / cn_ref`.

- `h_adjusted`: Adjusted humification fraction clamped to `bounds`.

- `h_rel_change`: Relative humification shift
  `(h_adjusted - h_base) / h_base` (`NA_real_` where `h_base == 0`).

- `clamped`: Logical indicator, `TRUE` where the unclamped value fell
  outside `bounds`.

## Examples

``` r
adjust_humification_for_cn(
  h_base = 0.325,
  cn_ratio = c(66.97, 70.03, 71.44),
  cn_ref = 66.97,
  sensitivity = -0.5,
  response = "power"
)
#> # A tibble: 3 × 6
#>   h_base cn_ratio cn_rel_change h_adjusted h_rel_change clamped
#>    <dbl>    <dbl>         <dbl>      <dbl>        <dbl> <lgl>  
#> 1  0.325     67.0        0           0.325       0      FALSE  
#> 2  0.325     70.0        0.0457      0.318      -0.0221 FALSE  
#> 3  0.325     71.4        0.0667      0.315      -0.0318 FALSE  
```
