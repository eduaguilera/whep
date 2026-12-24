# Convert percentages or fractions to share fractions.

Convert numeric share measurements from explicit canonical scale codes
to unitless share fractions. Accepted codes are validated strictly
through
[`rlang::arg_match()`](https://rlang.r-lib.org/reference/arg_match.html);
unsupported, non-canonical, or missing unit codes abort loudly. Values
are never silently clipped or renormalized to `[0, 1]`.

## Usage

``` r
convert_to_share(value, unit)
```

## Arguments

- value:

  Numeric one-dimensional vector of share or percentage values.
  All-missing logical vectors such as `NA` are cast to `double`.
  Matrices, arrays, classed vectors, and non-missing logical vectors
  abort.

- unit:

  Required character vector of canonical share unit codes: `"percent"`,
  `"%"`, `"fraction"`, `"share"`, `"ratio"`, or `"proportion"`. Must
  have length 1 or match the length of `value` (or `value` may have
  length 1 when `unit` has length at least 1). Missing (`NA`), empty, or
  unsupported codes abort.

## Value

A plain `double` vector of unitless share fractions.

## Accepted units

- `"percent"`, `"%"`: divided by `100` (`value / 100`).

- `"fraction"`, `"share"`, `"ratio"`, `"proportion"`: passed through
  unchanged (`value`).

## Special numeric values

Arithmetic never clips, substitutes, or renormalizes measurements:

- `NA` values remain `NA_real_`.

- Zero and one (or `100` in percent) convert exactly to `0` and `1`.

- Negative values and values above `1` (or above `100` in percent) are
  converted without clipping or renormalization.

- Non-finite values (`Inf`, `-Inf`, `NaN`) remain `Inf`, `-Inf`, or
  `NaN`.

Use
[`check_numeric_bounds()`](https://eduaguilera.github.io/whep/reference/check_numeric_bounds.md)
to inspect `[0, 1]` bounds, missingness, and non-finite values without
mutating the source data.

## Examples

``` r
convert_to_share(c(50, 0.75, 100), c("%", "share", "percent"))
#> [1] 0.50 0.75 1.00
convert_to_share(c(0, 120, NA_real_), "percent")
#> [1] 0.0 1.2  NA
```
