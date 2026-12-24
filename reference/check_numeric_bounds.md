# Diagnose numeric-bound, missingness, and finiteness violations.

Inspect numeric columns of a data frame or tibble against
caller-supplied bound rules and return one structured diagnostic row per
violation. The input table is never modified, clipped, or renormalized.
Optional rule columns are completed to their typed schema through
[`ensure_columns()`](https://eduaguilera.github.io/whep/reference/ensure_columns.md).

## Usage

``` r
check_numeric_bounds(data, rules)
```

## Arguments

- data:

  Data frame or tibble to diagnose. Never modified.

- rules:

  Data frame or tibble of numeric-bound rules, as described under Rule
  schema.

## Value

A tibble of structured numeric-bound diagnostics.

## Rule schema

`rules` is a data frame or tibble with one row per checked column.
Unknown columns abort rather than being ignored, so a mistyped column
name such as `min` cannot silently disable a bound.

- `column` (character, required): Unique, non-empty column name in
  `data`.

- `lower` (double, optional, default `NA_real_`): Finite lower bound, or
  `NA_real_` for no lower bound.

- `upper` (double, optional, default `NA_real_`): Finite upper bound, or
  `NA_real_` for no upper bound. Must satisfy `lower <= upper` when both
  are supplied, and `lower < upper` if either bound is strict.

- `lower_inclusive` (logical, optional, default `TRUE`): Whether values
  equal to `lower` are valid (`TRUE` checks `>= lower`; `FALSE` checks
  `> lower`). Must not be `NA`.

- `upper_inclusive` (logical, optional, default `TRUE`): Whether values
  equal to `upper` are valid (`TRUE` checks `<= upper`; `FALSE` checks
  `< upper`). Must not be `NA`.

- `allow_na` (logical, optional, default `TRUE`): Whether `NA` values
  (excluding `NaN`) are permitted without a diagnostic. Must not be
  `NA`.

- `allow_nonfinite` (logical, optional, default `FALSE`): Whether `Inf`,
  `-Inf`, and `NaN` are permitted without a non-finite diagnostic. When
  `TRUE`, `Inf` and `-Inf` are still checked against finite `upper` and
  `lower` bounds. Must not be `NA`.

- `severity` (character, optional, default `"error"`): Diagnostic
  severity, either `"error"` or `"warning"`.

## Diagnostics

Returns a tibble with zero rows when all checked values satisfy their
rules, or one row per violating observation ordered by rule order and
then `row`:

- `row` (integer): 1-based row index in `data`.

- `column` (character): Checked column name.

- `rule` (character): One of `"missing_value"`, `"nan_value"`,
  `"nonfinite_value"`, `"below_lower"`, or `"above_upper"`.

- `value` (double): The untouched offending observation from `data`.

- `lower` (double): Declared lower bound (`NA_real_` when unbounded
  below).

- `upper` (double): Declared upper bound (`NA_real_` when unbounded
  above).

- `severity` (character): `"error"` or `"warning"` from `rules`.

- `detail` (character): Human-readable description of the violation.

## Examples

``` r
measurements <- tibble::tibble(
  area_kha = convert_area_to_kha(c(1000, -50, NA_real_, Inf), "ha"),
  share = convert_to_share(c(50, 120, 0, NaN), "%")
)
rules <- tibble::tribble(
  ~column,    ~lower, ~upper, ~allow_na,
  "area_kha", 0,      NA,     FALSE,
  "share",    0,      1,      TRUE
)
check_numeric_bounds(measurements, rules)
#> # A tibble: 5 × 8
#>     row column   rule             value lower upper severity detail             
#>   <int> <chr>    <chr>            <dbl> <dbl> <dbl> <chr>    <chr>              
#> 1     2 area_kha below_lower      -0.05     0    NA error    value below lower …
#> 2     3 area_kha missing_value    NA        0    NA error    value is missing (…
#> 3     4 area_kha nonfinite_value Inf        0    NA error    value is non-finit…
#> 4     2 share    above_upper       1.2      0     1 error    value above upper …
#> 5     4 share    nan_value       NaN        0     1 error    value is NaN       
```
