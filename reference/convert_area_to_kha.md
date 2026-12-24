# Convert area values to thousand hectares.

Convert numeric area measurements from explicit canonical unit codes to
thousand hectares (`kha`, equal to `1000 ha` or `1e7 m2`). Accepted unit
codes are matched exactly through
[`rlang::arg_match()`](https://rlang.r-lib.org/reference/arg_match.html);
unsupported, non-canonical, or missing unit codes abort loudly rather
than guessing units or returning `NA`.

## Usage

``` r
convert_area_to_kha(value, unit)
```

## Arguments

- value:

  Numeric one-dimensional vector of area values. All-missing logical
  vectors such as `NA` are cast to `double`. Matrices, arrays, classed
  vectors, and non-missing logical vectors abort.

- unit:

  Required character vector of canonical area unit codes. Must have
  length 1 or match the length of `value` (or `value` may have length 1
  when `unit` has length at least 1). Missing (`NA`), empty, or
  unsupported codes abort.

## Value

A plain `double` vector of area values in thousand hectares (`kha`).

## Accepted units

Conversion factors are exact statutory or SI identities:

- `"m2"`: square meter (`1 / 1e7` kha; BIPM, 2019, 9th ed.).

- `"ha"`: hectare (`1 / 1000` kha; BIPM, 2019, 9th ed.).

- `"km2"`: square kilometer (`1 / 10` kha; BIPM, 2019, 9th ed.).

- `"kha"`: thousand hectares (`1` kha; identity).

- `"Mha"`: million hectares (`1000` kha; BIPM, 2019, 9th ed.).

- `"acre"`: international acre (`4046.8564224 / 1e7` kha; Thompson &
  Taylor, 2008, NIST SP 811, 1959 International Yard and Pound
  Agreement).

- `"kacre"`: thousand international acres (`4046.8564224 / 1e4` kha).

- `"mu"`: Chinese statutory metric mu (`1 / 15000` kha; 15 mu = 1 ha,
  1959 PRC metric standard; UN Statistical Office, 1966).

- `"wan_mu"`: ten thousand Chinese metric mu (`2 / 3` kha).

- `"feddan"`: Egyptian statutory feddan (`25205 / 6e7` kha, equal to 333
  1/3 square kassaba of 3.55 m, approximately `4200.833 m2`; UN
  Statistical Office, 1966, Series M, No. 21, Rev. 1).

## Special numeric values

Arithmetic never clips, substitutes, or renormalizes measurements:

- `NA` values remain `NA_real_`.

- Zero values return `0`.

- Negative values stay negative and are scaled by the exact unit factor.

- Non-finite values (`Inf`, `-Inf`, `NaN`) remain `Inf`, `-Inf`, or
  `NaN`.

Use
[`check_numeric_bounds()`](https://eduaguilera.github.io/whep/reference/check_numeric_bounds.md)
to diagnose negative, missing, or non-finite values without mutating the
source data.

## Examples

``` r
convert_area_to_kha(c(1000, 5, 1), c("ha", "kha", "Mha"))
#> [1]    1    5 1000
convert_area_to_kha(c(15000, NA_real_, -100), "mu")
#> [1]  1.000000000           NA -0.006666667
```
