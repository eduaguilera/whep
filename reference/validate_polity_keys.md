# Validate WHEP polity keys against the canonical format and registry

Hard schema gate asserting that every key in a character vector or
data-frame column conforms to WHEP's canonical periodized `polity_code`
grammar (`^[A-Z0-9]+(?:-[A-Z0-9]+)*-[0-9]{4}-[0-9]{4}$`) and, by
default, exists as a live polity in
[polities](https://eduaguilera.github.io/whep/reference/polities.md).
Aborts with condition class `whep_error_invalid_polity_key` listing
every distinct offending value so raw country labels, aggregates, bare
ISO3 codes, or numeric codes cannot enter downstream panels.

## Usage

``` r
validate_polity_keys(
  x,
  polity_col = "polity_code",
  allow_na = FALSE,
  check_registry = TRUE,
  allow_aggregate = TRUE
)
```

## Arguments

- x:

  Either a data frame containing `polity_col`, or a character vector of
  polity codes.

- polity_col:

  Unquoted or character column name to validate when `x` is a data
  frame. Ignored when `x` is a vector. Defaults to `"polity_code"`.

- allow_na:

  Logical. If `FALSE` (default), `NA` and blank strings abort. If
  `TRUE`, `NA` values are allowed while blank strings still abort.

- check_registry:

  Logical. If `TRUE` (default), every non-`NA` code must exist among
  live rows of
  [polities](https://eduaguilera.github.io/whep/reference/polities.md).

- allow_aggregate:

  Logical. If `TRUE` (default), aggregate polities in
  [polities](https://eduaguilera.github.io/whep/reference/polities.md)
  (such as `"ROW-1850-2025"`) are accepted; if `FALSE`, any polity with
  `polity_type == "aggregate"` aborts.

## Value

`x`, invisibly, when every key passes validation.

## See also

[`harmonize_polity_keys()`](https://eduaguilera.github.io/whep/reference/harmonize_polity_keys.md),
[polities](https://eduaguilera.github.io/whep/reference/polities.md).

## Examples

``` r
validate_polity_keys(c("ESP-1800-2025", "FRA-1919-2025"))

panel <- tibble::tibble(
  polity_code = c("ESP-1800-2025", "USA-1959-2025"),
  year = c(2000L, 2000L)
)
validate_polity_keys(panel)
```
