# Report the recorded access provenance of an object

Inspects `data` for restricted-input provenance. Returns `"restricted"`
when any restricted class, attribute, `data_access` column or nested
restricted element is present, and `"unknown"` otherwise.

Public inputs from
[`whep_read_file()`](https://eduaguilera.github.io/whep/reference/whep_read_file.md)
are returned unmarked so public pipelines incur zero overhead;
accordingly, an unmarked object is reported as `"unknown"` rather than
silently claimed to be verified `"public"` provenance.

## Usage

``` r
whep_data_access(data)
```

## Arguments

- data:

  Any R object, typically a tibble, `data.table`, list or file path.

## Value

A length-one character vector: `"restricted"` or `"unknown"`.

## Examples

``` r
whep_data_access(tibble::tibble(x = 1:3))
#> [1] "unknown"
whep_data_access(tibble::tibble(x = 1:3, data_access = "restricted"))
#> [1] "restricted"
```
