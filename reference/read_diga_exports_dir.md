# Read and harmonize a directory of dig-a crop export CSVs

Discovers crop export CSV files under a local directory `path`,
excluding non-data `dig-a` sidecars (`*.status.csv`, `*_head.csv`,
`*_footnotes.csv`, `*_fn*.csv`, `*_contents.csv`, `*_text.csv`, and
`*_marks.csv`), reads each file with
[`read_diga_crop_export()`](https://eduaguilera.github.io/whep/reference/read_diga_crop_export.md),
and binds the harmonized rows into one tidy tibble.

## Usage

``` r
read_diga_exports_dir(
  path,
  pattern = "\\.csv$",
  recursive = FALSE,
  format = c("auto", "long", "wide"),
  source_slug = NULL,
  resolve_polity = TRUE,
  polity_source = NULL
)
```

## Arguments

- path:

  Character scalar. Path to a local directory containing `dig-a` crop
  export CSV files.

- pattern:

  Character scalar regular expression selecting candidate CSV files by
  filename. Defaults to `"\\.csv$"`.

- recursive:

  Logical scalar. If `TRUE`, search subdirectories recursively. Defaults
  to `FALSE`.

- format:

  Character scalar selecting the input layout: `"auto"` (default),
  `"long"`, or `"wide"`.

- source_slug:

  Optional character scalar overriding the inferred `source_slug` for
  every file in `path`. Defaults to `NULL` (inferred per file from
  `_ref`/`ref` or filename).

- resolve_polity:

  Logical scalar. If `TRUE` (default), resolves `polity_code` via
  [`resolve_polity_label()`](https://eduaguilera.github.io/whep/reference/resolve_polity_label.md)
  (`back_cast = FALSE`).

- polity_source:

  Optional character scalar forwarded to
  [`resolve_polity_label()`](https://eduaguilera.github.io/whep/reference/resolve_polity_label.md)
  as `source`. Defaults to `NULL`.

## Value

A tidy tibble with the same `snake_case` schema returned by
[`read_diga_crop_export()`](https://eduaguilera.github.io/whep/reference/read_diga_crop_export.md),
combining all matched files in deterministic path order.

## See also

[`read_diga_crop_export()`](https://eduaguilera.github.io/whep/reference/read_diga_crop_export.md),
[`resolve_polity_label()`](https://eduaguilera.github.io/whep/reference/resolve_polity_label.md).

## Examples

``` r
tmp_dir <- tempfile("diga_ex_")
dir.create(tmp_dir)
writeLines(
  c(
    "_ref,label,area_1948,prod_1948,label_fr",
    "fao-crops-1949/p56/crops@18/r014,Australia,3,4,Australie"
  ),
  file.path(tmp_dir, "p56_crops.csv")
)
read_diga_exports_dir(tmp_dir)
#> # A tibble: 2 × 20
#>   polity_code   territory territory_raw territory_fr region item  period  year
#>   <chr>         <chr>     <chr>         <chr>        <chr>  <chr> <chr>  <int>
#> 1 AUS-1901-2025 Australia Australia     Australie    NA     NA    1948    1948
#> 2 AUS-1901-2025 Australia Australia     Australie    NA     NA    1948    1948
#> # ℹ 12 more variables: year_start <int>, year_end <int>, period_type <chr>,
#> #   variable <chr>, value <dbl>, value_raw <chr>, value_status <chr>,
#> #   unit <chr>, footnote_keys <chr>, source_slug <chr>, source_file <chr>,
#> #   diga_ref <chr>
unlink(tmp_dir, recursive = TRUE)
```
