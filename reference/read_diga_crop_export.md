# Read and harmonize a single dig-a crop export CSV

Reads a finished `dig-a` crop export CSV from a local `path` and
harmonizes it into a tidy `snake_case` tibble in WHEP's
`polity_code`-first schema. Supports both combined long-format exports
(such as `iia-1938-39_*.csv`) and per-page wide-format element exports
produced by `dig-a export` (such as `fao-crops-1949/p56_crops.csv`).

Printed values and units are preserved faithfully without silent unit
conversion. Every observation keeps its `source_slug`, `source_file`,
and cell-level `dig-a` provenance reference (`diga_ref`, preserving
`ref` or constructing `<_ref>/<column>` per `dig-a` R52).

## Usage

``` r
read_diga_crop_export(
  path,
  format = c("auto", "long", "wide"),
  source_slug = NULL,
  crop = NULL,
  resolve_polity = TRUE,
  polity_source = NULL
)
```

## Arguments

- path:

  Character scalar. Path to a local `dig-a` crop export CSV file.

- format:

  Character scalar selecting the input layout: `"auto"` (default)
  detects `"long"` vs `"wide"` from the CSV columns.

- source_slug:

  Optional character scalar naming the source publication slug (e.g.
  `"iia-1938-39"`, `"fao-crops-1949"`). When `NULL` (default), inferred
  from the `_ref`/`ref` provenance prefix or filename.

- crop:

  Optional character scalar supplying or overriding the `item` column.
  For wide exports lacking a `crop` column, a sibling `*_head.csv` file
  is consulted when `crop` is `NULL` (on single-table pages and
  unambiguously keyed multi-table pages such as `p100_t49.csv`);
  ambiguous multi-table pages keep `item = NA_character_` rather than
  guessing.

- resolve_polity:

  Logical scalar. If `TRUE` (default), prepends `polity_code` resolved
  via
  [`resolve_polity_label()`](https://eduaguilera.github.io/whep/reference/resolve_polity_label.md)
  (`back_cast = FALSE`).

- polity_source:

  Optional character scalar forwarded to
  [`resolve_polity_label()`](https://eduaguilera.github.io/whep/reference/resolve_polity_label.md)
  as `source` (e.g. `"iia"`, `"fao1952"`). Defaults to `NULL`, which
  applies unscoped aliases and exact live-polity matching without
  assuming cross-source alias equivalence.

## Value

A tidy tibble with `snake_case` columns: `polity_code` (first column
when `resolve_polity = TRUE`), `territory`, `territory_raw`,
`territory_fr`, `region`, `item`, `period`, `year`, `year_start`,
`year_end`, `period_type`, `variable`, `value`, `value_raw`,
`value_status`, `unit`, `footnote_keys`, `source_slug`, `source_file`,
and `diga_ref`.

## Details

Number parsing from printed strings handles historical statistical
yearbook typography while retaining the verbatim text in `value_raw`:

- Missing (`"..."`), nil (`"-"`, `"--"`, em-dash), and braced multi-row
  figures containing curly braces (`"{"` / `"}"`) map to `NA_real_` with
  `value_status` set to `"missing"`, `"nil"`, or `"braced"` rather than
  silently substituting zero or double-counting a braced total.

- Leading footnote keys (e.g. `"12) 7"`), provisional asterisks
  (`"* 10"`, `"(* 429)"`), and outer parentheses (`"(35.834)"`,
  `"(0.6)"`) are recorded in `footnote_keys` and `value_status`
  (`"reported"`, `"provisional"`, or `"parenthesized"`).

- European thousands dots (`"1.093"`, `"41.300"`), decimal commas
  (`"9,6"`, `"1.114,9"`), space thousands (`"4 800"`), and English
  decimal points (`"5.9"`, `"0.6"`) are parsed cleanly. Damaged or
  uncertain strings containing `"?"` or incomplete decimals (`"(15, )"`)
  stay `NA_real_` with `value_status == "uncertain"`.

Period strings are decomposed mechanically into `period`, `year`,
`year_start`, `year_end`, and `period_type`:

- Single calendar years (`"1938"`, `"1946"`) populate `year` as an
  integer (`period_type == "single_year"`).

- Split agricultural seasons (`"1933-34"`) and multi-year averages
  (`"1928-1932"`, `"1934-38"`, `"1928-29/1932-33"`) leave `year` as
  `NA_integer_` while populating `year_start` and `year_end`
  (`period_type` of `"split_year"` or `"multi_year"`).

When `resolve_polity = TRUE`, cleaned territory names (with leading and
trailing footnote markers such as `"1)"` or `"a)"` stripped while
keeping parenthesised territorial qualifiers intact) are resolved
year-by-year via
[`resolve_polity_label()`](https://eduaguilera.github.io/whep/reference/resolve_polity_label.md)
with `back_cast = FALSE`. Unmatched territories, aggregates, and rows
without a single calendar year keep `polity_code = NA_character_` and
are never dropped.

## See also

[`read_diga_exports_dir()`](https://eduaguilera.github.io/whep/reference/read_diga_exports_dir.md),
[`resolve_polity_label()`](https://eduaguilera.github.io/whep/reference/resolve_polity_label.md).

## Examples

``` r
tmp <- tempfile(fileext = ".csv")
writeLines(
  c(
    "crop,region,line_fr,line_en,variable,unit,period,value_printed,ref",
    paste0(
      "maize,EUROPE.,Albanie,Albania,area,1000 ha,1938,93,",
      "iia-1938-39/p318/crops@81/r003/c07"
    ),
    paste0(
      "maize,EUROPE.,Albanie,Albania,production,1000 quintals,1934,1.476,",
      "iia-1938-39/p318/crops@81/r003/c10"
    )
  ),
  tmp
)
read_diga_crop_export(tmp)
#> # A tibble: 2 × 20
#>   polity_code   territory territory_raw territory_fr region  item  period  year
#>   <chr>         <chr>     <chr>         <chr>        <chr>   <chr> <chr>  <int>
#> 1 ALB-1913-2025 Albania   Albania       Albanie      EUROPE. maize 1938    1938
#> 2 ALB-1913-2025 Albania   Albania       Albanie      EUROPE. maize 1934    1934
#> # ℹ 12 more variables: year_start <int>, year_end <int>, period_type <chr>,
#> #   variable <chr>, value <dbl>, value_raw <chr>, value_status <chr>,
#> #   unit <chr>, footnote_keys <chr>, source_slug <chr>, source_file <chr>,
#> #   diga_ref <chr>
unlink(tmp)
```
