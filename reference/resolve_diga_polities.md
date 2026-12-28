# Resolve dig-a territory labels to WHEP polity codes

Connects tidy tibbles returned by
[`read_diga_crop_export()`](https://eduaguilera.github.io/whep/reference/read_diga_crop_export.md)
or
[`read_diga_exports_dir()`](https://eduaguilera.github.io/whep/reference/read_diga_exports_dir.md)
(as well as raw `dig-a` CSV exports or generic territory tables) to
[`resolve_polity_label()`](https://eduaguilera.github.io/whep/reference/resolve_polity_label.md),
populating `polity_code` and `polity_resolution_status` while preserving
every input row.

Resolution is strictly deterministic and observation-only
(`back_cast = FALSE`): no fuzzy string matching, no guessing across
territorial boundary transitions, and no silent row dropping. Rows that
do not resolve to a single live polity keep
`polity_code = NA_character_`.

## Usage

``` r
resolve_diga_polities(
  data,
  source = NULL,
  territory_col = NULL,
  year_col = "year",
  overwrite = FALSE
)
```

## Arguments

- data:

  A data frame or tibble containing territory labels (typically output
  from
  [`read_diga_crop_export()`](https://eduaguilera.github.io/whep/reference/read_diga_crop_export.md)
  or
  [`read_diga_exports_dir()`](https://eduaguilera.github.io/whep/reference/read_diga_exports_dir.md),
  or a raw `dig-a` CSV table).

- source:

  Optional character vector (length `1` or `nrow(data)`) giving the
  [polity_label_aliases](https://eduaguilera.github.io/whep/reference/polity_label_aliases.md)
  source namespace(s) forwarded verbatim to
  [`resolve_polity_label()`](https://eduaguilera.github.io/whep/reference/resolve_polity_label.md)
  (e.g. `"iia"`, `"fao1952"`). When `NULL` (default), inferred per row
  from `source_slug`, `source_book`, `source`, or the `ref`/`_ref`
  prefix, falling back to unscoped resolution.

- territory_col:

  Optional character scalar naming the territory label column in `data`.
  When `NULL` (default), resolves unambiguously among `"territory"`,
  `"country"`, `"area"`, `"line_en"`, and `"label"`, aborting if none or
  more than one is present.

- year_col:

  Optional character scalar naming the year or period column in `data`,
  defaulting to `"year"`. Accepts integer/whole-number years or
  character period strings parsed via the `dig-a` period parser (e.g.
  `"1938"`, `"1933-34"`, `"1934-38"`). When left at the default `"year"`
  and `"year"` is absent from `data`, uses `year_start`/`year_end` or
  `period` when present, or yearless resolution otherwise; an explicitly
  supplied missing column aborts. Set `year_col = NULL` to force
  yearless resolution.

- overwrite:

  Logical scalar. If `FALSE` (default), existing non-`NA` values in
  `data$polity_code` are preserved (`"preserved"`) and only `NA` (or
  blank) rows are resolved. If `TRUE`, every row is re-resolved.

## Value

A tibble with the same number of rows as `data`, carrying `polity_code`
(`character`) and `polity_resolution_status` (`character`). When
`polity_code` is absent from `data`, `polity_code` and
`polity_resolution_status` are prepended as the first two columns; when
`polity_code` already exists, it is updated in place with
`polity_resolution_status` positioned immediately after it.

## Details

For each row slated for resolution (all rows when `overwrite = TRUE` or
when `polity_code` is absent; only rows with missing/blank `polity_code`
when `overwrite = FALSE`), `resolve_diga_polities()` applies four steps:

1.  **Footnote cleanup**: leading and trailing yearbook footnote markers
    (e.g. `"1)"`, `"a)"`) are stripped via the same helper used by
    [`read_diga_crop_export()`](https://eduaguilera.github.io/whep/reference/read_diga_crop_export.md),
    keeping parenthesised territorial qualifiers such as
    `"Taiwan (Formosa)"` or `"China (22 provinces)"` intact.

2.  **Non-polity aggregate detection**: continent headings,
    world/hemisphere totals, and regional aggregates from
    [`polity_aggregate_drop_list()`](https://eduaguilera.github.io/whep/reference/polity_aggregate_drop_list.md)
    plus historical yearbook total headings (such as `"Totals"`,
    `"General totals"`, `"NORTH. HEMIS. -- Totals"`,
    `"WORLD TOTAL (excl. U.S.S.R.)"`, `"N. & CENT. AMERICA"`, and
    `"AFRICA (concluded)"`) are classified as
    `polity_resolution_status == "non_polity_aggregate"` with
    `polity_code = NA_character_` without entering country resolution.

3.  **Source namespace inference**: when `source = NULL`, per-row
    publication identifiers are read from the first present column among
    `source_slug`, `source_book`, and `source` (or the `<slug>/...`
    prefix of `ref` / `_ref`). Known
    [polity_label_aliases](https://eduaguilera.github.io/whep/reference/polity_label_aliases.md)
    namespaces pass through verbatim; `iia-*` slugs map to `"iia"`,
    `fao-crops-1949*` / `fao-1952*` slugs map to `"fao1952"`, and
    unrecognised or missing slugs fall back to unscoped resolution
    (`NULL`).

4.  **Year- and range-aware resolution**:

    - Rows with a scalar integer `year` resolve at that year via
      [`resolve_polity_label()`](https://eduaguilera.github.io/whep/reference/resolve_polity_label.md)
      with `back_cast = FALSE`.

    - Rows whose scalar `year` is `NA` but carry a complete `year_start`
      to `year_end` span (such as split agricultural seasons `"1933-34"`
      or pre-war averages `"1934-38"`) are evaluated at every year in
      `year_start:year_end`. A `polity_code` is assigned **only** when
      every year in the span resolves to the exact same non-`NA` live
      polity; ranges spanning a territorial change or partial alias
      coverage remain `NA_character_` (`"unmapped"`).

    - Rows with neither a scalar year nor a complete range (or when
      `year_col = NULL`) use yearless
      [`resolve_polity_label()`](https://eduaguilera.github.io/whep/reference/resolve_polity_label.md),
      which resolves only unambiguous single-period polities and
      year-unbounded aliases.

Every row receives one of four `polity_resolution_status` values:

- `"preserved"`: `overwrite = FALSE` and an existing non-`NA`
  `polity_code` was kept unchanged.

- `"resolved"`: resolved to a single live WHEP `polity_code`.

- `"non_polity_aggregate"`: recognised continent, world/hemisphere
  total, or macro-regional heading (`polity_code` is `NA_character_`).

- `"unmapped"`: blank/missing label, unrecognised territory or sub-row,
  or multi-year range crossing a boundary transition (`polity_code` is
  `NA_character_`).

When starting from
[`read_diga_crop_export()`](https://eduaguilera.github.io/whep/reference/read_diga_crop_export.md)
or
[`read_diga_exports_dir()`](https://eduaguilera.github.io/whep/reference/read_diga_exports_dir.md)
on tables containing `split_year` or `multi_year` periods (where scalar
`year` is `NA_integer_`), pass `resolve_polity = FALSE` upstream or set
`overwrite = TRUE` so range-aware and source-scoped resolution applies
to every row rather than preserving yearless upstream matches.

## See also

[`read_diga_crop_export()`](https://eduaguilera.github.io/whep/reference/read_diga_crop_export.md),
[`read_diga_exports_dir()`](https://eduaguilera.github.io/whep/reference/read_diga_exports_dir.md),
[`map_diga_crops_to_items()`](https://eduaguilera.github.io/whep/reference/map_diga_crops_to_items.md),
[`resolve_polity_label()`](https://eduaguilera.github.io/whep/reference/resolve_polity_label.md),
[`polity_aggregate_drop_list()`](https://eduaguilera.github.io/whep/reference/polity_aggregate_drop_list.md),
[whep_polity_columns](https://eduaguilera.github.io/whep/reference/whep_polity_columns.md).

## Examples

``` r
obs <- tibble::tribble(
  ~territory,                     ~year, ~year_start, ~year_end, ~source_slug,
  "Albania",                      1938L, 1938L,       1938L,     "iia-1938-39",
  "Germany 1)",                   NA,    1928L,       1932L,     "iia-1938-39",
  "Germany",                      NA,    1934L,       1938L,     "fao-crops-1949",
  "U. of S. Africa",              1948L, 1948L,       1948L,     "fao-crops-1949",
  "WORLD TOTAL (excl. U.S.S.R.)", 1948L, 1948L,       1948L,     "fao-crops-1949"
)
resolve_diga_polities(obs)
#> # A tibble: 5 × 7
#>   polity_code   polity_resolution_status territory      year year_start year_end
#>   <chr>         <chr>                    <chr>         <int>      <int>    <int>
#> 1 ALB-1913-2025 resolved                 Albania        1938       1938     1938
#> 2 DEU-1920-1938 resolved                 Germany 1)       NA       1928     1932
#> 3 NA            unmapped                 Germany          NA       1934     1938
#> 4 ZAF-1910-2025 resolved                 U. of S. Afr…  1948       1948     1948
#> 5 NA            non_polity_aggregate     WORLD TOTAL …  1948       1948     1948
#> # ℹ 1 more variable: source_slug <chr>
```
