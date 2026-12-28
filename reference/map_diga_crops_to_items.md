# Map dig-a crop slugs onto WHEP item codes

Joins `item_prod_code`, `item_cbs_code`, `mapping_type`, and
`basis_note` from the `dig-a` crop bridge onto a tibble returned by
[`read_diga_crop_export()`](https://eduaguilera.github.io/whep/reference/read_diga_crop_export.md),
[`read_diga_exports_dir()`](https://eduaguilera.github.io/whep/reference/read_diga_exports_dir.md),
or a compatible raw `dig-a` crop table.

Publication-scoped bridge entries (such as `"m"`, `"s"`, and `"t"` for
`"fao-crops-1949"` Table 12) are matched first against `source_slug`
(either passed explicitly or read per row from `data$source_slug`),
falling back to unscoped bridge rows (`source_slug = NA_character_`)
only when no scoped entry matches. A scoped override takes precedence
even when it maps a crop to `"unmapped"`.

All input rows are preserved: crops absent from `bridge`, missing crop
values, and explicitly unmapped slugs (such as `"mulberry"`,
`"raisins"`, and `"figs: production"`) retain `NA_integer_` codes and
`mapping_type == "unmapped"` rather than being dropped. No unit or
mass-basis conversions are applied. Attach human-readable item names
downstream with
[`add_item_prod_name()`](https://eduaguilera.github.io/whep/reference/add_item_prod_name.md)
or
[`add_item_cbs_name()`](https://eduaguilera.github.io/whep/reference/add_item_cbs_name.md).

## Usage

``` r
map_diga_crops_to_items(
  data,
  bridge = NULL,
  crop_col = NULL,
  source_slug = NULL
)
```

## Arguments

- data:

  A data frame or tibble containing a `dig-a` crop slug column
  (typically output from
  [`read_diga_crop_export()`](https://eduaguilera.github.io/whep/reference/read_diga_crop_export.md)
  or
  [`read_diga_exports_dir()`](https://eduaguilera.github.io/whep/reference/read_diga_exports_dir.md)).

- bridge:

  Optional data frame overriding the default bridge table from
  [`read_diga_crop_bridge()`](https://eduaguilera.github.io/whep/reference/read_diga_crop_bridge.md).
  Must contain columns `diga_crop`, `item_prod_code`, `item_cbs_code`,
  `mapping_type`, and `basis_note` (optionally `source_slug`), and pass
  the same key-uniqueness and
  [items_prod_full](https://eduaguilera.github.io/whep/reference/items_prod_full.md)
  foreign-key checks.

- crop_col:

  Optional character scalar naming the crop-slug column in `data`. When
  `NULL` (default), resolves unambiguously to `"item"` (the schema
  returned by
  [`read_diga_crop_export()`](https://eduaguilera.github.io/whep/reference/read_diga_crop_export.md)
  and
  [`read_diga_exports_dir()`](https://eduaguilera.github.io/whep/reference/read_diga_exports_dir.md))
  or `"crop"` (raw `dig-a` long CSVs), aborting if neither or both
  columns are present.

- source_slug:

  Optional character scalar forcing a publication scope (e.g.
  `"fao-crops-1949"`) for every row of `data`. When `NULL` (default),
  uses `data$source_slug` per row when present, or unscoped matching
  only when `data` has no `source_slug` column.

## Value

A tibble with the same number of rows as `data` and four appended
columns: `item_prod_code` (`integer`), `item_cbs_code` (`integer`),
`mapping_type` (`character`), and `basis_note` (`character`).

## See also

[`read_diga_crop_bridge()`](https://eduaguilera.github.io/whep/reference/read_diga_crop_bridge.md),
[`read_diga_crop_export()`](https://eduaguilera.github.io/whep/reference/read_diga_crop_export.md),
[`read_diga_exports_dir()`](https://eduaguilera.github.io/whep/reference/read_diga_exports_dir.md),
[`add_item_prod_name()`](https://eduaguilera.github.io/whep/reference/add_item_prod_name.md),
[`add_item_cbs_name()`](https://eduaguilera.github.io/whep/reference/add_item_cbs_name.md).

## Examples

``` r
obs <- tibble::tibble(
  polity_code = c("ALB-1913-2025", "JPN-1895-1945"),
  item = c("maize", "mulberry"),
  year = c(1938L, 1938L),
  variable = c("area", "production"),
  value = c(93, 208)
)
map_diga_crops_to_items(obs)
#> # A tibble: 2 × 9
#>   polity_code   item      year variable   value item_prod_code item_cbs_code
#>   <chr>         <chr>    <int> <chr>      <dbl>          <int>         <int>
#> 1 ALB-1913-2025 maize     1938 area          93             56          2514
#> 2 JPN-1895-1945 mulberry  1938 production   208             NA            NA
#> # ℹ 2 more variables: mapping_type <chr>, basis_note <chr>
```
