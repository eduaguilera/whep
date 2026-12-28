# Read the dig-a crop-to-WHEP item bridge table

Reads the packaged concordance table
`inst/extdata/harmonization/diga_crop_bridge.csv` (or a user-supplied
CSV at `path`) mapping `dig-a` historical crop slugs (from `iia-1938-39`
and `fao-crops-1949`) onto WHEP
[items_prod_full](https://eduaguilera.github.io/whep/reference/items_prod_full.md)
primary production (`item_prod_code`) and commodity balance sheet
(`item_cbs_code`) codes.

Entries with `source_slug = NA_character_` apply across all `dig-a`
publications, whereas entries carrying a non-missing `source_slug` (such
as `"fao-crops-1949"` for Table 12 inline codes `"m"`, `"s"`, and `"t"`)
are scoped to that publication so ambiguous short codes never leak
across books.

The table is a pure mechanical lookup bridge: it never applies unit or
basis conversions (such as paddy-to-milled rice, in-shell-to-shelled
groundnut, dried-to-fresh fruit, or wine-to-grape equivalents). Basis
distinctions and partial/composite scopes are documented explicitly in
`mapping_type` and `basis_note`.

## Usage

``` r
read_diga_crop_bridge(path = NULL, source_slug = NULL)
```

## Arguments

- path:

  Optional character scalar giving a custom CSV path. When `NULL`
  (default), reads `inst/extdata/harmonization/diga_crop_bridge.csv`
  from the installed `whep` package. Custom CSVs may omit `source_slug`,
  in which case all rows are treated as unscoped (`NA_character_`).

- source_slug:

  Optional character scalar naming a `dig-a` publication slug (e.g.
  `"iia-1938-39"`, `"fao-crops-1949"`). When `NULL` (default), returns
  the full concordance table with unique `(diga_crop, source_slug)`
  keys. When supplied, resolves scoped entries for that publication
  together with unscoped defaults (scoped rows taking precedence),
  returning one unique row per `diga_crop`.

## Value

A tibble with columns:

- `diga_crop`: character crop slug (non-missing; unique per
  `(diga_crop, source_slug)`, and strictly unique when `source_slug` is
  supplied).

- `source_slug`: character `dig-a` publication scope, or `NA_character_`
  for unscoped entries valid across publications.

- `item_prod_code`: integer WHEP primary production item code from
  [items_prod_full](https://eduaguilera.github.io/whep/reference/items_prod_full.md),
  or `NA_integer_` when unmapped or composite with no single code.

- `item_cbs_code`: integer WHEP commodity balance sheet item code from
  [items_prod_full](https://eduaguilera.github.io/whep/reference/items_prod_full.md),
  or `NA_integer_` when unmapped.

- `item_prod_name`: character canonical name from
  [items_prod_full](https://eduaguilera.github.io/whep/reference/items_prod_full.md),
  or `NA_character_` when unmapped.

- `mapping_type`: character mapping classification: `"exact"`,
  `"aggregate"`, or `"unmapped"`.

- `basis_note`: character note recording the source table, physical
  basis, area-overlap caveats, or reason for unmapped/aggregate status.

## See also

[`map_diga_crops_to_items()`](https://eduaguilera.github.io/whep/reference/map_diga_crops_to_items.md),
[`read_diga_crop_export()`](https://eduaguilera.github.io/whep/reference/read_diga_crop_export.md),
[`read_diga_exports_dir()`](https://eduaguilera.github.io/whep/reference/read_diga_exports_dir.md),
[items_prod_full](https://eduaguilera.github.io/whep/reference/items_prod_full.md).

## Examples

``` r
bridge <- read_diga_crop_bridge()
bridge
#> # A tibble: 72 × 7
#>    diga_crop             source_slug item_prod_code item_cbs_code item_prod_name
#>    <chr>                 <chr>                <int>         <int> <chr>         
#>  1 abaca (manila fiber)  NA                     809          2666 Abaca, manila…
#>  2 bananas               NA                     486          2615 Bananas       
#>  3 barley                NA                      44          2513 Barley        
#>  4 beans                 NA                     176          2546 Beans, dry    
#>  5 broad beans           NA                     181          2549 Broad beans a…
#>  6 cacao                 NA                     661          2633 Cocoa beans   
#>  7 cacao: area in selec… NA                     661          2633 Cocoa beans   
#>  8 cacao: production     NA                     661          2633 Cocoa beans   
#>  9 cassava               NA                     125          2532 Cassava, fresh
#> 10 chick-peas            NA                     191          2549 Chick peas, d…
#> # ℹ 62 more rows
#> # ℹ 2 more variables: mapping_type <chr>, basis_note <chr>

fao_bridge <- read_diga_crop_bridge(source_slug = "fao-crops-1949")
fao_bridge
#> # A tibble: 72 × 7
#>    diga_crop             source_slug item_prod_code item_cbs_code item_prod_name
#>    <chr>                 <chr>                <int>         <int> <chr>         
#>  1 abaca (manila fiber)  NA                     809          2666 Abaca, manila…
#>  2 bananas               NA                     486          2615 Bananas       
#>  3 barley                NA                      44          2513 Barley        
#>  4 beans                 NA                     176          2546 Beans, dry    
#>  5 broad beans           NA                     181          2549 Broad beans a…
#>  6 cacao                 NA                     661          2633 Cocoa beans   
#>  7 cacao: area in selec… NA                     661          2633 Cocoa beans   
#>  8 cacao: production     NA                     661          2633 Cocoa beans   
#>  9 cassava               NA                     125          2532 Cassava, fresh
#> 10 chick-peas            NA                     191          2549 Chick peas, d…
#> # ℹ 62 more rows
#> # ℹ 2 more variables: mapping_type <chr>, basis_note <chr>
```
