# Read the dig-a crop-to-WHEP item bridge table

Reads the packaged concordance table
`inst/extdata/harmonization/diga_crop_bridge.csv` (or a user-supplied
CSV at `path`) mapping `dig-a` historical crop slugs (e.g. from
`iia-1938-39`) onto WHEP
[items_prod_full](https://eduaguilera.github.io/whep/reference/items_prod_full.md)
primary production (`item_prod_code`) and commodity balance sheet
(`item_cbs_code`) codes.

The table is a pure mechanical lookup bridge: it never applies unit or
basis conversions (such as paddy-to-milled rice, in-shell-to-shelled
groundnut, or wine-to-grape equivalents). Basis distinctions and
partial/composite scopes are documented explicitly in `mapping_type` and
`basis_note`.

## Usage

``` r
read_diga_crop_bridge(path = NULL)
```

## Arguments

- path:

  Optional character scalar giving a custom CSV path. When `NULL`
  (default), reads `inst/extdata/harmonization/diga_crop_bridge.csv`
  from the installed `whep` package.

## Value

A tibble with one unique row per `diga_crop` and columns:

- `diga_crop`: character crop slug (unique, non-missing).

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
#> # A tibble: 30 × 6
#>    diga_crop item_prod_code item_cbs_code item_prod_name mapping_type basis_note
#>    <chr>              <int>         <int> <chr>          <chr>        <chr>     
#>  1 barley                44          2513 Barley         exact        IIA Table…
#>  2 beans                176          2546 Beans, dry     exact        IIA Table…
#>  3 cacao                661          2633 Cocoa beans    exact        IIA Table…
#>  4 coffee               656          2630 Coffee, green  exact        IIA Table…
#>  5 cotton               767          2661 Cotton lint, … exact        IIA Table…
#>  6 cotton_s…            329          2559 Cotton seed    exact        IIA Table…
#>  7 flax_fib…            771          2664 Flax, raw or … exact        IIA Table…
#>  8 groundnut            242          2552 Groundnuts, e… exact        IIA Table…
#>  9 hemp_fib…            777          2664 True hemp, ra… exact        IIA Table…
#> 10 hemp_seed            336          2570 Hempseed       exact        IIA Table…
#> # ℹ 20 more rows
```
