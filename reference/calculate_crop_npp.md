# Estimate total crop net primary production.

Assembles total crop net primary production (product plus residue plus
root dry matter) by running
[`calculate_crop_residues()`](https://eduaguilera.github.io/whep/reference/calculate_crop_residues.md)
then
[`calculate_crop_roots()`](https://eduaguilera.github.io/whep/reference/calculate_crop_roots.md).

## Usage

``` r
calculate_crop_npp(
  x,
  residue_method = "ensemble",
  root_method = "ensemble",
  weights = list(w_ipcc = 0.5, w_ref = 0.5),
  root_irrigation = "except_paddy",
  residue_anchor = c("ensemble", "cbs_anchored"),
  unmapped_root_n = c("wheat_reference", "uncorrected"),
  ipcc_crop_scope = c("core", "extended")
)
```

## Arguments

- x:

  A tibble with `item_prod_code`, `production_t` and `area_ha`, plus any
  optional adjustment columns used by the residue and root steps.

- residue_method:

  Residue method passed to
  [`calculate_crop_residues()`](https://eduaguilera.github.io/whep/reference/calculate_crop_residues.md).

- root_method:

  Root method passed to
  [`calculate_crop_roots()`](https://eduaguilera.github.io/whep/reference/calculate_crop_roots.md).

- weights:

  Named list of ensemble weights; `w_ipcc` for residues and `w_ref` for
  roots (each 0-1, default 0.5).

- root_irrigation:

  Irrigated root:shoot scope passed to
  [`calculate_crop_roots()`](https://eduaguilera.github.io/whep/reference/calculate_crop_roots.md)
  as `irrigation`.

- residue_anchor:

  Residue anchor option passed to
  [`calculate_crop_residues()`](https://eduaguilera.github.io/whep/reference/calculate_crop_residues.md):
  `"ensemble"` (default) or `"cbs_anchored"`.

- unmapped_root_n:

  Unmapped-crop root nitrogen-response option passed to
  [`calculate_crop_roots()`](https://eduaguilera.github.io/whep/reference/calculate_crop_roots.md):
  `"wheat_reference"` (default) or `"uncorrected"`.

- ipcc_crop_scope:

  IPCC crop-mapping scope passed to
  [`calculate_crop_residues()`](https://eduaguilera.github.io/whep/reference/calculate_crop_residues.md)
  and
  [`calculate_crop_roots()`](https://eduaguilera.github.io/whep/reference/calculate_crop_roots.md):
  `"core"` (default) or `"extended"` (whep#1498).

## Value

The input tibble with `product_dm_t`, `yield_dm_t_ha`, `residue_dm_t`,
`root_dm_t`, `crop_npp_dm_t`, `method_residue`, `method_residue_anchor`,
`method_ipcc_crop_scope`, `method_residue_group`, `method_root` and
`method_root_n_group`.

## Examples

``` r
calculate_crop_npp(
  tibble::tibble(item_prod_code = "15", production_t = 100, area_ha = 40)
)
#> # A tibble: 1 × 14
#>   item_prod_code production_t area_ha product_dm_t yield_dm_t_ha
#>   <chr>                 <dbl>   <dbl>        <dbl>         <dbl>
#> 1 15                      100      40         87.9          2.20
#> # ℹ 9 more variables: method_residue_group <chr>, residue_dm_t <dbl>,
#> #   method_residue <chr>, method_residue_anchor <chr>,
#> #   method_ipcc_crop_scope <chr>, method_root_n_group <chr>, root_dm_t <dbl>,
#> #   method_root <chr>, crop_npp_dm_t <dbl>
```
