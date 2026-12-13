# Add a final-demand product-area stage to footprints.

Split footprint rows by the polity that supplied the final-demand
product, using shares from `y_mat`. This preserves the standard
footprint totals while adding a FABIO-viewer style phase: origin product
-\> product/supplier polity -\> product -\> final-demand polity.

This is a compact global-view helper. It does not recompute the full
origin-sector by product-sector Leontief cube. Instead, each existing
footprint row is allocated over the product-polity shares observed in
final demand for the same `target_polity_code`, `target_fd`, and
`target_item`.

## Usage

``` r
add_footprint_product_stage(
  footprints,
  y_mat,
  labels,
  fd_labels,
  max_product_areas = 5,
  other_area_name = "Other",
  min_share = 0
)
```

## Arguments

- footprints:

  Footprint table from
  [`compute_footprint()`](https://eduaguilera.github.io/whep/reference/compute_footprint.md)
  with `target_polity_code`, `target_item`, `target_fd`, and `value`.

- y_mat:

  Final demand matrix from
  [`build_io_model()`](https://eduaguilera.github.io/whep/reference/build_io_model.md).

- labels:

  Tibble mapping Y rows to `polity_code` and `item_cbs_code`.

- fd_labels:

  Tibble mapping Y columns to `polity_code` and `fd_col`.

- max_product_areas:

  Maximum number of supplier/product polities to keep separately for
  each final-demand polity, item, and demand category. Smaller supplier
  polities are grouped into `other_area_name`.

- other_area_name:

  Label for grouped supplier/product polities.

- min_share:

  Drop split paths smaller than this percentage of the total input
  footprint value. Use 0 to keep all split paths.

## Value

`footprints` with `product_polity_code`, `product_polity_name`,
`product_polity_has_geometry`, `product_area_name`, `product_item`, and
`product_share` columns. `value` is replaced by the split path value.

## Examples

``` r
# One footprint row of 100, split over the two polities that supply item 20
# to the final demand of ARM-1991-2025 in the shares observed in `y_mat`
# (80 / 20).
footprints <- tibble::tibble(
  origin_polity_code = "ARM-1991-2025",
  origin_item = 10L,
  target_polity_code = "ARM-1991-2025",
  target_polity_name = "Armenia",
  target_item = 20L,
  target_fd = "food",
  value = 100
)

add_footprint_product_stage(
  footprints = footprints,
  y_mat = Matrix::Matrix(c(80, 20), nrow = 2, sparse = TRUE),
  labels = tibble::tibble(
    polity_code = c("ARM-1991-2025", "AFG-1919-2025"),
    item_cbs_code = c(20L, 20L)
  ),
  fd_labels = tibble::tibble(polity_code = "ARM-1991-2025", fd_col = "food")
) |>
  dplyr::select(origin_item, product_polity_code, product_share, value)
#> # A tibble: 2 × 4
#>   origin_item product_polity_code product_share value
#>         <int> <chr>                       <dbl> <dbl>
#> 1          10 ARM-1991-2025                 0.8    80
#> 2          10 AFG-1919-2025                 0.2    20
```
