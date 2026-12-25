# Summarize manure allocation fates and reconcile total mass.

Aggregates manure allocation rows from
[`allocate_manure_to_land()`](https://eduaguilera.github.io/whep/reference/allocate_manure_to_land.md)
or
[`build_livestock_nutrient_flows()`](https://eduaguilera.github.io/whep/reference/build_livestock_nutrient_flows.md)
by land-use fate (`Cropland`, `Grassland`, `Forest_Natural`, `Disposal`,
`Unallocated`) and separates agricultural N inputs (`Cropland` +
`Grassland`) from non-agricultural fates (`Forest_Natural` +
`Disposal` + `Unallocated`). Optionally reconciles the fate ledger
against the field-available manure table from
[`apply_management_losses()`](https://eduaguilera.github.io/whep/reference/apply_management_losses.md),
proving that `ag_n + non_ag_n == field_available_n` within `tol`
(whep#391).

## Usage

``` r
summarize_manure_fates(
  applied,
  group_by = c("year", "territory"),
  field_available = NULL,
  tol = 1e-12
)
```

## Arguments

- applied:

  A tibble from
  [`allocate_manure_to_land()`](https://eduaguilera.github.io/whep/reference/allocate_manure_to_land.md),
  or the named list returned by
  [`build_livestock_nutrient_flows()`](https://eduaguilera.github.io/whep/reference/build_livestock_nutrient_flows.md)
  (whose `applied` element is extracted automatically). Must contain
  `land_use` and `applied_n`.

- group_by:

  Optional character vector of grouping columns present in `applied`
  (default `c("year", "territory")`). Pass `NULL` for a single overall
  summary row.

- field_available:

  Optional reference tibble of field-available manure (for example from
  [`apply_management_losses()`](https://eduaguilera.github.io/whep/reference/apply_management_losses.md))
  containing `applied_n` and every column in `group_by`. When supplied,
  adds `field_available_n`, `field_available_diff_n`, and logical
  `balanced`.

- tol:

  Positive numeric scalar tolerance (default `1e-12`) for the
  reconciliation check.

## Value

A tibble with any `group_by` columns plus `cropland_n`, `grassland_n`,
`forest_natural_n`, `disposal_n`, `unallocated_n`, `ag_n`, `non_ag_n`,
`total_n`, `over_cap_n`, `reconciliation_diff_n`, carbon and
volatile-solids totals (`ag_c`, `non_ag_c`, `total_c`, `ag_vs`,
`non_ag_vs`, `total_vs`) when present, and `field_available_n`,
`field_available_diff_n`, and `balanced` when `field_available` is
supplied.

## Examples

``` r
applied <- tibble::tribble(
  ~year, ~territory, ~sub_territory, ~stream, ~manure_type,
  ~applied_n, ~applied_c, ~applied_vs,
  2020L, "203", NA, "collected", "Solid", 110, 1100, 55,
  2020L, "203", NA, "grazing", "Excreta", 20, 380, 12
)
crops <- tibble::tribble(
  ~year, ~territory, ~sub_territory, ~crop, ~manure_n_receptivity, ~crop_n_cap,
  2020L, "203", NA, "44", 6, 50,
  2020L, "203", NA, "15", 4, 30
)
alloc <- suppressWarnings(allocate_manure_to_land(
  applied,
  list(crops = crops),
  options = list(
    disposal_method = "split_fates",
    residual_fate_shares = c(
      cropland = 0.25,
      grassland = 0.25,
      forest_natural = 0.3,
      disposal = 0.2
    )
  )
))
summarize_manure_fates(alloc, field_available = applied)
#> # A tibble: 1 × 21
#>    year territory cropland_n grassland_n forest_natural_n disposal_n
#>   <int> <chr>          <dbl>       <dbl>            <dbl>      <dbl>
#> 1  2020 203             99.5        23.5              4.2        2.8
#> # ℹ 15 more variables: unallocated_n <dbl>, ag_n <dbl>, non_ag_n <dbl>,
#> #   total_n <dbl>, over_cap_n <dbl>, reconciliation_diff_n <dbl>, ag_c <dbl>,
#> #   non_ag_c <dbl>, total_c <dbl>, ag_vs <dbl>, non_ag_vs <dbl>,
#> #   total_vs <dbl>, field_available_n <dbl>, field_available_diff_n <dbl>,
#> #   balanced <lgl>
```
