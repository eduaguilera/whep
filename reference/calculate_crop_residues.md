# Estimate crop above-ground residue biomass.

Estimates crop residue dry matter from production and area using an
ensemble of an IPCC 2019 linear model and a `bio_coefs` residue:product
ratio. The irrigation and modern-variety adjustments activate only when
their driver columns are present in `x`.

## Usage

``` r
calculate_crop_residues(
  x,
  method = c("ensemble", "ipcc", "ratio"),
  weights = list(w_ipcc = 0.5),
  residue_anchor = c("ensemble", "cbs_anchored"),
  ipcc_crop_scope = c("core", "extended")
)
```

## Arguments

- x:

  A tibble with `item_prod_code`, `production_t` (fresh matter) and
  `area_ha`. Optional `water_regime` (`"Irrigated"`, `"Rainfed"` or
  `"Mixed"`; any other value, including `NA`, aborts) enables the
  irrigation adjustment; optional `year` plus `region_hanpp` enable the
  modern-variety adjustment.

- method:

  Residue method: `"ensemble"` (default, weighted IPCC + ratio),
  `"ipcc"` (IPCC linear only) or `"ratio"` (`bio_coefs` ratio only).

- weights:

  Named list; `w_ipcc` is the IPCC weight in the ensemble (0-1, default
  0.5), used only when `method = "ensemble"`.

- residue_anchor:

  How sugar cane (`156`) and oil palm fruit (`254`) residues are priced:
  `"ensemble"` (default, keeps `method` unchanged for all crops) or
  `"cbs_anchored"` (replaces those two crops with the commodity-balance
  field-measurement anchors from
  [`get_primary_residues()`](https://eduaguilera.github.io/whep/reference/get_primary_residues.md):
  0.14 t DM per t fresh sugar cane stalk, Hassuani, da Silva & Neves
  2005, Proc. ISSCT 25, p. 394; and 60 Mt DM / 83.09 Mt fresh oil palm
  fruit bunches, Agensi Inovasi Malaysia 2013, National Biomass Strategy
  2020, Exhibit 1; whep#1653). Recorded in `method_residue_anchor`.

- ipcc_crop_scope:

  Which `ipcc_crop_mapping` items enter the IPCC linear residue model:
  `"core"` (default, keeps the 62 `crop_group = "Other"` rows added in
  whep#1437 at `ipcc_crop = NA` so published values stay unchanged) or
  `"extended"` (fills missing `ipcc_crop` from `ipcc_crop_extended`:
  `Cotton`, `Other_fiber`, `Permanent_crops`, `Fodder_crops`,
  `Vegetables`; whep#1498). Note that `Cotton`, `Other_fiber`,
  `Permanent_crops` and `Vegetables` carry `assumed, unverified` lines
  in `ipcc_residue_coefs`, and only `Fodder_crops` cites IPCC
  (2006/2019) Table 11.2. Recorded in `method_ipcc_crop_scope`.

## Value

The input tibble with `product_dm_t`, `yield_dm_t_ha`, `residue_dm_t`,
`method_residue`, `method_residue_anchor`, `method_ipcc_crop_scope` and
`method_residue_group`. The latter is `"ipcc_group"` for an item with an
IPCC crop group, and `"unmapped_uncorrected"` for one without: that item
gets no irrigation or modern-variety residue correction (both are keyed
on the crop group), which is not the same as a correction that was
computed and found to be 1.

## Examples

``` r
calculate_crop_residues(
  tibble::tibble(item_prod_code = "15", production_t = 100, area_ha = 40)
)
#> # A tibble: 1 × 10
#>   item_prod_code production_t area_ha product_dm_t yield_dm_t_ha
#>   <chr>                 <dbl>   <dbl>        <dbl>         <dbl>
#> 1 15                      100      40         87.9          2.20
#> # ℹ 5 more variables: method_residue_group <chr>, residue_dm_t <dbl>,
#> #   method_residue <chr>, method_residue_anchor <chr>,
#> #   method_ipcc_crop_scope <chr>
```
