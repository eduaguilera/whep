# Return live-animal whole-body nutrient composition

Loads and validates the curated whole-body live-animal nutrient table
(`inst/extdata/coefs/live_animal_nutrients.csv`) covering every
live-animal item in
[items_full](https://eduaguilera.github.io/whep/reference/items_full.md)
(`Cat_1 == "Live animals"`, 22 items). Existing
[items_full](https://eduaguilera.github.io/whep/reference/items_full.md)
and
[biomass_coefs](https://eduaguilera.github.io/whep/reference/biomass_coefs.md)
defaults remain unchanged under standing methodological Policy 18 until
expert sign-off on downstream integration.

All 12 sourced rows report elemental nitrogen (`n_kg_per_kg`), elemental
phosphorus (`p_kg_per_kg`), and elemental potassium (`k_kg_per_kg`) in
kg per kg of full live body weight (`gut_contents_included = TRUE`)
verified directly from Statistics Netherlands (Van der Most and Van
Bruggen, 2025, *Dierlijke mest en mineralen 2024*, Table 3.2.1 for
grazing animals and Table 4.2.1 for housed animals; elemental g/kg live
weight divided by 1000). Underlying pig updates come from Royer and
Bikker (2025, Wageningen Livestock Research Public Report 1554,
[doi:10.18174/688160](https://doi.org/10.18174/688160) , live-weight
basis including gut fill), and laying-hen crude protein and crude fat
(`protein_kg_per_kg = 0.1916`, `fat_kg_per_kg = 0.1571`, whole hen with
feathers and gut contents) come from van Eck et al. (2024, *Poultry
Science* 103(11):104124,
[doi:10.1016/j.psj.2024.104124](https://doi.org/10.1016/j.psj.2024.104124)
, Table 8, White breed laying weeks 20-75 mean), which is the primary
source CBS Table 4.2.1 converts via `CP / 6.25` to `30.7 g N/kg`.

Published empty-body (gut-free) proximate compositions for cattle
(Lancaster, 2022,
[doi:10.3390/ani12243554](https://doi.org/10.3390/ani12243554) , Table
4: 40.51% DM, 18.16% CP, 18.03% fat of empty body weight) and pigs
(Ruiz-Ascacibar et al., 2019,
[doi:10.1017/S1751731118000770](https://doi.org/10.1017/S1751731118000770)
, Table 1: 16.5-17.3% CP and 16.3-22.1% fat at 87 kg empty body weight)
are intentionally not mixed into live-weight rows without an explicit
gut-fill conversion policy; `dm_kg_per_kg`, `protein_kg_per_kg`, and
`fat_kg_per_kg` remain `NA` where no live-weight source has been
verified.

The 10 species without a verified live-weight source (buffaloes, geese,
asses, mules, camels, other camelids, other rodents, bees, game, and
animals live nes) are kept explicit with
`coverage_status = "unsourced"`, `borrowed_from = NA`, and `NA` nutrient
columns rather than silently borrowing from a relative.

## Usage

``` r
get_live_animal_nutrients(item_cbs = NULL, include_unsourced = TRUE)
```

## Arguments

- item_cbs:

  Optional character vector of WHEP live-animal `item_cbs` names to
  filter to. When `NULL` (default), returns all live-animal items.
  Aborts if any supplied value is `NA` or not a live-animal item in
  [items_full](https://eduaguilera.github.io/whep/reference/items_full.md).

- include_unsourced:

  Logical scalar. If `TRUE` (default), keeps unsourced live-animal rows
  with `NA` nutrient values; if `FALSE`, returns only rows with
  `coverage_status == "sourced"`.

## Value

A tibble with one row per selected WHEP live-animal item containing
`item_cbs`, `item_cbs_code`, converted concentrations (`n_kg_per_kg`,
`p_kg_per_kg`, `k_kg_per_kg`, `dm_kg_per_kg`, `protein_kg_per_kg`,
`fat_kg_per_kg`), raw published audit columns (`raw_n_value`,
`raw_p_value`, `raw_k_value`, `raw_mineral_unit`, `raw_protein_value`,
`raw_fat_value`, `raw_proximate_unit`, `ref_live_weight_kg`), and
provenance fields (`gut_contents_included`, `coverage_status`,
`borrowed_from`, `source`, `source_table`, `source_row`, `source_url`,
`notes`).

## Examples

``` r
get_live_animal_nutrients(include_unsourced = FALSE)
#> # A tibble: 12 × 24
#>    item_cbs       item_cbs_code n_kg_per_kg p_kg_per_kg k_kg_per_kg dm_kg_per_kg
#>    <chr>                  <int>       <dbl>       <dbl>       <dbl>        <dbl>
#>  1 Cattle, dairy            960      0.0225     0.0074      0.002             NA
#>  2 Cattle, non-d…           961      0.0225     0.0074      0.002             NA
#>  3 Sheep                    976      0.025      0.0078      0.0017            NA
#>  4 Goats                   1016      0.024      0.0079      0.0017            NA
#>  5 Pigs                    1049      0.025      0.00525     0.00228           NA
#>  6 Hogs                    1051      0.025      0.00535     0.00208           NA
#>  7 Chickens, lay…          1052      0.0307     0.006       0.00185           NA
#>  8 Chickens, bro…          1053      0.0283     0.00443     0.0024            NA
#>  9 Ducks                   1068      0.0295     0.00507     0.00249           NA
#> 10 Turkeys                 1079      0.033      0.005       0.00204           NA
#> 11 Horses                  1096      0.0299     0.0075      0.002             NA
#> 12 Rabbits and h…          1140      0.0283     0.00518     0.002             NA
#> # ℹ 18 more variables: protein_kg_per_kg <dbl>, fat_kg_per_kg <dbl>,
#> #   raw_n_value <dbl>, raw_p_value <dbl>, raw_k_value <dbl>,
#> #   raw_mineral_unit <chr>, raw_protein_value <dbl>, raw_fat_value <dbl>,
#> #   raw_proximate_unit <chr>, ref_live_weight_kg <dbl>,
#> #   gut_contents_included <lgl>, coverage_status <chr>, borrowed_from <chr>,
#> #   source <chr>, source_table <chr>, source_row <chr>, source_url <chr>,
#> #   notes <chr>
get_live_animal_nutrients(item_cbs = c("Cattle, dairy", "Pigs", "Buffaloes"))
#> # A tibble: 3 × 24
#>   item_cbs      item_cbs_code n_kg_per_kg p_kg_per_kg k_kg_per_kg dm_kg_per_kg
#>   <chr>                 <int>       <dbl>       <dbl>       <dbl>        <dbl>
#> 1 Buffaloes               946     NA         NA          NA                 NA
#> 2 Cattle, dairy           960      0.0225     0.0074      0.002             NA
#> 3 Pigs                   1049      0.025      0.00525     0.00228           NA
#> # ℹ 18 more variables: protein_kg_per_kg <dbl>, fat_kg_per_kg <dbl>,
#> #   raw_n_value <dbl>, raw_p_value <dbl>, raw_k_value <dbl>,
#> #   raw_mineral_unit <chr>, raw_protein_value <dbl>, raw_fat_value <dbl>,
#> #   raw_proximate_unit <chr>, ref_live_weight_kg <dbl>,
#> #   gut_contents_included <lgl>, coverage_status <chr>, borrowed_from <chr>,
#> #   source <chr>, source_table <chr>, source_row <chr>, source_url <chr>,
#> #   notes <chr>
```
