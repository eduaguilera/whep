# Prepare production data for livestock emission calculations.

Bridge between
[`build_primary_production()`](https://eduaguilera.github.io/whep/reference/build_primary_production.md)
output and the livestock emission functions. Maps species codes to
names, derives ISO3 codes from `polity_code`, extracts milk and meat
yields, and optionally expands herds into GLEAM cohorts.

Any extra columns present in the input (e.g., `weight`, `diet_quality`,
`fat_percent`) are preserved and flow through to the emission functions
automatically.

## Usage

``` r
prepare_livestock_emissions(
  data,
  expand_cohorts = FALSE,
  system_shares = NULL,
  method_cohorts = c("milk_animals", "uniform"),
  dressing_source = c("legacy", "gleam_fao")
)
```

## Arguments

- data:

  A tibble from
  [`build_primary_production()`](https://eduaguilera.github.io/whep/reference/build_primary_production.md)
  with columns `item_cbs_code`, `unit`, `value`, and optionally `year`,
  `polity_code`, `live_anim_code`.

- expand_cohorts:

  Logical. If `TRUE`, distributes herds across GLEAM cohorts and
  production systems via
  [`calculate_cohorts_systems()`](https://eduaguilera.github.io/whep/reference/calculate_cohorts_systems.md).
  Default `FALSE`.

- system_shares:

  Optional dataframe with custom system shares. Passed to
  [`calculate_cohorts_systems()`](https://eduaguilera.github.io/whep/reference/calculate_cohorts_systems.md).

- method_cohorts:

  How heads are split across the cohorts of a system:

  - `"milk_animals"` (default): a dairy-cattle herd (`"Cattle, dairy"`,
    the FAOSTAT Milk Animals count) goes wholly to the dairy system's
    `"Adult Female"` cohort; every other herd is split equally across
    its system's cohorts.

  - `"uniform"`: every herd, dairy cattle included, is split equally
    across its system's cohorts, the behaviour before whep#1127. It
    books five sixths of the milking cows as bulls, heifers and calves,
    and is kept for sensitivity analysis.

- dressing_source:

  Carcass dressing-percentage source used by `.meat_to_weight_gain()`
  when converting `t_head` meat yields to `weight_gain_kg_day`:
  `"legacy"` (default, keeps the five legacy species-level constants
  unchanged per Policy 18) or `"gleam_fao"` (reads sourced
  country/regional values from
  [`get_carcass_dressing_pct()`](https://eduaguilera.github.io/whep/reference/get_carcass_dressing_pct.md),
  combining GLEAM 3.0 Supplement S1 Table S.9.1 and FAO Technical
  Conversion Factors).

## Value

A tibble with columns `species`, `heads`, `iso3` (if `polity_code`
present), and optionally `milk_yield_kg_day`, `method_milk_yield`,
`dressing_pct`, `weight_gain_kg_day`, `method_dressing_pct`, cohort
columns, plus all extra columns from the input. Milk is read for every
milked species FAOSTAT reports (cattle, buffalo, sheep, goats, camels),
not only for an animal's designated product, and with
`expand_cohorts = TRUE` it sits on the milked cohort only (see
[`calculate_cohorts_systems()`](https://eduaguilera.github.io/whep/reference/calculate_cohorts_systems.md)).

## Examples

``` r
tibble::tibble(
  item_cbs_code = 961,
  unit = "heads",
  value = 5000,
  polity_code = "DEU-1990-2025"
) |>
  prepare_livestock_emissions()
#> # A tibble: 1 × 6
#>   item_cbs_code unit  heads polity_code   species           iso3 
#>           <dbl> <chr> <dbl> <chr>         <chr>             <chr>
#> 1           961 heads  5000 DEU-1990-2025 Cattle, non-dairy DEU  
```
