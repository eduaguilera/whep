# Check WHEP N excretion against FAOSTAT element 72538 and pasture-residual floor

Offline diagnostic comparing country-species (or country-year-species)
WHEP total livestock nitrogen excretion against FAOSTAT Emissions -
Livestock Manure element 72538 (`faostat_excreted_n`), plus the pasture
(element 72380) and positive residual (`max(0, 72538 - 72380 - 72386)`)
floor checks described in `eduaguilera/whep#601`.

The function never mutates inputs or forces equality between WHEP and
FAOSTAT (the two use different IPCC editions and herd methods). Instead
it flags two independent anomalies:

1.  **Extreme total ratio**: `whep_excreted_n / faostat_excreted_n`
    outside `ratio_bounds` (default `c(0.5, 2.0)`), reported in
    `ratio_flag` and `is_extreme_ratio`.

2.  **Before-loss pasture + residual floor infeasibility**:

    - `abs_floor_infeasibility_n = max(0, (faostat_pasture_n + faostat_residual_n) - whep_excreted_n)`:
      shortfall when WHEP total excretion is smaller than the absolute
      FAOSTAT pasture + positive residual streams combined.

    - `residual_infeasibility_n = max(0, faostat_residual_n - whep_excreted_n * (1 - faostat_pasture_share))`:
      shortfall when allocating FAOSTAT's pasture share onto WHEP's
      total leaves too little non-pasture excretion to fit FAOSTAT's
      positive residual stream (the exact infeasibility metric reported
      for LBN, NPL, PSE, SAU, and TUR in `eduaguilera/whep#601`).

Both tables must be expressed in the same mass unit (for example tonnes
N per year). `faostat_manure` may be supplied either in wide format
(`faostat_excreted_n`, with optional `faostat_pasture_n` and
`faostat_treated_n`) or in long FAOSTAT format (`element_code`
containing `72538` and optionally `72380` / `72386`, plus `value`).
Multiple rows with the same key (for example dairy and non-dairy cattle
mapped to `"cattle"`) are summed before comparison.

## Usage

``` r
check_excretion_faostat_floor(
  whep_excretion,
  faostat_manure,
  ratio_bounds = c(0.5, 2)
)
```

## Arguments

- whep_excretion:

  Data frame with a territory key (`polity_code`, `iso3`, or
  `area_code`), a species key (`species_group` or `species`), an
  optional `year` column, and one numeric excretion column
  (`whep_excreted_n`, `excreted_n`, `manure_n_t`, or `manure_n_mg`).

- faostat_manure:

  Data frame sharing the same territory and species key columns (and
  `year` when comparing by year), in either wide format
  (`faostat_excreted_n`, optional `faostat_pasture_n`,
  `faostat_treated_n`) or long format (`element_code` and `value`).

- ratio_bounds:

  Numeric vector of length 2 giving strictly positive `c(lower, upper)`
  bounds for `whep_excreted_n / faostat_excreted_n`. Defaults to
  `c(0.5, 2.0)`.

## Value

A tibble with one row per `(territory, [year], species)` key containing
`whep_excreted_n`, `faostat_excreted_n`, `faostat_pasture_n`,
`faostat_treated_n`, `faostat_pasture_share`, `faostat_residual_n`,
`whep_to_faostat_ratio`, `ratio_flag`, `is_extreme_ratio`,
`abs_floor_n`, `abs_floor_infeasibility_n`, `is_below_abs_floor`,
`residual_infeasibility_n`, and `is_below_residual_floor`.

## Examples

``` r
whep_tbl <- tibble::tribble(
  ~iso3, ~species_group, ~whep_excreted_n,
  "NPL", "cattle",       56938.649,
  "DEU", "cattle",       950000.0
)
fao_tbl <- tibble::tribble(
  ~iso3, ~species_group, ~faostat_excreted_n, ~faostat_pasture_n,
  ~faostat_treated_n,
  "NPL", "cattle",       139621.035,          69873.628,
  33604.670,
  "DEU", "cattle",       920000.0,            250000.0,
  670000.0
)
check_excretion_faostat_floor(whep_tbl, fao_tbl)
#> # A tibble: 2 × 16
#>   iso3  species_group whep_excreted_n faostat_excreted_n faostat_pasture_n
#>   <chr> <chr>                   <dbl>              <dbl>             <dbl>
#> 1 DEU   cattle                950000             920000            250000 
#> 2 NPL   cattle                 56939.            139621.            69874.
#> # ℹ 11 more variables: faostat_treated_n <dbl>, faostat_pasture_share <dbl>,
#> #   faostat_residual_n <dbl>, whep_to_faostat_ratio <dbl>, ratio_flag <chr>,
#> #   is_extreme_ratio <lgl>, abs_floor_n <dbl>, abs_floor_infeasibility_n <dbl>,
#> #   is_below_abs_floor <lgl>, residual_infeasibility_n <dbl>,
#> #   is_below_residual_floor <lgl>
```
