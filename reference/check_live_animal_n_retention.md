# Cross-check live-animal nitrogen retention by mass balance

Computes nitrogen retained in live-weight gain
(`weight_gain_kg * n_kg_per_kg`), the implied nitrogen retention
fraction (`retained_n_kg / n_intake_kg`), and compares it against the
IPCC 2019 Tier 2 reference retention fraction in
[ipcc_tier2_n_retention](https://eduaguilera.github.io/whep/reference/ipcc_tier2_n_retention.md)
(IPCC 2019 Refinement, Vol 4, Ch 10, Table 10.20) where a matching IPCC
category exists.

For growing and finishing animals (`Cattle, non-dairy`, `Pigs`,
`Chickens, broilers`, `Ducks`, `Turkeys`), live-weight gain accounts for
all retained nitrogen and directly cross-checks
[ipcc_tier2_n_retention](https://eduaguilera.github.io/whep/reference/ipcc_tier2_n_retention.md).
For lactating or laying animals (`Cattle, dairy`, `Buffaloes`,
`Chickens, layers`), IPCC Table 10.20 reflects total product retention
(growth plus milk or eggs), so growth-only retention is strictly lower
than the IPCC total fraction.

Unsourced species (`n_kg_per_kg` is `NA`) pass through cleanly with `NA`
retained nitrogen and `NA` retention fractions rather than crashing or
borrowing a coefficient from another species.

## Usage

``` r
check_live_animal_n_retention(
  weight_gain_kg,
  n_intake_kg,
  item_cbs,
  nutrients = NULL
)
```

## Arguments

- weight_gain_kg:

  Non-negative numeric vector of live-weight gain in kg.

- n_intake_kg:

  Non-negative numeric vector of dietary nitrogen intake in kg. Zero
  intake yields `NA_real_` for `implied_n_retention_frac`, while
  `exceeds_intake` still flags positive retained nitrogen against zero
  intake.

- item_cbs:

  Character vector of WHEP live-animal `item_cbs` names, recycled to a
  common length with `weight_gain_kg` and `n_intake_kg`.

- nutrients:

  Optional tibble overriding
  [`get_live_animal_nutrients()`](https://eduaguilera.github.io/whep/reference/get_live_animal_nutrients.md).
  Must contain unique `item_cbs` keys and numeric `n_kg_per_kg`. When
  `NULL` (default), uses
  `get_live_animal_nutrients(include_unsourced = TRUE)`.

## Value

A tibble with one row per observation containing `item_cbs`,
`item_cbs_code`, `weight_gain_kg`, `n_intake_kg`, `n_kg_per_kg`,
`retained_n_kg`, `implied_n_retention_frac`, `ipcc_category`,
`ipcc_n_retention_frac`, `retention_diff`, `retention_ratio`,
`exceeds_intake`, `coverage_status`, and `gut_contents_included`.

## Examples

``` r
check_live_animal_n_retention(
  weight_gain_kg = c(100, 2.5, 100),
  n_intake_kg = c(8.5, 0.24, 35),
  item_cbs = c("Pigs", "Chickens, broilers", "Buffaloes")
)
#> # A tibble: 3 × 14
#>   item_cbs    item_cbs_code weight_gain_kg n_intake_kg n_kg_per_kg retained_n_kg
#>   <chr>               <int>          <dbl>       <dbl>       <dbl>         <dbl>
#> 1 Pigs                 1049          100          8.5       0.025         2.5   
#> 2 Chickens, …          1053            2.5        0.24      0.0283        0.0707
#> 3 Buffaloes             946          100         35        NA            NA     
#> # ℹ 8 more variables: implied_n_retention_frac <dbl>, ipcc_category <chr>,
#> #   ipcc_n_retention_frac <dbl>, retention_diff <dbl>, retention_ratio <dbl>,
#> #   exceeds_intake <lgl>, coverage_status <chr>, gut_contents_included <lgl>
```
