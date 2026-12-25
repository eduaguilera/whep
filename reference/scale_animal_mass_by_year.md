# Scale constant animal mass by a time-varying live-weight index

Applies an optional `(polity_code, species, year)` index from
[`build_animal_mass_index()`](https://eduaguilera.github.io/whep/reference/build_animal_mass_index.md)
onto a constant animal-mass table such as `ipcc_n_excretion_tier1`
(`tam_kg`, IPCC 2019 Refinement Vol. 4 Ch. 10 Table 10A.5 and Equation
10.30) or `gleam_animal_weights` (`weight_kg` or `live_weight_kg`). The
default `method = "constant"` leaves every mass value bit-for-bit
unchanged and stamps `method_animal_mass = "constant"`.

## Usage

``` r
scale_animal_mass_by_year(
  base_mass,
  mass_index = NULL,
  method = c("constant", "carcass_index"),
  pre_index_policy = c("constant_flagged", "carry_first", "na")
)
```

## Arguments

- base_mass:

  A data frame holding one mass column (`tam_kg`, `live_weight_kg`, or
  `weight_kg`), a species column (`species` or `category`), and either a
  territorial key (`polity_code`, `reporting_polity_code`, or
  `area_code` with `year`) or a `region` column (matching IPCC or GLEAM
  regions, as in
  [ipcc_n_excretion_tier1](https://eduaguilera.github.io/whep/reference/ipcc_n_excretion_tier1.md)
  and
  [gleam_animal_weights](https://eduaguilera.github.io/whep/reference/gleam_animal_weights.md)).

- mass_index:

  Optional tibble from
  [`build_animal_mass_index()`](https://eduaguilera.github.io/whep/reference/build_animal_mass_index.md)
  with columns `polity_code`, `species`, `year`, and `mass_index`.
  Ignored when `method = "constant"`; required when
  `method = "carcass_index"`.

- method:

  Method selecting animal mass over time: `"constant"` (default,
  unchanged base mass) or `"carcass_index"` (scale by `mass_index`).

- pre_index_policy:

  Explicit rule for years preceding a series's earliest observed
  `mass_index` under `method = "carcass_index"`: `"constant_flagged"`
  (default), `"carry_first"`, or `"na"`.

## Value

An ungrouped tibble with the mass column scaled according to `method`
and `pre_index_policy`, plus `mass_index` (the applied scaling factor)
and `method_animal_mass` provenance. Region-only `base_mass` inputs
expand onto the matching `polity_code` and `year` rows of `mass_index`
under `method = "carcass_index"`.

## Details

Under `method = "carcass_index"`, `base_mass` joins strictly on exact
species or category names so dairy and breeding categories never
silently inherit a general slaughter-animal index (whep#1938). When
`base_mass` carries `tam_kg` alongside `nex_kg_n_head_yr` (the IPCC 2019
Tier 1 excretion schema), `nex_kg_n_head_yr` scales by the same applied
factor so Equation 10.30 (`Nex = Nrate * TAM / 1000 * 365`) remains
exact.

Years before a series's earliest valid index observation
(`year < t_min`, such as pre-1961 rows) follow `pre_index_policy`
explicitly:

- `"constant_flagged"`: keeps the constant base mass with
  `method_animal_mass = "constant_pre_index"`.

- `"carry_first"`: carries the earliest observed `mass_index` backward
  with `method_animal_mass = "carried_earliest_index"`.

- `"na"`: leaves the scaled mass as `NA_real_` with
  `method_animal_mass = "missing_index"`.

Unobserved non-pre-index rows (species or polities with no index,
interior missing years, or years past the end of `mass_index`) never
carry values forward: `"constant_flagged"` keeps constant mass stamped
`"constant_no_index"`, while `"carry_first"` and `"na"` return
`NA_real_` stamped `"missing_index"`.

## Examples

``` r
slaughter <- tibble::tribble(
  ~polity_code,    ~species, ~year, ~carcass_weight_kg,
  "ESP-1800-2025", "Cattle", 1961L, 180,
  "ESP-1800-2025", "Cattle", 2015L, 260,
  "ESP-1800-2025", "Cattle", 2016L, 270,
  "ESP-1800-2025", "Cattle", 2017L, 280
)
idx <- build_animal_mass_index(slaughter, ref_years = 2015:2017)
panel <- tibble::tribble(
  ~polity_code,    ~species, ~year, ~tam_kg,
  "ESP-1800-2025", "Cattle", 1850L, 405,
  "ESP-1800-2025", "Cattle", 1961L, 405,
  "ESP-1800-2025", "Cattle", 2016L, 405
)
scale_animal_mass_by_year(panel, idx, method = "carcass_index")
#> # A tibble: 3 × 6
#>   polity_code   species  year tam_kg mass_index method_animal_mass
#>   <chr>         <chr>   <int>  <dbl>      <dbl> <chr>             
#> 1 ESP-1800-2025 Cattle   1850    405      1     constant_pre_index
#> 2 ESP-1800-2025 Cattle   1961    270      0.667 carcass_index     
#> 3 ESP-1800-2025 Cattle   2016    405      1     carcass_index     
```
