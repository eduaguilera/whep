# Return Policy-18 typical animal mass catalog by CBS item and IPCC region

Builds WHEP's policy-aware typical animal mass (TAM) catalog covering
all 22 live-animal items in
[animals_codes](https://eduaguilera.github.io/whep/reference/animals_codes.md)
across all 9 IPCC Tier 1 regions (198 rows total), keyed on unique
integer `item_cbs_code` and `ipcc_region`.

Primary-source masses are read from the single curated table returned by
[`get_typical_animal_mass()`](https://eduaguilera.github.io/whep/reference/get_typical_animal_mass.md)
(`inst/extdata/coefs/typical_animal_mass.csv`), so no coefficient is
duplicated across files:

- **15 core livestock items**: IPCC (2019) Refinement to the 2006 IPCC
  Guidelines, Vol. 4, Ch. 10, Annex 10A.2, Table 10A.5 (New), p. 10.117
  (PDF md5 `c1784e747af9bb307e93f4170c12679a`). `Buffalo` in North
  America and Oceania is printed `NA` in Table 10A.5 and marked
  `"missing"`.

- **Rabbits and hares** (`item_cbs_code = 1140`): `1.60` kg globally
  from IPCC (2006) Guidelines, Vol. 4, Ch. 10, Annex 10A.2, Table 10A-9
  (continued), p. 10.83, row `"Rabbits"`, column `"Mass (kg)"` (footnote
  c: GHG inventory of Italy, 2004; PDF md5
  `97b97e8d0e4ca101c77fac2d63a0cb86`).

- **Camelids, other** (`item_cbs_code = 1157`): controlled explicitly by
  `camelid_policy` under standing methodological Policy 18:

  - `"legacy_camel_borrow"` (default): records the legacy
    `.get_general_species()` mapping onto `"Camels"` (`217` kg,
    IPCC (2019) Table 10A.5, p. 10.117) with `tam_status = "borrowed"`
    and `borrowed_from = "Camels"` so the `3.34x` borrow over Table
    10.10 is explicit rather than silent.

  - `"sourced_llama_alpaca"`: uses `65` kg from IPCC (2019) Refinement,
    Vol. 4, Ch. 10, Table 10.10 (Updated), p. 10.38, row
    `"Llamas and Alpacas"`, column `"Liveweight"` (citing Pinares-Patino
    et al., 2003 for alpacas; enteric-scaling liveweight rather than a
    Table 10A.5 herd-mean TAM).

  - `"missing"`: keeps `tam_kg = NA_real_` and `tam_status = "missing"`
    to reflect the absence of a Table 10A.5 herd-mean TAM for non-camel
    camelids.

- **Geese** (`1072`), **Rodents, other** (`1150`), **Animals live nes**
  (`1171`), **Bees** (`1181`), and **Game** (`1190`): no IPCC Vol. 4 Ch.
  10 TAM row exists, so `tam_kg` stays `NA_real_` with
  `tam_status = "missing"` rather than borrowing another species or
  inventing a slaughter-to-flock conversion factor.

This function is pure offline and never modifies
`.get_general_species()` or any default published build output
(`eduaguilera/whep#1935`).

## Usage

``` r
animal_mass_table(
  camelid_policy = c("legacy_camel_borrow", "sourced_llama_alpaca", "missing"),
  item_cbs_code = NULL,
  item_cbs = NULL,
  ipcc_region = NULL,
  include_missing = TRUE
)
```

## Arguments

- camelid_policy:

  Character scalar selecting how `"Camelids, other"`
  (`item_cbs_code = 1157`) is represented: `"legacy_camel_borrow"`
  (default), `"sourced_llama_alpaca"`, or `"missing"`.

- item_cbs_code:

  Optional integer or numeric vector of `item_cbs_code` values matching
  [animals_codes](https://eduaguilera.github.io/whep/reference/animals_codes.md)`$item_cbs_code`.
  `NULL` (default) returns all 22 live-animal items.

- item_cbs:

  Optional character vector of `item_cbs` names matching
  [animals_codes](https://eduaguilera.github.io/whep/reference/animals_codes.md)`$item_cbs`.
  `NULL` (default) returns all items.

- ipcc_region:

  Optional character vector of IPCC Tier 1 region names matching
  [ipcc_n_excretion_tier1](https://eduaguilera.github.io/whep/reference/ipcc_n_excretion_tier1.md)`$region`.
  `NULL` (default) returns all 9 regions.

- include_missing:

  Logical scalar. If `TRUE` (default), retains rows with
  `tam_status == "missing"` and `tam_kg = NA_real_`; if `FALSE`, keeps
  only rows with a positive numeric `tam_kg`.

## Value

A tibble with columns `item_cbs_code`, `item_code`, `item_cbs`,
`ipcc_region`, `tam_kg`, `tam_status` (`"sourced"`, `"borrowed"`, or
`"missing"`), `borrowed_from`, `source`, `source_table`, `page`,
`table_row`, `method_tam`, and `notes`.

## Examples

``` r
animal_mass_table(
  camelid_policy = "legacy_camel_borrow",
  item_cbs_code = c(1072L, 1140L, 1150L, 1157L),
  ipcc_region = "Latin America"
)
#> # A tibble: 4 × 13
#>   item_cbs_code item_code item_cbs   ipcc_region tam_kg tam_status borrowed_from
#>           <int>     <int> <chr>      <chr>        <dbl> <chr>      <chr>        
#> 1          1072      1072 Geese      Latin Amer…   NA   missing    NA           
#> 2          1140      1140 Rabbits a… Latin Amer…    1.6 sourced    NA           
#> 3          1150      1150 Rodents, … Latin Amer…   NA   missing    NA           
#> 4          1157      1157 Camelids,… Latin Amer…  217   borrowed   Camels       
#> # ℹ 6 more variables: source <chr>, source_table <chr>, page <chr>,
#> #   table_row <chr>, method_tam <chr>, notes <chr>
animal_mass_table(
  camelid_policy = "sourced_llama_alpaca",
  item_cbs_code = 1157L,
  ipcc_region = "Latin America"
)
#> # A tibble: 1 × 13
#>   item_cbs_code item_code item_cbs   ipcc_region tam_kg tam_status borrowed_from
#>           <int>     <int> <chr>      <chr>        <dbl> <chr>      <chr>        
#> 1          1157      1157 Camelids,… Latin Amer…     65 sourced    NA           
#> # ℹ 6 more variables: source <chr>, source_table <chr>, page <chr>,
#> #   table_row <chr>, method_tam <chr>, notes <chr>
```
