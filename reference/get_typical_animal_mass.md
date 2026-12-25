# Get typical animal mass by live-animal item and IPCC region.

Reads and validates WHEP's unified typical animal mass (TAM) table
(`inst/extdata/coefs/typical_animal_mass.csv`), providing one row per
`(item_code, item_cbs, region)` across all 22 live-animal items in
[animals_codes](https://eduaguilera.github.io/whep/reference/animals_codes.md)
and all 9 IPCC Tier 1 regions.

Primary sources, verified directly against the published PDFs:

- **15 core livestock items** (`Cattle, dairy`, `Cattle, non-dairy`,
  `Buffalo`, `Sheep`, `Goats`, `Pigs`, `Hogs`, `Chickens, broilers`,
  `Chickens, layers`, `Ducks`, `Turkeys`, `Horses`, `Asses`, `Mules`,
  `Camels`): IPCC (2019) Refinement to the 2006 IPCC Guidelines, Vol. 4,
  Ch. 10, Annex 10A.2, Table 10A.5 (New), p. 10.117 (Tier 1 Mean column;
  PDF md5 `c1784e747af9bb307e93f4170c12679a`). `Buffalo` in North
  America and Oceania is printed `NA` in Table 10A.5 and marked
  `"unsourced"`.

- **Rabbits and hares** (`item_code = 1140`): 1.60 kg globally from
  IPCC (2006) Guidelines, Vol. 4, Ch. 10, Annex 10A.2, Table 10A-9
  (continued), p. 10.83, row `"Rabbits"`, column `"Mass (kg)"` (footnote
  c: GHG inventory of Italy, 2004; PDF md5
  `97b97e8d0e4ca101c77fac2d63a0cb86`).

- **Camelids, other** (`item_code = 1157`): 65 kg globally from
  IPCC (2019) Refinement, Vol. 4, Ch. 10, Table 10.10 (Updated), p.
  10.38, row `"Llamas and Alpacas"`, column `"Liveweight"` (citing
  Pinares-Patino et al., 2003 for alpacas; PDF md5
  `c1784e747af9bb307e93f4170c12679a`). Note that Table 10.10 reports
  enteric-scaling liveweights rather than Table 10A.5 herd-mean masses.

- **Explicitly unsourced items** (`Geese`, `Rodents, other`,
  `Animals live nes`, `Bees`, `Game`): carry `tam_kg = NA_real_` and
  `coverage_status = "unsourced"` with notes recording why no IPCC mass
  is available rather than silently borrowing another species.

## Usage

``` r
get_typical_animal_mass(
  item_cbs = NULL,
  region = NULL,
  include_unsourced = TRUE
)
```

## Arguments

- item_cbs:

  Optional character vector of live-animal item names matching
  [animals_codes](https://eduaguilera.github.io/whep/reference/animals_codes.md)`$item_cbs`.
  `NULL` (default) returns all items.

- region:

  Optional character vector of IPCC Tier 1 region names (matching
  [ipcc_n_excretion_tier1](https://eduaguilera.github.io/whep/reference/ipcc_n_excretion_tier1.md)`$region`).
  `NULL` (default) returns all 9 regions.

- include_unsourced:

  Logical scalar; if `TRUE` (default), includes rows with
  `coverage_status == "unsourced"` and `tam_kg = NA_real_`. Set to
  `FALSE` to return only rows with a numeric typical animal mass.

## Value

A tibble with columns `item_code`, `item_cbs`, `region`, `tam_kg`,
`coverage_status` (`"sourced"`, `"borrowed"`, or `"unsourced"`),
`borrowed_from`, `source`, `source_table`, `source_page`, `source_row`,
and `notes`.

## Examples

``` r
get_typical_animal_mass(
  item_cbs = c("Rabbits and hares", "Camelids, other", "Geese"),
  region = "Western Europe"
)
#> # A tibble: 3 × 11
#>   item_code item_cbs          region tam_kg coverage_status borrowed_from source
#>       <int> <chr>             <chr>   <dbl> <chr>           <chr>         <chr> 
#> 1      1072 Geese             Weste…   NA   unsourced       NA            NA    
#> 2      1140 Rabbits and hares Weste…    1.6 sourced         NA            IPCC …
#> 3      1157 Camelids, other   Weste…   65   sourced         NA            IPCC …
#> # ℹ 4 more variables: source_table <chr>, source_page <chr>, source_row <chr>,
#> #   notes <chr>
```
