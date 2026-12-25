# Return sourced carcass dressing-percentage catalog across all meat items

Assembles a provenance-tagged carcass dressing-percentage
(`dressing_pct`, carcass weight divided by live body weight, in
`(0, 1)`) reference catalog covering all 20 primary meat items in
[items_prim](https://eduaguilera.github.io/whep/reference/items_prim.md)
(mapping to the six `Cat_1 == "Meat"` commodity groups in
[items_full](https://eduaguilera.github.io/whep/reference/items_full.md)
and
[animals_codes](https://eduaguilera.github.io/whep/reference/animals_codes.md)),
supporting `eduaguilera/whep#1937` under standing methodological Policy
18 (zero changes to legacy defaults or
[biomass_coefs](https://eduaguilera.github.io/whep/reference/biomass_coefs.md)).

Four source tiers are kept strictly separate rather than merged
silently:

- **`"gleam_3.0"`**: FAO (2022) GLEAM 3.0 Supplement S1, Table S.9.1
  ([gleam_dressing_percentages](https://eduaguilera.github.io/whep/reference/gleam_dressing_percentages.md),
  read via
  [`get_carcass_dressing_pct()`](https://eduaguilera.github.io/whep/reference/get_carcass_dressing_pct.md))
  for Cattle (Beef 3-cohort regional mean), Buffaloes (3-cohort mean),
  Sheep, Goats, Pigs (32 Western European Industrial country rows plus
  Industrial regional defaults; Monaco `NA` excluded per `whep#1572`),
  and Chicken (Broilers).

- **`"fao_tcf_2000"`**: FAO (2000) *Technical Conversion Factors for
  Agricultural Commodities* (1992-1996 national averages,
  `inst/extdata/coefs/carcass_dressing_percentages.csv`, read via
  [`get_carcass_dressing_pct()`](https://eduaguilera.github.io/whep/reference/get_carcass_dressing_pct.md))
  for Ducks (`n = 7` countries, median `0.750`), Geese (`n = 4`,
  `0.750`), Turkeys (`n = 57`, `0.760`), Rabbits (`n = 50`, `0.675`),
  Camels (`n = 32`, `0.470`), and Horses (`n = 72`, `0.500`).

- **`"peer_reviewed"`** (opt-in candidate tier, included when
  `include_peer_reviewed = TRUE` and kept distinct via
  `coverage_status = "sourced_peer_reviewed"`): Directly verified
  primary peer-reviewed studies for the four domestic meat species
  absent from GLEAM 3.0 and FAO TCF (2000):

  - **Asses** (*Equus asinus*): five verified breed-groups across three
    open-access studies — Polidori et al. (2020, *Animals* 10(9):1620,
    [doi:10.3390/ani10091620](https://doi.org/10.3390/ani10091620) ,
    Table 1: `0.537`, Italy), Ivankovic et al. (2023, *Animals*
    13(13):2146,
    [doi:10.3390/ani13132146](https://doi.org/10.3390/ani13132146) ,
    Table 1: `0.5025` Istrian and `0.4952` Littoral Dinaric, Croatia),
    and Aroua et al. (2024, *Foods* 13(6):942,
    [doi:10.3390/foods13060942](https://doi.org/10.3390/foods13060942) ,
    Table 1: `0.560` Masri and `0.546` North African, Tunisia); median
    `0.5370`, cold carcass basis.

  - **Mules** (*Equus mulus*): Polidori et al. (2020, *Animals*
    10(9):1620,
    [doi:10.3390/ani10091620](https://doi.org/10.3390/ani10091620) ,
    Table 1: `0.584`, `n = 10` male mules aged 16 years, Italy, cold
    carcass basis; flagged as single small-sample study).

  - **Camelids, other** (llamas *Lama glama* and alpacas *Vicugna
    pacos*, never borrowed from Camels): Perez et al. (2000, *Small
    Ruminant Research* 37(1-2):93-97,
    [doi:10.1016/s0921-4488(99)00127-3](https://doi.org/10.1016/s0921-4488%2899%2900127-3)
    , abstract: `56.1%`, `55.8%`, `54.1%`, `54.2%`, 4-group mean
    `0.5505` across `n = 20` llamas in Chile) and Quispe et al. (2012,
    *Revista de Investigaciones Veterinarias del Peru* 23(1),
    [doi:10.15381/rivep.v23i1.880](https://doi.org/10.15381/rivep.v23i1.880)
    , abstract: `n = 200` Huacaya alpacas in Peru, cold carcass / body
    weight `26.9 / 49.5 = 0.5434` males and `29.6 / 55.6 = 0.5324`
    females, mean `0.5379`); two-species midpoint `0.5442`.

  - **Rodents, other** (Andean guinea pigs *Cavia porcellus*, which
    account for FAOSTAT item `1151` reporting in Peru and Bolivia):
    Guerrero Pincay et al. (2020, *Animals* 10(11):2059,
    [doi:10.3390/ani10112059](https://doi.org/10.3390/ani10112059) ,
    Table 1: `0.715` males and `0.714` females, mean `0.7145`, Ecuador,
    clean carcass including head) and Pariona-Rodas et al. (2026, *Open
    Veterinary Journal* 16(5),
    [doi:10.5455/ovj.2026.v16.i5.6](https://doi.org/10.5455/ovj.2026.v16.i5.6)
    , Table 3: `0.7026`, Peru, hot carcass); two-study midpoint `0.7086`
    with explicit head-on carcass basis flag.

- **`"none"`** (`coverage_status = "unsourced"`,
  `dressing_pct = NA_real_`): Four heterogeneous or non-livestock
  FAOSTAT meat items with no single verified species dressing ratio
  (`Pigeons and other birds`, `Game`, `Other meat nec`, `Snails`), plus
  the four peer-reviewed species when `include_peer_reviewed = FALSE`.

## Usage

``` r
get_dressing_pct_catalog(
  species = NULL,
  include_peer_reviewed = TRUE,
  include_unsourced = TRUE,
  granularity = c("species", "studies")
)
```

## Arguments

- species:

  Optional character vector of canonical species names or common aliases
  (such as `"Buffalo"`, `"Swine"`, `"Llamas"`, `"Donkeys"`) to filter
  to. When `NULL` (default), returns all rows for the chosen
  `granularity`. Aborts with `whep_error_unknown_species` if any entry
  does not match the catalog.

- include_peer_reviewed:

  Logical scalar. If `TRUE` (default), populates `Asses`, `Mules`,
  `Camelids, other`, and `Rodents, other` from verified primary
  peer-reviewed studies with
  `coverage_status = "sourced_peer_reviewed"`. If `FALSE`, leaves those
  four species `NA_real_` with `coverage_status = "unsourced"`, matching
  [`get_carcass_dressing_pct()`](https://eduaguilera.github.io/whep/reference/get_carcass_dressing_pct.md).

- include_unsourced:

  Logical scalar. If `TRUE` (default), retains rows with
  `coverage_status == "unsourced"` and `NA_real_` dressing values; if
  `FALSE`, returns only sourced rows. Ignored when
  `granularity = "studies"`.

- granularity:

  Character scalar: `"species"` (default, one row per
  [items_prim](https://eduaguilera.github.io/whep/reference/items_prim.md)
  meat item, 20 rows unfiltered) or `"studies"` (verified study-level
  peer-reviewed table with live weight, carcass weight, sample size,
  carcass basis, citation, and DOI).

## Value

A tibble. Under `granularity = "species"`, returns columns
`item_prod_code`, `item_prod`, `item_cbs_code`, `item_cbs`,
`live_anim_code`, `species`, `dressing_pct`, `dressing_pct_min`,
`dressing_pct_max`, `legacy_dressing_pct`, `coverage_status`,
`source_tier`, `n_geo_units`, `carcass_basis`, `source`,
`source_detail`, `doi`, and `notes`. Under `granularity = "studies"`,
returns columns `species`, `sub_species`, `country`, `sample_n`,
`live_weight_kg`, `carcass_weight_kg`, `dressing_pct`, `carcass_basis`,
`citation`, `doi`, `source_table`, `verification_method`, and `notes`.

## See also

[`get_carcass_dressing_pct()`](https://eduaguilera.github.io/whep/reference/get_carcass_dressing_pct.md),
[`diagnose_dressing_percentages()`](https://eduaguilera.github.io/whep/reference/diagnose_dressing_percentages.md),
[gleam_dressing_percentages](https://eduaguilera.github.io/whep/reference/gleam_dressing_percentages.md),
[biomass_coefs](https://eduaguilera.github.io/whep/reference/biomass_coefs.md)

## Examples

``` r
get_dressing_pct_catalog()
#> # A tibble: 20 × 18
#>    item_prod_code item_prod        item_cbs_code item_cbs live_anim_code species
#>    <chr>          <chr>                    <int> <chr>             <int> <chr>  
#>  1 867            Meat of cattle …          2731 Bovine …            961 Cattle 
#>  2 947            Meat of buffalo…          2731 Bovine …            946 Buffal…
#>  3 977            Meat of sheep, …          2732 Mutton …            976 Sheep  
#>  4 1017           Meat of goat, f…          2732 Mutton …           1016 Goats  
#>  5 1035           Meat of pig wit…          2733 Pigmeat            1049 Pigs   
#>  6 1058           Meat of chicken…          2734 Poultry…           1053 Chicken
#>  7 1069           Meat of ducks, …          2734 Poultry…           1068 Ducks  
#>  8 1073           Meat of geese, …          2734 Poultry…           1072 Geese  
#>  9 1080           Meat of turkeys…          2734 Poultry…           1079 Turkeys
#> 10 1141           Meat of rabbits…          2735 Meat, O…           1140 Rabbits
#> 11 1127           Meat of camels,…          2735 Meat, O…           1126 Camels 
#> 12 1097           Horse meat, fre…          2735 Meat, O…           1096 Horses 
#> 13 1108           Meat of asses, …          2735 Meat, O…           1107 Asses  
#> 14 1111           Meat of mules, …          2735 Meat, O…           1110 Mules  
#> 15 1158           Meat of other d…          2735 Meat, O…           1157 Cameli…
#> 16 1151           Meat of other d…          2735 Meat, O…           1150 Rodent…
#> 17 1089           Meat of pigeons…          2735 Meat, O…             NA Pigeon…
#> 18 1163           Game meat, fres…          2735 Meat, O…           1190 Game   
#> 19 1166           Other meat n.e.…          2735 Meat, O…           1171 Other …
#> 20 1176           Snails, fresh, …          2735 Meat, O…             NA Snails 
#> # ℹ 12 more variables: dressing_pct <dbl>, dressing_pct_min <dbl>,
#> #   dressing_pct_max <dbl>, legacy_dressing_pct <dbl>, coverage_status <chr>,
#> #   source_tier <chr>, n_geo_units <int>, carcass_basis <chr>, source <chr>,
#> #   source_detail <chr>, doi <chr>, notes <chr>
get_dressing_pct_catalog(
  species = c("Cattle", "Ducks", "Asses", "Camelids, other"),
  include_peer_reviewed = TRUE
)
#> # A tibble: 4 × 18
#>   item_prod_code item_prod         item_cbs_code item_cbs live_anim_code species
#>   <chr>          <chr>                     <int> <chr>             <int> <chr>  
#> 1 867            Meat of cattle w…          2731 Bovine …            961 Cattle 
#> 2 1069           Meat of ducks, f…          2734 Poultry…           1068 Ducks  
#> 3 1108           Meat of asses, f…          2735 Meat, O…           1107 Asses  
#> 4 1158           Meat of other do…          2735 Meat, O…           1157 Cameli…
#> # ℹ 12 more variables: dressing_pct <dbl>, dressing_pct_min <dbl>,
#> #   dressing_pct_max <dbl>, legacy_dressing_pct <dbl>, coverage_status <chr>,
#> #   source_tier <chr>, n_geo_units <int>, carcass_basis <chr>, source <chr>,
#> #   source_detail <chr>, doi <chr>, notes <chr>
get_dressing_pct_catalog(granularity = "studies")
#> # A tibble: 10 × 13
#>    species         sub_species country sample_n live_weight_kg carcass_weight_kg
#>    <chr>           <chr>       <chr>      <int>          <dbl>             <dbl>
#>  1 Asses           Crossbred … Italy         10        285               154    
#>  2 Asses           Istrian ma… Croatia       NA        177.               89.0  
#>  3 Asses           Littoral D… Croatia       NA        115.               57    
#>  4 Asses           Masri male… Tunisia       14        182.              102.   
#>  5 Asses           North Afri… Tunisia       14        212.              116.   
#>  6 Mules           Male mule … Italy         10        363               212    
#>  7 Camelids, other Llama (Lam… Chile         20         94.3              52.2  
#>  8 Camelids, other Alpaca (Vi… Peru         200         52.6              28.2  
#>  9 Rodents, other  Guinea pig… Ecuador       NA          0.673             0.481
#> 10 Rodents, other  Guinea pig… Peru          15          0.948             0.666
#> # ℹ 7 more variables: dressing_pct <dbl>, carcass_basis <chr>, citation <chr>,
#> #   doi <chr>, source_table <chr>, verification_method <chr>, notes <chr>
```
