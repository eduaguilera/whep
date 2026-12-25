# Return verified IPCC 2019 Refinement Tier 1 livestock coefficients

Reads one of the primary-source-verified IPCC (2019) Refinement to the
2006 IPCC Guidelines (Vol. 4, Ch. 10 and Ch. 11) Tier 1 livestock
coefficient tables shipped under `inst/extdata/coefs/` for
`eduaguilera/whep#601`:

- `"enteric_ef"`: `ipcc_2019_refinement_enteric_ef.csv`, transcribing
  Table 10.11 (Updated) pp. 10.40-10.43 (regional cattle and buffalo,
  including Tier 1 regional means and Tier 1a high/low productivity
  rows) and Table 10.10 (Updated) p. 10.38 (non-cattle species split by
  productivity system). Cells with no published factor (North America
  and Oceania buffalo, poultry) are retained as explicit `NA` rows.

- `"n2o_ef3"`: `ipcc_2019_refinement_n2o_ef3.csv`, transcribing every
  row of Table 10.21 (Updated) pp. 10.91-10.93 for direct manure
  management N2O (`EF3`), plus the Chapter 11 Table 11.1 (Updated) p.
  11.13 grazing deposition factors (`EF3PRP,CPP` aggregated/wet/dry and
  `EF3PRP,SO`) to which Table 10.21 defers `Pasture/Range/Paddock`.

- `"n_excretion"`: `ipcc_2019_refinement_n_excretion_tier1.csv`,
  deriving annual per-head Tier 1 nitrogen excretion via Equation 10.30
  (Updated) p. 10.80 (`nrate_kg_1000kg_day * tam_kg * 365 / 1000`) from
  Table 10.19 (Updated) pp. 10.83-10.84 and Table 10A.5 (New) pp.
  10.117-10.118. North America and Oceania buffalo are retained as
  explicit `NA` rows matching Table 10.19 footnote 2.

Every row carries primary-source provenance (`ipcc_table` /
`nrate_table` & `tam_table`, page numbers, productivity/climate
assumptions, unit, and PDF MD5 checksum:
`c1784e747af9bb307e93f4170c12679a` for Vol. 4 Ch. 10 and
`06c11d4f5a2b729564f8b3bd1ba11824` for Vol. 4 Ch. 11).

## Usage

``` r
get_ipcc_2019_refinement_coefs(
  table = c("enteric_ef", "n2o_ef3", "n_excretion")
)
```

## Arguments

- table:

  Character scalar naming the verified IPCC 2019 Refinement table to
  load: `"enteric_ef"`, `"n2o_ef3"`, or `"n_excretion"`.

## Value

A tibble containing the requested verified coefficient table with full
provenance columns.

## Examples

``` r
get_ipcc_2019_refinement_coefs("enteric_ef")
#> # A tibble: 60 × 11
#>    edition      region category tier_level productivity_system ef_kg_ch4_head_yr
#>    <chr>        <chr>  <chr>    <chr>      <chr>                           <dbl>
#>  1 ipcc_2019_r… North… Dairy C… Tier 1     Mean                              138
#>  2 ipcc_2019_r… North… Other C… Tier 1     Mean                               64
#>  3 ipcc_2019_r… North… Buffalo  Tier 1     Mean                               NA
#>  4 ipcc_2019_r… Weste… Dairy C… Tier 1     Mean                              126
#>  5 ipcc_2019_r… Weste… Other C… Tier 1     Mean                               52
#>  6 ipcc_2019_r… Weste… Buffalo  Tier 1     Mean                               78
#>  7 ipcc_2019_r… Easte… Dairy C… Tier 1     Mean                               93
#>  8 ipcc_2019_r… Easte… Other C… Tier 1     Mean                               58
#>  9 ipcc_2019_r… Easte… Buffalo  Tier 1     Mean                               68
#> 10 ipcc_2019_r… Ocean… Dairy C… Tier 1     Mean                               93
#> # ℹ 50 more rows
#> # ℹ 5 more variables: unit <chr>, ipcc_table <chr>, ipcc_page <chr>,
#> #   productivity_note <chr>, source <chr>
get_ipcc_2019_refinement_coefs("n2o_ef3")
#> # A tibble: 27 × 12
#>    edition            system engine_mms_type animal_class climate_disaggregation
#>    <chr>              <chr>  <chr>           <chr>        <chr>                 
#>  1 ipcc_2019_refinem… Daily… Daily Spread    all          all                   
#>  2 ipcc_2019_refinem… Solid… Solid Storage   all          all                   
#>  3 ipcc_2019_refinem… Solid… NA              all          all                   
#>  4 ipcc_2019_refinem… Solid… NA              all          all                   
#>  5 ipcc_2019_refinem… Solid… NA              all          all                   
#>  6 ipcc_2019_refinem… Dry L… NA              all          all                   
#>  7 ipcc_2019_refinem… Liqui… Liquid/Slurry … all          all                   
#>  8 ipcc_2019_refinem… Liqui… Liquid/Slurry … all          all                   
#>  9 ipcc_2019_refinem… Liqui… NA              all          all                   
#> 10 ipcc_2019_refinem… Uncov… Anaerobic Lago… all          all                   
#> # ℹ 17 more rows
#> # ℹ 7 more variables: ef3_kg_n2o_n_per_kg_n <dbl>, unit <chr>,
#> #   ipcc_system <chr>, ipcc_table <chr>, ipcc_page <chr>,
#> #   climate_productivity_note <chr>, source <chr>
get_ipcc_2019_refinement_coefs("n_excretion")
#> # A tibble: 135 × 14
#>    edition        region category productivity_system nrate_kg_1000kg_day tam_kg
#>    <chr>          <chr>  <chr>    <chr>                             <dbl>  <dbl>
#>  1 ipcc_2019_ref… North… Dairy C… Default                            0.59    650
#>  2 ipcc_2019_ref… Weste… Dairy C… Default                            0.54    600
#>  3 ipcc_2019_ref… Easte… Dairy C… Default                            0.42    550
#>  4 ipcc_2019_ref… Ocean… Dairy C… Default                            0.72    488
#>  5 ipcc_2019_ref… Latin… Dairy C… Tier 1 Mean                        0.39    508
#>  6 ipcc_2019_ref… Africa Dairy C… Tier 1 Mean                        0.44    260
#>  7 ipcc_2019_ref… Middl… Dairy C… Tier 1 Mean                        0.5     349
#>  8 ipcc_2019_ref… Asia   Dairy C… Tier 1 Mean                        0.44    386
#>  9 ipcc_2019_ref… India… Dairy C… Tier 1 Mean                        0.65    285
#> 10 ipcc_2019_ref… North… Other C… Default                            0.4     407
#> # ℹ 125 more rows
#> # ℹ 8 more variables: nex_kg_head_yr <dbl>, unit <chr>, ipcc_category <chr>,
#> #   nrate_table <chr>, nrate_page <chr>, tam_table <chr>, tam_page <chr>,
#> #   source <chr>
```
