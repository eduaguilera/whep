# Retrieve carcass dressing percentages by species and polity.

Unified accessor for carcass-to-live-weight ratios (`dressing_pct`,
expressed as a proportion in `(0, 1)`) across livestock species
(`whep#1937`). Under `source = "gleam_fao"` (default), it joins:

- **GLEAM 3.0 Supplement S1, Table S.9.1**
  ([gleam_dressing_percentages](https://eduaguilera.github.io/whep/reference/gleam_dressing_percentages.md))
  for Cattle (Beef production-system cohort mean, matching
  `R/energy_co2_extension.R`), Buffaloes (three-cohort mean), Sheep,
  Goats, Pigs (country-specific industrial values for 32 Western
  European countries and regional industrial values elsewhere), and
  Chicken (Broilers).

- **FAO (2000) Technical Conversion Factors for Agricultural
  Commodities** (1992–1996 national annual averages,
  `inst/extdata/coefs/carcass_dressing_percentages.csv`) for Ducks,
  Geese, Turkeys, Rabbits, Camels, and Horses, with country-level rows
  where reported and global medians across reporting countries as
  fallback.

- **Explicit `NA`** (`dressing_source_scope = "unsourced"`) for species
  with no verified primary value in GLEAM 3.0 or FAO TCF: Asses, Mules,
  `Camelids, other` (llamas and alpacas, never borrowed from Camels),
  and `Rodents, other`.

Resolution order for a `(species, polity_code)` query under
`"gleam_fao"` is: (1) exact country `polity_code` match, (2) same-ISO3
country match via
[polity_regions](https://eduaguilera.github.io/whep/reference/polity_regions.md)
for historical epochs of a reported country, (3) GLEAM regional value
via the polity's `gleam_region`, (4) global median across reporting
regions or countries, and (5) `NA` for unsourced species. Every returned
row records its resolution tier in `dressing_source_scope`.

## Usage

``` r
get_carcass_dressing_pct(
  species = NULL,
  polity_code = NULL,
  source = c("gleam_fao", "legacy")
)
```

## Arguments

- species:

  Optional character vector of species names (e.g., `"Cattle"`,
  `"Pigs"`, `"Ducks"`, `"Camels"`, `"Camelids, other"`). Common WHEP
  aliases such as `"Buffalo"`, `"Swine"`, `"Cattle, non-dairy"`,
  `"Chickens, broilers"`, `"Rabbits and hares"`, `"Llamas"`, and
  `"Alpacas"` are normalized to canonical species keys. If `NULL` and
  `polity_code` is also `NULL`, returns the full reference catalog; if
  `NULL` while `polity_code` is supplied, resolves all 16 canonical
  species for each polity.

- polity_code:

  Optional character vector of canonical `polity_code` values (e.g.,
  `"DEU-1990-2025"`, `"EGY-1979-2025"`, `"IRN-1828-2025"`). If `NULL`
  while `species` is supplied, resolves `"GLOBAL"` medians.

- source:

  Dressing-percentage source: `"gleam_fao"` (default, unified GLEAM
  3.0 + FAO TCF table) or `"legacy"` (the five legacy species-level
  constants from `.meat_to_weight_gain()`).

## Value

A tibble with columns `species`, `polity_code`, `gleam_region`,
`dressing_pct` (proportion in `(0, 1)` or `NA_real_`),
`dressing_source_scope` (`"country"`, `"gleam_region"`,
`"global_median"`, `"legacy_species"`, or `"unsourced"`), `source`,
`source_page_or_table`, `n_countries`, and `notes`.

## Examples

``` r
get_carcass_dressing_pct(
  species = c("Cattle", "Pigs", "Ducks", "Camels", "Asses"),
  polity_code = c("DEU-1990-2025", "IRN-1828-2025")
)
#> # A tibble: 10 × 9
#>    species polity_code   gleam_region  dressing_pct dressing_source_scope source
#>    <chr>   <chr>         <chr>                <dbl> <chr>                 <chr> 
#>  1 Cattle  DEU-1990-2025 Western Euro…        0.567 gleam_region          FAO (…
#>  2 Cattle  IRN-1828-2025 South Asia           0.517 gleam_region          FAO (…
#>  3 Pigs    DEU-1990-2025 Western Euro…        0.774 country               FAO (…
#>  4 Pigs    IRN-1828-2025 South Asia           0.75  gleam_region          FAO (…
#>  5 Ducks   DEU-1990-2025 NA                   0.75  global_median         FAO (…
#>  6 Ducks   IRN-1828-2025 NA                   0.8   country               FAO (…
#>  7 Camels  DEU-1990-2025 NA                   0.47  global_median         FAO (…
#>  8 Camels  IRN-1828-2025 NA                   0.5   country               FAO (…
#>  9 Asses   DEU-1990-2025 NA                  NA     unsourced             none  
#> 10 Asses   IRN-1828-2025 NA                  NA     unsourced             none  
#> # ℹ 3 more variables: source_page_or_table <chr>, n_countries <int>,
#> #   notes <chr>
```
