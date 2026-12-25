# Diagnose carcass dressing-percentage coverage and bridge sensitivity

Offline audit and sensitivity diagnostic for carcass dressing
percentages across WHEP (`eduaguilera/whep#1937`). Leaves all default
package datasets and calculations unchanged under standing
methodological Policy 18.

Performs four static package-wide audits even when `data = NULL`:

1.  **`source_audit`**: Live inspection of all four WHEP locations
    handling carcass shares —
    [biomass_coefs](https://eduaguilera.github.io/whep/reference/biomass_coefs.md)`$Carcass_to_LW`
    (empty across all rows),
    [gleam_dressing_percentages](https://eduaguilera.github.io/whep/reference/gleam_dressing_percentages.md)
    (6 species, 193 rows including 2 `NA` rows for Western Europe
    Industrial aggregate and Monaco per `whep#1572`),
    [`prepare_livestock_emissions()`](https://eduaguilera.github.io/whep/reference/prepare_livestock_emissions.md)
    / `.meat_to_weight_gain()` (legacy default vs opt-in `"gleam_fao"`
    plus `.yield_product_map()` coverage of minor species), and
    `.energy_dressing_by_group()` in `R/energy_co2_extension.R`
    (unweighted pooling across pig systems and Western European
    countries, omission of Buffaloes from `bovine` and minor poultry
    from `poultry`).

2.  **`gleam_system_spread`**: Production-system spread inside
    [gleam_dressing_percentages](https://eduaguilera.github.io/whep/reference/gleam_dressing_percentages.md)
    (Dairy vs Beef cattle, Layers vs Broilers chicken, Backyard vs
    Intermediate vs Industrial pigs) and exact regional divergence
    against `.energy_dressing_by_group()`.

3.  **`item_coverage`**: Complete 20-item audit of every meat item in
    [items_prim](https://eduaguilera.github.io/whep/reference/items_prim.md)
    against
    [items_full](https://eduaguilera.github.io/whep/reference/items_full.md),
    [animals_codes](https://eduaguilera.github.io/whep/reference/animals_codes.md),
    legacy constants, GLEAM 3.0, FAO TCF (2000), verified peer-reviewed
    candidate studies, and `.yield_product_map()` tagging in
    [`prepare_livestock_emissions()`](https://eduaguilera.github.io/whep/reference/prepare_livestock_emissions.md).

4.  **`summary`**: One-row overview of package counts, flags, and
    optional data coverage shares.

When `data` is supplied (either
[`build_primary_production()`](https://eduaguilera.github.io/whep/reference/build_primary_production.md)
long format with `item_cbs_code`, `unit`, `value` or a direct meat-yield
table carrying `item_cbs_code` and `meat_yield_t_head`), also
quantifies:

- **`live_weight_shift`**: Implied slaughter live-weight conversion
  (`meat_tonnes / dressing_pct`) comparing `"legacy"`, `"gleam_fao"`,
  and optionally `"gleam_fao_peer"` across all supplied meat `tonnes`
  rows.

- **`weight_gain_shift`** and **`cliff_rows`**: Comparison of
  `.meat_to_weight_gain()` under `"legacy"` vs `"gleam_fao"`, explicitly
  separating continuous paired rows (non-`NA` under both sources) from
  **birth-weight-cliff rows** where changing `dressing_pct` pushes
  implied live weight across `birth_weight` (`40 kg` cattle/buffalo,
  `4 kg` sheep, `3 kg` goats, `1.5 kg` swine), snapping
  `weight_gain_kg_day` between `NA_real_` (coalesced to species defaults
  downstream) and a near-zero positive value.

- **`energy_shift`** (when `include_energy = TRUE` and `data` has
  `heads` and `t_head` rows): Downstream Tier 2 `ne_growth` and
  `gross_energy` shift (`PJ/yr`), decomposed additively into
  `"continuous"`, `"cliff_crossed"`, and `"total"` regimes per species.

Preserves restricted-input provenance via
[`whep_carry_access()`](https://eduaguilera.github.io/whep/reference/whep_carry_access.md)
on every non-`NULL` tibble in the returned list.

## Usage

``` r
diagnose_dressing_percentages(
  data = NULL,
  include_peer_reviewed = TRUE,
  include_energy = FALSE,
  diet_quality = c("Medium", "High", "Low")
)
```

## Arguments

- data:

  Optional data frame or tibble. Accepts either
  [`build_primary_production()`](https://eduaguilera.github.io/whep/reference/build_primary_production.md)
  format (`item_cbs_code`, `unit`, `value`, plus optional `year`,
  `polity_code`, `item_prod_code`, `live_anim_code`, `diet_quality`) or
  a direct meat-yield table (`item_cbs_code`, `meat_yield_t_head`, plus
  optional `year`, `polity_code`, `heads`). When `NULL` (default),
  returns the static package audit with `NULL` empirical shift tables.

- include_peer_reviewed:

  Logical scalar. If `TRUE` (default), includes the four verified
  peer-reviewed domestic species (`Asses`, `Mules`, `Camelids, other`,
  `Rodents, other`) when computing `item_coverage` and
  `live_weight_shift`.

- include_energy:

  Logical scalar. If `TRUE` and `data` contains both `"heads"` and
  `"t_head"` rows, evaluates downstream Tier 2 `ne_growth` and
  `gross_energy` under `"legacy"` vs `"gleam_fao"` via
  [`prepare_livestock_emissions()`](https://eduaguilera.github.io/whep/reference/prepare_livestock_emissions.md)
  and
  [`estimate_energy_demand()`](https://eduaguilera.github.io/whep/reference/estimate_energy_demand.md).
  Default `FALSE`.

- diet_quality:

  Character scalar (`"High"`, `"Medium"`, or `"Low"`, default
  `"Medium"`) used to fill absent or `NA` `diet_quality` entries when
  `include_energy = TRUE`.

## Value

A named list of tibbles (`source_audit`, `gleam_system_spread`,
`item_coverage`, `live_weight_shift`, `weight_gain_shift`, `cliff_rows`,
`energy_shift`, and `summary`), with every non-`NULL` tibble carrying
restricted-input provenance via
[`whep_carry_access()`](https://eduaguilera.github.io/whep/reference/whep_carry_access.md).

## See also

[`get_dressing_pct_catalog()`](https://eduaguilera.github.io/whep/reference/get_dressing_pct_catalog.md),
[`get_carcass_dressing_pct()`](https://eduaguilera.github.io/whep/reference/get_carcass_dressing_pct.md),
[`prepare_livestock_emissions()`](https://eduaguilera.github.io/whep/reference/prepare_livestock_emissions.md),
[`estimate_energy_demand()`](https://eduaguilera.github.io/whep/reference/estimate_energy_demand.md)

## Examples

``` r
diag_static <- diagnose_dressing_percentages()
diag_static$source_audit
#> # A tibble: 4 × 7
#>   location            n_rows n_non_na  n_na n_species_covered status key_finding
#>   <chr>                <int>    <int> <int>             <int> <chr>  <chr>      
#> 1 biomass_coefs$Carc…    419        0   419                 0 empty… 0 of 419 r…
#> 2 gleam_dressing_per…    193      191     2                 6 sourc… 6 species …
#> 3 livestock_bridge       330      326     4                 5 defau… Default re…
#> 4 energy_co2_extensi…     40       40     0                 5 diver… Pools Pigs…

toy_prod <- tibble::tribble(
  ~year, ~polity_code,    ~item_cbs_code, ~item_prod_code, ~live_anim_code, ~unit,    ~value,
  2020L, "DEU-1990-2025", 961L,           "961",           NA_character_,   "heads",  1000,
  2020L, "DEU-1990-2025", 2731L,          "867",           "961",           "tonnes", 320,
  2020L, "DEU-1990-2025", 2731L,          "867",           "961",           "t_head", 0.320,
  2020L, "IND-1949-2025", 946L,           "946",           NA_character_,   "heads",  1000,
  2020L, "IND-1949-2025", 2731L,          "947",           "946",           "tonnes", 20.7,
  2020L, "IND-1949-2025", 2731L,          "947",           "946",           "t_head", 0.0207
)
diag <- diagnose_dressing_percentages(toy_prod, include_energy = TRUE)
diag$weight_gain_shift
#> # A tibble: 2 × 15
#>   species           n_rows n_paired_continuous n_crossed_cliff n_below_bw_legacy
#>   <chr>              <int>               <int>           <int>             <int>
#> 1 Cattle, non-dairy      1                   1               0                 0
#> 2 Buffalo                1                   0               1                 1
#> # ℹ 10 more variables: n_below_bw_gleam_fao <int>, dp_legacy_mean <dbl>,
#> #   dp_gleam_fao_mean <dbl>, wg_legacy_mean <dbl>, wg_gleam_fao_mean <dbl>,
#> #   wg_legacy_wt <dbl>, wg_gleam_fao_wt <dbl>, wg_pct_chg_paired <dbl>,
#> #   min_row_pct_chg <dbl>, max_row_pct_chg <dbl>
diag$cliff_rows
#> # A tibble: 1 × 13
#>    year polity_code   item_cbs_code species heads meat_yield_t_head dp_legacy
#>   <int> <chr>                 <int> <chr>   <dbl>             <dbl>     <dbl>
#> 1  2020 IND-1949-2025           946 Buffalo  1000            0.0207      0.55
#> # ℹ 6 more variables: dp_gleam_fao <dbl>, lw_legacy_kg <dbl>,
#> #   lw_gleam_fao_kg <dbl>, wg_legacy_kg_day <dbl>, wg_gleam_fao_kg_day <dbl>,
#> #   cliff_direction <chr>
diag$energy_shift
#> # A tibble: 4 × 10
#>   species   regime ne_growth_legacy_pj ne_growth_gleam_fao_pj ne_growth_delta_pj
#>   <chr>     <chr>                <dbl>                  <dbl>              <dbl>
#> 1 Cattle, … conti…            0.00477              0.00462             -0.000151
#> 2 Cattle, … total             0.00477              0.00462             -0.000151
#> 3 Buffalo   cliff…            0.000438             0.00000130          -0.000437
#> 4 Buffalo   total             0.000438             0.00000130          -0.000437
#> # ℹ 5 more variables: ne_growth_pct_chg <dbl>, ge_legacy_pj <dbl>,
#> #   ge_gleam_fao_pj <dbl>, ge_delta_pj <dbl>, ge_pct_chg <dbl>
```
