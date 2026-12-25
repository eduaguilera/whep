# Build per-capita food supply for the nourishment axis.

Assembles per-capita protein and dietary-energy supply, the state
variable for the SJOS-N nourishment ("just") axis. Protein is the SJOS-N
nourishment axis; dietary energy is a secondary cross-check. The default
`"whep_native"` method multiplies the WHEP commodity-balance food
element (tonnes fresh matter, per `year`, `polity_code`,
`item_cbs_code`) by the per-item nutrition coefficients in
[`whep::biomass_coefs`](https://eduaguilera.github.io/whep/reference/biomass_coefs.md)
and divides by national population. Protein per kilogram fresh matter is
nitrogen times 6.25 (nitrogen-to-protein factor), on the basis selected
by `protein_basis`. The nitrogen density is `N_kgN_kgFM` where
available, otherwise `Product_kgN_kgDM * Product_kgDM_kgFM`.
`Edible_N_kgFM` is not read: it is empty in every coefficient row,
upstream as well as in the packaged data, so the edible basis is derived
from `Edible_portion` instead of stored redundantly. `N_kgN_kgFM` must
be a **food-composition** density for this to mean anything, because
`food_t` for a processed FBS item is the primary equivalent of the
products actually eaten: a whole-grain nitrogen density on that mass
counts milling offal as food. Five cereal rows carried the agronomic
value instead, and others a bare literal;
[biomass_coefs](https://eduaguilera.github.io/whep/reference/biomass_coefs.md)
names both sets and what became of each (#1096: `Olive`, `Rye` and
`Honey` now follow their food-composition rows, `Maize` and `Oats` carry
FAOSTAT's FBS density, `Rice` is unchanged). `Wheat` was the largest, at
1.27x FAOSTAT FBS world protein until \#796, and now ships on the
**flour basis**, 93 g of protein per kg, sourced and measured in
[biomass_coefs](https://eduaguilera.github.io/whep/reference/biomass_coefs.md).

Four additional CBS-reachable food rows still ship the source workbook's
agronomic `Product_kgN_kgDM * Product_kgDM_kgFM` formula in `N_kgN_kgFM`
(#1096): `Barley` (item 2513, 103.0 g protein per kg against 75.3 g per
kg in the 2010 FAOSTAT FBS World row), `Millet` (2517, 84.9 against
82.6), `Canary grass` (2520 `Cereals, Other`, 100.1 against 98.0), and
`Rape` (2558, 181.9 against 145.7 over countries reporting both food and
protein, or 57.0 on the World row because India reports food with zero
protein). Thirty CBS-reachable non-food rows (oilseed cakes, brans,
whey, straw, grass, wood, wool) have `N_kgN_kgFM = NA` and silently
coalesce to `Product_kgN_kgDM * Product_kgDM_kgFM` if ever supplied with
positive `food_t`, and twelve CBS-reachable food rows carry
`N_kgN_kgFM = 0` (refined sugars, vegetable oils, animal fats, alcoholic
beverages). `N_kgN_kgFM` is also read by
[`create_n_prov_destiny()`](https://eduaguilera.github.io/whep/reference/create_n_prov_destiny.md),
which protects `Wheat`, `Rye`, `Maize`, and `Oats` back onto agronomic
product nitrogen for non-food flows. Full food-versus-harvested-product
contracts and nutrition-block provenance remain open under \#1096.

Energy per kilogram fresh matter follows
`GE_product_edible_portion_MJ_kgFM`, then `GE_product_MJ_kgFM` (MJ per
kg fresh matter), converted to kilocalories via `MJ / 0.004184`. The
energy term is GROSS (combustion) energy, not Atwater metabolisable
energy, and so is only a secondary cross-check for SJOS-N; Atwater
factors could refine it (O-B). Food items with no protein coefficient
after the coalesce chain are excluded with a warning naming the count
and a few examples (the residual gap-fill, O-B), never silently dropped.

An FBS item that covers several species reaches `biomass_coefs` through
one representative `Name_biomass` in
[items_full](https://eduaguilera.github.io/whep/reference/items_full.md).
For FBS 2551 `Nuts and products`, ten species reached through `Almonds`,
that one row is not representative: on FAO's own food-composition
factors for the FBS, protein per 100 g of nut in shell runs from 1.8 g
(chestnuts) to 10.3 g (pistachios), and almonds sit near the top at 8.0
(FAO, *Food balance sheets: a handbook*, Rome, 2001, Annex I, PDF page
65, <https://www.fao.org/4/x9892e/x9892e00.pdf>). With
`basket = "fao_composition"` (default) the protein density of 2551 is
those ten factors weighted by 2010 world production of each species
(FAOSTAT production, element 5510, area 351 excluded), 64.7 g per kg
against 80 for almonds alone (#1453). It replaces the protein term only,
and only on the `"edible_portion"` basis, whose meaning (edible protein
per kg of commodity) is what FAO's in-shell factor is. Energy keeps the
representative row: FAO's factor is dietary energy, not the gross energy
this function carries. Against the pre-2014 FBS, which FAO built from
these same factors on what each country actually ate, the basket gives
0.98x 2010 world nut protein over 130 countries, against 1.21x for
almonds alone. The world basket moves little over time (61 g/kg on 1961
production, 66 on 2024). `"representative_species"` keeps the
single-species coefficient, for continuity and sensitivity analysis.

The `"faostat_fbs"` method is FAOSTAT's own per-capita supply, the
independent benchmark for the default. With `data$fbs_supply` injected
it is returned unchanged. Otherwise it is read from the
`faostat-fbs-old` (1961-2013) and `faostat-fbs-new` (2010-2023) pins:
protein and dietary energy per capita per day from item 2901 "Grand
Total" (elements 674 and 664), which FAOSTAT reports directly, and
population from item 2501 (element 511, thousands, converted to
persons). FAOSTAT's energy element is dietary energy as FAOSTAT derives
it from food composition, not the gross (combustion) energy of
`"whep_native"`, so the two methods' energy columns are not like for
like. FAOSTAT areas are resolved onto `polity_code` exactly as
[`read_fbs_population()`](https://eduaguilera.github.io/whep/reference/read_fbs_population.md)
resolves them: year by year, dropping any area that resolves to no
polity (the regional aggregates and area 351 "China", the aggregate over
areas 41, 96, 128 and 214, \#939); where more than one FAOSTAT area
lands on a polity-year the per-capita values are population-weighted.
`faostat-fbs-new` wins an overlapping `(year, polity_code)`. The old pin
follows FAOSTAT's pre-2014 FBS methodology and the new one the revised
methodology, so a series crossing 2010 changes vintage there.

An area with food but no `population` row has no denominator, so it is
absent from the output rather than wrong in it. Those areas are **named
at runtime** in a warning, with the share of food protein that leaves
with them, because which areas they are moves with every refresh of the
`gdp-population` pin and of the food input: this sentence carried a
count of 15 that was already 16 by the time \#644 measured it. Read the
warning, not a number in the documentation.

For orientation only, the areas with food protein and no population row
in any year, measured against the `faostat-fbs-new` pin over the
population pin's 1850-2021 span, are 13, headed by the `China` aggregate
(351), `Sudan` (276) and `South Sudan` (277), then Comoros, New
Caledonia, Bhutan and the small island states. Two of those are known
open issues rather than data gaps: 351 is the aggregate whose members
carry population separately, and 151 `Netherlands Antilles` is \#787.
`options(whep.warn_missing_population = FALSE)` silences the warning.

## Usage

``` r
build_food_supply(
  method = c("whep_native", "faostat_fbs"),
  data = list(),
  protein_basis = c("edible_portion", "whole_commodity", "product_nitrogen",
    "fbs_polity"),
  basket = c("fao_composition", "representative_species"),
  non_fbs = c("keep", "exclude"),
  example = FALSE
)
```

## Arguments

- method:

  Supply source: `"whep_native"` (default, commodity-balance food tonnes
  times
  [`whep::biomass_coefs`](https://eduaguilera.github.io/whep/reference/biomass_coefs.md)
  divided by population) or `"faostat_fbs"` (FAOSTAT FBS per-capita
  supply, injected or read from the FBS pins).

- data:

  Named list of injected inputs. For `"whep_native"`: `cbs_food`
  (`year`, `polity_code`, `item_cbs_code`, `food_t`; legacy `area_code`
  is resolved at Boundary 1 via `.ensure_polity_key()`) and `population`
  (`year`, `polity_code`, `population`) are required, `biomass_coefs` /
  `items_full` override the packaged
  [`whep::biomass_coefs`](https://eduaguilera.github.io/whep/reference/biomass_coefs.md)
  /
  [`whep::items_full`](https://eduaguilera.github.io/whep/reference/items_full.md),
  and optional `fbs_coverage` supplies the `(year, polity_code)` pairs
  backed by a FAOSTAT Food Balance Sheet (legacy `area_code` is resolved
  year-aware at Boundary 1; an optional logical `has_fbs` column
  restricts coverage to `TRUE` rows, and any `(year, polity_code)` table
  such as
  [`read_fbs_population()`](https://eduaguilera.github.io/whep/reference/read_fbs_population.md)
  or `build_food_supply(method = "faostat_fbs")` works directly). When
  `fbs_coverage` is supplied, every polity-year is stamped
  `"fbs_anchored"` or `"whep_assembled"` in `food_balance_source`; when
  absent, it is stamped `"unknown"` (#1563). For
  `protein_basis = "fbs_polity"`, optional `fbs_protein_density`
  supplies per-`(year, polity_code, item_cbs_code)` implied densities
  (`protein_g_kg_fm`, g protein per kg fresh matter; legacy `area_code`
  resolves year-aware at Boundary 1); otherwise densities are built via
  [`build_fbs_protein_density()`](https://eduaguilera.github.io/whep/reference/build_fbs_protein_density.md)
  from `fbs_old`/`fbs_new` or the FAOSTAT FBS pins. For `"faostat_fbs"`:
  `fbs_supply` (`year`, `polity_code`, `protein_g_cap_day`,
  `energy_kcal_cap_day`, `population`) is returned on native
  `polity_code` if supplied; otherwise `fbs_old` and/or `fbs_new`, the
  raw pins in their own long FAOSTAT layout (`Area Code`, `Item Code`,
  `Element Code`, `Year`, `Value`), replace the
  [`whep_read_file()`](https://eduaguilera.github.io/whep/reference/whep_read_file.md)
  read of whichever is absent.

- protein_basis:

  Protein density basis for `"whep_native"` only: `"edible_portion"`
  (default) scales the world food-composition nitrogen density
  (`biomass_coefs$N_kgN_kgFM`, falling back to product nitrogen) by
  `Edible_portion`, which is correct when `food_t` is commodity mass
  while the density applies to the edible part; `"whole_commodity"`
  applies no edible scaling, the behaviour before this argument existed,
  kept for continuity and sensitivity analysis; `"product_nitrogen"`
  uses the agronomic `Product_kgN_kgDM` for both the edible and inedible
  fractions, scaled by `Edible_portion`, ignoring `N_kgN_kgFM`;
  `"fbs_polity"` (#1593) uses per-`(year, polity_code, item_cbs_code)`
  implied densities from FAOSTAT Food Balance Sheets (via
  `data$fbs_protein_density` or
  [`build_fbs_protein_density()`](https://eduaguilera.github.io/whep/reference/build_fbs_protein_density.md)),
  falling back to the `"edible_portion"` world density only for
  polity-item rows absent from FBS and recording the FBS-sourced protein
  share in `fbs_protein_density_share`. Aborts with class
  `whep_absent_input` if an explicitly supplied
  `data$fbs_protein_density` matches zero rows of a non-empty
  `data$cbs_food`. A missing `Edible_portion` counts as 1.

- basket:

  Protein density of multi-species FBS items, for `"whep_native"` with
  `protein_basis = "edible_portion"` (and the world fallback under
  `"fbs_polity"`) only: `"fao_composition"` (default) weights FAO's FBS
  food-composition factors per species by world production (today FBS
  2551 `Nuts and products`); `"representative_species"` uses the one
  `biomass_coefs` row that
  [items_full](https://eduaguilera.github.io/whep/reference/items_full.md)
  bridges the item to.

- non_fbs:

  Treatment of `"whep_native"` polity-years with no FAOSTAT Food Balance
  Sheet behind their commodity balance (#1563): `"keep"` (default)
  retains every polity-year with its `food_balance_source` and
  `food_item_count` stamps, leaving every numeric output unchanged;
  `"exclude"` drops `"whep_assembled"` polity-years and keeps only
  `"fbs_anchored"` ones, aborting with class
  `whep_food_missing_fbs_coverage` if `data$fbs_coverage` was not
  supplied so the filter never silently becomes a no-op. Ignored for
  `"faostat_fbs"`, where every row is `"fbs_anchored"`.

- example:

  If `TRUE`, return a small fixture instead of computing. Defaults to
  `FALSE`.

## Value

A tibble keyed by `year`, `polity_code` with `protein_g_cap_day`,
`energy_kcal_cap_day`, `population`, `food_item_count` (integer count of
distinct matched food items with positive `food_t` for `"whep_native"`,
`NA_integer_` for `"faostat_fbs"`), `food_balance_source`
(`"fbs_anchored"`, `"whep_assembled"`, or `"unknown"`),
`fbs_protein_density_share` (numeric share in `[0, 1]` of polity-year
food protein sourced from per-polity FBS densities under
`protein_basis = "fbs_polity"`, `NA_real_` otherwise or when total
protein is zero), `method_food_supply`, `method_protein_basis` and
`method_basket` (both `NA` for `"faostat_fbs"`), plus the polity columns
below.

## Polity columns

Every area-keyed output carries the polity its `area_code` resolves to
in that row's year:

- `polity_area_code`: The numeric key rows are AGGREGATED on, for the
  matrix workflows. It is a bucket, not an identity: use
  `reporting_polity_code` to say which territory a row belongs to.

- `reporting_polity_code`: The polity itself, e.g. `ESP-1846-1914`. It
  is year-aware, so the same `area_code` resolves to different polities
  in different years, which is the point of the crosswalk.

- `reporting_polity_name`: Its name. It can differ from the area's own
  name where the area folds into an aggregate.

- `reporting_polity_has_geometry`: Whether the polity has a polygon in
  the WHEP polity database, for callers that need to map or intersect
  it. `FALSE` is a documented gap upstream, not an error.

Rows whose `area_code` resolves to no polity keep the columns with `NA`
rather than being dropped, so a gap is visible instead of silent.

Rows before the back-cast anchor year resolve to the polity live in that
anchor year rather than to the polity live in the row's own year,
because WHEP's pre-anchor series are back-cast onto the anchor-year
territory. See
[`add_polity_code()`](https://eduaguilera.github.io/whep/reference/add_polity_code.md)
for the reasoning. Where that polity is not live in the row's own year –
41.5% of the pre-1961 `(area, year)` cells –
[`add_polity_code()`](https://eduaguilera.github.io/whep/reference/add_polity_code.md)
says so as `mapping_status == "backcast_anchor"`, and
[`polity_coverage_gaps()`](https://eduaguilera.github.io/whep/reference/polity_coverage_gaps.md)
reports it as `gap_kind == "backcast_anchor"`. These columns do not say
so either way.

A row whose year no mapped period covers is resolved to the NEAREST
period of the same area instead, so `reporting_polity_code` can name a
polity that did not exist in that row's year – FAOSTAT bucket 206 "Sudan
(former)" keeps reporting after `SUD-1956-2011` ends, and its post-2011
rows carry that code. These columns do not say so:
[`add_polity_code()`](https://eduaguilera.github.io/whep/reference/add_polity_code.md)
reports such a row as `mapping_status == "out_of_span"`, and that column
is dropped here so that adding it does not change the schema of every
area-keyed output at once.
[`polity_coverage_gaps()`](https://eduaguilera.github.io/whep/reference/polity_coverage_gaps.md)
reports the stand-in rows of a built table, and
`options(whep.polity_mapping_status = "flag")` (or `"status"`) carries
the signal on the outputs themselves. Both are opt-in; the default is no
extra column.

## Examples

``` r
build_food_supply(example = TRUE)
#> # A tibble: 3 × 14
#>    year polity_code   reporting_polity_code reporting_polity_name
#>   <int> <chr>         <chr>                 <chr>                
#> 1  2010 AUS-1901-2025 AUS-1901-2025         Australia            
#> 2  2010 CMR-1961-2025 CMR-1961-2025         Cameroon             
#> 3  2011 AUS-1901-2025 AUS-1901-2025         Australia            
#> # ℹ 10 more variables: reporting_polity_has_geometry <lgl>,
#> #   protein_g_cap_day <dbl>, energy_kcal_cap_day <dbl>, population <dbl>,
#> #   food_item_count <int>, food_balance_source <chr>,
#> #   fbs_protein_density_share <dbl>, method_food_supply <chr>,
#> #   method_protein_basis <chr>, method_basket <chr>
```
