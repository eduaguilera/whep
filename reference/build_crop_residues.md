# Build gross crop residues from primary production

Computes gross above-ground crop residue production directly from
primary crop production and harvested area
([`get_primary_production()`](https://eduaguilera.github.io/whep/reference/get_primary_production.md))
with zero name-keyed joins, replacing the frozen 2025 `crop_residues`
pin (whep#1676).

Crops are stratified to match the commodity-balance and soil-carbon
residue model:

- Cereals: rice (`item_prod_code == "27"`) is rescaled from milled to
  paddy basis via `.rice_milled_extraction_rate()`, then estimated with
  [`calculate_crop_residues()`](https://eduaguilera.github.io/whep/reference/calculate_crop_residues.md)
  (default `"ipcc"`, IPCC 2006/2019 Table 11.2 with modern-variety
  harvest-index correction) or directly with Wirsenius (2000) Table 3.16
  regional ratios (`"wirsenius"`).

- Non-cereal crops with their own IPCC Table 11.2 line (soybean,
  groundnut, dry beans, peas, chickpeas, lentils, other pulses, potato,
  cassava, sweet potato, yams and other roots): estimated with
  [`calculate_crop_residues()`](https://eduaguilera.github.io/whep/reference/calculate_crop_residues.md)
  (default `"ipcc"`).

- Oil palm (`item_prod_code == "254"`): anchored on Malaysia's 2010
  field fronds and trunks (Agensi Inovasi Malaysia 2013, National
  Biomass Strategy 2020), either `"per_product"` (default, 60 Mt DM /
  83.09 Mt fruit) or `"per_hectare"` (60 Mt DM / 4.85 Mha).

- Sugar cane (`item_prod_code == "156"`): anchored on Hassuani, da Silva
  & Neves (2005), 0.14 t DM per tonne of fresh stalk (`"per_product"`,
  default) or caller-supplied gross field trash (`"supplied"` via
  `sugar_cane_data`).

- Every other primary crop: estimated with
  [`calculate_crop_residues()`](https://eduaguilera.github.io/whep/reference/calculate_crop_residues.md)
  using `other_residue` (`"ensemble"` default, matching the soil carbon
  and nitrogen chain, or `"ratio"`).

Dry matter is converted to fresh residue mass using each crop's
`Residue_kgDM_kgFM` from
[biomass_coefs](https://eduaguilera.github.io/whep/reference/biomass_coefs.md),
so `value_dm == value * residue_kgdm_kgfm` holds on every row.

## Usage

``` r
build_crop_residues(
  production = NULL,
  years = NULL,
  cereal_residue = c("ipcc", "ensemble", "ratio", "wirsenius"),
  oil_palm_residue = c("per_product", "per_hectare"),
  non_cereal_residue = c("ipcc", "ensemble", "ratio"),
  sugar_cane_residue = c("per_product", "supplied"),
  other_residue = c("ensemble", "ratio"),
  sugar_cane_data = NULL,
  example = FALSE
)
```

## Arguments

- production:

  Optional primary production tibble in the schema of
  [`get_primary_production()`](https://eduaguilera.github.io/whep/reference/get_primary_production.md)
  (keyed by either `area_code` or `polity_code`, with `year`,
  `item_prod_code`, `unit`, and `value`). When `NULL` (default), reads
  [`get_primary_production()`](https://eduaguilera.github.io/whep/reference/get_primary_production.md)
  for `years`.

- years:

  Optional integer vector of calendar years to include. When `NULL`
  (default), keeps all years in `production`.

- cereal_residue:

  Method for cereal crops: `"ipcc"` (default), `"ensemble"`, `"ratio"`,
  or `"wirsenius"`.

- oil_palm_residue:

  Method for oil palm fronds and trunks: `"per_product"` (default) or
  `"per_hectare"`.

- non_cereal_residue:

  Method for non-cereal crops with an IPCC Table 11.2 line: `"ipcc"`
  (default), `"ensemble"`, or `"ratio"`.

- sugar_cane_residue:

  Method for sugar cane field trash: `"per_product"` (default) or
  `"supplied"`.

- other_residue:

  Method for all other primary crops: `"ensemble"` (default) or
  `"ratio"`.

- sugar_cane_data:

  For `sugar_cane_residue = "supplied"`, a tibble with
  `reporting_polity_code`, `year`, `residue_dm_t`, and `source`.

- example:

  If `TRUE`, return a small example tibble without reading remote data.
  Default is `FALSE`.

## Value

A tibble with `year`, the territorial key (`area_code` or
`polity_code`), reporting polity metadata columns, `item_cbs_code_crop`,
`item_cbs_code_residue` (`2105` Straw, `2106` Other crop residues,
`2107` Firewood), `value` (fresh matter, tonnes), `value_dm` (dry
matter, tonnes), `residue_kgdm_kgfm` (effective dry-matter fraction),
and `method_residue`.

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
build_crop_residues(example = TRUE)
#> # A tibble: 10 × 12
#>     year area_code polity_area_code reporting_polity_code reporting_polity_name
#>    <dbl>     <dbl>            <int> <chr>                 <chr>                
#>  1  1986       138              138 MEX-1848-2025         Mexico               
#>  2  1979       170              170 PER-1942-2025         Peru                 
#>  3  1963        84               84 GRC-1947-2025         Greece (1947-2025)   
#>  4  2002       138              138 MEX-1848-2025         Mexico               
#>  5  2020       143              143 MAR-1979-2025         Morocco              
#>  6  1991       183              183 ROU-1947-2025         Romania (1947-2025)  
#>  7  2006       131              131 MYS-1965-2025         Malaysia             
#>  8  2002        28               28 MMR-1885-2025         Myanmar              
#>  9  1965        29               29 BDI-1962-2025         Burundi              
#> 10  1966       156              156 NZL-1840-2025         New Zealand          
#> # ℹ 7 more variables: reporting_polity_has_geometry <lgl>,
#> #   item_cbs_code_crop <dbl>, item_cbs_code_residue <dbl>, value <dbl>,
#> #   value_dm <dbl>, method_residue <chr>, residue_kgdm_kgfm <dbl>
```
