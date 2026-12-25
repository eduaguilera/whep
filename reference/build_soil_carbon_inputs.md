# Assemble soil carbon inputs per cell, crop and year.

Builds the carbon returned to soil from crop residues, crop roots, weeds
and applied manure, as the carbon-input layer the soil-organic-carbon
turnover models
([`calculate_soc_dynamics()`](https://eduaguilera.github.io/whep/reference/calculate_soc_dynamics.md))
consume. Soil-returned residue carbon (residue net of the fraction
removed for feed, fuel and burning), root carbon and weed
(spontaneous-grass) carbon come from
[`calculate_npp_carbon_nitrogen()`](https://eduaguilera.github.io/whep/reference/calculate_npp_carbon_nitrogen.md)
(per polity, crop and year); manure carbon comes from
[`build_livestock_nutrient_flows()`](https://eduaguilera.github.io/whep/reference/build_livestock_nutrient_flows.md)'s
`applied` stream. The four component carbon masses are converted to
megagrams of carbon (1 tonne = 1 Mg), gridded to cells in proportion to
each crop's harvested area, and divided by the cell-crop area to give Mg
C per hectare per year. A carbon-weighted humification fraction is
computed per cell-year from
[residue_humification](https://eduaguilera.github.io/whep/reference/residue_humification.md),
with the weed carbon humified at the weed (spontaneous-grass)
coefficient.

The weed stream is structurally present but ZERO on the default path:
the turnkey chain runs
[`calculate_crop_npp()`](https://eduaguilera.github.io/whep/reference/calculate_crop_npp.md)
and
[`calculate_npp_carbon_nitrogen()`](https://eduaguilera.github.io/whep/reference/calculate_npp_carbon_nitrogen.md)
without
[`calculate_crop_npp_components()`](https://eduaguilera.github.io/whep/reference/calculate_crop_npp_components.md),
which is the only producer of `weed_ag_dm_t`, so weed carbon is zero for
every crop, polity and year unless `data$npp` is supplied from a chain
that includes it. Whether to wire it into the default path is open
(whep#806); until then the zero is reported rather than passed off as
computed.

At `"polity"` resolution the component carbon masses are summed back to
`(polity_code, item_prod_code, year)` (or legacy `area_code`) and the
per-hectare values and humified fraction re-derived from the polity
totals.

## Usage

``` r
build_soil_carbon_inputs(
  resolution = c("grid", "polity"),
  data = list(),
  years = NULL,
  method_unspatialized = c("fodder_pattern", "reallocate", "drop"),
  method_crop_weights = c("spatialized", "static"),
  method_manure_placement = c("livestock", "crop_area"),
  residue_anchor = c("ensemble", "cbs_anchored"),
  example = FALSE
)
```

## Arguments

- resolution:

  `"grid"` (default, per cell) or `"polity"` (aggregated to the polity
  key).

- data:

  Optional named list of pre-loaded inputs, each falling back to its
  reader when absent: `npp` (soil-returned residue, root and weed carbon
  per `polity_code` (or Boundary-1 `area_code`), `item_prod_code`,
  `year`, columns `residue_soil_c_t`, `root_c_t` and `weed_npp_c_t`,
  tonnes C); `manure` (the `applied` tibble of
  [`build_livestock_nutrient_flows()`](https://eduaguilera.github.io/whep/reference/build_livestock_nutrient_flows.md),
  with `crop` either an existing `item_prod_code` or an `item_prod` name
  from
  [items_prod_full](https://eduaguilera.github.io/whep/reference/items_prod_full.md)
  (matched case-insensitively), and `territory` a `polity_code` or
  legacy stringified `area_code` – an `iso3c` literal is still resolved
  but deprecated, see
  [`estimate_n_excretion()`](https://eduaguilera.github.io/whep/reference/estimate_n_excretion.md));
  `country_grid`, the polycell support resolved to one row per cell and
  polity (`lon`, `lat`, `polity_code` or legacy `area_code`,
  `cell_area_frac`, the polycell's share of the cell's land), refused
  when a cell-polity group is duplicated or `NA` (DA-23);
  `crop_patterns` (the static per-cell `crop_area_ha` layer, read only
  under `method_crop_weights = "static"`); `gridded_crops` (the
  crop-level
  [`build_gridded_landuse()`](https://eduaguilera.github.io/whep/reference/build_gridded_landuse.md)
  output on the same `country_grid` support, `lon`, `lat`, `polity_code`
  or legacy `area_code`, `item_prod_code`, `year`, `rainfed_ha`,
  `irrigated_ha`, read only under `"spatialized"` and built from the
  pinned spatialization inputs when absent); `harvested_area` (the
  FAOSTAT national harvested area per polity, `item_prod_code`, `year`
  in a `faostat_area_ha` column, used to renormalize each
  polity-crop-year's spatialized cell area to the national total so
  per-hectare densities are the national density and carbon mass is
  conserved; defaults to the same
  [`get_primary_production()`](https://eduaguilera.github.io/whep/reference/get_primary_production.md)
  table the NPP reader uses, and is skipped when a hand-supplied `npp`
  keeps the pipeline offline unless supplied here);
  `residue_humification` (defaults to
  [residue_humification](https://eduaguilera.github.io/whep/reference/residue_humification.md));
  `fodder_patterns` (only read under
  `method_unspatialized = "fodder_pattern"`: per-cell fodder crop area
  in the `crop_patterns` schema, defaulting to the pooled Monfreda et
  al. (2008) forage layer from the `spatialize-fodder-patterns` pin, or
  rebuilt from the rasters under `WHEP_MONFREDA_DIR` when that is set).

- years:

  Optional integer vector of calendar years to keep. `NULL` (default)
  keeps every year the inputs cover. Threaded into the default NPP and
  manure readers so they slice to the requested years; ignored for
  inputs supplied via `data`.

- method_unspatialized:

  What happens to a polity-crop whose crop has no hectares in the
  (time-invariant) `crop_patterns` layer. `"fodder_pattern"` (default)
  first places the fodder crops (FAOSTAT items 636-649, 651 and 655) on
  the pooled 16 forage layers of Monfreda, Ramankutty and Foley (2008,
  [doi:10.1029/2007GB002947](https://doi.org/10.1029/2007GB002947) ),
  which the crop-pattern pin omits, gridded exactly as a crop-pattern
  crop is. The layers are pooled because the per-item ones follow the
  circa-2000 reporting vocabulary, not where each item is grown later.
  Whatever the layer still cannot place is reallocated as under
  `"reallocate"`. The layer is read from the
  `spatialize-fodder-patterns` pin (built by
  `inst/scripts/prepare_fodder_patterns.R`); setting `WHEP_MONFREDA_DIR`
  to the `HarvestedAreaYield175Crops_Geotiff` folder of the Monfreda
  archive (`inst/scripts/download/download_monfreda.R`) rebuilds it from
  the rasters instead, and `data$fodder_patterns` replaces it. It aborts
  rather than falling back to uniform reallocation when the layer is
  empty or a set `WHEP_MONFREDA_DIR` is wrong. The layer codes are
  matched on the layer names, as the archive's metadata gives no FAO
  name for them (assumed, unverified against a Monfreda table). At 2010
  it moves 83.6 Mt C between cells relative to `"reallocate"`, with
  polity totals unchanged. `"reallocate"` spreads that carbon over the
  polity's crop-pattern cropland cells in proportion to each cell's
  total cropland area, and puts it on the crop's FAOSTAT national
  harvested area, so the polity's gridded carbon mass equals its
  national mass; this is the rule the sibling nitrogen spatialization
  already applies to the same gap
  ([`spatialize_country_n_to_crops()`](https://eduaguilera.github.io/whep/reference/spatialize_country_n_to_crops.md)),
  and was the default before whep#1118. `"drop"` discards it, which is
  what the package did before and what a caller who prefers a hole to a
  smear should ask for. Either way the mass and the affected crops are
  reported, and the choice is recorded in `method_unspatialized`.
  Reallocation needs a national area to put the carbon on, so a
  polity-crop with no `harvested_area` row – and a polity with no cell
  at all in the support, which no rule here can reach (see whep#1002) –
  is dropped under all three methods, reported separately. Under either
  `method_crop_weights`, the fodder layer only fills the polity-crops
  that year's crop weights do not place, and the 83.6 Mt C figure above
  was measured on the static weights.

- method_crop_weights:

  Where each crop's within-polity cell weights come from.
  `"spatialized"` (default) takes them from the spatialization engine's
  crop-level output,
  [`build_gridded_landuse()`](https://eduaguilera.github.io/whep/reference/build_gridded_landuse.md)
  run on the pinned spatialization inputs and the same cell support,
  year by year: the crop's placement follows that year's cropland, its
  irrigated share and the engine's per-cell capacity ceiling, so the
  carbon lands where the gridded land use puts the crop.
  `data$gridded_crops` supplies that output pre-built. `"static"` uses
  the time-invariant `crop_patterns` layer (`harvest_fraction` times
  each cell's cropland averaged over every year of the gridded-cropland
  pin), one map for every year, which is what the package did before
  (whep#1002). Measured on the pins, the L1 distance between the two
  cell-share vectors of a polity-crop (0 = same placement, 2 = disjoint)
  has an area-weighted mean of 0.30 in 1961, 0.44 in 2010 and 0.47
  in 2020. Polity totals are the same under both; only where the carbon
  sits moves. Recorded in `method_crop_weights`.

- method_manure_placement:

  Where the cropland manure carbon is put. `"livestock"` (default)
  places it where the animals are, the grain the gridded nitrogen
  balance uses for the same manure (whep#1300): the feed intake is
  spread to cells by gridded livestock heads on `country_grid` (the
  local grain of
  [`build_feed_intake_local()`](https://eduaguilera.github.io/whep/reference/build_feed_intake_local.md)),
  and
  [`build_livestock_nutrient_flows()`](https://eduaguilera.github.io/whep/reference/build_livestock_nutrient_flows.md)
  runs at `"subnational"` with `disposal_method = "polity_room"`, so
  each cell's collected manure goes to that cell's crops up to the 170
  kg N/ha EU Nitrates Directive (91/676/EEC) ceiling, the excess is
  trucked to neighbouring cells with room, and any post-transport
  residual fills remaining cropland room elsewhere in the same polity
  before any true polity-wide surplus is spread over the polity's
  cropland in proportion to cropland area (preventing extreme
  per-hectare blow-ups on trace-cropland cells while conserving polity
  manure mass). Its crop layer is that year's cell-crop area, the
  hectares the carbon is divided by. Manure with no crop – trucked in,
  or spread across the polity – is spread over its cell's crops by area,
  as the nitrogen balance spreads it, and manure on a cell with no crop
  over its polity's cropland; only a polity with no cropland cell loses
  it, with a warning. Measured at 2010, it places 322.1 Tg C of cropland
  manure where `"crop_area"` places 346.9 Tg C, because the cell-grain
  intake caps grazing at each cell's grass; 41.5% of the manure carbon
  sits on a different cell. `"crop_area"` allocates the polity's manure
  to its crops by harvested area and fans each polity-crop out to cells
  by crop area, as residue and roots are, which is what the package did
  before (whep#1307); it drops the over-cap manure the national
  allocation leaves with no crop (whep#805). A supplied `data$manure`
  must be keyed on cells (`sub_territory` a `"lon_lat"` cell id) under
  `"livestock"`; a national stream aborts. Recorded in
  `method_manure_placement`.

- residue_anchor:

  How the turnkey NPP reader prices sugar cane (`156`) and oil palm
  fruit (`254`) residues. `"ensemble"` (default) keeps the existing
  [`calculate_crop_npp()`](https://eduaguilera.github.io/whep/reference/calculate_crop_npp.md)
  ensemble unchanged. `"cbs_anchored"` prices both crops with the
  commodity-balance field-measurement anchors of
  [`get_primary_residues()`](https://eduaguilera.github.io/whep/reference/get_primary_residues.md)
  (Hassuani, da Silva & Neves 2005, 0.14 t DM per t fresh sugar cane
  stalk; Agensi Inovasi Malaysia 2013, 60 Mt DM / 83.09 Mt fresh oil
  palm fruit bunches; whep#1653), reducing global cropland soil-returned
  residue carbon by 20.1 Tg C (2010) and 31.6 Tg C (2020), root carbon
  by 12.5 Tg C (2010) and 19.8 Tg C (2020), and soil-returned residue
  plus root nitrogen by 0.56 Tg N (2010) and 0.89 Tg N (2020). Passing
  `"cbs_anchored"` alongside a pre-computed `data$npp` aborts rather
  than silently ignoring the argument. Recorded in
  `method_residue_anchor` (`"supplied"` when `data$npp` is supplied).

- example:

  If `TRUE`, return a small fixture instead of reading remote data.
  Defaults to `FALSE`.

## Value

A tibble keyed by `(lon, lat, polity_code, item_prod_code, year)` at
`"grid"` resolution (or `(polity_code, item_prod_code, year)` at
`"polity"`, or legacy `area_code` when legacy inputs are supplied), with
`residue_c_mgc_ha_yr`, `root_c_mgc_ha_yr`, `weed_c_mgc_ha_yr`,
`manure_c_mgc_ha_yr`, `total_c_input_mgc_ha_yr`, `input_cn` (the C:N of
the components whose nitrogen is known), `input_n_mgn_ha_yr` (their
nitrogen, Mg N per hectare per year, so `input_cn` times it is their
carbon), `residue_n_mgn_ha_yr` and `root_n_mgn_ha_yr` (the soil-returned
residue and root nitrogen within it, `NA` where unknown),
`humified_fraction`, `method_c_input`, `method_unspatialized`,
`method_crop_weights`, `method_manure_placement`,
`method_residue_anchor` and `crop_area_ha` – the crop's area at that
grain on the basis the densities are computed on: the
FAOSTAT-renormalised cell area where a national harvested area was
supplied, the spatialized area otherwise, so a consumer can recover the
carbon mass without re-deriving it – plus the polity columns below.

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
build_soil_carbon_inputs(example = TRUE)
#> # A tibble: 4 × 19
#>    year polity_code   reporting_polity_code reporting_polity_name
#>   <int> <chr>         <chr>                 <chr>                
#> 1  2020 ARM-1991-2025 ARM-1991-2025         Armenia              
#> 2  2020 ARM-1991-2025 ARM-1991-2025         Armenia              
#> 3  2020 ARM-1991-2025 ARM-1991-2025         Armenia              
#> 4  2020 ARM-1991-2025 ARM-1991-2025         Armenia              
#> # ℹ 15 more variables: reporting_polity_has_geometry <lgl>, lon <dbl>,
#> #   lat <dbl>, item_prod_code <chr>, crop_area_ha <dbl>,
#> #   residue_c_mgc_ha_yr <dbl>, root_c_mgc_ha_yr <dbl>, weed_c_mgc_ha_yr <dbl>,
#> #   manure_c_mgc_ha_yr <dbl>, total_c_input_mgc_ha_yr <dbl>,
#> #   humified_fraction <dbl>, method_c_input <chr>, method_unspatialized <chr>,
#> #   method_crop_weights <chr>, method_manure_placement <chr>
```
