# Build the gridded agricultural land support.

Assembles the physical agricultural land support that
[`build_n_inputs()`](https://eduaguilera.github.io/whep/reference/build_n_inputs.md)
allocates its non-crop-specific nitrogen terms over: per grid cell,
polity, year and CBS item, the hectares of agricultural land available
to receive nitrogen. Cropland hectares come from the LUH2-derived
`type_cropland` surface, split among crops by the harvested-area
composition of the crop allocation the nitrogen and soil carbon inputs
share (the spatialization engine's placement of each crop, whep#1002),
normalised within each polycell, so the physical cropland area is
apportioned rather than inflated by multicropping. Grassland hectares
come from
[`read_luh2_landuse()`](https://eduaguilera.github.io/whep/reference/read_luh2_landuse.md)'s
gridded grassland class and are all carried on CBS 3000, with no
intensive/extensive split inferred. Both sides are split across border
polities by the same `cell_polity` crosswalk.

Years with cropland but no grassland coverage (for example an injected
`data$grassland_ha` covering fewer years than cropland) keep their
cropland support and raise a warning naming the affected years. For
`grassland = "luh2"`, years past the LUH2 archive end (`2022` for
reference LUH2-GCB2022) follow the unified `beyond_horizon` policy
shared with
[`read_luh2_landuse()`](https://eduaguilera.github.io/whep/reference/read_luh2_landuse.md):
abort by default (`"error"`), or reuse the last available slice with a
warning and provenance (`"hold_last"`).

## Usage

``` r
build_ag_land_support(
  years = NULL,
  grassland = c("gridded_pasture", "luh2", "none"),
  polity_validity = c("keep", "flag", "drop"),
  beyond_horizon = c("error", "hold_last"),
  data = list(),
  example = FALSE
)
```

## Arguments

- years:

  Optional integer vector of calendar years to keep. `NULL` (default)
  keeps every year the cropland surface covers.

- grassland:

  Grassland-support source. `"gridded_pasture"` (default) is the
  prepared per-cell `pasture_ha` + `rangeland_ha` surface, which shares
  the cropland surface's grid and 1851-2023 span. `"luh2"` reads the
  same LUH2 classes through
  [`read_luh2_landuse()`](https://eduaguilera.github.io/whep/reference/read_luh2_landuse.md)
  and agrees with it where they overlap, ending in 2022 under
  LUH2-GCB2022 (see `beyond_horizon`). `"none"` returns cropland-only
  support, an explicit choice rather than a silent gap.

- polity_validity:

  What to do with a row whose `(area_code, year)` resolves to a polity
  that did not exist in that year (the cell-polity crosswalk has no year
  dimension, so an early-20th-century cell is labelled with its
  present-day territory). `"keep"` (default) keeps every row, which is
  the historical behaviour, and warns naming the rows, years and area
  codes involved. `"flag"` keeps them and adds the per-row logical
  `reporting_polity_out_of_span`, marking exactly which rows are
  stand-ins. `"drop"` removes them. All three warn; only `"drop"`
  changes the numbers. See
  [`polity_coverage_gaps()`](https://eduaguilera.github.io/whep/reference/polity_coverage_gaps.md),
  which reports the same rows for an already-built table.

- beyond_horizon:

  Policy when `grassland = "luh2"` requests calendar years past the last
  year present in LUH2 (`2022` for LUH2-GCB2022): `"error"` (default)
  aborts with a `whep_luh2_horizon` error; `"hold_last"` reuses the last
  available LUH2 slice with a `whep_luh2_horizon_held` warning and
  records the held years on `attr(result, "held_years")` and (for NetCDF
  reads) in
  [`get_provenance()`](https://eduaguilera.github.io/whep/reference/get_provenance.md).

- data:

  Optional named list of pre-loaded inputs to avoid remote reads:
  `cell_polity` (the
  [`build_cell_polity()`](https://eduaguilera.github.io/whep/reference/build_cell_polity.md)
  crosswalk), `type_cropland` (`lon`, `lat`, `year`, `luh2_type`,
  `type_ha`), `crop_allocation` (the shared crop allocation: a list of
  `weights` and `fallback`, built from the pinned spatialization inputs
  when absent), `harvested_area` (`polity_code`, `item_prod_code`,
  `year`, `faostat_area_ha`; from
  [`get_primary_production()`](https://eduaguilera.github.io/whep/reference/get_primary_production.md)
  when absent), `gridded_pasture` (`lon`, `lat`, `year`, `pasture_ha`,
  `rangeland_ha`), `states`
  ([`read_luh2_landuse()`](https://eduaguilera.github.io/whep/reference/read_luh2_landuse.md)'s
  raw LUH2 states) and `grassland_ha` (`lon`, `lat`, `polity_code`,
  `year`, `area_ha`, bypassing the grassland read entirely). Legacy
  `area_code` inputs are resolved once at entry. Each falls back to its
  reader when absent.

- example:

  If `TRUE`, return a small fixture instead of reading remote data.
  Defaults to `FALSE`.

## Value

A tibble with `lon`, `lat`, `polity_code` (or `area_code` for legacy
`area_code`-only callers), `item_cbs_code`, `year`, `land_use`
(`"cropland"` or `"grassland"`), positive `area_ha`, and
`surface_source` (a provenance label recording the
`pin:<alias>@<version>`, `override:<path>`, `luh2:...`, `supplied`, or
`none` source of `type_cropland`, `crop_allocation`, and `grassland`),
plus the polity columns below, plus `reporting_polity_out_of_span` when
`polity_validity = "flag"`. The same per-surface map is attached as a
named character vector on `attr(result, "whep_surface_source")`. Any
LUH2 grassland years held under `beyond_horizon = "hold_last"` are
recorded on `attr(result, "held_years")` (`integer(0)` when none were
held), and NetCDF provenance is attached when LUH2 states were read from
disk.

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
build_ag_land_support(example = TRUE)
#> # A tibble: 7 × 11
#>    year polity_code   reporting_polity_code reporting_polity_name
#>   <int> <chr>         <chr>                 <chr>                
#> 1  2010 AUS-1901-2025 AUS-1901-2025         Australia            
#> 2  2010 AUS-1901-2025 AUS-1901-2025         Australia            
#> 3  2010 AUS-1901-2025 AUS-1901-2025         Australia            
#> 4  2010 AUS-1901-2025 AUS-1901-2025         Australia            
#> 5  2010 AUS-1901-2025 AUS-1901-2025         Australia            
#> 6  2010 BWA-1966-2025 BWA-1966-2025         Botswana             
#> 7  2010 BWA-1966-2025 BWA-1966-2025         Botswana             
#> # ℹ 7 more variables: reporting_polity_has_geometry <lgl>, lon <dbl>,
#> #   lat <dbl>, item_cbs_code <int>, land_use <chr>, area_ha <dbl>,
#> #   surface_source <chr>
```
