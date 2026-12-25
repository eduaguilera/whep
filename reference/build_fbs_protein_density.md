# Build per-polity implied food protein density from FAOSTAT FBS.

Derives per-`(year, polity_code, item_cbs_code)` implied food protein
density (grams of protein per kilogram of fresh matter) from the
`faostat-fbs-old` (1961–2013) and `faostat-fbs-new` (2010–2023) Food
Balance Sheet pins (#1593). For each FAOSTAT reporting area, year, and
leaf food item (excluding item `2501` Population and `2900`–`2999` FBS
aggregate groups), the primary ratio is
`(element 674 * 365) / element 645` (protein supply in g/capita/day
times 365 divided by food supply in kg/capita/yr). Where
`faostat-fbs-new` rounds element `674` to `0` on small per-capita flows
that still report positive protein tonnes in element `671` and food
kilotonnes in element `5142`, or where only tonnage elements are
supplied, the ratio falls back to `element 671 / element 5142`
(`t / kt = g / kg`).

FAOSTAT area codes are resolved year-aware onto `polity_code` at
Boundary 1 following
[`read_fbs_population()`](https://eduaguilera.github.io/whep/reference/read_fbs_population.md)
(dropping aggregates with no polity such as `World` and area `351`
China, \#939), and multiple areas mapping to one polity-year are
combined by food-weighted mean. `faostat-fbs-new` wins on overlapping
`(year, polity_code, item_cbs_code)` cells. Non-positive food, negative
protein, non-finite ratios, and physically impossible densities above
`1000` g protein per kg fresh matter are dropped.

Under the default `rice_basis = "milled"`, rice densities align to
WHEP's milled-equivalent `cbs_food` contract for item `2807` (#751).
`faostat-fbs-old` item `2805` (`Rice (Milled Equivalent)`) is remapped
to `2807` unchanged, and `faostat-fbs-new` item `2807` (reported on a
paddy basis) is divided by `.rice_milled_extraction_rate()` (`0.67`).
Set `rice_basis = "raw"` to leave raw FBS rice item codes and paddy
densities unmodified.

## Usage

``` r
build_fbs_protein_density(
  years = NULL,
  data = list(),
  rice_basis = c("milled", "raw"),
  example = FALSE
)
```

## Arguments

- years:

  Optional numeric or integer vector of calendar years to retain. `NULL`
  (default) keeps every year present in the pins.

- data:

  Optional named list of pre-loaded raw FBS pins (`fbs_old` and/or
  `fbs_new`) in their long FAOSTAT layout (`Area Code`, `Item Code`,
  `Element Code`, `Year`, `Value`). Falls back to
  [`whep_read_file()`](https://eduaguilera.github.io/whep/reference/whep_read_file.md)
  for whichever is absent.

- rice_basis:

  Mass basis for rice: `"milled"` (default, matching WHEP `cbs_food`
  item `2807`) or `"raw"` (unmodified FBS item codes and paddy
  densities).

- example:

  If `TRUE`, return a small fixture instead of reading remote data.
  Defaults to `FALSE`.

## Value

A tibble keyed by `year`, `polity_code`, `item_cbs_code` with
`protein_g_kg_fm` (numeric, grams of protein per kilogram fresh matter
in `[0, 1000]`) and `fbs_density_source` (`"FAOSTAT FBS new"` or
`"FAOSTAT FBS old"`), plus the reporting polity columns below.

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
build_fbs_protein_density(example = TRUE)
#> # A tibble: 5 × 8
#>    year polity_code   reporting_polity_code reporting_polity_name   
#>   <int> <chr>         <chr>                 <chr>                   
#> 1  2010 ESP-1800-2025 ESP-1800-2025         Spain                   
#> 2  2010 GTM-1821-2025 GTM-1821-2025         Guatemala               
#> 3  2010 MEX-1848-2025 MEX-1848-2025         Mexico                  
#> 4  2010 MWI-1964-2025 MWI-1964-2025         Malawi                  
#> 5  2010 USA-1959-2025 USA-1959-2025         United States of America
#> # ℹ 4 more variables: reporting_polity_has_geometry <lgl>, item_cbs_code <int>,
#> #   protein_g_kg_fm <dbl>, fbs_density_source <chr>
```
