# Livestock feed intake

Get amount of items used for feeding livestock.

## Usage

``` r
get_feed_intake(
  example = FALSE,
  grain = c("national", "local"),
  demand_tier = c("ipcc", "fcr"),
  feed_mode = c("historical", "scenario"),
  years = NULL,
  feed_eligibility = c("feed_table", "none"),
  feed_loss = c("wirsenius", "flat", "none"),
  format = c("redistribute", "cbs")
)
```

## Arguments

- example:

  If `TRUE`, return a small example output without downloading remote
  data. Default is `FALSE`.

- grain:

  Spatial grain of the feed allocation. `"national"` (default, one
  allocation per country) or `"local"` (the per-cell 0.5-degree engine,
  which is heavy and run via
  [`build_feed_intake_local()`](https://eduaguilera.github.io/whep/reference/build_feed_intake_local.md);
  calling it here redirects there).

- demand_tier:

  Demand-estimation tier. `"ipcc"` (default, the rigorous IPCC Tier-2
  energy demand for the ruminant species it covers, Bouwman FCR for pigs
  and poultry, Krausmann per-head for draft / other species) or `"fcr"`
  (the Bouwman / Krausmann feed-conversion magnitude for every species).
  Both grains allocate with
  [`redistribute_feed()`](https://eduaguilera.github.io/whep/reference/redistribute_feed.md).

- feed_mode:

  Whether to distribute surplus feed availability. `"historical"`
  (default) suppresses the surplus-distribution pass: the CBS feed
  element is treated as realised consumption, so leftover availability
  is not dumped onto variable-demand livestock (which would inflate
  non-grass intake). `"scenario"` distributes the surplus.

- years:

  Integer vector of years to build, or `NULL` (default) for every year
  in the production data (1850-2023 via the LUH2 extension). Restricting
  the range cuts run time proportionally; allocation is independent per
  year, so a subset returns exactly the same rows for those years.

- feed_eligibility:

  Which feeds each livestock category may receive. `"feed_table"`
  (default) follows `feed_taxonomy`: an item with a grazer feed type but
  no granivore feed type (straw and green fodder) is fibrous roughage
  that pigs and poultry do not eat, so it is never allocated to them, at
  any allocation level. Granivore demand that the feeds they may eat
  cannot cover stays unmet rather than being filled with roughage.
  `"none"` lets any category receive any item (the behaviour before
  whep#1218), for sensitivity analysis.

- feed_loss:

  Share of the Commodity Balance Sheet `feed` element lost between
  distribution and intake. FAOSTAT books storage and transport losses in
  a separate element, so the `feed` element is already net of them.
  `"wirsenius"` (default) applies the per-class losses of Wirsenius
  (2000, sections 3.1.2 and 3.1.5): none on Food Balance Sheet products
  and processing by-products, 10% on crop residues (`Straw`,
  `Other crop residues`), 20% on harvested grass, legume and cereal
  fodder (hay-making and ensiling, harvest to intake) and 5% on fodder
  vegetables and roots; temporary grassland, booked as grazed grass,
  carries none. `"flat"` applies 10% to every item, the unsourced factor
  used before whep#1420. `"none"` takes the `feed` element as intake.
  Grass from the grassland sink and scavenging are not Commodity Balance
  Sheet items and carry no loss under any method.

- format:

  Output schema to return:

  - `"redistribute"` (default): the canonical
    [`redistribute_feed()`](https://eduaguilera.github.io/whep/reference/redistribute_feed.md)
    per-livestock-category schema (`year`, `territory`, `sub_territory`,
    `livestock_category`, `item_cbs_code`, `feed_group`, `feed_quality`,
    `demand_dm_t`, `intake_dm_t`, `scaling_factor`, `hierarchy_level`,
    `requested_item`, `source_compartment`, `fixed_demand`,
    `method_feed_eligibility`), plus `area_code` and reporting polity
    columns. This passes directly into
    [`estimate_n_excretion()`](https://eduaguilera.github.io/whep/reference/estimate_n_excretion.md)
    and
    [`build_livestock_nutrient_flows()`](https://eduaguilera.github.io/whep/reference/build_livestock_nutrient_flows.md).

  - `"cbs"`: the reshaped per-animal Commodity Balance Sheet view
    (`year`, `area_code`, `live_anim_code`, `item_cbs_code`,
    `feed_type`, `supply`, `intake`, `intake_dry_matter`, `loss`,
    `loss_share`), plus reporting polity columns, used by supply-use,
    grazing footprint, and diet-quality consumers. Dry-matter intake is
    conserved identically between the two formats
    (`sum(intake_dm_t) == sum(intake_dry_matter)`).

## Value

A tibble with realised livestock feed intake.

With `format = "redistribute"` (default), one row per allocated
`year x territory x livestock_category x item` in the canonical
[`redistribute_feed()`](https://eduaguilera.github.io/whep/reference/redistribute_feed.md)
contract:

- `year`: Calendar year.

- `area_code`: Numeric area code corresponding to `territory`, alongside
  the reporting polity columns below.

- `territory`: Character territory identifier
  (`as.character(area_code)`).

- `sub_territory`: Sub-territory identifier (`NA` at national grain).

- `livestock_category`: Livestock category (e.g. `Cattle_milk`, `Pigs`).

- `item_cbs_code`: Allocated CBS feed item code (`NA` for unlimited
  grassland sink).

- `feed_group`: Feed group from `feed_taxonomy` (e.g. `Cereals`,
  `grass`).

- `feed_quality`: Feed quality class (e.g. `high_quality`, `grass`,
  `residues`, `scavenging`).

- `demand_dm_t`, `intake_dm_t`: Demanded and realised intake in
  dry-matter tonnes.

- `scaling_factor`, `hierarchy_level`, `requested_item`,
  `source_compartment`, `fixed_demand`, `method_feed_eligibility`:
  Allocation diagnostics from
  [`redistribute_feed()`](https://eduaguilera.github.io/whep/reference/redistribute_feed.md).

With `format = "cbs"`, the reshaped per-animal table with columns:

- `year`: The year in which the recorded event occurred.

- `area_code`: The code of the country where the data is from. For code
  details see e.g.
  [`add_area_name()`](https://eduaguilera.github.io/whep/reference/add_area_name.md).

- `live_anim_code`: Commodity balance sheet code for the type of
  livestock that is fed. For code details see e.g.
  [`add_item_cbs_name()`](https://eduaguilera.github.io/whep/reference/add_item_cbs_name.md).

- `item_cbs_code`: The code of the item that is used for feeding the
  animal. For code details see e.g.
  [`add_item_cbs_name()`](https://eduaguilera.github.io/whep/reference/add_item_cbs_name.md).

- `feed_type`: The type of item that is being fed (`animals`, `crops`,
  `residues`, `grass`, or `scavenging`).

- `supply`, `intake`: Fresh-matter feed supply and intake in tonnes.

- `intake_dry_matter`: Realised intake in dry-matter tonnes.

- `loss`, `loss_share`: Distribution loss and share (zero under the
  demand-pull allocator).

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
get_feed_intake(example = TRUE)
#> # A tibble: 10 × 20
#>     year area_code polity_area_code reporting_polity_code reporting_polity_name
#>    <int>     <int>            <int> <chr>                 <chr>                
#>  1  2010       203              203 ESP-1800-2025         Spain                
#>  2  2010       203              203 ESP-1800-2025         Spain                
#>  3  2010       203              203 ESP-1800-2025         Spain                
#>  4  2010       203              203 ESP-1800-2025         Spain                
#>  5  2010       203              203 ESP-1800-2025         Spain                
#>  6  2010       203              203 ESP-1800-2025         Spain                
#>  7  2010       203              203 ESP-1800-2025         Spain                
#>  8  2010       203              203 ESP-1800-2025         Spain                
#>  9  2010       203              203 ESP-1800-2025         Spain                
#> 10  2010        79               79 DEU-1990-2025         Germany              
#> # ℹ 15 more variables: reporting_polity_has_geometry <lgl>, territory <chr>,
#> #   sub_territory <chr>, livestock_category <chr>, item_cbs_code <int>,
#> #   feed_group <chr>, feed_quality <chr>, demand_dm_t <dbl>, intake_dm_t <dbl>,
#> #   scaling_factor <dbl>, hierarchy_level <chr>, requested_item <int>,
#> #   source_compartment <chr>, fixed_demand <lgl>, method_feed_eligibility <chr>
get_feed_intake(example = TRUE, format = "cbs")
#> # A tibble: 11 × 14
#>     year area_code polity_area_code reporting_polity_code reporting_polity_name 
#>    <int>     <int>            <int> <chr>                 <chr>                 
#>  1  1967        96               96 HKG-1898-2025         Hong Kong (1898-2025) 
#>  2  1978        33               33 CAN-1949-2025         Canada                
#>  3  1978       226              226 UGA-1962-2025         Uganda                
#>  4  1978       234              234 URY-1828-2025         Uruguay               
#>  5  1985        72               72 FRS-1977-2025         Djibouti (formerly Fr…
#>  6  1996        10               10 AUS-1901-2025         Australia             
#>  7  1996       244              244 WSM-1900-2025         Samoa                 
#>  8  2003       191              191 VCT-1833-2025         Saint Vincent and the…
#>  9  2010       170              170 PER-1942-2025         Peru                  
#> 10  2010       235              235 UZB-1991-2025         Uzbekistan            
#> 11  2021        59               59 EGY-1979-2025         Egypt                 
#> # ℹ 9 more variables: reporting_polity_has_geometry <lgl>,
#> #   live_anim_code <int>, item_cbs_code <int>, feed_type <chr>, supply <dbl>,
#> #   intake <dbl>, intake_dry_matter <dbl>, loss <dbl>, loss_share <dbl>
```
