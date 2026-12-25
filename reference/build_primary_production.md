# Build primary production dataset

Construct the full primary production dataset from raw FAOSTAT inputs.
This is a convenience wrapper that chains the pipeline steps:

1.  `.read_production()` — read & reformat FAOSTAT data.

2.  `.fix_production()` — apply Global-ported corrections.

3.  `.dedup_production()` — keep one value per key across sources.

4.  `.qc_production()` — flag data-quality anomalies on the surviving
    (deduplicated) values.

## Usage

``` r
build_primary_production(
  start_year = 1850,
  end_year = 2023,
  smooth_carry_forward = FALSE,
  example = FALSE,
  show_duplicates = FALSE,
  historical_data = NULL,
  federation_land = c("auto", "successor_union", "none"),
  land_method = c("present_day", "historical_polity"),
  fodder_split = c("fao_mix", "equal"),
  meat_nes_backcast = c("agriland", "none"),
  backcast_method = c("ssm_proxy", "legacy"),
  gapfill_method = c("legacy", "ssm_peer", "ssm_proxy", "ssm_local"),
  include_uncertainty = FALSE,
  .raw_data = NULL
)
```

## Arguments

- start_year:

  Integer. First year to include. Default `1850`.

- end_year:

  Integer. Last year to include. Default `2023`.

- smooth_carry_forward:

  Logical. If `TRUE`, carry-forward tails are replaced with a linear
  trend. Default `FALSE`.

- example:

  Logical. If `TRUE`, return a small hardcoded example tibble instead of
  reading remote data. Default `FALSE`.

- show_duplicates:

  Logical. If `TRUE`, return only the rows that have competing sources
  in wide format (one column per source) for diagnostic comparison.
  Default `FALSE`.

- historical_data:

  Optional harmonized historical production rows to add before the LUH2
  historical extension. May be a data frame or a path to a parquet/csv
  file. Required semantic columns are `year`, `item_prod_code`, `unit`,
  `value`, and one of `area_code` or `polity_area_code`. Names such as
  `item_prod_name`, `item_cbs_name`, and `source` are used when present;
  WHEP item and area tables fill canonical names where possible. If
  supplied, `reporting_polity_code` or `polity_code` each nonblank
  identity must agree with the canonical consumer identity for the area
  and year. Missing or blank identity cells are ignored. A mismatch
  aborts rather than relabelling a whole territory as a component.
  Agreement checks routing, not equivalence of reconstructed source
  borders. Observed historical rows are retained, and LUH2 proxy filling
  can use them as anchors. **Rice supplied here is assumed to be on a
  paddy (rough-rice) basis** and is multiplied by the paddy-to-milled
  extraction rate, because WHEP's rice item is milled equivalent
  throughout; pre-divide by that rate if the series is already milled.
  Default `NULL`.

- federation_land:

  Character. How the pre-1962 LUH2 back-cast reaches an area whose
  territory is a dissolved federation. LUH2 land use is keyed on
  present-day ISO3, so 15 Belgium-Luxembourg, 51 Czechoslovakia, 228
  USSR and 248 Yugoslav SFR have no land record of their own.

  - `"auto"` (default) resolves to `"successor_union"` under
    `backcast_method = "ssm_proxy"` (automatically rescuing dissolved
    federations alongside native `BLX`/`CSK`/`SUN`/`YUG` rows in
    `gdp-population`) and `"none"` under `backcast_method = "legacy"`
    (preserving legacy pre-1962 totals bitwise).

  - `"successor_union"` rebuilds each federation's land series as the
    sum of its successor states' LUH2 land, resolved from the
    `successor` relation published in
    [polities](https://eduaguilera.github.io/whep/reference/polities.md).
    This back-casts 14.3% more of the 1961-62 production tonnage and
    therefore moves published pre-1962 values. Under
    `land_method = "historical_polity"` it reaches only the federations
    the historical table has no polygon for, and their rows keep the
    `LUH2_*` source label, not `LUH2_polity_*`.

  - `"none"` leaves them unmatched by LUH2 land; under `"legacy"` their
    pre-1962 production is not back-cast at all and the build warns.

- land_method:

  Character. Which borders the pre-1962 `ha` half of
  `tonnes = ha * t_ha` is measured on. The yield half is historical
  either way and is untouched by this argument.

  - `"present_day"` (default, current published behaviour) reads the
    `luh2-areas` pin, which is LUH2 land pre-aggregated to present-day
    ISO3, so a row labelled with the 1961 entity is measured on the
    borders that entity has today.

  - `"historical_polity"` measures it with
    [`build_historical_land_areas()`](https://eduaguilera.github.io/whep/reference/build_historical_land_areas.md):
    gridded LUH2 summed inside the polygon of the polity `area_code`
    resolved to in that year. It moves published pre-1962 values, needs
    `sf` and `terra`, and reads gridded LUH2 for every back-cast year,
    so it is minutes of extra work.

- fodder_split:

  Character. How an EU AgriDB fodder area is divided among the FAOSTAT
  items that share its Eurostat label (seven items share "Other plants
  harvested green from arable land", four "Other root crops n.e.c.").
  Either way the items together get exactly the reported area; until
  whep#654 each item could get all of it.

  - `"fao_mix"` (default) splits it in proportion to FAOSTAT's own item
    areas in that year, or in the nearest years that report them. A
    label FAOSTAT never gives an item area for in that country is split
    evenly.

  - `"equal"` gives every item sharing the label the same share.

- meat_nes_backcast:

  Character. What the pre-1962 back-cast does with item 1166, "Meat
  nes". FAO defines it as "including frog legs, marine mammals, etc."
  (FAO 1994, *Definition and Classification of Commodities*, chapter
  17, p. 92), so in whaling countries its 1961 anchor is mostly whale
  meat: FAOSTAT has 193 kt for Japan in 1963, against 186,501 t of whale
  meat in Japan's own 1963 statistics (Shapiro 1965, *The Fisheries of
  Japan*, US Fish and Wildlife Service Circular 233, Table 8, p. 13;
  whep#1538). WHEP has no whaling series to split the item on. Use
  [`diagnose_meat_nes_backcast()`](https://eduaguilera.github.io/whep/reference/diagnose_meat_nes_backcast.md)
  to quantify pre-1961 proxy exposure and post-1986 moratorium collapse
  signals per polity.

  - `"agriland"` (default, current published behaviour) extends the
    pre-1962 series with the standard herdless-livestock proxy:
    `"LUH2_SSM_agriland_pop"` (or `"LUH2_SSM_agriland"` / `"SSM_pop"`,
    and `"LUH2_polity_SSM_*"` under `land_method = "historical_polity"`)
    when `backcast_method = "ssm_proxy"`, or `"LUH2_agriland"` /
    `"LUH2_polity_agriland"` when `backcast_method = "legacy"`. Whatever
    marine-mammal meat the anchor holds is carried back in proportion to
    farmland and population covariates unrelated to historical whaling:
    under `"legacy"`, Japan's 1950-1960 back-cast is 1.89 Mt of the
    world's 6.46 Mt.

  - `"none"` omits proxy back-cast years of 1166 before 1962 in every
    polity under both `backcast_method = "ssm_proxy"` and `"legacy"`.
    Observed `FAOSTAT_prod` rows and values supplied through
    `historical_data` are kept unchanged. This also drops the
    terrestrial "other meat" the item holds elsewhere (France, India,
    Ethiopia), because the two cannot be told apart.

- backcast_method:

  Character. Method used for pre-1962 historical back-casting.

  - `"ssm_proxy"` (default) uses the 1D log-space local-level
    state-space proxy model
    ([`impute_whep_panel()`](https://eduaguilera.github.io/whep/reference/impute_whep_panel.md))
    with domain-grounded covariates verified on 20- and 40-year FAOSTAT
    holdouts and pre-1961 historical `international-yields`: LUH2
    `Cropland` for crops (population fallback), population for granivore
    livestock (pigs and poultry), `sqrt(agriland * pop)` for grazers,
    damped `GDPpc^0.25` (or `pop^0.25`) for livestock yields, and
    `international-yields` (with `pop^0.50` fallback) for crop yields,
    while conserving `tonnes = heads * t_head` and `tonnes = ha * t_ha`.
    Pre-1961 anchors use flag-weighted reliability and de-trended
    1961-1965 single-year shock down-weighting so isolated 1961
    anomalies (e.g., 1961 China famine or 1961 Spain drought) do not
    distort 1850-1960 while all observed values remain untouched.

  - `"legacy"` uses deterministic 1:1 LUH2 `Cropland`/`agriland` scaling
    ([`fill_proxy_growth()`](https://eduaguilera.github.io/whep/reference/fill_proxy_growth.md)),
    flat livestock yields
    ([`fill_linear()`](https://eduaguilera.github.io/whep/reference/fill_linear.md)),
    and deterministic `international-yields` scaling.

- gapfill_method:

  Character. Method used for post-1961 gap-filling of green fodder area
  (`ha`), livestock stocks (`heads`/`LU`), and national crop/livestock
  yields (`yield_c`). Observed values are never overwritten under any
  method (Policy 8).

  - `"legacy"` (default) uses per-series linear interpolation and flat
    end-value carry-forward
    ([`fill_linear()`](https://eduaguilera.github.io/whep/reference/fill_linear.md)).
    Kept as the default per Policy 7 because empirical staggered 5-fold
    country holdouts on real WHEP pins show mixed regime trade-offs
    across surfaces (below).

  - `"ssm_peer"` uses the 1D log-space state-space model with
    region-by-item peer trajectories
    (`impute_whep_panel(method = "ssm_peer")`). On real-data staggered
    5-fold country holdouts, relative to `"legacy"`, `"ssm_peer"`
    reduces RMSE by 7.6% on fodder 5-year interior gaps (0.4610 vs
    0.4989; n = 1,524), 0.6% on fodder 10-year forward tails (0.6617 vs
    0.6659; n = 3,314), 7.4% on livestock stock 5-year interior gaps
    (0.1598 vs 0.1725; bias -73%; n = 9,438), and 0.9% on crop yield
    5-year forward tails (0.2847 vs 0.2874; n = 4,172), while slightly
    trailing `"legacy"` on livestock 5-year forward tails (0.2057 vs
    0.2026; n = 9,263) and crop yield 5-year interior gaps (0.2151 vs
    0.2141; n = 4,191), and delivers calibrated 90% intervals (78-87%
    empirical coverage when `include_uncertainty = TRUE`).

  - `"ssm_proxy"` adds national harvested cropland area (`dm_yield$ha`)
    with empirical-Bayes shrinkage alongside region-by-item peers for
    fodder area (reducing fodder 10-year forward RMSE by 1.8%, 0.6538 vs
    0.6659, and 5-year interior RMSE by 4.3%, 0.4776 vs 0.4989), falling
    back cleanly to `"ssm_peer"` for livestock stocks and yields where
    no external post-1961 proxy column is attached.

  - `"ssm_local"` uses the per-series local-level log-space state-space
    smoother without cross-country pooling, providing calibrated
    uncertainty intervals on isolated series.

- include_uncertainty:

  Logical. If `FALSE` (default), return the standard column schema. If
  `TRUE`, append `imputation_status`, `value_sd_log`, `value_lower`, and
  `value_upper` (90% log-normal intervals from FAOSTAT flag reliability
  on observed rows and calibrated state-space variance on `"ssm_proxy"`
  back-cast and non-`"legacy"` post-1961 gap-filled rows).

- .raw_data:

  Optional tibble with the same structure as the output of the internal
  `.read_production()` step. When supplied, the remote-data read is
  skipped entirely and the pipeline starts from `.fix_production()`.
  Columns required: `year`, `area`, `area_code`, `item_prod`,
  `item_prod_code`, `item_cbs`, `item_cbs_code`, `live_anim`,
  `live_anim_code`, `unit`, `value`, `source`. `fao_flag` is used when
  present and completed as `NA` when it is not. Default `NULL`.

## Value

A tibble with the columns of
[`get_primary_production()`](https://eduaguilera.github.io/whep/reference/get_primary_production.md)
plus `polity_code` and `fao_flag`: `year`, canonical `polity_code`,
legacy numeric `area_code`, numeric `polity_area_code`,
`reporting_polity_code`, `reporting_polity_name`,
`reporting_polity_has_geometry`, `item_prod_code`, `item_cbs_code`,
`live_anim_code`, `unit`, `value`, `source`, and `fao_flag`. Item names
can be recovered via
[`add_item_prod_name()`](https://eduaguilera.github.io/whep/reference/add_item_prod_name.md)
and related helpers. When `show_duplicates = TRUE`, returns a wide
tibble with one column per source showing the competing values.

`fao_flag` is FAOSTAT's own observation-status code for the value (`"A"`
official, `"E"` estimated, `"I"` imputed, `"M"`, `"X"`), and it
describes the number in `value` rather than the row's item or area. It
is `NA` wherever the number is not one FAOSTAT published under a flag,
which is most rows that are not `unit == "tonnes"` or `unit == "ha"`:

- WHEP's own yields (`t_ha`, `t_LU`, `t_head`) are ratios it computes,
  so FAOSTAT's separate Yield flag is not a statement about them;

- `LU` and `heads` are livestock-unit conversions summed over an
  animal's products, and `slaughtered_heads` is one FAOSTAT count split
  across CBS items by shares;

- a gap-filled, back-cast, imputed or reconstructed value
  (`fill_linear`, `imputed_yield`, `LUH2_*`, `EuropeAgriDB`,
  `DM_yield_estimate`, `Estimated`) is WHEP's estimate, not a reported
  figure – and a `FAOSTAT_prod` row can still be one of these, because
  `source` is resolved per key while the flag is resolved per quantity;

- a value summed or averaged from parts whose flags disagree is dropped
  rather than credited to one of them (whep#581).

Measured on a real 2010-2013 build: 45.5% of rows carry a flag, 91.7% of
`tonnes` rows and 88.2% of `ha` rows.

Green fodder area is reconstructed, and `source` says how. FAOSTAT
reports fodder tonnage only (`faostat-production-old`, to 2012); EU
AgriDB reports area and yield (to 2019), and its rows read
`"EuropeAgriDB"`. A fodder area held flat past its series' last
observation reads `"DM_yield_estimate_carried_forward"`, one held flat
before its first `"DM_yield_estimate_carried_backward"`, and one
interpolated between two observations `"DM_yield_estimate"`. From 2013
every non-EU fodder area is its 2012 value carried forward: measured on
the real inputs, 75.0 of the 100.0 Mha of green fodder area in 2013,
against 2.2 of 99.5 Mha in 2012. A fodder series therefore changes what
it is made of at 2012/2013 with no change in level (whep#1027). That is
why
[`check_series_jumps()`](https://eduaguilera.github.io/whep/reference/check_series_jumps.md)
finds nothing at 2013 in fodder area per country (no area of 100 is
flagged), and why it finds the break at once in the yearly share of
fodder area whose `source` is a carried one (0.022 to 0.750, a ratio of
33.5).

Pre-1961 crop yields back-cast from `international-yields` are guarded
against isolated upward spikes above 5x their own series' centred
11-year median (`whep#1652`). Where the guard replaces a spiked proxy
yield with that median, the resulting back-cast `t_ha` and `tonnes` rows
append `":yield_spike_replaced"` to `source` (for example
`"LUH2_cropland:yield_spike_replaced"` or
`"LUH2_SSM_cropland:yield_spike_replaced"`), while `ha` and unreplaced
rows keep their base `source` label (`whep#1669`).

## Examples

``` r
build_primary_production(example = TRUE)
#> # A tibble: 10 × 12
#>     year polity_code      reporting_polity_code reporting_polity_name    
#>    <dbl> <chr>            <chr>                 <chr>                    
#>  1  1912 PAK-WP-1949-1971 PAK-WP-1949-1971      West Pakistan (1949-1971)
#>  2  2012 JOR-1946-2025    JOR-1946-2025         Jordan                   
#>  3  1943 CHN-1950-2025    CHN-1950-2025         China (PRC)              
#>  4  1979 COM-1975-2025    COM-1975-2025         Comoros                  
#>  5  1910 MNG-1921-2025    MNG-1921-2025         Mongolia                 
#>  6  1867 GIN-1958-2025    GIN-1958-2025         Guinea                   
#>  7  1939 BLX-1850-1999    BLX-1850-1999         Belgium-Luxembourg       
#>  8  1935 CHE-1800-2025    CHE-1800-2025         Switzerland              
#>  9  1937 ARG-1902-2025    ARG-1902-2025         Argentina                
#> 10  2000 ARG-1902-2025    ARG-1902-2025         Argentina                
#> # ℹ 8 more variables: reporting_polity_has_geometry <lgl>,
#> #   item_prod_code <chr>, item_cbs_code <dbl>, live_anim_code <chr>,
#> #   unit <chr>, value <dbl>, source <chr>, fao_flag <chr>
```
