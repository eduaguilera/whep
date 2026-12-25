# Map FAO FishStat Global Production rows to WHEP CBS fish items

Maps FishStat Global Production observations onto WHEP Commodity Balance
Sheet (CBS) fish items (`2761` through `2767`, `2769`, and `2775`) via
the verified FAO ISSCAAP concordance in
`inst/extdata/harmonization/fishstat_cbs_bridge.csv` (FAO Yearbook 2021
(published 2024), Annex A.8,
[doi:10.4060/cc9523en](https://doi.org/10.4060/cc9523en) ).

Primary live-weight capture and aquaculture cover the nine primary CBS
fish and aquatic-plant items. Processed fish oils (`2781` Fish, Body Oil
and `2782` Fish, Liver Oil) are secondary products with no primary
ISSCAAP live-weight series. Non-food or out-of-CBS ISSCAAP groups
(aquatic mammals `61`-`64`, turtles `72`, crocodiles `73`, pearls and
shells `81`, corals `82`, and sponges `83`) are classified as
`"held_scope"`. Any observation whose ISSCAAP group is missing or absent
from `bridge` is classified as `"unmapped"` and triggers a
`whep_fishstat_unmapped_species` warning.

## Usage

``` r
map_fishstat_to_cbs(
  fishstat,
  bridge = NULL,
  aggregate = TRUE,
  keep_unmapped = FALSE
)
```

## Arguments

- fishstat:

  Data frame or tibble from
  [`read_fishstat_production()`](https://eduaguilera.github.io/whep/reference/read_fishstat_production.md)
  (or a compatible table with `value` and either `isscaap_group_name` or
  `isscaap_group`).

- bridge:

  Optional data frame overriding the default ISSCAAP-to-CBS bridge table
  (`inst/extdata/harmonization/fishstat_cbs_bridge.csv`).

- aggregate:

  Logical scalar. If `TRUE` (default), sums live-weight tonnes by
  `year`, `polity_code`, `coverage_status` (when present),
  `item_cbs_code`, `item_cbs_name`, and `mapping_status`, also reporting
  `capture_tonnes` and `aquaculture_tonnes` when `production_source` is
  present. If `FALSE`, keeps observation-level rows.

- keep_unmapped:

  Logical scalar. If `FALSE` (default), drops `"held_scope"` and
  `"unmapped"` rows from the returned tibble while recording them in
  `attr(result, "unmapped_report")`. If `TRUE`, retains all rows with
  `item_cbs_code = NA_integer_` for non-mapped rows.

## Value

A tibble with `item_cbs_code`, `item_cbs_name`, `mapping_status`, and
live-weight mass (`value`). Always carries an `unmapped_report`
attribute summarizing every `"held_scope"` and `"unmapped"` ISSCAAP
group (row counts and live-weight tonnes).

## Examples

``` r
prod_ex <- read_fishstat_production(example = TRUE)
mapped <- map_fishstat_to_cbs(prod_ex)
mapped
#> # A tibble: 10 × 13
#>     year polity_code  coverage_status item_cbs_code item_cbs_name mapping_status
#>    <int> <chr>        <chr>                   <int> <chr>         <chr>         
#>  1  1950 JPN-1945-19… adopted                  2763 Pelagic Fish  mapped        
#>  2  1950 PER-1942-20… adopted                  2763 Pelagic Fish  mapped        
#>  3  1955 JPN-1952-20… adopted                  2763 Pelagic Fish  mapped        
#>  4  1955 PER-1942-20… adopted                  2763 Pelagic Fish  mapped        
#>  5  1955 USA-1867-19… adopted                  2762 Demersal Fish mapped        
#>  6  1960 JPN-1952-20… adopted                  2763 Pelagic Fish  mapped        
#>  7  1960 PER-1942-20… adopted                  2763 Pelagic Fish  mapped        
#>  8  1961 JPN-1952-20… adopted                  2763 Pelagic Fish  mapped        
#>  9  1961 PER-1942-20… adopted                  2763 Pelagic Fish  mapped        
#> 10  1961 USA-1959-20… adopted                  2762 Demersal Fish mapped        
#> # ℹ 7 more variables: value <dbl>, capture_tonnes <dbl>,
#> #   aquaculture_tonnes <dbl>, n_obs <int>, unit <chr>, source <chr>,
#> #   method_fish_prod <chr>
attr(mapped, "unmapped_report")
#> # A tibble: 0 × 5
#> # ℹ 5 variables: mapping_status <chr>, isscaap_group <int>,
#> #   isscaap_group_name <chr>, n_rows <int>, tonnes <dbl>
```
