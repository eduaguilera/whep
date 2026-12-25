# Diagnose parent-reused-ISO3 partitions in the polity succession graph

Censuses every polity in `polities` whose direct successors include both
its own `iso3_code` and at least one distinct `iso3_code` (a
parent-reused-ISO3 partition, such as `SUD-1956-2011` carrying `SDN` and
succeeded by `SDN-2011-2025` and `SSD-2011-2025`, or `SRB-2006-2008`
carrying `SRB` and succeeded by `SRB-2008-2025` and `KOS-2008-2025`,
issue \#933).

For each partition, compares the legacy `"stop_at_iso3"` successor walk
against opt-in `"descend_partition"` against `iso3_codes` (or the live
polity ISO3 vocabulary when omitted), identifies any crosswalk reporting
periods that stop on that partition node, and lists ISO3 codes recovered
or still missing after descending. When `wpp_population` is supplied,
adds exact population totals under both policies at each partition's
latest active year covered by `wpp_population`.

UN WPP 2024 publishes Kosovo under the ISO 3166-1 user-assigned code
`"XKX"`, whereas `whep-polities` publishes `KOS-2008-2025` under
`iso3_code = "KOS"`. Inputs carrying `"XKX"` are matched to `"KOS"`
inside this diagnostic.

## Usage

``` r
diagnose_reused_iso3_partitions(
  iso3_codes = NULL,
  wpp_population = NULL,
  polities = whep::polities,
  crosswalk = whep::polity_area_crosswalk,
  max_depth = 12L
)
```

## Arguments

- iso3_codes:

  Optional character vector of ISO3 codes published by the target
  source. Defaults to the unique ISO3 codes in `wpp_population` when
  supplied, or to the live polities' `iso3_code` values in `polities`
  otherwise.

- wpp_population:

  Optional population tibble with columns `year`, `iso3c`, and
  `population` (persons), such as the output of
  [`read_wpp_population()`](https://eduaguilera.github.io/whep/reference/read_wpp_population.md).
  Never reads disk or network on its own.

- polities:

  Polity table carrying `polity_code`, `polity_name`, `iso3_code`,
  `start_year`, `end_year`, and `successor`. Defaults to
  [polities](https://eduaguilera.github.io/whep/reference/polities.md).

- crosswalk:

  Optional crosswalk table (defaults to
  [polity_area_crosswalk](https://eduaguilera.github.io/whep/reference/polity_area_crosswalk.md))
  used to report `in_crosswalk` and `crosswalk_dependents`. Set to
  `NULL` to skip crosswalk scanning.

- max_depth:

  Maximum successor-walk depth, default `12L`.

## Value

A tibble sorted by `polity_code` with one row per parent-reused-ISO3
partition: `polity_code`, `polity_name`, `own_iso3`, `start_year`,
`end_year`, `direct_successors`, `direct_missed_iso3`, `in_crosswalk`,
`crosswalk_dependents`, `iso3_stop`, `iso3_descend`, `n_iso3_stop`,
`n_iso3_descend`, `recovered_iso3`, and `unreached_iso3`. When
`wpp_population` is supplied, also includes `pop_year`, `pop_stop`,
`pop_descend`, `pop_diff`, and `pop_pct_diff`.

## See also

[`population_source_reach()`](https://eduaguilera.github.io/whep/reference/population_source_reach.md),
[`read_wpp_population()`](https://eduaguilera.github.io/whep/reference/read_wpp_population.md),
[polities](https://eduaguilera.github.io/whep/reference/polities.md).

## Examples

``` r
diag_tbl <- diagnose_reused_iso3_partitions()
diag_tbl[, c("polity_code", "own_iso3", "iso3_stop", "iso3_descend")]
#> # A tibble: 17 × 4
#>    polity_code    own_iso3 iso3_stop                    iso3_descend            
#>    <chr>          <chr>    <chr>                        <chr>                   
#>  1 BCM-1916-1961  CMR      CMR                          CMR, NGA                
#>  2 CHN-1800-1860  CHN      CHN                          CHN, HKG                
#>  3 CHN-1914-1921  CHN      CHN                          CHN                     
#>  4 COL-1800-1830  COL      COL                          COL, ECU, PAN, VEN      
#>  5 COL-1830-1903  COL      COL                          COL, PAN                
#>  6 DEU-1871-1919  DEU      DEU                          DEU, POL                
#>  7 F248-1947-1991 YUG      BIH, HRV, MKD, MNE, SRB, SVN BIH, HRV, KOS, MKD, MNE…
#>  8 KOR-1945-1948  KOR      KOR                          KOR, PRK                
#>  9 MAN-1945-1950  MAN      CHN                          CHN                     
#> 10 NLD-1800-1830  NLD      NLD                          LUX, NLD                
#> 11 PAK-1949-1971  PAK      PAK                          BGD, PAK                
#> 12 PAP-1800-1860  PAP      ITA, VAT                     ITA, VAT                
#> 13 SAU-1924-2000  SAU      SAU                          SAU, YEM                
#> 14 SGP-1946-1963  SGP      SGP                          MYS, SGP                
#> 15 SRB-2006-2008  SRB      SRB                          KOS, SRB                
#> 16 SUD-1956-2011  SDN      SDN                          SDN, SSD                
#> 17 ZWE-1900-1953  ZWE      ZWE                          MWI, ZMB, ZWE           
```
