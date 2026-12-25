# Diagnose pre-1961 "Meat nes" (1166) back-cast exposure and collapse signals

Quantifies per-polity pre-1961 land- and population-proxy back-cast
exposure for FAOSTAT item `1166` ("Meat nes") and screens for post-1986
commercial whaling moratorium collapse signals (`whep#1538`). Under FAO
(1994, *Definition and Classification of Commodities*, chapter 17, p.
92), item `1166` includes marine mammals alongside terrestrial minor
meats, so in whaling countries such as Japan its 1961 anchor is mostly
whale meat (Shapiro 1965, *The Fisheries of Japan*, US Fish and Wildlife
Service Circular 233, Table 8, p. 13).

For each polity present for `item_code`, the helper reports the 1961
anchor, the 1961-1965 peak, the post-1986 moratorium median
(`1987:2000`), the collapse ratios relative to 1961 and to the 1961-1965
peak, and the total `1850:1960` proxy back-cast mass and row count. When
a `source` column is present, only proxy back-cast rows (labels matching
[`build_primary_production()`](https://eduaguilera.github.io/whep/reference/build_primary_production.md)'s
`"legacy"` and `"ssm_proxy"` back-cast suffixes) are counted toward
pre-1961 back-cast exposure, so observed historical rows are excluded.
When `source` is absent, all finite `1850:1960` rows are counted.

The default `collapse_ratio_threshold = 0.25` (a drop of at least 75
percent from the 1961 anchor or the 1961-1965 peak into `1987:2000`) is
an assumed, unverified screening heuristic, not a sourced marine-share
estimator. Non-mutating diagnostic; alters no published production
value.

## Usage

``` r
diagnose_meat_nes_backcast(
  production,
  item_code = 1166L,
  collapse_ratio_threshold = 0.25,
  min_anchor_value = 0
)
```

## Arguments

- production:

  Data frame, tibble, or `data.table` of production rows with columns
  `year`, `item_prod_code`, `value`, and a territorial key
  (`polity_code`, `reporting_polity_code`, or `area_code`). When a
  `unit` column is present and contains `"tonnes"`, rows are filtered to
  `"tonnes"` so head counts are never mixed into mass totals; otherwise
  mixed units abort. An optional `source` column separates proxy
  back-cast rows from observed pre-1961 rows.

- item_code:

  Integer scalar. FAOSTAT production item code to diagnose. Default
  `1166L` ("Meat nes").

- collapse_ratio_threshold:

  Numeric scalar in `(0, 1]`. Polities with positive pre-moratorium
  output above `min_anchor_value`, at least one observation in
  `1987:2000`, and either `collapse_ratio` or `peak_collapse_ratio` at
  or below this threshold receive `moratorium_collapse_flag = TRUE`.
  Assumed, unverified screening threshold; default `0.25`.

- min_anchor_value:

  Non-negative numeric scalar. Minimum `anchor_1961` or `peak_1961_1965`
  required before a polity can be flagged, in the same units as
  `production$value`. Default `0`.

## Value

A tibble ordered by descending `moratorium_collapse_flag`, descending
`pre_1961_backcast_mass`, descending `anchor_1961`, and `polity_code`,
with columns:

- `polity_code`: year-aware reporting polity code.

- `anchor_1961`: total value in `1961` (`NA` when `1961` is absent).

- `peak_1961_1965`: maximum annual value across `1961:1965`.

- `post_1986_median`: median annual value across `1987:2000`.

- `n_post_1986`: integer count of years observed in `1987:2000`.

- `collapse_ratio`: `post_1986_median / anchor_1961` when
  `anchor_1961 > 0`, else `NA`.

- `peak_collapse_ratio`: `post_1986_median / peak_1961_1965` when
  `peak_1961_1965 > 0`, else `NA`.

- `pre_1961_backcast_mass`: summed `1850:1960` proxy back-cast mass.

- `pre_1961_backcast_rows`: integer count of `1850:1960` proxy back-cast
  rows.

- `moratorium_collapse_flag`: logical screening flag for a post-1986
  collapse signal.

Carries a `summary` attribute (`attr(x, "summary")`) listing global
polity counts, flagged counts, total and flagged pre-1961 back-cast
mass, and the flagged share of total pre-1961 back-cast mass.

## Examples

``` r
prod_ex <- tibble::tribble(
  ~year, ~polity_code,    ~item_prod_code, ~unit,    ~value, ~source,
  1959L, "JPN-1952-2025", 1166L,           "tonnes", 165,    "LUH2_agriland",
  1960L, "JPN-1952-2025", 1166L,           "tonnes", 175,    "LUH2_agriland",
  1961L, "JPN-1952-2025", 1166L,           "tonnes", 179,    "FAOSTAT_prod",
  1965L, "JPN-1952-2025", 1166L,           "tonnes", 218,    "FAOSTAT_prod",
  1987L, "JPN-1952-2025", 1166L,           "tonnes", 5,      "FAOSTAT_prod",
  2000L, "JPN-1952-2025", 1166L,           "tonnes", 3,      "FAOSTAT_prod",
  1960L, "FRA-1919-2025", 1166L,           "tonnes", 135,    "LUH2_agriland",
  1961L, "FRA-1919-2025", 1166L,           "tonnes", 140,    "FAOSTAT_prod",
  1987L, "FRA-1919-2025", 1166L,           "tonnes", 178,    "FAOSTAT_prod"
)
diag <- diagnose_meat_nes_backcast(prod_ex)
diag[, c("polity_code", "collapse_ratio", "moratorium_collapse_flag")]
#> # A tibble: 2 × 3
#>   polity_code   collapse_ratio moratorium_collapse_flag
#>   <chr>                  <dbl> <lgl>                   
#> 1 JPN-1952-2025         0.0223 TRUE                    
#> 2 FRA-1919-2025         1.27   FALSE                   
```
