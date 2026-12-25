# Compare Policy-18 back-cast regimes for "Meat nes" (item 1166)

Screens FAOSTAT item `1166` ("Meat nes") across polities for post-1986
commercial whaling moratorium anchor collapses, quantifies pre-1961
proxy back-cast exposure (`LUH2_agriland`, `LUH2_SSM_agriland_pop`, and
related proxy sources from
[`build_primary_production()`](https://eduaguilera.github.io/whep/reference/build_primary_production.md)),
and compares four counterfactual Policy-18 pre-1961 back-cast regimes
without altering any published production defaults (`whep#1538`).

Under FAO (1994, *Definition and Classification of Commodities*, chapter
17, p. 92), item `1166` is defined as
`"MEAT NES. Including frog legs, marine mammals, etc."`. In whaling
nations its 1961 anchor is dominated by whale meat: for Japan, FAOSTAT
records `193 kt` in 1963 against `186,501 t` of whale meat in Japanese
statistics (Shapiro 1965, *The Fisheries of Japan*, US Fish and Wildlife
Service Circular 233, Table 8, p. 13). Extending that 1961 anchor back
to 1850 with agricultural land or population proxies carries
marine-mammal tonnage back in proportion to terrestrial farmland.

The default screening cutoff `thresholds$collapse_ratio = 0.25` (a drop
of at least 75 percent into the post-moratorium window) is an assumed,
unverified heuristic, not a sourced marine-share estimator. Use
`thresholds$flagged_polities` to evaluate an explicit curated polity
list alongside or instead of automated threshold screening.

## Usage

``` r
compare_meat_nes_policies(
  production,
  policy = c("agriland", "post_moratorium_anchor", "no_backcast_flagged",
    "no_backcast_all"),
  baseline_stat = c("mean", "median"),
  item_code = 1166L,
  thresholds = list()
)
```

## Arguments

- production:

  Data frame, tibble, or `data.table` of production rows with columns
  `year`, `item_prod_code`, `value`, and a territorial key
  (`polity_code`, `reporting_polity_code`, or `area_code`). Optional
  `unit` and `source` columns separate mass units and proxy back-cast
  rows from observed historical records.

- policy:

  Character scalar selecting the active Policy-18 regime for `polities`
  and `rows`: one of `"agriland"` (default), `"post_moratorium_anchor"`,
  `"no_backcast_flagged"`, or `"no_backcast_all"`.

- baseline_stat:

  Character scalar selecting the post-moratorium summary statistic for
  `post_baseline`: `"mean"` (default) or `"median"`.

- item_code:

  Integer scalar. FAOSTAT production item code to audit. Default `1166L`
  ("Meat nes").

- thresholds:

  Named list overriding screening and window parameters:

  - `collapse_ratio`: Finite number in `(0, 1]` giving the maximum
    post-moratorium to pre-moratorium ratio flagged as a collapse.
    Assumed, unverified screening heuristic; default `0.25`.

  - `min_anchor_value`: Non-negative finite number giving the minimum
    `anchor_1961` or `peak_1961_1970` required before flagging, in the
    units of `production$value`. Default `0`.

  - `pre_peak_window`: Length-2 integer vector `c(start, end)` defining
    the pre-moratorium peak and mean window. Default `c(1961L, 1970L)`.

  - `post_window`: Length-2 integer vector `c(start, end)` defining the
    post-moratorium baseline window. Default `c(1987L, 2000L)`.

  - `backcast_window`: Length-2 integer vector `c(start, end)` defining
    the pre-1961 proxy back-cast window. Default `c(1850L, 1960L)`.

  - `flag_on`: Character scalar, `"anchor_or_peak"` (default) or
    `"anchor_only"`, controlling whether a collapse from the
    pre-moratorium peak flags a polity whose 1961 anchor was lower (such
    as Norway).

  - `flagged_polities`: Optional character vector of `polity_code`
    values. When non-`NULL`, overrides automated collapse screening so
    callers can benchmark an explicit whaling-polity allowlist. Default
    `NULL`.

## Value

A named list of four tibbles, each preserving restricted-input
provenance via
[`whep_carry_access()`](https://eduaguilera.github.io/whep/reference/whep_carry_access.md):

- `polities`: One row per polity present for `item_code`, carrying
  anchor and seam levels (`anchor_1961`, `seam_1960_value`),
  `peak_1961_1970`, `mean_1961_1970`, `post_mean`, `post_median`,
  `post_baseline`, `n_post`, drop ratios (`drop_ratio_anchor`,
  `drop_ratio_peak`), 1961 anchor decomposition (`terrestrial_share`,
  `implied_terrestrial_1961`, `implied_marine_excess_1961`), pre-1961
  proxy and observed exposure, `moratorium_collapse_flag`,
  `flag_reason`, and active-policy totals and deltas.

- `rows`: Per-observation table for `item_code` with `value_agriland`,
  `value_adjusted`, `delta_value`, `kept_row`, `is_pre_1961_proxy`,
  `moratorium_collapse_flag`, and `method_meat_nes_backcast`.

- `policy_comparison`: Four-row table comparing `"agriland"`,
  `"post_moratorium_anchor"`, `"no_backcast_flagged"`, and
  `"no_backcast_all"` on affected polities, row counts, pre-1961 proxy
  and observed mass, deltas against `"agriland"`, and flagged/unflagged
  splits.

- `summary`: One-row global rollup of polity counts, 1961 anchor and
  implied marine excess, total and flagged pre-1961 proxy mass, and
  active-policy delta.

## Details

For each polity present for `item_code`, annual totals are summed over
finite observations (filtered to `"tonnes"` when `unit` contains
`"tonnes"`, and checked via `.abort_if_units_mixed()` otherwise).
Pre-1961 proxy rows are rows inside `thresholds$backcast_window`
(default `c(1850L, 1960L)`) whose `source` matches
`.is_meat_nes_proxy_source()` (or all rows in that window when `source`
is absent). Observed pre-1961 rows (non-proxy `source`) and rows outside
`backcast_window` are always kept unchanged across all four regimes
(Policy 8).

Each polity's post-moratorium terrestrial baseline (`post_baseline`) is
the mean (`baseline_stat = "mean"`, default) or median
(`baseline_stat = "median"`) annual value in `thresholds$post_window`
(default `c(1987L, 2000L)`). When `anchor_1961 > 0` and `post_baseline`
is observed, the implied terrestrial share at the 1961 anchor is
`terrestrial_share = min(1, max(0, post_baseline / anchor_1961))`,
yielding the exact decomposition
`anchor_1961 = implied_terrestrial_1961 + implied_marine_excess_1961`.

Four Policy-18 regimes are compared in `policy_comparison`, and the
active `policy` populates `polities$pre_1961_policy_mass` and
`rows$value_adjusted`:

- `"agriland"` (default, Policy 18 baseline): retains all pre-1961 proxy
  back-cast rows unchanged (`scale = 1`).

- `"post_moratorium_anchor"`: rescales pre-1961 proxy rows of flagged
  polities by `terrestrial_share` (or `0` if a force-flagged polity
  lacks an observed baseline), retaining unflagged polities unchanged.

- `"no_backcast_flagged"`: omits pre-1961 proxy rows of flagged polities
  (`scale = 0`, `kept_row = FALSE`), preserving unflagged terrestrial
  producers (such as France, India, and Ethiopia).

- `"no_backcast_all"`: omits pre-1961 proxy rows of every polity for
  `item_code`, matching
  `build_primary_production(meat_nes_backcast = "none")`.

Across all non-negative proxy inputs, exact conservation and ordering
hold:
`0 <= no_backcast_all <= no_backcast_flagged <= post_moratorium_anchor <= agriland`.

## See also

[`diagnose_meat_nes_backcast()`](https://eduaguilera.github.io/whep/reference/diagnose_meat_nes_backcast.md),
[`build_primary_production()`](https://eduaguilera.github.io/whep/reference/build_primary_production.md)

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
  1960L, "NOR-1800-2025", 1166L,           "tonnes", 4.3,    "LUH2_agriland",
  1961L, "NOR-1800-2025", 1166L,           "tonnes", 4.8,    "FAOSTAT_prod",
  1963L, "NOR-1800-2025", 1166L,           "tonnes", 27.7,   "FAOSTAT_prod",
  1987L, "NOR-1800-2025", 1166L,           "tonnes", 2.8,    "FAOSTAT_prod",
  2000L, "NOR-1800-2025", 1166L,           "tonnes", 1.3,    "FAOSTAT_prod",
  1960L, "FRA-1919-2025", 1166L,           "tonnes", 138,    "LUH2_agriland",
  1961L, "FRA-1919-2025", 1166L,           "tonnes", 140,    "FAOSTAT_prod",
  1987L, "FRA-1919-2025", 1166L,           "tonnes", 178,    "FAOSTAT_prod"
)
res <- compare_meat_nes_policies(prod_ex, policy = "post_moratorium_anchor")
res$policy_comparison[, c(
  "policy",
  "pre_1961_proxy_mass",
  "delta_vs_agriland",
  "retained_share_of_agriland"
)]
#> # A tibble: 4 × 4
#>   policy            pre_1961_proxy_mass delta_vs_agriland retained_share_of_ag…¹
#>   <chr>                           <dbl>             <dbl>                  <dbl>
#> 1 agriland                         482.                0                   1    
#> 2 post_moratorium_…                147.             -335.                  0.306
#> 3 no_backcast_flag…                138              -344.                  0.286
#> 4 no_backcast_all                    0              -482.                  0    
#> # ℹ abbreviated name: ¹​retained_share_of_agriland
```
