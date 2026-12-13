# Impute missing panel cells from hierarchical L1-L5 donor pools

Fills missing values in a `polity_code`-keyed panel using a five-level
donor hierarchy (L1 same-polity item group, L2 UN sub-region
`region_un_sub`, L3 WHEP region `region`, L4 `continent`, L5 global),
resolving geographic attributes directly from
[polity_regions](https://eduaguilera.github.io/whep/reference/polity_regions.md)
via [`match()`](https://rdrr.io/r/base/match.html) with zero legacy
`area_code` or `regions_full` lookups. Supports cross-sectional
share/rate transfer (`mode = "share"`) and anchored growth-rate transfer
(`mode = "growth"`), configurable minimum donor counts (`min_donors`),
three pooling methods (`"ratio_of_sums"`, `"median"`,
`"inverse_variance"`), largest-donor dominance tracking
(`donor_max_share`, `donor_dominant`), provenance logging
(`donor_level`, `n_donors`), and opt-in log-scale uncertainty
(`include_uncertainty = FALSE` by default).

## Usage

``` r
fill_donor_share(
  data,
  value_col,
  polity_col = polity_code,
  time_col = year,
  method = c("ratio_of_sums", "median", "inverse_variance"),
  include_uncertainty = FALSE,
  options = list()
)
```

## Arguments

- data:

  A data frame or tibble containing one row per
  `(polity_col, item_col, .by, time_col)` cell.

- value_col:

  Numeric value column to impute (unquoted or string).

- polity_col:

  Character polity key column (unquoted or string). Default:
  `polity_code`.

- time_col:

  Integer-valued time index column (unquoted or string). Default:
  `year`.

- method:

  Character scalar specifying donor pooling weights. One of
  `"ratio_of_sums"` (default), `"median"`, or `"inverse_variance"`.

- include_uncertainty:

  Logical scalar; if `FALSE` (default), returns only core provenance
  columns. If `TRUE`, appends `imputation_status`, `value_sd_log`,
  `value_lower`, and `value_upper`.

- options:

  Named list of donor-imputation options. Recognised entries:

  - `mode`: Transfer mode, `"share"` (default, cross-sectional
    level/ratio pooling in the same year) or `"growth"` (year-to-year
    donor growth chained from observed target anchors and bridged across
    interior gaps).

  - `item_col`: Optional character column name identifying the commodity
    or item. Default: `NULL`.

  - `item_group_col`: Optional character column name supplying item
    groups for `L1_item_group`. When `NULL` and `item_col` is
    `"item_prod_code"` or `"item_cbs_code"`, groups are resolved from
    [items_prod_full](https://eduaguilera.github.io/whep/reference/items_prod_full.md)
    (`Cat_FAO1`) or
    [items_full](https://eduaguilera.github.io/whep/reference/items_full.md)
    (`comm_group`). Default: `NULL`.

  - `.by`: Optional character vector of extra stratification columns
    (such as `"element"`) that donors must match. Default: `NULL`.

  - `weight_col`: Optional numeric column name of positive donor weights
    used by `"ratio_of_sums"`. Default: `NULL`.

  - `denominator_col`: Optional numeric column name of positive activity
    denominators for `mode = "share"` (pools `value / denominator` and
    multiplies by the target denominator). Default: `NULL`.

  - `sd_col`: Optional numeric column name of per-row log-scale
    observation SDs. Default: `NULL`.

  - `flag_col`: Optional character column name of observation flags
    mapped via `reliability` when `sd_col` is `NULL`. Default: `NULL`.

  - `reliability`: Optional flag-to-SD lookup tibble with columns `flag`
    and `obs_sd_log` (defaults to
    [`default_flag_reliability()`](https://eduaguilera.github.io/whep/reference/default_flag_reliability.md)).
    Default: `NULL`.

  - `default_sd`: Positive fallback observation SD for
    `"inverse_variance"` when `sd_col` and `flag_col` are absent or
    unmapped. Default: `0.20`.

  - `weak_obs_col`: Optional logical column name; rows with `TRUE` are
    excluded from donor pools while keeping their own observed values.
    Default: `NULL`.

  - `status_col`: Optional character column name (for example from
    [`classify_panel_cells()`](https://eduaguilera.github.io/whep/reference/classify_panel_cells.md));
    `"not_applicable"`, `"structural_zero"`, and `"published_zero"` rows
    are preserved untouched, and `"not_applicable"` and
    `"structural_zero"` are excluded from donor pools. Default: `NULL`.

  - `levels`: Character vector ordering donor levels to try; non-empty
    subset of
    `c("L1_item_group", "L2_region_un_sub", "L3_region", "L4_continent", "L5_global")`.
    Default: all five in order.

  - `min_donors`: Positive integer scalar (default `3L`) or named
    positive integer vector giving the minimum donors required per
    level.

  - `max_donor_share`: Numeric scalar in `(0, 1]` threshold flagging
    single-donor dominance in `donor_dominant`. Default: `0.5`.

  - `on_dominance`: Action when `donor_max_share > max_donor_share`. One
    of `"flag"` (default, keep level and set `donor_dominant = TRUE`) or
    `"escalate"` (skip dominated level and try the next coarser level).

  - `polity_regions`: Optional override lookup table containing
    `polity_code`, `region_un_sub`, `region`, and `continent`. Defaults
    to
    [polity_regions](https://eduaguilera.github.io/whep/reference/polity_regions.md).

  - `level`: Nominal coverage in `(0, 1)` for `value_lower` and
    `value_upper` when `include_uncertainty = TRUE`. Default: `0.90`.

## Value

An ungrouped tibble sorted by `c(polity_col, item_col, .by, time_col)`
preserving all input columns (with observed values in `value_col`
unmodified), plus `donor_level`, `n_donors`, `donor_max_share`,
`donor_dominant`, and `method_donor`. When `include_uncertainty = TRUE`,
also appends `imputation_status`, `value_sd_log`, `value_lower`, and
`value_upper`.

## Examples

``` r
panel <- tibble::tibble(
  polity_code = c(
    "ESP-1800-2025",
    "PRT-1800-2025",
    "ITA-1947-2025",
    "GRC-1947-2025"
  ),
  year = rep(2020L, 4L),
  yield = c(NA_real_, 3.2, 3.8, 3.5),
  area = c(100, 80, 120, 100)
)
fill_donor_share(
  panel,
  yield,
  method = "ratio_of_sums",
  options = list(weight_col = "area", min_donors = 3L)
)
#> # A tibble: 4 × 9
#>   polity_code    year yield  area donor_level      n_donors donor_max_share
#>   <chr>         <int> <dbl> <dbl> <chr>               <int>           <dbl>
#> 1 ESP-1800-2025  2020  3.54   100 L2_region_un_sub        3             0.4
#> 2 GRC-1947-2025  2020  3.5    100 NA                     NA            NA  
#> 3 ITA-1947-2025  2020  3.8    120 NA                     NA            NA  
#> 4 PRT-1800-2025  2020  3.2     80 NA                     NA            NA  
#> # ℹ 2 more variables: donor_dominant <lgl>, method_donor <chr>
```
