# Compute aggregate quality flags for grouped WHEP totals

Propagates observation-status quality flags from component rows to
grouped aggregates under the three selectable J13 rules (see
`eduaguilera/whep#1773`):

- `"estimated_share"` (default): reports the exact share of gross
  aggregate magnitude (`abs(value)`) originating from non-official
  (estimated, imputed, weak, or unknown) components. Assigns `"A"` when
  `estimated_share == 0`, `"E(<0.1%)"` for positive shares below
  `0.05%`, and `sprintf("E(%.1f%%)", 100 * estimated_share)` otherwise.

- `"weakest_flag"`: assigns the lowest-reliability flag among all
  non-zero finite components, ranked by `obs_sd_log` (larger standard
  deviation = weaker reliability) from
  `inst/extdata/flag_reliability.csv`
  ([`read_flag_reliability()`](https://eduaguilera.github.io/whep/reference/read_flag_reliability.md)).
  Ties in reliability are broken deterministically by tier severity,
  larger component magnitude share, registry order, and label order so
  results are strictly row-order invariant.

- `"fao_two_thirds"`: applies FAO's standard 2/3 official-share
  aggregation threshold, assigning `"A"` when
  `official_share >= threshold` (default `2 / 3`, within `1e-12`
  floating-point tolerance) and `"E"` otherwise.

Zero-value (`value == 0`) and missing (`is.na(value)`) components
contribute zero magnitude to the aggregate and are excluded from
`n_components`, share weights, and weakest-flag propagation so zero-mass
rows never poison an aggregate flag. Unmapped or `NA` flags on active
non-zero rows trigger a `"whep_unknown_flag_warning"` and are treated
conservatively as non-official (and weakest under `"weakest_flag"`).

## Usage

``` r
compute_aggregate_flags(
  tbl,
  group_cols,
  value_col = value,
  flag_col = flag,
  rule = c("estimated_share", "weakest_flag", "fao_two_thirds"),
  official_flags = NULL,
  threshold = 2/3,
  reliability = NULL
)
```

## Arguments

- tbl:

  A data frame or tibble of component rows.

- group_cols:

  Non-empty character vector of column names in `tbl` defining each
  aggregate group (for example `c("region", "year")`).

- value_col:

  Numeric value column (unquoted or string). Default: `value`.

- flag_col:

  Character or factor flag column (unquoted or string). Default: `flag`.

- rule:

  Character scalar selecting the aggregate flag propagation rule. One of
  `"estimated_share"` (default), `"weakest_flag"`, or
  `"fao_two_thirds"`.

- official_flags:

  Optional non-empty character vector of flags counted as official /
  semi-official in `official_share`, `estimated_share`, and
  `"fao_two_thirds"`. When `NULL` (default), selects all flags with
  `tier %in% c("official", "unofficial")` in `reliability` (`"A"`,
  `"Official"`, `""`, `"X"`, `"*"` for the bundled registry).

- threshold:

  Numeric scalar in `(0, 1]` giving the minimum `official_share`
  required for an official `"A"` aggregate flag under
  `rule = "fao_two_thirds"`. Default: `2 / 3`.

- reliability:

  Optional flag-reliability lookup data frame with columns `flag`,
  `obs_sd_log`, and (when `official_flags = NULL`) `tier`. When `NULL`
  (default), reads `inst/extdata/flag_reliability.csv` via
  [`read_flag_reliability()`](https://eduaguilera.github.io/whep/reference/read_flag_reliability.md).

## Value

An ungrouped tibble sorted by `group_cols` with one row per group and
columns `group_cols`, `aggregate_value`, `aggregate_flag`,
`official_share`, `estimated_share`, `n_components`, and `flag_rule`.
Groups with zero non-zero finite components receive `n_components = 0L`
and `NA` for `aggregate_flag`, `official_share`, and `estimated_share`.

## Examples

``` r
tbl <- tibble::tribble(
  ~region, ~year, ~value, ~flag,
  "EU",    2020L, 200,    "A",
  "EU",    2020L, 100,    "E",
  "EU",    2020L, 0,      "I",
  "EU",    2021L, 100,    "A",
  "EU",    2021L, 200,    "I"
)
compute_aggregate_flags(tbl, c("region", "year"), rule = "estimated_share")
#> # A tibble: 2 × 8
#>   region  year aggregate_value aggregate_flag official_share estimated_share
#>   <chr>  <int>           <dbl> <chr>                   <dbl>           <dbl>
#> 1 EU      2020             300 E(33.3%)                0.667           0.333
#> 2 EU      2021             300 E(66.7%)                0.333           0.667
#> # ℹ 2 more variables: n_components <int>, flag_rule <chr>
compute_aggregate_flags(tbl, c("region", "year"), rule = "weakest_flag")
#> # A tibble: 2 × 8
#>   region  year aggregate_value aggregate_flag official_share estimated_share
#>   <chr>  <int>           <dbl> <chr>                   <dbl>           <dbl>
#> 1 EU      2020             300 E                       0.667           0.333
#> 2 EU      2021             300 I                       0.333           0.667
#> # ℹ 2 more variables: n_components <int>, flag_rule <chr>
compute_aggregate_flags(tbl, c("region", "year"), rule = "fao_two_thirds")
#> # A tibble: 2 × 8
#>   region  year aggregate_value aggregate_flag official_share estimated_share
#>   <chr>  <int>           <dbl> <chr>                   <dbl>           <dbl>
#> 1 EU      2020             300 A                       0.667           0.333
#> 2 EU      2021             300 E                       0.333           0.667
#> # ℹ 2 more variables: n_components <int>, flag_rule <chr>
```
