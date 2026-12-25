# Diagnose multi-fold fodder level jumps and plateaus

Scans fodder production time series for isolated spikes and contiguous
multi-year plateaus whose level shifts several-fold against flanking
years on both sides (`whep#1995`), such as Argentina green maize
(`item_prod_code` 636) in 1985-1988.

Unlike a consecutive-year ratio check (`t - 1` vs `t`), which flags only
the entry and exit edges of a multi-year plateau and cannot separate a
temporary anomaly from a permanent step-change, this detector evaluates
candidate contiguous windows of length `1` to `max_width` years against
flanking baseline medians on both sides. Permanent step-changes and
gradual trends stay unflagged because one or both flanking baselines
track the series level.

Each detected event records whether its hectares are derived from
production via `.compute_dm_yield()`
(`area_source = "derived_from_production"`), overridden by EU AgriDB
(`"euadb_overridden"`), reported directly (`"reported_area"`), or
`"mixed"`. When `dm_yield` is supplied, dry-matter tonnage and derived
harvested area (`t_dm / yield_dm`) are quantified across four candidate
treatments without changing any default build output (Policy 18).

## Usage

``` r
diagnose_fodder_level_jumps(
  data,
  dm_yield = NULL,
  euadb_coverage = NULL,
  treatment = c("legacy", "flag_only", "interpolate_neighbors", "divide_by_10"),
  direction = c("both", "up", "down"),
  thresholds = list()
)
```

## Arguments

- data:

  Data frame or tibble of fodder production observations carrying
  `year`, `item_prod_code`, `value`, and one territorial key column
  (`polity_code`, `reporting_polity_code`, or legacy `area_code`).
  Optional columns `unit`, `fao_flag`, `source`, and logical
  `area_reported` are used when present. When `unit` contains `"t"` or
  `"tonnes"`, rows are filtered to those production units automatically.

- dm_yield:

  Optional data frame or tibble of dry-matter yields with columns
  `year`, `yield_dm`, and `polity_code` (or legacy `area_code`),
  matching `.compute_dm_yield()`. When supplied, derived fodder areas
  (`t_dm / yield_dm`) are computed in `events`, `rows`,
  `treatment_comparison`, and `summary`. Default `NULL`.

- euadb_coverage:

  Optional data frame or tibble marking rows covered by EU AgriDB area
  observations, with columns `year`, `item_prod_code`, and `polity_code`
  (or legacy `area_code`). Matching rows are classified as
  `area_source = "euadb_overridden"`. Default `NULL`.

- treatment:

  Character scalar selecting the treatment applied to
  `rows$value_adjusted`: one of `"legacy"` (default), `"flag_only"`,
  `"interpolate_neighbors"`, or `"divide_by_10"`.

- direction:

  Character scalar selecting which jump directions to detect: `"both"`
  (default), `"up"`, or `"down"`.

- thresholds:

  Named list overriding detection parameters:

  - `ratio_threshold`: Positive number strictly greater than `1` giving
    the minimum fold change against both flanking baselines. Default
    `3`.

  - `max_width`: Positive integer maximum calendar-year span of a
    contiguous plateau. Default `5L`.

  - `flank_window`: Positive integer calendar-year width of each
    flanking baseline window. Default `3L`.

  - `min_flank`: Positive integer minimum observed years required on
    each flanking side. Default `1L`.

  - `min_value`: Non-negative numeric fresh-matter tonnage floor applied
    to the elevated side (`max(value)` for upward events,
    `max(pre_baseline, post_baseline)` for downward events). Default
    `1000`.

  - `fodder_only`: Logical scalar; when `TRUE` (default), restricts
    scanning to `Fodder_green` items in
    [`whep::items_prod_full`](https://eduaguilera.github.io/whep/reference/items_prod_full.md).
    Set `FALSE` to scan arbitrary item codes.

  - `exclude_years`: Integer vector of years to drop before scanning.
    Default [`integer()`](https://rdrr.io/r/base/integer.html).

  - `pow10_dex_tol`: Positive numeric tolerance in base-10 log units for
    flagging near-power-of-10 scale jumps (`is_near_pow10`). Default
    `0.2`.

## Value

A named list of four tibbles (each preserving restricted-input
provenance via
[`whep_carry_access()`](https://eduaguilera.github.io/whep/reference/whep_carry_access.md)):

- `events`: One row per detected spike or multi-year plateau with
  `event_id`, `polity_code`, `item_prod_code`, `item_prod`, `direction`,
  `start_year`, `end_year`, `span_years`, `n_obs`, `n_pre_flank`,
  `n_post_flank`, `pre_baseline`, `run_median`, `post_baseline`,
  `ratio_pre`, `ratio_post`, `min_fold`, `nearest_pow10`,
  `pow10_dex_err`, `is_near_pow10`, `area_source`, `n_euadb_years`,
  `fao_flags`, `run_fm_tonnes`, `run_dm_tonnes`, `run_derived_ha`,
  `excess_fm_tonnes`, `excess_dm_tonnes`, and `excess_derived_ha`.

- `rows`: Per-observation table with `polity_code`, `item_prod_code`,
  `item_prod`, `year`, `fao_flag`, `area_source`, `event_id`,
  `is_flagged`, `direction`, `pre_baseline`, `post_baseline`,
  `value_legacy`, `value_adjusted`, `adjusted`, `dm_tonnes_legacy`,
  `dm_tonnes_adjusted`, `yield_dm`, `derived_ha_legacy`,
  `derived_ha_adjusted`, and `method_fodder_spike`.

- `treatment_comparison`: Four-row table comparing `"legacy"`,
  `"flag_only"`, `"interpolate_neighbors"`, and `"divide_by_10"` on
  total and flagged fresh tonnes, dry-matter tonnes, derived hectares,
  and deltas against `"legacy"` (overall and restricted to non-EU-AgriDB
  derived-area rows).

- `summary`: One-row rollup of scanned series, event counts by
  direction, width, and `area_source`, flagged totals, and
  active-treatment deltas.

## Details

For each `(polity_code, item_prod_code)` series with positive values,
every contiguous observed run spanning at most `max_width` calendar
years is compared against its preceding flanking window
(`[start_year - flank_window, start_year - 1]`) and following flanking
window (`[end_year + 1, end_year + flank_window]`). Both windows must
carry at least `min_flank` observations with positive medians
(`pre_baseline`, `post_baseline`).

An upward event requires every observation in the run to satisfy
`value >= ratio_threshold * pre_baseline` and
`value >= ratio_threshold * post_baseline` with
`max(value) >= min_value`. A downward event requires every observation
in the run to satisfy `value <= pre_baseline / ratio_threshold` and
`value <= post_baseline / ratio_threshold` with
`max(pre_baseline, post_baseline) >= min_value`. Overlapping candidate
runs within a series are resolved greedily by widest span first,
breaking ties by largest minimum two-sided fold (`min_fold`).

Four candidate treatments are evaluated in `treatment_comparison`, and
the selected `treatment` populates `rows$value_adjusted` and
`rows$method_fodder_spike`:

- `"legacy"` (default): leaves every value unchanged (Policy 18
  baseline).

- `"flag_only"`: leaves every value unchanged while recording anomaly
  flags and provenance.

- `"interpolate_neighbors"`: replaces flagged run values by linear
  interpolation between `pre_baseline` at `start_year - 1` and
  `post_baseline` at `end_year + 1`.

- `"divide_by_10"`: scales upward flagged run values by `0.1` (leaving
  downward drops unchanged).

When auditing raw `faostat-production-old` rows directly, note that
`.combine_fodder()` excludes year 2013; pass
`thresholds = list(exclude_years = 2013L)` to match the build input
filter.

## See also

[`check_series_jumps()`](https://eduaguilera.github.io/whep/reference/check_series_jumps.md),
[`build_primary_production()`](https://eduaguilera.github.io/whep/reference/build_primary_production.md)

## Examples

``` r
fodder <- tibble::tribble(
  ~polity_code,    ~item_prod_code, ~year, ~value,    ~fao_flag,
  "ARG-1902-2025", 636L,            1982L, 16276000,  "F",
  "ARG-1902-2025", 636L,            1983L, 14579400,  "F",
  "ARG-1902-2025", 636L,            1984L, 14763000,  "F",
  "ARG-1902-2025", 636L,            1985L, 178200000, "F",
  "ARG-1902-2025", 636L,            1986L, 193600000, "F",
  "ARG-1902-2025", 636L,            1987L, 143210000, "F",
  "ARG-1902-2025", 636L,            1988L, 138110000, "F",
  "ARG-1902-2025", 636L,            1989L, 46330000,  "F",
  "ARG-1902-2025", 636L,            1990L, 25410000,  "F",
  "ARG-1902-2025", 636L,            1991L, 23910000,  "F"
)
dm <- tibble::tibble(
  polity_code = "ARG-1902-2025",
  year = 1982L:1991L,
  yield_dm = c(4.31, 4.14, 4.38, 4.13, 4.17, 4.14, 4.27, 3.76, 3.97, 4.52)
)
diag <- diagnose_fodder_level_jumps(fodder, dm_yield = dm)
diag$events[, c(
  "polity_code",
  "item_prod_code",
  "start_year",
  "end_year",
  "ratio_pre",
  "ratio_post",
  "area_source"
)]
#> # A tibble: 1 × 7
#>   polity_code   item_prod_code start_year end_year ratio_pre ratio_post
#>   <chr>                  <int>      <int>    <int>     <dbl>      <dbl>
#> 1 ARG-1902-2025            636       1985     1988      10.9       6.32
#> # ℹ 1 more variable: area_source <chr>
diag$treatment_comparison[, c(
  "treatment",
  "n_rows_adjusted",
  "delta_fm_tonnes",
  "delta_derived_ha"
)]
#> # A tibble: 4 × 4
#>   treatment             n_rows_adjusted delta_fm_tonnes delta_derived_ha
#>   <chr>                           <int>           <dbl>            <dbl>
#> 1 legacy                              0               0               0 
#> 2 flag_only                           0               0               0 
#> 3 interpolate_neighbors               4      -572774000       -41627552.
#> 4 divide_by_10                        4      -587808000       -42707463.
```
