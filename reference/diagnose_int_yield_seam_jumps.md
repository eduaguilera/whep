# Diagnose seam jumps in international historical yields

Scans historical yield time series (such as the `international-yields`
pin) for persistent step discontinuities across historical-to-FAOSTAT
splice seams (`whep#1544`), including basis switches where pre-1960
yields reflect centrifugal sugar or gur rather than fresh sugar cane
(for example India, Pakistan, and Myanmar sugar cane at 1960) as well as
power-of-10 unit breaks across any crop and polity.

Unlike a one-sided spike filter or a single-year ratio check, this
detector requires both a sharp seam step (`seam_year - 1` to
`seam_year`) and a same-direction persistent shift between the pre-seam
window median and the post-seam anchor median. Flat series, smooth
secular yield trends, and single-year seam shocks whose level
immediately reverts stay unflagged.

Three Policy-18 candidate treatments (`"legacy"`, `"flag_only"`, and
`"rebase_to_post1960"`) are compared without changing any default build
output. When harvested area (`ha`) is present on `data` or supplied via
`harvested_area`, the diagnostic also quantifies implied pre-seam
production in tonnes and the tonnage delta against `"legacy"`.

## Usage

``` r
diagnose_int_yield_seam_jumps(
  data,
  harvested_area = NULL,
  treatment = c("legacy", "flag_only", "rebase_to_post1960"),
  direction = c("both", "up", "down"),
  thresholds = list()
)
```

## Arguments

- data:

  Data frame or tibble of yield observations carrying `year`, `yield`
  (tonnes per hectare), one item code column (`item_prod_code` or legacy
  `item_code`), and one territorial key column (`polity_code`,
  `reporting_polity_code`, or legacy `area_code`). Optional column `ha`
  (harvested area in hectares) is used when `harvested_area` is `NULL`.

- harvested_area:

  Optional data frame or tibble supplying harvested area with `year`,
  `ha`, one item code column (`item_prod_code` or `item_code`), and one
  territorial key column (`polity_code`, `reporting_polity_code`, or
  `area_code`). Default `NULL`.

- treatment:

  Character scalar selecting the treatment applied to
  `rows$yield_adjusted`: one of `"legacy"` (default), `"flag_only"`, or
  `"rebase_to_post1960"`.

- direction:

  Character scalar selecting which seam-jump directions to detect:
  `"both"` (default), `"up"`, or `"down"`.

- thresholds:

  Named list overriding detection parameters:

  - `seam_years`: Integer vector of candidate seam transition years.
    Default `c(1960L, 1961L)`.

  - `step_ratio`: Finite number strictly greater than `1` giving the
    minimum single-year seam step fold. Default `2`.

  - `window_ratio`: Finite number `>= 1` giving the minimum fold shift
    between `post_anchor` and `pre_median`. Default `2`.

  - `pre_window`: Positive integer calendar-year width of the pre-seam
    window ending at `seam_year - 1`. Default `5L`.

  - `post_window`: Positive integer calendar-year width of the post-seam
    anchor window starting at `seam_year`. Default `3L`.

  - `min_pre_obs`: Positive integer minimum observations in the pre-seam
    window. Default `2L`.

  - `min_post_obs`: Positive integer minimum observations in the
    post-seam anchor window. Default `2L`.

  - `yield_cap`: Positive numeric upper yield filter
    (`yield < yield_cap`; `Inf` allowed). Default `Inf`; pass `100` to
    match `.read_int_yields()`.

  - `pow10_dex_tol`: Positive numeric base-10 log tolerance for
    classifying near-power-of-10 unit breaks (`is_near_pow10`). Default
    `0.18`.

## Value

A named list of four tibbles, each preserving restricted-input
provenance via
[`whep_carry_access()`](https://eduaguilera.github.io/whep/reference/whep_carry_access.md):

- `events`: One row per detected seam jump with `event_id`,
  `polity_code`, `area_code`, `item_prod_code`, `item_prod`,
  `seam_year`, `direction`, `jump_class`, `n_pre_series`,
  `n_pre_window`, `n_post_window`, `pre_edge_yield`, `post_edge_yield`,
  `pre_median`, `post_anchor`, `step_ratio`, `window_ratio`, `min_fold`,
  `pre_to_post_ratio`, `rebase_factor`, `nearest_pow10`,
  `pow10_dex_err`, `is_near_pow10`, `has_internal_reversal`,
  `internal_break_year`, `max_yield_rebased`, `pre_prod_legacy_t`,
  `pre_prod_rebased_t`, `delta_pre_prod_t`, and `implied_prod_ratio`.

- `rows`: Per-observation table with `polity_code`, `area_code`,
  `item_prod_code`, `item_prod`, `year`, `event_id`, `seam_year`,
  `is_flagged`, `direction`, `rebase_factor`, `yield_legacy`,
  `yield_adjusted`, `adjusted`, `ha`, `prod_legacy_t`,
  `prod_adjusted_t`, and `method_int_yield_seam`.

- `treatment_comparison`: Three-row table comparing `"legacy"`,
  `"flag_only"`, and `"rebase_to_post1960"` on flagged row counts, yield
  ratios, and implied pre-seam production totals and deltas against
  `"legacy"`.

- `summary`: One-row rollup of scanned series, seam-jump counts by
  direction and class, internal-reversal count, and active-treatment
  production totals and delta.

## Details

For each `(polity_code, item_prod_code)` (or raw
`(area_code, item_code)`) series with positive finite yields below
`yield_cap`, each candidate seam year `s` in `seam_years` (default
`c(1960L, 1961L)`) is evaluated when both edge years `s - 1`
(`pre_edge_yield`) and `s` (`post_edge_yield`) exist, the pre-seam
window from `s - pre_window` to `s - 1` has at least `min_pre_obs`
observations (`pre_median`), and the post-seam anchor window from `s` to
`s + post_window - 1` has at least `min_post_obs` observations
(`post_anchor`).

An upward seam jump requires
`post_edge_yield / pre_edge_yield >= step_ratio` and
`post_anchor / pre_median >= window_ratio`. A downward seam jump
requires `post_edge_yield / pre_edge_yield <= 1 / step_ratio` and
`post_anchor / pre_median <= 1 / window_ratio`. If a series triggers
multiple candidate years in `seam_years`, the seam with the largest
minimum fold (`min_fold`) is retained, breaking ties by earliest
`seam_year`.

Each detected event is also checked for an opposite-direction
consecutive step (`>= step_ratio`) inside the pre-seam history
(`has_internal_reversal`, `internal_break_year`), flagging series such
as India sugar cane (which dropped 0.325x from 1949 to 1950 before
jumping 2.767x in 1960) where full-history rebasing would also rescale
an earlier regime.

Three candidate treatments are quantified in `treatment_comparison`, and
the selected `treatment` populates `rows$yield_adjusted` and
`rows$method_int_yield_seam`:

- `"legacy"` (default): leaves every yield unchanged (Policy 18
  baseline).

- `"flag_only"`: leaves every yield unchanged while flagging pre-seam
  rows and stamping `"flag_only"` provenance.

- `"rebase_to_post1960"`: multiplies every pre-seam row
  (`year < seam_year`) of a flagged series by
  `rebase_factor = post_anchor / pre_edge_yield`, preserving exact
  pre-seam relative growth rates while anchoring `seam_year - 1` onto
  `post_anchor` (the 1960-1962 median by default).

## See also

[`check_series_jumps()`](https://eduaguilera.github.io/whep/reference/check_series_jumps.md),
[`build_primary_production()`](https://eduaguilera.github.io/whep/reference/build_primary_production.md)

## Examples

``` r
cane <- tibble::tribble(
  ~polity_code,       ~item_prod_code, ~year, ~yield, ~ha,
  "IND-1949-2025",    156L,            1957L, 16.47,  2362482,
  "IND-1949-2025",    156L,            1958L, 16.51,  2379219,
  "IND-1949-2025",    156L,            1959L, 16.15,  2395977,
  "IND-1949-2025",    156L,            1960L, 44.69,  2412762,
  "IND-1949-2025",    156L,            1961L, 45.59,  2413000,
  "IND-1949-2025",    156L,            1962L, 42.33,  2456000,
  "PAK-WP-1949-1971", 156L,            1957L, 3.12,   358000,
  "PAK-WP-1949-1971", 156L,            1958L, 4.47,   365000,
  "PAK-WP-1949-1971", 156L,            1959L, 4.70,   372000,
  "PAK-WP-1949-1971", 156L,            1960L, 29.40,  380000,
  "PAK-WP-1949-1971", 156L,            1961L, 29.99,  388100,
  "PAK-WP-1949-1971", 156L,            1962L, 32.31,  444300
)
diag <- diagnose_int_yield_seam_jumps(cane)
diag$events[, c(
  "polity_code",
  "seam_year",
  "step_ratio",
  "pre_to_post_ratio",
  "rebase_factor"
)]
#> # A tibble: 2 × 5
#>   polity_code      seam_year step_ratio pre_to_post_ratio rebase_factor
#>   <chr>                <int>      <dbl>             <dbl>         <dbl>
#> 1 PAK-WP-1949-1971      1960       6.26             0.149          6.38
#> 2 IND-1949-2025         1960       2.77             0.369          2.77
diag$treatment_comparison[, c(
  "treatment",
  "n_rows_adjusted",
  "delta_pre_prod_t",
  "pre_prod_ratio"
)]
#> # A tibble: 3 × 4
#>   treatment          n_rows_adjusted delta_pre_prod_t pre_prod_ratio
#>   <chr>                        <int>            <dbl>          <dbl>
#> 1 legacy                           0               0            1   
#> 2 flag_only                        0               0            1   
#> 3 rebase_to_post1960               6       230756138.           2.90
```
