# Diagnose headline selection and beyond-cap policies side by side

Runs
[`select_headline()`](https://eduaguilera.github.io/whep/reference/select_headline.md)
across combinations of headline selection strategy (`"tree"` vs
`"stacking"`) and beyond-cap handling (`"flag"` vs `"leave_open"`) on a
multi-candidate panel returned by
[`impute_series()`](https://eduaguilera.github.io/whep/reference/impute_series.md)
(decision `J13`, `eduaguilera/whep#1773`). Quantifies missingness
(`na_rate`, `overall_na_rate`), relative point divergence vs the
baseline policy (`med_rel_divergence`, `max_rel_divergence`),
uncertainty interval width (`mean_interval_width`, `mean_width_log`,
`mean_sd_log`), and quality status shifts (`flag_shift_rate`) across all
evaluated policies. When ground-truth values are supplied via `truth`,
also computes masked-cell `med_ale` (median absolute log error), linear
`rmse`, `rms_log_err`, and empirical interval `coverage` (at
`options$level`, default `0.90`).

For meaningful interval widths and empirical coverage across both
`"tree"` and `"stacking"`, build `candidates` with
`impute_series(..., include_uncertainty = TRUE)`. Existing defaults in
[`select_headline()`](https://eduaguilera.github.io/whep/reference/select_headline.md)
and
[`impute_whep_panel()`](https://eduaguilera.github.io/whep/reference/impute_whep_panel.md)
are left unchanged.

## Usage

``` r
diagnose_headline_policy(
  candidates,
  value_col = value,
  polity_col = polity_code,
  time_col = year,
  options = list(),
  ...,
  truth = NULL
)
```

## Arguments

- candidates:

  A long candidate data frame (typically returned by
  [`impute_series()`](https://eduaguilera.github.io/whep/reference/impute_series.md))
  containing cell keys, `value_col`, `candidate`, `cell_status`,
  `gap_position`, `distance`, and `gap_length`.

- value_col:

  Numeric value column (unquoted or string). Default: `value`.

- polity_col:

  Character polity key column (unquoted or string). Default:
  `polity_code`.

- time_col:

  Integer-valued time index column (unquoted or string). Default:
  `year`.

- options:

  Named list of diagnostic and
  [`select_headline()`](https://eduaguilera.github.io/whep/reference/select_headline.md)
  options. Recognised entries (which may also be supplied directly via
  `...`):

  - `.by`: Optional character vector of extra cell-identifying columns
    beyond `polity_col`. Inherits `attr(candidates, "whep_series_by")`
    when `NULL`.

  - `strategies`: Non-empty subset of `c("tree", "stacking")`. Default:
    `c("tree", "stacking")`.

  - `beyond_cap`: Non-empty subset of `c("flag", "leave_open")`.
    Default: `c("flag", "leave_open")`.

  - `max_horizon`: Non-negative extrapolation horizon cap in years (or
    `Inf`). Default: `Inf`.

  - `max_interior_gap`: Non-negative interior gap-length cap in years
    (or `Inf`). Default: `Inf`.

  - `short_gap_max`: Positive integer forwarded to
    [`select_headline()`](https://eduaguilera.github.io/whep/reference/select_headline.md).
    Default: `5L`.

  - `rules`: Optional decision-tree rules forwarded to
    [`select_headline()`](https://eduaguilera.github.io/whep/reference/select_headline.md).

  - `scores`: Optional performance table or `"whep_panel_benchmark"`
    object forwarded to
    [`select_headline()`](https://eduaguilera.github.io/whep/reference/select_headline.md).

  - `score_metric`: Metric selector forwarded to
    [`select_headline()`](https://eduaguilera.github.io/whep/reference/select_headline.md).
    Default: `"auto"`.

  - `stacking_scale`: Combination scale forwarded to
    [`select_headline()`](https://eduaguilera.github.io/whep/reference/select_headline.md).
    Default: `"log"`.

  - `exclude_candidates`: Candidate vector excluded from numeric
    stacking. Default: `"leave_open"`.

  - `level`: Nominal interval coverage level in `(0, 1)`. Default:
    `0.90`.

  - `truth_col`: Optional character column name in `truth` holding
    ground truth values. When `NULL`, uses `"truth"` if present, else
    `value_col`.

  - `baseline_policy`: Optional policy identifier
    (`"<strategy>__<beyond>"`) used as reference for divergence and
    status shifts in `summary`. Defaults to the first policy in the
    evaluated grid (`"tree__flag"`).

- ...:

  Optional named overrides merged into `options` (for example
  `max_horizon = 5L` or `scores = bench`). Unnamed or unknown arguments
  abort loudly.

- truth:

  Optional data frame of ground-truth values keyed on
  `c(polity_col, .by, time_col)` (no duplicate keys). When supplied,
  appends `n_truth_eval`, `med_ale`, `rmse`, `rms_log_err`, and
  `coverage` to `summary` (evaluated strictly on
  `cell_status == "missing"` cells). Default: `NULL`.

## Value

A list of class `"whep_headline_policy_diag"` with four elements:

- `summary`: Tibble with one row per `(strategy, beyond_cap)` policy and
  coverage, divergence, interval-width, flag-shift, and optional truth
  accuracy columns.

- `pairwise`: Tibble comparing every unordered pair of policies
  (`policy_a`, `policy_b`) on overlap count, unilateral NA counts,
  median/max relative divergence, median absolute log difference, and
  imputation-status shifts.

- `flag_shifts`: Tibble counting `(imputation_status, method_imputed)`
  distributions per policy.

- `headlines`: Named list of per-policy headline tibbles returned by
  [`select_headline()`](https://eduaguilera.github.io/whep/reference/select_headline.md)
  with `include_uncertainty = TRUE`.

## Examples

``` r
yrs <- 2010L:2020L
panel_true <- tibble::tibble(
  polity_code = rep("ESP-1800-2025", length(yrs)),
  year = yrs,
  value = 100 * exp(0.05 * (seq_along(yrs) - 1L))
)
panel_miss <- panel_true
panel_miss$value[c(1L, 2L, 3L, 6L, 7L)] <- NA_real_
cands <- impute_series(
  panel_miss,
  value,
  methods = c("ssm_local", "kalman_llt", "linear", "leave_open"),
  include_uncertainty = TRUE
)
diag <- diagnose_headline_policy(
  cands,
  value,
  max_horizon = 1L,
  truth = panel_true
)
diag$summary
#> # A tibble: 4 × 21
#>   policy      strategy beyond_cap n_cells n_missing_cells n_imputed n_beyond_cap
#>   <chr>       <chr>    <chr>        <int>           <int>     <int>        <int>
#> 1 tree__flag  tree     flag            11               5         5            2
#> 2 tree__leav… tree     leave_open      11               5         3            2
#> 3 stacking__… stacking flag            11               5         5            2
#> 4 stacking__… stacking leave_open      11               5         3            2
#> # ℹ 14 more variables: n_na <int>, na_rate <dbl>, overall_na_rate <dbl>,
#> #   med_rel_divergence <dbl>, max_rel_divergence <dbl>,
#> #   mean_interval_width <dbl>, mean_width_log <dbl>, mean_sd_log <dbl>,
#> #   flag_shift_rate <dbl>, n_truth_eval <int>, med_ale <dbl>, rmse <dbl>,
#> #   rms_log_err <dbl>, coverage <dbl>
```
