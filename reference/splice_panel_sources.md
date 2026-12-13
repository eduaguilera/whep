# Splice historical and modern panel data sources across an overlap window

Combines an older source (`old_data`) and a newer source (`new_data`)
keyed on `c(.by, time_col)` across a multi-year overlap window using
`"ratio"`, `"interp"`, or `"difference"` splicing. Enforces overlap
count and stability tolerances (`min_overlap`, `max_ratio_cv`,
`max_ratio_spread`, `max_diff_rel_sd`), records explicit seam metadata
(`seam_year`, `seam_jump_log`, `splice_status`, `splice_spread`), keeps
anchor-source observations untouched, and optionally propagates
log-scale splice uncertainty (`include_uncertainty = FALSE` by default).

## Usage

``` r
splice_panel_sources(
  old_data,
  new_data,
  value_col,
  time_col = year,
  .by = "polity_code",
  method = c("ratio", "interp", "difference"),
  include_uncertainty = FALSE,
  options = list()
)
```

## Arguments

- old_data:

  A data frame or tibble containing the historical source.

- new_data:

  A data frame or tibble containing the newer source.

- value_col:

  Numeric value column present in both `old_data` and `new_data`
  (unquoted or string).

- time_col:

  Integer-valued time index column (unquoted or string). Default:
  `year`.

- .by:

  Optional character vector of grouping columns identifying series in
  both inputs. Default: `"polity_code"`.

- method:

  Character scalar naming the splicing rule. One of `"ratio"` (default),
  `"interp"`, or `"difference"`.

- include_uncertainty:

  Logical scalar; if `FALSE` (default), omits uncertainty columns. If
  `TRUE`, appends `imputation_status`, `value_sd_log`, `value_lower`,
  and `value_upper`.

- options:

  Named list of splicing options. Recognised entries:

  - `min_overlap`: Positive integer minimum overlapping years required
    to link a seam. Default: `3L`.

  - `overlap_years`: Optional integer vector restricting which overlap
    years calibrate the splice factor. Default: `NULL` (all overlap
    years).

  - `max_ratio_cv`: Positive numeric maximum allowed coefficient of
    variation (`sd / mean`) of overlap ratios for `"ratio"` and
    `"interp"`. Default: `0.25`.

  - `max_ratio_spread`: Numeric scalar `>= 1` capping
    `max(ratio) / min(ratio)` across overlap ratios. Default: `Inf`.

  - `max_diff_rel_sd`: Positive numeric maximum allowed relative SD of
    overlap differences (`sd(diff) / mean(|anchor|)`) for
    `"difference"`. Default: `0.25`.

  - `ratio_estimator`: Estimator for the pooled overlap ratio. One of
    `"geometric"` (default), `"median"`, or `"ratio_of_sums"`.

  - `diff_estimator`: Estimator for the pooled overlap difference. One
    of `"mean"` (default) or `"median"`.

  - `ratio_bounds`: Length-2 numeric vector `c(min, max)` clamping the
    pooled overlap ratio (`0 <= min < max`). Default: `c(0, Inf)`.

  - `anchor`: Reference source whose observed level is kept untouched.
    One of `"new"` (default) or `"old"`.

  - `benchmark_year`: Optional integer benchmark year held fixed under
    `method = "interp"`. Default: `NULL` (earliest pre-overlap year when
    `anchor = "new"`, latest post-overlap year when `anchor = "old"`).

  - `sd_col`: Optional numeric column name of log-scale observation SDs
    in `old_data` and/or `new_data` for uncertainty propagation.
    Default: `NULL`.

  - `flag_col`: Optional character column name of observation flags
    mapped via `reliability` when `sd_col` is `NULL`. Default: `NULL`.

  - `reliability`: Optional flag-to-SD lookup tibble (defaults to
    [`default_flag_reliability()`](https://eduaguilera.github.io/whep/reference/default_flag_reliability.md)).
    Default: `NULL`.

  - `level`: Nominal interval coverage in `(0, 1)` when
    `include_uncertainty = TRUE`. Default: `0.90`.

## Value

An ungrouped tibble sorted by `c(.by, time_col)` containing the grouping
keys, `time_col`, spliced `value_col`, `value_old`, `value_new`,
`source_splice`, `splice_status`, `method_splice`, `seam_year`,
`seam_jump_log`, `n_overlap`, `overlap_ratio`, `overlap_ratio_cv`,
`overlap_diff`, `overlap_diff_sd`, and `splice_spread`. When
`include_uncertainty = TRUE`, also appends `imputation_status`,
`value_sd_log`, `value_lower`, and `value_upper`.

## Examples

``` r
old_df <- tibble::tibble(
  polity_code = "ESP-1800-2025",
  year = 1958:1963,
  value = c(80, 85, 90, 100, 110, 120)
)
new_df <- tibble::tibble(
  polity_code = "ESP-1800-2025",
  year = 1961:1965,
  value = c(120, 132, 144, 156, 168)
)
splice_panel_sources(old_df, new_df, value, method = "ratio")
#> # A tibble: 8 × 16
#>   polity_code    year value value_old value_new source_splice splice_status
#>   <chr>         <int> <dbl>     <dbl>     <dbl> <chr>         <chr>        
#> 1 ESP-1800-2025  1958    96        80        NA old_spliced   linked       
#> 2 ESP-1800-2025  1959   102        85        NA old_spliced   linked       
#> 3 ESP-1800-2025  1960   108        90        NA old_spliced   linked       
#> 4 ESP-1800-2025  1961   120       100       120 new           linked       
#> 5 ESP-1800-2025  1962   132       110       132 new           linked       
#> 6 ESP-1800-2025  1963   144       120       144 new           linked       
#> 7 ESP-1800-2025  1964   156        NA       156 new           linked       
#> 8 ESP-1800-2025  1965   168        NA       168 new           linked       
#> # ℹ 9 more variables: method_splice <chr>, seam_year <int>,
#> #   seam_jump_log <dbl>, n_overlap <int>, overlap_ratio <dbl>,
#> #   overlap_ratio_cv <dbl>, overlap_diff <dbl>, overlap_diff_sd <dbl>,
#> #   splice_spread <dbl>
```
