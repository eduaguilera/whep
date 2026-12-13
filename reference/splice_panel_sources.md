# Splice historical and modern panel data sources across an overlap window

Combines an older source (`old_data`) and a newer source (`new_data`)
over `c(.by, time_col)` by measuring overlap agreement per `.by` group.
When the overlap has at least `min_overlap` observations and its ratio
coefficient of variation does not exceed `max_ratio_cv`, pre-overlap
rows from `old_data` are linked via `"ratio"`, `"interp"`, or
`"difference"` (`"linked"`). Otherwise the seam is left unadjusted
(`"seam_unlinked"`). Structural splice uncertainty
(`abs(val_ratio - val_interp)`) is reported on pre-overlap rows.

## Usage

``` r
splice_panel_sources(
  old_data,
  new_data,
  value_col,
  time_col = year,
  .by = NULL,
  method = c("ratio", "interp", "difference"),
  options = list()
)
```

## Arguments

- old_data:

  A data frame or tibble containing the historical source.

- new_data:

  A data frame or tibble containing the newer source.

- value_col:

  Unquoted column name of the numeric value column present in both
  `old_data` and `new_data`.

- time_col:

  Unquoted column name of the integer year column. Default: `year`.

- .by:

  Optional character vector of grouping columns present in both inputs.
  Default: `NULL`.

- method:

  Character scalar specifying the splicing rule. One of `"ratio"`
  (default), `"interp"`, or `"difference"`.

- options:

  Named list of splicing options:

  - `min_overlap`: Integer minimum number of overlapping observations
    needed to link a seam. Default: `3L`.

  - `max_ratio_cv`: Positive numeric maximum allowed coefficient of
    variation of `new / old` ratios across the overlap window. Default:
    `0.25`.

## Value

An ungrouped tibble sorted by `c(.by, time_col)` containing the grouping
keys, `time_col`, spliced `value_col`, `value_old`, `value_new`,
`source`, `splice_status`, `splice_method`, `n_overlap`,
`overlap_ratio`, `overlap_ratio_cv`, `overlap_diff`, and
`splice_spread`.

## Examples

``` r
old_df <- tibble::tibble(
  polity_code = "A",
  year = 1958:1963,
  value = c(80, 85, 90, 100, 110, 120)
)
new_df <- tibble::tibble(
  polity_code = "A",
  year = 1961:1965,
  value = c(120, 132, 144, 156, 168)
)
splice_panel_sources(
  old_df,
  new_df,
  value,
  .by = "polity_code",
  method = "ratio"
)
#> # A tibble: 8 × 13
#>   polity_code  year value value_old value_new source splice_status splice_method
#>   <chr>       <int> <dbl>     <dbl>     <dbl> <chr>  <chr>         <chr>        
#> 1 A            1958    96        80        NA old_s… linked        ratio        
#> 2 A            1959   102        85        NA old_s… linked        ratio        
#> 3 A            1960   108        90        NA old_s… linked        ratio        
#> 4 A            1961   120       100       120 new    linked        ratio        
#> 5 A            1962   132       110       132 new    linked        ratio        
#> 6 A            1963   144       120       144 new    linked        ratio        
#> 7 A            1964   156        NA       156 new    linked        ratio        
#> 8 A            1965   168        NA       168 new    linked        ratio        
#> # ℹ 5 more variables: n_overlap <int>, overlap_ratio <dbl>,
#> #   overlap_ratio_cv <dbl>, overlap_diff <dbl>, splice_spread <dbl>
```
