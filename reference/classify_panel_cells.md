# Classify panel cells before temporal imputation

Assigns every row of a panel tibble to a closed five-state
pre-imputation `status` enum (`"observed"`, `"published_zero"`,
`"structural_zero"`, `"not_applicable"`, `"missing"`), flags weak
observations and flat carry-forward runs (`weak_obs`), partitions series
at declared structural breaks (`segment_id`), and computes gap geometry
(`gap_position`, `distance`, `gap_length`) measured in years within each
`(.by, segment_id)` segment.

## Usage

``` r
classify_panel_cells(
  data,
  value_col,
  time_col = year,
  .by = NULL,
  options = list()
)
```

## Arguments

- data:

  A data frame containing panel observations.

- value_col:

  Numeric value column to classify (unquoted or string).

- time_col:

  Numeric time column (unquoted or string). Default: `year`.

- .by:

  Optional character vector of grouping columns defining series.

- options:

  Named list of optional classification settings:

  - `flag_col`: Optional column name of observation flags; flags in
    `c("E", "I", "F", "Im", "Fc", "P")` set `weak_obs = TRUE` on
    observed rows.

  - `structural_zeros`: Optional key data frame matching columns in
    `data`; matched rows receive `status = "structural_zero"` and value
    `0`.

  - `not_applicable`: Optional key data frame matching columns in
    `data`; matched rows take precedence over all other rules and
    receive `status = "not_applicable"` with value coerced to
    `NA_real_`.

  - `breaks`: Optional key data frame matching columns in `data`;
    matched rows start a new `segment_id` within each `.by` group.

  - `carry_forward_min`: Integer minimum run length of identical
    consecutive positive observed values flagged as `weak_obs` (default
    `3L`).

## Value

An ungrouped tibble sorted by `c(.by, time_col)` with `value_col`
updated for `"not_applicable"` (`NA_real_`) and `"structural_zero"`
(`0`) rows, plus columns `status`, `weak_obs`, `segment_id`,
`gap_position`, `distance`, and `gap_length`.

## Examples

``` r
panel <- tibble::tibble(
  polity = c("ESP", "ESP", "ESP", "ESP", "ESP"),
  year = c(2018, 2019, 2020, 2022, 2025),
  value = c(100, NA, 0, NA, 140)
)
classify_panel_cells(panel, value, .by = "polity")
#> # A tibble: 5 × 9
#>   polity  year value status weak_obs segment_id gap_position distance gap_length
#>   <chr>  <dbl> <dbl> <chr>  <lgl>         <int> <chr>           <int>      <int>
#> 1 ESP     2018   100 obser… FALSE             1 observed            0         NA
#> 2 ESP     2019    NA missi… FALSE             1 interior            1          7
#> 3 ESP     2020     0 publi… FALSE             1 interior            2          7
#> 4 ESP     2022    NA missi… FALSE             1 interior            3          7
#> 5 ESP     2025   140 obser… FALSE             1 observed            0         NA
```
