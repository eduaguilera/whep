# Dispatch multiple imputation candidates across a WHEP panel

Runs Step 0 cell classification
([`classify_panel_cells()`](https://eduaguilera.github.io/whep/reference/classify_panel_cells.md))
on a native `(polity_code, year)` panel and dispatches one or more
registered imputation methods across every series segment without
crossing polity or structural break boundaries. Supports
[`impute_whep_panel()`](https://eduaguilera.github.io/whep/reference/impute_whep_panel.md)
methods (`"ssm_proxy"`, `"ssm_peer"`, `"ssm_local"`, `"interp_log"`,
`"interp_linear"`, `"carry_last"`),
[`fill_donor_share()`](https://eduaguilera.github.io/whep/reference/fill_donor_share.md)
(`"donor_share"`),
[`fill_linear()`](https://eduaguilera.github.io/whep/reference/fill_linear.md)
(`"linear"`),
[`fill_proxy_growth()`](https://eduaguilera.github.io/whep/reference/fill_proxy_growth.md)
(`"proxy_growth"`), base-R `"monotone_cubic"` (Hyman monotone cubic
spline) and `"kalman_llt"` (local linear trend Kalman smoother on logs),
and the explicit `"leave_open"` non-imputation baseline.

Observed values, published zeros, structural zeros (`0`), and
not-applicable cells (`NA`) are never modified by any candidate (Policy
8). Uncertainty columns (`imputation_status`, `value_sd_log`,
`value_lower`, `value_upper`) are omitted by default
(`include_uncertainty = FALSE`).

## Usage

``` r
impute_series(
  data,
  value_col,
  polity_col = polity_code,
  time_col = year,
  methods = c("ssm_local", "linear", "leave_open"),
  include_uncertainty = FALSE,
  options = list()
)
```

## Arguments

- data:

  A data frame or tibble containing one row per
  `(polity_col, .by, time_col)` cell.

- value_col:

  Numeric value column to impute (unquoted or string).

- polity_col:

  Character polity key column (unquoted or string). Default:
  `polity_code`.

- time_col:

  Integer-valued time index column (unquoted or string). Default:
  `year`.

- methods:

  Non-empty character vector of candidate methods to run. Each entry
  must be one of `"ssm_proxy"`, `"ssm_peer"`, `"ssm_local"`,
  `"kalman_llt"`, `"proxy_growth"`, `"donor_share"`, `"monotone_cubic"`,
  `"interp_log"`, `"linear"`, `"interp_linear"`, `"carry_last"`,
  `"leave_open"`, or `"temporal_disagg"` (planned catalogue entry, not
  yet implemented). Default: `c("ssm_local", "linear", "leave_open")`.

- include_uncertainty:

  Logical scalar; if `FALSE` (default), returns lean provenance columns
  without uncertainty metadata. If `TRUE`, appends `imputation_status`,
  `value_sd_log`, `value_lower`, and `value_upper`.

- options:

  Named list of dispatcher options. Recognised entries:

  - `.by`: Optional character vector of extra series-identifying columns
    beyond `polity_col` (for example `c("item_prod_code", "element")`).

  - `item_col`: Optional character column name identifying the commodity
    or item (also forwarded to
    [`fill_donor_share()`](https://eduaguilera.github.io/whep/reference/fill_donor_share.md)
    and added to the series key).

  - `flag_col`: Optional character column name of observation flags.

  - `obs_sd_col`: Optional numeric column name of explicit log-scale
    observation SDs.

  - `reliability`: Optional flag-reliability table with columns `flag`
    and `obs_sd_log` (defaults to
    [`read_flag_reliability()`](https://eduaguilera.github.io/whep/reference/read_flag_reliability.md)).

  - `structural_zeros`: Optional key data frame for
    [`classify_panel_cells()`](https://eduaguilera.github.io/whep/reference/classify_panel_cells.md),
    or a registry tibble returned by
    [`read_structural_zeros()`](https://eduaguilera.github.io/whep/reference/read_structural_zeros.md)
    (automatically matched on `polity_code`,
    `item_code_type`/`item_code`, `element`, and
    `[start_year, end_year]`).

  - `not_applicable`: Optional key data frame forwarded to
    [`classify_panel_cells()`](https://eduaguilera.github.io/whep/reference/classify_panel_cells.md).

  - `breaks`: Optional key data frame of structural break years
    forwarded to
    [`classify_panel_cells()`](https://eduaguilera.github.io/whep/reference/classify_panel_cells.md).

  - `carry_forward_min`: Integer \>= 2 forwarded to
    [`classify_panel_cells()`](https://eduaguilera.github.io/whep/reference/classify_panel_cells.md).
    Default: `3L`.

  - `proxy_col`: Character column name of a proxy series (required for
    `"ssm_proxy"` and `"proxy_growth"`).

  - `peer_by`: Character vector of peer grouping columns (required for
    `"ssm_peer"`, optional fallback for `"ssm_proxy"`).

  - `donor_method`: Pooling rule for `"donor_share"`: `"ratio_of_sums"`
    (default), `"median"`, or `"inverse_variance"`.

  - `donor_options`: Named list of extra options forwarded to
    [`fill_donor_share()`](https://eduaguilera.github.io/whep/reference/fill_donor_share.md).

  - `panel_options`: Named list of extra options forwarded to
    [`impute_whep_panel()`](https://eduaguilera.github.io/whep/reference/impute_whep_panel.md).

  - `linear_options`: Named list of extra options forwarded to
    [`fill_linear()`](https://eduaguilera.github.io/whep/reference/fill_linear.md)
    (`interpolate`, `log_space`, `fill_forward`, `fill_backward`,
    `value_smooth_window`).

  - `proxy_options`: Named list of extra options forwarded to
    [`fill_proxy_growth()`](https://eduaguilera.github.io/whep/reference/fill_proxy_growth.md)
    (`max_gap`, `max_gap_linear`, `value_smooth_window`,
    `proxy_smooth_window`).

  - `level`: Nominal coverage in `(0, 1)` when
    `include_uncertainty = TRUE`. Default: `0.90`.

## Value

A tidy long tibble sorted by `c("candidate", polity_col, .by, time_col)`
with one row per `(cell, candidate)`, preserving all input columns (with
`value_col` updated on missing/structural-zero cells), plus `candidate`,
`method_imputed`, `cell_status`, `gap_position`, `distance`,
`gap_length`, `segment_id`, and `weak_obs`. When
`include_uncertainty = TRUE`, also appends `imputation_status`,
`value_sd_log`, `value_lower`, and `value_upper`.

## Examples

``` r
panel <- tibble::tibble(
  polity_code = rep("ESP-1800-2025", 7L),
  year = 2014:2020,
  value = c(100, 110, NA_real_, NA_real_, 146, 161, NA_real_)
)
impute_series(
  panel,
  value,
  methods = c("ssm_local", "linear", "leave_open")
)
#> # A tibble: 21 × 11
#>    polity_code    year value candidate  method_imputed cell_status gap_position
#>    <chr>         <int> <dbl> <chr>      <chr>          <chr>       <chr>       
#>  1 ESP-1800-2025  2014   100 leave_open observed       observed    observed    
#>  2 ESP-1800-2025  2015   110 leave_open observed       observed    observed    
#>  3 ESP-1800-2025  2016    NA leave_open leave_open     missing     interior    
#>  4 ESP-1800-2025  2017    NA leave_open leave_open     missing     interior    
#>  5 ESP-1800-2025  2018   146 leave_open observed       observed    observed    
#>  6 ESP-1800-2025  2019   161 leave_open observed       observed    observed    
#>  7 ESP-1800-2025  2020    NA leave_open leave_open     missing     forward     
#>  8 ESP-1800-2025  2014   100 linear     observed       observed    observed    
#>  9 ESP-1800-2025  2015   110 linear     observed       observed    observed    
#> 10 ESP-1800-2025  2016   122 linear     linear         missing     interior    
#> # ℹ 11 more rows
#> # ℹ 4 more variables: distance <int>, gap_length <int>, segment_id <int>,
#> #   weak_obs <lgl>
```
