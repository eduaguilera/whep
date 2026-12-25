# Impute missing values in a WHEP panel dataset

Unified multi-method imputation model for WHEP country/polity-item-year
panels. Supports 1D log-space local-level state-space models (exact
scalar-unrolled Rauch-Tung-Striebel Kalman filter and smoother) with
per-cell observation variance and optional Empirical-Bayes shrunk peer
or proxy growth drift (`"ssm_peer"`, `"ssm_local"`, `"ssm_proxy"`), a
zero-dependency log-space local linear trend Kalman smoother via
[`stats::StructTS()`](https://rdrr.io/r/stats/StructTS.html)
(`type = "trend"`) and
[`stats::KalmanSmooth()`](https://rdrr.io/r/stats/KalmanLike.html)
(`"kalman_llt"`, Harvey 1989), overshoot-free monotone cubic Hermite
interpolation via
[`stats::splinefun()`](https://rdrr.io/r/stats/splinefun.html)
(`method = "hyman"`) and
[`stats::splinefunH()`](https://rdrr.io/r/stats/splinefun.html)
(`"monotone_cubic"`, Hyman 1983), hierarchical L1-L5 donor-share
imputation delegating to
[`fill_donor_share()`](https://eduaguilera.github.io/whep/reference/fill_donor_share.md)
(`"donor_share"`), explicit unbridged `NA` passthrough (`"leave_open"`),
and deterministic baselines (`"interp_log"`, `"interp_linear"`,
`"carry_last"`).

## Usage

``` r
impute_whep_panel(
  data,
  value_col,
  time_col = year,
  .by = NULL,
  method = c("ssm_peer", "ssm_local", "ssm_proxy", "kalman_llt", "monotone_cubic",
    "donor_share", "interp_log", "interp_linear", "carry_last", "leave_open"),
  options = list()
)
```

## Arguments

- data:

  A data frame or tibble containing one observation per
  `(.by, time_col)` key.

- value_col:

  Unquoted column name of the numeric quantity to impute.

- time_col:

  Unquoted column name of the integer year column. Default: `year`.

- .by:

  Optional character vector of grouping columns identifying individual
  time series (for example `c("polity_code", "item_code")`). Default:
  `NULL`.

- method:

  Character scalar naming the imputation method. One of `"ssm_peer"`
  (default), `"ssm_local"`, `"ssm_proxy"`, `"kalman_llt"`,
  `"monotone_cubic"`, `"donor_share"`, `"interp_log"`,
  `"interp_linear"`, `"carry_last"`, or `"leave_open"`. Methods are
  explicit alternatives, never silent fallbacks.

- options:

  Named list of model options. Recognised entries:

  - `flag_col`: Character column name of provenance flags mapped to
    log-scale observation SDs via `reliability`. Default: `NULL`.

  - `obs_sd_col`: Character column name of explicit log-scale
    observation SDs (overrides `flag_col` where finite). Default:
    `NULL`.

  - `reliability`: Optional tibble with columns `flag` and `obs_sd_log`.
    Defaults to standard FAOSTAT provenance reliability SDs.

  - `peer_by`: Character vector of columns defining peer groups for
    `"ssm_peer"`. Required when `method == "ssm_peer"`. Default: `NULL`.

  - `peer_min_donors`: Integer minimum leave-one-out peers required in a
    year to use peer median growth. Default: `3L`.

  - `peer_shrink`: Positive numeric shrinkage denominator `n / (n + k)`
    applied to peer median growth. Default: `5`.

  - `peer_eb_weight`: Logical; if `TRUE` (default), estimate an
    Empirical-Bayes ridge loading of each series on peer growth shrunk
    toward `0.5` and clamped to `[0, 1.2]`; if `FALSE`, use `1.0`.

  - `proxy_col`: Character column name of a positive proxy series for
    `"ssm_proxy"`. Required when `method == "ssm_proxy"`. Default:
    `NULL`.

  - `proxy_beta`: Elasticity applied to log-proxy growth under
    `"ssm_proxy"`. Either a finite numeric scalar in `[0, 2]` (default
    `1.0`) or `"eb"` to estimate an Empirical-Bayes shrunk elasticity
    per segment (shrunk toward `0.5`, clamped to `[0, 1.2]`). When
    `peer_by` is also supplied under `"ssm_proxy"`, steps with missing
    or non-positive proxy values fall back to EB-shrunk regional peer
    drift.

  - `proxy_beta_col`: Optional numeric column name giving per-series
    proxy elasticity under `"ssm_proxy"` (overrides `proxy_beta` where
    finite). Default: `NULL`.

  - `proxy_sd_col`: Optional numeric column name giving per-step
    log-scale driver standard deviations under `"ssm_proxy"` (added in
    quadrature to the state transition variance where finite and
    non-negative). Default: `NULL`.

  - `polity_col`: Optional character column name supplying polity codes
    for `method = "donor_share"`. Defaults to `"polity_code"` when
    `NULL`.

  - `donor_method`: Donor pooling rule forwarded to
    [`fill_donor_share()`](https://eduaguilera.github.io/whep/reference/fill_donor_share.md)
    under `method = "donor_share"`. One of `"ratio_of_sums"` (default),
    `"median"`, or `"inverse_variance"`.

  - `donor_options`: Named list of additional options forwarded to
    [`fill_donor_share()`](https://eduaguilera.github.io/whep/reference/fill_donor_share.md)
    under `method = "donor_share"`. Default:
    [`list()`](https://rdrr.io/r/base/list.html).

  - `breaks`: Optional tibble of structural break years keyed on
    `time_col` and `.by` (or a subset of `.by`). Series are segmented at
    breaks so no fill crosses a break. Default: `NULL`.

  - `segment_col`: Optional column name (such as `"segment_id"` from
    [`classify_panel_cells()`](https://eduaguilera.github.io/whep/reference/classify_panel_cells.md))
    supplying pre-assigned break segments per series. Default: `NULL`.

  - `weak_obs_col`: Optional logical column name (such as `"weak_obs"`
    from
    [`classify_panel_cells()`](https://eduaguilera.github.io/whep/reference/classify_panel_cells.md)).
    Where `TRUE`, observation SD is floored at `0.25` and the
    observation is excluded from peer growth donor pools. Default:
    `NULL`.

  - `status_col`: Optional character column name supplying cell statuses
    (`"not_applicable"`, `"structural_zero"`, `"published_zero"`).
    Finite zeros are preserved as `0` and excluded from log-space
    fitting. Default: `NULL`.

  - `max_distance`: Maximum distance in years from the nearest
    observation for backward/forward extrapolations. Default: `Inf`.

  - `max_interior_gap`: Maximum interior gap length in years. Default:
    `Inf`.

  - `beyond_cap`: One of `"flag"` (default; keep estimate with
    `status = "beyond_cap"`) or `"leave_open"` (set `value_col` to `NA`
    while retaining `value_estimate`).

  - `denoise_observed`: Logical; if `FALSE` (default), observed positive
    cells retain their raw value; if `TRUE`, observed positive cells
    take the Kalman smoothed posterior mean (for state-space methods).

  - `level`: Nominal interval coverage in `(0, 1)`. Default: `0.90`.

  - `sd_scale`: Positive scalar or calibration tibble (`gap_position`,
    `scale_factor`, and optionally `rel_sd` for deterministic methods).
    Default: `1.0`.

  - `drift_sd_factor`: Non-negative multiplier adding
    `(drift_sd_factor * abs(drift_t))^2` to transition variance per
    step. Default: `0.35`.

## Value

An ungrouped tibble sorted by `c(.by, time_col)` preserving all input
rows and columns, with `value_col` updated and diagnostic columns added:
`value_raw`, `value_estimate`, `status`, `method`, `sd_log`, `lower`,
`upper`, `distance`, and `gap_position`.

## References

Harvey, A. C. (1989). *Forecasting, Structural Time Series Models and
the Kalman Filter*. Cambridge University Press.

Hyman, J. M. (1983). Accurate monotonicity preserving cubic
interpolation. *SIAM Journal on Scientific and Statistical Computing*,
4, 645-654. [doi:10.1137/0904045](https://doi.org/10.1137/0904045)

## Examples

``` r
panel <- tibble::tibble(
  polity_code = rep(c("A", "B", "C", "D"), each = 6L),
  region = rep("R1", 24L),
  year = rep(2015:2020, times = 4L),
  value = c(
    NA, NA, 121, 133, 146, 161,
    100, 110, 121, 133, 146, 161,
    200, 220, 242, 266, 293, 322,
    50, 55, 61, 67, 73, 81
  )
)
impute_whep_panel(
  panel,
  value,
  .by = "polity_code",
  method = "ssm_peer",
  options = list(peer_by = "region")
)
#> # A tibble: 24 × 13
#>    polity_code region  year value value_raw value_estimate status  method sd_log
#>    <chr>       <chr>  <int> <dbl>     <dbl>          <dbl> <chr>   <chr>   <dbl>
#>  1 A           R1      2015  114.        NA           114. imputed ssm_p… 0.0970
#>  2 A           R1      2016  118.        NA           118. imputed ssm_p… 0.0744
#>  3 A           R1      2017  121        121           122. observ… ssm_p… 0.03  
#>  4 A           R1      2018  133        133           133. observ… ssm_p… 0.03  
#>  5 A           R1      2019  146        146           146. observ… ssm_p… 0.03  
#>  6 A           R1      2020  161        161           159. observ… ssm_p… 0.03  
#>  7 B           R1      2015  100        100           100  observ… ssm_p… 0.03  
#>  8 B           R1      2016  110        110           110  observ… ssm_p… 0.03  
#>  9 B           R1      2017  121        121           121  observ… ssm_p… 0.03  
#> 10 B           R1      2018  133        133           133  observ… ssm_p… 0.03  
#> # ℹ 14 more rows
#> # ℹ 4 more variables: lower <dbl>, upper <dbl>, distance <int>,
#> #   gap_position <chr>
```
