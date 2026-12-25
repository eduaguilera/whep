# Disaggregate and benchmark panel series against historical censuses

Temporally disaggregates and benchmarks annual indicator series against
sparse point-in-time historical censuses (for example decennial census
years) or multi-year period-aggregate benchmarks (for example 5-year
averages or totals) on native `polity_code` panels. Uses a unified
linear constraint formulation \\C \hat{y} = b\\ across three
dependency-free methods (requiring no packages beyond base R and
`Matrix`):

- `"denton_proportional"` (default): first-difference proportional
  Denton-Cholette benchmarking (Cholette 1984; Dagum & Cholette 2006),
  minimizing \\\sum\_{i=1}^{T-1} w_i (\hat{y}\_{i+1} / x\_{i+1} -
  \hat{y}\_i / x_i)^2\\ subject to \\C \hat{y} = b\\ with \\w_i = 1 /
  (t\_{i+1} - t_i)\\. Requires strictly positive indicators \\x_t \>
  0\\.

- `"denton_additive"`: first-difference additive Denton-Cholette
  benchmarking, minimizing \\\sum\_{i=1}^{T-1} w_i ((\hat{y}\_{i+1} -
  x\_{i+1}) - (\hat{y}\_i - x_i))^2\\ subject to \\C \hat{y} = b\\.
  Handles zero and signed indicators cleanly.

- `"chow_lin"`: exact pure-R Chow-Lin (1971) generalized least squares
  temporal disaggregation with AR(1) residual covariance \\V\_{ij}(\rho)
  = \rho^{\|t_i - t_j\|}\\ estimated by profile maximum log-likelihood
  over \\\rho \in \[0, 0.99)\\ (or a fixed `options$rho`), computing the
  exact BLUE \\\hat{y} = X \hat{\beta} + V C^\top (C V C^\top)^{-1} (b -
  C X \hat{\beta})\\.

Raw input columns are never modified (observed-data fidelity). Groups
with zero benchmarks return `NA_real_` in `value_disagg` rather than
fabricating unanchored estimates.

## Usage

``` r
disaggregate_benchmark_series(
  data,
  indicator_col,
  benchmark_col = NULL,
  time_col = year,
  .by = NULL,
  method = c("denton_proportional", "denton_additive", "chow_lin"),
  benchmarks = NULL,
  conversion = c("sum", "average", "last", "first"),
  options = list()
)
```

## Arguments

- data:

  A data frame or tibble containing one observation per
  `(.by, time_col)` key with a finite numeric indicator column.

- indicator_col:

  Unquoted or string name of the annual numeric indicator series column
  \\x_t\\.

- benchmark_col:

  Optional unquoted or string name of a sparse numeric column in `data`
  holding point-in-time census observations (with `NA` in non-benchmark
  years). At least one of `benchmark_col` or `benchmarks` must be
  supplied. Default: `NULL`.

- time_col:

  Unquoted or string name of the integer-valued year column. Default:
  `year`.

- .by:

  Optional character vector of grouping columns identifying independent
  time series (for example `c("polity_code", "item_prod_code")`).
  Default: `NULL`.

- method:

  Character scalar naming the disaggregation method. One of
  `"denton_proportional"` (default), `"denton_additive"`, or
  `"chow_lin"`.

- benchmarks:

  Optional data frame of point or multi-year period benchmarks
  containing `.by` columns (if any), `start_year` and `end_year` (or
  `time_col` for single-year benchmarks), and `benchmark` (column names
  configurable via `options`). Disjoint point benchmarks from
  `benchmark_col` and period benchmarks from `benchmarks` may be
  combined; overlapping intervals abort with class
  `"whep_disagg_overlap"`. Default: `NULL`.

- conversion:

  Aggregation rule mapping annual estimates to each multi-year benchmark
  period in `benchmarks`. One of `"sum"` (default), `"average"`,
  `"last"`, or `"first"`. Ignored for single-year benchmarks where all
  four rules coincide.

- options:

  Named list of optional settings:

  - `start_col`: Start-year column name in `benchmarks`. Default:
    `"start_year"`.

  - `end_col`: End-year column name in `benchmarks`. Default:
    `"end_year"`.

  - `benchmark_value_col`: Benchmark value column name in `benchmarks`.
    Default: `"benchmark"`.

  - `conversion_col`: Optional character column name in `benchmarks`
    supplying per-period conversion rules overriding `conversion`.
    Default: `NULL`.

  - `include_intercept`: Logical; whether `method = "chow_lin"` includes
    an intercept in the GLS regression design matrix. Default: `TRUE`.

  - `rho`: For `method = "chow_lin"`, either `"maxlog"` (default;
    profile maximum log-likelihood over `[0, 0.99)`) or a fixed numeric
    scalar in `[0, 0.99)`.

  - `tol`: Positive numeric conservation verification tolerance
    asserting `max(abs(C %*% hat_y - b)) <= tol`. Default: `1e-9`.

## Value

An ungrouped tibble sorted by `c(.by, time_col)` preserving all input
columns unmodified, plus:

- `value_disagg`: Numeric disaggregated / benchmarked annual values
  (`NA_real_` for groups with zero benchmarks).

- `method_disagg`: Character scalar recording the chosen `method`.

- `is_benchmark`: Logical indicator marking rows that participate in an
  active benchmark constraint (`C_{k, j} != 0`).

- `benchmark_id`: Integer index (`1L..K`) identifying the chronological
  benchmark constraint within each `.by` group (`NA_integer_` for
  unconstrained rows).

- `disagg_residual`: Numeric constraint residual `(C %*% hat_y - b)_k`
  on constrained rows (`NA_real_` on unconstrained rows).

## References

Cholette, P. A. (1984). Adjusting sub-annual series to yearly
benchmarks. *Survey Methodology*, 10(1), 35-49.

Chow, G. C., & Lin, A. (1971). Best linear unbiased interpolation,
distribution, and extrapolation of time series by related series. *The
Review of Economics and Statistics*, 53(4), 372-375.
[doi:10.2307/1928739](https://doi.org/10.2307/1928739)

Dagum, E. B., & Cholette, P. A. (2006). *Benchmarking, Temporal
Distribution, and Reconciliation Methods for Time Series*. Springer.
[doi:10.1007/0-387-35439-5](https://doi.org/10.1007/0-387-35439-5)

Denton, F. T. (1971). Adjustment of monthly or quarterly series to
annual totals: An approach based on quadratic minimization. *Journal of
the American Statistical Association*, 66(333), 99-102.
[doi:10.1080/01621459.1971.10482227](https://doi.org/10.1080/01621459.1971.10482227)

## Examples

``` r
# Point-in-time census benchmarking with proportional Denton-Cholette
yrs <- 1890L:1900L
panel <- tibble::tibble(
  polity_code = rep("ESP-1874-1931", length(yrs)),
  year = yrs,
  indicator = c(100, 108, 104, 112, 118, 115, 122, 128, 125, 134, 140),
  census = c(120, NA, NA, NA, NA, 150, NA, NA, NA, NA, 196)
)
disaggregate_benchmark_series(
  panel,
  indicator_col = indicator,
  benchmark_col = census,
  .by = "polity_code",
  method = "denton_proportional"
)
#> # A tibble: 11 × 9
#>    polity_code    year indicator census value_disagg method_disagg  is_benchmark
#>    <chr>         <int>     <dbl>  <dbl>        <dbl> <chr>          <lgl>       
#>  1 ESP-1874-1931  1890       100    120         120  denton_propor… TRUE        
#>  2 ESP-1874-1931  1891       108     NA         132. denton_propor… FALSE       
#>  3 ESP-1874-1931  1892       104     NA         129. denton_propor… FALSE       
#>  4 ESP-1874-1931  1893       112     NA         141. denton_propor… FALSE       
#>  5 ESP-1874-1931  1894       118     NA         151. denton_propor… FALSE       
#>  6 ESP-1874-1931  1895       115    150         150  denton_propor… TRUE        
#>  7 ESP-1874-1931  1896       122     NA         161. denton_propor… FALSE       
#>  8 ESP-1874-1931  1897       128     NA         172. denton_propor… FALSE       
#>  9 ESP-1874-1931  1898       125     NA         170. denton_propor… FALSE       
#> 10 ESP-1874-1931  1899       134     NA         185. denton_propor… FALSE       
#> 11 ESP-1874-1931  1900       140    196         196  denton_propor… TRUE        
#> # ℹ 2 more variables: benchmark_id <int>, disagg_residual <dbl>

# Multi-year 5-year average benchmarking with Chow-Lin
period_bm <- tibble::tribble(
  ~polity_code,    ~start_year, ~end_year, ~benchmark,
  "ESP-1874-1931", 1890L,       1894L,     130,
  "ESP-1874-1931", 1896L,       1900L,     165
)
disaggregate_benchmark_series(
  panel,
  indicator_col = indicator,
  benchmarks = period_bm,
  .by = "polity_code",
  method = "chow_lin",
  conversion = "average"
)
#> # A tibble: 11 × 9
#>    polity_code    year indicator census value_disagg method_disagg is_benchmark
#>    <chr>         <int>     <dbl>  <dbl>        <dbl> <chr>         <lgl>       
#>  1 ESP-1874-1931  1890       100    120         116. chow_lin      TRUE        
#>  2 ESP-1874-1931  1891       108     NA         129. chow_lin      TRUE        
#>  3 ESP-1874-1931  1892       104     NA         123. chow_lin      TRUE        
#>  4 ESP-1874-1931  1893       112     NA         136. chow_lin      TRUE        
#>  5 ESP-1874-1931  1894       118     NA         146. chow_lin      TRUE        
#>  6 ESP-1874-1931  1895       115    150         141. chow_lin      FALSE       
#>  7 ESP-1874-1931  1896       122     NA         152. chow_lin      TRUE        
#>  8 ESP-1874-1931  1897       128     NA         162. chow_lin      TRUE        
#>  9 ESP-1874-1931  1898       125     NA         157. chow_lin      TRUE        
#> 10 ESP-1874-1931  1899       134     NA         172. chow_lin      TRUE        
#> 11 ESP-1874-1931  1900       140    196         182. chow_lin      TRUE        
#> # ℹ 2 more variables: benchmark_id <int>, disagg_residual <dbl>
```
