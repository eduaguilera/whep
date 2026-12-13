# Calibrate panel imputation uncertainty from benchmark errors

Computes split-conformal empirical uncertainty calibration factors from
a `"whep_panel_benchmark"` object returned by
[`benchmark_panel_model()`](https://eduaguilera.github.io/whep/reference/benchmark_panel_model.md).
For probabilistic methods (finite positive `sd_log`), estimates
per-`(method, gap_position)` multiplicative `scale_factor` values
clamped to `[0.5, 4.0]`. For deterministic methods (`sd_log` is `NA`),
estimates empirical `rel_sd` values so they can also receive calibrated
intervals via
`impute_whep_panel(..., options = list(sd_scale = cal_tbl))`.

## Usage

``` r
calibrate_panel_sd(benchmark, level = 0.9, min_cells = 10L)
```

## Arguments

- benchmark:

  A `"whep_panel_benchmark"` object produced by
  [`benchmark_panel_model()`](https://eduaguilera.github.io/whep/reference/benchmark_panel_model.md).

- level:

  Nominal coverage level in `(0, 1)`. Default: `0.90`.

- min_cells:

  Minimum masked cells required per `(method, gap_position)` group to
  estimate a calibration factor; smaller groups fall back to
  `scale_factor = 1.0` (probabilistic) or `rel_sd = NA_real_`
  (deterministic). Default: `10L`.

## Value

A tibble with columns `method`, `gap_position`, `n_cells`,
`scale_factor`, `rel_sd`, `raw_coverage`, and `calibrated_coverage`.

## Examples

``` r
yrs <- 2001:2020
t_idx <- seq_along(yrs) - 1L
panel <- tibble::tibble(
  polity_code = rep(c("A", "B", "C", "D"), each = length(yrs)),
  year = rep(yrs, times = 4L),
  value = c(
    100 * exp(0.04 * t_idx),
    150 * exp(0.03 * t_idx),
    80 * exp(0.05 * t_idx),
    120 * exp(0.02 * t_idx)
  )
)
bench <- benchmark_panel_model(
  panel,
  value,
  .by = "polity_code",
  methods = c("ssm_local", "interp_log"),
  options = list(scenarios = "short_interior")
)
calibrate_panel_sd(bench, level = 0.90, min_cells = 5L)
#> # A tibble: 2 × 7
#>   method     gap_position n_cells scale_factor    rel_sd raw_coverage
#>   <chr>      <chr>          <int>        <dbl>     <dbl>        <dbl>
#> 1 interp_log interior          12         NA    5.40e-16           NA
#> 2 ssm_local  interior          12          0.5 NA                   1
#> # ℹ 1 more variable: calibrated_coverage <dbl>
```
