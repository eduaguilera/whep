# Benchmark bilateral trade mirror reconciliation on masked flows

Evaluates
[`reconcile_trade_matrix()`](https://eduaguilera.github.io/whep/reference/reconcile_trade_matrix.md)
against raw single-reporter and unweighted-mirror baselines on a
polity-keyed bilateral trade table. Eligible dual-reported positive
bilateral pairs `(polity_code, partner_polity_code)` are stratified by
`(year, item_cbs_code)` (and `unit` when present) and sampled
deterministically at rate `holdout_frac` under `seed`. Two holdout
regimes are evaluated:

- `"single_side_mask"`: drops one side (`"export"` or `"import"`) of
  each sampled pair to simulate single-reporter missing-side gaps,
  comparing Ten Cate (2014) mirror reconciliation
  (`"mirror_reconciled"`) against raw zero-filled (`"raw_zero"`) and raw
  unrecovered (`"raw_missing"`) flows.

- `"noisy_reporter"`: perturbs one side of each sampled pair by
  log-normal measurement error `exp(Normal(0, noise_sd_log^2))`, updates
  its observation SD by exact variance addition
  (`sqrt(sd_orig^2 + noise_sd_log^2)` on log scale), and compares
  `"mirror_reconciled"` against the naive unweighted arithmetic mirror
  mean `"unweighted_mean"` (`0.5 * (export + import_fob)`) and the raw
  perturbed report `"raw_noisy"`.

All holdout truths, estimates, and world-balance residuals are scored on
the FOB basis (`import / cif_fob_ratio`) returned by
[`reconcile_trade_matrix()`](https://eduaguilera.github.io/whep/reference/reconcile_trade_matrix.md).

## Usage

``` r
benchmark_trade_mirror(
  data,
  holdout_frac = 0.2,
  seed = 42L,
  cif_fob_ratio = 1,
  closure = c("soft", "exact"),
  options = list()
)
```

## Arguments

- data:

  A data frame or tibble matching the
  [`reconcile_trade_matrix()`](https://eduaguilera.github.io/whep/reference/reconcile_trade_matrix.md)
  contract: `year`, `item_cbs_code`, `polity_code`,
  `partner_polity_code`, `element` (`"export"` or `"import"`), and
  non-negative numeric `value`, plus optional `unit` and reliability
  columns (`fao_flag`, `flag`, or columns named in
  `options$reconcile_options`).

- holdout_frac:

  Numeric scalar in `(0, 1]` giving the fraction of eligible
  dual-reported positive bilateral pairs held out per regime. Default
  `0.2`.

- seed:

  Optional single finite integer seed for deterministic stratified
  sampling, mask-side assignment, and noise draws. Scoped with
  [`withr::with_preserve_seed()`](https://withr.r-lib.org/reference/with_seed.html)
  so the caller's `.Random.seed` is not modified. Default `42L`.

- cif_fob_ratio:

  Positive finite numeric scalar converting partner CIF imports to FOB
  basis (`M_ji / cif_fob_ratio`). Forwarded to
  [`reconcile_trade_matrix()`](https://eduaguilera.github.io/whep/reference/reconcile_trade_matrix.md).
  Default `1.0`.

- closure:

  World trade balance closure policy forwarded to
  [`reconcile_trade_matrix()`](https://eduaguilera.github.io/whep/reference/reconcile_trade_matrix.md):
  `"soft"` (default) or `"exact"`.

- options:

  Named list of optional benchmark settings:

  - `regimes`: Non-empty subset of
    `c("single_side_mask", "noisy_reporter")`. Default
    `c("single_side_mask", "noisy_reporter")`.

  - `mask_side`: Which side of each holdout pair is masked or perturbed:
    `"balanced"` (default, 50/50 split), `"export"`, or `"import"`.

  - `noise_sd_log`: Positive finite numeric log-scale perturbation SD
    used in `"noisy_reporter"`. Default `0.50`.

  - `reconcile_options`: Named list forwarded as `options` to
    [`reconcile_trade_matrix()`](https://eduaguilera.github.io/whep/reference/reconcile_trade_matrix.md).
    Default [`list()`](https://rdrr.io/r/base/list.html).

## Value

A list of class `"whep_trade_mirror_benchmark"` containing four tibbles:

- `summary`: Overall per-`(regime, method)` metrics: `closure`,
  `n_pairs`, `n_recovered`, `recovery_coverage`, `med_ale`, `mae`,
  `rmse`, `rel_bias`, `max_abs_world_gap`, `interval_coverage`, and
  `conflict_rate`.

- `by_item`: The same metrics grouped by
  `(regime, method, year, item_cbs_code)` (plus `unit` when present in
  `data`).

- `by_year`: The same metrics grouped by `(regime, method, year)`.

- `pair_scores`: Per-holdout-pair diagnostic rows with `truth`,
  `partner_value`, `estimate`, `recovered`, `error`, `abs_error`,
  `abs_log_err`, `mirror_status`, `mirror_conflict`, `value_sd_log`, and
  `covered`.

## Examples

``` r
trade <- tibble::tribble(
  ~year, ~item_cbs_code, ~polity_code, ~partner_polity_code,
  ~element, ~value, ~fao_flag,
  2020L, 2511L, "ESP-1978-2025", "FRA-1958-2025", "export", 100, "A",
  2020L, 2511L, "FRA-1958-2025", "ESP-1978-2025", "import", 104, "A",
  2020L, 2511L, "DEU-1990-2025", "ITA-1946-2025", "export", 250, "A",
  2020L, 2511L, "ITA-1946-2025", "DEU-1990-2025", "import", 245, "A",
  2020L, 2511L, "FRA-1958-2025", "DEU-1990-2025", "export", 180, "A",
  2020L, 2511L, "DEU-1990-2025", "FRA-1958-2025", "import", 176, "E",
  2020L, 2511L, "ESP-1978-2025", "UNSPECIFIED",   "export",  30, "A",
  2020L, 2511L, "ITA-1946-2025", "UNSPECIFIED",   "import",  20, "E"
)
bench <- benchmark_trade_mirror(trade, holdout_frac = 0.5, seed = 42L)
bench$summary
#> # A tibble: 6 × 13
#>   regime    method closure n_pairs n_recovered recovery_coverage  med_ale    mae
#>   <chr>     <chr>  <chr>     <int>       <int>             <dbl>    <dbl>  <dbl>
#> 1 noisy_re… mirro… soft          2           2                 1   0.0203   4.31
#> 2 noisy_re… raw_n… soft          2           2                 1   0.288   40.4 
#> 3 noisy_re… unwei… soft          2           2                 1   0.113   17.9 
#> 4 single_s… mirro… soft          2           2                 1   0.0213   4.5 
#> 5 single_s… raw_m… soft          2           0                 0  NA       NA   
#> 6 single_s… raw_z… soft          2           0                 0 Inf      213   
#> # ℹ 5 more variables: rmse <dbl>, rel_bias <dbl>, max_abs_world_gap <dbl>,
#> #   interval_coverage <dbl>, conflict_rate <dbl>
```
