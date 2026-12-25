# Diagnose priority, independent precision, and correlated precision pooling

Runs
[`consolidate_sources()`](https://eduaguilera.github.io/whep/reference/consolidate_sources.md)
under three consolidation regimes on the same multi-source panel
(`"priority"`, independent `"precision"` with `rho = 0`, and correlated
`"precision"` using `source_correlation`) and reports side-by-side
overlap counts, relative point shifts, conflict counts, and posterior
log-SD inflation factors (`eduaguilera/whep#1773`, Decision J4).

## Usage

``` r
diagnose_precision_pooling(
  tbl,
  value_col = value,
  source_col = source,
  priority = NULL,
  .by = NULL,
  time_col = year,
  ...,
  source_correlation = default_source_correlations()
)
```

## Arguments

- tbl:

  A multi-source data frame or tibble with at most one row per source
  per `(.by, time_col)` cell (unless `tie_break$quality_variants` is
  enabled via `...`). Never mutated in place.

- value_col:

  Unquoted name of the numeric value column. Default: `value`.

- source_col:

  Unquoted name of the source-label column. Default: `source`.

- priority:

  Source-to-rank specification passed to
  [`consolidate_sources()`](https://eduaguilera.github.io/whep/reference/consolidate_sources.md).
  Required so the `"priority"` baseline is explicit rather than guessed.

- .by:

  Optional character vector of cell grouping columns passed to
  [`consolidate_sources()`](https://eduaguilera.github.io/whep/reference/consolidate_sources.md).
  Default: `NULL`.

- time_col:

  Unquoted name of the numeric time column. Default: `year`.

- ...:

  Additional named arguments forwarded to
  [`consolidate_sources()`](https://eduaguilera.github.io/whep/reference/consolidate_sources.md)
  (for example `reliability`, `conflict_z`, `drop_at`, `measure`,
  `tie_break`, `continuity_override`, or `priority_scope`). Must not
  include `mode`, `include_uncertainty`, or `verbose`.

- source_correlation:

  Pairwise source correlation specification passed to the correlated
  `"precision"` run. Default:
  [`default_source_correlations()`](https://eduaguilera.github.io/whep/reference/default_source_correlations.md).

## Value

A named list with two tibbles:

- `summary`: three-row tibble with one row per `regime` (`"priority"`,
  `"precision_indep"`, `"precision_corr"`) and columns `n_cells`,
  `n_overlap_cells`, `n_correlated_cells`, `n_conflicts`,
  `median_rel_shift_vs_priority`, `max_rel_shift_vs_priority`,
  `median_rel_shift_vs_indep`, `max_rel_shift_vs_indep`,
  `median_sd_log`, `median_sd_inflation`, `max_sd_inflation`,
  `median_sd_inflation_corr`, and `max_sd_inflation_corr`.

- `cells`: per-cell tibble keyed on `c(.by, time_col)` containing
  `n_sources`, `sources`, `is_overlap`, `has_correlation`,
  `value_priority`, `value_indep`, `value_corr`, `sd_log_priority`,
  `sd_log_indep`, `sd_log_corr`, `conflict_priority`, `conflict_indep`,
  `conflict_corr`, `rel_shift_indep_vs_prio`, `rel_shift_corr_vs_prio`,
  `rel_shift_corr_vs_indep`, and `sd_inflation_corr_vs_indep`.

## Examples

``` r
panel <- tibble::tribble(
  ~year, ~polity, ~source,                   ~fao_flag, ~value,
  2010L, "ESP",   "FAOSTAT_FBS_New",         "A",       100,
  2010L, "ESP",   "FAOSTAT_FBS_Old_rebased", "A",       104,
  2010L, "ESP",   "FAOSTAT_prod",            "A",       102,
  2011L, "ESP",   "FAOSTAT_FBS_New",         "A",       105
)
diag <- diagnose_precision_pooling(
  panel,
  value_col = value,
  source_col = source,
  priority = c(
    FAOSTAT_prod = 1L,
    FAOSTAT_FBS_New = 2L,
    FAOSTAT_FBS_Old_rebased = 3L
  ),
  .by = "polity"
)
diag$summary
#> # A tibble: 3 × 14
#>   regime          n_cells n_overlap_cells n_correlated_cells n_conflicts
#>   <chr>             <int>           <int>              <int>       <int>
#> 1 priority              2               1                  0           0
#> 2 precision_indep       2               1                  0           0
#> 3 precision_corr        2               1                  1           0
#> # ℹ 9 more variables: median_rel_shift_vs_priority <dbl>,
#> #   max_rel_shift_vs_priority <dbl>, median_rel_shift_vs_indep <dbl>,
#> #   max_rel_shift_vs_indep <dbl>, median_sd_log <dbl>,
#> #   median_sd_inflation <dbl>, max_sd_inflation <dbl>,
#> #   median_sd_inflation_corr <dbl>, max_sd_inflation_corr <dbl>
```
