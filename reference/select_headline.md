# Select a per-cell headline series from multi-candidate imputations

Reduces the long candidate output of
[`impute_series()`](https://eduaguilera.github.io/whep/reference/impute_series.md)
to one headline row per `(polity_col, .by, time_col)` cell using either
a hard decision tree (`strategy = "tree"`, default) or opt-in weighted
model stacking (`strategy = "stacking"` via inverse-MSE weights, Akaike
weights from AIC, explicit weights, or inverse-variance weights).
Observed values, published zeros, structural zeros (`0`), and
not-applicable cells (`NA`) are always preserved unmodified and never
blended. Records `method_imputed`, `selected_candidate`,
`selection_strategy`, and `headline_node` provenance on every row,
keeping uncertainty columns opt-in (`include_uncertainty = FALSE` by
default).

## Usage

``` r
select_headline(
  candidates,
  value_col,
  polity_col = polity_code,
  time_col = year,
  strategy = c("tree", "stacking"),
  include_uncertainty = FALSE,
  options = list()
)
```

## Arguments

- candidates:

  A long candidate data frame (typically returned by
  [`impute_series()`](https://eduaguilera.github.io/whep/reference/impute_series.md))
  containing cell keys, `value_col`, `candidate`, `cell_status`,
  `gap_position`, `distance`, and `gap_length`.

- value_col:

  Numeric value column (unquoted or string).

- polity_col:

  Character polity key column (unquoted or string). Default:
  `polity_code`.

- time_col:

  Integer-valued time index column (unquoted or string). Default:
  `year`.

- strategy:

  Character scalar selecting the combination rule. One of `"tree"`
  (default, auditable hard decision tree) or `"stacking"` (opt-in
  inverse-MSE / AIC / inverse-variance weighted combination).

- include_uncertainty:

  Logical scalar; if `FALSE` (default), omits uncertainty metadata
  columns. If `TRUE`, appends `imputation_status`, `value_sd_log`,
  `value_lower`, and `value_upper` (under `"stacking"`, total log-scale
  SD combines within-method variance and between-candidate structural
  spread).

- options:

  Named list of selection options. Recognised entries:

  - `.by`: Optional character vector of extra cell-identifying columns
    beyond `polity_col`. When `NULL`, inherits
    `attr(candidates, "whep_series_by")` if present.

  - `rules`: Optional decision-tree rule data frame overriding the
    default tree for `strategy = "tree"`, with columns `node_id`,
    `gap_position`, `max_gap_length`, `min_distance`, `max_distance`,
    and `priority_methods` (semicolon-separated ordered candidate IDs).

  - `scores`: Optional performance table for `strategy = "stacking"`
    (with column `candidate`, optional `gap_position`, and one or more
    of `weight`, `mse`, or `aic`), or a `"whep_panel_benchmark"` object
    returned by
    [`benchmark_panel_model()`](https://eduaguilera.github.io/whep/reference/benchmark_panel_model.md).

  - `score_metric`: Metric selector when `scores` provides multiple
    columns: `"auto"` (default: `weight`, then `mse`, then `aic`),
    `"mse"`, `"aic"`, or `"weight"`.

  - `stacking_scale`: Combination scale for `strategy = "stacking"`:
    `"log"` (default for strictly positive estimates) or `"linear"`.

  - `short_gap_max`: Positive integer separating short and long interior
    gaps in the default decision tree. Default: `5L`.

  - `max_horizon`: Non-negative numeric extrapolation horizon cap in
    years beyond which `"leave_open"` is preferred when present.
    Default: `Inf`.

  - `exclude_candidates`: Character vector of candidates excluded from
    numeric stacking. Default: `"leave_open"`.

  - `level`: Nominal coverage in `(0, 1)` when
    `include_uncertainty = TRUE`. Default: `0.90`.

## Value

An ungrouped tibble sorted by `c(polity_col, .by, time_col)` with one
row per cell, `value_col` holding the headline estimate, and provenance
columns `method_imputed`, `selected_candidate`, `selection_strategy`,
`headline_node`, `cell_status`, `gap_position`, `distance`, and
`gap_length`. When `include_uncertainty = TRUE`, also appends
`imputation_status`, `value_sd_log`, `value_lower`, and `value_upper`.

## Examples

``` r
panel <- tibble::tibble(
  polity_code = rep("ESP-1800-2025", 7L),
  year = 2014:2020,
  value = c(100, 110, NA_real_, NA_real_, 146, 161, NA_real_)
)
cands <- impute_series(
  panel,
  value,
  methods = c("ssm_local", "linear", "leave_open")
)
select_headline(cands, value, strategy = "tree")
#> # A tibble: 7 × 13
#>   polity_code    year value cell_status gap_position distance gap_length
#>   <chr>         <int> <dbl> <chr>       <chr>           <int>      <int>
#> 1 ESP-1800-2025  2014  100  observed    observed            0         NA
#> 2 ESP-1800-2025  2015  110  observed    observed            0         NA
#> 3 ESP-1800-2025  2016  121. missing     interior            1          3
#> 4 ESP-1800-2025  2017  133. missing     interior            1          3
#> 5 ESP-1800-2025  2018  146  observed    observed            0         NA
#> 6 ESP-1800-2025  2019  161  observed    observed            0         NA
#> 7 ESP-1800-2025  2020  160. missing     forward             1         NA
#> # ℹ 6 more variables: segment_id <int>, weak_obs <lgl>, method_imputed <chr>,
#> #   selected_candidate <chr>, selection_strategy <chr>, headline_node <chr>
```
