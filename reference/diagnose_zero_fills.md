# Diagnose structural zeros and undocumented zero-fills in panel tables

Audits a panel table against curated structural-zero rules (defaulting
to `inst/extdata/structural_zeros.csv` via
[`read_structural_zeros()`](https://eduaguilera.github.io/whep/reference/read_structural_zeros.md))
and observation flags (aligned with
[`read_flag_reliability()`](https://eduaguilera.github.io/whep/reference/read_flag_reliability.md))
to separate genuine structural zeros from explicit official zeros, MNAR
small-value suppressions, undocumented zero-fills, and explicit `NA`
missingness (decision `J12` in `#1773`).

Every row receives an unambiguous `zero_class` label:

- `"positive"` or `"negative"`: finite non-zero observations. If a
  positive cell matches a curated structural-zero rule, `rule_conflict`
  is set to `TRUE` so seed rules can be audited against empirical
  observations.

- `"structural_zero_rule"`: zero or `NA` cell backed by a matching rule
  in `rules` (`decision` `"structural_zero"` or `"not_applicable"`).

- `"explicit_observed_zero"`: unruled zero carrying an official or
  observed flag from `flag_col` (`tier %in% c("official", "unofficial")`
  in
  [`read_flag_reliability()`](https://eduaguilera.github.io/whep/reference/read_flag_reliability.md),
  namely `"A"`, `"Official"`, `""`, `"X"`, `"*"`).

- `"mnar_below_threshold"`: unruled zero without an official flag when
  `threshold` is supplied, the series has positive values, and every
  nearest bracketing positive neighbor is at most `2 * threshold`
  (explicit censoring-proximity band; not an official source threshold).

- `"undocumented_zero_fill"`: unruled zero without an official flag (and
  not near `threshold` when supplied), including interior zero runs
  sandwiched between positive values.

- `"missing_na"`: unruled `NA` observation.

Contiguous interior zero runs (one or more consecutive zeros strictly
bracketed by positive observations within the same `group_cols` series)
are detected and reported separately alongside per-group exposure
counts, affected series shares, and exact rule coverage.

## Usage

``` r
diagnose_zero_fills(
  panel_tbl,
  value_col = value,
  flag_col = NULL,
  group_cols = c("polity_code", "item_code"),
  year_col = "year",
  rules = NULL,
  threshold = NULL
)
```

## Arguments

- panel_tbl:

  A data frame, tibble, or `data.table` containing panel observations.

- value_col:

  Numeric value column to audit (unquoted symbol or string). Default:
  `value`.

- flag_col:

  Optional observation-flag column (unquoted symbol, string, or `NULL`).
  When `NULL` (default), no zero cell is treated as officially flagged.

- group_cols:

  Character vector of series-identifying columns (or `NULL` for a single
  ungrouped time series). Must not include `year_col`. Default:
  `c("polity_code", "item_code")`.

- year_col:

  Integer-valued time-index column (unquoted symbol or string). Default:
  `"year"`.

- rules:

  Optional data frame overriding
  [`read_structural_zeros()`](https://eduaguilera.github.io/whep/reference/read_structural_zeros.md).
  Must contain at least `polity_code` and `item_code`; optional columns
  (`rule_id`, `domain`, `item_code_type`, `element`, `start_year`,
  `end_year`, `decision`, `rule_type`, `verification_status`) receive
  sensible wildcard defaults when omitted. When `NULL` (default), loads
  `inst/extdata/structural_zeros.csv`.

- threshold:

  Optional positive finite numeric scalar giving a source reporting or
  rounding threshold for MNAR screening. When supplied, unruled
  unflagged zeros whose nearest bracketing positive neighbor(s) are at
  most `2 * threshold` are classified as `"mnar_below_threshold"`.
  Default: `NULL`.

## Value

A named list of S3 class `c("whep_zero_audit", "list")` containing five
tibbles:

- `cells`: Input rows sorted by `c(group_cols, year_col)` with
  diagnostic columns `zero_class`, `zero_position`, `is_interior_zero`,
  `zero_run_id`, `zero_run_length`, `prev_pos_year`, `prev_pos_value`,
  `next_pos_year`, `next_pos_value`, `is_official_flag`, `rule_matched`,
  `rule_id`, `rule_decision`, and `rule_conflict`.

- `by_group`: One row per `group_cols` series with cell-class counts,
  interior zero-run counts and maximum run length, rule conflicts,
  `has_undocumented_zero_fill`, `has_interior_zero_run`, `zero_share`,
  and `undocumented_zero_share`.

- `interior_zero_runs`: One row per contiguous interior zero run
  bracketed by positive values, with `start_year`, `end_year`,
  `run_length`, `run_span_years`, bracketing positive years and values,
  and class counts.

- `rule_coverage`: One row per rule in `rules` with `n_matched_cells`,
  `n_zero_cells`, `n_na_cells`, `n_conflict_positive_cells`, and
  `covered_in_panel`.

- `summary`: One-row audit summary with global counts, affected series
  shares, `rule_coverage_share`, `zero_rule_coverage_share`,
  `n_rule_conflicts`, and `threshold`.

## Examples

``` r
panel <- tibble::tribble(
  ~polity_code,    ~item_code, ~year, ~value, ~fao_flag,
  "ISL-1800-2025", "254",      2018L, 0,      NA_character_,
  "ISL-1800-2025", "254",      2019L, 0,      NA_character_,
  "ESP-1800-2025", "15",       2017L, 100,    "A",
  "ESP-1800-2025", "15",       2018L, 0,      NA_character_,
  "ESP-1800-2025", "15",       2019L, 120,    "A",
  "FRA-1919-2025", "15",       2018L, 0,      "A",
  "FRA-1919-2025", "15",       2019L, NA,     "M"
)
res <- diagnose_zero_fills(panel, value_col = value, flag_col = "fao_flag")
res$summary
#> # A tibble: 1 × 24
#>   n_rows n_series n_positive n_negative n_zero n_missing_na
#>    <int>    <int>      <int>      <int>  <int>        <int>
#> 1      7        3          2          0      4            1
#> # ℹ 18 more variables: n_structural_zero_rule <int>,
#> #   n_explicit_observed_zero <int>, n_undocumented_zero_fill <int>,
#> #   n_mnar_below_threshold <int>, n_interior_zero_cells <int>,
#> #   n_interior_zero_runs <int>, n_series_with_zeros <int>,
#> #   n_series_undocumented_zero <int>, n_series_interior_zero_run <int>,
#> #   share_series_with_zeros <dbl>, share_series_undocumented_zero <dbl>,
#> #   share_series_interior_zero_run <dbl>, n_rules_total <int>, …
res$interior_zero_runs
#> # A tibble: 1 × 15
#>   polity_code   item_code zero_run_id start_year end_year run_length
#>   <chr>         <chr>           <int>      <int>    <int>      <int>
#> 1 ESP-1800-2025 15                  1       2018     2018          1
#> # ℹ 9 more variables: run_span_years <int>, prev_pos_year <int>,
#> #   prev_pos_value <dbl>, next_pos_year <int>, next_pos_value <dbl>,
#> #   any_rule_backed <lgl>, any_official_flag <lgl>,
#> #   n_undocumented_zero_fill <int>, n_mnar_below_threshold <int>
```
