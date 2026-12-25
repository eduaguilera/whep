# Diagnose French overseas departments crop gap in primary production

Measures the post-cutover crop coverage gap for the four French overseas
departments (`GUF-1946-2025` French Guiana, `GLP-1816-2025` Guadeloupe,
`MTQ-1816-2025` Martinique, and `REU-1946-2025` Reunion) relative to
France (`FRA-1919-2025`) in a primary production table (`whep#1596`).

From `cutover_year` (`2007L`), FAOSTAT stops reporting the four
departments separately and folds them into France (`68`). Livestock
stocks switch to "France entiere" coverage immediately, whereas DOM
crops such as sugar cane (`156`) remain absent from France
(`absent_in_france`) and bananas (`486`) are missing in `2007-2017`
before appearing in `2018-2023` (`delayed_in_france`).

Non-mutating diagnostic. Alters no published production value.

## Usage

``` r
diagnose_french_dom_crop_gap(
  production,
  cutover_year = 2007L,
  baseline_years = 2004L:2006L
)
```

## Arguments

- production:

  Data frame, tibble, or `data.table` carrying primary production rows
  with `year`, `item_prod_code`, `value`, a territorial key
  (`polity_code`, `reporting_polity_code`, or legacy `area_code`
  resolved year-aware via
  [`add_polity_code()`](https://eduaguilera.github.io/whep/reference/add_polity_code.md)),
  and at least one of `element` (`"production"` / `"area_harvested"`) or
  `unit` (`"tonnes"` / `"t"` / `"ha"`). Non-crop items and ratio or
  livestock units are ignored.

- cutover_year:

  Single integer calendar year when separate DOM reporting ends and
  France coverage begins. Defaults to `2007L`.

- baseline_years:

  Non-empty integer vector of pre-cutover years strictly before
  `cutover_year` used to measure baseline DOM crop output. Defaults to
  `2004L:2006L`.

## Value

A named list with two tibbles:

- `by_item`: one row per active DOM `(item_prod_code, element)` with
  `item_prod_code`, `item_prod_name`, `element`, `unit`,
  `dom_baseline_mean`, `dom_baseline_years_n`,
  `dom_n_polities_baseline`, `dom_last_pre_year`, `dom_last_pre_value`,
  `dom_post_n_years`, `dom_post_total`, `dom_has_post_residual`,
  `france_pre_n_years`, `france_pre_mean`, `france_post_n_years`,
  `france_post_first_year`, `france_post_last_year`,
  `france_post_missing_years`, `france_post_mean`, and `status`
  (`"absent_in_france"`, `"delayed_in_france"`, or
  `"present_in_france"`).

- `summary`: aggregated totals by `(element, unit, status)` with
  `n_items`, `dom_baseline_mean_total`, `dom_last_pre_total`,
  `dom_post_residual_total`, `n_items_post_residual`, and
  `share_of_dom_baseline`.

## Examples

``` r
prod_ex <- tibble::tribble(
  ~year, ~polity_code,    ~item_prod_code, ~element,     ~unit,    ~value,
  2006L, "REU-1946-2025", 156L,            "production", "tonnes", 1882261,
  2006L, "GLP-1816-2025", 486L,            "production", "tonnes",  110000,
  2007L, "FRA-1919-2025", 15L,             "production", "tonnes", 32000000,
  2018L, "FRA-1919-2025", 486L,            "production", "tonnes",  190750
)
diag <- diagnose_french_dom_crop_gap(prod_ex)
diag$by_item[, c("item_prod_code", "status", "dom_last_pre_value")]
#> # A tibble: 2 × 3
#>   item_prod_code status            dom_last_pre_value
#>            <int> <chr>                          <dbl>
#> 1            156 absent_in_france             1882261
#> 2            486 delayed_in_france             110000
```
