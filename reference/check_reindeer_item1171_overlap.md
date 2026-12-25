# Check reindeer herd counts for overlap with FAOSTAT item 1171

Pure offline diagnostic that compares a supplied reindeer herd table
keyed on `polity_code`, `year`, and `count_date` against FAOSTAT item
`1171` ("Animals live nes" / "Other live animals, n.e.c.") rows for the
same polity-years. Enforces the mandatory `count_date` season column
(`"winter"` or `"pre_slaughter"`) because reindeer winter stocks and
pre-slaughter herds differ substantially and must never be conflated.

Positive FAOSTAT item `1171` head counts (`"An"`, `"Head"`,
`"1000 Head"`, `"1000 An"`, `"No"`, or unit-less inputs) in a
polity-year where reindeer head counts are positive raise a warning of
class `"whep_warning_reindeer_item1171_overlap"` and set
`overlap_flag = TRUE`. Monetary-value-only FAOSTAT item `1171` trade
rows (such as `"1000 USD"`) do not represent head counts and are
classified as `"value_only_1171"` with `overlap_flag = FALSE`. Absent or
zero item `1171` rows stay silent with `overlap_flag = FALSE`. Rows with
`heads = NA` remain visible as `"missing_reindeer_count"`.

## Usage

``` r
check_reindeer_item1171_overlap(reindeer_stocks, faostat_1171)
```

## Arguments

- reindeer_stocks:

  Data frame or tibble of reindeer herd counts with required columns
  `polity_code` (character), `year` (integer/numeric), `heads`
  (non-negative numeric, `NA` permitted for missing country-years), and
  `count_date` (`"winter"` or `"pre_slaughter"`; `NA` permitted only
  when `heads` is `NA`). Optional `source` column is preserved when
  supplied.

- faostat_1171:

  Data frame or tibble of FAOSTAT item `1171` records with required
  columns `polity_code` (character), `year` (integer/numeric), and
  `value` (non-negative numeric). Optional columns `item_code` (filtered
  to `1171L` when present), `element`, and `unit` are used to separate
  head counts from monetary trade values and scale `"1000 Head"` /
  `"1000 An"` counts to single heads.

## Value

A tibble with one row per input row of `reindeer_stocks` containing
`polity_code`, `year`, `count_date`, `heads`, `source`,
`faostat_1171_heads`, `faostat_1171_value_only`,
`faostat_1171_elements`, `faostat_1171_units`, `overlap_flag`,
`overlap_ratio`, and `overlap_status`.

## Examples

``` r
herds <- tibble::tribble(
  ~polity_code,     ~year, ~heads, ~count_date,
  "NOR-1905-2025",  2020L, 210000, "winter",
  "FIN-1944-2025",  2020L, 190000, "winter"
)
fao_1171 <- tibble::tibble(
  polity_code = character(),
  year = integer(),
  value = double()
)
check_reindeer_item1171_overlap(herds, fao_1171)
#> # A tibble: 2 × 12
#>   polity_code    year count_date  heads source faostat_1171_heads
#>   <chr>         <int> <chr>       <dbl> <chr>               <dbl>
#> 1 NOR-1905-2025  2020 winter     210000 NA                      0
#> 2 FIN-1944-2025  2020 winter     190000 NA                      0
#> # ℹ 6 more variables: faostat_1171_value_only <lgl>,
#> #   faostat_1171_elements <chr>, faostat_1171_units <chr>, overlap_flag <lgl>,
#> #   overlap_ratio <dbl>, overlap_status <chr>
```
