# Diagnose pre-1961 FishStat production against 1961 CBS/FBS anchors

Compares pre-1961 FAO FishStat live-weight production (default
`1950:1960`) against a 1961 CBS or FAOSTAT Food Balance Sheet (FBS)
anchor table and an optional pre-1961 proxy baseline (such as a
supply-ratio or population-scaled back-cast). Purely diagnostic: changes
no published CBS or production values (`whep#1577`).

Reconciles `anchor_year` (`1961`) totals item by item, including
processed fish-oil items (`2781`, `2782`) when present in `cbs_anchor`,
and resolves pre-1961 historical polities (such as `USA-1867-1959` and
`JPN-1945-1952`) to their deterministic `anchor_year` successor in
[polities](https://eduaguilera.github.io/whep/reference/polities.md) for
baseline comparison without overwriting each row's historical
`polity_code`.

## Usage

``` r
diagnose_pre1961_fish_production(
  fishstat_cbs,
  cbs_anchor,
  baseline = NULL,
  pre_years = 1950L:1960L,
  anchor_year = 1961L,
  top_n = 15L
)
```

## Arguments

- fishstat_cbs:

  Data frame or tibble of CBS-mapped FishStat live-weight production
  from
  [`map_fishstat_to_cbs()`](https://eduaguilera.github.io/whep/reference/map_fishstat_to_cbs.md),
  carrying `year`, `polity_code`, `item_cbs_code`, and `value` (tonnes
  live weight).

- cbs_anchor:

  Data frame or tibble of `anchor_year` CBS/FBS fish production carrying
  `year`, `polity_code`, `item_cbs_code`, and `value` (or `production`)
  in tonnes.

- baseline:

  Optional data frame or tibble of pre-1961 proxy/back-cast production
  (`year`, `polity_code`, `item_cbs_code`, `value` in tonnes). When
  `NULL` (default), constructs a constant `anchor_year` baseline by
  holding each `(polity_code, item_cbs_code)` at its `cbs_anchor` level
  across `pre_years`.

- pre_years:

  Integer vector of pre-1961 years to diagnose. Default `1950L:1960L`.

- anchor_year:

  Integer scalar reference year. Default `1961L`.

- top_n:

  Positive numeric scalar giving the maximum number of fishing polities
  returned in `by_polity` (`Inf` for all). Default `15L`.

## Value

A named list of five tibbles:

- `anchor_reconciliation`: per-CBS-item comparison of FishStat and
  `cbs_anchor` in `anchor_year`.

- `by_year`: annual global live-weight totals across
  `c(pre_years, anchor_year)` comparing FishStat against `baseline`,
  with unresolved tonnage shown separately.

- `by_item`: per-CBS-item comparison of pre-1961 FishStat totals and
  means against `baseline` and `anchor_year`.

- `by_polity`: top `top_n` fishing polities comparing start, end, and
  pre-1961 cumulative FishStat production against `baseline` and
  `anchor_year`.

- `summary`: one-row global summary with mass-conservation verification
  (`mass_conserved`).

## Examples

``` r
mapped <- map_fishstat_to_cbs(read_fishstat_production(example = TRUE))
cbs_1961 <- tibble::tribble(
  ~year, ~polity_code,    ~item_cbs_code, ~value,
  1961L, "JPN-1952-2025", 2763L,          2733000,
  1961L, "PER-1942-2025", 2763L,          5200000,
  1961L, "USA-1959-2025", 2762L,          900000,
  1961L, "JPN-1952-2025", 2781L,          150000
)
diag <- diagnose_pre1961_fish_production(
  mapped,
  cbs_1961,
  pre_years = c(1950L, 1955L, 1960L),
  anchor_year = 1961L
)
diag$summary
#> # A tibble: 1 × 15
#>   pre_year_start pre_year_end anchor_year baseline_mode   world_fishstat_ancho…¹
#>            <int>        <int>       <int> <chr>                            <dbl>
#> 1           1950         1960        1961 constant_anchor                8867000
#> # ℹ abbreviated name: ¹​world_fishstat_anchor_t
#> # ℹ 10 more variables: world_cbs_anchor_t <dbl>, anchor_diff_t <dbl>,
#> #   anchor_ratio <dbl>, world_fishstat_pre_total_t <dbl>,
#> #   world_baseline_pre_total_t <dbl>, world_pre_diff_t <dbl>,
#> #   world_pre_ratio <dbl>, world_unresolved_pre_t <dbl>,
#> #   unresolved_pre_share <dbl>, mass_conserved <lgl>
```
