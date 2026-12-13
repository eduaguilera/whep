# Split the pre-1992 aggregate USSR supply into successor states.

For years before `cutoff_year`, replaces the single aggregate USSR row
(the `polity_code` listed as `ussr_polity_code` in `ussr_shares`) with
one row per successor state, inheriting the aggregate's per-capita
supply values and scaling its population by the successor's 1992
population share, so the split conserves the aggregate population and
each successor carries the aggregate per-capita supply. Rows at or after
`cutoff_year`, and all non-USSR rows, pass through unchanged.

## Usage

``` r
disaggregate_ussr(x, ussr_shares, cutoff_year = 1992L)
```

## Arguments

- x:

  A tibble with `year`, `polity_code`, and `population` columns (plus
  any per-capita supply columns to inherit), for example a
  [`build_food_supply()`](https://eduaguilera.github.io/whep/reference/build_food_supply.md)
  output.

- ussr_shares:

  A lookup tibble with `ussr_polity_code` (the aggregate USSR polity
  code), `successor_polity_code` (a successor state's polity code), and
  `pop_share` (the successor's 1992 population share, summing to one per
  aggregate).

- cutoff_year:

  The first year for which successor states report separately; the split
  applies to years strictly before it. Defaults to `1992L`.

## Value

`x` with the pre-cutoff aggregate USSR rows replaced by their
successor-state rows.

## Examples

``` r
disaggregate_ussr(
  tibble::tribble(
    ~year, ~polity_code,     ~protein_g_cap_day, ~population,
    1990L, "F228-1945-1991", 50,                 100,
    1995L, "F228-1945-1991", 55,                 120
  ),
  tibble::tribble(
    ~ussr_polity_code, ~successor_polity_code, ~pop_share,
    "F228-1945-1991",  "ARM-1991-2025",        0.6,
    "F228-1945-1991",  "RUS-1991-2025",        0.4
  )
)
#> # A tibble: 3 × 4
#>    year polity_code    protein_g_cap_day population
#>   <int> <chr>                      <dbl>      <dbl>
#> 1  1995 F228-1945-1991                55        120
#> 2  1990 ARM-1991-2025                 50         60
#> 3  1990 RUS-1991-2025                 50         40
```
