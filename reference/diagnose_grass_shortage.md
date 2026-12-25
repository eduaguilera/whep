# Diagnose per-polity cellular grass shortage and beyond-estimate grazing

Summarises local-grain livestock feed intake per polity and year to
quantify how much grass demand was met on the animals' own cells, via
immediate neighbour border grazing, from spare grass elsewhere in the
same polity (`grass_shortage = "polity_room"`), or booked beyond the
LPJmL grass estimate (`grass_shortage = "polity_room_and_beyond"`),
alongside any dropped grass shortage, remaining spare grass, and total
intake gap against a national-grain run (whep#1864).

## Usage

``` r
diagnose_grass_shortage(
  local_intake,
  national_intake = NULL,
  grass_availability = NULL
)
```

## Arguments

- local_intake:

  A tibble or data frame of local (per-cell) feed intake, either in
  canonical `redistribute` schema (from
  `build_feed_intake_local(format = "redistribute")`,
  `.run_redistribute_local()$result`, or
  [`redistribute_feed()`](https://eduaguilera.github.io/whep/reference/redistribute_feed.md))
  or in reshaped `cbs` schema (from
  `build_feed_intake_local(format = "cbs")`). Level-specific grass
  columns (`grass_cell_dm_t`, `grass_border_dm_t`,
  `grass_polity_room_dm_t`, `grass_beyond_estimate_dm_t`,
  `grass_dropped_dm_t`) and demand columns are populated for
  `redistribute` inputs and `NA` for `cbs` inputs.

- national_intake:

  Optional tibble or data frame of national-grain feed intake (from
  [`get_feed_intake()`](https://eduaguilera.github.io/whep/reference/get_feed_intake.md)
  in either `"redistribute"` or `"cbs"` format). When supplied, attaches
  `national_intake_dm_t` and `shortage_vs_national_dm_t`. Default is
  `NULL`.

- grass_availability:

  Optional tibble or data frame of per-cell (or per-polity) LPJmL grass
  availability with `year`, `grass_avail_dm_t`, and a polity key
  (`polity_code`, `reporting_polity_code`, `territory`, or `area_code`).
  When supplied, attaches `grass_avail_dm_t` and
  `spare_grass_remaining_dm_t`. Default is `NULL`.

## Value

A tibble ordered by `(year, polity_code)` with columns:

- `year`: Integer calendar year.

- `polity_code`: Character polity key (from `polity_code`,
  `reporting_polity_code`, `territory`, or resolved `area_code`).

- `total_demand_dm_t`: Total dry-matter feed demand across all feed
  types without double-counting multi-item demand splits (`NA` for `cbs`
  input).

- `total_intake_dm_t`: Total realised local dry-matter feed intake.

- `grass_demand_dm_t`: Dry-matter demand on `6_grassland_unlimited`
  grass sink rows (`NA` for `cbs` input).

- `grass_cell_dm_t`: Grass met on the animals' own cells
  (`6_grassland_unlimited`, `NA` for `cbs` input).

- `grass_border_dm_t`: Grass met from immediate neighbour cells
  (`8_grass_border_grazing`, `NA` for `cbs` input).

- `grass_polity_room_dm_t`: Grass met from spare grass in other cells of
  the same polity (`9_grass_polity_room`, `NA` for `cbs` input).

- `grass_beyond_estimate_dm_t`: Still-unmet grass demand booked on the
  animals' own cells beyond the grass estimate
  (`10_grass_beyond_estimate`, `NA` for `cbs` input).

- `grass_dropped_dm_t`: Unmet grass demand remaining dropped (`0` under
  `"polity_room_and_beyond"`, `NA` for `cbs` input).

- `total_grass_intake_dm_t`: Total realised grass dry-matter intake
  across all grass levels.

- `grass_avail_dm_t`: Total LPJmL grass availability in the polity (`NA`
  when `grass_availability` is `NULL`).

- `spare_grass_remaining_dm_t`: Unused LPJmL grass still remaining after
  within-estimate grazing (`NA` when `grass_availability` is `NULL`).

- `national_intake_dm_t`: Total national-grain dry-matter intake (`NA`
  when `national_intake` is `NULL`).

- `shortage_vs_national_dm_t`:
  `national_intake_dm_t - total_intake_dm_t` (`NA` when
  `national_intake` is `NULL`).

- `method_grass_shortage`: Grass shortage policy recorded on
  `local_intake` (`NA` if absent).

## Examples

``` r
local_ex <- tibble::tribble(
  ~year, ~territory,      ~sub_territory, ~livestock_category, ~item_cbs_code,
  ~feed_group, ~feed_quality, ~demand_dm_t, ~intake_dm_t, ~scaling_factor,
  ~hierarchy_level,            ~method_grass_shortage,
  2010L, "IND-1949-2025", "77.25_28.75",  "Cattle_meat",       NA_integer_,
  "grass",     "grass",       100,          30,           0.3,
  "6_grassland_unlimited",     "polity_room_and_beyond",
  2010L, "IND-1949-2025", "78.25_28.75",  "Cattle_meat",       NA_integer_,
  "grass",     "grass",       0,            20,           NA_real_,
  "9_grass_polity_room",       "polity_room_and_beyond",
  2010L, "IND-1949-2025", "77.25_28.75",  "Cattle_meat",       NA_integer_,
  "grass",     "grass",       0,            50,           NA_real_,
  "10_grass_beyond_estimate",  "polity_room_and_beyond"
)
grass_ex <- tibble::tribble(
  ~year, ~territory,      ~sub_territory, ~grass_avail_dm_t,
  2010L, "IND-1949-2025", "77.25_28.75",  30,
  2010L, "IND-1949-2025", "78.25_28.75",  20
)
diagnose_grass_shortage(local_ex, grass_availability = grass_ex)
#> # A tibble: 1 × 16
#>    year polity_code   total_demand_dm_t total_intake_dm_t grass_demand_dm_t
#>   <int> <chr>                     <dbl>             <dbl>             <dbl>
#> 1  2010 IND-1949-2025               100               100               100
#> # ℹ 11 more variables: grass_cell_dm_t <dbl>, grass_border_dm_t <dbl>,
#> #   grass_polity_room_dm_t <dbl>, grass_beyond_estimate_dm_t <dbl>,
#> #   grass_dropped_dm_t <dbl>, total_grass_intake_dm_t <dbl>,
#> #   grass_avail_dm_t <dbl>, spare_grass_remaining_dm_t <dbl>,
#> #   national_intake_dm_t <dbl>, shortage_vs_national_dm_t <dbl>,
#> #   method_grass_shortage <chr>
```
