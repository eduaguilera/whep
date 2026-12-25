# Assemble subnational livestock shares under explicit species-group rules

Map subnational live-animal head-count rows onto WHEP `species_group`
categories from `inst/extdata/livestock_mapping.csv`, apply explicit
opt-in policies for multi-member species groups and unmapped FAOSTAT
live-animal codes, and return both the assembled table and a per-item
drop/merge diagnostic.

This function encapsulates the three methodological choices flagged in
`whep#1340`:

1.  **Species-group aggregation** (`group_policy`): whether
    value-bearing multi-member groups (`sheep_goats` = sheep + goats,
    `poultry` = ducks + geese + turkeys, `equines` = horses + asses +
    mules) are summed to the engine's `species_group` (`"sum_group"`,
    legacy default) or kept separate at item granularity
    (`"keep_item"`).

2.  **Shares-only multi-member groups** (`multi_member_share_policy`):
    for consented shares-only families (`is.na(value)`), summing shares
    across species does not yield a valid group share. Under `"drop"`
    (legacy default), multi-member shares-only unit-years are dropped;
    under `"keep_item"`, shares-only livestock rows retain their item
    codes so within-country shares remain item-keyed and sum to 1
    without loss.

3.  **Unmapped live-animal codes** (`unmapped_code_policy`):
    `inst/extdata/livestock_mapping.csv` keys pigs on manure codes
    `1049` and `1051` and splits cattle into `960` (`cattle_dairy`) and
    `961` (`cattle_non_dairy`). Under `"drop_legacy"` (legacy default),
    FAOSTAT live-animal codes `1034` (Pigs) and `866` (Cattle; aggregate
    of dairy and non-dairy per
    `inst/extdata/harmonization/animals_codes.csv`), non-livestock
    `1181` (Bees), and uncoded rows (`NA`) are dropped. Opting into
    `"map_pigs_1034"` maps `1034` to `"pigs"` without guessing a dairy
    versus non-dairy split for `866`. Opting into
    `"map_pigs_and_cattle_total"` additionally maps `866` to an explicit
    `"cattle_total"` label (outside the 11 split groups in
    [`admin_shares_schema()`](https://eduaguilera.github.io/whep/reference/admin_shares_schema.md)
    until downstream handling is decided). Bees (`1181`) and uncoded
    rows always remain dropped and audited.

Legacy defaults (`group_policy = "sum_group"`,
`multi_member_share_policy = "drop"`,
`unmapped_code_policy = "drop_legacy"`) preserve the existing
`prepare_admin_shares_pin.R` output bit-for-bit.

## Usage

``` r
assemble_admin_livestock(
  rows,
  group_policy = c("sum_group", "keep_item"),
  multi_member_share_policy = c("drop", "keep_item"),
  unmapped_code_policy = c("drop_legacy", "map_pigs_1034", "map_pigs_and_cattle_total"),
  species_map = NULL
)
```

## Arguments

- rows:

  Data frame of subnational administrative rows, either in the staged
  shape used by `inst/scripts/prepare_admin_shares_pin.R` (`item_code`,
  `source_native_id`, `quantity`, `year`, `value`, `share`) or in the
  raw
  [`read_admin_family()`](https://eduaguilera.github.io/whep/reference/read_admin_family.md)
  shape (`source_native_item_code`, `source_native_item_name`,
  `source_native_unit_id`, `quantity`, `year`, and `value` or `share`).
  Non-livestock rows (`quantity != "heads"`) pass through untouched.

- group_policy:

  Character scalar controlling value-bearing multi-member species
  groups. `"sum_group"` (default) sums multi-member value rows per
  species group and blanks item codes on group-keyed rows; `"keep_item"`
  preserves individual item codes without summing across species.

- multi_member_share_policy:

  Character scalar controlling shares-only multi-member species groups
  (`is.na(value)`). `"drop"` (default) drops unweighable multi-member
  share groups; `"keep_item"` retains shares-only livestock rows keyed
  by item code so each item's shares stay intact.

- unmapped_code_policy:

  Character scalar controlling FAOSTAT live-animal codes absent from
  `livestock_mapping.csv`. One of `"drop_legacy"` (default),
  `"map_pigs_1034"`, or `"map_pigs_and_cattle_total"`.

- species_map:

  Optional data frame with unique `item_code` and `species_group`
  columns overriding `inst/extdata/livestock_mapping.csv`. Defaults to
  `NULL`, which reads the package mapping file.

## Value

A named list with four elements:

- `rows`: Tibble of assembled rows (non-livestock rows unchanged plus
  kept or summed livestock rows), carrying `species_group` and
  `indicator_used`.

- `diagnostics`: Tidy tibble returned by
  [`diagnose_admin_livestock_drops()`](https://eduaguilera.github.io/whep/reference/diagnose_admin_livestock_drops.md)
  summarising every dropped or merged head-count row by
  `(source_family, polity_code, item_code, item_name, species_group, drop_reason)`.

- `counts`: Named list of exact integer conservation counts (`rows_in`,
  `rows_out`, `livestock_in`, `livestock_out`,
  `livestock_kept_unmerged`, `livestock_merged_in`,
  `livestock_merged_out`, `merged_species_member`, `dropped_unmapped`,
  `dropped_species_share`, `dropped_total`, and `unmapped_codes`).

- `policies`: Named list recording the validated `group_policy`,
  `multi_member_share_policy`, and `unmapped_code_policy` values.

## Examples

``` r
rows <- tibble::tribble(
  ~source, ~source_native_id, ~item_code, ~item_name, ~quantity, ~year,
  ~value, ~share,
  "admin-stats-france-livestock", "FRA-01", "976", "Sheep", "heads", 2000L,
  100, NA_real_,
  "admin-stats-france-livestock", "FRA-01", "1016", "Goats", "heads", 2000L,
  50, NA_real_,
  "admin-stats-australia", "AUS-NSW", "1034", "Pigs", "heads", 2000L,
  400, NA_real_,
  "admin-stats-australia", "AUS-NSW", "866", "Cattle", "heads", 2000L,
  900, NA_real_
)
legacy <- assemble_admin_livestock(rows)
legacy$rows[, c("source", "species_group", "value")]
#> # A tibble: 1 × 3
#>   source                       species_group value
#>   <chr>                        <chr>         <dbl>
#> 1 admin-stats-france-livestock sheep_goats     150
legacy$diagnostics
#> # A tibble: 4 × 10
#>   source_family polity_code item_code item_name species_group drop_reason n_rows
#>   <chr>         <chr>       <chr>     <chr>     <chr>         <chr>        <int>
#> 1 admin-stats-… AUS-1901-2… 1034      Pigs      NA            unmapped_i…      1
#> 2 admin-stats-… AUS-1901-2… 866       Cattle    NA            unmapped_i…      1
#> 3 admin-stats-… FRA-1919-2… 1016      Goats     sheep_goats   merged_int…      1
#> 4 admin-stats-… FRA-1919-2… 976       Sheep     sheep_goats   merged_int…      1
#> # ℹ 3 more variables: n_units <int>, year_min <int>, year_max <int>

recovered <- assemble_admin_livestock(
  rows,
  group_policy = "keep_item",
  unmapped_code_policy = "map_pigs_1034"
)
recovered$rows[, c("source", "item_code", "species_group", "value")]
#> # A tibble: 3 × 4
#>   source                       item_code species_group value
#>   <chr>                        <chr>     <chr>         <dbl>
#> 1 admin-stats-france-livestock 976       sheep_goats     100
#> 2 admin-stats-france-livestock 1016      sheep_goats      50
#> 3 admin-stats-australia        1034      pigs            400
```
