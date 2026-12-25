# Diagnose dropped and merged subnational livestock rows

Audit every head-count row dropped or merged by
[`assemble_admin_livestock()`](https://eduaguilera.github.io/whep/reference/assemble_admin_livestock.md)
under a chosen set of assembly policies, summarised per
`(source_family, polity_code, item_code, item_name, species_group, drop_reason)`.

Every unmapped code (such as Australia `866` Cattle, `1034` Pigs under
`"drop_legacy"`, or Latin America `1181` Bees), every uncoded row (such
as Australia name-only `"Dairy cattle"` and `"Meat cattle"`), every
dropped multi-member shares-only row, and every multi-member value row
absorbed into a species-group sum appears in the returned table with its
row count, distinct unit count, and year span.

## Usage

``` r
diagnose_admin_livestock_drops(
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

A tibble with one row per
`(source_family, polity_code, item_code, item_name, species_group, drop_reason)`
combination and columns:

- `source_family`: Source family label (`source_family` or `source`).

- `polity_code`: Year-aware polity code resolved from `polity_code`,
  `reporting_polity_code`, `area_code`, or the unit-id ISO3 prefix via
  [polity_area_crosswalk](https://eduaguilera.github.io/whep/reference/polity_area_crosswalk.md);
  `NA_character_` when unresolved.

- `item_code`: Source item code (`NA_character_` when uncoded).

- `item_name`: Source item name (`NA_character_` when absent).

- `species_group`: Mapped species group (`NA_character_` for unmapped
  drops).

- `drop_reason`: One of `"missing_item_code"`, `"unmapped_item_code"`,
  `"multi_member_share_dropped"`, or `"merged_into_species_group"`.

- `n_rows`: Integer count of input head-count rows in this bucket.

- `n_units`: Integer count of distinct administrative units affected
  (`NA_integer_` when no unit identifier column is present).

- `year_min`: Earliest year affected (`NA_integer_` when absent).

- `year_max`: Latest year affected (`NA_integer_` when absent).

## Examples

``` r
rows <- tibble::tribble(
  ~source, ~source_native_id, ~item_code, ~item_name, ~quantity, ~year,
  ~value, ~share,
  "admin-stats-australia", "AUS-NSW", "866", "Cattle", "heads", 2000L,
  900, NA_real_,
  "admin-stats-australia", "AUS-NSW", "1034", "Pigs", "heads", 2000L,
  400, NA_real_,
  "admin-stats-australia", "AUS-NSW", NA_character_, "Dairy cattle", "heads",
  2000L, 300, NA_real_,
  "admin-stats-latam", "MEX-JAL", "1181", "Bees", "heads", 2000L,
  NA_real_, 0.12
)
diagnose_admin_livestock_drops(rows)
#> # A tibble: 4 × 10
#>   source_family polity_code item_code item_name species_group drop_reason n_rows
#>   <chr>         <chr>       <chr>     <chr>     <chr>         <chr>        <int>
#> 1 admin-stats-… AUS-1901-2… NA        Dairy ca… NA            missing_it…      1
#> 2 admin-stats-… AUS-1901-2… 1034      Pigs      NA            unmapped_i…      1
#> 3 admin-stats-… AUS-1901-2… 866       Cattle    NA            unmapped_i…      1
#> 4 admin-stats-… MEX-1848-2… 1181      Bees      NA            unmapped_i…      1
#> # ℹ 3 more variables: n_units <int>, year_min <int>, year_max <int>
```
