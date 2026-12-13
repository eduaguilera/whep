# Report which authority a row's territorial identity rests on

[polity_area_crosswalk](https://eduaguilera.github.io/whep/reference/polity_area_crosswalk.md)
combines the upstream FAOSTAT-to-polity map with prefix-matched rows for
periods or areas the map does not declare, and its `mapping_source`
column records which:

- `"upstream_map"`: a row of `faostat_area_polity_map.csv` in
  `eduaguilera/whep-polities`. Upstream's statement about the territory.

- `"prefix_outside_map"` and `"prefix_fallback"`: WHEP's own ISO3-prefix
  match, built in `data-raw/table_mappings.R`. No upstream authority.

Counting crosswalk rows overstates exposure, because most manufactured
rows are never picked. This reports the provenance of the
**resolution**: for each `(area_code, year)`, the class of the crosswalk
row that
[`add_polity_code()`](https://eduaguilera.github.io/whep/reference/add_polity_code.md)
actually selected, which is what a published value rests on.

## Usage

``` r
polity_mapping_provenance(
  table = NULL,
  code_column = "area_code",
  year_column = "year",
  backcast_anchor = 1961L
)
```

## Arguments

- table:

  A data frame carrying an area-code column, and a year column if the
  resolution is to be year-aware. `NULL` (the default) reports over the
  crosswalk's own `(area_code, year)` grid instead, one row per pair,
  which is the provenance of the mapping rather than of a build.

- code_column:

  Name of the column holding numeric area codes.

- year_column:

  Name of the column holding years. Set to `NULL`, or leave it absent
  from `table`, to use the current/default mapping.

- backcast_anchor:

  First year of reported (non-back-cast) FAOSTAT data; passed to the
  same resolution
  [`add_polity_code()`](https://eduaguilera.github.io/whep/reference/add_polity_code.md)
  documents. Set to `-Inf` to resolve strictly by data year, which is
  what makes the manufactured pre-1961 periods live. The territory a
  pre-anchor row is resolved to follows
  `options(whep.backcast_polity = )`, as the builds' labels do.

## Value

A tibble with one row per resolved `(area_code, year)`, ordered by area
code and year, carrying `area_code`, `year`, `polity_code`,
`mapping_source`, `authority`, `mapping_status` and `n_rows`, the number
of rows of `table` that pair carries (always 1 when `table` is `NULL`).

## Authority

`authority` collapses `mapping_source` to the question "who said so":

- `"upstream"`: `"upstream_map"`.

- `"whep_prefix"`: `"prefix_outside_map"` or `"prefix_fallback"`.

- `"unresolved"`: the area resolves to no polity, so nothing was said.

An unrecognised `mapping_source` aborts rather than being folded into
one of these, so a new class of manufactured row cannot arrive already
classified.

## See also

[`add_polity_code()`](https://eduaguilera.github.io/whep/reference/add_polity_code.md)
for the resolution itself, and
[`polity_coverage_gaps()`](https://eduaguilera.github.io/whep/reference/polity_coverage_gaps.md)
for the rows whose polity is a nearest-period stand-in.

## Examples

``` r
# Area 238 Ethiopia is the one reporting area whose published identity rests
# on a manufactured row: its pre-1993 years resolve to `ETH-1952-1993`, a
# period no upstream map row declares.
polity_mapping_provenance(
  tibble::tibble(area_code = 238L, year = c(1900L, 2000L), value = 1)
)
#> # A tibble: 2 × 7
#>   area_code  year polity_code   mapping_source authority mapping_status n_rows
#>       <int> <int> <chr>         <chr>          <chr>     <chr>           <int>
#> 1       238  1900 ETH-1993-2025 upstream_map   upstream  out_of_span         1
#> 2       238  2000 ETH-1993-2025 upstream_map   upstream  matched             1

# The headline is one summarise away.
polity_mapping_provenance(
  tibble::tibble(area_code = c(11L, 238L), year = 1990L)
) |>
  dplyr::summarise(n_rows = sum(n_rows), .by = authority)
#> # A tibble: 1 × 2
#>   authority n_rows
#>   <chr>      <int>
#> 1 upstream       2
```
