# Diagnose active territorial containment overlaps in reporting polity sets

Scans one or more reporting polity sets across `years` against the
directed valid-time containment graph (`containment`, defaulting to
[polity_containment](https://eduaguilera.github.io/whep/reference/polity_containment.md))
and returns every active `(parent, child)` pair (direct or transitive)
where both the container and a contained descendant are present in the
same year. This mirrors the Policy 12/13 containment conflict guard
enforced by
[`build_cell_polity()`](https://eduaguilera.github.io/whep/reference/build_cell_polity.md)
without aborting, so reporting-set collisions such as `CHN-1950-2025`
containing `HKG-1898-2025` (1997+) and `MAC-1800-2025` (1999+) can be
audited offline across historical series.

Containment intervals in
[polity_containment](https://eduaguilera.github.io/whep/reference/polity_containment.md)
are half-open `[start_year, end_year)`. When `polities` (an `sf` object
carrying `polity_code` geometries) is supplied, exact geodesic areas
(`overlap_km2`, `child_km2`, `parent_km2`) and `overlap_share_of_child`
are computed once per unique colliding `(parent, child)` pair using
spherical WGS84 geometry (`s2` when installed for lon/lat or
transformable CRS, falling back to
[`sf::st_area()`](https://r-spatial.github.io/sf/reference/geos_measures.html)
/
[`sf::st_intersection()`](https://r-spatial.github.io/sf/reference/geos_binary_ops.html)).

## Usage

``` r
diagnose_containment_overlap(
  reporting_polities,
  years = NULL,
  containment = whep::polity_containment,
  polities = NULL
)
```

## Arguments

- reporting_polities:

  Reporting polities to scan. Accepts:

  - a character vector of polity codes (static set checked for every
    year in `years`);

  - a data frame with `year` and `polity_code` (or
    `reporting_polity_code`) for year-varying reporting sets; or

  - a named list of character vectors whose names parse to integer
    years.

- years:

  Integer vector of years to scan. Required when `reporting_polities` is
  a character vector. When `reporting_polities` is a data frame or named
  list, `NULL` (default) scans all years present in
  `reporting_polities`.

- containment:

  Containment edge table carrying `member_code`, `container_code`,
  `start_year` and `end_year`. Defaults to
  [polity_containment](https://eduaguilera.github.io/whep/reference/polity_containment.md).

- polities:

  Optional `sf` table with `polity_code` geometries (e.g.
  [polities](https://eduaguilera.github.io/whep/reference/polities.md)).
  Requires the suggested package `sf`. When supplied, adds
  `overlap_km2`, `child_km2`, `parent_km2` and `overlap_share_of_child`.

## Value

A tibble sorted by `year`, `parent_polity_code` and `child_polity_code`
with columns `year`, `parent_polity_code`, `child_polity_code`,
`edge_start_year` and `edge_end_year`. When `polities` is supplied, also
includes `overlap_km2`, `child_km2`, `parent_km2` and
`overlap_share_of_child`. Returns zero rows with the same typed schema
when no overlap is active.

## See also

[`build_cell_polity()`](https://eduaguilera.github.io/whep/reference/build_cell_polity.md),
[polity_containment](https://eduaguilera.github.io/whep/reference/polity_containment.md),
[polities](https://eduaguilera.github.io/whep/reference/polities.md).

## Examples

``` r
# China (PRC) contains Hong Kong from 1997 and Macao from 1999, so 1996 has
# zero active collisions while 1997-1999 surface them.
diagnose_containment_overlap(
  reporting_polities = c(
    "CHN-1950-2025",
    "HKG-1898-2025",
    "MAC-1800-2025"
  ),
  years = 1996:1999
)
#> # A tibble: 4 × 5
#>    year parent_polity_code child_polity_code edge_start_year edge_end_year
#>   <int> <chr>              <chr>                       <int>         <int>
#> 1  1997 CHN-1950-2025      HKG-1898-2025                1997          2025
#> 2  1998 CHN-1950-2025      HKG-1898-2025                1997          2025
#> 3  1999 CHN-1950-2025      HKG-1898-2025                1997          2025
#> 4  1999 CHN-1950-2025      MAC-1800-2025                1999          2025
```
