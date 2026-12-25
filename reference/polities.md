# Polities

Periodized WHEP polity database imported from the `whep-polities`
repository.

## Usage

``` r
polities
```

## Format

An sf data frame where each row corresponds to one territorial polity
over a continuous time interval. Columns:

- `polity_code`: Stable WHEP polity identifier, usually
  `PREFIX-start_year-end_year`.

- `polity_name`: Human-readable polity name.

- `start_year`, `end_year`: Validity interval for the row. `start_year`
  is inclusive; `end_year` is **exclusive at a succession** and
  **inclusive at the open end**. Exclusive at a succession, so
  `F51-1947-1993` Czechoslovakia covers 1947-1992 and 1993 belongs to
  `CZE-1993-2025` and `SVK-1993-2025`, and 2014 belongs to
  `"RUS-2014-2025"` rather than to `"RUS-1991-2014"` (filtering
  `year <= end_year` returns both epochs and double-counts every
  boundary year). Inclusive at the open end, so 2025 still belongs to
  `"RUS-2014-2025"`, because no later interval of that polity follows it
  and a uniformly exclusive read would leave the current year with no
  polity at all. **Openness is absence of a successor, not a comparison
  against the last year in the table.** 258 live polities have no
  successor, 246 of them end in 2025, and no live polity ending in 2025
  carries one, so the two readings agree on this vintage; the successor
  test is the one that keeps agreeing when the horizon moves. The
  distinction is not decoration: 256 of the 781 rows end in 2025 but
  only 253 are open, because three are succeeded there (`BLZ-1800-2025`,
  `CAN-1948-2025` and `IRQ-1921-2025`, all `retired` or `superseded`),
  and opening those too would count the terminal year twice.

- `polity_type`: Descriptive polity classification (`"national"`,
  `"colonial"`, `"territory"`, `"subnational"`, `"aggregate"`,
  `"city-territory"`, `"disputed"`). Descriptive metadata only; nesting
  is defined in
  [polity_containment](https://eduaguilera.github.io/whep/reference/polity_containment.md).

- `iso3_code`, `iso3c`: ISO3 code where one exists. `iso3c` is retained
  as a compatibility alias.

- `cow_code`: Correlates of War numeric state code (character), or `NA`
  where none applies.

- `continent`: Continent label (`"Africa"`, `"Antarctica"`, `"Asia"`,
  `"Europe"`, `"North America"`, `"Oceania"`, `"South America"`,
  `"World"`), or `NA`.

- `wiki_status`: Upstream review state. Rows marked `"retired"` or
  `"superseded"` upstream are excluded from this shipped table at build
  time so live consumers never accidentally match dead codes; see
  [polity_code_renames](https://eduaguilera.github.io/whep/reference/polity_code_renames.md)
  for mapping renamed historical codes to current codes.

- `last_ingest`: ISO date (`YYYY-MM-DD`) when the upstream record was
  last ingested into `whep-polities`, or `NA`.

- `polygon_source`: Upstream geometry source identifier (e.g.,
  `"gadm-4.1-adm0"`, `"cshapes-2.0"`, `"constructed"`, `"none"`).

- `polygon_feature_id`: Feature identifier inside `polygon_source`, or
  `NA` when no polygon is assigned.

- `polygon_status`: Polygon status in `whep-polities` (`"assigned"`,
  `"proxy"`, `"estimate"`, `"polygon_vintage_drift"`, or
  `"unassigned"`).

- `polygon_feature_year`, `polygon_feature_date`: The vintage of the
  source feature the polygon was taken from. `polygon_feature_date`
  arrived with the \#835 upstream re-sync and is populated on rows where
  upstream recorded a day rather than only a year.

- `polygon_area_km2`, `computed_polygon_area_km2`: Deterministic WGS84
  ellipsoidal geodesic area of the shipped geometry in square kilometres
  rounded to 0.01 (`whep-polities` schema v3); `polygon_area_km2` is
  character as exported from the upstream CSV and
  `computed_polygon_area_km2` is its numeric (`double`) mirror from the
  GeoPackage. Both are `NA` when `has_geometry` is `FALSE`.

- `predecessor`, `successor`: Semicolon-separated `polity_code` values
  of preceding and succeeding polities at territorial transitions, or
  `NA` when none is recorded.

- `polygon_area_source`: `"geodesic_wgs84"` on every row with polygonal
  geometry (`has_geometry` is `TRUE`), and `NA` on rows without geometry
  (`whep-polities` schema v3).

- `stated_area_km2`: Independent published or source-stated territory
  area in square kilometres (character), kept separate from
  `polygon_area_km2`, or `NA` when none is recorded.

- `has_geometry`: Logical flag indicating whether the geometry is
  non-empty.

- `geom`: Multipolygon geometry.

## Source

`~/whep-polities/data/final/polities_database.gpkg`.
