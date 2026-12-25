# FAOSTAT/FABIO area-to-polity crosswalk

Year-aware bridge from numeric reporting `area_code` values used by
FAOSTAT/FABIO-derived WHEP data to periodized WHEP `polity_code` values.

## Usage

``` r
polity_area_crosswalk
```

## Format

A tibble with one row per area-code/polity-period mapping. Columns:

- `area_code`: Numeric FAOSTAT/FABIO reporting area code.

- `area_name`: Reporting area name.

- `area_iso3c`: Reporting-area ISO3-like code where available.

- `legacy_polity_prefix`, `legacy_polity_name`: The ISO3-like stem
  (`"ARM"`, `"ROCE"`, `"REUR"`) and legacy label this package vendors
  from `regions_full.csv`, kept for older callers and used at build time
  only as a *candidate prefix* for polity inference. **Neither is an
  identity**: not one stem is a
  [polities](https://eduaguilera.github.io/whep/reference/polities.md)
  `polity_code`, so a join to
  [polities](https://eduaguilera.github.io/whep/reference/polities.md)
  on it comes back empty. Read `polity_code` for the polity this row
  resolves to. Until \#711 the pair shipped as
  `reporting_polity_code`/`reporting_polity_name`, the package's own
  names for a real periodized polity (see
  [whep_polity_columns](https://eduaguilera.github.io/whep/reference/whep_polity_columns.md)),
  which is exactly the trap \#687 removed from `regions_full`.

- `cbs`: Logical flag indicating whether the area is a FAOSTAT Commodity
  Balance Sheet reporter (`NA` for non-reporting rows).

- `fabio_code`: Integer FABIO region code (`area_code` for standalone
  FABIO reporters, `999` for Rest of World, `206` for Sudan former,
  `238` for Ethiopia PDR, or `NA`), retained strictly for Boundary-2
  FABIO export projection.

- `region`: General world-region label from `regions_full.csv` (e.g.,
  `"OECD Europe"`, `"South Asia"`, `"Former USSR"`), or `NA`.

- `polity_area_code`: Numeric area code, permanently equal to
  `area_code` for every reporting area (Policies 2 & 4, whep#680).
  `fabio_code` is retained strictly for Boundary-2 FABIO export
  projection.

- `polity_code`, `polity_name`: Matched WHEP polity, or `NA` for
  statistical composites that are not real polities.

- `polity_start_year`, `polity_end_year`: Validity interval for the
  matched polity, on the same convention as
  [polities](https://eduaguilera.github.io/whep/reference/polities.md):
  `polity_end_year` is exclusive at a succession, so the period covers
  `polity_start_year:(polity_end_year - 1)`, and inclusive at the open
  end, so an interval nothing succeeds covers its own terminal year.
  [`add_polity_code()`](https://eduaguilera.github.io/whep/reference/add_polity_code.md)
  resolves a year on that reading, widened further to the inclusive
  `map_year_end` below where the upstream map declares a reported year
  past the territorial span.

- `polity_type`, `iso3_code`, `cow_code`, `continent`, `wiki_status`,
  `polygon_status`, `has_geometry`: Matched-polity attributes carried
  from
  [polities](https://eduaguilera.github.io/whep/reference/polities.md)
  (`NA` when `polity_code` is `NA`).

- `mapping_source`: How the area-to-polity decision was reached.
  `"upstream_map"` for the published `whep-polities` FAOSTAT area map,
  which is the authority for all FAOSTAT reporting areas; and
  `"prefix_fallback"` only for statistical buckets (`901-906`, `999`),
  unmapped placeholders, and non-reporting territories (`area_code` is
  `NA`) absent from the upstream map. Pre-1961 periods of mapped areas
  are never inferred by ISO3 prefix.

- `map_year_start`, `map_year_end`: Inclusive reporting years the
  upstream map assigns to this area-polity pair, `NA` unless
  `mapping_source` is `"upstream_map"`.

- `map_match_route`: Upstream's record of how it decided the row
  (`"iso-equal"`, `"registry"`, `"manual-route"`, `"manual-replace"`,
  `"manual-territory"`), `NA` unless `mapping_source` is
  `"upstream_map"`.

- `mapping_status`: Whether a polity was found, **not** how much to
  trust it. `"matched"` when a live polity resolved; `"manual"` when the
  decision was curated by hand, either by upstream (a `manual-*`
  `map_match_route`) or by this package's own area-prefix overrides;
  `"unmapped"` when no real polity is available (FAOSTAT area 351
  "China" and uninhabited/adjustment codes); and
  `"not_a_reporting_area"` for a territory that carries no FAOSTAT/FABIO
  area at all, which has `NA` in both `area_code` and `polity_area_code`
  and so can never be joined to reported data.

- `mapping_note`: Explanation for manual, unmapped and non-reporting
  rows.

## Source

Derived from
[polities](https://eduaguilera.github.io/whep/reference/polities.md),
`~/whep-polities/data/final/faostat_area_polity_map.csv` and
`inst/extdata/harmonization/regions_full.csv`.

## Keying on `(area_code, year)` is keying on the polity

This is a **contract**, asserted by the test suite over the full
reporting era: every `(area_code, year)` that resolves at all resolves
to exactly **one** `polity_code`, and every reporting area keeps its own
code (`polity_area_code == area_code`, Policy 2).

## Confidence is the pair, not `mapping_status` alone

`"matched"` covers curated hits in upstream's published FAOSTAT map as
well as prefix-inferred periods outside the map's spans.
**`mapping_source` is the column that separates them**, and it is
non-`NA` on every row:

    dplyr::count(polity_area_crosswalk, mapping_status, mapping_source)

Curated rows are `mapping_source == "upstream_map"`; synthetic buckets
and non-reporting territories absent from the upstream map carry
`"prefix_fallback"`. No reporting area covered by the upstream map
carries a prefix-inferred row.

## The row space is reporting areas, not polities

This table is **not an index of
[polities](https://eduaguilera.github.io/whep/reference/polities.md)**:
the builder starts from the reporting areas of `regions_full.csv` and
asks which polity each one names. Polities that never had a FAOSTAT
reporting area are reached via
[`resolve_polity_label()`](https://eduaguilera.github.io/whep/reference/resolve_polity_label.md)
over
[polity_label_aliases](https://eduaguilera.github.io/whep/reference/polity_label_aliases.md).
