#' Commodity balance sheet items
#'
#' Defines name/code correspondences for commodity balance sheet (CBS) items.
#'
#' @format
#' A tibble where each row corresponds to one CBS item.
#' It contains the following columns:
#' - `item_cbs_code`: A numeric code used to refer to the CBS item.
#' - `item_cbs_name`: A natural language name for the item.
#' - `item_type`: An ad-hoc grouping of items. This is a work in progress
#'   evolving depending on our needs, so for now it only has two possible
#'   values:
#'   - `livestock`: The CBS item represents a live animal.
#'   - `other`: Not any of the previous groups.
#' @source Inspired by [FAOSTAT data](https://www.fao.org/faostat/en/#data/FBS).
"items_cbs"

#' Primary production items
#'
#' Defines name/code correspondences for production items.
#'
#' @format
#' A tibble where each row corresponds to one production item.
#' It contains the following columns:
#' - `item_prod_code`: A numeric code used to refer to the item.
#' - `item_prod_name`: A natural language name for the item.
#' - `item_type`: An ad-hoc grouping of items. This is a work in progress
#'   evolving depending on our needs, so for now it only has two possible
#'   values:
#'   - `crop_product`: The CBS item represents a crop product.
#'   - `other`: Not any of the previous groups.
#' @source Inspired by [FAOSTAT data](https://www.fao.org/faostat/en/#data/QCL).
"items_prod"

#' Polities
#'
#' Periodized WHEP polity database imported from the `whep-polities`
#' repository.
#'
#' @format
#' An sf data frame where each row corresponds to one territorial polity over
#' a continuous time interval. Columns:
#' - `polity_code`: Stable WHEP polity identifier, usually
#'   `PREFIX-start_year-end_year`.
#' - `polity_name`: Human-readable polity name.
#' - `start_year`, `end_year`: Validity interval for the row. `start_year` is
#'   inclusive; `end_year` is **exclusive at a succession** and **inclusive at
#'   the open end**. Exclusive at a succession, so `F51-1947-1993`
#'   Czechoslovakia covers 1947-1992 and 1993 belongs to `CZE-1993-2025` and
#'   `SVK-1993-2025`, and 2014 belongs to `"RUS-2014-2025"` rather than to
#'   `"RUS-1991-2014"` (filtering `year <= end_year` returns both epochs and
#'   double-counts every boundary year). Inclusive at the open end, so 2025
#'   still belongs to `"RUS-2014-2025"`, because no later interval of that
#'   polity follows it and a uniformly exclusive read would leave the current
#'   year with no polity at all. **Openness is absence of a successor, not a
#'   comparison against the last year in the table.** 258 live polities have no
#'   successor, 246 of them end in 2025, and no live polity ending in 2025
#'   carries one, so the two readings agree on this vintage; the successor test
#'   is the one that keeps agreeing when the horizon moves. The distinction is
#'   not decoration: 256 of the 781 rows end in 2025 but only 253 are open,
#'   because three are succeeded there (`BLZ-1800-2025`, `CAN-1948-2025` and
#'   `IRQ-1921-2025`, all `retired` or `superseded`), and opening those too
#'   would count the terminal year twice.
#' - `polity_type`: Descriptive polity classification (`"national"`,
#'   `"colonial"`, `"territory"`, `"subnational"`, `"aggregate"`,
#'   `"city-territory"`, `"disputed"`). Descriptive metadata only; nesting is
#'   defined in [polity_containment].
#' - `iso3_code`, `iso3c`: ISO3 code where one exists. `iso3c` is retained as
#'   a compatibility alias.
#' - `cow_code`: Correlates of War numeric state code (character), or `NA`
#'   where none applies.
#' - `continent`: Continent label (`"Africa"`, `"Antarctica"`, `"Asia"`,
#'   `"Europe"`, `"North America"`, `"Oceania"`, `"South America"`, `"World"`),
#'   or `NA`.
#' - `wiki_status`: Upstream review state. Rows marked `"retired"` or
#'   `"superseded"` upstream are excluded from this shipped table at build time
#'   so live consumers never accidentally match dead codes; see
#'   [polity_code_renames] for mapping renamed historical codes to current
#'   codes.
#' - `last_ingest`: ISO date (`YYYY-MM-DD`) when the upstream record was last
#'   ingested into `whep-polities`, or `NA`.
#' - `polygon_source`: Upstream geometry source identifier (e.g.,
#'   `"gadm-4.1-adm0"`, `"cshapes-2.0"`, `"constructed"`, `"none"`).
#' - `polygon_feature_id`: Feature identifier inside `polygon_source`, or `NA`
#'   when no polygon is assigned.
#' - `polygon_status`: Polygon status in `whep-polities` (`"assigned"`,
#'   `"proxy"`, `"estimate"`, `"polygon_vintage_drift"`, or `"unassigned"`).
#' - `polygon_feature_year`, `polygon_feature_date`: The vintage of the source
#'   feature the polygon was taken from. `polygon_feature_date` arrived with the
#'   #835 upstream re-sync and is populated on rows where upstream recorded a
#'   day rather than only a year.
#' - `polygon_area_km2`, `computed_polygon_area_km2`: Deterministic WGS84
#'   ellipsoidal geodesic area of the shipped geometry in square kilometres
#'   rounded to 0.01 (`whep-polities` schema v3); `polygon_area_km2` is
#'   character as exported from the upstream CSV and `computed_polygon_area_km2`
#'   is its numeric (`double`) mirror from the GeoPackage. Both are `NA` when
#'   `has_geometry` is `FALSE`.
#' - `predecessor`, `successor`: Semicolon-separated `polity_code` values of
#'   preceding and succeeding polities at territorial transitions, or `NA` when
#'   none is recorded.
#' - `polygon_area_source`: `"geodesic_wgs84"` on every row with polygonal
#'   geometry (`has_geometry` is `TRUE`), and `NA` on rows without geometry
#'   (`whep-polities` schema v3).
#' - `stated_area_km2`: Independent published or source-stated territory area in
#'   square kilometres (character), kept separate from `polygon_area_km2`, or
#'   `NA` when none is recorded.
#' - `has_geometry`: Logical flag indicating whether the geometry is non-empty.
#' - `geom`: Multipolygon geometry.
#' @source `~/whep-polities/data/final/polities_database.gpkg`.
"polities"

#' FAOSTAT/FABIO area-to-polity crosswalk
#'
#' Year-aware bridge from numeric reporting `area_code` values used by
#' FAOSTAT/FABIO-derived WHEP data to periodized WHEP `polity_code` values.
#'
#' @format
#' A tibble with one row per area-code/polity-period mapping. Columns:
#' - `area_code`: Numeric FAOSTAT/FABIO reporting area code.
#' - `area_name`: Reporting area name.
#' - `area_iso3c`: Reporting-area ISO3-like code where available.
#' - `legacy_polity_prefix`, `legacy_polity_name`: The ISO3-like stem (`"ARM"`,
#'   `"ROCE"`, `"REUR"`) and legacy label this package vendors from
#'   `regions_full.csv`, kept for older callers and used at build time only as a
#'   *candidate prefix* for polity inference. **Neither is an identity**: not one
#'   stem is a [polities] `polity_code`, so a join to [polities] on it comes back
#'   empty. Read `polity_code` for the polity this row resolves to. Until #711
#'   the pair shipped as `reporting_polity_code`/`reporting_polity_name`, the
#'   package's own names for a real periodized polity (see
#'   [whep_polity_columns]), which is exactly the trap #687 removed from
#'   `regions_full`.
#' - `cbs`: Logical flag indicating whether the area is a FAOSTAT Commodity
#'   Balance Sheet reporter (`NA` for non-reporting rows).
#' - `fabio_code`: Integer FABIO region code (`area_code` for standalone FABIO
#'   reporters, `999` for Rest of World, `206` for Sudan former, `238` for
#'   Ethiopia PDR, or `NA`), retained strictly for Boundary-2 FABIO export
#'   projection.
#' - `region`: General world-region label from `regions_full.csv` (e.g.,
#'   `"OECD Europe"`, `"South Asia"`, `"Former USSR"`), or `NA`.
#' - `polity_area_code`: Numeric area code, permanently equal to `area_code`
#'   for every reporting area (Policies 2 & 4, whep#680). `fabio_code` is
#'   retained strictly for Boundary-2 FABIO export projection.
#' - `polity_code`, `polity_name`: Matched WHEP polity, or `NA` for
#'   statistical composites that are not real polities.
#' - `polity_start_year`, `polity_end_year`: Validity interval for the matched
#'   polity, on the same convention as [polities]: `polity_end_year` is
#'   exclusive at a succession, so the period covers
#'   `polity_start_year:(polity_end_year - 1)`, and inclusive at the open end,
#'   so an interval nothing succeeds covers its own terminal year.
#'   [add_polity_code()] resolves a year on that reading, widened further to the
#'   inclusive `map_year_end` below where the upstream map declares a reported
#'   year past the territorial span.
#' - `polity_type`, `iso3_code`, `cow_code`, `continent`, `wiki_status`,
#'   `polygon_status`, `has_geometry`: Matched-polity attributes carried from
#'   [polities] (`NA` when `polity_code` is `NA`).
#' - `mapping_source`: How the area-to-polity decision was reached.
#'   `"upstream_map"` for the published `whep-polities` FAOSTAT area map, which
#'   is the authority for all FAOSTAT reporting areas; and `"prefix_fallback"`
#'   only for statistical buckets (`901-906`, `999`), unmapped placeholders, and
#'   non-reporting territories (`area_code` is `NA`) absent from the upstream
#'   map. Pre-1961 periods of mapped areas are never inferred by ISO3 prefix.
#' - `map_year_start`, `map_year_end`: Inclusive reporting years the upstream map
#'   assigns to this area-polity pair, `NA` unless `mapping_source` is
#'   `"upstream_map"`.
#' - `map_match_route`: Upstream's record of how it decided the row
#'   (`"iso-equal"`, `"registry"`, `"manual-route"`, `"manual-replace"`,
#'   `"manual-territory"`), `NA` unless `mapping_source` is `"upstream_map"`.
#' - `mapping_status`: Whether a polity was found, **not** how much to trust it.
#'   `"matched"` when a live polity resolved; `"manual"` when the decision was
#'   curated by hand, either by upstream (a `manual-*` `map_match_route`) or by
#'   this package's own area-prefix overrides; `"unmapped"` when no real polity
#'   is available (FAOSTAT area 351 "China" and uninhabited/adjustment codes);
#'   and `"not_a_reporting_area"` for a territory that carries no FAOSTAT/FABIO
#'   area at all, which has `NA` in both `area_code` and `polity_area_code` and
#'   so can never be joined to reported data.
#' - `mapping_note`: Explanation for manual, unmapped and non-reporting rows.
#'
#' @section Keying on `(area_code, year)` is keying on the polity:
#' This is a **contract**, asserted by the test suite over the full reporting
#' era: every `(area_code, year)` that resolves at all resolves to exactly
#' **one** `polity_code`, and every reporting area keeps its own code
#' (`polity_area_code == area_code`, Policy 2).
#'
#' @section Confidence is the pair, not `mapping_status` alone:
#' `"matched"` covers curated hits in upstream's published FAOSTAT map as well
#' as prefix-inferred periods outside the map's spans. **`mapping_source` is
#' the column that separates them**, and it is non-`NA` on every row:
#'
#' ```r
#' dplyr::count(polity_area_crosswalk, mapping_status, mapping_source)
#' ```
#'
#' Curated rows are `mapping_source == "upstream_map"`; synthetic buckets and
#' non-reporting territories absent from the upstream map carry
#' `"prefix_fallback"`. No reporting area covered by the upstream map carries a
#' prefix-inferred row.
#'
#' @section The row space is reporting areas, not polities:
#' This table is **not an index of [polities]**: the builder starts from the
#' reporting areas of `regions_full.csv` and asks which polity each one names.
#' Polities that never had a FAOSTAT reporting area are reached via
#' [resolve_polity_label()] over [polity_label_aliases].
#' @source Derived from [polities],
#'   `~/whep-polities/data/final/faostat_area_polity_map.csv` and
#'   `inst/extdata/harmonization/regions_full.csv`.
"polity_area_crosswalk"

#' Source label to polity aliases
#'
#' Published map from the country/area **labels** a source writes to periodized
#' WHEP `polity_code` values, consumed by [resolve_polity_label()]. It is the
#' label-keyed counterpart of [polity_area_crosswalk], which is keyed by numeric
#' reporting area code.
#'
#' The map is authored and gated in `whep-polities`; this package embeds a copy
#' rather than deciding label identity itself, so that a label's meaning has one
#' authority.
#'
#' @format
#' A tibble with one row per alias. Columns:
#' - `source_label`: The label exactly as the source writes it.
#' - `source`: Source slug the alias is scoped to, or `NA` when it applies to
#'   any source.
#' - `year_start`, `year_end`: Year range the alias is scoped to. A missing bound
#'   is unbounded on that side; both missing means the alias is not year-scoped.
#' - `polity_code`: The WHEP polity the label resolves to.
#' - `common_name`: Human-readable name of that polity.
#' - `confidence`: Curator's confidence in the alias.
#' - `observed_rows`: Source rows actually observed for the label, `NA` when the
#'   label is merely mappable.
#' - `disposition`: `NA` when the source observed the territory, `"back_cast"`
#'   when the years are a reconstruction onto a boundary that did not exist yet.
#'   A `"back_cast"` alias may begin before its target polity does, by design:
#'   the polity's own span still starts when the territory did.
#'   [resolve_polity_label()] drops these rules when asked `back_cast = FALSE`.
#'   All `NA` in a snapshot taken before whep-polities introduced the column.
#' - `indicator`: `NA` when the alias applies to every indicator, otherwise the
#'   one indicator it routes (`"area"`, `"production"`, `"yield"`,
#'   `"livestock_stock"` or `"landuse"`, the subnational panel's own values).
#'   whep-polities #703 added it so that a panel unit whose id names different
#'   territories for different indicators can be split; it allows the scope only
#'   on the panel's slugs. [resolve_polity_label()] applies a scoped rule only to
#'   rows passing that `indicator`. Absent from a snapshot taken before #703,
#'   which is read as all `NA`.
#'
#' The table's `label_key` attribute records how its labels were keyed
#' upstream: `"qualifiers_kept"` for a revision whose manifest states
#' `label_key_why` (a label's bracketed qualifier is part of its identity, so
#' `"british india (excl burma)"` is its own label), otherwise absent, for a
#' revision that dropped qualifiers. [resolve_polity_label()] reads labels with
#' the key the snapshot was published under.
#' @source `~/whep-polities/data/final/label_alias_map.csv`.
"polity_label_aliases"

#' Polity containment edges
#'
#' Published member-container containment edges between periodized WHEP
#' [polities]: which admin/subnational polity sits inside which container
#' polity, and for what years. This is the piece [polity_area_crosswalk] and
#' [polity_label_aliases] do not carry -- both map a *reporting area* or a
#' *label* to a polity, while this table relates polities to each other. Any
#' WHEP admin unit (a province, a prefecture, ...) is already a
#' `polity_type == "subnational"` row of [polities]; the containment edge is
#' the missing link between it and the polity it belongs to
#' (whep-polities#649, closing whep#51).
#'
#' The map is authored and gated in `whep-polities`; this package embeds a
#' copy rather than deciding containment itself, on the same grounds as
#' [polity_label_aliases] and [polity_area_crosswalk].
#'
#' @format
#' A tibble with one row per containment edge. Columns:
#' - `member_code`: `polity_code` of the contained polity.
#' - `container_code`: `polity_code` of the containing polity.
#' - `start_year`, `end_year`: Validity interval of the edge itself, on the
#'   same convention as [polities]: `start_year` is inclusive and `end_year`
#'   is exclusive at a succession (a later edge for the same member takes
#'   over from `end_year`) and inclusive at the open end (an edge nothing
#'   succeeds still covers its own terminal year). The interval belongs to
#'   the edge, not to either endpoint polity: `JPN-23-1871-2025` is one
#'   member polity spanning 1871-2025, but four separate edges route it
#'   through `JPN-1800-1895`, `JPN-1895-1945`, `JPN-1945-1952` and
#'   `JPN-1952-2025` as Japan's own periodization changes underneath it.
#' - `basis`: Free-text description of what the containment relationship
#'   represents (a historical territory, a reporting convention, ...).
#' @source `~/whep-polities/data/final/polity_containment.csv`.
"polity_containment"

#' Source label corrections scoped to one item
#'
#' Rows a source files under ANOTHER territory's label for one item, published
#' by `whep-polities`. An alias maps a label to a polity with no item
#' dimension, so it cannot say that Mitchell's pre-1910 `"south africa"` sugar
#' cane is Natal's while the other items under that label are the Cape's. Each
#' rule replaces the label before resolution; [resolve_polity_label()] applies
#' them when it is given `item`.
#'
#' A row matches a rule when `source`, `source_label` (normalised as the alias
#' map's labels are) and `item` all match and the row's year lies in
#' `[year_start, year_end]`. Rows without a year are never corrected, and rules
#' do not chain. A rule with `unit` or `indicator` set also needs the row's own
#' unit / indicator to equal it.
#'
#' @format
#' A tibble with one row per rule. It has zero rows when the shipped snapshot
#' was taken from a `whep-polities` revision that published no rules. Columns:
#' - `source`: Source slug the rule applies to.
#' - `source_label`: The label the source files the rows under.
#' - `item`: The item, exactly as the source writes it.
#' - `year_start`, `year_end`: Inclusive year range.
#' - `unit`, `indicator`: Scope of the rule. `NA` (blank upstream) means any;
#'   when set, the row's own unit / indicator must equal it. All `NA` in a
#'   snapshot taken before whep-polities introduced the columns.
#' - `correct_label`: The label to resolve instead.
#' - `polity_code`: Where `correct_label` resolves in the same upstream
#'   revision, or `"UNROUTED"` when the rows belong to no polity and
#'   [resolve_polity_label()] leaves them unassigned.
#' - `observed_rows`: Source rows the rule relabels upstream.
#' - `issue`: The `whep-polities` issue that decided the rule.
#' - `evidence`: Why the rows belong to the other territory.
#' @source `~/whep-polities/data/final/source_label_item_corrections.csv`.
"polity_label_item_corrections"

#' Polity code renames
#'
#' Published map of `whep-polities` codes renamed without any territorial
#' change (`old_code` -> `new_code`). Apply this table to translate datasets or
#' fixtures keyed on codes from an earlier `whep-polities` snapshot to the
#' current code vocabulary.
#'
#' @format
#' A tibble with one row per rename. Columns:
#' - `old_code`: Previous WHEP `polity_code`.
#' - `new_code`: Replacement WHEP `polity_code`.
#' - `renamed_on`: ISO date (`YYYY-MM-DD`) when the rename was applied.
#' - `change_ref`: Upstream branch or issue reference for the rename.
#' - `rule_applied`: Standardisation rule applied upstream (e.g. `"ISO"`).
#' - `iso3166_2`: Matching ISO 3166-2 subdivision code where applicable.
#' - `reason`: Short explanation of why the code was renamed.
#' @source `~/whep-polities/data/final/polity_code_renames.csv`.
"polity_code_renames"
