# Build origin-weighted dry-matter content for composite crop-residue feed

Computes per-`(year, polity_code, item_cbs_code)` dry-matter content
(`residue_kgdm_kgfm`, kg dry matter per kg fresh matter) for composite
Commodity Balance Sheet crop-residue items (`2105` Straw and `2106`
Other crop residues) by combining each polity's domestic recovered crop
mix with bilateral origin-weighted imports (whep#1608).

Purely domestic supply (`import == 0`) uses the polity's own crop-mix
content from `.residue_feed_kgdm()`
(`method_residue_dm = "domestic_mix"`). Imported-only supply
(`production == 0`, `import > 0`) weights donor polities' domestic
dry-matter content by bilateral trade shares
(`method_residue_dm = "import_origin_mix"`), resolving one-hop
re-exports from pure entrepot exporters without following cycles. Mixed
domestic and imported supply blends domestic and origin-weighted import
dry-matter contents by supply share
(`method_residue_dm = "mixed_origin_mix"`).

When a supply fraction cannot be resolved from domestic crop mixes or
bilateral origins (for example before FAOSTAT's bilateral trade matrix
begins in 1986, or when every bilateral exporter is itself unresolved),
`unresolved_policy` makes the handling explicit rather than silently
substituting an item-level default.

## Usage

``` r
build_origin_residue_kgdm(
  cbs,
  domestic_kgdm,
  bilateral_trade = NULL,
  item_kgdm = NULL,
  unresolved_policy = c("item_fallback", "abort", "na"),
  feed_items = c(2105L, 2106L)
)
```

## Arguments

- cbs:

  A tibble of Commodity Balance Sheet rows carrying `year`,
  `item_cbs_code`, `production`, `import`, and a territorial key
  (`polity_code`, `reporting_polity_code`, or legacy `area_code`). An
  optional `feed` column restricts resolution to positive-feed rows and
  populates `feed_fm_t` and `feed_dm_t` for mass-conservation checks.

- domestic_kgdm:

  A tibble of domestic residue dry-matter contents (as produced by
  `.residue_feed_kgdm()`) with unique keys
  `(year, polity_code, item_cbs_code)` (or Boundary-1 resolvable
  territorial key) and `residue_kgdm_kgfm` in `(0, 1]`.

- bilateral_trade:

  Optional tibble of bilateral residue trade flows in fresh tonnes, or
  `NULL` (default) when no bilateral flows are available. Accepts either
  directed edges (`year`, `item_cbs_code`, `exporter_polity_code` or
  `from_polity_code`, `importer_polity_code` or `to_polity_code`,
  `value`) or the `bilateral_trade` pin schema (`year`, `item_cbs_code`,
  `reporting_polity_code`, `partner_polity_code`, `element`, `value`,
  and optional `unit`), which is deduplicated with export preference.
  Joins strictly on `polity_code`, never on names.

- item_kgdm:

  Optional tibble (`item_cbs_code`, `product_kgdm_kgfm`) giving
  item-level fallback coefficients used only under
  `unresolved_policy = "item_fallback"`. When `NULL` (default), derived
  from
  [items_full](https://eduaguilera.github.io/whep/reference/items_full.md)
  and
  [biomass_coefs](https://eduaguilera.github.io/whep/reference/biomass_coefs.md)
  (`0.876` for Straw `2105`, `0.900` for Other crop residues `2106`).

- unresolved_policy:

  How to handle rows with an unresolved domestic or imported origin
  fraction:

  - `"item_fallback"` (default): substitute the item-level coefficient
    from `item_kgdm` for the unresolved supply fraction, emit a classed
    warning (`whep_unresolved_residue_dm_fallback`), and stamp
    `method_residue_dm = "item_fallback"`.

  - `"abort"`: abort loudly with class `whep_unresolved_residue_dm`
    naming the affected `(polity_code, year, item_cbs_code)` rows.

  - `"na"`: keep `residue_kgdm_kgfm = NA_real_` and stamp
    `method_residue_dm = "unresolved_na"`.

- feed_items:

  Integer vector of composite residue `item_cbs_code` values to resolve.
  Defaults to `c(2105L, 2106L)` (Straw and Other crop residues).

## Value

A tibble with one row per resolved or unresolved residue row and
columns:

- `year`, `polity_code`, `item_cbs_code`: Year-aware territorial and
  item keys.

- `residue_kgdm_kgfm`: Effective dry-matter content (kg DM / kg FM),
  strictly in `(0, 1]` on every resolved row and `NA_real_` under
  `unresolved_policy = "na"`.

- `method_residue_dm`: Provenance label: `"domestic_mix"`,
  `"import_origin_mix"`, `"mixed_origin_mix"`, `"item_fallback"`, or
  `"unresolved_na"`.

- `domestic_share`, `import_share`: Supply shares of domestic production
  and imports (`domestic_share + import_share == 1` whenever
  `production + import > 0`).

- `domestic_kgdm_kgfm`, `import_kgdm_kgfm`: Component dry-matter
  contents before blending (`NA_real_` where absent).

- `bilateral_import_t`, `bilateral_direct_t`, `bilateral_reexport_t`,
  `bilateral_resolved_share`: Bilateral fresh-matter volume traced from
  direct producers, one-hop re-exporters, and the resolved fraction.

- `feed_fm_t`, `feed_dm_t`: Fresh and dry feed mass when `cbs` supplies
  `feed` (`feed_dm_t == feed_fm_t * residue_kgdm_kgfm`), or `NA_real_`
  otherwise.

## Examples

``` r
cbs <- tibble::tribble(
  ~year, ~polity_code,    ~item_cbs_code, ~production, ~import, ~feed,
  2015L, "FRA-1800-2025", 2105L,          10000,       0,       2000,
  2015L, "SGP-1965-2025", 2105L,          0,           500,     300,
  2015L, "BHR-1800-2025", 2105L,          100,         900,     400
)
domestic_kgdm <- tibble::tribble(
  ~year, ~polity_code,    ~item_cbs_code, ~residue_kgdm_kgfm,
  2015L, "FRA-1800-2025", 2105L,          0.870,
  2015L, "BHR-1800-2025", 2105L,          0.900
)
bilateral <- tibble::tribble(
  ~year, ~item_cbs_code, ~from_polity_code, ~to_polity_code, ~value,
  2015L, 2105L,          "FRA-1800-2025",   "SGP-1965-2025", 500,
  2015L, 2105L,          "FRA-1800-2025",   "BHR-1800-2025", 900
)
build_origin_residue_kgdm(cbs, domestic_kgdm, bilateral_trade = bilateral)
#> # A tibble: 3 × 15
#>    year polity_code   item_cbs_code residue_kgdm_kgfm method_residue_dm
#>   <int> <chr>                 <int>             <dbl> <chr>            
#> 1  2015 FRA-1800-2025          2105             0.87  domestic_mix     
#> 2  2015 SGP-1965-2025          2105             0.87  import_origin_mix
#> 3  2015 BHR-1800-2025          2105             0.873 mixed_origin_mix 
#> # ℹ 10 more variables: domestic_share <dbl>, import_share <dbl>,
#> #   domestic_kgdm_kgfm <dbl>, import_kgdm_kgfm <dbl>, bilateral_import_t <dbl>,
#> #   bilateral_direct_t <dbl>, bilateral_reexport_t <dbl>,
#> #   bilateral_resolved_share <dbl>, feed_fm_t <dbl>, feed_dm_t <dbl>
```
