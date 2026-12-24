# Harmonize country and region labels to WHEP polity codes

Harmonize raw country, region, ISO3, or polity labels in a table to
canonical WHEP `polity_code` strings (Policy 11). Matching is strictly
deterministic – case-, accent-, and punctuation-insensitive against
[polities](https://eduaguilera.github.io/whep/reference/polities.md) and
[polity_label_aliases](https://eduaguilera.github.io/whep/reference/polity_label_aliases.md)
via
[`resolve_polity_label()`](https://eduaguilera.github.io/whep/reference/resolve_polity_label.md)
– with zero fuzzy matching (`agrep` / edit-distance guessing is never
used).

Known non-territory aggregates (continents, `"World"`, `"Annex I"`,
`"ANTARCTIC FISHERIES"`, international bunkers, and blank/`NA` labels)
are handled through an explicit, caller-extensible drop-list
([`polity_aggregate_drop_list()`](https://eduaguilera.github.io/whep/reference/polity_aggregate_drop_list.md))
with logged drop counts and a structured drop-log attribute (and
optional CSV file), never silently mapped onto a country. Non-aggregate
labels that fail to resolve hit the hard `unmatched` gate (`"abort"` by
default).

## Usage

``` r
harmonize_polity_keys(
  data,
  label_col = "area",
  year_col = "year",
  polity_col = "polity_code",
  source = NULL,
  unmatched = c("abort", "warn", "keep"),
  aggregates = c("drop", "flag"),
  reference_year = NULL,
  aliases = NULL,
  drop_aggregates = polity_aggregate_drop_list(),
  drop_log_path = NULL
)
```

## Arguments

- data:

  A data frame containing raw country or region labels.

- label_col:

  Unquoted or character column name in `data` holding the raw territory
  labels. Defaults to `"area"`.

- year_col:

  Unquoted or character column name in `data` holding integer years for
  year-aware resolution, or `NULL` for yearless resolution. If left at
  the default `"year"` and `data` has no `"year"` column, yearless
  resolution is used; an explicitly named missing column aborts.

- polity_col:

  Character string naming the output canonical polity-code column.
  Defaults to `"polity_code"`.

- source:

  Optional source slug (length 1 or `nrow(data)`) forwarded to
  [`resolve_polity_label()`](https://eduaguilera.github.io/whep/reference/resolve_polity_label.md)
  for source-scoped aliases in
  [polity_label_aliases](https://eduaguilera.github.io/whep/reference/polity_label_aliases.md).

- unmatched:

  Hard schema gate for non-aggregate labels that do not resolve. One of
  `"abort"` (default, raising condition class
  `whep_error_unmatched_polity` listing every offending raw label),
  `"warn"` (raising `whep_warn_unmatched_polity` and retaining
  `NA_character_`), or `"keep"` (retaining `NA_character_` quietly).

- aggregates:

  How to handle rows matching `drop_aggregates`: `"drop"` (default)
  removes them and logs the dropped count with class
  `whep_inform_polity_drops`; `"flag"` retains all rows with
  `NA_character_` in `polity_col` and attaches `harmonize_status` and
  `drop_reason` columns.

- reference_year:

  Optional single integer year used when resolving a yearless table
  (`year_col = NULL` or no `"year"` column in `data`). Cannot be
  combined with a present `year_col`.

- aliases:

  Optional caller-supplied aliases extending
  [polity_label_aliases](https://eduaguilera.github.io/whep/reference/polity_label_aliases.md).
  Either a named character vector mapping raw labels to WHEP
  `polity_code` values (`c("Soviet Union" = "F228-1945-1991")`) or a
  data frame with columns `source_label` and `polity_code` (plus
  optional `source`, `year_start`, `year_end`).

- drop_aggregates:

  Explicit non-territory / aggregate drop-list. Accepts a data frame
  with `label` (and optional `reason`, `source`) such as
  [`polity_aggregate_drop_list()`](https://eduaguilera.github.io/whep/reference/polity_aggregate_drop_list.md),
  a character vector (named `c("Label" = "reason")` or unnamed), or
  `NULL` to disable aggregate dropping.

- drop_log_path:

  Optional file path where the run's drop-log summary (`raw_label`,
  `norm_label`, `reason`, `source`, `n_rows`) is written as CSV.

## Value

A tibble with `polity_col` attached (and `harmonize_status` /
`drop_reason` when `aggregates = "flag"`). The attribute
`"polity_drop_log"` holds a tibble summarising every dropped or flagged
aggregate label and its row count.

## Details

Resolution proceeds in strict deterministic order for each row:

1.  **Blank or missing labels** (`NA`, `""`, or
    punctuation/whitespace-only strings): classified as `"aggregate"`
    (`"missing_or_blank"`) when the active `drop_aggregates` table
    includes a blank/`NA` rule; otherwise left unmatched.

2.  **Caller-supplied `aliases`**: checked first (normalised with the
    same Latin-ASCII key as
    [`resolve_polity_label()`](https://eduaguilera.github.io/whep/reference/resolve_polity_label.md)),
    respecting optional `source`, `year_start`, and `year_end` columns.
    Every target code is validated against
    [polities](https://eduaguilera.github.io/whep/reference/polities.md)
    at the boundary.

3.  **Explicit `drop_aggregates`**: matched on the normalised label key
    and either dropped (`aggregates = "drop"`) or kept with `NA` polity
    code and provenance columns (`aggregates = "flag"`). Aggregate
    labels never enter country resolution.

4.  **Canonical live `polity_code`**: inputs already carrying a live
    code from
    [polities](https://eduaguilera.github.io/whep/reference/polities.md)
    (e.g. `"ESP-1800-2025"`, trimmed/uppercased) pass through
    idempotently.

5.  **Packaged WHEP registry**: delegated to
    [`resolve_polity_label()`](https://eduaguilera.github.io/whep/reference/resolve_polity_label.md)
    over
    [polity_label_aliases](https://eduaguilera.github.io/whep/reference/polity_label_aliases.md),
    [polities](https://eduaguilera.github.io/whep/reference/polities.md),
    and
    [polity_containment](https://eduaguilera.github.io/whep/reference/polity_containment.md),
    preserving year-aware period disambiguation, source scoping,
    dead-polity filtering, and the exactly-one-candidate ambiguity
    guard.

When `year_col` is present in `data`, each row resolves in its own year.
When no year column is available (or `year_col = NULL`), pass an
explicit `reference_year` to resolve multi-period polities against that
year; with `reference_year = NULL`, only unambiguous single-period
polities and canonical polity codes resolve so a historical boundary is
never silently collapsed onto the present day.

Every non-`NA` output code is verified with
[`validate_polity_keys()`](https://eduaguilera.github.io/whep/reference/validate_polity_keys.md)
before returning.

## See also

[`polity_aggregate_drop_list()`](https://eduaguilera.github.io/whep/reference/polity_aggregate_drop_list.md),
[`validate_polity_keys()`](https://eduaguilera.github.io/whep/reference/validate_polity_keys.md),
[`resolve_polity_label()`](https://eduaguilera.github.io/whep/reference/resolve_polity_label.md),
[`add_polity_code()`](https://eduaguilera.github.io/whep/reference/add_polity_code.md).

## Examples

``` r
raw <- tibble::tibble(
  country = c(
    "AFGHANISTAN",
    "Cote d'Ivoire",
    "USA",
    "USSR",
    "Africa",
    "ANTARCTIC FISHERIES"
  ),
  year = c(2000L, 2000L, 2000L, 1980L, 2000L, 2000L),
  value = seq_len(6)
)

clean <- harmonize_polity_keys(raw, label_col = "country")
#> ℹ Dropped 2 aggregate/non-territory rows across 2 labels: Africa [1], ANTARCTIC
#>   FISHERIES [1].
clean
#> # A tibble: 4 × 4
#>   country        year value polity_code   
#>   <chr>         <int> <int> <chr>         
#> 1 AFGHANISTAN    2000     1 AFG-1919-2025 
#> 2 Cote d'Ivoire  2000     2 CIV-1960-2025 
#> 3 USA            2000     3 USA-1959-2025 
#> 4 USSR           1980     4 F228-1945-1991
attr(clean, "polity_drop_log")
#> # A tibble: 2 × 5
#>   raw_label           norm_label          reason                 source   n_rows
#>   <chr>               <chr>               <chr>                  <chr>     <int>
#> 1 Africa              africa              continent              whep_de…      1
#> 2 ANTARCTIC FISHERIES antarctic fisheries bunker_non_territorial whep_de…      1

# Keep aggregates inline with explicit status and drop reasons:
harmonize_polity_keys(raw, label_col = "country", aggregates = "flag")
#> # A tibble: 6 × 6
#>   country              year value polity_code    harmonize_status drop_reason   
#>   <chr>               <int> <int> <chr>          <chr>            <chr>         
#> 1 AFGHANISTAN          2000     1 AFG-1919-2025  resolved         NA            
#> 2 Cote d'Ivoire        2000     2 CIV-1960-2025  resolved         NA            
#> 3 USA                  2000     3 USA-1959-2025  resolved         NA            
#> 4 USSR                 1980     4 F228-1945-1991 resolved         NA            
#> 5 Africa               2000     5 NA             aggregate        continent     
#> 6 ANTARCTIC FISHERIES  2000     6 NA             aggregate        bunker_non_te…
```
