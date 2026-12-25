# Consolidate a multi-source panel to one winning row per cell.

Reduce a long panel in which several sources report the same (`.by`,
`time_col`) cell to a single winning row per cell, chosen by an explicit
source-priority ranking with measure-aware demotion, a coverage
tie-break, an optional quality tie-break, and a continuity override. It
is the general form of the priority-based deduplication used to build
the long-term historical energy panel.

## Usage

``` r
consolidate_sources(
  data,
  value_col,
  source_col,
  priority = NULL,
  .by = NULL,
  time_col = year,
  drop_at = 100L,
  measure = NULL,
  tie_break = NULL,
  continuity_override = TRUE,
  verbose = TRUE,
  priority_scope = c("specific", "source"),
  mode = c("priority", "precision"),
  reliability = NULL,
  conflict_z = 3,
  include_uncertainty = FALSE,
  source_correlation = NULL
)
```

## Arguments

- data:

  A tibble with one row per source per (`.by`, `time_col`) cell.

- value_col:

  Unquoted name of the value column. Coverage counts the cells where
  this column is non-missing, or only those where it is strictly
  positive when `tie_break$coverage` is `"positive"`.

- source_col:

  Unquoted name of the source-label column.

- priority:

  Source-to-rank map, as a named integer vector
  (`c(OWID = 1L, Malanima = 4L)`), a two-column data frame (source,
  rank), or a scoped table: a data frame with the source column named as
  `source_col`, a `rank` column, and any number of further columns
  present in `data` that scope the entry (`NA` matches any value). Lower
  rank wins. A row takes the rank of the most specific entry it matches;
  sources absent here take the fallback rank `drop_at - 1L`. A data
  frame with more than two columns must name them: which column carries
  the rank cannot be guessed, and guessing wrong would publish another
  source's number. Required when `mode = "priority"`; optional (`NULL`
  default) when `mode = "precision"`, where it applies hard-drop
  filtering (`drop_at`) and tie-breaks representative metadata columns.

- .by:

  Character vector of grouping columns that, with `time_col`, key a cell
  (for example `c("region", "category")`). `NULL` (default) keys cells
  by `time_col` alone.

- time_col:

  Unquoted name of the time column. Default: `year`. Must be numeric;
  the continuity override treats a difference of one as adjacent.

- drop_at:

  Integer rank at or above which a source is dropped before
  consolidation. Default: `100L`.

- measure:

  Optional named list of measure-demotion options:

  - `basis`: data frame flagging measure-mismatched rows. It must
    contain the source column and may add further key columns present in
    `data` (for example a category column) to scope the flag; a data row
    is flagged when it matches any `basis` row on all its columns.
    Default: `NULL` (no demotion).

  - `penalty`: integer added to the effective rank of a flagged,
    non-exempt row. Default: `1000L` (larger than any sensible base
    rank, so a flagged source falls below every unflagged one while
    flagged sources keep their relative order).

  - `exempt`: one-sided formula selecting rows the penalty never applies
    to, such as `~ region == "WLD"`, evaluated on the rows that survive
    the hard drop. Default: `NULL`.

- tie_break:

  Optional named list of options breaking equal-rank ties:

  - `coverage`: break ties by broader within-series coverage. `TRUE`
    (default), or equivalently `"nonmissing"`, counts the cells where
    `value_col` is non-missing; `"positive"` counts only the cells where
    it is strictly positive (`value_col` must then be numeric); `FALSE`
    disables the coverage tie-break.

  - `coverage_by`: character vector of `.by` columns at which coverage
    is counted, overriding the default of the full `.by` group. It must
    be a subset of `.by` – coverage may be counted at a coarser grain
    than the cell, never at a different one – and `character(0)` counts
    a source's coverage across the whole panel. Counting coverage one
    level coarser than the cell lets a source with broad category-level
    coverage win a tie in a subcategory where it is thin. Default:
    `NULL` (the `.by` grain).

  - `quality_col`: string naming a quality column used as a tie-break
    after coverage. Default: `NULL`.

  - `quality_levels`: character vector ordering `quality_col` values
    best first (unlisted values rank last). Required when `quality_col`
    is set.

  - `quality_variants`: logical. When `TRUE`, a source contributing
    several `quality_col` variants of one cell keeps its best-ranked
    variant instead of aborting; rows sharing source, cell and quality
    level still abort, as do variants whose best rank is not unique.
    Requires `quality_col`. Default: `FALSE`.

- continuity_override:

  Revert isolated single-period winner flips. `TRUE` (default) or
  `FALSE`, or a named list of options, which also turns the override on:

  - `adjacency`: one of `"step"` (default) or `"within"`. `"step"` flags
    a flip only when both flanking periods sit exactly one time step
    away; `"within"` accepts at most one step, flagging flips in a
    series whose spacing is finer or irregular.

  - `exempt`: one-sided formula selecting winning rows the isolation
    flag never applies to, such as `~ source == "Smil_2017"`, evaluated
    on the winners. Use it for a source whose observations are
    deliberately sparse, which would otherwise lose every anchor to the
    override. Default: `NULL`.

- verbose:

  Logical. Report the drop count, how many rows took a scope-specific
  priority rank, any resolved quality variants, name-order ties,
  continuity reversions, and inter-source pooling conflicts. Default:
  `TRUE`.

- priority_scope:

  One of `"specific"` (default) or `"source"`, selecting how a scoped
  `priority` table is read. `"specific"` honours the scope keys, so a
  source can outrank its usual tier in one category only. `"source"`
  drops every scoped entry and ranks by source alone, reproducing what
  the table expressed before scoping existed; it is the sensitivity run
  that says what the scope is worth. No effect on an unscoped
  `priority`.

- mode:

  Consolidation mode: `"priority"` (default) selects a single winning
  source row per cell by rank and tie-breaks; `"precision"` pools
  multiple finite sources per cell via
  [`pool_sources_precision()`](https://eduaguilera.github.io/whep/reference/pool_sources_precision.md)
  using inverse-variance weights on the log scale and records
  `method_consolidation = "precision"`.

- reliability:

  Optional observation reliability specification used when
  `mode = "precision"` or `include_uncertainty = TRUE`. May be `NULL`
  (default, using an `obs_sd_log` column in `data` if present, else
  [`default_flag_reliability()`](https://eduaguilera.github.io/whep/reference/default_flag_reliability.md)
  matched against `fao_flag`, `flag`, or `tie_break$quality_col`, else
  equal observation SD `0.20`), a data frame containing `obs_sd_log`
  keyed by `flag` and/or `source_col`, or a named numeric vector mapping
  source labels to positive log-scale observation SDs.

- conflict_z:

  Positive numeric z-score threshold flagging inter-source disagreement
  (`|z| > conflict_z`) during precision pooling or uncertainty
  reporting. Default: `3`.

- include_uncertainty:

  Logical. When `TRUE`, attach `value_sd_log` (log-scale pooled or
  winning observation SD) and `conflict_flag` (logical indicator of
  inter-source disagreement exceeding `conflict_z`). Default: `FALSE`.

- source_correlation:

  Optional pairwise error correlation specification passed to
  [`pool_sources_precision()`](https://eduaguilera.github.io/whep/reference/pool_sources_precision.md)
  when `mode = "precision"` (and for conflict evaluation when
  `include_uncertainty = TRUE`): `NULL` (default, independent
  `rho = 0`), a data frame or tibble with columns `source_a`,
  `source_b`, and `rho` (such as
  [`default_source_correlations()`](https://eduaguilera.github.io/whep/reference/default_source_correlations.md)),
  or a list of `(source_a, source_b, rho)` entries. Every `rho` must lie
  in `[0, 0.99]` and imply a positive-definite correlation matrix.

## Value

A tibble with one consolidated row per (`.by`, `time_col`) cell, the
original columns of `data`, and added provenance columns: `n_sources`
(distinct sources contesting the cell after hard drop under
`"priority"`, or finite observations pooled under `"precision"`),
`source_rank` (the winner's or highest-precision representative's base
priority rank, or `NA` when `priority` is `NULL`), `effective_rank`
(base rank plus any measure penalty applied), `measure_demoted` (whether
the consolidated cell used a measure-demoted source), and
`method_source`, naming the stage that decided the cell:
`"sole_source"`, `"nonmissing"`, `"priority"`, `"priority_scoped"`,
`"coverage"`, `"quality"`, `"name_order"`, or `"continuity"` under
`mode = "priority"`; `"sole_source"`, `"nonmissing"`,
`"precision_pooled"`, `"precision_conflict"`, or `"all_missing"` under
`mode = "precision"`. Under `mode = "precision"`, `method_consolidation`
(`"precision"`) is also attached. When `include_uncertainty = TRUE`,
`value_sd_log` and `conflict_flag` are attached. Rows are ordered by
`.by` then `time_col`.

## Details

`consolidate_sources()` supports two explicit consolidation modes
selected by `mode`:

- `mode = "priority"` (default) picks one winning row per cell across
  four stages (hard drop, measure-aware demotion, winner selection, and
  continuity override).

- `mode = "precision"` implements Policy 7 & 8 precision-weighted source
  pooling by delegating per-cell pooling to
  [`pool_sources_precision()`](https://eduaguilera.github.io/whep/reference/pool_sources_precision.md)
  on the log scale using inverse-variance weights (`1 / obs_sd_log^2`)
  from `reliability` (default
  [`default_flag_reliability()`](https://eduaguilera.github.io/whep/reference/default_flag_reliability.md)),
  flagging inter-source conflicts whenever the maximum standardized
  pairwise discrepancy exceeds `conflict_z`, and recording
  `method_consolidation = "precision"`. Passing opt-in
  `source_correlation` (for example
  [`default_source_correlations()`](https://eduaguilera.github.io/whep/reference/default_source_correlations.md))
  switches per-cell pooling to correlated generalized least squares so
  derived vintages do not double-count shared information; the default
  `NULL` assumes `rho = 0` and stays bit-for-bit identical to
  independent pooling. Single-source cells pass through their exact
  value unchanged. When `priority` is supplied, hard drop
  (`rank >= drop_at`) still removes excluded sources before pooling;
  when `measure$basis` is supplied, measure-demoted rows are excluded
  from a cell's pool whenever at least one finite measure-consistent
  observation exists (while lone demoted reporters are preserved).
  `continuity_override` and coverage tie-breaks apply only to
  `mode = "priority"`.

Under `mode = "priority"`, selection proceeds in four stages.

1.  **Hard drop.** Every row whose source ranks at or above `drop_at` is
    removed before any cell is contested, so a pinned source can never
    win even an uncontested cell. Sources absent from `priority` receive
    the documented fallback rank `drop_at - 1L`: kept in play but ranked
    below every source listed with a smaller rank. To exclude an
    unreliable source, list it at `drop_at` or above.

`priority` may also be **scoped**. A table keyed on the source plus
further columns of `data` (a category, say) pins one source's rank
inside one category while leaving its ordinary rank everywhere else,
which listing that source at a different global rank cannot do: that
would move the outcome in every other category too. A row takes the rank
of the most specific entry it matches, an `NA` scope key meaning "any
value", and two equally specific entries that disagree abort rather than
let table order decide. `priority_scope = "source"` reads the same table
with its scoped entries ignored, which is exactly what it bought before
scoping existed and is therefore the comparison that quantifies what the
scope changes.

1.  **Measure-aware demotion.** A source can report a different measure
    than the panel's target concept (production where the panel means
    consumption, generation shares where it means primary energy, a
    sector fragment where it means a category total). Rows flagged by
    `measure$basis` receive `measure$penalty` added to their effective
    rank, so a measure-mismatched source loses any cell a
    measure-consistent source also reports, yet still wins a cell it
    alone reports (a lone reporter is never demoted away). Rows matching
    `measure$exempt` keep their base rank (for example world-level
    cells, where production equals consumption).

2.  **Winner selection.** Within each (`.by`, `time_col`) cell any row
    with a real (non-missing) value outranks every `value_col`-missing
    row, so a higher-priority source's `NA` never discards a
    lower-priority source's real observation; a cell wins `NA` only when
    no source reports a real value. Among rows with a real value the
    winner is the row of lowest effective rank; ties are broken by
    broader within-series coverage (the count of cells the source
    reports across the `.by` group, or across the coarser group
    `tie_break$coverage_by` names) when `tie_break$coverage`, then by
    `tie_break$quality_col` ordered per `tie_break$quality_levels`, then
    by ascending source name (reported when `verbose`). Coverage counts
    the cells where `value_col` is non-missing, or only the strictly
    positive ones under `tie_break$coverage = "positive"`, for panels
    where an exact zero reads as "not reported" as often as "measured
    zero" and would otherwise inflate the coverage of a mostly-zero
    series.

3.  **Continuity override.** When enabled, an isolated single-period
    winner flip is reverted: if the immediately preceding and following
    periods share a different winner that also reports the middle
    period, that continuous source reclaims the middle cell, removing
    single-period teeth from otherwise smooth series. The reversion is
    skipped when the flanking source's middle-period value is itself
    missing (continuity never reinstates an `NA`) and when it would hand
    a cell won by a measure-consistent source back to a measure-demoted
    one: continuity never undoes the measure penalty, because a
    single-period source switch is cosmetic while a measure switch
    corrupts the series.

A source whose observations are deliberately sparse – a milestone grid
meant to be interpolated between – looks like a run of isolated flips
inside another source's annual run, and the override strips every one of
its anchors, collapsing the backbone to a lower-priority partial series.
`continuity_override$exempt` selects the rows the isolation flag never
applies to. `continuity_override$adjacency` states what counts as a
flanking period: `"step"` (the default) requires both neighbours to sit
exactly one time step away, so only a true single-period tooth is
reverted; `"within"` accepts at most one step, which also reverts a flip
flanked at a finer-than-unit spacing in an irregular series.

This operationalises the AFE decision *Consolidate multi-source panels
measure-consistently*
(`wiki/decisions/measure-consistent-panel-consolidation`): measure
identity is part of the dedup key's semantics, and priority alone cannot
arbitrate cells whose sources report different measures.

The input must hold at most one row per source per cell; pre-aggregate
any sub-detail rows first (by default the function aborts on duplicates
rather than sum silently). Set `tie_break$quality_variants` when a
source legitimately contributes several `tie_break$quality_col` variants
of one cell (an observed and an interpolated estimate, say): the
variants then collapse to the best-ranked one before any other stage,
and only rows sharing a source, a cell *and* a quality level still
abort.

## Examples

``` r
panel <- tibble::tribble(
  ~year, ~region, ~category, ~source, ~value,
  1900, "WLD", "Coal", "OWID", 10,
  1900, "WLD", "Coal", "Malanima", 20,
  1901, "WLD", "Coal", "Malanima", 21,
  1902, "WLD", "Coal", "Malanima", 22
)

consolidate_sources(
  panel,
  value_col = value,
  source_col = source,
  priority = c(OWID = 1L, Malanima = 4L),
  .by = c("region", "category"),
  verbose = FALSE
)
#> # A tibble: 3 × 10
#>    year region category source   value n_sources source_rank effective_rank
#>   <dbl> <chr>  <chr>    <chr>    <dbl>     <int>       <int>          <int>
#> 1  1900 WLD    Coal     OWID        10         2           1              1
#> 2  1901 WLD    Coal     Malanima    21         1           4              4
#> 3  1902 WLD    Coal     Malanima    22         1           4              4
#> # ℹ 2 more variables: measure_demoted <lgl>, method_source <chr>

# A scoped table pins Malanima above OWID for Coal alone: its rank in every
# other category stays 4, which inflating its global rank could not do.
scoped <- tibble::tribble(
  ~source, ~category, ~rank,
  "OWID", NA_character_, 1L,
  "Malanima", NA_character_, 4L,
  "Malanima", "Coal", 0L
)

consolidate_sources(
  panel,
  value_col = value,
  source_col = source,
  priority = scoped,
  .by = c("region", "category"),
  verbose = FALSE
)
#> # A tibble: 3 × 10
#>    year region category source   value n_sources source_rank effective_rank
#>   <dbl> <chr>  <chr>    <chr>    <dbl>     <int>       <int>          <int>
#> 1  1900 WLD    Coal     Malanima    20         2           0              0
#> 2  1901 WLD    Coal     Malanima    21         1           0              0
#> 3  1902 WLD    Coal     Malanima    22         1           0              0
#> # ℹ 2 more variables: measure_demoted <lgl>, method_source <chr>

# Precision-weighted pooling using FAOSTAT observation flags and uncertainty
# propagation:
flagged <- tibble::tribble(
  ~year, ~region, ~source,    ~fao_flag, ~value,
  2020,  "ESP",   "official", "A",       100,
  2020,  "ESP",   "estimate", "E",       108
)

consolidate_sources(
  flagged,
  value_col = value,
  source_col = source,
  .by = "region",
  mode = "precision",
  include_uncertainty = TRUE,
  verbose = FALSE
)
#> # A tibble: 1 × 13
#>    year region source        fao_flag value n_sources source_rank effective_rank
#>   <dbl> <chr>  <chr>         <chr>    <dbl>     <int>       <int>          <int>
#> 1  2020 ESP    estimate,off… A         100.         2          NA             NA
#> # ℹ 5 more variables: measure_demoted <lgl>, method_source <chr>,
#> #   method_consolidation <chr>, value_sd_log <dbl>, conflict_flag <lgl>
```
