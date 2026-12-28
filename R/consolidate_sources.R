#' Consolidate a multi-source panel to one winning row per cell.
#'
#' @description
#'   Reduce a long panel in which several sources report the same
#'   (`.by`, `time_col`) cell to a single winning row per cell, chosen by an
#'   explicit source-priority ranking with measure-aware demotion, a coverage
#'   tie-break, an optional quality tie-break, and a continuity override. It is
#'   the general form of the priority-based deduplication used to build the
#'   long-term historical energy panel.
#'
#' @details
#'   `consolidate_sources()` supports two explicit consolidation modes selected
#'   by `mode`:
#'
#'   - `mode = "priority"` (default) picks one winning row per cell across four
#'     stages (hard drop, measure-aware demotion, winner selection, and
#'     continuity override).
#'   - `mode = "precision"` implements Policy 7 & 8 precision-weighted source
#'     pooling by delegating per-cell pooling to [pool_sources_precision()] on
#'     the log scale using inverse-variance weights (`1 / obs_sd_log^2`) from
#'     `reliability` (default [default_flag_reliability()]), flagging
#'     inter-source conflicts whenever the maximum standardized pairwise
#'     discrepancy exceeds `conflict_z`, and recording
#'     `method_consolidation = "precision"`. Passing opt-in
#'     `source_correlation` (for example [default_source_correlations()])
#'     switches per-cell pooling to correlated generalized least squares so
#'     derived vintages do not double-count shared information; the default
#'     `NULL` assumes `rho = 0` and stays bit-for-bit identical to independent
#'     pooling. Single-source cells pass through
#'     their exact value unchanged. When `priority` is supplied, hard drop
#'     (`rank >= drop_at`) still removes excluded sources before pooling; when
#'     `measure$basis` is supplied, measure-demoted rows are excluded from a
#'     cell's pool whenever at least one finite measure-consistent observation
#'     exists (while lone demoted reporters are preserved).
#'     `continuity_override` and coverage tie-breaks apply only to
#'     `mode = "priority"`.
#'
#'   Under `mode = "priority"`, selection proceeds in four stages.
#'
#'   1. **Hard drop.** Every row whose source ranks at or above `drop_at` is
#'   removed before any cell is contested, so a pinned source can never win even
#'   an uncontested cell. Sources absent from `priority` receive the documented
#'   fallback rank `drop_at - 1L`: kept in play but ranked below every source
#'   listed with a smaller rank. To exclude an unreliable source, list it at
#'   `drop_at` or above.
#'
#'   `priority` may also be **scoped**. A table keyed on the source plus
#'   further columns of `data` (a category, say) pins one source's rank inside
#'   one category while leaving its ordinary rank everywhere else, which
#'   listing that source at a different global rank cannot do: that would move
#'   the outcome in every other category too. A row takes the rank of the most
#'   specific entry it matches, an `NA` scope key meaning "any value", and two
#'   equally specific entries that disagree abort rather than let table order
#'   decide. `priority_scope = "source"` reads the same table with its scoped
#'   entries ignored, which is exactly what it bought before scoping existed
#'   and is therefore the comparison that quantifies what the scope changes.
#'
#'   2. **Measure-aware demotion.** A source can report a different measure than
#'   the panel's target concept (production where the panel means consumption,
#'   generation shares where it means primary energy, a sector fragment where it
#'   means a category total). Rows flagged by `measure$basis` receive
#'   `measure$penalty` added to their effective rank, so a measure-mismatched
#'   source loses any cell a measure-consistent source also reports, yet still
#'   wins a cell it alone reports (a lone reporter is never demoted away). Rows
#'   matching `measure$exempt` keep their base rank (for example world-level
#'   cells, where production equals consumption).
#'
#'   3. **Winner selection.** Within each (`.by`, `time_col`) cell any row with
#'   a real (non-missing) value outranks every `value_col`-missing row, so a
#'   higher-priority source's `NA` never discards a lower-priority source's real
#'   observation; a cell wins `NA` only when no source reports a real value. Among
#'   rows with a real value the winner is the row of lowest effective rank; ties
#'   are broken by broader within-series coverage (the count of cells the source
#'   reports across the `.by` group, or across the coarser group
#'   `tie_break$coverage_by` names) when `tie_break$coverage`, then by
#'   `tie_break$quality_col` ordered per `tie_break$quality_levels`, then by
#'   ascending source name (reported when `verbose`). Coverage counts the cells
#'   where `value_col` is non-missing, or only the strictly positive ones under
#'   `tie_break$coverage = "positive"`, for panels where an exact zero reads as
#'   "not reported" as often as "measured zero" and would otherwise inflate the
#'   coverage of a mostly-zero series.
#'
#'   4. **Continuity override.** When enabled, an isolated single-period winner
#'   flip is reverted: if the immediately preceding and following periods share
#'   a different winner that also reports the middle period, that continuous
#'   source reclaims the middle cell, removing single-period teeth from
#'   otherwise smooth series. The reversion is skipped when the flanking source's
#'   middle-period value is itself missing (continuity never reinstates an `NA`)
#'   and when it would hand a cell won by a measure-consistent source back to a
#'   measure-demoted one: continuity never undoes the measure penalty, because a
#'   single-period source switch is cosmetic while a measure switch corrupts the
#'   series.
#'
#'   A source whose observations are deliberately sparse -- a milestone grid
#'   meant to be interpolated between -- looks like a run of isolated flips
#'   inside another source's annual run, and the override strips every one of
#'   its anchors, collapsing the backbone to a lower-priority partial series.
#'   `continuity_override$exempt` selects the rows the isolation flag never
#'   applies to. `continuity_override$adjacency` states what counts as a
#'   flanking period: `"step"` (the default) requires both neighbours to sit
#'   exactly one time step away, so only a true single-period tooth is
#'   reverted; `"within"` accepts at most one step, which also reverts a flip
#'   flanked at a finer-than-unit spacing in an irregular series.
#'
#'   This operationalises the AFE decision *Consolidate multi-source panels
#'   measure-consistently* (`wiki/decisions/measure-consistent-panel-consolidation`):
#'   measure identity is part of the dedup key's semantics, and priority alone
#'   cannot arbitrate cells whose sources report different measures.
#'
#'   The input must hold at most one row per source per cell; pre-aggregate any
#'   sub-detail rows first (by default the function aborts on duplicates rather
#'   than sum silently). Set `tie_break$quality_variants` when a source
#'   legitimately contributes several `tie_break$quality_col` variants of one
#'   cell (an observed and an interpolated estimate, say): the variants then
#'   collapse to the best-ranked one before any other stage, and only rows
#'   sharing a source, a cell *and* a quality level still abort.
#'
#' @param data A tibble with one row per source per (`.by`, `time_col`) cell.
#' @param value_col Unquoted name of the value column. Coverage counts the cells
#'   where this column is non-missing, or only those where it is strictly
#'   positive when `tie_break$coverage` is `"positive"`.
#' @param source_col Unquoted name of the source-label column.
#' @param priority Source-to-rank map, as a named integer vector
#'   (`c(OWID = 1L, Malanima = 4L)`), a two-column data frame (source, rank),
#'   or a scoped table: a data frame with the source column named as
#'   `source_col`, a `rank` column, and any number of further columns present
#'   in `data` that scope the entry (`NA` matches any value). Lower rank wins.
#'   A row takes the rank of the most specific entry it matches; sources absent
#'   here take the fallback rank `drop_at - 1L`. A data frame with more than
#'   two columns must name them: which column carries the rank cannot be
#'   guessed, and guessing wrong would publish another source's number.
#'   Required when `mode = "priority"`; optional (`NULL` default) when
#'   `mode = "precision"`, where it applies hard-drop filtering (`drop_at`) and
#'   tie-breaks representative metadata columns.
#' @param priority_scope One of `"specific"` (default) or `"source"`, selecting
#'   how a scoped `priority` table is read. `"specific"` honours the scope
#'   keys, so a source can outrank its usual tier in one category only.
#'   `"source"` drops every scoped entry and ranks by source alone, reproducing
#'   what the table expressed before scoping existed; it is the sensitivity
#'   run that says what the scope is worth. No effect on an unscoped
#'   `priority`.
#' @param .by Character vector of grouping columns that, with `time_col`, key a
#'   cell (for example `c("region", "category")`). `NULL` (default) keys cells
#'   by `time_col` alone.
#' @param time_col Unquoted name of the time column. Default: `year`. Must be
#'   numeric; the continuity override treats a difference of one as adjacent.
#' @param drop_at Integer rank at or above which a source is dropped before
#'   consolidation. Default: `100L`.
#' @param measure Optional named list of measure-demotion options:
#'   * `basis`: data frame flagging measure-mismatched rows. It must contain
#'     the source column and may add further key columns present in `data`
#'     (for example a category column) to scope the flag; a data row is
#'     flagged when it matches any `basis` row on all its columns. Default:
#'     `NULL` (no demotion).
#'   * `penalty`: integer added to the effective rank of a flagged,
#'     non-exempt row. Default: `1000L` (larger than any sensible base rank,
#'     so a flagged source falls below every unflagged one while flagged
#'     sources keep their relative order).
#'   * `exempt`: one-sided formula selecting rows the penalty never applies
#'     to, such as `~ region == "WLD"`, evaluated on the rows that survive
#'     the hard drop. Default: `NULL`.
#' @param tie_break Optional named list of options breaking equal-rank ties:
#'   * `coverage`: break ties by broader within-series coverage. `TRUE`
#'     (default), or equivalently `"nonmissing"`, counts the cells where
#'     `value_col` is non-missing; `"positive"` counts only the cells where it
#'     is strictly positive (`value_col` must then be numeric); `FALSE`
#'     disables the coverage tie-break.
#'   * `coverage_by`: character vector of `.by` columns at which coverage is
#'     counted, overriding the default of the full `.by` group. It must be a
#'     subset of `.by` -- coverage may be counted at a coarser grain than the
#'     cell, never at a different one -- and `character(0)` counts a source's
#'     coverage across the whole panel. Counting coverage one level coarser
#'     than the cell lets a source with broad category-level coverage win a tie
#'     in a subcategory where it is thin. Default: `NULL` (the `.by` grain).
#'   * `quality_col`: string naming a quality column used as a tie-break
#'     after coverage. Default: `NULL`.
#'   * `quality_levels`: character vector ordering `quality_col` values best
#'     first (unlisted values rank last). Required when `quality_col` is set.
#'   * `quality_variants`: logical. When `TRUE`, a source contributing several
#'     `quality_col` variants of one cell keeps its best-ranked variant instead
#'     of aborting; rows sharing source, cell and quality level still abort, as
#'     do variants whose best rank is not unique. Requires `quality_col`.
#'     Default: `FALSE`.
#' @param continuity_override Revert isolated single-period winner flips.
#'   `TRUE` (default) or `FALSE`, or a named list of options, which also turns
#'   the override on:
#'   * `adjacency`: one of `"step"` (default) or `"within"`. `"step"` flags a
#'     flip only when both flanking periods sit exactly one time step away;
#'     `"within"` accepts at most one step, flagging flips in a series whose
#'     spacing is finer or irregular.
#'   * `exempt`: one-sided formula selecting winning rows the isolation flag
#'     never applies to, such as `~ source == "Smil_2017"`, evaluated on the
#'     winners. Use it for a source whose observations are deliberately sparse,
#'     which would otherwise lose every anchor to the override. Default:
#'     `NULL`.
#' @param verbose Logical. Report the drop count, how many rows took a
#'   scope-specific priority rank, any resolved quality variants, name-order
#'   ties, continuity reversions, and inter-source pooling conflicts. Default:
#'   `TRUE`.
#' @param mode Consolidation mode: `"priority"` (default) selects a single
#'   winning source row per cell by rank and tie-breaks; `"precision"` pools
#'   multiple finite sources per cell via [pool_sources_precision()] using
#'   inverse-variance weights on the log scale and records
#'   `method_consolidation = "precision"`.
#' @param reliability Optional observation reliability specification used when
#'   `mode = "precision"` or `include_uncertainty = TRUE`. May be `NULL`
#'   (default, using an `obs_sd_log` column in `data` if present, else
#'   [default_flag_reliability()] matched against `fao_flag`, `flag`, or
#'   `tie_break$quality_col`, else equal observation SD `0.20`), a data frame
#'   containing `obs_sd_log` keyed by `flag` and/or `source_col`, or a named
#'   numeric vector mapping source labels to positive log-scale observation SDs.
#' @param conflict_z Positive numeric z-score threshold flagging inter-source
#'   disagreement (`|z| > conflict_z`) during precision pooling or uncertainty
#'   reporting. Default: `3`.
#' @param include_uncertainty Logical. When `TRUE`, attach `value_sd_log`
#'   (log-scale pooled or winning observation SD) and `conflict_flag` (logical
#'   indicator of inter-source disagreement exceeding `conflict_z`). Default:
#'   `FALSE`.
#' @param source_correlation Optional pairwise error correlation specification
#'   passed to [pool_sources_precision()] when `mode = "precision"` (and for
#'   conflict evaluation when `include_uncertainty = TRUE`): `NULL` (default,
#'   independent `rho = 0`), a data frame or tibble with columns `source_a`,
#'   `source_b`, and `rho` (such as [default_source_correlations()]), or a list
#'   of `(source_a, source_b, rho)` entries. Every `rho` must lie in
#'   `[0, 0.99]` and imply a positive-definite correlation matrix.
#'
#' @return
#'   A tibble with one consolidated row per (`.by`, `time_col`) cell, the
#'   original columns of `data`, and added provenance columns: `n_sources`
#'   (distinct sources contesting the cell after hard drop under `"priority"`,
#'   or finite observations pooled under `"precision"`), `source_rank` (the
#'   winner's or highest-precision representative's base priority rank, or `NA`
#'   when `priority` is `NULL`), `effective_rank` (base rank plus any measure
#'   penalty applied), `measure_demoted` (whether the consolidated cell used a
#'   measure-demoted source), and `method_source`, naming the stage that
#'   decided the cell: `"sole_source"`, `"nonmissing"`, `"priority"`,
#'   `"priority_scoped"`, `"coverage"`, `"quality"`, `"name_order"`, or
#'   `"continuity"` under `mode = "priority"`; `"sole_source"`, `"nonmissing"`,
#'   `"precision_pooled"`, `"precision_conflict"`, or `"all_missing"` under
#'   `mode = "precision"`. Under `mode = "precision"`, `method_consolidation`
#'   (`"precision"`) is also attached. When `include_uncertainty = TRUE`,
#'   `value_sd_log` and `conflict_flag` are attached. Rows are ordered by `.by`
#'   then `time_col`.
#'
#' @export
#'
#' @examples
#' panel <- tibble::tribble(
#'   ~year, ~region, ~category, ~source, ~value,
#'   1900, "WLD", "Coal", "OWID", 10,
#'   1900, "WLD", "Coal", "Malanima", 20,
#'   1901, "WLD", "Coal", "Malanima", 21,
#'   1902, "WLD", "Coal", "Malanima", 22
#' )
#'
#' consolidate_sources(
#'   panel,
#'   value_col = value,
#'   source_col = source,
#'   priority = c(OWID = 1L, Malanima = 4L),
#'   .by = c("region", "category"),
#'   verbose = FALSE
#' )
#'
#' # A scoped table pins Malanima above OWID for Coal alone: its rank in every
#' # other category stays 4, which inflating its global rank could not do.
#' scoped <- tibble::tribble(
#'   ~source, ~category, ~rank,
#'   "OWID", NA_character_, 1L,
#'   "Malanima", NA_character_, 4L,
#'   "Malanima", "Coal", 0L
#' )
#'
#' consolidate_sources(
#'   panel,
#'   value_col = value,
#'   source_col = source,
#'   priority = scoped,
#'   .by = c("region", "category"),
#'   verbose = FALSE
#' )
#'
#' # Precision-weighted pooling using FAOSTAT observation flags and uncertainty
#' # propagation:
#' flagged <- tibble::tribble(
#'   ~year, ~region, ~source,    ~fao_flag, ~value,
#'   2020,  "ESP",   "official", "A",       100,
#'   2020,  "ESP",   "estimate", "E",       108
#' )
#'
#' consolidate_sources(
#'   flagged,
#'   value_col = value,
#'   source_col = source,
#'   .by = "region",
#'   mode = "precision",
#'   include_uncertainty = TRUE,
#'   verbose = FALSE
#' )
consolidate_sources <- function(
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
) {
  cols <- list(
    value = rlang::as_name(rlang::enquo(value_col)),
    source = rlang::as_name(rlang::enquo(source_col)),
    time = rlang::as_name(rlang::enquo(time_col)),
    by = .by
  )
  priority_scope <- rlang::arg_match(priority_scope)
  mode <- rlang::arg_match(mode)
  measure <- .cs_merge_opts(
    measure,
    list(basis = NULL, penalty = 1000L, exempt = NULL),
    "measure"
  )
  tie_break <- .cs_merge_opts(
    tie_break,
    list(
      coverage = TRUE,
      coverage_by = NULL,
      quality_col = NULL,
      quality_levels = NULL,
      quality_variants = FALSE
    ),
    "tie_break"
  )
  if (is.data.frame(reliability)) {
    reliability <- tibble::new_tibble(
      as.list(reliability),
      nrow = nrow(reliability)
    )
  }
  continuity <- .cs_continuity_opts(continuity_override)
  .cs_check_mode_args(
    cols = cols,
    mode = mode,
    priority = priority,
    reliability = reliability,
    conflict_z = conflict_z,
    include_uncertainty = include_uncertainty,
    source_correlation = source_correlation
  )
  .cs_check_inputs(
    data,
    cols,
    measure,
    tie_break,
    mode,
    include_uncertainty,
    drop_at = drop_at,
    continuity_on = continuity$on,
    reliability = reliability
  )

  cell_keys <- c(.by, cols$time)
  work <- .cs_prepare_work(
    data = data,
    cols = cols,
    priority = priority,
    priority_scope = priority_scope,
    drop_at = drop_at,
    verbose = verbose
  )
  if (nrow(work) == 0L) {
    return(whep_carry_access(
      .cs_empty_result(data, cols, mode, include_uncertainty),
      data
    ))
  }
  work <- .cs_resolve_variants(work, cell_keys, cols, tie_break, verbose)
  work <- .cs_add_effective_rank(work, measure)

  if (identical(mode, "precision")) {
    won <- .cs_consolidate_precision(
      work = work,
      cols = cols,
      cell_keys = cell_keys,
      tie_break = tie_break,
      reliability = reliability,
      conflict_z = conflict_z,
      include_uncertainty = include_uncertainty,
      verbose = verbose,
      source_correlation = source_correlation
    )
    return(.cs_finalize(
      won,
      data,
      cell_keys,
      mode,
      include_uncertainty,
      already_sorted = TRUE
    ))
  }

  work <- .cs_add_tiebreaks(work, cols, tie_break)
  won <- .cs_select_winners(work, cell_keys, cols$source, verbose)
  if (continuity$on) {
    won <- .cs_apply_continuity(won, work, cols, continuity, verbose)
  }
  if (include_uncertainty) {
    won <- .cs_attach_priority_unc(
      won = won,
      work = work,
      cols = cols,
      cell_keys = cell_keys,
      tie_break = tie_break,
      reliability = reliability,
      conflict_z = conflict_z,
      source_correlation = source_correlation
    )
  }
  .cs_finalize(
    won,
    data,
    cell_keys,
    mode,
    include_uncertainty,
    already_sorted = TRUE
  )
}

# --- Options ------------------------------------------------------------------

# `continuity_override` is a switch that may also carry options, the way
# `tie_break$coverage` is a switch that may also carry a mode. A list turns the
# override on and states how it behaves; `TRUE`/`FALSE` keep the defaults.
.cs_continuity_opts <- function(continuity_override) {
  defaults <- list(adjacency = "step", exempt = NULL)
  if (rlang::is_bool(continuity_override)) {
    return(c(defaults, list(on = continuity_override)))
  }
  if (!is.list(continuity_override)) {
    cli::cli_abort(
      "`continuity_override` must be {.code TRUE}, {.code FALSE} or a named list."
    )
  }
  opts <- .cs_merge_opts(continuity_override, defaults, "continuity_override")
  adjacency <- opts$adjacency
  opts$adjacency <- rlang::arg_match(adjacency, values = c("step", "within"))
  c(opts, list(on = TRUE))
}

# "off" | "nonmissing" | "positive". `TRUE`/`FALSE` are the historical spellings
# of "nonmissing"/"off" and stay accepted.
.cs_coverage_mode <- function(coverage) {
  if (rlang::is_bool(coverage)) {
    return(if (coverage) "nonmissing" else "off")
  }
  coverage
}

.cs_merge_opts <- function(opts, defaults, arg_name) {
  if (is.null(opts)) {
    return(defaults)
  }
  if (!is.list(opts) || (length(opts) > 0L && is.null(names(opts)))) {
    cli::cli_abort("`{arg_name}` must be a named list.")
  }
  unknown <- setdiff(names(opts), names(defaults))
  if (length(unknown) > 0L) {
    cli::cli_abort("Unknown `{arg_name}` option{?s}: {.val {unknown}}.")
  }
  utils::modifyList(defaults, opts, keep.null = TRUE)
}

# --- Validation ---------------------------------------------------------------

.cs_check_inputs <- function(
  data,
  cols,
  measure,
  tie_break,
  mode = "priority",
  include_uncertainty = FALSE,
  drop_at = 100L,
  continuity_on = FALSE,
  reliability = NULL
) {
  if (
    !is.numeric(drop_at) ||
      length(drop_at) != 1L ||
      !is.finite(drop_at) ||
      abs(drop_at) > .Machine$integer.max
  ) {
    cli::cli_abort(
      "{.arg drop_at} must be a single finite integer-range number."
    )
  }
  pen <- measure$penalty
  if (
    !is.numeric(pen) ||
      length(pen) != 1L ||
      !is.finite(pen) ||
      pen < 0 ||
      pen > .Machine$integer.max
  ) {
    cli::cli_abort(
      "{.arg measure$penalty} must be a single finite non-negative
       integer-range number."
    )
  }
  needed <- c(
    cols$value,
    cols$source,
    cols$time,
    cols$by,
    tie_break$quality_col
  )
  missing <- setdiff(needed, names(data))
  if (length(missing) > 0L) {
    cli::cli_abort("Column{?s} not found in `data`: {.val {missing}}.")
  }
  if (
    identical(mode, "priority") &&
      continuity_on &&
      !is.numeric(data[[cols$time]])
  ) {
    cli::cli_abort(c(
      "{.arg time_col} ({.field {cols$time}}) must be numeric when
       {.arg continuity_override} is enabled.",
      "i" = "{.field {cols$time}} is {.cls {class(data[[cols$time]])}}."
    ))
  }
  .cs_check_tie_break(data, cols, tie_break)
  .cs_check_measure_basis(data, measure$basis, cols$source)
  if (
    (identical(mode, "precision") || include_uncertainty) &&
      !is.numeric(data[[cols$value]])
  ) {
    cli::cli_abort(c(
      "{.code mode = \"precision\"} and {.code include_uncertainty = TRUE} require a numeric value column.",
      "i" = "{.val {cols$value}} is {.cls {class(data[[cols$value]])}}."
    ))
  }
  if (
    (identical(mode, "precision") || include_uncertainty) &&
      is.null(reliability) &&
      "obs_sd_log" %in% names(data) &&
      !is.numeric(data[["obs_sd_log"]])
  ) {
    cli::cli_abort("{.field obs_sd_log} in {.arg data} must be numeric.")
  }
  reserved <- .cs_reserved_cols(mode, include_uncertainty)
  clash <- intersect(reserved, names(data))
  if (length(clash) > 0L) {
    cli::cli_abort(
      "`data` already has reserved output column{?s}: {.val {clash}}."
    )
  }
  invisible(NULL)
}

.cs_reserved_cols <- function(mode, include_uncertainty) {
  cols <- c(
    "n_sources",
    "source_rank",
    "effective_rank",
    "measure_demoted",
    "method_source"
  )
  if (identical(mode, "precision")) {
    cols <- c(cols, "method_consolidation")
  }
  if (include_uncertainty) {
    cols <- c(cols, "value_sd_log", "conflict_flag")
  }
  cols
}

.cs_check_mode_args <- function(
  cols,
  mode,
  priority,
  reliability,
  conflict_z,
  include_uncertainty,
  source_correlation = NULL
) {
  if (!rlang::is_bool(include_uncertainty)) {
    cli::cli_abort(
      "{.arg include_uncertainty} must be {.code TRUE} or {.code FALSE}."
    )
  }
  if (
    !is.numeric(conflict_z) ||
      length(conflict_z) != 1L ||
      !is.finite(conflict_z) ||
      conflict_z <= 0
  ) {
    cli::cli_abort(
      "{.arg conflict_z} must be a single positive finite number."
    )
  }
  if (identical(mode, "priority") && is.null(priority)) {
    cli::cli_abort(
      "{.arg priority} is required when {.code mode = \"priority\"}."
    )
  }
  .cs_check_reliability(reliability, cols$source)
  .cj4_parse_source_corr(source_correlation)
  invisible(NULL)
}

.cs_check_reliability <- function(reliability, source_name) {
  if (is.null(reliability)) {
    return(invisible(NULL))
  }
  if (is.numeric(reliability) && !is.data.frame(reliability)) {
    nms <- names(reliability)
    if (
      length(reliability) == 0L ||
        is.null(nms) ||
        any(is.na(nms) | !nzchar(nms)) ||
        anyDuplicated(nms) > 0L
    ) {
      cli::cli_abort(
        "{.arg reliability} must be a non-empty uniquely named numeric vector."
      )
    }
    .cs_check_sd_values(reliability, "reliability")
    return(invisible(NULL))
  }
  if (!is.data.frame(reliability)) {
    cli::cli_abort(
      "{.arg reliability} must be {.code NULL}, a named numeric vector, or a data frame."
    )
  }
  reliability <- tibble::as_tibble(reliability)
  key_cols <- intersect(c(source_name, "flag"), names(reliability))
  if (!"obs_sd_log" %in% names(reliability) || length(key_cols) == 0L) {
    cli::cli_abort(
      "{.arg reliability} data frame must contain {.field obs_sd_log} and {.field flag} or {.field {source_name}}."
    )
  }
  if (!is.numeric(reliability$obs_sd_log)) {
    cli::cli_abort(
      "{.field obs_sd_log} in {.arg reliability} must be numeric."
    )
  }
  .cs_check_sd_values(reliability$obs_sd_log, "reliability$obs_sd_log")
  if (anyDuplicated(reliability[key_cols]) > 0L) {
    cli::cli_abort(
      "{.arg reliability} has duplicate key rows on {.field {key_cols}}."
    )
  }
  invisible(NULL)
}

.cs_check_sd_values <- function(sd_vals, label) {
  bad <- is.nan(sd_vals) |
    (!is.na(sd_vals) & (!is.finite(sd_vals) | sd_vals <= 0))
  if (any(bad)) {
    cli::cli_abort(
      "Non-missing values in {.arg {label}} must be finite and positive."
    )
  }
  invisible(NULL)
}

.cs_check_tie_break <- function(data, cols, tie_break) {
  if (!is.null(tie_break$quality_col) && is.null(tie_break$quality_levels)) {
    cli::cli_abort(
      "`tie_break$quality_levels` is required when `tie_break$quality_col` is set."
    )
  }
  .cs_check_coverage_opt(tie_break$coverage, data, cols$value)
  .cs_check_coverage_by(tie_break$coverage_by, cols)
  if (!rlang::is_bool(tie_break$quality_variants)) {
    cli::cli_abort("`tie_break$quality_variants` must be `TRUE` or `FALSE`.")
  }
  if (tie_break$quality_variants && is.null(tie_break$quality_col)) {
    cli::cli_abort(c(
      "`tie_break$quality_variants` requires `tie_break$quality_col`.",
      "i" = "Variants are resolved by `tie_break$quality_levels` order."
    ))
  }
  invisible(NULL)
}

.cs_check_coverage_opt <- function(coverage, data, value_name) {
  known <- c("nonmissing", "positive")
  ok <- rlang::is_bool(coverage) ||
    (rlang::is_string(coverage) && coverage %in% known)
  if (!ok) {
    cli::cli_abort(
      "`tie_break$coverage` must be {.code TRUE}, {.code FALSE}, {.val nonmissing} or {.val positive}."
    )
  }
  positive <- identical(.cs_coverage_mode(coverage), "positive")
  if (positive && !is.numeric(data[[value_name]])) {
    cli::cli_abort(c(
      "`tie_break$coverage = \"positive\"` needs a numeric value column.",
      "i" = "{.val {value_name}} is {.cls {class(data[[value_name]])}}."
    ))
  }
  invisible(NULL)
}

# Coverage may be counted at a coarser grain than the cell, never at a
# different one: a grouping column that is not a cell key would count cells the
# tie-break is not deciding between. `character(0)` is the coarsest legal
# grain, a source's coverage across the whole panel.
.cs_check_coverage_by <- function(coverage_by, cols) {
  if (is.null(coverage_by)) {
    return(invisible(NULL))
  }
  if (!is.character(coverage_by)) {
    cli::cli_abort(
      "`tie_break$coverage_by` must be a character vector of `.by` columns."
    )
  }
  extra <- setdiff(coverage_by, cols$by)
  if (length(extra) > 0L) {
    cli::cli_abort(c(
      "`tie_break$coverage_by` column{?s} not in `.by`: {.val {extra}}.",
      "i" = "Coverage may be counted at a coarser grain than the cell, never a different one."
    ))
  }
  invisible(NULL)
}

.cs_check_measure_basis <- function(data, basis, source_name) {
  if (is.null(basis)) {
    return(invisible(NULL))
  }
  mb_cols <- names(tibble::as_tibble(basis))
  if (!source_name %in% mb_cols) {
    cli::cli_abort(
      "`measure$basis` must contain the source column {.val {source_name}}."
    )
  }
  extra <- setdiff(mb_cols, names(data))
  if (length(extra) > 0L) {
    cli::cli_abort(
      "`measure$basis` column{?s} not in `data`: {.val {extra}}."
    )
  }
  invisible(NULL)
}

.cs_assert_unique <- function(work, keys, quality_col = NULL) {
  if (!vctrs::vec_duplicate_any(work[keys])) {
    return(invisible(NULL))
  }
  if (is.null(quality_col)) {
    cli::cli_abort(c(
      "Multiple rows share the same source and cell.",
      "i" = "Pre-aggregate `data` to one row per source per cell first.",
      "i" = "Set `tie_break$quality_variants = TRUE` to keep a source's best quality variant instead."
    ))
  }
  cli::cli_abort(c(
    "Multiple rows share the same source, cell and {.val {quality_col}} value.",
    "i" = "Pre-aggregate `data` to one row per source per cell and quality level first."
  ))
}

# --- Priority and hard drop ---------------------------------------------------

# The priority table normalised to one shape: the source column, zero or more
# scope-key columns, and `.rank`. Scoping a rank on a (source, category) pair
# is the only way to pin a source inside one category without moving its rank
# everywhere else, which is why the table is keyed rather than named.
.cs_priority_spec <- function(priority, source_name, data_names, scope) {
  tbl <- .cs_priority_table(priority, source_name)
  keys <- setdiff(names(tbl), c(source_name, ".rank"))
  extra <- setdiff(keys, data_names)
  if (length(extra) > 0L) {
    cli::cli_abort("`priority` key column{?s} not in `data`: {.val {extra}}.")
  }
  if (identical(scope, "source") && length(keys) > 0L) {
    tbl <- tbl[!(rowSums(!is.na(tbl[keys])) > 0L), c(source_name, ".rank")]
    keys <- character(0)
  }
  .cs_check_priority_dups(tbl, c(source_name, keys))
  list(tbl = tbl, keys = keys)
}

.cs_priority_table <- function(priority, source_name) {
  if (!is.data.frame(priority)) {
    if (is.null(names(priority))) {
      cli::cli_abort("`priority` vector must be named (source = rank).")
    }
    out <- tibble::tibble(
      .source = as.character(names(priority)),
      .rank = as.integer(priority)
    )
    names(out)[1L] <- source_name
    return(out)
  }
  p <- tibble::as_tibble(priority)
  if (ncol(p) < 2L) {
    cli::cli_abort("`priority` data frame needs >= 2 columns (source, rank).")
  }
  if (ncol(p) == 2L && !all(c(source_name, "rank") %in% names(p))) {
    names(p) <- c(source_name, ".rank")
    return(.cs_coerce_priority(p, source_name))
  }
  .cs_check_named_priority(p, source_name)
  names(p)[names(p) == "rank"] <- ".rank"
  .cs_coerce_priority(p, source_name)
}

.cs_coerce_priority <- function(p, source_name) {
  p[[source_name]] <- as.character(p[[source_name]])
  p$.rank <- as.integer(p$.rank)
  p
}

# Past the two positional columns the table must name them: which column
# carries the rank and which are scope keys cannot be guessed, and guessing
# wrong silently publishes another source's number.
.cs_check_named_priority <- function(p, source_name) {
  absent <- setdiff(c(source_name, "rank"), names(p))
  if (length(absent) > 0L) {
    cli::cli_abort(c(
      "A scoped `priority` table needs the column{?s} {.val {absent}}.",
      "i" = "Name the source column {.val {source_name}} and the rank column {.val rank}; every other column scopes the entry."
    ))
  }
  invisible(NULL)
}

.cs_check_priority_dups <- function(tbl, key_cols) {
  if (!vctrs::vec_duplicate_any(tbl[key_cols])) {
    return(invisible(NULL))
  }
  cli::cli_abort(c(
    "`priority` gives the same source and scope key more than one rank.",
    "i" = "List one rank per source, or per source and scope-key combination."
  ))
}

.cs_hard_drop <- function(work, source_name, spec, drop_at, verbose) {
  assigned <- .cs_assign_ranks(work, spec, source_name)
  base_rank <- assigned$rank
  base_rank[is.na(base_rank)] <- as.integer(drop_at) - 1L
  work$.base_rank <- as.integer(base_rank)
  work$.rank_scoped <- assigned$scoped
  keep <- work$.base_rank < drop_at
  if (verbose && any(!keep)) {
    cli::cli_alert_info(
      "Dropped {sum(!keep)} row{?s} from sources ranked >= {drop_at} before consolidation."
    )
  }
  n_scoped <- sum(work$.rank_scoped[keep])
  if (verbose && n_scoped > 0L) {
    cli::cli_alert_info(
      "{n_scoped} row{?s} took a scope-specific priority rank."
    )
  }
  work[keep, , drop = FALSE]
}

.cs_assign_ranks <- function(work, spec, source_name) {
  n <- nrow(work)
  rank <- rep(NA_integer_, n)
  scoped <- rep(FALSE, n)
  tbl <- spec$tbl
  if (n == 0L || nrow(tbl) == 0L) {
    return(list(rank = rank, scoped = scoped))
  }

  src_chr <- work[[source_name]]
  if (!is.character(src_chr)) {
    src_chr <- as.character(src_chr)
  }
  tbl_src <- as.character(tbl[[source_name]])

  if (length(spec$keys) == 0L) {
    hit <- data.table::chmatch(src_chr, tbl_src)
    return(list(rank = tbl$.rank[hit], scoped = scoped))
  }

  key_cols <- c(source_name, spec$keys)
  work_chr <- stats::setNames(vector("list", length(key_cols)), key_cols)
  work_chr[[source_name]] <- src_chr
  tbl_chr <- stats::setNames(vector("list", length(key_cols)), key_cols)
  tbl_chr[[source_name]] <- tbl_src
  for (k in spec$keys) {
    wc <- work[[k]]
    work_chr[[k]] <- if (is.character(wc)) wc else as.character(wc)
    tc <- tbl[[k]]
    tbl_chr[[k]] <- if (is.character(tc)) tc else as.character(tc)
  }

  key_pattern <- do.call(
    paste0,
    lapply(spec$keys, \(k) as.integer(is.na(tbl_chr[[k]])))
  )
  patterns <- split(seq_len(nrow(tbl)), key_pattern)

  best_spec <- rep(-1L, n)
  clash <- rep(FALSE, n)

  for (p_idx in patterns) {
    first_i <- p_idx[[1L]]
    stated <- spec$keys[vapply(
      spec$keys,
      \(k) !is.na(tbl_chr[[k]][[first_i]]),
      logical(1L)
    )]
    spec_len <- length(stated)
    by_cols <- c(source_name, stated)
    hit <- if (length(by_cols) == 1L) {
      data.table::chmatch(
        work_chr[[source_name]],
        tbl_chr[[source_name]][p_idx]
      )
    } else {
      vctrs::vec_match(
        tibble::new_tibble(work_chr[by_cols], nrow = n),
        tibble::new_tibble(
          lapply(tbl_chr[by_cols], `[`, p_idx),
          nrow = length(p_idx)
        )
      )
    }
    m <- which(!is.na(hit))
    if (length(m) == 0L) {
      next
    }
    r_m <- tbl$.rank[p_idx[hit[m]]]
    cur_spec <- best_spec[m]
    better <- spec_len > cur_spec
    if (any(better)) {
      mb <- m[better]
      best_spec[mb] <- spec_len
      rank[mb] <- r_m[better]
      clash[mb] <- FALSE
    }
    tied <- spec_len == cur_spec
    if (any(tied)) {
      mt <- m[tied]
      rt <- r_m[tied]
      bt <- rank[mt]
      diff_r <- (is.na(rt) != is.na(bt)) | (!is.na(rt) & rt != bt)
      clash[mt] <- clash[mt] | diff_r
    }
  }

  if (any(clash)) {
    n_clash <- sum(clash)
    cli::cli_abort(c(
      "{n_clash} row{?s} matched two equally specific `priority` entries with different ranks.",
      "i" = "Scope the entries on the same key columns, or give them one rank."
    ))
  }
  list(rank = rank, scoped = best_spec > 0L)
}

.cs_prepare_work <- function(
  data,
  cols,
  priority,
  priority_scope,
  drop_at,
  verbose
) {
  tbl <- tibble::new_tibble(as.list(data), nrow = nrow(data))
  if (is.null(priority)) {
    tbl$.base_rank <- rep(NA_integer_, nrow(tbl))
    tbl$.rank_scoped <- rep(FALSE, nrow(tbl))
    return(tbl)
  }
  spec <- .cs_priority_spec(priority, cols$source, names(data), priority_scope)
  .cs_hard_drop(tbl, cols$source, spec, drop_at, verbose)
}

# An all-dropped input yields no winning cells: return the shaped empty tibble
# (original columns plus the mode-specific provenance columns) rather than
# erroring, so a panel of only pinned sources consolidates to zero rows just
# like any other.
.cs_empty_result <- function(data, cols, mode, include_uncertainty) {
  out <- tibble::new_tibble(lapply(as.list(data), `[`, 0L), nrow = 0L)
  if (identical(mode, "precision")) {
    out[[cols$source]] <- character(0)
    out[[cols$value]] <- numeric(0)
  }
  out$n_sources <- integer(0)
  out$source_rank <- integer(0)
  out$effective_rank <- integer(0)
  out$measure_demoted <- logical(0)
  out$method_source <- character(0)
  if (identical(mode, "precision")) {
    out$method_consolidation <- character(0)
  }
  if (include_uncertainty) {
    out$value_sd_log <- numeric(0)
    out$conflict_flag <- logical(0)
  }
  out
}

# --- Per-source quality variants ----------------------------------------------

# Duplicate (cell, source) rows abort by default: silently summing them would
# hide a double-counted series. When `tie_break$quality_variants` is on they are
# read as one source's quality variants of the same cell (an observed and an
# interpolated estimate, say) and collapse to the best-ranked variant. This runs
# before coverage and rank, so every later stage still sees one row per source
# per cell. It only ever drops rows, never reorders them.
.cs_resolve_variants <- function(work, cell_keys, cols, tie_break, verbose) {
  keys <- c(cell_keys, cols$source)
  if (!tie_break$quality_variants) {
    .cs_assert_unique(work, keys)
    return(work)
  }
  quality_col <- tie_break$quality_col
  .cs_assert_unique(work, c(keys, quality_col), quality_col)
  best <- .cs_best_variant_mask(
    work[keys],
    .cs_quality_rank(work[[quality_col]], tie_break$quality_levels)
  )
  .cs_check_variant_tie(work[best, keys, drop = FALSE])
  n_dropped <- sum(!best)
  if (verbose && n_dropped > 0L) {
    cli::cli_alert_info(
      "Resolved {n_dropped} per-source cell variant{?s} to the best quality level."
    )
  }
  work[best, , drop = FALSE]
}

.cs_best_variant_mask <- function(key_df, rank) {
  n <- nrow(key_df)
  if (n == 0L) {
    return(logical(0))
  }
  gid <- vctrs::vec_group_id(key_df)
  n_g <- attr(gid, "n")
  if (n_g == n) {
    return(rep(TRUE, n))
  }
  u_ranks <- sort.int(unique(rank), decreasing = TRUE)
  min_r <- rep.int(u_ranks[[1L]], n_g)
  if (length(u_ranks) > 1L) {
    for (rv in u_ranks[-1L]) {
      min_r[gid[rank == rv]] <- rv
    }
  }
  rank == min_r[gid]
}

# Every quality value outside `quality_levels` ranks last, so two unlisted
# variants of one cell tie for best. Resolving that would need a tie-break the
# caller never stated, so it aborts instead.
.cs_check_variant_tie <- function(best_keys) {
  if (vctrs::vec_duplicate_any(best_keys)) {
    cli::cli_abort(c(
      "Per-source cell variants tie on best quality rank.",
      "i" = "Values outside `tie_break$quality_levels` all rank last; list every quality level to break the tie."
    ))
  }
  invisible(NULL)
}

# --- Effective rank (measure demotion) ----------------------------------------

.cs_add_effective_rank <- function(work, measure) {
  flag <- .cs_measure_flag(work, measure$basis)
  exempt <- if (is.null(measure$exempt)) {
    rep(FALSE, nrow(work))
  } else {
    .cs_eval_mask(work, measure$exempt, "measure$exempt")
  }
  work$.measure_demoted <- flag & !exempt
  work$.effective_rank <- work$.base_rank +
    as.integer(measure$penalty) * work$.measure_demoted
  work
}

.cs_measure_flag <- function(work, measure_basis) {
  n <- nrow(work)
  if (is.null(measure_basis) || n == 0L) {
    return(rep(FALSE, n))
  }
  mb <- tibble::as_tibble(measure_basis)
  if (nrow(mb) == 0L) {
    return(rep(FALSE, n))
  }
  keys <- names(mb)
  if (
    length(keys) == 1L &&
      is.character(work[[keys]]) &&
      is.character(mb[[keys]])
  ) {
    return(!is.na(data.table::chmatch(work[[keys]], mb[[keys]])))
  }
  w_sub <- work[keys]
  m_sub <- mb[keys]
  for (k in keys) {
    if (is.factor(w_sub[[k]]) || is.factor(m_sub[[k]])) {
      w_sub[[k]] <- as.character(w_sub[[k]])
      m_sub[[k]] <- as.character(m_sub[[k]])
    }
  }
  vctrs::vec_in(w_sub, m_sub)
}

.cs_eval_mask <- function(work, exempt, arg_name) {
  if (!rlang::is_formula(exempt, lhs = FALSE)) {
    cli::cli_abort(
      "`{arg_name}` must be a one-sided formula, e.g. `~ region == \"WLD\"`."
    )
  }
  mask <- rlang::eval_tidy(rlang::as_quosure(exempt), data = work)
  if (!is.logical(mask) || length(mask) != nrow(work)) {
    cli::cli_abort(
      "`{arg_name}` must evaluate to one logical per row."
    )
  }
  mask[is.na(mask)] <- FALSE
  mask
}

# --- Coverage, quality, n_sources ---------------------------------------------

.cs_add_tiebreaks <- function(work, cols, tie_break) {
  cell_keys <- c(cols$by, cols$time)
  mode <- .cs_coverage_mode(tie_break$coverage)
  work$.value_na <- is.na(work[[cols$value]])
  if (identical(mode, "off")) {
    work$.coverage_ord <- rep(0L, nrow(work))
  } else {
    work <- .cs_add_coverage(work, cols, mode, tie_break$coverage_by)
    work$.coverage_ord <- work$.coverage
  }
  work$.quality_rank <- if (is.null(tie_break$quality_col)) {
    rep(0L, nrow(work))
  } else {
    .cs_quality_rank(
      work[[tie_break$quality_col]],
      tie_break$quality_levels
    )
  }
  .cs_add_n_sources(work, cell_keys, cols$source)
}

# Coverage always counts cells -- the (`.by`, `time_col`) combinations a source
# reports -- and `coverage_by` moves only the grain they are counted at. Since
# `.cs_resolve_variants()` already guarantees uniqueness of `(cell_keys,
# source)`, each counted row is a distinct cell for that source.
.cs_add_coverage <- function(work, cols, mode, coverage_by) {
  cover_grp <- if (is.null(coverage_by)) cols$by else coverage_by
  grp <- c(cover_grp, cols$source)
  vals <- work[[cols$value]]
  counted <- if (identical(mode, "positive")) {
    !is.na(vals) & vals > 0
  } else {
    !is.na(vals)
  }
  gid <- vctrs::vec_group_id(work[grp])
  n_g <- attr(gid, "n")
  counts <- tabulate(gid[counted], nbins = n_g)
  work$.coverage <- as.integer(counts[gid])
  work
}

.cs_add_n_sources <- function(work, cell_keys, source_name) {
  cid <- vctrs::vec_group_id(work[cell_keys])
  n_c <- attr(cid, "n")
  work$.n_sources <- as.integer(tabulate(cid, nbins = n_c)[cid])
  work
}

.cs_quality_rank <- function(x, levels) {
  r <- data.table::chmatch(as.character(x), as.character(levels))
  r[is.na(r)] <- length(levels) + 1L
  as.integer(r)
}

# --- Winner selection ---------------------------------------------------------

.cs_select_winners <- function(work, cell_keys, source_name, verbose) {
  n <- nrow(work)
  key_list <- stats::setNames(
    lapply(cell_keys, \(nm) work[[nm]]),
    paste0(".k", seq_along(cell_keys))
  )
  k_names <- names(key_list)
  key_list[[".s_vna"]] <- work$.value_na
  key_list[[".s_er"]] <- work$.effective_rank
  key_list[[".s_cov"]] <- work$.coverage_ord
  key_list[[".s_qr"]] <- work$.quality_rank
  key_list[[".s_src"]] <- work[[source_name]]
  key_list[[".s_row"]] <- seq_len(n)

  sort_dt <- data.table::as.data.table(key_list)
  sort_cols <- c(k_names, ".s_vna", ".s_er", ".s_cov", ".s_qr", ".s_src")
  sort_ord <- c(rep(1L, length(k_names)), 1L, 1L, -1L, 1L, 1L)
  data.table::setorderv(
    sort_dt,
    cols = sort_cols,
    order = sort_ord,
    na.last = TRUE
  )

  cid <- data.table::rleidv(sort_dt, cols = k_names)
  n_cells <- cid[[n]]
  first_pos <- if (n_cells == n) {
    seq_len(n)
  } else {
    c(1L, which(cid[-1L] != cid[-n]) + 1L)
  }
  cell_len <- diff(c(first_pos, n + 1L))
  win_idx <- sort_dt[[".s_row"]][first_pos]

  method <- rep("sole_source", n_cells)
  rv <- which(cell_len >= 2L)
  if (length(rv) > 0L) {
    wp <- first_pos[rv]
    rp <- wp + 1L
    vna_diff <- sort_dt[[".s_vna"]][wp] != sort_dt[[".s_vna"]][rp]
    er_diff <- sort_dt[[".s_er"]][wp] != sort_dt[[".s_er"]][rp]
    cov_diff <- sort_dt[[".s_cov"]][wp] != sort_dt[[".s_cov"]][rp]
    qr_diff <- sort_dt[[".s_qr"]][wp] != sort_dt[[".s_qr"]][rp]
    scoped_w <- work$.rank_scoped[win_idx[rv]]

    m_rv <- rep("name_order", length(rv))
    m_rv[qr_diff] <- "quality"
    m_rv[cov_diff] <- "coverage"
    m_rv[er_diff & !scoped_w] <- "priority"
    m_rv[er_diff & scoped_w] <- "priority_scoped"
    m_rv[vna_diff] <- "nonmissing"
    method[rv] <- m_rv
  }

  if (verbose) {
    n_ties <- sum(method == "name_order")
    if (n_ties > 0L) {
      cli::cli_alert_warning(
        "Ascending source name resolved {n_ties} cell tie{?s} after rank, coverage, and quality ranking."
      )
    }
  }

  won <- work[win_idx, , drop = FALSE]
  won$.method <- method
  won
}

# --- Continuity override ------------------------------------------------------

.cs_apply_continuity <- function(won, work, cols, continuity, verbose) {
  m <- nrow(won)
  if (m < 3L) {
    return(won)
  }
  cell_keys <- c(cols$by, cols$time)
  source_name <- cols$source
  exempt <- if (is.null(continuity$exempt)) {
    rep(FALSE, m)
  } else {
    .cs_eval_mask(won, continuity$exempt, "continuity_override$exempt")
  }

  if (length(cols$by) == 0L) {
    same_prev <- c(FALSE, rep(TRUE, m - 1L))
    same_next <- c(rep(TRUE, m - 1L), FALSE)
  } else {
    bgid <- data.table::rleidv(won, cols = cols$by)
    same_prev <- c(FALSE, bgid[-1L] == bgid[-m])
    same_next <- c(bgid[-m] == bgid[-1L], FALSE)
  }

  src_raw <- won[[source_name]]
  src_chr <- if (is.character(src_raw)) src_raw else as.character(src_raw)
  tm <- as.numeric(won[[cols$time]])

  prev_src <- c(NA_character_, src_chr[-m])
  prev_src[!same_prev] <- NA_character_
  next_src <- c(src_chr[-1L], NA_character_)
  next_src[!same_next] <- NA_character_
  prev_tm <- c(NA_real_, tm[-m])
  prev_tm[!same_prev] <- NA_real_
  next_tm <- c(tm[-1L], NA_real_)
  next_tm[!same_next] <- NA_real_

  isolated <- !exempt &
    !is.na(prev_src) &
    !is.na(next_src) &
    prev_src == next_src &
    src_chr != prev_src &
    .cs_adjacent(tm - prev_tm, continuity$adjacency) &
    .cs_adjacent(next_tm - tm, continuity$adjacency)

  iso_idx <- which(isolated)
  if (length(iso_idx) == 0L) {
    return(won)
  }

  repl_keys <- won[iso_idx, cell_keys, drop = FALSE]
  repl_keys[[source_name]] <- src_raw[iso_idx - 1L]
  m_idx <- vctrs::vec_match(repl_keys, work[c(cell_keys, source_name)])

  ok <- !is.na(m_idx)
  if (!any(ok)) {
    return(won)
  }
  iso_hit <- iso_idx[ok]
  w_hit <- m_idx[ok]
  keep <- !work$.value_na[w_hit] &
    !(work$.measure_demoted[w_hit] & !won$.measure_demoted[iso_hit])
  if (!any(keep)) {
    return(won)
  }

  iso_ok <- iso_hit[keep]
  w_ok <- w_hit[keep]
  copy_cols <- intersect(names(won), names(work))
  for (cl in copy_cols) {
    won[[cl]][iso_ok] <- work[[cl]][w_ok]
  }
  won$.method[iso_ok] <- "continuity"

  if (verbose) {
    cli::cli_alert_info(
      "Continuity override reverted {length(iso_ok)} isolated single-period winner flip{?s}."
    )
  }
  won
}

# "step": both flanking periods sit exactly one time step away, so only a true
# single-period tooth is reverted -- the conservative reading, and the default.
# "within": at most one step, which also reverts a flip flanked at a finer
# spacing in a series whose time axis is not a regular unit grid.
.cs_adjacent <- function(gap, adjacency) {
  if (identical(adjacency, "within")) {
    return(!is.na(gap) & gap <= 1)
  }
  !is.na(gap) & gap == 1
}

# --- Precision pooling (Policy 7 & 8) -----------------------------------------

.cs_consolidate_precision <- function(
  work,
  cols,
  cell_keys,
  tie_break,
  reliability,
  conflict_z,
  include_uncertainty,
  verbose,
  source_correlation = NULL
) {
  pool_work <- .cs_filter_measure_pool(work, cell_keys, cols$value)
  sd_spec <- .cs_resolve_pool_sd(
    pool_work,
    cols,
    tie_break,
    reliability,
    conflict_z
  )
  pool_in <- sd_spec$work
  pool_in$.cs_row_sd <- sd_spec$row_sd
  corr_spec <- .cj4_parse_source_corr(source_correlation)

  res <- .tlcp_pool_precision_vec(
    pool_in = pool_in,
    cols = cols,
    cell_keys = cell_keys,
    conflict_z = conflict_z,
    corr_spec = corr_spec,
    select_template = TRUE
  )

  won <- pool_in[res$template_idx, , drop = FALSE]
  won$.cell_n_rows <- res$cell_n_rows
  won$.pool_value <- res$value
  won$.pool_sd_log <- res$sd_log
  won$.pool_n_sources <- res$n_sources
  won$.pool_sources <- res$sources
  won$.pool_conflict <- res$conflict

  won <- .cs_apply_pool_results(won, cols, include_uncertainty)
  n_conflict <- sum(won$.pool_conflict, na.rm = TRUE)
  if (verbose && n_conflict > 0L) {
    cli::cli_alert_warning(
      "Precision pooling detected inter-source conflict (|z| > {conflict_z}) in {n_conflict} cell{?s}."
    )
  }
  won
}

.tlcp_pool_precision_vec <- function(
  pool_in,
  cols,
  cell_keys,
  conflict_z,
  corr_spec = NULL,
  select_template = TRUE
) {
  n <- nrow(pool_in)
  val_num <- as.numeric(pool_in[[cols$value]])
  if (any(is.finite(val_num) & val_num < 0)) {
    cli::cli_abort(
      "Negative values in {.field {cols$value}} are invalid on `scale = \"log\"`."
    )
  }

  src_chr <- as.character(pool_in[[cols$source]])
  row_sd <- as.numeric(pool_in$.cs_row_sd)
  val_na <- !is.finite(val_num)

  key_list <- stats::setNames(
    lapply(cell_keys, \(nm) pool_in[[nm]]),
    paste0(".k", seq_along(cell_keys))
  )
  k_names <- names(key_list)
  key_list[[".s_vna"]] <- val_na
  key_list[[".s_sd"]] <- row_sd
  key_list[[".s_er"]] <- pool_in$.effective_rank
  key_list[[".s_src"]] <- src_chr
  key_list[[".s_row"]] <- seq_len(n)

  sort_dt <- data.table::as.data.table(key_list)
  sort_cols <- if (select_template) {
    c(k_names, ".s_vna", ".s_sd", ".s_er", ".s_src")
  } else {
    c(k_names, ".s_vna")
  }
  data.table::setorderv(sort_dt, cols = sort_cols, na.last = TRUE)

  cid <- data.table::rleidv(sort_dt, cols = k_names)
  n_cells <- cid[[n]]
  first_pos <- if (n_cells == n) {
    seq_len(n)
  } else {
    c(1L, which(cid[-1L] != cid[-n]) + 1L)
  }
  cell_len <- diff(c(first_pos, n + 1L))
  ord <- sort_dt[[".s_row"]]
  template_idx <- ord[first_pos]

  v <- val_num[ord]
  s <- sort_dt[[".s_sd"]]
  src <- sort_dt[[".s_src"]]
  is_fin <- !sort_dt[[".s_vna"]]

  n_fin <- as.integer(tabulate(cid[is_fin], nbins = n_cells))
  n_pos <- as.integer(tabulate(cid[is_fin & v > 0], nbins = n_cells))
  n_zero <- n_fin - n_pos

  out_val <- rep(NA_real_, n_cells)
  out_sd <- rep(NA_real_, n_cells)
  out_src <- rep(NA_character_, n_cells)
  out_conf <- rep(FALSE, n_cells)

  # Single finite observation cells: pass through unchanged.
  c1 <- which(n_fin == 1L)
  if (length(c1) > 0L) {
    p1 <- first_pos[c1]
    v1 <- v[p1]
    out_val[c1] <- v1
    out_sd[c1] <- ifelse(v1 == 0, 0, s[p1])
    out_src[c1] <- src[p1]
  }

  # All-zero multi-source cells.
  cz <- which(n_fin >= 2L & n_pos == 0L)
  if (length(cz) > 0L) {
    out_val[cz] <- 0
    out_sd[cz] <- 0
    for (ci in cz) {
      p_seq <- seq.int(first_pos[[ci]], first_pos[[ci]] + n_fin[[ci]] - 1L)
      u_s <- sort(unique(src[p_seq][!is.na(src[p_seq])]))
      if (length(u_s) > 0L) {
        out_src[[ci]] <- paste(u_s, collapse = ",")
      }
    }
  }

  # All-positive multi-source cells: vectorized log-scale independent or
  # pattern-batched correlated GLS pooling.
  is_all_pos <- n_fin >= 2L & n_zero == 0L
  if (any(is_all_pos)) {
    pos_res <- .tlcp_pool_all_pos(
      cid = cid,
      v = v,
      s = s,
      src = src,
      is_fin = is_fin,
      n_fin = n_fin,
      is_all_pos = is_all_pos,
      conflict_z = conflict_z,
      corr_spec = corr_spec
    )
    out_val[pos_res$cells] <- pos_res$value
    out_sd[pos_res$cells] <- pos_res$sd_log
    out_src[pos_res$cells] <- pos_res$sources
    out_conf[pos_res$cells] <- pos_res$conflict
  }

  # Mixed zero-and-positive cells (rare): delegate per cell to exact fallback.
  cm <- which(n_fin >= 2L & n_pos > 0L & n_zero > 0L)
  if (length(cm) > 0L) {
    use_corr <- !is.null(corr_spec) && corr_spec$has_nonzero
    for (ci in cm) {
      p_seq <- seq.int(first_pos[[ci]], first_pos[[ci]] + n_fin[[ci]] - 1L)
      vc <- v[p_seq]
      sc <- s[p_seq]
      srcc <- src[p_seq]
      u_s <- sort(unique(srcc[!is.na(srcc)]))
      out_src[[ci]] <- if (length(u_s) == 0L) {
        NA_character_
      } else {
        paste(u_s, collapse = ",")
      }
      comb <- if (use_corr) {
        .cj4_combine_log_corr(vc, sc, srcc, conflict_z, corr_spec)
      } else {
        .pool_combine_log(vc, sc, conflict_z)
      }
      out_val[[ci]] <- comb$value
      out_sd[[ci]] <- comb$sd_out
      out_conf[[ci]] <- comb$conflict
    }
  }

  list(
    template_idx = template_idx,
    cell_n_rows = as.integer(cell_len),
    n_sources = n_fin,
    value = out_val,
    sd_log = out_sd,
    sources = out_src,
    conflict = out_conf
  )
}

.tlcp_pool_all_pos <- function(
  cid,
  v,
  s,
  src,
  is_fin,
  n_fin,
  is_all_pos,
  conflict_z,
  corr_spec
) {
  d_rows <- which(is_fin & is_all_pos[cid])
  d_dt <- data.table::data.table(
    c = cid[d_rows],
    src = src[d_rows],
    v = v[d_rows],
    s = s[d_rows]
  )
  data.table::setorderv(d_dt, cols = c("c", "src", "v", "s"), na.last = TRUE)

  src_vec <- d_dt[["src"]]
  v_vec <- d_dt[["v"]]
  s_vec <- d_dt[["s"]]

  d_cells <- which(is_all_pos)
  n_d <- length(d_cells)
  k_d <- n_fin[d_cells]

  # Map each cell in d_cells to its contiguous start inside d_dt.
  c_starts <- cumsum(c(1L, k_d[-n_d]))
  val_out <- numeric(n_d)
  sd_out <- numeric(n_d)
  src_out <- character(n_d)
  conf_out <- logical(n_d)
  use_corr <- !is.null(corr_spec) && corr_spec$has_nonzero

  u_k <- sort(unique(k_d))
  for (k in u_k) {
    sel_pos <- which(k_d == k)
    m_k <- length(sel_pos)
    st_k <- c_starts[sel_pos]
    row_idx <- rep(st_k, each = k) + rep.int(seq.int(0L, k - 1L), m_k)

    v_mat <- t(matrix(v_vec[row_idx], nrow = k, ncol = m_k))
    s_mat <- t(matrix(s_vec[row_idx], nrow = k, ncol = m_k))
    src_mat <- t(matrix(src_vec[row_idx], nrow = k, ncol = m_k))
    y_mat <- log(v_mat)

    src_out[sel_pos] <- .tlcp_collapse_sorted_src(src_mat, k)

    if (!use_corr) {
      ind <- .tlcp_pool_indep_mat(y_mat, s_mat, conflict_z)
      val_out[sel_pos] <- ind$value
      sd_out[sel_pos] <- ind$sd_log
      conf_out[sel_pos] <- ind$conflict
    } else {
      cor <- .tlcp_pool_corr_mat(y_mat, s_mat, src_mat, conflict_z, corr_spec)
      val_out[sel_pos] <- cor$value
      sd_out[sel_pos] <- cor$sd_log
      conf_out[sel_pos] <- cor$conflict
    }
  }

  list(
    cells = d_cells,
    value = val_out,
    sd_log = sd_out,
    sources = src_out,
    conflict = conf_out
  )
}

.tlcp_collapse_sorted_src <- function(src_mat, k) {
  has_na <- anyNA(src_mat)
  has_dup <- FALSE
  if (!has_na) {
    for (j in seq_len(k - 1L)) {
      if (any(src_mat[, j] == src_mat[, j + 1L])) {
        has_dup <- TRUE
        break
      }
    }
  }
  if (!has_na && !has_dup) {
    return(do.call(
      paste,
      c(lapply(seq_len(k), \(j) src_mat[, j]), list(sep = ","))
    ))
  }
  m <- nrow(src_mat)
  out <- rep(NA_character_, m)
  for (i in seq_len(m)) {
    r <- src_mat[i, ]
    u <- unique(r[!is.na(r)])
    if (length(u) > 0L) {
      out[[i]] <- paste(u, collapse = ",")
    }
  }
  out
}

.tlcp_pool_indep_mat <- function(y_mat, s_mat, conflict_z) {
  m <- nrow(y_mat)
  k <- ncol(y_mat)
  w_mat <- 1 / (s_mat * s_mat)
  w_sum <- rowSums(w_mat)
  mu <- rowSums(w_mat * y_mat) / w_sum
  sd_pool <- 1 / sqrt(w_sum)

  max_z <- rep(-Inf, m)
  s2_mat <- s_mat * s_mat
  for (a in seq_len(k - 1L)) {
    ya <- y_mat[, a]
    s2a <- s2_mat[, a]
    for (b in seq.int(a + 1L, k)) {
      z_ab <- abs(ya - y_mat[, b]) / sqrt(s2a + s2_mat[, b])
      max_z <- pmax(max_z, z_ab)
    }
  }
  list(
    value = exp(mu),
    sd_log = sd_pool,
    conflict = !is.na(max_z) & max_z > conflict_z
  )
}

.tlcp_pool_corr_mat <- function(y_mat, s_mat, src_mat, conflict_z, corr_spec) {
  m <- nrow(y_mat)
  k <- ncol(y_mat)
  pat_cols <- lapply(seq_len(k), function(j) {
    col <- src_mat[, j]
    if (anyNA(col)) {
      col[is.na(col)] <- "\x01"
    }
    col
  })
  pat <- do.call(paste, c(pat_cols, list(sep = "\x1f")))
  u_pat <- unique(pat)
  pat_id <- data.table::chmatch(pat, u_pat)
  groups <- split(seq_len(m), pat_id)

  val_out <- numeric(m)
  sd_out <- numeric(m)
  conf_out <- logical(m)

  for (idx_p in groups) {
    src_p <- src_mat[idx_p[[1L]], ]
    corr_mat <- .cj4_build_cell_corr(src_p, corr_spec)
    yp <- y_mat[idx_p, , drop = FALSE]
    sp <- s_mat[idx_p, , drop = FALSE]
    if (is.null(corr_mat)) {
      ind <- .tlcp_pool_indep_mat(yp, sp, conflict_z)
      val_out[idx_p] <- ind$value
      sd_out[idx_p] <- ind$sd_log
      conf_out[idx_p] <- ind$conflict
      next
    }
    chol_u <- .cj4_check_spd(corr_mat, sources = src_p, context = "cell Sigma")
    sd_ref <- if (k == 2L) {
      0.5 * (sp[, 1L] + sp[, 2L])
    } else if (k == 3L) {
      pmax(
        pmin(sp[, 1L], sp[, 2L]),
        pmin(pmax(sp[, 1L], sp[, 2L]), sp[, 3L])
      )
    } else if (k == 4L) {
      0.5 *
        (sp[, 1L] +
          sp[, 2L] +
          sp[, 3L] +
          sp[, 4L] -
          pmin(sp[, 1L], sp[, 2L], sp[, 3L], sp[, 4L]) -
          pmax(sp[, 1L], sp[, 2L], sp[, 3L], sp[, 4L]))
    } else {
      apply(sp, 1L, stats::median)
    }
    dp <- sd_ref / sp
    vp <- backsolve(chol_u, t(dp), transpose = TRUE)
    zp <- t(backsolve(chol_u, vp))
    denom <- colSums(vp * vp)
    if (any(!is.finite(denom) | denom <= 0)) {
      cli::cli_abort(
        "Correlated GLS covariance solve produced a non-positive precision sum.",
        class = c(
          "whep_source_correlation_npd_error",
          "whep_source_correlation_error"
        )
      )
    }
    wp <- (dp * zp) / denom
    mu <- rowSums(wp * yp)
    sd_pool <- sd_ref / sqrt(denom)

    max_z <- rep(-Inf, length(idx_p))
    sp2 <- sp * sp
    for (a in seq_len(k - 1L)) {
      ya <- yp[, a]
      sa <- sp[, a]
      s2a <- sp2[, a]
      for (b in seq.int(a + 1L, k)) {
        vdiff <- s2a + sp2[, b] - 2 * corr_mat[a, b] * sa * sp[, b]
        z_ab <- abs(ya - yp[, b]) / sqrt(pmax(vdiff, .Machine$double.eps))
        max_z <- pmax(max_z, z_ab)
      }
    }
    val_out[idx_p] <- exp(mu)
    sd_out[idx_p] <- sd_pool
    conf_out[idx_p] <- !is.na(max_z) & max_z > conflict_z
  }

  list(value = val_out, sd_log = sd_out, conflict = conf_out)
}

.cs_filter_measure_pool <- function(work, cell_keys, value_name) {
  cell_id <- vctrs::vec_group_id(work[cell_keys])
  has_clean <- is.finite(as.numeric(work[[value_name]])) &
    !work$.measure_demoted
  clean_cells <- unique(cell_id[has_clean])
  drop <- work$.measure_demoted & (cell_id %in% clean_cells)
  work[!drop, , drop = FALSE]
}

.cs_lookup_flag_sd <- function(flags, rel_tbl, default_sd = 0.20) {
  hit <- match(as.character(flags), as.character(rel_tbl$flag))
  sd_vals <- as.numeric(rel_tbl$obs_sd_log[hit])
  sd_vals[!is.finite(sd_vals) | sd_vals <= 0] <- default_sd
  sd_vals
}

.cs_lookup_src_flag_sd <- function(
  sources,
  flags,
  rel_tbl,
  source_name,
  default_sd = 0.20
) {
  src_chr <- as.character(sources)
  flg_chr <- as.character(flags)
  rel_src <- as.character(rel_tbl[[source_name]])
  rel_flg <- as.character(rel_tbl$flag)
  rel_sd <- as.numeric(rel_tbl$obs_sd_log)

  exact <- !is.na(rel_src) & !is.na(rel_flg)
  src_only <- !is.na(rel_src) & is.na(rel_flg)
  flg_only <- is.na(rel_src) & !is.na(rel_flg)

  out <- rep(NA_real_, length(src_chr))
  if (any(exact)) {
    valid_pair <- !is.na(src_chr) & !is.na(flg_chr)
    key_in <- paste(src_chr[valid_pair], flg_chr[valid_pair], sep = "\r")
    key_rel <- paste(rel_src[exact], rel_flg[exact], sep = "\r")
    hit <- match(key_in, key_rel)
    out[valid_pair] <- rel_sd[exact][hit]
  }
  if (any(src_only) && anyNA(out)) {
    hit <- match(src_chr, rel_src[src_only])
    out <- dplyr::coalesce(out, rel_sd[src_only][hit])
  }
  if (any(flg_only) && anyNA(out)) {
    hit <- match(flg_chr, rel_flg[flg_only])
    out <- dplyr::coalesce(out, rel_sd[flg_only][hit])
  }
  out[!is.finite(out) | out <= 0] <- default_sd
  out
}

.cs_resolve_pool_sd <- function(
  work,
  cols,
  tie_break,
  reliability,
  conflict_z
) {
  default_sd <- 0.20
  flag_hits <- intersect(
    c("fao_flag", "flag", tie_break$quality_col),
    names(work)
  )
  flag_col <- if (length(flag_hits) > 0L) flag_hits[[1L]] else NULL

  if (is.null(reliability)) {
    return(.cs_resolve_default_sd(work, flag_col, conflict_z, default_sd))
  }
  if (is.numeric(reliability)) {
    hit <- match(as.character(work[[cols$source]]), names(reliability))
    row_sd <- as.numeric(reliability[hit])
    row_sd[!is.finite(row_sd) | row_sd <= 0] <- default_sd
    work$.cs_obs_sd <- row_sd
    return(list(
      work = work,
      row_sd = row_sd,
      options = list(sd_col = ".cs_obs_sd", conflict_z = conflict_z)
    ))
  }
  .cs_resolve_table_sd(
    work,
    cols,
    flag_col,
    reliability,
    conflict_z,
    default_sd
  )
}

.cs_resolve_default_sd <- function(work, flag_col, conflict_z, default_sd) {
  if ("obs_sd_log" %in% names(work)) {
    if (!is.numeric(work[["obs_sd_log"]])) {
      cli::cli_abort("{.field obs_sd_log} in {.arg data} must be numeric.")
    }
    sd_raw <- as.numeric(work[["obs_sd_log"]])
    .cs_check_sd_values(sd_raw, "obs_sd_log")
    if (is.null(flag_col)) {
      row_sd <- sd_raw
      row_sd[is.na(row_sd)] <- default_sd
      return(list(
        work = work,
        row_sd = row_sd,
        options = list(sd_col = "obs_sd_log", conflict_z = conflict_z)
      ))
    }
    flag_sd <- .cs_lookup_flag_sd(
      work[[flag_col]],
      default_flag_reliability(),
      default_sd
    )
    row_sd <- dplyr::coalesce(sd_raw, flag_sd)
    work$.cs_obs_sd <- row_sd
    return(list(
      work = work,
      row_sd = row_sd,
      options = list(sd_col = ".cs_obs_sd", conflict_z = conflict_z)
    ))
  }
  if (!is.null(flag_col)) {
    rel <- default_flag_reliability()
    row_sd <- .cs_lookup_flag_sd(work[[flag_col]], rel, default_sd)
    return(list(
      work = work,
      row_sd = row_sd,
      options = list(
        flag_col = flag_col,
        reliability = rel,
        conflict_z = conflict_z
      )
    ))
  }
  list(
    work = work,
    row_sd = rep(default_sd, nrow(work)),
    options = list(conflict_z = conflict_z)
  )
}

.cs_resolve_table_sd <- function(
  work,
  cols,
  flag_col,
  reliability,
  conflict_z,
  default_sd
) {
  has_flag <- "flag" %in% names(reliability)
  has_src <- cols$source %in% names(reliability)

  if (has_flag && !has_src) {
    if (is.null(flag_col)) {
      cli::cli_abort(c(
        "{.arg reliability} is keyed on {.field flag}, but {.arg data} has no {.field fao_flag}, {.field flag}, or {.arg tie_break$quality_col} column.",
        "i" = "Add a flag column, set {.code tie_break = list(quality_col = ...)}, or key {.arg reliability} on {.field {cols$source}}."
      ))
    }
    row_sd <- .cs_lookup_flag_sd(work[[flag_col]], reliability, default_sd)
    return(list(
      work = work,
      row_sd = row_sd,
      options = list(
        flag_col = flag_col,
        reliability = reliability,
        conflict_z = conflict_z
      )
    ))
  }

  if (has_src && !has_flag) {
    hit <- match(
      as.character(work[[cols$source]]),
      as.character(reliability[[cols$source]])
    )
    row_sd <- as.numeric(reliability$obs_sd_log[hit])
    row_sd[!is.finite(row_sd) | row_sd <= 0] <- default_sd
    work$.cs_obs_sd <- row_sd
    return(list(
      work = work,
      row_sd = row_sd,
      options = list(sd_col = ".cs_obs_sd", conflict_z = conflict_z)
    ))
  }

  if (is.null(flag_col)) {
    cli::cli_abort(c(
      "{.arg reliability} is keyed on {.field {cols$source}} and {.field flag}, but {.arg data} has no flag column.",
      "i" = "Add a {.field fao_flag} or {.field flag} column, or set {.code tie_break = list(quality_col = ...)}."
    ))
  }
  row_sd <- .cs_lookup_src_flag_sd(
    work[[cols$source]],
    work[[flag_col]],
    reliability,
    cols$source,
    default_sd
  )
  work$.cs_obs_sd <- row_sd
  list(
    work = work,
    row_sd = row_sd,
    options = list(sd_col = ".cs_obs_sd", conflict_z = conflict_z)
  )
}

.cs_apply_pool_results <- function(won, cols, include_uncertainty) {
  multi_or_na <- won$.pool_n_sources != 1L
  val_out <- as.numeric(won[[cols$value]])
  val_out[multi_or_na] <- won$.pool_value[multi_or_na]
  won[[cols$value]] <- val_out
  won[[cols$source]] <- won$.pool_sources
  won$.n_sources <- won$.pool_n_sources
  won$.method <- .cs_precision_method_src(
    won$.pool_n_sources,
    won$.cell_n_rows,
    won$.pool_conflict
  )
  won$method_consolidation <- rep("precision", nrow(won))
  if (include_uncertainty) {
    won$value_sd_log <- won$.pool_sd_log
    won$conflict_flag <- won$.pool_conflict
  }
  won
}

.cs_precision_method_src <- function(n_sources, cell_n_rows, conflict) {
  out <- rep("precision_pooled", length(n_sources))
  out[conflict] <- "precision_conflict"
  is_one <- n_sources == 1L
  out[is_one] <- "nonmissing"
  out[is_one & cell_n_rows == 1L] <- "sole_source"
  out[n_sources == 0L] <- "all_missing"
  out
}

.cs_attach_priority_unc <- function(
  won,
  work,
  cols,
  cell_keys,
  tie_break,
  reliability,
  conflict_z,
  source_correlation = NULL
) {
  pool_work <- .cs_filter_measure_pool(work, cell_keys, cols$value)
  sd_spec <- .cs_resolve_pool_sd(
    pool_work,
    cols,
    tie_break,
    reliability,
    conflict_z
  )
  pool_in <- sd_spec$work
  pool_in$.cs_row_sd <- sd_spec$row_sd
  corr_spec <- .cj4_parse_source_corr(source_correlation)

  pooled <- .tlcp_pool_precision_vec(
    pool_in = pool_in,
    cols = cols,
    cell_keys = cell_keys,
    conflict_z = conflict_z,
    corr_spec = corr_spec,
    select_template = FALSE
  )

  win_sd_spec <- .cs_resolve_pool_sd(
    won,
    cols,
    tie_break,
    reliability,
    conflict_z
  )
  val_num <- as.numeric(won[[cols$value]])
  win_sd <- win_sd_spec$row_sd
  win_sd[!is.finite(val_num)] <- NA_real_
  win_sd[is.finite(val_num) & val_num == 0] <- 0

  # Both `won` and `pool_in[pooled$template_idx, ]` are sorted by `cell_keys`,
  # and every cell in `won` appears in `pool_work` (since `.cs_filter_measure_pool`
  # only drops demoted rows when a clean row exists in the same cell).
  if (nrow(won) == length(pooled$conflict)) {
    conf_vec <- pooled$conflict
  } else {
    hit <- vctrs::vec_match(
      won[cell_keys],
      pool_in[pooled$template_idx, cell_keys, drop = FALSE]
    )
    conf_vec <- pooled$conflict[hit]
    conf_vec[is.na(conf_vec)] <- FALSE
  }
  won$value_sd_log <- win_sd
  won$conflict_flag <- conf_vec
  won
}

# --- Finalize -----------------------------------------------------------------

.cs_finalize <- function(
  won,
  data,
  cell_keys,
  mode,
  include_uncertainty,
  already_sorted = FALSE
) {
  won$source_rank <- won$.base_rank
  won$effective_rank <- won$.effective_rank
  won$measure_demoted <- won$.measure_demoted
  won$n_sources <- won$.n_sources
  won$method_source <- won$.method
  keep <- intersect(
    c(names(data), .cs_reserved_cols(mode, include_uncertainty)),
    names(won)
  )
  out <- won[keep]
  if (!already_sorted && nrow(out) > 1L) {
    out <- dplyr::arrange(out, dplyr::across(dplyr::all_of(cell_keys)))
  }
  out <- tibble::new_tibble(as.list(out), nrow = nrow(out))
  whep_carry_access(out, data)
}
