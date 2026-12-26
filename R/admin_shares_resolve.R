#' Resolve one source per container from the admin-shares table
#'
#' @description
#' Choose, for every `(polity_code, level, item_prod_code, year)` the
#' admin-shares table covers, the single source whose reported units set
#' the within-country shape, and record why it won. Operates on **observed**
#' rows only: gap filling is a separate step that runs after resolution, so
#' an `interpolated` or `carried` row here is an error, not an input. Legacy
#' `area_code` inputs are resolved once at Boundary 1 via
#' `.ensure_polity_key()`.
#'
#' The result is a list of five tibbles rather than one table with
#' attributes, because every piece is itself evidence a later task reads,
#' and an attribute does not survive a write to parquet or CSV.
#'
#' @section Precedence:
#' Within one candidate group -- `(polity_code, level, item_prod_code,
#' indicator_used, year)` -- each source is one candidate. Candidates are
#' ranked, best first, by:
#'
#' 1. **Override**: a source named for this container in `overrides` wins
#'    wherever it is a candidate, and every group it reaches is recorded
#'    `resolution_rule = "override"` -- including a group where the named
#'    source had no rival, so an override's footprint can be read off the
#'    coverage report. This is the per-country escape hatch the grain rule
#'    requires: an override may keep a coarser source over a finer one.
#' 2. **Grain**, finer first: `"admin1" < "admin2" < "admin3"`, compared
#'    through `match()` on that vocabulary, exactly as
#'    [admin_shares_schema()] declares it. Grain beats tier, under decision
#'    4 as amended at lock: public first at equal or finer grain, in-house
#'    where no public source of equal grain exists. So Spain keeps its 53
#'    NUTS-3 provinces (tier 2, `"admin2"`) over Eurostat's NUTS-2 (tier 1,
#'    `"admin1"`). A candidate reporting at several grains at once is
#'    ranked on its **coarsest**, and warns.
#' 3. **Tier**, lower first.
#' 4. **Run length**, longer first: the contiguous run of that source
#'    around that year, defined below.
#' 5. **Source name**, ascending in the C locale, with a warning naming the
#'    tied sources. This is the deterministic last resort, never a
#'    scientific rule.
#'
#' None of the five reads `value`, so a source consented to ship derived
#' shares only -- the Latin American panel of the *Shares-only rows*
#' section of [admin_shares_schema()] -- competes, wins and is carried on
#' exactly the same terms as a source shipping absolute areas. Its rows
#' arrive in `shares` still carrying `value = NA`; nothing here fills that
#' in, and nothing downstream may.
#'
#' Before any of that, the indicator in force is chosen per `(polity_code,
#' level, item_prod_code, year)` by decision 8's order of acceptance --
#' `"area_harvested"`, `"area_planted_or_sown"`, `"area_main"`,
#' `"area_cultivated"`, then `"production"` only where no area exists.
#' Rows of a losing indicator go to `dropped` with `drop_reason =
#' "indicator_precedence"`. `"yield"` is in the table's vocabulary but
#' never binds an allocation (a share of a ratio is not a share), so a
#' `"yield"` row is dropped as `"indicator_never_binds"`.
#'
#' @section Contiguous run:
#' The run length of source `s` at year `y` is the number of years in the
#' maximal block of **consecutive** years containing `y` in which `s`
#' supplies at least one row for the same `(polity_code, level,
#' item_prod_code, indicator_used)` -- the candidate group's columns except
#' `year`. So a source present in 1990:2000 has run length 11 at every one
#' of those years; if it is absent in 1997, its run length is 7 at 1996 and
#' 3 at 1998. The run is measured on the rows that actually reach ranking,
#' after `constraint_exclude` and after indicator precedence: a long run of production
#' years says nothing about the continuity of an area series, and a year
#' withheld for validation is not evidence of coverage.
#'
#' @section Seams:
#' One row per `(polity_code, level, item_prod_code)` series, seam year and
#' `seam_kind`:
#'
#' - `"start"`: the series' first resolved year. `value_to` is the source
#'   it starts on.
#' - `"source_switch"`, `"grain_switch"`, `"nuts_version_switch"`,
#'   `"indicator_switch"`: the resolved value differs from the previous
#'   **resolved** year of that series, which is the previous year present,
#'   not necessarily `year - 1`.
#' - `"coverage_change"`: the set of reporting units differs from the
#'   previous resolved year -- a unit entering or leaving reporting.
#'
#' A missing value and a present one count as a change; two missing values
#' do not.
#'
#' @section Coverage report:
#' One row per `(polity_code, level, item_prod_code, year)`, carrying the
#' resolved source, tier, grain, indicator, NUTS version and rule, the
#' number of reporting units, the units themselves as a `"|"`-joined string
#' of `level_polity_code` sorted in the C locale (a string, not a
#' list-column, so the table writes to parquet and CSV unchanged;
#' unresolved units appear as `"<NA>"` and count as one member), and
#' `coverage_change`, and `not_shipped`, which marks resolved rows whose
#' source family is withheld from the pin board (T23).
#'
#' @param shares Admin-shares table, conforming to [admin_shares_schema()]
#'   (keyed on `polity_code`, or legacy `area_code` resolved at entry via
#'   `.ensure_polity_key()`) except that `source` joins the key: a multi-source
#'   union is exactly what resolution consumes, and the contract's key holds
#'   within one source. Every row must have `treatment_year == "observed"` and
#'   must carry `value`, `share` or both; a row with neither aborts with class
#'   `whep_error_admin_no_measure`, and a non-finite `value` or `share`
#'   with class `whep_error_admin_nonfinite`.
#' @param overrides Optional tibble of forced choices, with columns
#'   `polity_code` (or legacy `area_code`), `source` and optionally
#'   `item_prod_code` (`NA`, or the column absent, means every item of that
#'   container). An item-specific row beats a container-wide one. A row that
#'   never forces a winner warns.
#' @param not_shipped Character vector of `source` labels whose family is
#'   withheld from the pin board (plan T23/T24); the coverage report flags
#'   every resolved row whose source is one of them. Empty by default.
#' @param constraint_exclude Optional named list of years to withhold, keyed by
#'   `polity_code` (such as `list("USA-1959-2025" = 1961:1989)`) or legacy
#'   `area_code` as a character name (such as `list("840" = 1961:1989)`).
#'   Those container-years leave the constraint set and are returned in
#'   `excluded`, never silently dropped. This is the leave-years-out
#'   validation switch.
#'
#' @return A list of five tibbles:
#'
#' - `shares`: the winning rows, each exactly as supplied plus
#'   `resolved_source`, `resolved_tier`, `resolved_grain` and
#'   `resolution_rule` (one of `"override"`, `"grain"`, `"tier"`,
#'   `"run_length"`, `"source_name"`, `"single_candidate"`).
#' - `seams`: the seam list described above.
#' - `coverage`: the coverage report described above.
#' - `excluded`: the rows `constraint_exclude` withheld, in the input's shape.
#' - `dropped`: the losing rows, in the input's shape plus `drop_reason`
#'   (`"indicator_never_binds"`, `"indicator_precedence"`, `"override"`,
#'   `"grain"`, `"tier"`, `"run_length"`, `"source_name"`).
#'
#' Every input row appears in exactly one of `shares`, `excluded` and
#' `dropped`.
#'
#' @export
#'
#' @examples
#' # Spain 2010: Eurostat NUTS-2 (tier 1, admin1) against the in-house
#' # NUTS-3 provinces (tier 2, admin2). Grain beats tier, so tier 2 wins.
#' rows <- tibble::tibble(
#'   polity_code = "ESP-1800-2025",
#'   level_polity_code = c("ES-N2-A", "ES-N2-B", "ES-N3-1", "ES-N3-2"),
#'   level = 1L,
#'   item_prod_code = 15L,
#'   indicator_used = "area_harvested",
#'   year = 2010L,
#'   value = c(100, 200, 120, 180),
#'   share = c(1 / 3, 2 / 3, 0.4, 0.6),
#'   source = rep(c("Eurostat_apro_cpshr", "ES_provinces"), each = 2),
#'   tier = rep(c(1L, 2L), each = 2),
#'   grain = rep(c("admin1", "admin2"), each = 2),
#'   concept_break = FALSE,
#'   nuts_version = rep(c("2021", "2016"), each = 2),
#'   source_native_id = NA_character_,
#'   source_native_name = NA_character_,
#'   source_id = rep(c("Eurostat_apro_cpshr", "ES_provinces"), each = 2),
#'   source_version = NA_character_,
#'   recorded_at = "2026-01-01T00:00:00Z",
#'   treatment_year = "observed",
#'   value_flag = NA_character_
#' )
#' resolved <- resolve_admin_shares(rows)
#' resolved$coverage
#' resolved$dropped
resolve_admin_shares <- function(
  shares,
  overrides = NULL,
  constraint_exclude = NULL,
  not_shipped = character()
) {
  shares_in <- shares
  overrides_in <- overrides
  input <- .assert_resolvable_shares(shares)
  overrides <- .parse_admin_overrides(overrides, input$area_map)
  split <- .split_excluded_shares(
    input$shares,
    constraint_exclude,
    legacy_area = input$legacy_area
  )
  by_indicator <- .apply_indicator_precedence(split$kept)
  ranked <- .rank_admin_candidates(by_indicator$kept, overrides)
  coverage <- .admin_coverage_report(ranked$winners, not_shipped)

  result <- list(
    shares = ranked$winners,
    seams = .admin_seam_list(coverage),
    coverage = coverage,
    excluded = split$excluded,
    dropped = dplyr::bind_rows(by_indicator$dropped, ranked$dropped)
  )
  if (input$legacy_area) {
    result <- .admin_project_result(result, input$area_map)
  }
  lapply(result, \(tbl) whep_carry_access(tbl, shares_in, overrides_in))
}

# Vocabularies and keys --------------------------------------------------

# Ascending fineness, the order [admin_shares_schema()] declares for
# `grain`. Compared through `match()` because the schema stores `grain` as
# character: `check_table_schema()` has no ordered-factor type.
.admin_grain_levels <- function() {
  c("admin1", "admin2", "admin3")
}

.admin_grain_rank <- function(grain) {
  match(grain, .admin_grain_levels())
}

# Decision 8 (plan, "Decisions", signed off at lock 2026-09-02): the order
# in which indicators are accepted as the binding constraint. "yield" is in
# the table's vocabulary but absent here on purpose -- the plan makes the
# yield contrast a reconciliation diagnostic, "never the allocation".
.admin_indicator_order <- function() {
  c(
    "area_harvested",
    "area_planted_or_sown",
    "area_main",
    "area_cultivated",
    "production",
    # The livestock measure. It never competes with a crop indicator for the
    # same rank: the candidate group below keys on `item_prod_code` AND
    # `species_group`, and a row carries exactly one of them, so a livestock
    # row and a crop row are never in one group. It is here because a measure
    # absent from this order has no rank at all, and `match()` would return
    # `NA` for every livestock row.
    "head_count"
  )
}

.admin_group_cols <- function() {
  c(
    "polity_code",
    "level",
    "item_prod_code",
    "species_group",
    "indicator_used",
    "year"
  )
}

.admin_run_cols <- function() {
  c(
    "polity_code",
    "level",
    "item_prod_code",
    "species_group",
    "indicator_used"
  )
}

.admin_series_cols <- function() {
  c("polity_code", "level", "item_prod_code", "species_group")
}

# Input validation -------------------------------------------------------

.admin_is_legacy_area <- function(df) {
  is.data.frame(df) &&
    !rlang::has_name(df, "polity_code") &&
    !rlang::has_name(df, "reporting_polity_code") &&
    rlang::has_name(df, "area_code")
}

.admin_as_clean_tibble <- function(x) {
  src <- x
  if (inherits(x, "data.table")) {
    x <- data.table::copy(x)
  }
  cols <- .subset(x, seq_along(x))
  names(cols) <- names(x)
  tibble::new_tibble(cols, nrow = nrow(x)) |>
    whep_carry_access(src)
}

# Boundary-1 territorial key normaliser shared by the admin-shares subsystem:
# trusts native `polity_code`, promotes `reporting_polity_code`, or resolves
# legacy `(area_code, year_col)` once via `.ensure_polity_key()`. Synthetic /
# unmapped integer container codes keep a deterministic `"AREA-<code>"` token
# so distinct fixtures never collide on `NA`.
.admin_to_polity <- function(df, year_col = "year", drop_area = TRUE) {
  out <- .admin_as_clean_tibble(.ensure_polity_key(df, year_col = year_col))
  raw_area <- out[["area_code"]]
  if (!is.null(raw_area) && nrow(out) > 0L) {
    unmapped <- is.na(out$polity_code) & !is.na(raw_area)
    if (any(unmapped)) {
      out$polity_code[unmapped] <- paste0(
        "AREA-",
        as.integer(raw_area[unmapped])
      )
    }
  }
  if (drop_area) {
    return(dplyr::select(out, -dplyr::any_of("area_code")))
  }
  out
}

.admin_area_map <- function(df) {
  raw <- df[["area_code"]]
  if (is.null(raw) || length(raw) == 0L) {
    return(stats::setNames(integer(), character()))
  }
  keep <- !duplicated(df$polity_code)
  stats::setNames(as.integer(raw[keep]), as.character(df$polity_code[keep]))
}

.admin_project_legacy_area <- function(tbl, area_map) {
  if (!rlang::has_name(tbl, "polity_code")) {
    return(tbl)
  }
  pos <- match("polity_code", names(tbl))
  codes <- if (nrow(tbl) == 0L) {
    integer()
  } else {
    unname(area_map[tbl$polity_code])
  }
  tbl |>
    dplyr::mutate(area_code = as.integer(codes)) |>
    dplyr::relocate("area_code", .before = dplyr::all_of(pos)) |>
    dplyr::select(-"polity_code")
}

.admin_project_result <- function(result, area_map) {
  purrr::map(result, \(tbl) .admin_project_legacy_area(tbl, area_map))
}

.admin_prepend_geo <- function(proto, geo_col = "polity_code") {
  empty_col <- if (identical(geo_col, "polity_code")) character() else integer()
  proto[[geo_col]] <- empty_col
  dplyr::relocate(proto, dplyr::all_of(geo_col), .before = 1L)
}

.admin_resolve_schema_base <- function(geo_col = "polity_code") {
  schema <- admin_shares_schema()
  if (identical(geo_col, "polity_code")) {
    schema$columns <- purrr::map(schema$columns, function(col) {
      if (identical(col$name, "area_code")) {
        list(name = "polity_code", type = "character", allow_missing = FALSE)
      } else {
        col
      }
    })
    schema$key <- replace(schema$key, schema$key == "area_code", "polity_code")
  }
  schema
}

# The contract keyed on `source` as well: within one source the contract's
# key holds, and a multi-source union is what resolution exists to consume.
.admin_resolve_schema <- function(geo_col = "polity_code") {
  schema <- .admin_resolve_schema_base(geo_col)
  schema$key <- c(schema$key, "source")
  schema
}

.admin_shares_proto <- function(geo_col = "polity_code") {
  empty_table_from_schema(.admin_resolve_schema_base(geo_col))
}

.assert_resolvable_shares <- function(shares) {
  if (!is.data.frame(shares)) {
    cli::cli_abort(
      "{.arg shares} must be a data frame, not
       {.obj_type_friendly {shares}}.",
      class = "whep_error_admin_resolve_input"
    )
  }
  shares <- .admin_as_clean_tibble(shares)
  legacy_area <- .admin_is_legacy_area(shares)
  geo_col <- if (legacy_area) "area_code" else "polity_code"
  if (
    !legacy_area &&
      !rlang::has_name(shares, "polity_code") &&
      rlang::has_name(shares, "reporting_polity_code")
  ) {
    shares <- dplyr::rename(shares, polity_code = "reporting_polity_code")
  }
  # COMPLETED BEFORE IT IS ASSERTED, the order `ensure_admin_shares()` uses.
  # The two disagreed: this one validated the caller's raw table, so a
  # producer had to supply every optional column by hand or fail on presence
  # rather than on content. Widening the contract for livestock made that
  # visible -- a crop table that says nothing about `species_group` is a
  # complete crop table, not a malformed one. A column the schema requires to
  # carry a value still fails, one line later, on the value.
  completed <- .admin_fill_added_columns(shares)
  if (rlang::has_name(completed, "polity_code")) {
    completed <- dplyr::relocate(completed, "polity_code", .before = 1L)
  }
  assert_table_schema(
    completed,
    .admin_resolve_schema(geo_col),
    arg = "shares"
  )
  .abort_unobserved_shares(completed)
  # The contract's cross-column rule, which no schema specification can
  # carry: `value` may be missing where `share` is present (the consented
  # shares-only case), but a row with neither measurement constrains
  # nothing and must not be ranked as though it did. A non-finite
  # measurement is refused with it -- `is.na(NaN)` is `TRUE`, so a 0/0
  # artefact would enter resolution as a consented shares-only row.
  .abort_nonfinite_admin_rows(completed, arg = "shares")
  .abort_measureless_admin_rows(completed, arg = "shares")
  .abort_itemless_admin_rows(completed, arg = "shares")
  resolved <- .admin_to_polity(completed, year_col = "year", drop_area = FALSE)
  area_map <- if (legacy_area) .admin_area_map(resolved) else NULL
  native <- resolved |>
    dplyr::relocate("polity_code", .before = 1L) |>
    dplyr::select(-dplyr::any_of("area_code"))
  list(shares = native, legacy_area = legacy_area, area_map = area_map)
}

.abort_unobserved_shares <- function(shares) {
  treatment <- shares$treatment_year
  other <- sort(unique(treatment[treatment != "observed"]))
  if (length(other) == 0L) {
    return(invisible(NULL))
  }
  cli::cli_abort(
    c(
      "{.arg shares} must hold observed rows only.",
      "x" = "{.field treatment_year} also takes {.val {other}}.",
      "i" = "Gap filling runs after resolution, never as an input to it."
    ),
    class = "whep_error_admin_not_observed"
  )
}

# Exclusion --------------------------------------------------------------

.split_excluded_shares <- function(
  shares,
  constraint_exclude,
  legacy_area = FALSE
) {
  key <- if (legacy_area) "area_code" else "polity_code"
  withheld <- .parse_exclude_years(constraint_exclude, key = key)
  if (nrow(withheld) == 0L) {
    return(list(kept = shares, excluded = shares[0L, ]))
  }
  if (legacy_area) {
    withheld <- .admin_to_polity(withheld, year_col = "year") |>
      dplyr::select("polity_code", "year") |>
      dplyr::distinct()
  }
  keys <- c("polity_code", "year")
  w_dt <- data.table::as.data.table(as.list(withheld)[keys])
  sh_dt <- data.table::as.data.table(as.list(shares)[keys])
  m <- w_dt[sh_dt, on = keys, which = TRUE]
  excl <- !is.na(m)
  list(
    kept = shares[!excl, , drop = FALSE],
    excluded = shares[excl, , drop = FALSE]
  )
}

.parse_exclude_years <- function(constraint_exclude, key = "area_code") {
  # An empty list is a caller withholding nothing, not a malformed
  # argument: a configuration that builds the list programmatically will
  # hand one over whenever no container is being held out.
  if (
    is.null(constraint_exclude) ||
      (is.list(constraint_exclude) && length(constraint_exclude) == 0L)
  ) {
    return(.admin_prepend_geo(tibble::tibble(year = integer()), key))
  }
  .abort_bad_exclude_shape(constraint_exclude, key)
  if (identical(key, "polity_code")) {
    codes <- names(constraint_exclude)
    return(
      purrr::map2(codes, constraint_exclude, .admin_exclude_polity_rows) |>
        dplyr::bind_rows() |>
        dplyr::distinct()
    )
  }
  nms <- names(constraint_exclude)
  nums <- suppressWarnings(as.numeric(nms))
  valid <- grepl("^[+-]?[0-9]+$", trimws(nms)) &
    !is.na(nums) &
    is.finite(nums) &
    abs(nums) <= .Machine$integer.max
  if (!all(valid)) {
    cli::cli_abort(
      c(
        "{.arg constraint_exclude} must be keyed by {.field area_code}.",
        "x" = "{.val {nms[!valid]}} {?is/are} not a whole
               number."
      ),
      class = "whep_error_admin_exclude"
    )
  }
  codes <- as.integer(nums)
  purrr::map2(codes, constraint_exclude, .admin_exclude_rows) |>
    dplyr::bind_rows() |>
    dplyr::distinct()
}

.abort_bad_exclude_shape <- function(constraint_exclude, key = "area_code") {
  named <- is.list(constraint_exclude) &&
    !is.null(names(constraint_exclude)) &&
    !any(
      is.na(names(constraint_exclude)) |
        !nzchar(trimws(names(constraint_exclude)))
    )
  if (named) {
    return(invisible(NULL))
  }
  example <- if (identical(key, "polity_code")) {
    "list(\"USA-1959-2025\" = 1961:1989)"
  } else {
    "list(\"840\" = 1961:1989)"
  }
  cli::cli_abort(
    c(
      "{.arg constraint_exclude} must be a list named by {.field {key}}.",
      "i" = "For example {.code {example}}."
    ),
    class = "whep_error_admin_exclude"
  )
}

.admin_exclude_rows <- function(code, years) {
  .abort_bad_exclude_years(code, years)
  tibble::tibble(area_code = as.integer(code), year = as.integer(years))
}

.admin_exclude_polity_rows <- function(code, years) {
  .abort_bad_exclude_years(code, years)
  tibble::tibble(polity_code = as.character(code), year = as.integer(years))
}

.abort_bad_exclude_years <- function(code, years) {
  whole <- is.numeric(years) &&
    !anyNA(years) &&
    all(is.finite(years)) &&
    all(abs(years) <= .Machine$integer.max) &&
    all(years == trunc(years))
  if (whole) {
    return(invisible(NULL))
  }
  cli::cli_abort(
    c(
      "Each {.arg constraint_exclude} element must be whole years.",
      "x" = "Container {.val {code}} was given
             {.obj_type_friendly {years}}."
    ),
    class = "whep_error_admin_exclude"
  )
}

# Indicator precedence ---------------------------------------------------

.apply_indicator_precedence <- function(shares) {
  if (nrow(shares) == 0L) {
    return(list(
      kept = shares,
      dropped = .dropped_shares_prototype("polity_code")
    ))
  }
  accepted <- .admin_indicator_order()
  ind_rank <- match(shares$indicator_used, accepted)
  nev_idx <- which(is.na(ind_rank))
  acc_idx <- which(!is.na(ind_rank))
  if (length(acc_idx) == 0L) {
    dropped <- shares
    dropped$drop_reason <- rep("indicator_never_binds", nrow(shares))
    return(list(kept = shares[0L, , drop = FALSE], dropped = dropped))
  }

  by_cols <- c(.admin_series_cols(), "year")
  dt <- data.table::as.data.table(as.list(shares[
    acc_idx,
    by_cols,
    drop = FALSE
  ]))
  data.table::set(dt, j = "indicator_rank", value = ind_rank[acc_idx])
  mins <- dt[,
    lapply(.SD, min),
    by = by_cols,
    .SDcols = "indicator_rank"
  ]
  m <- mins[dt[, by_cols, with = FALSE], on = by_cols, which = TRUE]
  keep_acc <- ind_rank[acc_idx] == mins$indicator_rank[m]
  kept_idx <- acc_idx[keep_acc]
  drop_prec_idx <- acc_idx[!keep_acc]

  drop_idx <- c(nev_idx, drop_prec_idx)
  dropped <- shares[drop_idx, , drop = FALSE]
  dropped$drop_reason <- c(
    rep("indicator_never_binds", length(nev_idx)),
    rep("indicator_precedence", length(drop_prec_idx))
  )
  list(kept = shares[kept_idx, , drop = FALSE], dropped = dropped)
}

# Candidate ranking ------------------------------------------------------

.rank_admin_candidates <- function(shares, overrides) {
  if (nrow(shares) == 0L) {
    return(list(
      winners = .resolved_shares_prototype("polity_code"),
      dropped = .dropped_shares_prototype("polity_code")
    ))
  }
  ranked <- shares |>
    .admin_candidate_table() |>
    .match_admin_overrides(overrides) |>
    .add_admin_run_lengths() |>
    .rank_candidate_groups()
  .warn_admin_name_ties(ranked)
  .warn_unused_overrides(ranked, overrides)
  .split_admin_winners(shares, ranked)
}

# One row per candidate group and source. `tier` is a property of the
# source, so more than one within a candidate is a contradiction in the
# input, not something to resolve; `grain` may legitimately vary, and is
# summarised to the candidate's coarsest (see the file header).
.admin_candidate_table <- function(shares) {
  grp_cols <- c(.admin_group_cols(), "source")
  dt <- data.table::as.data.table(as.list(shares)[grp_cols])
  g_rank <- .admin_grain_rank(shares$grain)
  t_val <- shares$tier
  data.table::set(dt, j = "grain_rank", value = g_rank)
  data.table::set(dt, j = "n_grains", value = g_rank)
  data.table::set(dt, j = "tier", value = t_val)
  data.table::set(dt, j = "n_tiers", value = t_val)

  cand <- dt[,
    list(
      grain_rank = min(grain_rank),
      n_grains = max(n_grains),
      tier = min(tier),
      n_tiers = max(n_tiers)
    ),
    by = grp_cols
  ]
  .abort_mixed_candidate_tier_dt(cand)
  .warn_mixed_candidate_grain_dt(cand)
  data.table::set(cand, j = c("n_tiers", "n_grains"), value = NULL)
  tibble::new_tibble(as.list(cand), nrow = nrow(cand))
}

.abort_mixed_candidate_tier_dt <- function(candidates) {
  bad <- candidates$n_tiers != candidates$tier
  if (!any(bad)) {
    return(invisible(NULL))
  }
  sources <- sort(unique(candidates$source[bad]), method = "radix")
  cli::cli_abort(
    c(
      "Each source must carry one {.field tier} per candidate group.",
      "x" = "{.val {sources}} carr{?ies/y} more than one.",
      "i" = "A tier is a property of the source, not of the row."
    ),
    class = "whep_error_admin_tier_conflict"
  )
}

.warn_mixed_candidate_grain_dt <- function(candidates) {
  bad <- candidates$n_grains != candidates$grain_rank
  if (!any(bad)) {
    return(invisible(NULL))
  }
  sources <- sort(unique(candidates$source[bad]), method = "radix")
  cli::cli_warn(c(
    "{sum(bad)} candidate{?s} report{?s/} at more than one grain.",
    "i" = "{.val {sources}} {?is/are} ranked on the coarsest grain
           reported; the finer units are kept, not dropped."
  ))
}

# `run_id` increments whenever the year gap to the previous row of the same
# source is not 1, so the rows sharing a `run_id` are exactly one maximal
# block of consecutive years. The arrange is load-bearing: `diff()` reads
# the rows in the order it finds them.
.add_admin_run_lengths <- function(candidates) {
  dt <- data.table::as.data.table(candidates)
  n <- nrow(dt)
  if (n == 0L) {
    data.table::set(dt, j = "run_length", value = integer(0L))
    return(tibble::new_tibble(as.list(dt), nrow = 0L))
  }
  run_src_cols <- c(.admin_run_cols(), "source")
  data.table::setorderv(dt, c(run_src_cols, "year"), na.last = TRUE)
  grp_id <- data.table::rleidv(dt, cols = run_src_cols)
  yr <- dt$year
  if (n == 1L) {
    run_len <- 1L
  } else {
    gap <- (yr[-1L] - yr[-n]) != 1L
    gap[is.na(gap)] <- TRUE
    new_run <- c(TRUE, (grp_id[-1L] != grp_id[-n]) | gap)
    run_id <- cumsum(new_run)
    run_len <- as.integer(tabulate(run_id)[run_id])
  }
  data.table::set(dt, j = "run_length", value = run_len)
  tibble::new_tibble(as.list(dt), nrow = n)
}

.rank_candidate_groups <- function(candidates) {
  dt <- data.table::as.data.table(candidates)
  n <- nrow(dt)
  if (n == 0L) {
    data.table::set(dt, j = "candidate_rank", value = integer(0L))
    data.table::set(dt, j = "resolution_rule", value = character(0L))
    data.table::set(dt, j = "drop_reason", value = character(0L))
    data.table::set(dt, j = "tied_top", value = logical(0L))
    return(tibble::new_tibble(as.list(dt), nrow = 0L))
  }
  grp_cols <- .admin_group_cols()
  sort_cols <- c(
    grp_cols,
    "forced",
    "grain_rank",
    "tier",
    "run_length",
    "source"
  )
  sort_ord <- c(1L, 1L, 1L, 1L, 1L, 1L, -1L, -1L, 1L, -1L, 1L)
  data.table::setorderv(dt, sort_cols, order = sort_ord, na.last = TRUE)

  grp_id <- data.table::rleidv(dt, cols = grp_cols)
  is_first <- if (n == 1L) TRUE else c(TRUE, grp_id[-1L] != grp_id[-n])
  first_idx <- which(is_first)
  n_grps <- length(first_idx)
  grp_size <- diff(c(first_idx, n + 1L))
  cand_rank <- seq_len(n) - first_idx[grp_id] + 1L

  forced <- dt$forced
  grain_rank <- dt$grain_rank
  tier <- dt$tier
  run_length <- dt$run_length

  w_f <- forced[first_idx]
  w_g <- grain_rank[first_idx]
  w_t <- tier[first_idx]
  w_r <- run_length[first_idx]

  rule_g <- rep("single_candidate", n_grps)
  multi <- grp_size > 1L
  if (any(multi)) {
    sec <- first_idx[multi] + 1L
    m_rule <- rep("source_name", sum(multi))
    m_rule[w_r[multi] > run_length[sec]] <- "run_length"
    m_rule[w_t[multi] < tier[sec]] <- "tier"
    m_rule[w_g[multi] > grain_rank[sec]] <- "grain"
    rule_g[multi] <- m_rule
  }
  rule_g[w_f] <- "override"

  w_f_row <- w_f[grp_id]
  w_g_row <- w_g[grp_id]
  w_t_row <- w_t[grp_id]
  w_r_row <- w_r[grp_id]

  drop_reason <- rep("source_name", n)
  drop_reason[run_length < w_r_row] <- "run_length"
  drop_reason[tier > w_t_row] <- "tier"
  drop_reason[grain_rank < w_g_row] <- "grain"
  drop_reason[w_f_row] <- "override"

  tied_top <- grain_rank == w_g_row &
    tier == w_t_row &
    run_length == w_r_row

  data.table::set(dt, j = "candidate_rank", value = cand_rank)
  data.table::set(dt, j = "resolution_rule", value = rule_g[grp_id])
  data.table::set(dt, j = "drop_reason", value = drop_reason)
  data.table::set(dt, j = "tied_top", value = tied_top)
  tibble::new_tibble(as.list(dt), nrow = n)
}

.split_admin_winners <- function(shares, ranked) {
  keys <- c(.admin_group_cols(), "source")
  r_cols <- c(keys, "candidate_rank", "resolution_rule", "drop_reason")
  r_dt <- data.table::as.data.table(as.list(ranked)[r_cols])
  s_keys <- data.table::as.data.table(as.list(shares)[keys])
  m <- r_dt[s_keys, on = keys, which = TRUE]
  ranks <- r_dt$candidate_rank[m]
  win_idx <- which(!is.na(ranks) & ranks == 1L)
  drop_idx <- which(!is.na(ranks) & ranks > 1L)

  winners <- shares[win_idx, , drop = FALSE]
  winners$resolved_source <- winners$source
  winners$resolved_tier <- winners$tier
  winners$resolved_grain <- winners$grain
  winners$resolution_rule <- r_dt$resolution_rule[m[win_idx]]

  dropped <- shares[drop_idx, , drop = FALSE]
  dropped$drop_reason <- r_dt$drop_reason[m[drop_idx]]

  list(winners = winners, dropped = dropped)
}

# Overrides --------------------------------------------------------------

.parse_admin_overrides <- function(overrides, area_map = NULL) {
  prototype <- tibble::tibble(
    polity_code = character(),
    item_prod_code = integer(),
    source = character(),
    override_id = integer()
  )
  if (is.null(overrides)) {
    return(prototype)
  }
  geo_col <- .abort_bad_override_shape(overrides)
  if (identical(geo_col, "area_code") && is.null(area_map)) {
    cli::cli_abort(
      c(
        "{.arg overrides} uses legacy {.field area_code} while {.arg shares}
         uses native {.field polity_code}.",
        "i" = "Key {.arg overrides} on {.field polity_code} to match
               {.arg shares}."
      ),
      class = "whep_error_admin_overrides"
    )
  }
  raw_proto <- .admin_prepend_geo(
    tibble::tibble(item_prod_code = integer(), source = character()),
    geo_col
  )
  parsed <- overrides |>
    .admin_as_clean_tibble() |>
    ensure_columns(raw_proto, extra = "drop") |>
    dplyr::distinct()
  .abort_bad_override_values(parsed, geo_col)
  if (identical(geo_col, "polity_code")) {
    return(dplyr::mutate(parsed, override_id = dplyr::row_number()))
  }
  .admin_expand_overrides(parsed, area_map)
}

.abort_bad_override_shape <- function(overrides) {
  has_polity <- is.data.frame(overrides) &&
    all(rlang::has_name(overrides, c("polity_code", "source")))
  if (has_polity) {
    return("polity_code")
  }
  has_area <- is.data.frame(overrides) &&
    all(rlang::has_name(overrides, c("area_code", "source")))
  if (has_area) {
    return("area_code")
  }
  cli::cli_abort(
    c(
      "{.arg overrides} must be a table with {.field polity_code} (or legacy
       {.field area_code}) and {.field source}.",
      "i" = "{.field item_prod_code} is optional; absent or missing means
             every item of that container."
    ),
    class = "whep_error_admin_overrides"
  )
}

.abort_bad_override_values <- function(overrides, geo_col = "polity_code") {
  incomplete <- is.na(overrides[[geo_col]]) | is.na(overrides$source)
  # `duplicated()` rather than a grouped count: this is a key check on a
  # user-supplied policy table, not an aggregation of data, and a grouped
  # count would put a year-free territorial grouping on the whep#669
  # ledger for something that reads no value.
  repeated <- duplicated(overrides[, c(geo_col, "item_prod_code")])
  if (!any(incomplete) && !any(repeated)) {
    return(invisible(NULL))
  }
  cli::cli_abort(
    c(
      "{.arg overrides} must name one source per container and item.",
      "x" = "{sum(incomplete)} row{?s} miss{?es/} {.field {geo_col}} or
             {.field source}.",
      "x" = "{sum(repeated)} row{?s} repeat{?s/} a container-item pair."
    ),
    class = "whep_error_admin_overrides"
  )
}

.admin_expand_overrides <- function(parsed, area_map) {
  if (nrow(parsed) == 0L) {
    return(tibble::tibble(
      polity_code = character(),
      item_prod_code = integer(),
      source = character(),
      override_id = integer()
    ))
  }
  numbered <- dplyr::mutate(parsed, override_id = dplyr::row_number())
  rows <- purrr::pmap(
    list(
      numbered[[1L]],
      numbered$item_prod_code,
      numbered$source,
      numbered$override_id
    ),
    function(code, item, src, oid) {
      matched <- if (length(area_map) > 0L) {
        names(area_map)[area_map == as.integer(code)]
      } else {
        character()
      }
      if (length(matched) == 0L) {
        matched <- paste0("AREA-", as.integer(code))
      }
      tibble::tibble(
        polity_code = matched,
        item_prod_code = rep(as.integer(item), length(matched)),
        source = rep(as.character(src), length(matched)),
        override_id = rep(as.integer(oid), length(matched))
      )
    }
  )
  purrr::list_rbind(rows)
}

.match_admin_overrides <- function(candidates, overrides) {
  specific <- overrides |>
    dplyr::filter(!is.na(item_prod_code)) |>
    dplyr::select(
      polity_code,
      item_prod_code,
      forced_source = source,
      override_id
    )
  general <- overrides |>
    dplyr::filter(is.na(item_prod_code)) |>
    dplyr::select(
      polity_code,
      forced_source_all = source,
      override_id_all = override_id
    )

  candidates |>
    dplyr::left_join(
      specific,
      by = c("polity_code", "item_prod_code"),
      relationship = "many-to-one"
    ) |>
    dplyr::left_join(
      general,
      by = "polity_code",
      relationship = "many-to-one"
    ) |>
    dplyr::mutate(
      override_id = dplyr::coalesce(override_id, override_id_all),
      forced_source = dplyr::coalesce(forced_source, forced_source_all),
      forced = !is.na(forced_source) & source == forced_source
    ) |>
    dplyr::select(-forced_source_all, -override_id_all)
}

.warn_unused_overrides <- function(ranked, overrides) {
  used <- unique(ranked$override_id[
    ranked$candidate_rank == 1L & ranked$forced
  ])
  unused <- overrides[!overrides$override_id %in% used, , drop = FALSE]
  unused <- unused[!duplicated(unused$override_id), , drop = FALSE]
  if (nrow(unused) == 0L) {
    return(invisible(NULL))
  }
  cli::cli_warn(c(
    "{nrow(unused)} {.arg overrides} row{?s} forced no winner.",
    "i" = "Container{?s}: {.val {unique(unused$polity_code)}}.",
    "i" = "Source{?s}: {.val {unique(unused$source)}}.",
    "i" = "Either the source is no candidate there, or a more specific
           override covers it."
  ))
}

.warn_admin_name_ties <- function(ranked) {
  tied <- dplyr::filter(ranked, resolution_rule == "source_name" & tied_top)
  if (nrow(tied) == 0L) {
    return(invisible(NULL))
  }
  groups <- dplyr::distinct(
    tied,
    dplyr::pick(dplyr::all_of(.admin_group_cols()))
  )
  sources <- sort(unique(tied$source), method = "radix")
  cli::cli_warn(c(
    "{nrow(groups)} candidate group{?s} tied on grain, tier and run
     length.",
    "i" = "Broken by source name, keeping the first of {.val {sources}}.",
    "i" = "This is determinism, not evidence: an override settles it."
  ))
}

# Coverage and seams -----------------------------------------------------

.admin_coverage_report <- function(winners, not_shipped = character()) {
  not_shipped <- as.character(not_shipped)
  n <- nrow(winners)
  if (n == 0L) {
    return(.admin_coverage_prototype("polity_code"))
  }

  grp_cols <- c(.admin_series_cols(), "year")
  grp_id <- vctrs::vec_group_id(winners[grp_cols])
  first_row <- which(!duplicated(grp_id))
  n_grps <- length(first_row)

  tier_v <- winners$resolved_tier
  tier_first <- tier_v[first_row]
  if (all(tier_v == tier_first[grp_id])) {
    res_tier <- tier_first
  } else {
    tier_dt <- data.table::data.table(.g = grp_id, resolved_tier = tier_v)
    tier_agg <- tier_dt[,
      lapply(.SD, min),
      by = ".g",
      .SDcols = "resolved_tier"
    ]
    res_tier <- tier_agg$resolved_tier[match(seq_len(n_grps), tier_agg[[".g"]])]
  }

  res_source <- .admin_collapse_unique_vec(
    winners$resolved_source,
    grp_id,
    first_row,
    n_grps
  )
  res_grain <- .admin_collapse_unique_vec(
    winners$resolved_grain,
    grp_id,
    first_row,
    n_grps
  )
  res_ind <- .admin_collapse_unique_vec(
    winners$indicator_used,
    grp_id,
    first_row,
    n_grps
  )
  res_nuts <- .admin_collapse_unique_vec(
    winners$nuts_version,
    grp_id,
    first_row,
    n_grps
  )
  res_rule <- .admin_collapse_unique_vec(
    winners$resolution_rule,
    grp_id,
    first_row,
    n_grps
  )

  raw_u <- as.character(winners$level_polity_code)
  has_lit_na <- any(raw_u == "<NA>", na.rm = TRUE)
  u_chr <- raw_u
  u_chr[is.na(u_chr)] <- "<NA>"
  ord_u <- order(grp_id, u_chr, method = "radix")
  g_s <- grp_id[ord_u]
  u_s <- u_chr[ord_u]
  keep_u <- if (n == 1L) {
    TRUE
  } else {
    c(TRUE, g_s[-1L] != g_s[-n] | u_s[-1L] != u_s[-n])
  }
  g_d <- g_s[keep_u]
  u_d <- u_s[keep_u]
  n_units <- as.integer(tabulate(g_d, nbins = n_grps))
  if (has_lit_na) {
    # Both literal `"<NA>"` and missing `NA` in one group count as two distinct
    # `level_polity_code` values under `dplyr::n_distinct()`.
    has_na_g <- logical(n_grps)
    has_na_g[grp_id[is.na(raw_u)]] <- TRUE
    has_lit_g <- logical(n_grps)
    has_lit_g[grp_id[!is.na(raw_u) & raw_u == "<NA>"]] <- TRUE
    n_units <- n_units + as.integer(has_na_g & has_lit_g)
  }
  rep_units <- unname(vapply(
    split(u_d, g_d),
    stringi::stri_flatten,
    character(1L),
    collapse = "|"
  ))

  cov_cols <- list(
    polity_code = winners$polity_code[first_row],
    level = winners$level[first_row],
    item_prod_code = winners$item_prod_code[first_row],
    species_group = winners$species_group[first_row],
    year = winners$year[first_row],
    resolved_source = res_source,
    resolved_tier = res_tier,
    resolved_grain = res_grain,
    resolved_indicator = res_ind,
    resolved_nuts_version = res_nuts,
    resolution_rule = res_rule,
    n_units_reporting = n_units,
    reporting_units = rep_units
  )
  ord_cov <- order(
    cov_cols$polity_code,
    cov_cols$level,
    cov_cols$item_prod_code,
    cov_cols$species_group,
    cov_cols$year,
    method = "radix"
  )
  cov_cols <- lapply(cov_cols, `[`, ord_cov)
  m <- length(ord_cov)

  series_cols <- .admin_series_cols()
  s_id <- vctrs::vec_group_id(tibble::new_tibble(
    cov_cols[series_cols],
    nrow = m
  ))
  ord_s <- order(s_id, method = "radix")
  s_ord <- s_id[ord_s]
  has_prev_ord <- if (m == 1L) FALSE else c(FALSE, s_ord[-1L] == s_ord[-m])
  has_prev <- logical(m)
  has_prev[ord_s] <- has_prev_ord
  prev_ru <- rep(NA_character_, m)
  if (any(has_prev_ord)) {
    p_pos <- which(has_prev_ord)
    prev_ru[ord_s[p_pos]] <- cov_cols$reporting_units[ord_s[p_pos - 1L]]
  }

  cov_cols$not_shipped <- cov_cols$resolved_source %in% not_shipped
  cov_cols$coverage_change <- has_prev &
    .seam_changed(prev_ru, cov_cols$reporting_units)
  tibble::new_tibble(cov_cols, nrow = m)
}

# Collapse unique non-NA strings per integer group `1..n_grps` in C-locale
# radix order, resolving single-value groups via integer min/max without
# per-group R callbacks.
.admin_collapse_unique_vec <- function(vec, grp_id, first_row, n_grps) {
  non_na <- !is.na(vec)
  if (!any(non_na)) {
    return(rep(NA_character_, n_grps))
  }
  first_v <- vec[first_row]
  exp_v <- first_v[grp_id]
  if (all((!non_na & is.na(exp_v)) | (non_na & !is.na(exp_v) & vec == exp_v))) {
    return(as.character(first_v))
  }
  chr_nn <- as.character(vec[non_na])
  u_vals <- sort(unique(chr_nn), method = "radix")
  if (length(u_vals) == 1L) {
    if (all(non_na)) {
      return(rep(u_vals[[1L]], n_grps))
    }
    has_val <- logical(n_grps)
    has_val[grp_id[non_na]] <- TRUE
    return(ifelse(has_val, u_vals[[1L]], NA_character_))
  }

  codes <- match(chr_nn, u_vals)
  g_nn <- grp_id[non_na]
  dt <- data.table::data.table(.g = g_nn, .c = codes)
  lo <- dt[, lapply(.SD, min), by = ".g", .SDcols = ".c"]
  hi <- dt[, lapply(.SD, max), by = ".g", .SDcols = ".c"]
  out <- rep(NA_character_, n_grps)
  same <- lo$.c == hi$.c
  if (any(same)) {
    out[lo[[".g"]][same]] <- u_vals[lo$.c[same]]
  }
  if (any(!same)) {
    multi_g <- lo[[".g"]][!same]
    in_multi <- g_nn %in% multi_g
    sub_g <- g_nn[in_multi]
    sub_c <- codes[in_multi]
    ord <- order(sub_g, sub_c, method = "radix")
    sg <- sub_g[ord]
    sc <- sub_c[ord]
    ns <- length(sg)
    keep <- if (ns == 1L) {
      TRUE
    } else {
      c(TRUE, sg[-1L] != sg[-ns] | sc[-1L] != sc[-ns])
    }
    parts <- split(u_vals[sc[keep]], sg[keep])
    out[as.integer(names(parts))] <- unname(vapply(
      parts,
      stringi::stri_flatten,
      character(1L),
      collapse = "|"
    ))
  }
  out
}

.seam_changed <- function(previous, current) {
  both <- !is.na(previous) & !is.na(current)
  (both & previous != current) | xor(is.na(previous), is.na(current))
}

.admin_seam_list <- function(coverage) {
  m <- nrow(coverage)
  if (m == 0L) {
    return(.admin_seams_prototype("polity_code"))
  }
  series_cols <- .admin_series_cols()
  ord_in <- order(
    coverage$polity_code,
    coverage$level,
    coverage$item_prod_code,
    coverage$species_group,
    coverage$year,
    method = "radix"
  )
  cov_ord <- as.list(coverage)
  cov_ord <- lapply(cov_ord, `[`, ord_in)

  # Group stably by series so consecutive entries of each series are adjacent
  # in ascending year order without disturbing species ties.
  s_id <- vctrs::vec_group_id(tibble::new_tibble(
    cov_ord[series_cols],
    nrow = m
  ))
  ord_s <- order(s_id, method = "radix")
  cov_s <- lapply(cov_ord, `[`, ord_s)
  s_ord <- s_id[ord_s]
  is_first <- if (m == 1L) TRUE else c(TRUE, s_ord[-1L] != s_ord[-m])

  start_idx <- which(is_first)
  parts <- vector("list", 6L)
  parts[[1L]] <- list(
    polity_code = cov_s$polity_code[start_idx],
    level = cov_s$level[start_idx],
    item_prod_code = cov_s$item_prod_code[start_idx],
    species_group = cov_s$species_group[start_idx],
    seam_year = cov_s$year[start_idx],
    seam_kind = rep("start", length(start_idx)),
    previous_year = rep(NA_integer_, length(start_idx)),
    value_from = rep(NA_character_, length(start_idx)),
    value_to = as.character(cov_s$resolved_source[start_idx])
  )

  sw_cols <- c(
    "resolved_source",
    "resolved_grain",
    "resolved_nuts_version",
    "reporting_units",
    "resolved_indicator"
  )
  sw_kinds <- c(
    "source_switch",
    "grain_switch",
    "nuts_version_switch",
    "coverage_change",
    "indicator_switch"
  )
  yr_s <- cov_s$year
  prev_yr <- c(NA_integer_, yr_s[-m])
  for (k in seq_along(sw_cols)) {
    vals <- as.character(cov_s[[sw_cols[[k]]]])
    prev_v <- c(NA_character_, vals[-m])
    hit <- which(!is_first & .seam_changed(prev_v, vals))
    if (length(hit) > 0L) {
      parts[[k + 1L]] <- list(
        polity_code = cov_s$polity_code[hit],
        level = cov_s$level[hit],
        item_prod_code = cov_s$item_prod_code[hit],
        species_group = cov_s$species_group[hit],
        seam_year = yr_s[hit],
        seam_kind = rep(sw_kinds[[k]], length(hit)),
        previous_year = prev_yr[hit],
        value_from = prev_v[hit],
        value_to = vals[hit]
      )
    }
  }

  out_dt <- data.table::rbindlist(parts[!vapply(parts, is.null, logical(1L))])
  ord_out <- order(
    out_dt$polity_code,
    out_dt$level,
    out_dt$item_prod_code,
    out_dt$species_group,
    out_dt$seam_year,
    out_dt$seam_kind,
    method = "radix"
  )
  out_cols <- lapply(as.list(out_dt), `[`, ord_out)
  tibble::new_tibble(out_cols, nrow = length(ord_out))
}

# Output prototypes ------------------------------------------------------

.resolved_shares_prototype <- function(geo_col = "area_code") {
  dplyr::mutate(
    .admin_shares_proto(geo_col),
    resolved_source = character(),
    resolved_tier = integer(),
    resolved_grain = character(),
    resolution_rule = character()
  )
}

.dropped_shares_prototype <- function(geo_col = "area_code") {
  dplyr::mutate(.admin_shares_proto(geo_col), drop_reason = character())
}

.admin_coverage_prototype <- function(geo_col = "area_code") {
  tibble::tibble(
    level = integer(),
    item_prod_code = integer(),
    species_group = character(),
    year = integer(),
    resolved_source = character(),
    resolved_tier = integer(),
    resolved_grain = character(),
    resolved_indicator = character(),
    resolved_nuts_version = character(),
    resolution_rule = character(),
    n_units_reporting = integer(),
    reporting_units = character(),
    not_shipped = logical(),
    coverage_change = logical()
  ) |>
    .admin_prepend_geo(geo_col)
}

.admin_seams_prototype <- function(geo_col = "area_code") {
  tibble::tibble(
    level = integer(),
    item_prod_code = integer(),
    species_group = character(),
    seam_year = integer(),
    seam_kind = character(),
    previous_year = integer(),
    value_from = character(),
    value_to = character()
  ) |>
    .admin_prepend_geo(geo_col)
}
