# Compare all-land critical-nitrogen exceedance with and without the
# intensive/extensive grassland split (whep#1315, whep#1285).
#
# Usage (from repository root):
#   Rscript --no-init-file inst/scripts/compare_grassland_split_exceedance.R \
#     --input=<nbd.rds|balance.parquet|dir> \
#     [--year=2010] [--threshold=mi] [--negative-critical=clamp] \
#     [--top-n=10] [--with-country-diag] [--with-sjos] \
#     [--nourishment=<rds|parquet>] [--out-md=<report.md>] [--out-rds=<res.rds>]
#
# Sources cleanly into an environment via sys.source() without running the CLI
# entry point, so tests can exercise every helper offline on synthetic data.

compare_grassland_split <- function(
  surplus,
  critical_ara,
  critical_all,
  grassland,
  year = NULL,
  threshold = "mi",
  negative_critical = c("clamp", "keep"),
  metric = c("surplus", "input"),
  ag_land = NULL,
  nourishment = NULL,
  beyond_share_cut = 0.5,
  top_n = 10L
) {
  negative_critical <- rlang::arg_match(negative_critical)
  metric <- rlang::arg_match(metric)
  year <- .resolve_input_year(surplus, year)

  ara <- .run_one_exceedance(
    surplus = surplus,
    critical = critical_ara,
    land_use = "ara",
    grassland_split = "none",
    grassland = NULL,
    year = year,
    threshold = threshold,
    negative_critical = negative_critical,
    metric = metric
  )
  all_none <- .run_one_exceedance(
    surplus = surplus,
    critical = critical_all,
    land_use = "all",
    grassland_split = "none",
    grassland = NULL,
    year = year,
    threshold = threshold,
    negative_critical = negative_critical,
    metric = metric
  )
  all_split <- .run_one_exceedance(
    surplus = surplus,
    critical = critical_all,
    land_use = "all",
    grassland_split = "image_density",
    grassland = grassland,
    year = year,
    threshold = threshold,
    negative_critical = negative_critical,
    metric = metric
  )

  sjos <- if (!is.null(ag_land) && metric == "surplus") {
    compare_split_sjos(
      surplus = surplus,
      critical_ara = critical_ara,
      critical_all = critical_all,
      grassland = grassland,
      ag_land = ag_land,
      nourishment = nourishment,
      year = year,
      threshold = threshold,
      negative_critical = negative_critical,
      beyond_share_cut = beyond_share_cut
    )
  } else {
    NULL
  }

  global_tbl <- summarize_split_global(
    ara = ara,
    all_none = all_none,
    all_split = all_split,
    year = year,
    sjos = sjos
  )
  delta_tbl <- .summarize_overshoot_delta(global_tbl, year = year)
  excluded_tbl <- summarize_split_excluded(
    ara = ara,
    all_none = all_none,
    all_split = all_split,
    classes = grassland$classes,
    critical_igl = grassland$critical_igl,
    year = year
  )
  country_res <- summarize_split_countries(
    ara_country = ara$country,
    none_country = all_none$country,
    split_country = all_split$country,
    top_n = top_n
  )
  invariants <- check_split_invariants(
    ara = ara,
    all_none = all_none,
    all_split = all_split,
    classes = grassland$classes,
    year = year
  )

  list(
    year = year,
    threshold = threshold,
    negative_critical = negative_critical,
    metric = metric,
    global_summary = global_tbl,
    overshoot_delta = delta_tbl,
    excluded_pressure = excluded_tbl,
    top_countries = country_res$top,
    country_all = country_res$all,
    invariants = invariants,
    sjos = sjos,
    messages = list(
      ara = ara$messages,
      all_none = all_none$messages,
      all_image_density = all_split$messages
    )
  )
}

summarize_split_global <- function(
  ara,
  all_none,
  all_split,
  year,
  sjos = NULL
) {
  valid_frac <- if (!is.null(sjos)) {
    stats::setNames(
      sjos$diagnostics$valid_input_fraction,
      sjos$diagnostics$run
    )
  } else {
    c(ara = NA_real_, all_none = NA_real_, all_image_density = NA_real_)
  }

  rows <- list(
    .global_total_row(
      run = "ara",
      land_use = "ara",
      grassland_split = "none",
      cells = ara$cells,
      country = ara$country,
      year = year,
      valid_input_fraction = unname(valid_frac[["ara"]])
    ),
    .global_total_row(
      run = "all_none",
      land_use = "all",
      grassland_split = "none",
      cells = all_none$cells,
      country = all_none$country,
      year = year,
      valid_input_fraction = unname(valid_frac[["all_none"]])
    ),
    .global_total_row(
      run = "all_image_density",
      land_use = "all",
      grassland_split = "image_density",
      cells = all_split$cells,
      country = all_split$country,
      year = year,
      valid_input_fraction = unname(valid_frac[["all_image_density"]])
    ),
    .global_split_comp_row(
      cells = all_split$cells,
      component = "managed",
      year = year,
      scope_t = .scope_actual_total_t(all_none$cells)
    ),
    .global_split_comp_row(
      cells = all_split$cells,
      component = "extensive",
      year = year,
      scope_t = .scope_actual_total_t(all_none$cells)
    )
  )
  dplyr::bind_rows(rows)
}

summarize_split_excluded <- function(
  ara,
  all_none,
  all_split,
  classes,
  critical_igl,
  year
) {
  ara_scope <- .scope_actual_total_t(ara$cells)
  all_scope <- .scope_actual_total_t(all_none$cells)
  dplyr::bind_rows(
    .unsplit_excluded_rows(ara$cells, "ara", ara_scope),
    .unsplit_excluded_rows(all_none$cells, "all_none", all_scope),
    .split_excluded_rows(
      all_split$cells,
      classes = classes,
      critical_igl = critical_igl,
      year = year,
      scope_t = all_scope
    )
  ) |>
    dplyr::mutate(year = as.integer(.env$year), .before = 1L)
}

summarize_split_countries <- function(
  ara_country,
  none_country,
  split_country,
  top_n = 10L
) {
  ara_c <- .country_totals_one(ara_country, "ara")
  none_c <- .country_totals_one(none_country, "none")
  split_c <- .country_totals_one(split_country, "split")
  global_split_tg <- sum(split_c$split_overshoot_tg, na.rm = TRUE)

  combined <- split_c |>
    dplyr::full_join(none_c, by = "polity_code") |>
    dplyr::full_join(ara_c, by = "polity_code") |>
    dplyr::mutate(
      dplyr::across(
        dplyr::ends_with("_tg"),
        \(x) dplyr::coalesce(x, 0)
      ),
      polity_name = .lookup_polity_names(.data$polity_code),
      delta_overshoot_tg = .data$split_overshoot_tg - .data$none_overshoot_tg,
      delta_overshoot_pct = dplyr::if_else(
        abs(.data$none_overshoot_tg) > 0,
        100 * .data$delta_overshoot_tg / .data$none_overshoot_tg,
        NA_real_
      ),
      split_share_of_global_pct = if (global_split_tg > 0) {
        100 * .data$split_overshoot_tg / global_split_tg
      } else {
        NA_real_
      }
    ) |>
    dplyr::arrange(
      dplyr::desc(.data$split_overshoot_tg),
      .data$polity_code
    ) |>
    dplyr::mutate(rank = dplyr::row_number(), .before = 1L) |>
    dplyr::select(
      "rank",
      "polity_code",
      "polity_name",
      "split_overshoot_tg",
      "none_overshoot_tg",
      "ara_overshoot_tg",
      "delta_overshoot_tg",
      "delta_overshoot_pct",
      "split_share_of_global_pct",
      "split_actual_tg",
      "none_actual_tg",
      "split_critical_tg",
      "none_critical_tg"
    )

  list(
    top = dplyr::slice_head(combined, n = as.integer(top_n)),
    all = combined
  )
}

check_split_invariants <- function(
  ara,
  all_none,
  all_split,
  classes,
  year,
  tolerance = 1e-6
) {
  pressure <- .check_pressure_conservation(
    split_cells = all_split$cells,
    none_cells = all_none$cells,
    tolerance = tolerance
  )
  allowance <- .check_allowance_unaffected(
    split_cells = all_split$cells,
    none_cells = all_none$cells,
    classes = classes,
    year = year
  )
  components <- .check_component_sums(
    split_cells = all_split$cells,
    tolerance = tolerance
  )
  reconciliation <- dplyr::bind_rows(
    .check_country_reconcile(ara$cells, ara$country, "ara", tolerance),
    .check_country_reconcile(
      all_none$cells,
      all_none$country,
      "all_none",
      tolerance
    ),
    .check_country_reconcile(
      all_split$cells,
      all_split$country,
      "all_image_density",
      tolerance
    )
  )

  all_passed <- isTRUE(pressure$passed) &&
    isTRUE(allowance$passed) &&
    isTRUE(components$passed) &&
    all(reconciliation$passed)

  list(
    all_passed = all_passed,
    pressure_conservation = pressure,
    allowance_unaffected = allowance,
    component_sums = components,
    country_reconciliation = reconciliation
  )
}

compare_split_sjos <- function(
  surplus,
  critical_ara,
  critical_all,
  grassland,
  ag_land,
  nourishment = NULL,
  year = NULL,
  threshold = "mi",
  negative_critical = "clamp",
  beyond_share_cut = 0.5
) {
  year <- .resolve_input_year(surplus, year)
  ara_s <- .run_one_country_sjos(
    surplus = surplus,
    critical = critical_ara,
    land_use = "ara",
    grassland_split = "none",
    grassland = NULL,
    ag_land = ag_land,
    nourishment = nourishment,
    year = year,
    threshold = threshold,
    negative_critical = negative_critical,
    beyond_share_cut = beyond_share_cut,
    run_label = "ara"
  )
  none_s <- .run_one_country_sjos(
    surplus = surplus,
    critical = critical_all,
    land_use = "all",
    grassland_split = "none",
    grassland = NULL,
    ag_land = ag_land,
    nourishment = nourishment,
    year = year,
    threshold = threshold,
    negative_critical = negative_critical,
    beyond_share_cut = beyond_share_cut,
    run_label = "all_none"
  )
  split_s <- .run_one_country_sjos(
    surplus = surplus,
    critical = critical_all,
    land_use = "all",
    grassland_split = "image_density",
    grassland = grassland,
    ag_land = ag_land,
    nourishment = nourishment,
    year = year,
    threshold = threshold,
    negative_critical = negative_critical,
    beyond_share_cut = beyond_share_cut,
    run_label = "all_image_density"
  )

  diagnostics <- dplyr::bind_rows(
    ara_s$diagnostics,
    none_s$diagnostics,
    split_s$diagnostics
  )
  paired <- .pair_sjos_countries(none_s$country, split_s$country)
  changed <- dplyr::filter(
    paired,
    .data$boundary_changed | .data$sjos_changed
  ) |>
    dplyr::arrange(
      dplyr::desc(abs(.data$split_exceedance_tg - .data$none_exceedance_tg)),
      .data$polity_code
    )

  has_sjos <- "sjos_class" %in% names(split_s$country)
  summary <- tibble::tibble(
    year = as.integer(year),
    n_countries_none = nrow(none_s$country),
    n_countries_split = nrow(split_s$country),
    n_both_boundary_side = sum(
      !is.na(paired$none_boundary_side) & !is.na(paired$split_boundary_side)
    ),
    n_boundary_side_changed = sum(paired$boundary_changed),
    n_both_sjos_class = if (has_sjos) {
      sum(!is.na(paired$none_sjos_class) & !is.na(paired$split_sjos_class))
    } else {
      NA_integer_
    },
    n_sjos_class_changed = if (has_sjos) {
      sum(paired$sjos_changed)
    } else {
      NA_integer_
    },
    n_gained_boundary_side = sum(
      is.na(paired$none_boundary_side) & !is.na(paired$split_boundary_side)
    ),
    n_lost_boundary_side = sum(
      !is.na(paired$none_boundary_side) & is.na(paired$split_boundary_side)
    )
  )

  list(
    diagnostics = diagnostics,
    class_summary = summary,
    changed_countries = changed
  )
}

format_split_report_md <- function(res) {
  d <- res$overshoot_delta
  g <- res$global_summary
  e <- res$excluded_pressure
  tc <- res$top_countries
  inv <- res$invariants

  global_md <- g |>
    dplyr::transmute(
      Run = .data$run,
      `Valid cells` = format(.data$n_valid_cells, big.mark = ","),
      `Compared pressure (Tg N)` = .fmt_num(.data$compared_pressure_tg, 3),
      `% of scope pressure` = .fmt_pct(.data$pct_of_scope_pressure, 2),
      `Critical allowance (Tg N)` = .fmt_num(.data$critical_allowance_tg, 3),
      `Positive overshoot (Tg N)` = .fmt_num(.data$positive_overshoot_tg, 3),
      `Valid input frac.` = .fmt_num(.data$valid_input_fraction, 4)
    )

  excl_md <- e |>
    dplyr::transmute(
      Run = .data$run,
      Component = .data$component,
      Reason = .data$reason,
      Cells = format(.data$n_cells, big.mark = ","),
      `Excluded (Tg N)` = .fmt_num(.data$excluded_pressure_tg, 4),
      `% of scope pressure` = .fmt_pct(.data$pct_of_scope_pressure, 3),
      `% of run excluded` = .fmt_pct(.data$pct_of_excluded_total, 2)
    )

  top_md <- tc |>
    dplyr::transmute(
      Rank = .data$rank,
      `polity_code` = .data$polity_code,
      Polity = .data$polity_name,
      `Split (Tg N)` = .fmt_num(.data$split_overshoot_tg, 3),
      `None (Tg N)` = .fmt_num(.data$none_overshoot_tg, 3),
      `Ara (Tg N)` = .fmt_num(.data$ara_overshoot_tg, 3),
      `Delta split-none (Tg N)` = .fmt_num(.data$delta_overshoot_tg, 3),
      `Delta (% of none)` = .fmt_pct(.data$delta_overshoot_pct, 2),
      `Share (% of global split)` = .fmt_pct(
        .data$split_share_of_global_pct,
        2
      )
    )

  allow_md <- inv$allowance_unaffected$summary |>
    dplyr::transmute(
      Group = .data$group,
      Cells = format(.data$n_cells, big.mark = ","),
      `Max abs diff (t N)` = .fmt_num(.data$max_abs_diff_t, 6),
      `Median abs diff (t N)` = .fmt_num(.data$median_abs_diff_t, 6),
      `Max rate diff (kg/ha)` = .fmt_num(.data$max_rate_diff_kgn_ha, 6),
      `Max rate rel diff` = signif(.data$max_rate_rel_diff, 4),
      `Within 1% rate` = format(.data$n_within_1pct_rate, big.mark = ","),
      `Managed (Tg N)` = .fmt_num(.data$sum_managed_tg, 4),
      `None (Tg N)` = .fmt_num(.data$sum_none_tg, 4)
    )

  p <- inv$pressure_conservation
  lines <- c(
    sprintf(
      "### Year %d (`threshold = %s`, `negative_critical = %s`, `metric = %s`)",
      res$year,
      res$threshold,
      res$negative_critical,
      res$metric
    ),
    "",
    "#### Global totals (Tg N)",
    paste0(
      "Scope pressure bases: `ara` total actual pressure = ",
      .fmt_num(g$total_scope_pressure_tg[g$run == "ara"], 3),
      " Tg N; `all` total actual pressure = ",
      .fmt_num(g$total_scope_pressure_tg[g$run == "all_none"], 3),
      " Tg N."
    ),
    "",
    .format_md_table(global_md),
    "",
    sprintf(
      paste0(
        "Change in global positive overshoot from `none` to `image_density`: ",
        "%+.4f Tg N (%+.2f%% of `all_none` overshoot %.4f Tg N)."
      ),
      d$delta_overshoot_tg,
      d$delta_overshoot_pct,
      d$none_overshoot_tg
    ),
    "",
    "#### Excluded pressure by reason (Tg N)",
    "Bases: `% of scope pressure` divides by total actual pressure in that ",
    "run's `land_use` scope; `% of run excluded` divides by total excluded ",
    "pressure of that run.",
    "",
    .format_md_table(excl_md),
    "",
    sprintf("#### Top %d polities by split overshoot (Tg N)", nrow(tc)),
    "",
    .format_md_table(top_md),
    "",
    "#### Per-cell invariants",
    sprintf(
      paste0(
        "- Pressure conservation (`managed + extensive + excluded == none`): ",
        "%s (%s cells, max abs diff = %.3e t N, max rel diff = %.3e, ",
        "max valid-cell `excluded_actual_n_t` diff = %.3e t N; ",
        "sums: managed %.4f + extensive %.4f + excluded %.4f = %.4f vs ",
        "none %.4f Tg N)."
      ),
      if (p$passed) "PASS" else "FAIL",
      format(p$n_pressure_cells, big.mark = ","),
      p$max_abs_diff_t,
      p$max_rel_diff,
      p$max_excluded_col_diff_t,
      p$sum_managed_compared_tg,
      p$sum_extensive_compared_tg,
      p$sum_excluded_tg,
      p$sum_managed_compared_tg +
        p$sum_extensive_compared_tg +
        p$sum_excluded_tg,
      p$sum_none_tg
    ),
    sprintf(
      paste0(
        "- Managed allowance vs `none` on unaffected cells: %s ",
        "(valid `none` cells = %s; demoted = %s, promoted = %s, ",
        "unrated IGL = %s, other affected = %s)."
      ),
      if (inv$allowance_unaffected$passed) "PASS" else "FAIL",
      format(inv$allowance_unaffected$n_none_valid, big.mark = ","),
      format(inv$allowance_unaffected$n_affected_demoted, big.mark = ","),
      format(inv$allowance_unaffected$n_affected_promoted, big.mark = ","),
      format(inv$allowance_unaffected$n_affected_igl_unrated, big.mark = ","),
      format(inv$allowance_unaffected$n_affected_other, big.mark = ",")
    ),
    "",
    .format_md_table(allow_md)
  )

  if (!is.null(res$sjos)) {
    lines <- c(lines, .format_sjos_section_md(res$sjos))
  }

  paste(lines, collapse = "\n")
}

.format_sjos_section_md <- function(sjos) {
  cs <- sjos$class_summary
  diag_md <- sjos$diagnostics |>
    dplyr::transmute(
      Run = .data$run,
      Countries = format(.data$n_countries, big.mark = ","),
      `Compared inputs (Tg N)` = .fmt_num(.data$input_std_n_t / 1e6, 3),
      `Scope inputs (Tg N)` = .fmt_num(.data$all_input_n_t / 1e6, 3),
      `Valid input frac.` = .fmt_num(.data$valid_input_fraction, 4),
      `Cell exc. (Tg N)` = .fmt_num(.data$cell_exceedance_n_t / 1e6, 3),
      `Country exc. (Tg N)` = .fmt_num(.data$exceedance_n_t / 1e6, 3),
      `Unalloc. (Tg N)` = .fmt_num(.data$unallocated_exceedance_n_t / 1e6, 4)
    )
  sjos_line <- sprintf(
    paste0(
      "Country transitions (`beyond_share_cut = 0.5`, `none` -> ",
      "`image_density`): `boundary_side` changed for %d of %d polities ",
      "classified in both runs (gained: %d, lost: %d); `sjos_class` changed ",
      "for %s of %s polities classified in both."
    ),
    cs$n_boundary_side_changed,
    cs$n_both_boundary_side,
    cs$n_gained_boundary_side,
    cs$n_lost_boundary_side,
    if (is.na(cs$n_sjos_class_changed)) "NA" else cs$n_sjos_class_changed,
    if (is.na(cs$n_both_sjos_class)) "NA" else cs$n_both_sjos_class
  )
  out <- c(
    "",
    "#### SJOS coverage and class shifts",
    "",
    .format_md_table(diag_md),
    "",
    sjos_line
  )
  if (nrow(sjos$changed_countries) > 0L) {
    chg_md <- sjos$changed_countries |>
      dplyr::transmute(
        `polity_code` = .data$polity_code,
        Polity = .data$polity_name,
        `None side` = dplyr::coalesce(.data$none_boundary_side, "NA"),
        `Split side` = dplyr::coalesce(.data$split_boundary_side, "NA"),
        `None SJOS` = dplyr::coalesce(.data$none_sjos_class, "NA"),
        `Split SJOS` = dplyr::coalesce(.data$split_sjos_class, "NA"),
        `None beyond` = .fmt_num(.data$none_beyond_share, 3),
        `Split beyond` = .fmt_num(.data$split_beyond_share, 3),
        `None exc. (Tg N)` = .fmt_num(.data$none_exceedance_tg, 4),
        `Split exc. (Tg N)` = .fmt_num(.data$split_exceedance_tg, 4)
      )
    out <- c(out, "", .format_md_table(chg_md))
  }
  out
}

# ---- Internal calculation helpers -----------------------------------------

.resolve_input_year <- function(surplus, year) {
  avail <- sort(unique(as.integer(surplus$year[!is.na(surplus$year)])))
  if (is.null(year)) {
    if (length(avail) != 1L) {
      cli::cli_abort(
        "Supply {.arg year} explicitly when {.arg surplus} holds
         {length(avail)} years ({.val {avail}})."
      )
    }
    return(avail[[1L]])
  }
  yr <- as.integer(year)
  if (length(yr) != 1L || is.na(yr) || !yr %in% avail) {
    cli::cli_abort(
      "Requested {.arg year} {.val {year}} is not present in {.arg surplus}
       ({.val {avail}})."
    )
  }
  yr
}

.run_one_exceedance <- function(
  surplus,
  critical,
  land_use,
  grassland_split,
  grassland,
  year,
  threshold,
  negative_critical,
  metric
) {
  gl_arg <- grassland %||%
    list(
      classes = NULL,
      extensive_budget = NULL,
      critical_ara = NULL,
      critical_igl = NULL
    )
  cell_cap <- .capture_exc_messages(
    whep::build_n_boundary_exceedance(
      surplus = surplus,
      critical = critical,
      land_use = land_use,
      resolution = "cell",
      metric = metric,
      actual_year = year,
      critical_reference_year = 2010L,
      impact_scope = threshold,
      grassland_split = grassland_split,
      grassland = gl_arg,
      negative_critical = negative_critical
    )
  )
  country_tbl <- suppressMessages(
    whep::build_n_boundary_exceedance(
      surplus = surplus,
      critical = critical,
      land_use = land_use,
      resolution = "country",
      metric = metric,
      actual_year = year,
      critical_reference_year = 2010L,
      impact_scope = threshold,
      grassland_split = grassland_split,
      grassland = gl_arg,
      negative_critical = negative_critical
    )
  )
  list(
    cells = cell_cap$value,
    country = country_tbl,
    messages = cell_cap$messages
  )
}

.capture_exc_messages <- function(expr) {
  bag <- new.env(parent = emptyenv())
  bag$msgs <- character()
  val <- withCallingHandlers(
    expr,
    message = function(m) {
      bag$msgs <- c(bag$msgs, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )
  list(value = val, messages = bag$msgs)
}

.run_one_country_sjos <- function(
  surplus,
  critical,
  land_use,
  grassland_split,
  grassland,
  ag_land,
  nourishment,
  year,
  threshold,
  negative_critical,
  beyond_share_cut,
  run_label
) {
  gl_arg <- grassland %||%
    list(
      classes = NULL,
      extensive_budget = NULL,
      critical_ara = NULL,
      critical_igl = NULL
    )
  grid <- suppressMessages(
    whep::build_n_boundary_exceedance(
      surplus = surplus,
      critical = critical,
      land_use = land_use,
      resolution = "grid",
      metric = "surplus",
      actual_year = year,
      critical_reference_year = 2010L,
      impact_scope = threshold,
      grassland_split = grassland_split,
      grassland = gl_arg,
      negative_critical = negative_critical
    )
  )
  ctry <- whep::build_n_boundary_country(
    exceedance = grid,
    surplus = surplus,
    ag_land = ag_land,
    nourishment = nourishment,
    beyond_share_cut = beyond_share_cut
  )
  rm(grid)
  gc(verbose = FALSE)
  list(
    country = .normalize_country_key(ctry$country),
    diagnostics = dplyr::mutate(
      ctry$diagnostics,
      run = .env$run_label,
      .before = 1L
    )
  )
}

.pair_sjos_countries <- function(none_c, split_c) {
  none_sub <- none_c |>
    dplyr::transmute(
      polity_code = .data$polity_code,
      none_exceedance_tg = .data$exceedance_n_t / 1e6,
      none_beyond_share = .data$beyond_share,
      none_boundary_side = as.character(.data$boundary_side),
      none_sjos_class = if ("sjos_class" %in% names(none_c)) {
        as.character(.data$sjos_class)
      } else {
        NA_character_
      }
    )
  split_sub <- split_c |>
    dplyr::transmute(
      polity_code = .data$polity_code,
      split_exceedance_tg = .data$exceedance_n_t / 1e6,
      split_beyond_share = .data$beyond_share,
      split_boundary_side = as.character(.data$boundary_side),
      split_sjos_class = if ("sjos_class" %in% names(split_c)) {
        as.character(.data$sjos_class)
      } else {
        NA_character_
      }
    )
  dplyr::full_join(none_sub, split_sub, by = "polity_code") |>
    dplyr::mutate(
      polity_name = .lookup_polity_names(.data$polity_code),
      boundary_changed = !is.na(.data$none_boundary_side) &
        !is.na(.data$split_boundary_side) &
        .data$none_boundary_side != .data$split_boundary_side,
      sjos_changed = !is.na(.data$none_sjos_class) &
        !is.na(.data$split_sjos_class) &
        .data$none_sjos_class != .data$split_sjos_class
    )
}

.scope_actual_total_t <- function(cells) {
  sum(cells$cell_actual_n_t, na.rm = TRUE)
}

.global_total_row <- function(
  run,
  land_use,
  grassland_split,
  cells,
  country,
  year,
  valid_input_fraction
) {
  valid <- dplyr::filter(cells, .data$coverage_state == "valid")
  scope_t <- if (grassland_split == "image_density") {
    parts <- .cell_pressure_parts(cells)
    sum(
      parts$managed_compared_t +
        parts$extensive_compared_t +
        parts$excluded_total_t
    )
  } else {
    .scope_actual_total_t(cells)
  }
  compared_t <- sum(valid$cell_actual_n_t)
  critical_t <- sum(valid$cell_critical_n_t)
  overshoot_t <- sum(valid$cell_positive_overshoot_n_t)
  ctry_over_t <- sum(country$positive_overshoot_n_t, na.rm = TRUE)
  unalloc_over_t <- sum(
    country$unallocated_positive_overshoot_n_t,
    na.rm = TRUE
  )
  tibble::tibble(
    year = as.integer(year),
    run = run,
    land_use = land_use,
    grassland_split = grassland_split,
    component = "total",
    n_valid_cells = nrow(valid),
    compared_pressure_tg = compared_t / 1e6,
    critical_allowance_tg = critical_t / 1e6,
    signed_margin_tg = (compared_t - critical_t) / 1e6,
    positive_overshoot_tg = overshoot_t / 1e6,
    total_scope_pressure_tg = scope_t / 1e6,
    pct_of_scope_pressure = if (scope_t != 0) {
      100 * compared_t / scope_t
    } else {
      NA_real_
    },
    valid_input_fraction = valid_input_fraction,
    country_overshoot_tg = ctry_over_t / 1e6,
    unallocated_overshoot_tg = unalloc_over_t / 1e6
  )
}

.global_split_comp_row <- function(cells, component, year, scope_t) {
  state_col <- paste0(component, "_coverage_state")
  act_col <- paste0(component, "_actual_n_t")
  crit_col <- paste0(component, "_critical_n_t")
  over_col <- paste0(component, "_positive_overshoot_n_t")
  sub <- dplyr::filter(
    cells,
    .data$coverage_state == "valid",
    .data[[state_col]] == "valid"
  )
  compared_t <- sum(sub[[act_col]])
  critical_t <- sum(sub[[crit_col]])
  overshoot_t <- sum(sub[[over_col]])
  tibble::tibble(
    year = as.integer(year),
    run = paste0("all_image_density_", component),
    land_use = "all",
    grassland_split = "image_density",
    component = component,
    n_valid_cells = nrow(sub),
    compared_pressure_tg = compared_t / 1e6,
    critical_allowance_tg = critical_t / 1e6,
    signed_margin_tg = (compared_t - critical_t) / 1e6,
    positive_overshoot_tg = overshoot_t / 1e6,
    total_scope_pressure_tg = scope_t / 1e6,
    pct_of_scope_pressure = if (scope_t != 0) {
      100 * compared_t / scope_t
    } else {
      NA_real_
    },
    valid_input_fraction = NA_real_,
    country_overshoot_tg = NA_real_,
    unallocated_overshoot_tg = NA_real_
  )
}

.summarize_overshoot_delta <- function(global_tbl, year) {
  none <- dplyr::filter(global_tbl, .data$run == "all_none")
  split <- dplyr::filter(global_tbl, .data$run == "all_image_density")
  d_over <- split$positive_overshoot_tg - none$positive_overshoot_tg
  d_pres <- split$compared_pressure_tg - none$compared_pressure_tg
  d_crit <- split$critical_allowance_tg - none$critical_allowance_tg
  tibble::tibble(
    year = as.integer(year),
    none_overshoot_tg = none$positive_overshoot_tg,
    split_overshoot_tg = split$positive_overshoot_tg,
    delta_overshoot_tg = d_over,
    delta_overshoot_pct = if (none$positive_overshoot_tg != 0) {
      100 * d_over / none$positive_overshoot_tg
    } else {
      NA_real_
    },
    pct_base = "all_none_positive_overshoot_tg",
    none_compared_pressure_tg = none$compared_pressure_tg,
    split_compared_pressure_tg = split$compared_pressure_tg,
    delta_compared_pressure_tg = d_pres,
    delta_compared_pressure_pct = if (none$compared_pressure_tg != 0) {
      100 * d_pres / none$compared_pressure_tg
    } else {
      NA_real_
    },
    none_critical_allowance_tg = none$critical_allowance_tg,
    split_critical_allowance_tg = split$critical_allowance_tg,
    delta_critical_allowance_tg = d_crit,
    delta_critical_allowance_pct = if (none$critical_allowance_tg != 0) {
      100 * d_crit / none$critical_allowance_tg
    } else {
      NA_real_
    },
    none_valid_input_fraction = none$valid_input_fraction,
    split_valid_input_fraction = split$valid_input_fraction,
    delta_valid_input_fraction = split$valid_input_fraction -
      none$valid_input_fraction
  )
}

# Partition every cell carrying pressure in the split cell table into
# mutually exclusive compared and excluded parts summing to exact total
# cell pressure.
.cell_pressure_parts <- function(split_cells) {
  has_p <- !is.na(split_cells$managed_actual_n_t) |
    !is.na(split_cells$extensive_actual_n_t) |
    !is.na(split_cells$excluded_igl_actual_n_t)
  sub <- split_cells[has_p, , drop = FALSE]
  is_valid <- sub$coverage_state == "valid"
  use_m <- is_valid &
    dplyr::coalesce(sub$managed_coverage_state %in% c("valid", "empty"), FALSE)
  use_e <- is_valid &
    dplyr::coalesce(
      sub$extensive_coverage_state %in% c("valid", "empty"),
      FALSE
    )
  zl_m <- dplyr::coalesce(sub$managed_coverage_state == "zero_land", FALSE)
  zl_e <- dplyr::coalesce(sub$extensive_coverage_state == "zero_land", FALSE)
  mc_m <- dplyr::coalesce(
    sub$managed_coverage_state == "missing_critical",
    FALSE
  )
  mc_e <- dplyr::coalesce(
    sub$extensive_coverage_state == "missing_critical",
    FALSE
  )
  ood <- sub$coverage_state == "out_of_domain"

  tibble::tibble(
    cell_id = sub$cell_id,
    coverage_state = sub$coverage_state,
    is_valid = is_valid,
    excluded_actual_n_t = sub$excluded_actual_n_t,
    managed_compared_t = dplyr::if_else(use_m, sub$managed_actual_n_t, 0),
    extensive_compared_t = dplyr::if_else(use_e, sub$extensive_actual_n_t, 0),
    excl_zl_managed_t = dplyr::if_else(zl_m, sub$managed_actual_n_t, 0),
    excl_zl_extensive_t = dplyr::if_else(zl_e, sub$extensive_actual_n_t, 0),
    excl_mc_managed_t = dplyr::if_else(mc_m, sub$managed_actual_n_t, 0),
    excl_mc_igl_t = dplyr::coalesce(sub$excluded_igl_actual_n_t, 0),
    excl_mc_extensive_t = dplyr::if_else(mc_e, sub$extensive_actual_n_t, 0),
    excl_ood_t = dplyr::if_else(
      ood,
      dplyr::coalesce(sub$managed_actual_n_t, 0) +
        dplyr::coalesce(sub$extensive_actual_n_t, 0),
      0
    )
  ) |>
    dplyr::mutate(
      excluded_total_t = .data$excl_zl_managed_t +
        .data$excl_zl_extensive_t +
        .data$excl_mc_managed_t +
        .data$excl_mc_igl_t +
        .data$excl_mc_extensive_t +
        .data$excl_ood_t
    )
}

.unsplit_excluded_rows <- function(cells, run, scope_t) {
  sub <- dplyr::filter(
    cells,
    .data$coverage_state != "valid",
    !is.na(.data$cell_actual_n_t)
  )
  reasons <- c("zero_land", "missing_critical", "out_of_domain")
  other <- setdiff(unique(sub$coverage_state), reasons)
  all_reasons <- c(reasons, sort(other))
  excl_total_t <- sum(sub$cell_actual_n_t)
  purrr::map(all_reasons, \(r) {
    hit <- sub[sub$coverage_state == r, , drop = FALSE]
    mass_t <- sum(hit$cell_actual_n_t)
    tibble::tibble(
      run = run,
      component = "total",
      reason = r,
      n_cells = nrow(hit),
      excluded_pressure_tg = mass_t / 1e6,
      pct_of_scope_pressure = if (scope_t != 0) {
        100 * mass_t / scope_t
      } else {
        NA_real_
      },
      pct_of_excluded_total = if (excl_total_t != 0) {
        100 * mass_t / excl_total_t
      } else {
        0
      }
    )
  }) |>
    dplyr::bind_rows()
}

.igl_unrated_cell_ids <- function(classes, critical_igl, year) {
  if (is.null(classes) || is.null(critical_igl)) {
    return(integer())
  }
  cls <- dplyr::filter(classes, .data$year == as.integer(.env$year))
  igl_val <- if ("value" %in% names(critical_igl)) {
    critical_igl$value
  } else {
    critical_igl$critical_kgn_ha
  }
  igl_keyed <- whep:::.nbx_add_cell_key(
    tibble::tibble(
      lon = critical_igl$lon,
      lat = critical_igl$lat,
      own_igl = igl_val
    ),
    "critical_igl"
  )
  cls |>
    dplyr::left_join(
      dplyr::select(igl_keyed, "cell_id", "own_igl"),
      by = "cell_id"
    ) |>
    dplyr::filter(
      .data$grassland_class == "intensive",
      dplyr::coalesce(.data$image_class_2010 == "intensive", FALSE),
      .data$grass_ha_image > 0,
      !is.finite(.data$own_igl)
    ) |>
    dplyr::pull("cell_id")
}

.split_excluded_rows <- function(
  split_cells,
  classes,
  critical_igl,
  year,
  scope_t
) {
  parts <- .cell_pressure_parts(split_cells)
  unrated_ids <- .igl_unrated_cell_ids(classes, critical_igl, year)
  has_p <- split_cells$cell_id %in% parts$cell_id
  sub <- split_cells[has_p, , drop = FALSE]
  excl_total_t <- sum(parts$excluded_total_t)

  specs <- tibble::tribble(
    ~component,    ~reason,            ~col,                  ~flag,
    "managed",     "zero_land",        "excl_zl_managed_t",   "zl_m",
    "extensive",   "zero_land",        "excl_zl_extensive_t", "zl_e",
    "managed",     "missing_critical", "excl_mc_managed_t",   "mc_m",
    "igl_unrated", "missing_critical", "excl_mc_igl_t",       "igl_u",
    "extensive",   "missing_critical", "excl_mc_extensive_t", "mc_e",
    "total",       "out_of_domain",    "excl_ood_t",          "ood"
  )
  flags <- list(
    zl_m = dplyr::coalesce(sub$managed_coverage_state == "zero_land", FALSE),
    zl_e = dplyr::coalesce(sub$extensive_coverage_state == "zero_land", FALSE),
    mc_m = dplyr::coalesce(
      sub$managed_coverage_state == "missing_critical",
      FALSE
    ),
    igl_u = (sub$cell_id %in% unrated_ids) |
      (dplyr::coalesce(sub$excluded_igl_actual_n_t, 0) != 0),
    mc_e = dplyr::coalesce(
      sub$extensive_coverage_state == "missing_critical",
      FALSE
    ),
    ood = sub$coverage_state == "out_of_domain"
  )

  purrr::pmap(specs, \(component, reason, col, flag) {
    mass_t <- sum(parts[[col]])
    tibble::tibble(
      run = "all_image_density",
      component = component,
      reason = reason,
      n_cells = sum(flags[[flag]]),
      excluded_pressure_tg = mass_t / 1e6,
      pct_of_scope_pressure = if (scope_t != 0) {
        100 * mass_t / scope_t
      } else {
        NA_real_
      },
      pct_of_excluded_total = if (excl_total_t != 0) {
        100 * mass_t / excl_total_t
      } else {
        0
      }
    )
  }) |>
    dplyr::bind_rows()
}

.normalize_country_key <- function(tbl) {
  if ("polity_code" %in% names(tbl)) {
    return(dplyr::mutate(tbl, polity_code = as.character(.data$polity_code)))
  }
  if ("reporting_polity_code" %in% names(tbl)) {
    code <- dplyr::coalesce(
      as.character(tbl$reporting_polity_code),
      as.character(tbl$area_code)
    )
    return(dplyr::mutate(tbl, polity_code = code))
  }
  if ("area_code" %in% names(tbl)) {
    return(dplyr::mutate(tbl, polity_code = as.character(.data$area_code)))
  }
  cli::cli_abort(
    "Country table lacks {.field polity_code}, {.field reporting_polity_code}, and {.field area_code}."
  )
}

.country_totals_one <- function(country_tbl, prefix) {
  norm <- .normalize_country_key(country_tbl) |>
    dplyr::filter(!is.na(.data$polity_code))
  out <- norm |>
    dplyr::summarise(
      actual_tg = sum(.data$actual_n_t, na.rm = TRUE) / 1e6,
      critical_tg = sum(.data$critical_n_t, na.rm = TRUE) / 1e6,
      overshoot_tg = sum(.data$positive_overshoot_n_t, na.rm = TRUE) / 1e6,
      .by = "polity_code"
    )
  names(out)[names(out) != "polity_code"] <- paste0(
    prefix,
    "_",
    names(out)[names(out) != "polity_code"]
  )
  out
}

.lookup_polity_names <- function(codes) {
  codes <- as.character(codes)
  pr <- whep::polity_regions
  out <- as.character(pr$polity_name[match(codes, pr$polity_code)])
  miss <- is.na(out)
  if (any(miss)) {
    pol <- whep::polities
    out[miss] <- as.character(pol$polity_name[match(
      codes[miss],
      pol$polity_code
    )])
  }
  dplyr::coalesce(out, codes)
}

.check_pressure_conservation <- function(
  split_cells,
  none_cells,
  tolerance = 1e-6
) {
  parts <- .cell_pressure_parts(split_cells) |>
    dplyr::mutate(
      split_sum_t = .data$managed_compared_t +
        .data$extensive_compared_t +
        .data$excluded_total_t
    )
  none_p <- none_cells |>
    dplyr::filter(!is.na(.data$cell_actual_n_t)) |>
    dplyr::select("cell_id", none_actual_t = "cell_actual_n_t")

  joined <- dplyr::full_join(parts, none_p, by = "cell_id")
  n_only_none <- sum(is.na(joined$split_sum_t))
  n_only_split <- sum(is.na(joined$none_actual_t))
  both <- dplyr::filter(
    joined,
    !is.na(.data$split_sum_t),
    !is.na(.data$none_actual_t)
  )
  abs_diff <- abs(both$split_sum_t - both$none_actual_t)
  rel_diff <- abs_diff / pmax(1, abs(both$none_actual_t))
  valid_both <- dplyr::filter(both, .data$is_valid)
  excl_diff <- if (nrow(valid_both) > 0L) {
    max(abs(valid_both$excluded_total_t - valid_both$excluded_actual_n_t))
  } else {
    0
  }
  max_abs <- if (length(abs_diff) > 0L) max(abs_diff) else 0
  max_rel <- if (length(rel_diff) > 0L) max(rel_diff) else 0
  sum_none <- sum(both$none_actual_t) / 1e6
  sum_m <- sum(both$managed_compared_t) / 1e6
  sum_e <- sum(both$extensive_compared_t) / 1e6
  sum_x <- sum(both$excluded_total_t) / 1e6

  excl_scale <- max(1, abs(valid_both$excluded_actual_n_t), na.rm = TRUE)

  list(
    passed = n_only_none == 0L &&
      n_only_split == 0L &&
      isTRUE(max_rel <= tolerance) &&
      isTRUE(excl_diff <= tolerance * excl_scale),
    n_pressure_cells = nrow(both),
    n_only_none = n_only_none,
    n_only_split = n_only_split,
    max_abs_diff_t = max_abs,
    max_rel_diff = max_rel,
    max_excluded_col_diff_t = excl_diff,
    sum_none_tg = sum_none,
    sum_managed_compared_tg = sum_m,
    sum_extensive_compared_tg = sum_e,
    sum_excluded_tg = sum_x,
    global_diff_t = (sum_m + sum_e + sum_x - sum_none) * 1e6
  )
}

.check_allowance_unaffected <- function(
  split_cells,
  none_cells,
  classes,
  year
) {
  cls <- dplyr::filter(classes, .data$year == as.integer(.env$year)) |>
    dplyr::select(
      "cell_id",
      "a_crop_ha",
      "grass_ha_image",
      "image_class_2010",
      cls_grass = "grassland_class"
    )
  none_valid <- none_cells |>
    dplyr::filter(.data$coverage_state == "valid") |>
    dplyr::select(
      "cell_id",
      none_area_ha = "source_area_ha",
      none_rate = "critical_kgn_ha",
      none_critical_t = "cell_critical_n_t"
    )
  joined <- none_valid |>
    dplyr::left_join(
      dplyr::select(
        split_cells,
        "cell_id",
        "managed_coverage_state",
        "method_allowance_managed",
        "managed_area_ha",
        managed_rate = "managed_critical_kgn_ha",
        "managed_critical_n_t",
        "grassland_class"
      ),
      by = "cell_id"
    ) |>
    dplyr::left_join(cls, by = "cell_id") |>
    dplyr::mutate(
      area_same = !is.na(.data$managed_area_ha) &
        abs(.data$managed_area_ha - .data$none_area_ha) <=
          1e-6 * pmax(1, abs(.data$none_area_ha)),
      class_same = is.na(.data$image_class_2010) |
        dplyr::coalesce(.data$cls_grass == .data$image_class_2010, FALSE),
      is_unaffected = dplyr::coalesce(
        .data$managed_coverage_state == "valid",
        FALSE
      ) &
        dplyr::coalesce(.data$method_allowance_managed == "archive", FALSE) &
        .data$area_same &
        .data$class_same,
      is_mixed = dplyr::coalesce(.data$a_crop_ha > 0, FALSE) &
        dplyr::coalesce(.data$image_class_2010 == "intensive", FALSE) &
        dplyr::coalesce(.data$grass_ha_image > 0, FALSE),
      status = dplyr::case_when(
        .data$is_unaffected & .data$is_mixed ~ "unaffected_mixed",
        .data$is_unaffected ~ "unaffected_single_use",
        dplyr::coalesce(.data$image_class_2010 == "intensive", FALSE) &
          dplyr::coalesce(.data$cls_grass == "extensive", FALSE) ~
          "affected_demoted",
        dplyr::coalesce(.data$image_class_2010 == "extensive", FALSE) &
          dplyr::coalesce(.data$cls_grass == "intensive", FALSE) ~
          "affected_promoted",
        dplyr::coalesce(.data$method_allowance_managed == "none", FALSE) &
          dplyr::coalesce(.data$image_class_2010 == "intensive", FALSE) &
          dplyr::coalesce(.data$cls_grass == "intensive", FALSE) ~
          "affected_igl_unrated",
        .default = "affected_other"
      )
    )

  unaff_all <- dplyr::filter(joined, .data$is_unaffected)
  unaff_single <- dplyr::filter(joined, .data$status == "unaffected_single_use")
  unaff_mixed <- dplyr::filter(joined, .data$status == "unaffected_mixed")
  summary_tbl <- dplyr::bind_rows(
    .allowance_group_stats(unaff_all, "unaffected_all"),
    .allowance_group_stats(unaff_single, "unaffected_single_use"),
    .allowance_group_stats(unaff_mixed, "unaffected_mixed")
  )
  # Deposited Schulte-Uebbing .asc rasters store rates at 0.001 kg N/ha
  # (1 ULP = 0.001 kg N/ha; e.g. cell 40705 has all = 53.643 vs igl = 53.642).
  single_row <- summary_tbl[summary_tbl$group == "unaffected_single_use", ]
  mixed_row <- summary_tbl[summary_tbl$group == "unaffected_mixed", ]
  single_ok <- nrow(unaff_single) == 0L ||
    isTRUE(single_row$max_rate_diff_kgn_ha <= 0.001 + 1e-9)
  mixed_ok <- nrow(unaff_mixed) == 0L ||
    isTRUE(mixed_row$max_rate_rel_diff <= 0.01)

  list(
    passed = isTRUE(single_ok) && isTRUE(mixed_ok),
    n_none_valid = nrow(joined),
    n_unaffected = nrow(unaff_all),
    n_affected_demoted = sum(joined$status == "affected_demoted"),
    n_affected_promoted = sum(joined$status == "affected_promoted"),
    n_affected_igl_unrated = sum(joined$status == "affected_igl_unrated"),
    n_affected_other = sum(joined$status == "affected_other"),
    summary = summary_tbl
  )
}

.allowance_group_stats <- function(df, group_label) {
  if (nrow(df) == 0L) {
    return(tibble::tibble(
      group = group_label,
      n_cells = 0L,
      max_abs_diff_t = 0,
      median_abs_diff_t = 0,
      max_rel_diff = 0,
      max_rate_diff_kgn_ha = 0,
      max_rate_rel_diff = 0,
      n_exact_1e6_rate = 0L,
      n_within_1pct_rate = 0L,
      sum_managed_tg = 0,
      sum_none_tg = 0,
      sum_diff_tg = 0
    ))
  }
  abs_d <- abs(df$managed_critical_n_t - df$none_critical_t)
  rel_d <- abs_d / pmax(1, abs(df$none_critical_t))
  rate_d <- abs(df$managed_rate - df$none_rate)
  rate_rel <- rate_d / pmax(1, abs(df$none_rate))
  sum_m <- sum(df$managed_critical_n_t) / 1e6
  sum_n <- sum(df$none_critical_t) / 1e6
  tibble::tibble(
    group = group_label,
    n_cells = nrow(df),
    max_abs_diff_t = max(abs_d),
    median_abs_diff_t = stats::median(abs_d),
    max_rel_diff = max(rel_d),
    max_rate_diff_kgn_ha = max(rate_d),
    max_rate_rel_diff = max(rate_rel),
    n_exact_1e6_rate = sum(rate_rel <= 1e-6),
    n_within_1pct_rate = sum(rate_rel <= 0.01),
    sum_managed_tg = sum_m,
    sum_none_tg = sum_n,
    sum_diff_tg = sum_m - sum_n
  )
}

.check_component_sums <- function(split_cells, tolerance = 1e-6) {
  valid <- dplyr::filter(split_cells, .data$coverage_state == "valid")
  if (nrow(valid) == 0L) {
    return(list(
      passed = TRUE,
      max_actual_diff_t = 0,
      max_critical_diff_t = 0,
      max_overshoot_diff_t = 0
    ))
  }
  use_m <- valid$managed_coverage_state %in% c("valid", "empty")
  use_e <- valid$extensive_coverage_state %in% c("valid", "empty")
  m_act <- dplyr::if_else(use_m, valid$managed_actual_n_t, 0)
  e_act <- dplyr::if_else(use_e, valid$extensive_actual_n_t, 0)
  m_crit <- dplyr::if_else(use_m, valid$managed_critical_n_t, 0)
  e_crit <- dplyr::if_else(use_e, valid$extensive_critical_n_t, 0)
  m_over <- dplyr::if_else(use_m, valid$managed_positive_overshoot_n_t, 0)
  e_over <- dplyr::if_else(use_e, valid$extensive_positive_overshoot_n_t, 0)

  d_act <- max(abs(m_act + e_act - valid$cell_actual_n_t))
  d_crit <- max(abs(m_crit + e_crit - valid$cell_critical_n_t))
  d_over <- max(abs(m_over + e_over - valid$cell_positive_overshoot_n_t))
  scale <- max(
    1,
    abs(valid$cell_actual_n_t),
    abs(valid$cell_critical_n_t),
    abs(valid$cell_positive_overshoot_n_t)
  )
  list(
    passed = max(d_act, d_crit, d_over) <= tolerance * scale,
    max_actual_diff_t = d_act,
    max_critical_diff_t = d_crit,
    max_overshoot_diff_t = d_over
  )
}

.check_country_reconcile <- function(cells, country, run, tolerance = 1e-6) {
  valid <- dplyr::filter(cells, .data$coverage_state == "valid")
  cell_over_t <- sum(valid$cell_positive_overshoot_n_t)
  ctry_over_t <- sum(country$positive_overshoot_n_t, na.rm = TRUE)
  unalloc_t <- sum(country$unallocated_positive_overshoot_n_t, na.rm = TRUE)
  gap_t <- ctry_over_t + unalloc_t - cell_over_t
  tibble::tibble(
    run = run,
    cell_overshoot_tg = cell_over_t / 1e6,
    country_overshoot_tg = ctry_over_t / 1e6,
    unallocated_overshoot_tg = unalloc_t / 1e6,
    gap_t = gap_t,
    passed = abs(gap_t) <= tolerance * max(1, abs(cell_over_t))
  )
}

# ---- Formatting helpers ---------------------------------------------------

.fmt_num <- function(x, digits = 3L) {
  ifelse(
    is.na(x),
    "NA",
    formatC(x, format = "f", digits = digits, big.mark = ",")
  )
}

.fmt_pct <- function(x, digits = 2L) {
  ifelse(is.na(x), "NA", sprintf(paste0("%.", digits, "f%%"), x))
}

.format_md_table <- function(df) {
  cols <- names(df)
  header <- paste0("| ", paste(cols, collapse = " | "), " |")
  sep <- paste0("| ", paste(rep("---", length(cols)), collapse = " | "), " |")
  rows <- purrr::map_chr(seq_len(nrow(df)), \(i) {
    vals <- vapply(df[i, , drop = FALSE], as.character, character(1L))
    paste0("| ", paste(vals, collapse = " | "), " |")
  })
  c(header, sep, rows)
}

# ---- Real-data I/O & CLI --------------------------------------------------

.read_surplus_input <- function(path, year = NULL) {
  if (!file.exists(path)) {
    cli::cli_abort("Input path {.file {path}} does not exist.")
  }
  resolved <- if (dir.exists(path)) {
    .find_surplus_in_dir(path, year)
  } else {
    path
  }
  ext <- tolower(tools::file_ext(resolved))
  loaded <- switch(
    ext,
    rds = .read_rds_surplus(resolved),
    parquet = .read_parquet_surplus(resolved),
    cli::cli_abort(
      "Unsupported input format {.val {ext}} at {.file {resolved}}."
    )
  )
  yr <- .resolve_input_year(loaded$surplus, year)
  list(
    surplus = dplyr::filter(loaded$surplus, .data$year == .env$yr),
    balance = loaded$balance,
    year = yr,
    source = resolved
  )
}

.read_rds_surplus <- function(path) {
  obj <- readRDS(path)
  if (is.data.frame(obj)) {
    return(list(surplus = tibble::as_tibble(obj), balance = NULL))
  }
  if (is.list(obj) && !is.null(obj$surplus)) {
    return(list(
      surplus = tibble::as_tibble(obj$surplus),
      balance = obj$balance
    ))
  }
  if (is.list(obj) && !is.null(obj$balance)) {
    bal <- tibble::as_tibble(obj$balance)
    return(list(surplus = whep::calculate_n_surplus(bal), balance = bal))
  }
  cli::cli_abort(
    "RDS {.file {path}} has neither {.field surplus} nor {.field balance}."
  )
}

.read_parquet_surplus <- function(path) {
  tbl <- tibble::as_tibble(arrow::read_parquet(path))
  if ("surplus_n_t" %in% names(tbl)) {
    return(list(surplus = tbl, balance = NULL))
  }
  list(surplus = whep::calculate_n_surplus(tbl), balance = tbl)
}

.find_surplus_in_dir <- function(dir, year) {
  if (!is.null(year)) {
    yr <- as.integer(year)
    cands <- c(
      file.path(dir, sprintf("nitrogen_balance_%d.rds", yr)),
      file.path(dir, sprintf("nbd_%d.rds", yr)),
      file.path(
        dir,
        "whep_n_balance_grid",
        sprintf("year=%d", yr),
        "part.parquet"
      )
    )
    hit <- cands[file.exists(cands)]
    if (length(hit) >= 1L) {
      return(hit[[1L]])
    }
    cli::cli_abort(
      "No surplus RDS or balance parquet for year {yr} in {.file {dir}}."
    )
  }
  rds <- Sys.glob(file.path(dir, "*.rds"))
  if (length(rds) == 1L) {
    return(rds[[1L]])
  }
  cli::cli_abort(
    "Pass {.arg --year} or a single RDS/parquet file for {.file {dir}}."
  )
}

.load_split_real_inputs <- function(
  year,
  threshold = "mi",
  metric = "surplus",
  dir = NULL
) {
  var <- if (metric == "input") "critical_n_input" else "critical_n_surplus"
  critical_ara <- whep::read_critical_n(
    var = var,
    threshold = threshold,
    land_use = "ara",
    dir = dir
  )
  critical_all <- whep::read_critical_n(
    var = var,
    threshold = threshold,
    land_use = "all",
    dir = dir
  )
  critical_igl <- whep::read_critical_n(
    var = var,
    threshold = threshold,
    land_use = "igl",
    dir = dir
  )
  root <- whep:::.critn_root_path(whep:::.resolve_critical_n_dir(dir))
  ext_budget <- whep:::.critical_n_extensive_budget(
    whep:::.critical_n_grassland_layers(root)
  )
  classes <- whep::build_grassland_intensity_classes(years = as.integer(year))
  list(
    critical_ara = critical_ara,
    critical_all = critical_all,
    grassland = list(
      classes = classes,
      extensive_budget = ext_budget,
      critical_ara = critical_ara,
      critical_igl = critical_igl
    )
  )
}

.load_sjos_real_inputs <- function(
  year,
  include_nourishment = TRUE,
  nourishment_path = NULL
) {
  yr <- as.integer(year)
  ag_land <- whep::build_ag_land_support(years = yr)
  if (!isTRUE(include_nourishment) && is.null(nourishment_path)) {
    return(list(ag_land = ag_land, nourishment = NULL))
  }
  nourishment <- if (!is.null(nourishment_path)) {
    .read_nourishment_input(nourishment_path, yr)
  } else {
    cbs_food <- whep:::.nbd_run_isolated(
      whep:::.sjr_cbs_food,
      args = list(year = yr),
      isolate = TRUE
    )
    population <- whep::read_population(years = yr) |>
      whep:::.ensure_polity_key() |>
      dplyr::select("year", "polity_code", "population")
    axis <- whep:::.sjos_nourishment(
      list(cbs_food = cbs_food, population = population),
      list(nourishment_thresholds = "composed", nourishment_band = list())
    )
    dplyr::distinct(
      axis$table,
      .data$year,
      .data$polity_code,
      .data$nourish
    )
  }
  list(ag_land = ag_land, nourishment = nourishment)
}

.read_nourishment_input <- function(path, year) {
  if (!file.exists(path)) {
    cli::cli_abort("Nourishment path {.file {path}} does not exist.")
  }
  ext <- tolower(tools::file_ext(path))
  tbl <- switch(
    ext,
    rds = tibble::as_tibble(readRDS(path)),
    parquet = tibble::as_tibble(arrow::read_parquet(path)),
    cli::cli_abort("Unsupported nourishment format {.val {ext}}.")
  )
  tbl |>
    whep:::.ensure_polity_key() |>
    dplyr::filter(.data$year == as.integer(.env$year)) |>
    dplyr::distinct(.data$year, .data$polity_code, .data$nourish)
}

.parse_split_cli_args <- function(args) {
  init <- list(
    input = NULL,
    year = NULL,
    threshold = "mi",
    negative_critical = "clamp",
    metric = "surplus",
    top_n = 10L,
    with_country_diag = FALSE,
    with_sjos = FALSE,
    nourishment = NULL,
    out_md = NULL,
    out_rds = NULL
  )
  out <- purrr::reduce(args, .parse_one_cli_arg, .init = init)
  if (is.null(out$input) || is.na(out$input) || !nzchar(out$input)) {
    cli::cli_abort("Pass {.code --input=<nbd.rds|balance.parquet|dir>}.")
  }
  out
}

.parse_one_cli_arg <- function(out, arg) {
  if (is.na(arg)) {
    cli::cli_abort("CLI argument must not be {.val NA}.")
  }
  if (identical(arg, "--with-sjos")) {
    out$with_sjos <- TRUE
    return(out)
  }
  if (identical(arg, "--with-country-diag")) {
    out$with_country_diag <- TRUE
    return(out)
  }
  m <- regmatches(arg, regexec("^--([a-z-]+)=(.*)$", arg))[[1L]]
  if (length(m) != 3L) {
    cli::cli_abort("Unknown argument {.val {arg}}.")
  }
  key_map <- c(
    input = "input",
    year = "year",
    threshold = "threshold",
    "negative-critical" = "negative_critical",
    metric = "metric",
    "top-n" = "top_n",
    nourishment = "nourishment",
    "out-md" = "out_md",
    "out-rds" = "out_rds"
  )
  key <- m[[2L]]
  if (!key %in% names(key_map)) {
    cli::cli_abort("Unknown option {.val {key}}.")
  }
  field <- key_map[[key]]
  val <- m[[3L]]
  if (field %in% c("year", "top_n")) {
    parsed <- suppressWarnings(as.integer(val))
    if (is.na(parsed) || !grepl("^-?[0-9]+$", trimws(val))) {
      cli::cli_abort(
        "Option {.code --{key}} must be an integer, not {.val {val}}."
      )
    }
    if (identical(field, "top_n") && parsed < 1L) {
      cli::cli_abort("Option {.code --top-n} must be a positive integer.")
    }
    out[[field]] <- parsed
  } else {
    out[[field]] <- val
  }
  out
}

.run_split_comparison_cli <- function(args = commandArgs(trailingOnly = TRUE)) {
  if (!isNamespaceLoaded("whep")) {
    suppressMessages(pkgload::load_all(".", quiet = TRUE))
  }
  opts <- .parse_split_cli_args(args)
  src <- .read_surplus_input(opts$input, year = opts$year)
  crit <- .load_split_real_inputs(
    year = src$year,
    threshold = opts$threshold,
    metric = opts$metric
  )
  need_sjos <- isTRUE(opts$with_sjos) ||
    isTRUE(opts$with_country_diag) ||
    !is.null(opts$nourishment)
  sjos_in <- if (need_sjos) {
    .load_sjos_real_inputs(
      year = src$year,
      include_nourishment = isTRUE(opts$with_sjos),
      nourishment_path = opts$nourishment
    )
  } else {
    list(ag_land = NULL, nourishment = NULL)
  }
  res <- compare_grassland_split(
    surplus = src$surplus,
    critical_ara = crit$critical_ara,
    critical_all = crit$critical_all,
    grassland = crit$grassland,
    year = src$year,
    threshold = opts$threshold,
    negative_critical = opts$negative_critical,
    metric = opts$metric,
    ag_land = sjos_in$ag_land,
    nourishment = sjos_in$nourishment,
    top_n = opts$top_n
  )
  md <- format_split_report_md(res)
  cat(md, "\n")
  if (!is.null(opts$out_md) && !is.na(opts$out_md) && nzchar(opts$out_md)) {
    dir.create(dirname(opts$out_md), recursive = TRUE, showWarnings = FALSE)
    writeLines(md, opts$out_md)
  }
  if (!is.null(opts$out_rds) && !is.na(opts$out_rds) && nzchar(opts$out_rds)) {
    dir.create(dirname(opts$out_rds), recursive = TRUE, showWarnings = FALSE)
    saveRDS(res, opts$out_rds)
  }
  invisible(res)
}

if (sys.nframe() == 0L) {
  .run_split_comparison_cli()
}
