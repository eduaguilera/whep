# Offline diagnostic and Policy-18 opt-in treatment comparator for multi-fold
# fodder level spikes and multi-year plateaus in FAOSTAT fodder production
# (eduaguilera/whep#1995).
#
# Uses integer `series_id` indices and `split()` rather than year-free
# territorial joins or groupings so `tests/testthat/test_join_audit.R` stays
# unchanged.

#' Diagnose multi-fold fodder level jumps and plateaus
#'
#' @description
#' Scans fodder production time series for isolated spikes and contiguous
#' multi-year plateaus whose level shifts several-fold against flanking years
#' on both sides (`whep#1995`), such as Argentina green maize (`item_prod_code`
#' 636) in 1985-1988.
#'
#' Unlike a consecutive-year ratio check (`t - 1` vs `t`), which flags only the
#' entry and exit edges of a multi-year plateau and cannot separate a temporary
#' anomaly from a permanent step-change, this detector evaluates candidate
#' contiguous windows of length `1` to `max_width` years against flanking
#' baseline medians on both sides. Permanent step-changes and gradual trends
#' stay unflagged because one or both flanking baselines track the series level.
#'
#' Each detected event records whether its hectares are derived from production
#' via `.compute_dm_yield()` (`area_source = "derived_from_production"`),
#' overridden by EU AgriDB (`"euadb_overridden"`), reported directly
#' (`"reported_area"`), or `"mixed"`. When `dm_yield` is supplied, dry-matter
#' tonnage and derived harvested area (`t_dm / yield_dm`) are quantified across
#' four candidate treatments without changing any default build output
#' (Policy 18).
#'
#' @details
#' For each `(polity_code, item_prod_code)` series with positive values, every
#' contiguous observed run spanning at most `max_width` calendar years is
#' compared against its preceding flanking window
#' (`[start_year - flank_window, start_year - 1]`) and following flanking
#' window (`[end_year + 1, end_year + flank_window]`). Both windows must carry
#' at least `min_flank` observations with positive medians (`pre_baseline`,
#' `post_baseline`).
#'
#' An upward event requires every observation in the run to satisfy
#' `value >= ratio_threshold * pre_baseline` and
#' `value >= ratio_threshold * post_baseline` with
#' `max(value) >= min_value`. A downward event requires every observation in
#' the run to satisfy `value <= pre_baseline / ratio_threshold` and
#' `value <= post_baseline / ratio_threshold` with
#' `max(pre_baseline, post_baseline) >= min_value`. Overlapping candidate runs
#' within a series are resolved greedily by widest span first, breaking ties by
#' largest minimum two-sided fold (`min_fold`).
#'
#' Four candidate treatments are evaluated in `treatment_comparison`, and the
#' selected `treatment` populates `rows$value_adjusted` and
#' `rows$method_fodder_spike`:
#' - `"legacy"` (default): leaves every value unchanged (Policy 18 baseline).
#' - `"flag_only"`: leaves every value unchanged while recording anomaly flags
#'   and provenance.
#' - `"interpolate_neighbors"`: replaces flagged run values by linear
#'   interpolation between `pre_baseline` at `start_year - 1` and
#'   `post_baseline` at `end_year + 1`.
#' - `"divide_by_10"`: scales upward flagged run values by `0.1` (leaving
#'   downward drops unchanged).
#'
#' When auditing raw `faostat-production-old` rows directly, note that
#' `.combine_fodder()` excludes year 2013; pass
#' `thresholds = list(exclude_years = 2013L)` to match the build input filter.
#'
#' @param data Data frame or tibble of fodder production observations carrying
#'   `year`, `item_prod_code`, `value`, and one territorial key column
#'   (`polity_code`, `reporting_polity_code`, or legacy `area_code`). Optional
#'   columns `unit`, `fao_flag`, `source`, and logical `area_reported` are used
#'   when present. When `unit` contains `"t"` or `"tonnes"`, rows are filtered
#'   to those production units automatically.
#' @param dm_yield Optional data frame or tibble of dry-matter yields with
#'   columns `year`, `yield_dm`, and `polity_code` (or legacy `area_code`),
#'   matching `.compute_dm_yield()`. When supplied, derived fodder areas
#'   (`t_dm / yield_dm`) are computed in `events`, `rows`,
#'   `treatment_comparison`, and `summary`. Default `NULL`.
#' @param euadb_coverage Optional data frame or tibble marking rows covered by
#'   EU AgriDB area observations, with columns `year`, `item_prod_code`, and
#'   `polity_code` (or legacy `area_code`). Matching rows are classified as
#'   `area_source = "euadb_overridden"`. Default `NULL`.
#' @param treatment Character scalar selecting the treatment applied to
#'   `rows$value_adjusted`: one of `"legacy"` (default), `"flag_only"`,
#'   `"interpolate_neighbors"`, or `"divide_by_10"`.
#' @param direction Character scalar selecting which jump directions to detect:
#'   `"both"` (default), `"up"`, or `"down"`.
#' @param thresholds Named list overriding detection parameters:
#'   - `ratio_threshold`: Positive number strictly greater than `1` giving the
#'     minimum fold change against both flanking baselines. Default `3`.
#'   - `max_width`: Positive integer maximum calendar-year span of a contiguous
#'     plateau. Default `5L`.
#'   - `flank_window`: Positive integer calendar-year width of each flanking
#'     baseline window. Default `3L`.
#'   - `min_flank`: Positive integer minimum observed years required on each
#'     flanking side. Default `1L`.
#'   - `min_value`: Non-negative numeric fresh-matter tonnage floor applied to
#'     the elevated side (`max(value)` for upward events,
#'     `max(pre_baseline, post_baseline)` for downward events). Default `1000`.
#'   - `fodder_only`: Logical scalar; when `TRUE` (default), restricts scanning
#'     to `Fodder_green` items in `whep::items_prod_full`. Set `FALSE` to scan
#'     arbitrary item codes.
#'   - `exclude_years`: Integer vector of years to drop before scanning.
#'     Default `integer()`.
#'   - `pow10_dex_tol`: Positive numeric tolerance in base-10 log units for
#'     flagging near-power-of-10 scale jumps (`is_near_pow10`). Default `0.2`.
#'
#' @return A named list of four tibbles (each preserving restricted-input
#'   provenance via [whep_carry_access()]):
#'   - `events`: One row per detected spike or multi-year plateau with
#'     `event_id`, `polity_code`, `item_prod_code`, `item_prod`, `direction`,
#'     `start_year`, `end_year`, `span_years`, `n_obs`, `n_pre_flank`,
#'     `n_post_flank`, `pre_baseline`, `run_median`, `post_baseline`,
#'     `ratio_pre`, `ratio_post`, `min_fold`, `nearest_pow10`, `pow10_dex_err`,
#'     `is_near_pow10`, `area_source`, `n_euadb_years`, `fao_flags`,
#'     `run_fm_tonnes`, `run_dm_tonnes`, `run_derived_ha`, `excess_fm_tonnes`,
#'     `excess_dm_tonnes`, and `excess_derived_ha`.
#'   - `rows`: Per-observation table with `polity_code`, `item_prod_code`,
#'     `item_prod`, `year`, `fao_flag`, `area_source`, `event_id`, `is_flagged`,
#'     `direction`, `pre_baseline`, `post_baseline`, `value_legacy`,
#'     `value_adjusted`, `adjusted`, `dm_tonnes_legacy`, `dm_tonnes_adjusted`,
#'     `yield_dm`, `derived_ha_legacy`, `derived_ha_adjusted`, and
#'     `method_fodder_spike`.
#'   - `treatment_comparison`: Four-row table comparing `"legacy"`,
#'     `"flag_only"`, `"interpolate_neighbors"`, and `"divide_by_10"` on total
#'     and flagged fresh tonnes, dry-matter tonnes, derived hectares, and deltas
#'     against `"legacy"` (overall and restricted to non-EU-AgriDB derived-area
#'     rows).
#'   - `summary`: One-row rollup of scanned series, event counts by direction,
#'     width, and `area_source`, flagged totals, and active-treatment deltas.
#'
#' @seealso [check_series_jumps()], [build_primary_production()]
#' @export
#'
#' @examples
#' fodder <- tibble::tribble(
#'   ~polity_code,    ~item_prod_code, ~year, ~value,    ~fao_flag,
#'   "ARG-1902-2025", 636L,            1982L, 16276000,  "F",
#'   "ARG-1902-2025", 636L,            1983L, 14579400,  "F",
#'   "ARG-1902-2025", 636L,            1984L, 14763000,  "F",
#'   "ARG-1902-2025", 636L,            1985L, 178200000, "F",
#'   "ARG-1902-2025", 636L,            1986L, 193600000, "F",
#'   "ARG-1902-2025", 636L,            1987L, 143210000, "F",
#'   "ARG-1902-2025", 636L,            1988L, 138110000, "F",
#'   "ARG-1902-2025", 636L,            1989L, 46330000,  "F",
#'   "ARG-1902-2025", 636L,            1990L, 25410000,  "F",
#'   "ARG-1902-2025", 636L,            1991L, 23910000,  "F"
#' )
#' dm <- tibble::tibble(
#'   polity_code = "ARG-1902-2025",
#'   year = 1982L:1991L,
#'   yield_dm = c(4.31, 4.14, 4.38, 4.13, 4.17, 4.14, 4.27, 3.76, 3.97, 4.52)
#' )
#' diag <- diagnose_fodder_level_jumps(fodder, dm_yield = dm)
#' diag$events[, c(
#'   "polity_code",
#'   "item_prod_code",
#'   "start_year",
#'   "end_year",
#'   "ratio_pre",
#'   "ratio_post",
#'   "area_source"
#' )]
#' diag$treatment_comparison[, c(
#'   "treatment",
#'   "n_rows_adjusted",
#'   "delta_fm_tonnes",
#'   "delta_derived_ha"
#' )]
diagnose_fodder_level_jumps <- function(
  data,
  dm_yield = NULL,
  euadb_coverage = NULL,
  treatment = c("legacy", "flag_only", "interpolate_neighbors", "divide_by_10"),
  direction = c("both", "up", "down"),
  thresholds = list()
) {
  trt <- rlang::arg_match(treatment)
  dir_mode <- rlang::arg_match(direction)
  thr <- .fsd_validate_thresholds(thresholds)
  .fsd_validate_inputs(data, dm_yield, euadb_coverage)

  item_lut <- .fsd_item_lut()
  series_dt <- .fsd_prepare_series(
    data = data,
    dm_yield = dm_yield,
    euadb_coverage = euadb_coverage,
    item_lut = item_lut,
    thr = thr
  )

  if (nrow(series_dt) == 0L) {
    return(.fsd_carry_all(
      .fsd_empty_result(trt),
      data,
      dm_yield,
      euadb_coverage
    ))
  }

  raw_events <- .fsd_detect_events(series_dt, dir_mode, thr)
  built <- .fsd_assemble_outputs(series_dt, raw_events, trt)
  .fsd_carry_all(built, data, dm_yield, euadb_coverage)
}

# -- Private helpers (.fsd_*) -------------------------------------------------

.fsd_valid_treatments <- function() {
  c("legacy", "flag_only", "interpolate_neighbors", "divide_by_10")
}

.fsd_validate_inputs <- function(data, dm_yield, euadb_coverage) {
  if (!is.data.frame(data)) {
    cli::cli_abort(
      "{.arg data} must be a data frame or tibble.",
      class = "whep_fsd_invalid_arg"
    )
  }
  req <- c("year", "item_prod_code", "value")
  miss <- setdiff(req, names(data))
  if (length(miss) > 0L) {
    cli::cli_abort(
      "{.arg data} is missing required column{?s}: {.field {miss}}.",
      class = "whep_fsd_missing_cols"
    )
  }
  geo_cols <- c("polity_code", "reporting_polity_code", "area_code")
  if (!any(geo_cols %in% names(data))) {
    cli::cli_abort(
      "{.arg data} must carry {.field polity_code},
       {.field reporting_polity_code}, or {.field area_code}.",
      class = "whep_fsd_missing_cols"
    )
  }
  .fsd_check_opt_df(
    dm_yield,
    arg_name = "dm_yield",
    req = c("year", "yield_dm")
  )
  .fsd_check_opt_df(
    euadb_coverage,
    arg_name = "euadb_coverage",
    req = c("year", "item_prod_code")
  )
  invisible(NULL)
}

.fsd_check_opt_df <- function(df, arg_name, req) {
  if (is.null(df)) {
    return(invisible(NULL))
  }
  if (!is.data.frame(df)) {
    cli::cli_abort(
      "{.arg {arg_name}} must be a data frame, tibble, or NULL.",
      class = "whep_fsd_invalid_arg"
    )
  }
  miss <- setdiff(req, names(df))
  if (length(miss) > 0L) {
    cli::cli_abort(
      "{.arg {arg_name}} is missing required column{?s}: {.field {miss}}.",
      class = "whep_fsd_missing_cols"
    )
  }
  geo_cols <- c("polity_code", "reporting_polity_code", "area_code")
  if (!any(geo_cols %in% names(df))) {
    cli::cli_abort(
      "{.arg {arg_name}} must carry {.field polity_code},
       {.field reporting_polity_code}, or {.field area_code}.",
      class = "whep_fsd_missing_cols"
    )
  }
  invisible(NULL)
}

.fsd_validate_thresholds <- function(overrides) {
  defaults <- list(
    ratio_threshold = 3,
    max_width = 5L,
    flank_window = 3L,
    min_flank = 1L,
    min_value = 1000,
    fodder_only = TRUE,
    exclude_years = integer(),
    pow10_dex_tol = 0.2
  )
  if (!is.list(overrides)) {
    cli::cli_abort(
      "{.arg thresholds} must be a named list.",
      class = "whep_fsd_invalid_arg"
    )
  }
  if (length(overrides) > 0L) {
    nms <- names(overrides)
    if (is.null(nms) || any(!nzchar(nms))) {
      cli::cli_abort(
        "Every entry in {.arg thresholds} must be named.",
        class = "whep_fsd_invalid_arg"
      )
    }
    bad <- setdiff(nms, names(defaults))
    if (length(bad) > 0L) {
      cli::cli_abort(
        "Unknown threshold{?s}: {.field {bad}}.",
        class = "whep_fsd_invalid_arg"
      )
    }
  }
  thr <- utils::modifyList(defaults, overrides)
  .fsd_check_num_gt(thr$ratio_threshold, 1, "ratio_threshold")
  .fsd_check_pos_int(thr$max_width, "max_width")
  .fsd_check_pos_int(thr$flank_window, "flank_window")
  .fsd_check_pos_int(thr$min_flank, "min_flank")
  .fsd_check_num_ge(thr$min_value, 0, "min_value")
  .fsd_check_num_gt(thr$pow10_dex_tol, 0, "pow10_dex_tol")
  if (!rlang::is_bool(thr$fodder_only)) {
    cli::cli_abort(
      "{.field fodder_only} must be TRUE or FALSE.",
      class = "whep_fsd_invalid_arg"
    )
  }
  if (!is.numeric(thr$exclude_years) || anyNA(thr$exclude_years)) {
    cli::cli_abort(
      "{.field exclude_years} must be an integer or numeric vector with no NA.",
      class = "whep_fsd_invalid_arg"
    )
  }
  thr$max_width <- as.integer(thr$max_width)
  thr$flank_window <- as.integer(thr$flank_window)
  thr$min_flank <- as.integer(thr$min_flank)
  thr$exclude_years <- as.integer(thr$exclude_years)
  thr
}

.fsd_check_num_gt <- function(x, bound, label) {
  if (!is.numeric(x) || length(x) != 1L || !is.finite(x) || x <= bound) {
    cli::cli_abort(
      "{.field {label}} must be a finite number strictly greater than {bound}.",
      class = "whep_fsd_invalid_arg"
    )
  }
  invisible(NULL)
}

.fsd_check_num_ge <- function(x, bound, label) {
  if (!is.numeric(x) || length(x) != 1L || !is.finite(x) || x < bound) {
    cli::cli_abort(
      "{.field {label}} must be a finite number >= {bound}.",
      class = "whep_fsd_invalid_arg"
    )
  }
  invisible(NULL)
}

.fsd_check_pos_int <- function(x, label) {
  ok <- is.numeric(x) &&
    length(x) == 1L &&
    is.finite(x) &&
    x >= 1 &&
    x == floor(x)
  if (!ok) {
    cli::cli_abort(
      "{.field {label}} must be a positive integer.",
      class = "whep_fsd_invalid_arg"
    )
  }
  invisible(NULL)
}

.fsd_item_lut <- function() {
  items_prod <- whep::items_prod_full
  items_cat <- unique(whep::items_full[, c("item_cbs", "Cat_1")])
  bio <- whep::biomass_coefs[, c("Name_biomass", "Product_kgDM_kgFM")]
  items_prod[, setdiff(names(items_prod), "Cat_1"), drop = FALSE] |>
    dplyr::left_join(items_cat, by = "item_cbs") |>
    dplyr::left_join(bio, by = "Name_biomass") |>
    dplyr::transmute(
      item_prod_code = suppressWarnings(as.integer(.data$item_prod_code)),
      item_prod = as.character(.data$item_prod),
      is_fodder = !is.na(.data$Cat_1) & .data$Cat_1 == "Fodder_green",
      kgdm_per_kgfm = as.numeric(.data$Product_kgDM_kgFM)
    ) |>
    dplyr::filter(!is.na(.data$item_prod_code)) |>
    dplyr::distinct(.data$item_prod_code, .keep_all = TRUE)
}

.fsd_resolve_polity <- function(df) {
  if (rlang::has_name(df, "polity_code")) {
    pol <- as.character(df[["polity_code"]])
    if (!anyNA(pol) && all(nzchar(trimws(pol)))) {
      return(pol)
    }
  } else {
    pol <- rep(NA_character_, nrow(df))
  }
  miss <- is.na(pol) | !nzchar(trimws(pol))
  if (any(miss) && rlang::has_name(df, "reporting_polity_code")) {
    rep_p <- as.character(df[["reporting_polity_code"]])
    fill <- miss & !is.na(rep_p) & nzchar(trimws(rep_p))
    pol[fill] <- rep_p[fill]
    miss <- is.na(pol) | !nzchar(trimws(pol))
  }
  if (any(miss) && rlang::has_name(df, "area_code")) {
    pol[miss] <- .prod_resolve_polity_vec(
      df[["area_code"]][miss],
      df[["year"]][miss],
      fallback_retired = TRUE
    )
  }
  pol
}

.fsd_prepare_series <- function(
  data,
  dm_yield,
  euadb_coverage,
  item_lut,
  thr
) {
  if (nrow(data) == 0L) {
    return(.fsd_empty_series_dt())
  }
  df <- tibble::as_tibble(data)
  if (rlang::has_name(df, "unit")) {
    u <- stringr::str_to_lower(stringr::str_trim(as.character(df[["unit"]])))
    prod_u <- !is.na(u) & u %in% c("t", "tonnes")
    df <- df[prod_u, , drop = FALSE]
    if (nrow(df) == 0L) {
      return(.fsd_empty_series_dt())
    }
  }
  pol <- .fsd_resolve_polity(df)
  yr <- suppressWarnings(as.integer(df[["year"]]))
  ic <- suppressWarnings(as.integer(df[["item_prod_code"]]))
  val <- suppressWarnings(as.numeric(df[["value"]]))
  flag <- if (rlang::has_name(df, "fao_flag")) {
    as.character(df[["fao_flag"]])
  } else {
    rep(NA_character_, nrow(df))
  }
  src_eu <- if (rlang::has_name(df, "source")) {
    !is.na(df[["source"]]) & as.character(df[["source"]]) == "EuropeAgriDB"
  } else {
    rep(FALSE, nrow(df))
  }
  rep_area <- if (rlang::has_name(df, "area_reported")) {
    !is.na(df[["area_reported"]]) & as.logical(df[["area_reported"]])
  } else {
    rep(FALSE, nrow(df))
  }

  ok <- !is.na(pol) &
    nzchar(trimws(pol)) &
    !is.na(yr) &
    !is.na(ic) &
    is.finite(val) &
    val > 0 &
    !(yr %in% thr$exclude_years)

  if (isTRUE(thr$fodder_only)) {
    fod_codes <- item_lut$item_prod_code[item_lut$is_fodder]
    ok <- ok & (ic %in% fod_codes)
  }
  if (!any(ok)) {
    return(.fsd_empty_series_dt())
  }

  dt <- data.table::data.table(
    polity_code = pol[ok],
    item_prod_code = ic[ok],
    year = yr[ok],
    value = val[ok],
    fao_flag = flag[ok],
    is_euadb = src_eu[ok],
    area_reported = rep_area[ok]
  )
  dt <- dt[,
    list(
      value = sum(get("value")),
      fao_flag = .fsd_collapse_flags(get("fao_flag")),
      is_euadb = any(get("is_euadb")),
      area_reported = any(get("area_reported"))
    ),
    by = c("polity_code", "item_prod_code", "year")
  ]

  dt <- .fsd_attach_euadb(dt, euadb_coverage)
  dt <- .fsd_attach_dm_yield(dt, dm_yield)
  dt <- .fsd_attach_item_meta(dt, item_lut)

  data.table::set(
    dt,
    j = "area_source",
    value = data.table::fifelse(
      dt[["is_euadb"]],
      "euadb_overridden",
      data.table::fifelse(
        dt[["area_reported"]],
        "reported_area",
        "derived_from_production"
      )
    )
  )

  data.table::setorderv(dt, c("polity_code", "item_prod_code", "year"))
  data.table::set(
    dt,
    j = "series_id",
    value = data.table::rleid(dt[["polity_code"]], dt[["item_prod_code"]])
  )
  dt
}

.fsd_attach_euadb <- function(dt, euadb_coverage) {
  if (is.null(euadb_coverage) || nrow(euadb_coverage) == 0L) {
    return(dt)
  }
  eu_pol <- .fsd_resolve_polity(euadb_coverage)
  eu_yr <- suppressWarnings(as.integer(euadb_coverage[["year"]]))
  eu_ic <- suppressWarnings(as.integer(euadb_coverage[["item_prod_code"]]))
  ok <- !is.na(eu_pol) & nzchar(trimws(eu_pol)) & !is.na(eu_yr) & !is.na(eu_ic)
  if (!any(ok)) {
    return(dt)
  }
  eu_dt <- unique(data.table::data.table(
    polity_code = eu_pol[ok],
    item_prod_code = eu_ic[ok],
    year = eu_yr[ok]
  ))
  hit <- !is.na(
    eu_dt[dt, on = c("polity_code", "item_prod_code", "year"), which = TRUE]
  )
  data.table::set(dt, j = "is_euadb", value = dt[["is_euadb"]] | hit)
  dt
}

.fsd_attach_dm_yield <- function(dt, dm_yield) {
  data.table::set(dt, j = "yield_dm", value = rep(NA_real_, nrow(dt)))
  if (is.null(dm_yield) || nrow(dm_yield) == 0L) {
    return(dt)
  }
  dm_pol <- .fsd_resolve_polity(dm_yield)
  dm_yr <- suppressWarnings(as.integer(dm_yield[["year"]]))
  dm_y <- suppressWarnings(as.numeric(dm_yield[["yield_dm"]]))
  ok <- !is.na(dm_pol) &
    nzchar(trimws(dm_pol)) &
    !is.na(dm_yr) &
    is.finite(dm_y) &
    dm_y > 0
  if (!any(ok)) {
    return(dt)
  }
  dm_dt <- data.table::data.table(
    polity_code = dm_pol[ok],
    year = dm_yr[ok],
    yield_dm = dm_y[ok]
  )
  dm_dt <- dm_dt[,
    list(yield_dm = mean(get("yield_dm"))),
    by = c("polity_code", "year")
  ]
  idx <- dm_dt[dt, on = c("polity_code", "year"), which = TRUE]
  data.table::set(dt, j = "yield_dm", value = dm_dt[["yield_dm"]][idx])
  dt
}

.fsd_attach_item_meta <- function(dt, item_lut) {
  idx <- match(dt[["item_prod_code"]], item_lut[["item_prod_code"]])
  data.table::set(dt, j = "item_prod", value = item_lut[["item_prod"]][idx])
  data.table::set(
    dt,
    j = "kgdm_per_kgfm",
    value = item_lut[["kgdm_per_kgfm"]][idx]
  )
  dt
}

.fsd_collapse_flags <- function(flags) {
  vals <- sort(unique(flags[!is.na(flags) & nzchar(trimws(flags))]))
  if (length(vals) == 0L) {
    return(NA_character_)
  }
  paste(vals, collapse = ";")
}

.fsd_pow10_info <- function(fold, dex_tol) {
  if (!is.finite(fold) || fold <= 0) {
    return(list(nearest = NA_real_, dex_err = NA_real_, is_near = FALSE))
  }
  mag <- max(fold, 1 / fold)
  l10 <- log10(mag)
  k <- round(l10)
  dex_err <- abs(l10 - k)
  list(
    nearest = 10^k,
    dex_err = dex_err,
    is_near = k >= 1 && dex_err <= dex_tol
  )
}

# -- Two-sided plateau and spike detection ------------------------------------

.fsd_detect_events <- function(series_dt, dir_mode, thr) {
  groups <- split(series_dt, series_dt[["series_id"]])
  found <- lapply(groups, .fsd_scan_one_series, dir_mode = dir_mode, thr = thr)
  found <- found[!vapply(found, is.null, logical(1L))]
  if (length(found) == 0L) {
    return(NULL)
  }
  data.table::rbindlist(found)
}

.fsd_scan_one_series <- function(g, dir_mode, thr) {
  n <- nrow(g)
  if (n < 2L * thr$min_flank + 1L) {
    return(NULL)
  }
  yr <- g[["year"]]
  val <- g[["value"]]
  cands <- .fsd_collect_candidates(yr, val, dir_mode, thr)
  if (length(cands) == 0L) {
    return(NULL)
  }
  selected <- .fsd_select_non_overlapping(cands, n)
  .fsd_enrich_series_events(g, selected, thr)
}

.fsd_collect_candidates <- function(yr, val, dir_mode, thr) {
  n <- length(yr)
  max_obs <- min(thr$max_width, n - 2L * thr$min_flank)
  if (max_obs < 1L) {
    return(list())
  }
  out <- list()
  k <- 0L
  for (w in seq_len(max_obs)) {
    i_hi <- n - w - thr$min_flank + 1L
    if (i_hi < thr$min_flank + 1L) {
      next
    }
    for (i in seq.int(thr$min_flank + 1L, i_hi)) {
      j <- i + w - 1L
      cand <- .fsd_eval_window(yr, val, i, j, dir_mode, thr)
      if (!is.null(cand)) {
        k <- k + 1L
        out[[k]] <- cand
      }
    }
  }
  out
}

.fsd_eval_window <- function(yr, val, i, j, dir_mode, thr) {
  span <- yr[[j]] - yr[[i]] + 1L
  if (span > thr$max_width) {
    return(NULL)
  }
  pre_idx <- which(yr < yr[[i]] & yr >= yr[[i]] - thr$flank_window)
  post_idx <- which(yr > yr[[j]] & yr <= yr[[j]] + thr$flank_window)
  if (length(pre_idx) < thr$min_flank || length(post_idx) < thr$min_flank) {
    return(NULL)
  }
  pre_med <- stats::median(val[pre_idx])
  post_med <- stats::median(val[post_idx])
  if (
    !is.finite(pre_med) ||
      !is.finite(post_med) ||
      pre_med <= 0 ||
      post_med <= 0
  ) {
    return(NULL)
  }
  run_v <- val[seq.int(i, j)]
  ratio_thr <- thr$ratio_threshold
  is_up <- dir_mode %in%
    c("both", "up") &&
    min(run_v) >= ratio_thr * pre_med &&
    min(run_v) >= ratio_thr * post_med &&
    max(run_v) >= thr$min_value
  is_dn <- dir_mode %in%
    c("both", "down") &&
    max(run_v) <= pre_med / ratio_thr &&
    max(run_v) <= post_med / ratio_thr &&
    max(pre_med, post_med) >= thr$min_value
  if (!is_up && !is_dn) {
    return(NULL)
  }
  dir_lbl <- if (is_up) "up" else "down"
  med_run <- stats::median(run_v)
  fold_pre <- if (is_up) med_run / pre_med else pre_med / med_run
  fold_post <- if (is_up) med_run / post_med else post_med / med_run
  list(
    i = as.integer(i),
    j = as.integer(j),
    span_years = as.integer(span),
    n_obs = as.integer(j - i + 1L),
    n_pre_flank = as.integer(length(pre_idx)),
    n_post_flank = as.integer(length(post_idx)),
    direction = dir_lbl,
    pre_baseline = pre_med,
    run_median = med_run,
    post_baseline = post_med,
    ratio_pre = med_run / pre_med,
    ratio_post = med_run / post_med,
    min_fold = min(fold_pre, fold_post)
  )
}

.fsd_select_non_overlapping <- function(cands, n) {
  cand_dt <- data.table::rbindlist(cands)
  ord <- order(
    -cand_dt[["span_years"]],
    -cand_dt[["n_obs"]],
    -cand_dt[["min_fold"]]
  )
  cand_dt <- cand_dt[ord]
  used <- rep(FALSE, n)
  keep <- logical(nrow(cand_dt))
  for (k in seq_len(nrow(cand_dt))) {
    rng <- seq.int(cand_dt[["i"]][[k]], cand_dt[["j"]][[k]])
    if (any(used[rng])) {
      next
    }
    used[rng] <- TRUE
    keep[[k]] <- TRUE
  }
  cand_dt[keep]
}

.fsd_enrich_series_events <- function(g, selected, thr) {
  n_ev <- nrow(selected)
  rows <- vector("list", n_ev)
  for (k in seq_len(n_ev)) {
    i <- selected[["i"]][[k]]
    j <- selected[["j"]][[k]]
    rng <- seq.int(i, j)
    yrs <- g[["year"]][rng]
    sy <- yrs[[1L]]
    ey <- yrs[[length(yrs)]]
    vals <- g[["value"]][rng]
    pre_b <- selected[["pre_baseline"]][[k]]
    post_b <- selected[["post_baseline"]][[k]]
    interp_v <- .fsd_interp_run(yrs, sy, ey, pre_b, post_b)
    kgdm <- g[["kgdm_per_kgfm"]][rng]
    ydm <- g[["yield_dm"]][rng]
    dm_v <- vals * kgdm
    dm_i <- interp_v * kgdm
    ha_v <- dm_v / ydm
    ha_i <- dm_i / ydm
    src_u <- unique(g[["area_source"]][rng])
    area_src <- if (length(src_u) == 1L) src_u[[1L]] else "mixed"
    geom_fold <- sqrt(
      selected[["ratio_pre"]][[k]] * selected[["ratio_post"]][[k]]
    )
    p10 <- .fsd_pow10_info(geom_fold, thr$pow10_dex_tol)

    rows[[k]] <- list(
      series_id = g[["series_id"]][[1L]],
      polity_code = g[["polity_code"]][[1L]],
      item_prod_code = g[["item_prod_code"]][[1L]],
      item_prod = g[["item_prod"]][[1L]],
      direction = selected[["direction"]][[k]],
      start_year = as.integer(sy),
      end_year = as.integer(ey),
      span_years = selected[["span_years"]][[k]],
      n_obs = selected[["n_obs"]][[k]],
      n_pre_flank = selected[["n_pre_flank"]][[k]],
      n_post_flank = selected[["n_post_flank"]][[k]],
      pre_baseline = pre_b,
      run_median = selected[["run_median"]][[k]],
      post_baseline = post_b,
      ratio_pre = selected[["ratio_pre"]][[k]],
      ratio_post = selected[["ratio_post"]][[k]],
      min_fold = selected[["min_fold"]][[k]],
      nearest_pow10 = p10$nearest,
      pow10_dex_err = p10$dex_err,
      is_near_pow10 = p10$is_near,
      area_source = area_src,
      n_euadb_years = as.integer(sum(g[["is_euadb"]][rng])),
      fao_flags = .fsd_collapse_flags(g[["fao_flag"]][rng]),
      run_fm_tonnes = sum(vals),
      run_dm_tonnes = .fsd_sum_or_na(dm_v),
      run_derived_ha = .fsd_sum_or_na(ha_v),
      excess_fm_tonnes = sum(vals - interp_v),
      excess_dm_tonnes = .fsd_sum_or_na(dm_v - dm_i),
      excess_derived_ha = .fsd_sum_or_na(ha_v - ha_i)
    )
  }
  data.table::rbindlist(rows)
}

.fsd_interp_run <- function(years, start_year, end_year, pre_base, post_base) {
  denom <- as.numeric((end_year + 1L) - (start_year - 1L))
  frac <- (as.numeric(years) - as.numeric(start_year - 1L)) / denom
  pre_base + frac * (post_base - pre_base)
}

.fsd_sum_or_na <- function(x) {
  if (length(x) == 0L) {
    return(0)
  }
  if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE)
}

# -- Output assembly and treatment comparison ---------------------------------

.fsd_assemble_outputs <- function(series_dt, raw_events, treatment) {
  if (is.null(raw_events) || nrow(raw_events) == 0L) {
    events_tbl <- .fsd_empty_events()
  } else {
    ord <- order(
      -abs(raw_events[["excess_fm_tonnes"]]),
      raw_events[["polity_code"]],
      raw_events[["item_prod_code"]],
      raw_events[["start_year"]]
    )
    ev_dt <- raw_events[ord]
    data.table::set(ev_dt, j = "event_id", value = seq_len(nrow(ev_dt)))
    events_tbl <- .fsd_shape_events(ev_dt)
  }

  row_map <- .fsd_map_rows_to_events(series_dt, events_tbl)
  rows_tbl <- .fsd_build_rows_tbl(series_dt, row_map, treatment)
  trt_cmp <- .fsd_compare_treatments(series_dt, row_map)
  summary_tbl <- .fsd_build_summary(
    series_dt = series_dt,
    events_tbl = events_tbl,
    rows_tbl = rows_tbl,
    treatment = treatment
  )

  list(
    events = events_tbl,
    rows = rows_tbl,
    treatment_comparison = trt_cmp,
    summary = summary_tbl
  )
}

.fsd_shape_events <- function(ev_dt) {
  cols <- c(
    "event_id",
    "polity_code",
    "item_prod_code",
    "item_prod",
    "direction",
    "start_year",
    "end_year",
    "span_years",
    "n_obs",
    "n_pre_flank",
    "n_post_flank",
    "pre_baseline",
    "run_median",
    "post_baseline",
    "ratio_pre",
    "ratio_post",
    "min_fold",
    "nearest_pow10",
    "pow10_dex_err",
    "is_near_pow10",
    "area_source",
    "n_euadb_years",
    "fao_flags",
    "run_fm_tonnes",
    "run_dm_tonnes",
    "run_derived_ha",
    "excess_fm_tonnes",
    "excess_dm_tonnes",
    "excess_derived_ha"
  )
  tibble::as_tibble(ev_dt[, cols, with = FALSE])
}

.fsd_map_rows_to_events <- function(series_dt, events_tbl) {
  n <- nrow(series_dt)
  ev_id <- rep(NA_integer_, n)
  dir_v <- rep(NA_character_, n)
  pre_b <- rep(NA_real_, n)
  post_b <- rep(NA_real_, n)
  sy_v <- rep(NA_integer_, n)
  ey_v <- rep(NA_integer_, n)

  if (nrow(events_tbl) > 0L) {
    ser_key <- paste(
      series_dt[["polity_code"]],
      series_dt[["item_prod_code"]],
      sep = "\r"
    )
    yr_v <- series_dt[["year"]]
    idx_by_key <- split(seq_len(n), ser_key)

    for (k in seq_len(nrow(events_tbl))) {
      key <- paste(
        events_tbl[["polity_code"]][[k]],
        events_tbl[["item_prod_code"]][[k]],
        sep = "\r"
      )
      cand_i <- idx_by_key[[key]]
      if (is.null(cand_i)) {
        next
      }
      sy <- events_tbl[["start_year"]][[k]]
      ey <- events_tbl[["end_year"]][[k]]
      hit <- cand_i[yr_v[cand_i] >= sy & yr_v[cand_i] <= ey]
      if (length(hit) == 0L) {
        next
      }
      ev_id[hit] <- events_tbl[["event_id"]][[k]]
      dir_v[hit] <- events_tbl[["direction"]][[k]]
      pre_b[hit] <- events_tbl[["pre_baseline"]][[k]]
      post_b[hit] <- events_tbl[["post_baseline"]][[k]]
      sy_v[hit] <- sy
      ey_v[hit] <- ey
    }
  }

  list(
    event_id = ev_id,
    is_flagged = !is.na(ev_id),
    direction = dir_v,
    pre_baseline = pre_b,
    post_baseline = post_b,
    start_year = sy_v,
    end_year = ey_v
  )
}

.fsd_apply_treatment_vec <- function(val, year, row_map, treatment) {
  adj <- val
  flg <- row_map$is_flagged
  if (!any(flg) || treatment %in% c("legacy", "flag_only")) {
    return(adj)
  }
  if (identical(treatment, "interpolate_neighbors")) {
    idx <- which(flg)
    adj[idx] <- .fsd_interp_run(
      years = year[idx],
      start_year = row_map$start_year[idx],
      end_year = row_map$end_year[idx],
      pre_base = row_map$pre_baseline[idx],
      post_base = row_map$post_baseline[idx]
    )
    return(adj)
  }
  if (identical(treatment, "divide_by_10")) {
    up_idx <- which(flg & row_map$direction == "up")
    adj[up_idx] <- val[up_idx] / 10
    return(adj)
  }
  adj
}

.fsd_build_rows_tbl <- function(series_dt, row_map, treatment) {
  val_leg <- series_dt[["value"]]
  val_adj <- .fsd_apply_treatment_vec(
    val = val_leg,
    year = series_dt[["year"]],
    row_map = row_map,
    treatment = treatment
  )
  kgdm <- series_dt[["kgdm_per_kgfm"]]
  ydm <- series_dt[["yield_dm"]]
  dm_leg <- val_leg * kgdm
  dm_adj <- val_adj * kgdm
  ha_leg <- dm_leg / ydm
  ha_adj <- dm_adj / ydm

  tibble::tibble(
    polity_code = series_dt[["polity_code"]],
    item_prod_code = series_dt[["item_prod_code"]],
    item_prod = series_dt[["item_prod"]],
    year = series_dt[["year"]],
    fao_flag = series_dt[["fao_flag"]],
    area_source = series_dt[["area_source"]],
    event_id = row_map$event_id,
    is_flagged = row_map$is_flagged,
    direction = row_map$direction,
    pre_baseline = row_map$pre_baseline,
    post_baseline = row_map$post_baseline,
    value_legacy = val_leg,
    value_adjusted = val_adj,
    adjusted = val_adj != val_leg,
    dm_tonnes_legacy = dm_leg,
    dm_tonnes_adjusted = dm_adj,
    yield_dm = ydm,
    derived_ha_legacy = ha_leg,
    derived_ha_adjusted = ha_adj,
    method_fodder_spike = rep(as.character(treatment), nrow(series_dt))
  )
}

.fsd_compare_treatments <- function(series_dt, row_map) {
  val_leg <- series_dt[["value"]]
  kgdm <- series_dt[["kgdm_per_kgfm"]]
  ydm <- series_dt[["yield_dm"]]
  dm_leg <- val_leg * kgdm
  ha_leg <- dm_leg / ydm
  flg <- row_map$is_flagged
  is_der <- series_dt[["area_source"]] == "derived_from_production"

  trts <- .fsd_valid_treatments()
  rows <- lapply(trts, function(tr) {
    val_adj <- .fsd_apply_treatment_vec(
      val_leg,
      series_dt[["year"]],
      row_map,
      tr
    )
    dm_adj <- val_adj * kgdm
    ha_adj <- dm_adj / ydm
    d_fm <- val_adj - val_leg
    d_dm <- dm_adj - dm_leg
    d_ha <- ha_adj - ha_leg

    tibble::tibble(
      treatment = tr,
      n_rows_flagged = as.integer(sum(flg)),
      n_rows_adjusted = as.integer(sum(val_adj != val_leg)),
      fm_tonnes_total = sum(val_adj),
      dm_tonnes_total = .fsd_sum_or_na(dm_adj),
      derived_ha_total = .fsd_sum_or_na(ha_adj),
      fm_tonnes_flagged = sum(val_adj[flg]),
      dm_tonnes_flagged = .fsd_sum_or_na(dm_adj[flg]),
      derived_ha_flagged = .fsd_sum_or_na(ha_adj[flg]),
      delta_fm_tonnes = sum(d_fm),
      delta_dm_tonnes = .fsd_sum_or_na(d_dm),
      delta_derived_ha = .fsd_sum_or_na(d_ha),
      delta_fm_derived_only = sum(d_fm[is_der]),
      delta_dm_derived_only = .fsd_sum_or_na(d_dm[is_der]),
      delta_ha_derived_only = .fsd_sum_or_na(d_ha[is_der])
    )
  })
  dplyr::bind_rows(rows)
}

.fsd_build_summary <- function(series_dt, events_tbl, rows_tbl, treatment) {
  flg <- rows_tbl[["is_flagged"]]
  d_fm <- rows_tbl[["value_adjusted"]] - rows_tbl[["value_legacy"]]
  d_dm <- rows_tbl[["dm_tonnes_adjusted"]] - rows_tbl[["dm_tonnes_legacy"]]
  d_ha <- rows_tbl[["derived_ha_adjusted"]] - rows_tbl[["derived_ha_legacy"]]

  tibble::tibble(
    treatment = as.character(treatment),
    n_series_scanned = as.integer(data.table::uniqueN(series_dt[[
      "series_id"
    ]])),
    n_rows_scanned = as.integer(nrow(series_dt)),
    n_events = as.integer(nrow(events_tbl)),
    n_events_up = as.integer(sum(events_tbl[["direction"]] == "up")),
    n_events_down = as.integer(sum(events_tbl[["direction"]] == "down")),
    n_events_single_year = as.integer(sum(events_tbl[["span_years"]] == 1L)),
    n_events_multi_year = as.integer(sum(events_tbl[["span_years"]] > 1L)),
    n_events_derived_area = as.integer(sum(
      events_tbl[["area_source"]] == "derived_from_production"
    )),
    n_events_euadb_overridden = as.integer(sum(
      events_tbl[["area_source"]] == "euadb_overridden"
    )),
    n_events_reported_area = as.integer(sum(
      events_tbl[["area_source"]] == "reported_area"
    )),
    n_events_mixed_area = as.integer(sum(
      events_tbl[["area_source"]] == "mixed"
    )),
    n_rows_flagged = as.integer(sum(flg)),
    n_rows_adjusted = as.integer(sum(rows_tbl[["adjusted"]])),
    flagged_fm_tonnes = sum(rows_tbl[["value_legacy"]][flg]),
    flagged_dm_tonnes = .fsd_sum_or_na(rows_tbl[["dm_tonnes_legacy"]][flg]),
    flagged_derived_ha = .fsd_sum_or_na(rows_tbl[["derived_ha_legacy"]][flg]),
    delta_fm_tonnes = sum(d_fm),
    delta_dm_tonnes = .fsd_sum_or_na(d_dm),
    delta_derived_ha = .fsd_sum_or_na(d_ha)
  )
}

# -- Empty constructors and provenance helper ---------------------------------

.fsd_empty_series_dt <- function() {
  data.table::data.table(
    polity_code = character(),
    item_prod_code = integer(),
    year = integer(),
    value = numeric(),
    fao_flag = character(),
    is_euadb = logical(),
    area_reported = logical(),
    yield_dm = numeric(),
    item_prod = character(),
    kgdm_per_kgfm = numeric(),
    area_source = character(),
    series_id = integer()
  )
}

.fsd_empty_events <- function() {
  tibble::tibble(
    event_id = integer(),
    polity_code = character(),
    item_prod_code = integer(),
    item_prod = character(),
    direction = character(),
    start_year = integer(),
    end_year = integer(),
    span_years = integer(),
    n_obs = integer(),
    n_pre_flank = integer(),
    n_post_flank = integer(),
    pre_baseline = numeric(),
    run_median = numeric(),
    post_baseline = numeric(),
    ratio_pre = numeric(),
    ratio_post = numeric(),
    min_fold = numeric(),
    nearest_pow10 = numeric(),
    pow10_dex_err = numeric(),
    is_near_pow10 = logical(),
    area_source = character(),
    n_euadb_years = integer(),
    fao_flags = character(),
    run_fm_tonnes = numeric(),
    run_dm_tonnes = numeric(),
    run_derived_ha = numeric(),
    excess_fm_tonnes = numeric(),
    excess_dm_tonnes = numeric(),
    excess_derived_ha = numeric()
  )
}

.fsd_empty_rows <- function() {
  tibble::tibble(
    polity_code = character(),
    item_prod_code = integer(),
    item_prod = character(),
    year = integer(),
    fao_flag = character(),
    area_source = character(),
    event_id = integer(),
    is_flagged = logical(),
    direction = character(),
    pre_baseline = numeric(),
    post_baseline = numeric(),
    value_legacy = numeric(),
    value_adjusted = numeric(),
    adjusted = logical(),
    dm_tonnes_legacy = numeric(),
    dm_tonnes_adjusted = numeric(),
    yield_dm = numeric(),
    derived_ha_legacy = numeric(),
    derived_ha_adjusted = numeric(),
    method_fodder_spike = character()
  )
}

.fsd_empty_result <- function(treatment) {
  trts <- .fsd_valid_treatments()
  list(
    events = .fsd_empty_events(),
    rows = .fsd_empty_rows(),
    treatment_comparison = tibble::tibble(
      treatment = trts,
      n_rows_flagged = rep(0L, length(trts)),
      n_rows_adjusted = rep(0L, length(trts)),
      fm_tonnes_total = rep(0, length(trts)),
      dm_tonnes_total = rep(NA_real_, length(trts)),
      derived_ha_total = rep(NA_real_, length(trts)),
      fm_tonnes_flagged = rep(0, length(trts)),
      dm_tonnes_flagged = rep(NA_real_, length(trts)),
      derived_ha_flagged = rep(NA_real_, length(trts)),
      delta_fm_tonnes = rep(0, length(trts)),
      delta_dm_tonnes = rep(NA_real_, length(trts)),
      delta_derived_ha = rep(NA_real_, length(trts)),
      delta_fm_derived_only = rep(0, length(trts)),
      delta_dm_derived_only = rep(NA_real_, length(trts)),
      delta_ha_derived_only = rep(NA_real_, length(trts))
    ),
    summary = tibble::tibble(
      treatment = as.character(treatment),
      n_series_scanned = 0L,
      n_rows_scanned = 0L,
      n_events = 0L,
      n_events_up = 0L,
      n_events_down = 0L,
      n_events_single_year = 0L,
      n_events_multi_year = 0L,
      n_events_derived_area = 0L,
      n_events_euadb_overridden = 0L,
      n_events_reported_area = 0L,
      n_events_mixed_area = 0L,
      n_rows_flagged = 0L,
      n_rows_adjusted = 0L,
      flagged_fm_tonnes = 0,
      flagged_dm_tonnes = NA_real_,
      flagged_derived_ha = NA_real_,
      delta_fm_tonnes = 0,
      delta_dm_tonnes = NA_real_,
      delta_derived_ha = NA_real_
    )
  )
}

.fsd_carry_all <- function(res, data, dm_yield, euadb_coverage) {
  lapply(
    res,
    function(tbl) whep_carry_access(tbl, data, dm_yield, euadb_coverage)
  )
}
