# ---- International-yields seam-jump diagnostic (whep#1544) ------------------

#' Diagnose seam jumps in international historical yields
#'
#' @description
#' Scans historical yield time series (such as the `international-yields` pin)
#' for persistent step discontinuities across historical-to-FAOSTAT splice seams
#' (`whep#1544`), including basis switches where pre-1960 yields reflect
#' centrifugal sugar or gur rather than fresh sugar cane (for example India,
#' Pakistan, and Myanmar sugar cane at 1960) as well as power-of-10 unit breaks
#' across any crop and polity.
#'
#' Unlike a one-sided spike filter or a single-year ratio check, this detector
#' requires both a sharp seam step (`seam_year - 1` to `seam_year`) and a
#' same-direction persistent shift between the pre-seam window median and the
#' post-seam anchor median. Flat series, smooth secular yield trends, and
#' single-year seam shocks whose level immediately reverts stay unflagged.
#'
#' Three Policy-18 candidate treatments (`"legacy"`, `"flag_only"`, and
#' `"rebase_to_post1960"`) are compared without changing any default build
#' output. When harvested area (`ha`) is present on `data` or supplied via
#' `harvested_area`, the diagnostic also quantifies implied pre-seam production
#' in tonnes and the tonnage delta against `"legacy"`.
#'
#' @details
#' For each `(polity_code, item_prod_code)` (or raw `(area_code, item_code)`)
#' series with positive finite yields below `yield_cap`, each candidate seam
#' year `s` in `seam_years` (default `c(1960L, 1961L)`) is evaluated when both
#' edge years `s - 1` (`pre_edge_yield`) and `s` (`post_edge_yield`) exist, the
#' pre-seam window from `s - pre_window` to `s - 1` has at least `min_pre_obs`
#' observations (`pre_median`), and the post-seam anchor window from `s` to
#' `s + post_window - 1` has at least `min_post_obs` observations
#' (`post_anchor`).
#'
#' An upward seam jump requires `post_edge_yield / pre_edge_yield >= step_ratio`
#' and `post_anchor / pre_median >= window_ratio`. A downward seam jump requires
#' `post_edge_yield / pre_edge_yield <= 1 / step_ratio` and
#' `post_anchor / pre_median <= 1 / window_ratio`. If a series triggers multiple
#' candidate years in `seam_years`, the seam with the largest minimum fold
#' (`min_fold`) is retained, breaking ties by earliest `seam_year`.
#'
#' Each detected event is also checked for an opposite-direction consecutive
#' step (`>= step_ratio`) inside the pre-seam history (`has_internal_reversal`,
#' `internal_break_year`), flagging series such as India sugar cane (which
#' dropped 0.325x from 1949 to 1950 before jumping 2.767x in 1960) where
#' full-history rebasing would also rescale an earlier regime.
#'
#' Three candidate treatments are quantified in `treatment_comparison`, and the
#' selected `treatment` populates `rows$yield_adjusted` and
#' `rows$method_int_yield_seam`:
#' - `"legacy"` (default): leaves every yield unchanged (Policy 18 baseline).
#' - `"flag_only"`: leaves every yield unchanged while flagging pre-seam rows
#'   and stamping `"flag_only"` provenance.
#' - `"rebase_to_post1960"`: multiplies every pre-seam row (`year < seam_year`)
#'   of a flagged series by `rebase_factor = post_anchor / pre_edge_yield`,
#'   preserving exact pre-seam relative growth rates while anchoring
#'   `seam_year - 1` onto `post_anchor` (the 1960-1962 median by default).
#'
#' @param data Data frame or tibble of yield observations carrying `year`,
#'   `yield` (tonnes per hectare), one item code column (`item_prod_code` or
#'   legacy `item_code`), and one territorial key column (`polity_code`,
#'   `reporting_polity_code`, or legacy `area_code`). Optional column `ha`
#'   (harvested area in hectares) is used when `harvested_area` is `NULL`.
#' @param harvested_area Optional data frame or tibble supplying harvested area
#'   with `year`, `ha`, one item code column (`item_prod_code` or `item_code`),
#'   and one territorial key column (`polity_code`, `reporting_polity_code`, or
#'   `area_code`). Default `NULL`.
#' @param treatment Character scalar selecting the treatment applied to
#'   `rows$yield_adjusted`: one of `"legacy"` (default), `"flag_only"`, or
#'   `"rebase_to_post1960"`.
#' @param direction Character scalar selecting which seam-jump directions to
#'   detect: `"both"` (default), `"up"`, or `"down"`.
#' @param thresholds Named list overriding detection parameters:
#'   - `seam_years`: Integer vector of candidate seam transition years.
#'     Default `c(1960L, 1961L)`.
#'   - `step_ratio`: Finite number strictly greater than `1` giving the minimum
#'     single-year seam step fold. Default `2`.
#'   - `window_ratio`: Finite number `>= 1` giving the minimum fold shift
#'     between `post_anchor` and `pre_median`. Default `2`.
#'   - `pre_window`: Positive integer calendar-year width of the pre-seam
#'     window ending at `seam_year - 1`. Default `5L`.
#'   - `post_window`: Positive integer calendar-year width of the post-seam
#'     anchor window starting at `seam_year`. Default `3L`.
#'   - `min_pre_obs`: Positive integer minimum observations in the pre-seam
#'     window. Default `2L`.
#'   - `min_post_obs`: Positive integer minimum observations in the post-seam
#'     anchor window. Default `2L`.
#'   - `yield_cap`: Positive numeric upper yield filter (`yield < yield_cap`;
#'     `Inf` allowed). Default `Inf`; pass `100` to match `.read_int_yields()`.
#'   - `pow10_dex_tol`: Positive numeric base-10 log tolerance for classifying
#'     near-power-of-10 unit breaks (`is_near_pow10`). Default `0.18`.
#'
#' @return A named list of four tibbles, each preserving restricted-input
#'   provenance via [whep_carry_access()]:
#'   - `events`: One row per detected seam jump with `event_id`, `polity_code`,
#'     `area_code`, `item_prod_code`, `item_prod`, `seam_year`, `direction`,
#'     `jump_class`, `n_pre_series`, `n_pre_window`, `n_post_window`,
#'     `pre_edge_yield`, `post_edge_yield`, `pre_median`, `post_anchor`,
#'     `step_ratio`, `window_ratio`, `min_fold`, `pre_to_post_ratio`,
#'     `rebase_factor`, `nearest_pow10`, `pow10_dex_err`, `is_near_pow10`,
#'     `has_internal_reversal`, `internal_break_year`, `max_yield_rebased`,
#'     `pre_prod_legacy_t`, `pre_prod_rebased_t`, `delta_pre_prod_t`, and
#'     `implied_prod_ratio`.
#'   - `rows`: Per-observation table with `polity_code`, `area_code`,
#'     `item_prod_code`, `item_prod`, `year`, `event_id`, `seam_year`,
#'     `is_flagged`, `direction`, `rebase_factor`, `yield_legacy`,
#'     `yield_adjusted`, `adjusted`, `ha`, `prod_legacy_t`, `prod_adjusted_t`,
#'     and `method_int_yield_seam`.
#'   - `treatment_comparison`: Three-row table comparing `"legacy"`,
#'     `"flag_only"`, and `"rebase_to_post1960"` on flagged row counts, yield
#'     ratios, and implied pre-seam production totals and deltas against
#'     `"legacy"`.
#'   - `summary`: One-row rollup of scanned series, seam-jump counts by
#'     direction and class, internal-reversal count, and active-treatment
#'     production totals and delta.
#'
#' @seealso [check_series_jumps()], [build_primary_production()]
#' @export
#'
#' @examples
#' cane <- tibble::tribble(
#'   ~polity_code,       ~item_prod_code, ~year, ~yield, ~ha,
#'   "IND-1949-2025",    156L,            1957L, 16.47,  2362482,
#'   "IND-1949-2025",    156L,            1958L, 16.51,  2379219,
#'   "IND-1949-2025",    156L,            1959L, 16.15,  2395977,
#'   "IND-1949-2025",    156L,            1960L, 44.69,  2412762,
#'   "IND-1949-2025",    156L,            1961L, 45.59,  2413000,
#'   "IND-1949-2025",    156L,            1962L, 42.33,  2456000,
#'   "PAK-WP-1949-1971", 156L,            1957L, 3.12,   358000,
#'   "PAK-WP-1949-1971", 156L,            1958L, 4.47,   365000,
#'   "PAK-WP-1949-1971", 156L,            1959L, 4.70,   372000,
#'   "PAK-WP-1949-1971", 156L,            1960L, 29.40,  380000,
#'   "PAK-WP-1949-1971", 156L,            1961L, 29.99,  388100,
#'   "PAK-WP-1949-1971", 156L,            1962L, 32.31,  444300
#' )
#' diag <- diagnose_int_yield_seam_jumps(cane)
#' diag$events[, c(
#'   "polity_code",
#'   "seam_year",
#'   "step_ratio",
#'   "pre_to_post_ratio",
#'   "rebase_factor"
#' )]
#' diag$treatment_comparison[, c(
#'   "treatment",
#'   "n_rows_adjusted",
#'   "delta_pre_prod_t",
#'   "pre_prod_ratio"
#' )]
diagnose_int_yield_seam_jumps <- function(
  data,
  harvested_area = NULL,
  treatment = c("legacy", "flag_only", "rebase_to_post1960"),
  direction = c("both", "up", "down"),
  thresholds = list()
) {
  trt <- rlang::arg_match(treatment)
  dir_mode <- rlang::arg_match(direction)
  thr <- .iys_validate_thresholds(thresholds)
  .iys_validate_inputs(data, harvested_area)

  series_dt <- .iys_prepare_series(
    data = data,
    harvested_area = harvested_area,
    thr = thr
  )
  if (nrow(series_dt) == 0L) {
    return(.iys_carry_all(
      .iys_empty_result(trt),
      data,
      harvested_area
    ))
  }

  raw_events <- .iys_detect_seams(series_dt, dir_mode, thr)
  built <- .iys_assemble_outputs(series_dt, raw_events, trt)
  .iys_carry_all(built, data, harvested_area)
}

# ---- International-yields pin scale-break diagnostic (whep#1657) -----------

# Audit a raw `international-yields` pin table for the pre-1962 scale defects
# documented in whep#1657:
#   1. Sustained pre-1962 stretches whose yields sit far below (`<= 0.2x`) or
#      above (`>= 5x`) the series' own 1961-1965 anchor, separating genuine
#      power-of-10 and discontinuous scale breaks from smooth century-long
#      secular yield growth.
#   2. Persistent step-break seams (`>= 3x` year-to-year jump backed by a
#      `>= 3x` shift between the preceding and following 5-year medians) up to
#      1962, catching both 1959->1960/1961->1962 merge seams and internal
#      historical table transitions.
#   3. Sustained pre-1962 violations of global post-1960 crop biological
#      envelopes, catching series whose 1961-1965 anchor is itself corrupted.
#   4. Spike-guard false-positive inversions where an isolated correct-scale
#      value inside a depressed stretch exceeds `5x` its +/-5-year rolling
#      median (e.g. Canada maize 1952, New Zealand barley 1869, Japan sugar
#      cane 1947).
#   5. Pre-1962 rows at or above `yield_cap` (100 t/ha) dropped on ingest by
#      `.read_int_yields()`, distinguishing genuine high-yield crops from
#      100x-1000x unit blow-ups.
#
# Uses integer `series_id` indices and `split()` rather than year-free
# territorial joins or groupings so `tests/testthat/test_join_audit.R` stays
# unchanged.
.check_int_yields_pin <- function(
  raw,
  anchor_years = 1961L:1965L,
  thresholds = list()
) {
  thr <- .iyd_thresholds(thresholds)
  dt <- .iyd_parse_raw(raw)
  if (nrow(dt) == 0L) {
    return(.iyd_empty_result())
  }
  anchor_vec <- .iyd_series_anchors(dt, anchor_years)
  crop_env <- .iyd_crop_envelopes(dt, min(anchor_years))
  seams <- .iyd_persistent_seams(dt, anchor_vec, thr)
  stretches <- .iyd_flagged_stretches(dt, anchor_vec, crop_env, seams, thr)
  scale_breaks <- stretches[
    stretches[["stretch_class"]] != "smooth_secular_trend",
    ,
    drop = FALSE
  ]
  bio_outliers <- .iyd_bio_outliers(dt, anchor_vec, crop_env, thr)
  spike_audit <- .iyd_spike_guard_audit(dt, anchor_vec, thr)
  spike_inv <- spike_audit[
    spike_audit[["verdict"]] == "false_positive_inversion",
    ,
    drop = FALSE
  ]
  dropped_hi <- .iyd_dropped_high_yield(dt, anchor_vec, crop_env, thr)
  list(
    ok = nrow(scale_breaks) == 0L &&
      nrow(seams) == 0L &&
      nrow(bio_outliers) == 0L &&
      nrow(spike_inv) == 0L,
    scale_breaks = scale_breaks,
    sustained_stretches = stretches,
    persistent_seams = seams,
    bio_outliers = bio_outliers,
    spike_guard_audit = spike_audit,
    spike_inversions = spike_inv,
    dropped_high_yield = dropped_hi
  )
}

.iyd_thresholds <- function(overrides) {
  defaults <- list(
    max_pre_year = 1961L,
    low_ratio = 0.2,
    high_ratio = 5,
    step_ratio = 3,
    seam_half_window = 5L,
    min_stretch_len = 2L,
    max_gap_years = 2L,
    pow10_dex_tol = 0.18,
    bio_low_mult = 0.01,
    bio_high_mult = 1,
    spike_ratio = 5,
    spike_half_window = 5L,
    yield_cap = 100,
    inversion_min_ratio = 0.35,
    inversion_max_ratio = 2.5
  )
  if (!is.list(overrides)) {
    cli::cli_abort("{.arg thresholds} must be a named list.")
  }
  if (length(overrides) == 0L) {
    return(defaults)
  }
  nms <- names(overrides)
  if (is.null(nms) || anyNA(nms) || any(!nzchar(nms))) {
    cli::cli_abort("Every entry in {.arg thresholds} must be named.")
  }
  bad <- setdiff(nms, names(defaults))
  if (length(bad) > 0L) {
    cli::cli_abort("Unknown threshold{?s}: {.field {bad}}.")
  }
  utils::modifyList(defaults, overrides)
}

.iyd_empty_result <- function() {
  empty_stretch <- tibble::tibble(
    area_code = integer(),
    item_code = integer(),
    side = character(),
    stretch_class = character(),
    start_year = integer(),
    end_year = integer(),
    n_rows = integer(),
    n_rows_lt_cap = integer(),
    n_bridged = integer(),
    bridged_years = character(),
    stretch_median = numeric(),
    anchor_yield = numeric(),
    ratio_to_anchor = numeric(),
    seam_year = integer(),
    seam_ratio = numeric(),
    nearest_pow10 = numeric(),
    pow10_dex_err = numeric(),
    violates_bio_envelope = logical()
  )
  empty_spike <- tibble::tibble(
    area_code = integer(),
    item_code = integer(),
    year = integer(),
    yield = numeric(),
    window_median = numeric(),
    spike_ratio = numeric(),
    anchor_yield = numeric(),
    ratio_yield_to_anchor = numeric(),
    ratio_median_to_anchor = numeric(),
    verdict = character()
  )
  list(
    ok = TRUE,
    scale_breaks = empty_stretch,
    sustained_stretches = empty_stretch,
    persistent_seams = tibble::tibble(
      area_code = integer(),
      item_code = integer(),
      seam_year = integer(),
      prev_yield = numeric(),
      yield = numeric(),
      step_ratio = numeric(),
      pre_median = numeric(),
      post_median = numeric(),
      pers_ratio = numeric(),
      anchor_yield = numeric(),
      nearest_pow10 = numeric(),
      pow10_dex_err = numeric(),
      is_pow10 = logical()
    ),
    bio_outliers = tibble::tibble(
      area_code = integer(),
      item_code = integer(),
      side = character(),
      start_year = integer(),
      end_year = integer(),
      n_rows = integer(),
      stretch_median = numeric(),
      crop_p01 = numeric(),
      crop_p50 = numeric(),
      crop_max = numeric(),
      anchor_yield = numeric(),
      ratio_to_anchor = numeric()
    ),
    spike_guard_audit = empty_spike,
    spike_inversions = empty_spike,
    dropped_high_yield = tibble::tibble(
      area_code = integer(),
      item_code = integer(),
      n_rows = integer(),
      start_year = integer(),
      end_year = integer(),
      median_yield = numeric(),
      max_yield = numeric(),
      anchor_yield = numeric(),
      ratio_to_anchor = numeric(),
      crop_max = numeric(),
      is_scale_break = logical()
    )
  )
}

.iyd_parse_raw <- function(raw) {
  if (!is.data.frame(raw)) {
    cli::cli_abort("{.arg raw} must be a data frame.")
  }
  .check_columns(
    raw,
    c("year", "area_code", "item_code", "yield"),
    "international_yields"
  )
  yr <- suppressWarnings(as.integer(raw[["year"]]))
  ac <- suppressWarnings(as.integer(raw[["area_code"]]))
  ic <- suppressWarnings(as.integer(raw[["item_code"]]))
  yd <- suppressWarnings(as.numeric(raw[["yield"]]))
  ok <- !is.na(yr) & !is.na(ac) & !is.na(ic) & is.finite(yd) & yd > 0
  if (!any(ok)) {
    return(data.table::data.table(
      year = integer(),
      area_code = integer(),
      item_code = integer(),
      yield = numeric(),
      series_id = integer()
    ))
  }
  dt <- data.table::data.table(
    year = yr[ok],
    area_code = ac[ok],
    item_code = ic[ok],
    yield = yd[ok]
  )
  dt <- dt[,
    list(yield = mean(get("yield"))),
    by = c("area_code", "item_code", "year")
  ]
  data.table::setorderv(dt, c("area_code", "item_code", "year"))
  data.table::set(
    dt,
    j = "series_id",
    value = data.table::rleid(dt[["area_code"]], dt[["item_code"]])
  )
  dt
}

.iyd_series_anchors <- function(dt, anchor_years) {
  n_series <- max(dt[["series_id"]])
  out <- rep(NA_real_, n_series)
  sub <- dt[dt[["year"]] %in% anchor_years]
  if (nrow(sub) == 0L) {
    return(out)
  }
  agg <- sub[,
    list(anchor_yield = stats::median(get("yield"))),
    by = "series_id"
  ]
  out[agg[["series_id"]]] <- agg[["anchor_yield"]]
  out
}

.iyd_crop_envelopes <- function(dt, min_post_year) {
  sub <- dt[dt[["year"]] >= min_post_year]
  if (nrow(sub) == 0L) {
    return(data.table::data.table(
      item_code = integer(),
      crop_p01 = numeric(),
      crop_p50 = numeric(),
      crop_p99 = numeric(),
      crop_max = numeric()
    ))
  }
  sub[,
    list(
      crop_p01 = as.numeric(stats::quantile(get("yield"), 0.01)),
      crop_p50 = stats::median(get("yield")),
      crop_p99 = as.numeric(stats::quantile(get("yield"), 0.99)),
      crop_max = max(get("yield"))
    ),
    by = "item_code"
  ]
}

.iyd_pow10_info <- function(ratio, dex_tol) {
  if (!is.finite(ratio) || ratio <= 0) {
    return(list(nearest = NA_real_, dex_err = NA_real_, is_pow10 = FALSE))
  }
  fold <- max(ratio, 1 / ratio)
  l10 <- log10(fold)
  k <- round(l10)
  dex_err <- abs(l10 - k)
  list(
    nearest = 10^k,
    dex_err = dex_err,
    is_pow10 = k >= 1 && dex_err <= dex_tol
  )
}

.iyd_persistent_seams <- function(dt, anchor_vec, thr) {
  empty <- .iyd_empty_result()$persistent_seams
  if (nrow(dt) < 2L) {
    return(empty)
  }
  sid <- dt[["series_id"]]
  yr <- dt[["year"]]
  yd <- dt[["yield"]]
  prev_sid <- data.table::shift(sid, 1L)
  prev_yr <- data.table::shift(yr, 1L)
  prev_yd <- data.table::shift(yd, 1L)
  same <- !is.na(prev_sid) & sid == prev_sid & yr == prev_yr + 1L
  ratio <- yd / prev_yd
  fold <- pmax(ratio, 1 / ratio)
  cand <- which(
    same &
      yr <= (thr$max_pre_year + 1L) &
      is.finite(fold) &
      fold >= thr$step_ratio
  )
  if (length(cand) == 0L) {
    return(empty)
  }
  cand_sids <- unique(sid[cand])
  sub <- dt[sid %in% cand_sids]
  by_sid <- split(sub, sub[["series_id"]])
  hw <- as.integer(thr$seam_half_window)
  rows <- vector("list", length(cand))
  keep_n <- 0L
  for (idx in cand) {
    s_id <- sid[idx]
    s_yr <- yr[idx]
    ser <- by_sid[[as.character(s_id)]]
    ser_yr <- ser[["year"]]
    ser_yd <- ser[["yield"]]
    pre_v <- ser_yd[ser_yr >= (s_yr - hw) & ser_yr < s_yr]
    post_v <- ser_yd[ser_yr >= s_yr & ser_yr <= (s_yr + hw - 1L)]
    if (length(pre_v) < 2L || length(post_v) < 2L) {
      next
    }
    pre_med <- stats::median(pre_v)
    post_med <- stats::median(post_v)
    pers_r <- post_med / pre_med
    pers_fold <- max(pers_r, 1 / pers_r)
    if (!is.finite(pers_fold) || pers_fold < thr$step_ratio) {
      next
    }
    p10 <- .iyd_pow10_info(pers_r, thr$pow10_dex_tol)
    keep_n <- keep_n + 1L
    rows[[keep_n]] <- list(
      area_code = dt[["area_code"]][idx],
      item_code = dt[["item_code"]][idx],
      seam_year = s_yr,
      prev_yield = prev_yd[idx],
      yield = yd[idx],
      step_ratio = ratio[idx],
      pre_median = pre_med,
      post_median = post_med,
      pers_ratio = pers_r,
      anchor_yield = anchor_vec[s_id],
      nearest_pow10 = p10$nearest,
      pow10_dex_err = p10$dex_err,
      is_pow10 = p10$is_pow10
    )
  }
  if (keep_n == 0L) {
    return(empty)
  }
  out <- data.table::rbindlist(rows[seq_len(keep_n)]) |>
    tibble::as_tibble()
  ord <- order(
    pmax(out$pers_ratio, 1 / out$pers_ratio),
    decreasing = TRUE
  )
  out[ord, , drop = FALSE]
}

.iyd_flagged_stretches <- function(dt, anchor_vec, crop_env, seams, thr) {
  empty <- .iyd_empty_result()$sustained_stretches
  pre_idx <- which(dt[["year"]] <= thr$max_pre_year)
  if (length(pre_idx) == 0L) {
    return(empty)
  }
  pre_sid <- dt[["series_id"]][pre_idx]
  anc <- anchor_vec[pre_sid]
  yd <- dt[["yield"]][pre_idx]
  rat <- yd / anc
  is_low <- !is.na(rat) & rat <= thr$low_ratio
  is_high <- !is.na(rat) & rat >= thr$high_ratio
  keep <- is_low | is_high
  if (!any(keep)) {
    return(empty)
  }
  flg_idx <- pre_idx[keep]
  flg <- data.table::data.table(
    series_id = dt[["series_id"]][flg_idx],
    area_code = dt[["area_code"]][flg_idx],
    item_code = dt[["item_code"]][flg_idx],
    year = dt[["year"]][flg_idx],
    yield = dt[["yield"]][flg_idx],
    side = ifelse(is_low[keep], "low", "high")
  )
  data.table::setorderv(flg, c("series_id", "side", "year"))
  grp_key <- paste(flg[["series_id"]], flg[["side"]], sep = ":")
  prev_key <- data.table::shift(grp_key, 1L)
  prev_yr <- data.table::shift(flg[["year"]], 1L)
  new_run <- is.na(prev_key) |
    grp_key != prev_key |
    (flg[["year"]] - prev_yr) > (thr$max_gap_years + 1L)
  run_id <- cumsum(new_run)
  runs <- split(flg, run_id)
  runs <- runs[vapply(runs, nrow, integer(1L)) >= thr$min_stretch_len]
  if (length(runs) == 0L) {
    return(empty)
  }
  run_sids <- unique(vapply(
    runs,
    function(g) g[["series_id"]][1L],
    integer(1L)
  ))
  sub_all <- dt[dt[["series_id"]] %in% run_sids]
  by_sid <- split(sub_all, sub_all[["series_id"]])
  env_idx <- match(
    vapply(runs, function(g) g[["item_code"]][1L], integer(1L)),
    crop_env[["item_code"]]
  )
  seam_keys <- if (nrow(seams) > 0L) {
    paste(seams[["area_code"]], seams[["item_code"]], sep = ":")
  } else {
    character()
  }
  rows <- vector("list", length(runs))
  for (i in seq_along(runs)) {
    g <- runs[[i]]
    s_id <- g[["series_id"]][1L]
    ac <- g[["area_code"]][1L]
    ic <- g[["item_code"]][1L]
    ser <- by_sid[[as.character(s_id)]]
    rows[[i]] <- .iyd_summarise_stretch(
      g = g,
      ser = ser,
      anc_y = anchor_vec[s_id],
      crop_p50 = if (is.na(env_idx[i])) {
        NA_real_
      } else {
        crop_env[["crop_p50"]][env_idx[i]]
      },
      crop_max = if (is.na(env_idx[i])) {
        NA_real_
      } else {
        crop_env[["crop_max"]][env_idx[i]]
      },
      has_seam = paste(ac, ic, sep = ":") %in% seam_keys,
      thr = thr
    )
  }
  out <- data.table::rbindlist(rows) |>
    tibble::as_tibble()
  ord <- order(
    out$stretch_class == "smooth_secular_trend",
    -out$n_rows,
    -pmax(out$ratio_to_anchor, 1 / out$ratio_to_anchor)
  )
  out[ord, , drop = FALSE]
}

.iyd_summarise_stretch <- function(
  g,
  ser,
  anc_y,
  crop_p50,
  crop_max,
  has_seam,
  thr
) {
  sy <- min(g[["year"]])
  ey <- max(g[["year"]])
  ser_yr <- ser[["year"]]
  ser_yd <- ser[["yield"]]
  bridged <- setdiff(ser_yr[ser_yr >= sy & ser_yr <= ey], g[["year"]])
  after_i <- which(ser_yr > ey)
  seam_yr <- if (length(after_i) > 0L) ser_yr[after_i[1L]] else NA_integer_
  seam_r <- if (length(after_i) > 0L) {
    ser_yd[after_i[1L]] / g[["yield"]][nrow(g)]
  } else {
    NA_real_
  }
  edge <- ser[ser_yr >= (sy - 1L) & ser_yr <= (ey + 2L)]
  max_jump <- .iyd_max_consec_jump(edge[["year"]], edge[["yield"]])
  med_y <- stats::median(g[["yield"]])
  rat <- med_y / anc_y
  fold <- max(rat, 1 / rat)
  p10_seam <- .iyd_pow10_info(seam_r, thr$pow10_dex_tol)
  p10_anc <- .iyd_pow10_info(rat, thr$pow10_dex_tol)
  bio_bad <- (!is.na(crop_p50) &&
    any(g[["yield"]] < thr$bio_low_mult * crop_p50)) ||
    (!is.na(crop_max) && any(g[["yield"]] > thr$bio_high_mult * crop_max))
  is_p10_break <- (has_seam && (p10_seam$is_pow10 || p10_anc$is_pow10)) ||
    (fold >= 50 && p10_anc$is_pow10)
  cls <- if (is_p10_break) {
    "pow10_scale_break"
  } else if (
    has_seam || max_jump >= thr$step_ratio || g[["side"]][1L] == "high"
  ) {
    "discontinuous_scale_break"
  } else if (bio_bad) {
    "bio_scale_outlier"
  } else {
    "smooth_secular_trend"
  }
  use_p10 <- if (is.finite(p10_seam$dex_err) && has_seam) p10_seam else p10_anc
  list(
    area_code = g[["area_code"]][1L],
    item_code = g[["item_code"]][1L],
    side = g[["side"]][1L],
    stretch_class = cls,
    start_year = sy,
    end_year = ey,
    n_rows = nrow(g),
    n_rows_lt_cap = sum(g[["yield"]] < thr$yield_cap),
    n_bridged = length(bridged),
    bridged_years = if (length(bridged) > 0L) {
      paste(bridged, collapse = ",")
    } else {
      ""
    },
    stretch_median = med_y,
    anchor_yield = anc_y,
    ratio_to_anchor = rat,
    seam_year = seam_yr,
    seam_ratio = seam_r,
    nearest_pow10 = use_p10$nearest,
    pow10_dex_err = use_p10$dex_err,
    violates_bio_envelope = bio_bad
  )
}

.iyd_max_consec_jump <- function(yrs, yds) {
  if (length(yrs) < 2L) {
    return(1)
  }
  consec <- diff(yrs) == 1L
  if (!any(consec)) {
    return(1)
  }
  r <- yds[-1L][consec] / yds[-length(yds)][consec]
  max(pmax(r, 1 / r), na.rm = TRUE)
}

.iyd_bio_outliers <- function(dt, anchor_vec, crop_env, thr) {
  empty <- .iyd_empty_result()$bio_outliers
  if (nrow(crop_env) == 0L) {
    return(empty)
  }
  pre_idx <- which(dt[["year"]] <= thr$max_pre_year)
  if (length(pre_idx) == 0L) {
    return(empty)
  }
  env_m <- match(dt[["item_code"]][pre_idx], crop_env[["item_code"]])
  p01 <- crop_env[["crop_p01"]][env_m]
  p50 <- crop_env[["crop_p50"]][env_m]
  cmax <- crop_env[["crop_max"]][env_m]
  yd <- dt[["yield"]][pre_idx]
  is_low <- !is.na(p50) & yd < thr$bio_low_mult * p50
  is_high <- !is.na(cmax) & yd > thr$bio_high_mult * cmax
  keep <- is_low | is_high
  if (!any(keep)) {
    return(empty)
  }
  idx <- pre_idx[keep]
  flg <- data.table::data.table(
    series_id = dt[["series_id"]][idx],
    area_code = dt[["area_code"]][idx],
    item_code = dt[["item_code"]][idx],
    year = dt[["year"]][idx],
    yield = dt[["yield"]][idx],
    crop_p01 = p01[keep],
    crop_p50 = p50[keep],
    crop_max = cmax[keep],
    side = ifelse(is_low[keep], "bio_low", "bio_high")
  )
  data.table::setorderv(flg, c("series_id", "side", "year"))
  grp_key <- paste(flg[["series_id"]], flg[["side"]], sep = ":")
  prev_key <- data.table::shift(grp_key, 1L)
  prev_yr <- data.table::shift(flg[["year"]], 1L)
  run_id <- cumsum(
    is.na(prev_key) |
      grp_key != prev_key |
      (flg[["year"]] - prev_yr) > (thr$max_gap_years + 1L)
  )
  runs <- split(flg, run_id)
  runs <- runs[vapply(runs, nrow, integer(1L)) >= thr$min_stretch_len]
  if (length(runs) == 0L) {
    return(empty)
  }
  rows <- lapply(runs, function(g) {
    s_id <- g[["series_id"]][1L]
    anc_y <- anchor_vec[s_id]
    med_y <- stats::median(g[["yield"]])
    list(
      area_code = g[["area_code"]][1L],
      item_code = g[["item_code"]][1L],
      side = g[["side"]][1L],
      start_year = min(g[["year"]]),
      end_year = max(g[["year"]]),
      n_rows = nrow(g),
      stretch_median = med_y,
      crop_p01 = g[["crop_p01"]][1L],
      crop_p50 = g[["crop_p50"]][1L],
      crop_max = g[["crop_max"]][1L],
      anchor_yield = anc_y,
      ratio_to_anchor = med_y / anc_y
    )
  })
  out <- data.table::rbindlist(rows) |>
    tibble::as_tibble()
  out[order(-out$n_rows, out$area_code, out$item_code), , drop = FALSE]
}

.iyd_spike_guard_audit <- function(dt, anchor_vec, thr) {
  empty <- .iyd_empty_result()$spike_guard_audit
  sub <- dt[dt[["yield"]] < thr$yield_cap]
  if (nrow(sub) == 0L) {
    return(empty)
  }
  pre_mask <- sub[["year"]] <= thr$max_pre_year
  if (!any(pre_mask)) {
    return(empty)
  }
  hw <- as.integer(thr$spike_half_window)
  sid <- sub[["series_id"]]
  yr <- sub[["year"]]
  yd <- sub[["yield"]]
  # Exact lower bound on the centred +/-hw-year rolling median: because rows
  # are sorted and unique per (series_id, year), every in-window neighbour lies
  # within index offset [-hw, +hw]. Only rows exceeding `spike_ratio * min_win`
  # can exceed `spike_ratio * median_win`, cutting exact median evaluation to a
  # handful of candidate rows with zero approximation.
  min_win <- yd
  for (off in setdiff(seq.int(-hw, hw), 0L)) {
    sh_sid <- data.table::shift(sid, n = off)
    sh_yr <- data.table::shift(yr, n = off)
    sh_yd <- data.table::shift(yd, n = off)
    in_win <- !is.na(sh_sid) & sh_sid == sid & abs(sh_yr - yr) <= hw
    min_win <- ifelse(in_win & sh_yd < min_win, sh_yd, min_win)
  }
  cand <- which(pre_mask & yd > thr$spike_ratio * min_win)
  if (length(cand) == 0L) {
    return(empty)
  }
  wmed <- .iyd_window_medians(sid, yr, yd, cand, hw)
  hit <- !is.na(wmed) & yd[cand] > thr$spike_ratio * wmed
  if (!any(hit)) {
    return(empty)
  }
  hit_idx <- cand[hit]
  hit_med <- wmed[hit]
  hit_yd <- yd[hit_idx]
  hit_anc <- anchor_vec[sid[hit_idx]]
  r_y <- hit_yd / hit_anc
  r_m <- hit_med / hit_anc
  verdict <- ifelse(
    is.na(hit_anc),
    "unanchored",
    ifelse(
      r_y >= thr$inversion_min_ratio &
        r_y <= thr$inversion_max_ratio &
        r_m < thr$inversion_min_ratio,
      "false_positive_inversion",
      "true_positive_spike"
    )
  )
  out <- tibble::tibble(
    area_code = sub[["area_code"]][hit_idx],
    item_code = sub[["item_code"]][hit_idx],
    year = yr[hit_idx],
    yield = hit_yd,
    window_median = hit_med,
    spike_ratio = hit_yd / hit_med,
    anchor_yield = hit_anc,
    ratio_yield_to_anchor = r_y,
    ratio_median_to_anchor = r_m,
    verdict = verdict
  )
  out[
    order(out$verdict != "false_positive_inversion", -out$spike_ratio),
    ,
    drop = FALSE
  ]
}

.iyd_window_medians <- function(sid, yr, yd, cand, hw) {
  n_tot <- length(sid)
  vapply(
    cand,
    function(i) {
      lo <- max(1L, i - hw)
      hi <- min(n_tot, i + hw)
      idx <- seq.int(lo, hi)
      ok <- sid[idx] == sid[i] & abs(yr[idx] - yr[i]) <= hw
      stats::median(yd[idx[ok]])
    },
    numeric(1L)
  )
}

.iyd_dropped_high_yield <- function(dt, anchor_vec, crop_env, thr) {
  empty <- .iyd_empty_result()$dropped_high_yield
  sub <- dt[dt[["year"]] <= thr$max_pre_year & dt[["yield"]] >= thr$yield_cap]
  if (nrow(sub) == 0L) {
    return(empty)
  }
  groups <- split(sub, sub[["series_id"]])
  rows <- lapply(groups, function(g) {
    s_id <- g[["series_id"]][1L]
    ic <- g[["item_code"]][1L]
    anc_y <- anchor_vec[s_id]
    med_y <- stats::median(g[["yield"]])
    max_y <- max(g[["yield"]])
    env_i <- match(ic, crop_env[["item_code"]])
    cmax <- if (is.na(env_i)) NA_real_ else crop_env[["crop_max"]][env_i]
    rat <- med_y / anc_y
    is_brk <- (!is.na(rat) && rat >= thr$high_ratio) ||
      (!is.na(cmax) && max_y > cmax)
    list(
      area_code = g[["area_code"]][1L],
      item_code = ic,
      n_rows = nrow(g),
      start_year = min(g[["year"]]),
      end_year = max(g[["year"]]),
      median_yield = med_y,
      max_yield = max_y,
      anchor_yield = anc_y,
      ratio_to_anchor = rat,
      crop_max = cmax,
      is_scale_break = is_brk
    )
  })
  out <- data.table::rbindlist(rows) |>
    tibble::as_tibble()
  out[order(!out$is_scale_break, -out$n_rows), , drop = FALSE]
}

# ---- Seam-jump diagnostic private helpers (.iys_*) --------------------------
#
# Uses integer `series_id` indices and `split()` / `match()` rather than
# year-free territorial joins or groupings so `tests/testthat/test_join_audit.R`
# stays unchanged.

.iys_valid_treatments <- function() {
  c("legacy", "flag_only", "rebase_to_post1960")
}

.iys_validate_inputs <- function(data, harvested_area) {
  if (!is.data.frame(data)) {
    cli::cli_abort(
      "{.arg data} must be a data frame or tibble.",
      class = "whep_iys_invalid_arg"
    )
  }
  miss <- setdiff(c("year", "yield"), names(data))
  if (length(miss) > 0L) {
    cli::cli_abort(
      "{.arg data} is missing required column{?s}: {.field {miss}}.",
      class = "whep_iys_missing_cols"
    )
  }
  if (!any(c("item_prod_code", "item_code") %in% names(data))) {
    cli::cli_abort(
      "{.arg data} must carry {.field item_prod_code} or {.field item_code}.",
      class = "whep_iys_missing_cols"
    )
  }
  geo_cols <- c("polity_code", "reporting_polity_code", "area_code")
  if (!any(geo_cols %in% names(data))) {
    cli::cli_abort(
      "{.arg data} must carry {.field polity_code},
       {.field reporting_polity_code}, or {.field area_code}.",
      class = "whep_iys_missing_cols"
    )
  }
  if (!is.null(harvested_area)) {
    if (!is.data.frame(harvested_area)) {
      cli::cli_abort(
        "{.arg harvested_area} must be a data frame, tibble, or NULL.",
        class = "whep_iys_invalid_arg"
      )
    }
    ha_miss <- setdiff(c("year", "ha"), names(harvested_area))
    if (length(ha_miss) > 0L) {
      cli::cli_abort(
        "{.arg harvested_area} is missing required column{?s}:
         {.field {ha_miss}}.",
        class = "whep_iys_missing_cols"
      )
    }
    if (!any(c("item_prod_code", "item_code") %in% names(harvested_area))) {
      cli::cli_abort(
        "{.arg harvested_area} must carry {.field item_prod_code} or
         {.field item_code}.",
        class = "whep_iys_missing_cols"
      )
    }
    if (!any(geo_cols %in% names(harvested_area))) {
      cli::cli_abort(
        "{.arg harvested_area} must carry {.field polity_code},
         {.field reporting_polity_code}, or {.field area_code}.",
        class = "whep_iys_missing_cols"
      )
    }
  }
  invisible(NULL)
}

.iys_validate_thresholds <- function(overrides) {
  defaults <- list(
    seam_years = c(1960L, 1961L),
    step_ratio = 2,
    window_ratio = 2,
    pre_window = 5L,
    post_window = 3L,
    min_pre_obs = 2L,
    min_post_obs = 2L,
    yield_cap = Inf,
    pow10_dex_tol = 0.18
  )
  if (!is.list(overrides)) {
    cli::cli_abort(
      "{.arg thresholds} must be a named list.",
      class = "whep_iys_invalid_arg"
    )
  }
  if (length(overrides) > 0L) {
    nms <- names(overrides)
    if (is.null(nms) || any(!nzchar(nms))) {
      cli::cli_abort(
        "Every entry in {.arg thresholds} must be named.",
        class = "whep_iys_invalid_arg"
      )
    }
    bad <- setdiff(nms, names(defaults))
    if (length(bad) > 0L) {
      cli::cli_abort(
        "Unknown threshold{?s}: {.field {bad}}.",
        class = "whep_iys_invalid_arg"
      )
    }
  }
  thr <- utils::modifyList(defaults, overrides)
  .iys_check_seam_years(thr$seam_years)
  .iys_check_num_gt(thr$step_ratio, 1, "step_ratio")
  .iys_check_num_ge(thr$window_ratio, 1, "window_ratio")
  .iys_check_pos_int(thr$pre_window, "pre_window")
  .iys_check_pos_int(thr$post_window, "post_window")
  .iys_check_pos_int(thr$min_pre_obs, "min_pre_obs")
  .iys_check_pos_int(thr$min_post_obs, "min_post_obs")
  .iys_check_yield_cap(thr$yield_cap)
  .iys_check_num_gt(thr$pow10_dex_tol, 0, "pow10_dex_tol")
  thr$seam_years <- sort(unique(as.integer(thr$seam_years)))
  thr$pre_window <- as.integer(thr$pre_window)
  thr$post_window <- as.integer(thr$post_window)
  thr$min_pre_obs <- as.integer(thr$min_pre_obs)
  thr$min_post_obs <- as.integer(thr$min_post_obs)
  thr
}

.iys_check_seam_years <- function(x) {
  ok <- is.numeric(x) &&
    length(x) >= 1L &&
    all(is.finite(x)) &&
    all(x == floor(x))
  if (!ok) {
    cli::cli_abort(
      "{.field seam_years} must be a non-empty integer vector with no NA.",
      class = "whep_iys_invalid_arg"
    )
  }
  invisible(NULL)
}

.iys_check_num_gt <- function(x, bound, label) {
  if (!is.numeric(x) || length(x) != 1L || !is.finite(x) || x <= bound) {
    cli::cli_abort(
      "{.field {label}} must be a finite number strictly greater than {bound}.",
      class = "whep_iys_invalid_arg"
    )
  }
  invisible(NULL)
}

.iys_check_num_ge <- function(x, bound, label) {
  if (!is.numeric(x) || length(x) != 1L || !is.finite(x) || x < bound) {
    cli::cli_abort(
      "{.field {label}} must be a finite number >= {bound}.",
      class = "whep_iys_invalid_arg"
    )
  }
  invisible(NULL)
}

.iys_check_pos_int <- function(x, label) {
  ok <- is.numeric(x) &&
    length(x) == 1L &&
    is.finite(x) &&
    x >= 1 &&
    x == floor(x)
  if (!ok) {
    cli::cli_abort(
      "{.field {label}} must be a positive integer.",
      class = "whep_iys_invalid_arg"
    )
  }
  invisible(NULL)
}

.iys_check_yield_cap <- function(x) {
  ok <- is.numeric(x) && length(x) == 1L && !is.na(x) && x > 0
  if (!ok) {
    cli::cli_abort(
      "{.field yield_cap} must be a positive number or Inf.",
      class = "whep_iys_invalid_arg"
    )
  }
  invisible(NULL)
}

.iys_resolve_polity_anchor <- function(area_codes, anchor_year) {
  xw <- whep::polity_area_crosswalk
  xw_ac <- suppressWarnings(as.integer(xw[["area_code"]]))
  xw_pol <- as.character(xw[["polity_code"]])
  xw_s <- suppressWarnings(as.integer(xw[["map_year_start"]]))
  xw_e <- suppressWarnings(as.integer(xw[["map_year_end"]]))
  valid <- !is.na(xw_ac) & !is.na(xw_pol) & nzchar(xw_pol)
  in_win <- valid &
    !is.na(xw_s) &
    !is.na(xw_e) &
    xw_s <= anchor_year &
    xw_e >= anchor_year

  u_ac <- unique(area_codes[!is.na(area_codes)])
  idx_win <- match(u_ac, xw_ac[in_win])
  pol_u <- xw_pol[in_win][idx_win]
  miss <- is.na(pol_u)
  if (any(miss)) {
    idx_any <- match(u_ac[miss], xw_ac[valid])
    pol_u[miss] <- xw_pol[valid][idx_any]
  }
  still_miss <- is.na(pol_u)
  if (any(still_miss)) {
    pol_u[still_miss] <- paste0("AREA-", u_ac[still_miss])
  }
  pol_u[match(area_codes, u_ac)]
}

.iys_extract_keys <- function(df, anchor_year) {
  n <- nrow(df)
  has_pol <- rlang::has_name(df, "polity_code")
  has_rep <- rlang::has_name(df, "reporting_polity_code")
  has_ac <- rlang::has_name(df, "area_code")
  ac <- if (has_ac) {
    suppressWarnings(as.integer(df[["area_code"]]))
  } else {
    rep(NA_integer_, n)
  }
  pol <- if (has_pol) {
    as.character(df[["polity_code"]])
  } else {
    rep(NA_character_, n)
  }
  miss <- is.na(pol) | !nzchar(trimws(pol))
  if (any(miss) && has_rep) {
    rp <- as.character(df[["reporting_polity_code"]])
    fill <- miss & !is.na(rp) & nzchar(trimws(rp))
    pol[fill] <- rp[fill]
    miss <- is.na(pol) | !nzchar(trimws(pol))
  }
  use_ac_key <- FALSE
  if (any(miss) && has_ac) {
    pol[miss] <- .iys_resolve_polity_anchor(ac[miss], anchor_year)
    if (!has_pol && !has_rep) {
      use_ac_key <- TRUE
    }
  }
  ic_col <- if (rlang::has_name(df, "item_prod_code")) {
    "item_prod_code"
  } else {
    "item_code"
  }
  ic <- suppressWarnings(as.integer(df[[ic_col]]))
  geo_key <- if (use_ac_key) {
    paste0("A:", ac)
  } else {
    paste0("P:", pol)
  }
  list(
    polity_code = pol,
    area_code = ac,
    item_prod_code = ic,
    geo_key = geo_key,
    use_ac_key = use_ac_key
  )
}

.iys_item_name_vec <- function(item_codes) {
  ipf <- whep::items_prod_full
  ipf_ic <- suppressWarnings(as.integer(ipf[["item_prod_code"]]))
  ipf_nm <- as.character(ipf[["item_prod"]])
  keep <- !is.na(ipf_ic) & !duplicated(ipf_ic)
  ipf_nm[keep][match(item_codes, ipf_ic[keep])]
}

.iys_prepare_series <- function(data, harvested_area, thr) {
  if (nrow(data) == 0L) {
    return(.iys_empty_series_dt())
  }
  anchor_yr <- max(thr$seam_years)
  keys <- .iys_extract_keys(data, anchor_yr)
  yr <- suppressWarnings(as.integer(data[["year"]]))
  yd <- suppressWarnings(as.numeric(data[["yield"]]))
  ha_raw <- if (rlang::has_name(data, "ha")) {
    suppressWarnings(as.numeric(data[["ha"]]))
  } else {
    rep(NA_real_, nrow(data))
  }

  ok <- !is.na(yr) &
    !is.na(keys$item_prod_code) &
    !is.na(keys$polity_code) &
    nzchar(trimws(keys$polity_code)) &
    is.finite(yd) &
    yd > 0 &
    yd < thr$yield_cap
  if (keys$use_ac_key) {
    ok <- ok & !is.na(keys$area_code)
  }
  if (!any(ok)) {
    return(.iys_empty_series_dt())
  }

  dt <- data.table::data.table(
    geo_key = keys$geo_key[ok],
    polity_code = keys$polity_code[ok],
    area_code = keys$area_code[ok],
    item_prod_code = keys$item_prod_code[ok],
    year = yr[ok],
    yield = yd[ok],
    ha = ifelse(is.finite(ha_raw[ok]) & ha_raw[ok] >= 0, ha_raw[ok], NA_real_)
  )
  dt <- dt[,
    list(
      polity_code = get("polity_code")[1L],
      area_code = get("area_code")[1L],
      yield = mean(get("yield")),
      ha = if (any(!is.na(get("ha")))) {
        mean(get("ha"), na.rm = TRUE)
      } else {
        NA_real_
      }
    ),
    by = c("geo_key", "item_prod_code", "year")
  ]

  if (!is.null(harvested_area) && nrow(harvested_area) > 0L) {
    dt <- .iys_attach_ha(dt, harvested_area, anchor_yr, keys$use_ac_key)
  }

  data.table::setorderv(dt, c("geo_key", "item_prod_code", "year"))
  data.table::set(
    dt,
    j = "item_prod",
    value = .iys_item_name_vec(dt[["item_prod_code"]])
  )
  data.table::set(
    dt,
    j = "series_id",
    value = data.table::rleid(dt[["geo_key"]], dt[["item_prod_code"]])
  )
  dt
}

.iys_attach_ha <- function(dt, harvested_area, anchor_yr, use_ac_key) {
  hk <- .iys_extract_keys(harvested_area, anchor_yr)
  hyr <- suppressWarnings(as.integer(harvested_area[["year"]]))
  hval <- suppressWarnings(as.numeric(harvested_area[["ha"]]))
  hok <- !is.na(hyr) &
    !is.na(hk$item_prod_code) &
    !is.na(hk$polity_code) &
    is.finite(hval) &
    hval >= 0
  if (!any(hok)) {
    return(dt)
  }
  ha_geo <- if (use_ac_key && !all(is.na(hk$area_code[hok]))) {
    paste0("A:", hk$area_code[hok])
  } else {
    paste0("P:", hk$polity_code[hok])
  }
  dt_geo <- if (use_ac_key && !all(is.na(hk$area_code[hok]))) {
    dt[["geo_key"]]
  } else {
    paste0("P:", dt[["polity_code"]])
  }
  hdt <- data.table::data.table(
    ha_key = paste(ha_geo, hk$item_prod_code[hok], hyr[hok], sep = "|"),
    ha = hval[hok]
  )
  hdt <- hdt[, list(ha = sum(get("ha"))), by = "ha_key"]
  dt_key <- paste(dt_geo, dt[["item_prod_code"]], dt[["year"]], sep = "|")
  m <- match(dt_key, hdt[["ha_key"]])
  matched_ha <- hdt[["ha"]][m]
  data.table::set(dt, j = "ha", value = matched_ha)
  dt
}

.iys_detect_seams <- function(dt, dir_mode, thr) {
  empty <- .iys_empty_raw_events()
  seam_yrs <- thr$seam_years
  cand_mask <- dt[["year"]] %in% seam_yrs
  if (!any(cand_mask)) {
    return(empty)
  }
  cand_sids <- unique(dt[["series_id"]][cand_mask])
  sub <- dt[dt[["series_id"]] %in% cand_sids]
  by_sid <- split(sub, sub[["series_id"]])

  rows <- vector("list", length(by_sid))
  keep_n <- 0L
  for (ser in by_sid) {
    ev <- .iys_eval_series_seams(ser, dir_mode, thr)
    if (!is.null(ev)) {
      keep_n <- keep_n + 1L
      rows[[keep_n]] <- ev
    }
  }
  if (keep_n == 0L) {
    return(empty)
  }
  out <- data.table::rbindlist(rows[seq_len(keep_n)]) |>
    tibble::as_tibble()
  ord <- order(
    -out[["min_fold"]],
    out[["seam_year"]],
    out[["polity_code"]],
    out[["item_prod_code"]]
  )
  out <- out[ord, , drop = FALSE]
  out[["event_id"]] <- seq_len(nrow(out))
  out
}

.iys_eval_series_seams <- function(ser, dir_mode, thr) {
  yr <- ser[["year"]]
  yd <- ser[["yield"]]
  best <- NULL
  for (sy in thr$seam_years) {
    i_post <- match(sy, yr)
    i_pre <- match(sy - 1L, yr)
    if (is.na(i_post) || is.na(i_pre)) {
      next
    }
    pre_mask <- yr >= (sy - thr$pre_window) & yr <= (sy - 1L)
    post_mask <- yr >= sy & yr <= (sy + thr$post_window - 1L)
    n_pre_w <- sum(pre_mask)
    n_post_w <- sum(post_mask)
    if (n_pre_w < thr$min_pre_obs || n_post_w < thr$min_post_obs) {
      next
    }
    pre_edge <- yd[i_pre]
    post_edge <- yd[i_post]
    pre_med <- stats::median(yd[pre_mask])
    post_anc <- stats::median(yd[post_mask])
    step_r <- post_edge / pre_edge
    win_r <- post_anc / pre_med
    is_up <- step_r >= thr$step_ratio && win_r >= thr$window_ratio
    is_dn <- step_r <= (1 / thr$step_ratio) && win_r <= (1 / thr$window_ratio)
    if (!is_up && !is_dn) {
      next
    }
    ev_dir <- if (is_up) "up" else "down"
    if (!identical(dir_mode, "both") && !identical(ev_dir, dir_mode)) {
      next
    }
    step_fold <- max(step_r, 1 / step_r)
    win_fold <- max(win_r, 1 / win_r)
    min_fold <- min(step_fold, win_fold)
    if (is.null(best) || min_fold > best$min_fold) {
      p10 <- .iyd_pow10_info(step_r, thr$pow10_dex_tol)
      rev_yr <- .iys_find_internal_reversal(yr, yd, sy, ev_dir, thr$step_ratio)
      rb_fac <- post_anc / pre_edge
      pre_all <- yr < sy
      max_rb <- max(yd[pre_all] * rb_fac)
      j_cls <- if (p10$is_pow10) {
        "pow10_scale_break"
      } else if (identical(ev_dir, "up")) {
        "persistent_step_up"
      } else {
        "persistent_step_down"
      }
      best <- list(
        event_id = 0L,
        series_id = ser[["series_id"]][1L],
        polity_code = ser[["polity_code"]][1L],
        area_code = ser[["area_code"]][1L],
        item_prod_code = ser[["item_prod_code"]][1L],
        item_prod = ser[["item_prod"]][1L],
        seam_year = sy,
        direction = ev_dir,
        jump_class = j_cls,
        n_pre_series = as.integer(sum(pre_all)),
        n_pre_window = as.integer(n_pre_w),
        n_post_window = as.integer(n_post_w),
        pre_edge_yield = pre_edge,
        post_edge_yield = post_edge,
        pre_median = pre_med,
        post_anchor = post_anc,
        step_ratio = step_r,
        window_ratio = win_r,
        min_fold = min_fold,
        pre_to_post_ratio = pre_med / post_anc,
        rebase_factor = rb_fac,
        nearest_pow10 = p10$nearest,
        pow10_dex_err = p10$dex_err,
        is_near_pow10 = p10$is_pow10,
        has_internal_reversal = !is.na(rev_yr),
        internal_break_year = rev_yr,
        max_yield_rebased = max_rb
      )
    }
  }
  best
}

.iys_find_internal_reversal <- function(yr, yd, seam_year, ev_dir, step_ratio) {
  pre <- which(yr < seam_year)
  if (length(pre) < 2L) {
    return(NA_integer_)
  }
  py <- yr[pre]
  pd <- yd[pre]
  consec <- diff(py) == 1L
  if (!any(consec)) {
    return(NA_integer_)
  }
  ratios <- pd[-1L][consec] / pd[-length(pd)][consec]
  step_yrs <- py[-1L][consec]
  hit <- if (identical(ev_dir, "up")) {
    ratios <= (1 / step_ratio)
  } else {
    ratios >= step_ratio
  }
  if (!any(hit)) {
    return(NA_integer_)
  }
  as.integer(max(step_yrs[hit]))
}

.iys_apply_treatment <- function(yield_leg, is_flagged, rebase_fac, trt) {
  if (identical(trt, "rebase_to_post1960")) {
    adj <- ifelse(is_flagged, yield_leg * rebase_fac, yield_leg)
    changed <- is_flagged & abs(adj - yield_leg) > 0
  } else {
    adj <- yield_leg
    changed <- rep(FALSE, length(yield_leg))
  }
  list(yield_adjusted = adj, adjusted = changed)
}

.iys_sum_or_na <- function(x) {
  if (length(x) == 0L || all(is.na(x))) {
    return(NA_real_)
  }
  sum(x, na.rm = TRUE)
}

.iys_assemble_outputs <- function(series_dt, raw_events, trt) {
  n <- nrow(series_dt)
  ev_idx <- match(series_dt[["series_id"]], raw_events[["series_id"]])
  has_ev <- !is.na(ev_idx)
  ev_id <- ifelse(has_ev, raw_events[["event_id"]][ev_idx], NA_integer_)
  ev_sy <- ifelse(has_ev, raw_events[["seam_year"]][ev_idx], NA_integer_)
  is_flg <- has_ev & series_dt[["year"]] < ev_sy
  ev_dir <- ifelse(is_flg, raw_events[["direction"]][ev_idx], NA_character_)
  rb_fac <- ifelse(is_flg, raw_events[["rebase_factor"]][ev_idx], 1)

  y_leg <- series_dt[["yield"]]
  ha <- series_dt[["ha"]]
  prod_leg <- ifelse(!is.na(ha), ha * y_leg, NA_real_)
  applied <- .iys_apply_treatment(y_leg, is_flg, rb_fac, trt)
  prod_adj <- ifelse(!is.na(ha), ha * applied$yield_adjusted, NA_real_)

  rows_tbl <- tibble::tibble(
    polity_code = series_dt[["polity_code"]],
    area_code = series_dt[["area_code"]],
    item_prod_code = series_dt[["item_prod_code"]],
    item_prod = series_dt[["item_prod"]],
    year = series_dt[["year"]],
    event_id = ev_id,
    seam_year = ev_sy,
    is_flagged = is_flg,
    direction = ev_dir,
    rebase_factor = rb_fac,
    yield_legacy = y_leg,
    yield_adjusted = applied$yield_adjusted,
    adjusted = applied$adjusted,
    ha = ha,
    prod_legacy_t = prod_leg,
    prod_adjusted_t = prod_adj,
    method_int_yield_seam = rep(as.character(trt), n)
  )

  events_tbl <- .iys_finalize_events(raw_events, rows_tbl)
  cmp_tbl <- .iys_build_comparison(rows_tbl, nrow(events_tbl))
  sum_tbl <- .iys_build_summary(
    series_dt = series_dt,
    events_tbl = events_tbl,
    rows_tbl = rows_tbl,
    trt = trt
  )
  list(
    events = events_tbl,
    rows = rows_tbl,
    treatment_comparison = cmp_tbl,
    summary = sum_tbl
  )
}

.iys_finalize_events <- function(raw_events, rows_tbl) {
  if (nrow(raw_events) == 0L) {
    return(.iys_empty_events())
  }
  n_ev <- nrow(raw_events)
  pre_leg <- rep(NA_real_, n_ev)
  pre_reb <- rep(NA_real_, n_ev)
  delta_p <- rep(NA_real_, n_ev)
  imp_rat <- raw_events[["rebase_factor"]]

  flg_idx <- which(rows_tbl[["is_flagged"]])
  if (length(flg_idx) > 0L) {
    flg_eid <- rows_tbl[["event_id"]][flg_idx]
    by_eid <- split(flg_idx, flg_eid)
    for (k in seq_len(n_ev)) {
      idx <- by_eid[[as.character(raw_events[["event_id"]][k])]]
      if (is.null(idx) || length(idx) == 0L) {
        next
      }
      pl <- .iys_sum_or_na(rows_tbl[["prod_legacy_t"]][idx])
      if (!is.na(pl)) {
        pr <- sum(
          rows_tbl[["ha"]][idx] *
            rows_tbl[["yield_legacy"]][idx] *
            raw_events[["rebase_factor"]][k],
          na.rm = TRUE
        )
        pre_leg[k] <- pl
        pre_reb[k] <- pr
        delta_p[k] <- pr - pl
        if (pl > 0) {
          imp_rat[k] <- pr / pl
        }
      }
    }
  }

  out <- raw_events[, setdiff(names(raw_events), "series_id"), drop = FALSE]
  out[["pre_prod_legacy_t"]] <- pre_leg
  out[["pre_prod_rebased_t"]] <- pre_reb
  out[["delta_pre_prod_t"]] <- delta_p
  out[["implied_prod_ratio"]] <- imp_rat
  tibble::as_tibble(out)
}

.iys_build_comparison <- function(rows_tbl, n_events) {
  trts <- .iys_valid_treatments()
  flg <- rows_tbl[["is_flagged"]]
  y_leg <- rows_tbl[["yield_legacy"]]
  rb_fac <- rows_tbl[["rebase_factor"]]
  ha <- rows_tbl[["ha"]]
  pl_flg <- .iys_sum_or_na(rows_tbl[["prod_legacy_t"]][flg])

  out_rows <- lapply(trts, function(t_nm) {
    app <- .iys_apply_treatment(y_leg, flg, rb_fac, t_nm)
    ratios <- if (any(flg)) {
      app$yield_adjusted[flg] / y_leg[flg]
    } else {
      numeric()
    }
    pa_flg <- .iys_sum_or_na(
      ifelse(!is.na(ha[flg]), ha[flg] * app$yield_adjusted[flg], NA_real_)
    )
    list(
      treatment = t_nm,
      n_events = as.integer(n_events),
      n_rows_flagged = as.integer(sum(flg)),
      n_rows_adjusted = as.integer(sum(app$adjusted)),
      mean_yield_ratio_flagged = if (length(ratios) > 0L) {
        mean(ratios)
      } else {
        NA_real_
      },
      median_yield_ratio_flagged = if (length(ratios) > 0L) {
        stats::median(ratios)
      } else {
        NA_real_
      },
      pre_prod_legacy_t = pl_flg,
      pre_prod_adjusted_t = pa_flg,
      delta_pre_prod_t = if (!is.na(pl_flg) && !is.na(pa_flg)) {
        pa_flg - pl_flg
      } else {
        NA_real_
      },
      pre_prod_ratio = if (!is.na(pl_flg) && pl_flg > 0 && !is.na(pa_flg)) {
        pa_flg / pl_flg
      } else {
        NA_real_
      }
    )
  })
  data.table::rbindlist(out_rows) |>
    tibble::as_tibble()
}

.iys_build_summary <- function(series_dt, events_tbl, rows_tbl, trt) {
  flg <- rows_tbl[["is_flagged"]]
  pl <- .iys_sum_or_na(rows_tbl[["prod_legacy_t"]][flg])
  pa <- .iys_sum_or_na(rows_tbl[["prod_adjusted_t"]][flg])
  tibble::tibble(
    treatment = as.character(trt),
    n_series_scanned = as.integer(max(series_dt[["series_id"]])),
    n_rows_scanned = as.integer(nrow(rows_tbl)),
    n_events = as.integer(nrow(events_tbl)),
    n_events_up = as.integer(sum(events_tbl[["direction"]] == "up")),
    n_events_down = as.integer(sum(events_tbl[["direction"]] == "down")),
    n_events_pow10 = as.integer(sum(events_tbl[["is_near_pow10"]])),
    n_events_non_pow10 = as.integer(sum(!events_tbl[["is_near_pow10"]])),
    n_events_internal_rev = as.integer(sum(
      events_tbl[["has_internal_reversal"]]
    )),
    n_rows_flagged = as.integer(sum(flg)),
    n_rows_adjusted = as.integer(sum(rows_tbl[["adjusted"]])),
    pre_prod_legacy_t = pl,
    pre_prod_adjusted_t = pa,
    delta_pre_prod_t = if (!is.na(pl) && !is.na(pa)) pa - pl else NA_real_,
    pre_prod_ratio = if (!is.na(pl) && pl > 0 && !is.na(pa)) {
      pa / pl
    } else {
      NA_real_
    }
  )
}

.iys_empty_series_dt <- function() {
  data.table::data.table(
    geo_key = character(),
    polity_code = character(),
    area_code = integer(),
    item_prod_code = integer(),
    item_prod = character(),
    year = integer(),
    yield = numeric(),
    ha = numeric(),
    series_id = integer()
  )
}

.iys_empty_raw_events <- function() {
  tibble::tibble(
    event_id = integer(),
    series_id = integer(),
    polity_code = character(),
    area_code = integer(),
    item_prod_code = integer(),
    item_prod = character(),
    seam_year = integer(),
    direction = character(),
    jump_class = character(),
    n_pre_series = integer(),
    n_pre_window = integer(),
    n_post_window = integer(),
    pre_edge_yield = numeric(),
    post_edge_yield = numeric(),
    pre_median = numeric(),
    post_anchor = numeric(),
    step_ratio = numeric(),
    window_ratio = numeric(),
    min_fold = numeric(),
    pre_to_post_ratio = numeric(),
    rebase_factor = numeric(),
    nearest_pow10 = numeric(),
    pow10_dex_err = numeric(),
    is_near_pow10 = logical(),
    has_internal_reversal = logical(),
    internal_break_year = integer(),
    max_yield_rebased = numeric()
  )
}

.iys_empty_events <- function() {
  out <- .iys_empty_raw_events()
  out <- out[, setdiff(names(out), "series_id"), drop = FALSE]
  out[["pre_prod_legacy_t"]] <- numeric()
  out[["pre_prod_rebased_t"]] <- numeric()
  out[["delta_pre_prod_t"]] <- numeric()
  out[["implied_prod_ratio"]] <- numeric()
  out
}

.iys_empty_rows <- function() {
  tibble::tibble(
    polity_code = character(),
    area_code = integer(),
    item_prod_code = integer(),
    item_prod = character(),
    year = integer(),
    event_id = integer(),
    seam_year = integer(),
    is_flagged = logical(),
    direction = character(),
    rebase_factor = numeric(),
    yield_legacy = numeric(),
    yield_adjusted = numeric(),
    adjusted = logical(),
    ha = numeric(),
    prod_legacy_t = numeric(),
    prod_adjusted_t = numeric(),
    method_int_yield_seam = character()
  )
}

.iys_empty_result <- function(treatment) {
  trts <- .iys_valid_treatments()
  n_t <- length(trts)
  list(
    events = .iys_empty_events(),
    rows = .iys_empty_rows(),
    treatment_comparison = tibble::tibble(
      treatment = trts,
      n_events = rep(0L, n_t),
      n_rows_flagged = rep(0L, n_t),
      n_rows_adjusted = rep(0L, n_t),
      mean_yield_ratio_flagged = rep(NA_real_, n_t),
      median_yield_ratio_flagged = rep(NA_real_, n_t),
      pre_prod_legacy_t = rep(NA_real_, n_t),
      pre_prod_adjusted_t = rep(NA_real_, n_t),
      delta_pre_prod_t = rep(NA_real_, n_t),
      pre_prod_ratio = rep(NA_real_, n_t)
    ),
    summary = tibble::tibble(
      treatment = as.character(treatment),
      n_series_scanned = 0L,
      n_rows_scanned = 0L,
      n_events = 0L,
      n_events_up = 0L,
      n_events_down = 0L,
      n_events_pow10 = 0L,
      n_events_non_pow10 = 0L,
      n_events_internal_rev = 0L,
      n_rows_flagged = 0L,
      n_rows_adjusted = 0L,
      pre_prod_legacy_t = NA_real_,
      pre_prod_adjusted_t = NA_real_,
      delta_pre_prod_t = NA_real_,
      pre_prod_ratio = NA_real_
    )
  )
}

.iys_carry_all <- function(res, data, harvested_area) {
  lapply(
    res,
    function(tbl) whep_carry_access(tbl, data, harvested_area)
  )
}
