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
  bad <- setdiff(names(overrides), names(defaults))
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
    side <- g[["side"]][1L]
    sy <- min(g[["year"]])
    ey <- max(g[["year"]])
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
