#' Benchmark bilateral trade mirror reconciliation on masked flows
#'
#' @description
#' Evaluates [reconcile_trade_matrix()] against raw single-reporter and
#' unweighted-mirror baselines on a polity-keyed bilateral trade table.
#' Eligible dual-reported positive bilateral pairs `(polity_code,
#' partner_polity_code)` are stratified by `(year, item_cbs_code)` (and `unit`
#' when present) and sampled deterministically at rate `holdout_frac` under
#' `seed`. Two holdout regimes are evaluated:
#'
#' - `"single_side_mask"`: drops one side (`"export"` or `"import"`) of each
#'   sampled pair to simulate single-reporter missing-side gaps, comparing
#'   Ten Cate (2014) mirror reconciliation (`"mirror_reconciled"`) against raw
#'   zero-filled (`"raw_zero"`) and raw unrecovered (`"raw_missing"`) flows.
#' - `"noisy_reporter"`: perturbs one side of each sampled pair by log-normal
#'   measurement error `exp(Normal(0, noise_sd_log^2))`, updates its
#'   observation SD by exact variance addition (`sqrt(sd_orig^2 +
#'   noise_sd_log^2)` on log scale), and compares `"mirror_reconciled"` against
#'   the naive unweighted arithmetic mirror mean `"unweighted_mean"`
#'   (`0.5 * (export + import_fob)`) and the raw perturbed report
#'   `"raw_noisy"`.
#'
#' All holdout truths, estimates, and world-balance residuals are scored on the
#' FOB basis (`import / cif_fob_ratio`) returned by [reconcile_trade_matrix()].
#'
#' @param data A data frame or tibble matching the [reconcile_trade_matrix()]
#'   contract: `year`, `item_cbs_code`, `polity_code`, `partner_polity_code`,
#'   `element` (`"export"` or `"import"`), and non-negative numeric `value`,
#'   plus optional `unit` and reliability columns (`fao_flag`, `flag`, or
#'   columns named in `options$reconcile_options`).
#' @param holdout_frac Numeric scalar in `(0, 1]` giving the fraction of
#'   eligible dual-reported positive bilateral pairs held out per regime.
#'   Default `0.2`.
#' @param seed Optional single finite integer seed for deterministic stratified
#'   sampling, mask-side assignment, and noise draws. Scoped with
#'   [withr::with_preserve_seed()] so the caller's `.Random.seed` is not
#'   modified. Default `42L`.
#' @param cif_fob_ratio Positive finite numeric scalar converting partner CIF
#'   imports to FOB basis (`M_ji / cif_fob_ratio`). Forwarded to
#'   [reconcile_trade_matrix()]. Default `1.0`.
#' @param closure World trade balance closure policy forwarded to
#'   [reconcile_trade_matrix()]: `"soft"` (default) or `"exact"`.
#' @param options Named list of optional benchmark settings:
#'   - `regimes`: Non-empty subset of `c("single_side_mask", "noisy_reporter")`.
#'     Default `c("single_side_mask", "noisy_reporter")`.
#'   - `mask_side`: Which side of each holdout pair is masked or perturbed:
#'     `"balanced"` (default, 50/50 split), `"export"`, or `"import"`.
#'   - `noise_sd_log`: Positive finite numeric log-scale perturbation SD used
#'     in `"noisy_reporter"`. Default `0.50`.
#'   - `reconcile_options`: Named list forwarded as `options` to
#'     [reconcile_trade_matrix()]. Default `list()`.
#'
#' @return A list of class `"whep_trade_mirror_benchmark"` containing four
#'   tibbles:
#'   - `summary`: Overall per-`(regime, method)` metrics: `closure`, `n_pairs`,
#'     `n_recovered`, `recovery_coverage`, `med_ale`, `mae`, `rmse`, `rel_bias`,
#'     `max_abs_world_gap`, `interval_coverage`, and `conflict_rate`.
#'   - `by_item`: The same metrics grouped by `(regime, method, year,
#'     item_cbs_code)` (plus `unit` when present in `data`).
#'   - `by_year`: The same metrics grouped by `(regime, method, year)`.
#'   - `pair_scores`: Per-holdout-pair diagnostic rows with `truth`,
#'     `partner_value`, `estimate`, `recovered`, `error`, `abs_error`,
#'     `abs_log_err`, `mirror_status`, `mirror_conflict`, `value_sd_log`, and
#'     `covered`.
#'
#' @export
#'
#' @examples
#' trade <- tibble::tribble(
#'   ~year, ~item_cbs_code, ~polity_code, ~partner_polity_code,
#'   ~element, ~value, ~fao_flag,
#'   2020L, 2511L, "ESP-1978-2025", "FRA-1958-2025", "export", 100, "A",
#'   2020L, 2511L, "FRA-1958-2025", "ESP-1978-2025", "import", 104, "A",
#'   2020L, 2511L, "DEU-1990-2025", "ITA-1946-2025", "export", 250, "A",
#'   2020L, 2511L, "ITA-1946-2025", "DEU-1990-2025", "import", 245, "A",
#'   2020L, 2511L, "FRA-1958-2025", "DEU-1990-2025", "export", 180, "A",
#'   2020L, 2511L, "DEU-1990-2025", "FRA-1958-2025", "import", 176, "E",
#'   2020L, 2511L, "ESP-1978-2025", "UNSPECIFIED",   "export",  30, "A",
#'   2020L, 2511L, "ITA-1946-2025", "UNSPECIFIED",   "import",  20, "E"
#' )
#' bench <- benchmark_trade_mirror(trade, holdout_frac = 0.5, seed = 42L)
#' bench$summary
benchmark_trade_mirror <- function(
  data,
  holdout_frac = 0.2,
  seed = 42L,
  cif_fob_ratio = 1.0,
  closure = c("soft", "exact"),
  options = list()
) {
  closure <- rlang::arg_match(closure)
  .rtb_validate_args(holdout_frac, seed, cif_fob_ratio)
  opt <- .rtb_parse_options(options)
  rt_opts <- .rt_parse_options(opt$reconcile_options)
  .rt_validate_data(data, rt_opts)

  has_unit <- rlang::has_name(data, "unit")
  block_keys <- if (has_unit) {
    c("year", "item_cbs_code", "unit")
  } else {
    c("year", "item_cbs_code")
  }

  if (nrow(data) == 0L) {
    return(.rtb_empty_result(has_unit))
  }

  prep <- .rt_prepare_input(data, rt_opts, has_unit)
  prep$row_id <- seq_len(nrow(prep))

  if (is.null(seed)) {
    return(.rtb_run_benchmark(
      data = data,
      prep = prep,
      block_keys = block_keys,
      has_unit = has_unit,
      holdout_frac = holdout_frac,
      cif_fob_ratio = cif_fob_ratio,
      closure = closure,
      opt = opt,
      rt_opts = rt_opts
    ))
  }

  withr::with_preserve_seed({
    set.seed(as.integer(seed))
    .rtb_run_benchmark(
      data = data,
      prep = prep,
      block_keys = block_keys,
      has_unit = has_unit,
      holdout_frac = holdout_frac,
      cif_fob_ratio = cif_fob_ratio,
      closure = closure,
      opt = opt,
      rt_opts = rt_opts
    )
  })
}

# Private helpers --------------------------------------------------------------

.rtb_validate_args <- function(holdout_frac, seed, cif_fob_ratio) {
  if (
    !is.numeric(holdout_frac) ||
      length(holdout_frac) != 1L ||
      !is.finite(holdout_frac) ||
      holdout_frac <= 0 ||
      holdout_frac > 1
  ) {
    cli::cli_abort(
      "{.arg holdout_frac} must be a single finite number in `(0, 1]`."
    )
  }
  if (!is.null(seed)) {
    if (
      !is.numeric(seed) ||
        length(seed) != 1L ||
        !is.finite(seed) ||
        seed != floor(seed)
    ) {
      cli::cli_abort(
        "{.arg seed} must be `NULL` or a single finite integer."
      )
    }
  }
  .rt_validate_scalars(cif_fob_ratio, include_uncertainty = FALSE)
  invisible(TRUE)
}

.rtb_parse_options <- function(options) {
  valid_regimes <- c("single_side_mask", "noisy_reporter")
  defaults <- list(
    regimes = valid_regimes,
    mask_side = "balanced",
    noise_sd_log = 0.50,
    reconcile_options = list()
  )
  if (!is.list(options)) {
    cli::cli_abort("{.arg options} must be a named list.")
  }
  if (length(options) > 0L) {
    nms <- names(options)
    if (is.null(nms) || any(!nzchar(nms))) {
      cli::cli_abort("All entries in {.arg options} must be named.")
    }
    unknown <- setdiff(nms, names(defaults))
    if (length(unknown) > 0L) {
      cli::cli_abort(
        "{cli::qty(unknown)}Unknown option{?s} in {.arg options}: {.val {unknown}}."
      )
    }
    defaults <- utils::modifyList(defaults, options, keep.null = TRUE)
  }

  reg <- defaults$regimes
  if (!is.character(reg) || length(reg) == 0L || anyNA(reg)) {
    cli::cli_abort(
      "{.arg options$regimes} must be a non-empty character vector."
    )
  }
  defaults$regimes <- unique(
    rlang::arg_match(reg, valid_regimes, multiple = TRUE)
  )
  mask_side <- defaults$mask_side
  defaults$mask_side <- rlang::arg_match(
    mask_side,
    c("balanced", "export", "import")
  )
  .rt_check_pos_scalar(defaults$noise_sd_log, "options$noise_sd_log")
  if (!is.list(defaults$reconcile_options)) {
    cli::cli_abort("{.arg options$reconcile_options} must be a named list.")
  }
  defaults
}

.rtb_run_benchmark <- function(
  data,
  prep,
  block_keys,
  has_unit,
  holdout_frac,
  cif_fob_ratio,
  closure,
  opt,
  rt_opts
) {
  pairs <- .rtb_extract_pairs(
    prep = prep,
    block_keys = block_keys,
    cif_fob_ratio = cif_fob_ratio,
    rt_opts = rt_opts
  )
  if (nrow(pairs) == 0L) {
    cli::cli_warn(
      "No eligible dual-reported positive bilateral pairs found in {.arg data}.",
      class = "whep_trade_benchmark_no_pairs"
    )
    return(.rtb_empty_result(has_unit))
  }

  holdout <- .rtb_sample_holdout(pairs, block_keys, holdout_frac)
  holdout <- .rtb_assign_mask_side(holdout, opt$mask_side)

  score_parts <- list()
  gap_parts <- list()

  if ("single_side_mask" %in% opt$regimes) {
    res_mask <- .rtb_run_single_mask(
      data = data,
      prep = prep,
      holdout = holdout,
      block_keys = block_keys,
      cif_fob_ratio = cif_fob_ratio,
      closure = closure,
      opt = opt
    )
    score_parts <- c(score_parts, list(res_mask$scores))
    gap_parts <- c(gap_parts, list(res_mask$gaps))
  }

  if ("noisy_reporter" %in% opt$regimes) {
    res_noisy <- .rtb_run_noisy_rep(
      data = data,
      prep = prep,
      holdout = holdout,
      block_keys = block_keys,
      cif_fob_ratio = cif_fob_ratio,
      closure = closure,
      opt = opt,
      rt_opts = rt_opts
    )
    score_parts <- c(score_parts, list(res_noisy$scores))
    gap_parts <- c(gap_parts, list(res_noisy$gaps))
  }

  pair_scores <- dplyr::bind_rows(score_parts)
  block_gaps <- dplyr::bind_rows(gap_parts)

  sort_cols <- c(
    "regime",
    "method",
    block_keys,
    "polity_code",
    "partner_polity_code",
    "element"
  )
  ord <- .rtb_order_df(pair_scores, sort_cols)
  pair_scores <- tibble::as_tibble(pair_scores[ord, , drop = FALSE])

  summary_tbl <- .rtb_summarise_scores(
    pair_scores = pair_scores,
    block_gaps = block_gaps,
    group_cols = c("regime", "method"),
    closure = closure
  )
  by_item_tbl <- .rtb_summarise_scores(
    pair_scores = pair_scores,
    block_gaps = block_gaps,
    group_cols = c("regime", "method", block_keys),
    closure = closure
  )
  by_year_tbl <- .rtb_summarise_scores(
    pair_scores = pair_scores,
    block_gaps = block_gaps,
    group_cols = c("regime", "method", "year"),
    closure = closure
  )

  structure(
    list(
      summary = summary_tbl,
      by_item = by_item_tbl,
      by_year = by_year_tbl,
      pair_scores = pair_scores
    ),
    class = "whep_trade_mirror_benchmark"
  )
}

.rtb_extract_pairs <- function(prep, block_keys, cif_fob_ratio, rt_opts) {
  is_unspec <- .rt_is_unspecified(
    prep$partner_polity_code,
    rt_opts$unspecified_partners
  )
  bilat <- prep[!is_unspec, , drop = FALSE]
  if (nrow(bilat) == 0L) {
    return(.rtb_empty_pairs(block_keys))
  }

  exp_sub <- bilat[
    bilat$element == "export" & is.finite(bilat$value) & bilat$value > 0,
    ,
    drop = FALSE
  ]
  imp_sub <- bilat[
    bilat$element == "import" & is.finite(bilat$value) & bilat$value > 0,
    ,
    drop = FALSE
  ]
  if (nrow(exp_sub) == 0L || nrow(imp_sub) == 0L) {
    return(.rtb_empty_pairs(block_keys))
  }

  exp_key <- .rtb_pair_key_str(
    exp_sub,
    block_keys,
    exp_sub$polity_code,
    exp_sub$partner_polity_code
  )
  imp_key <- .rtb_pair_key_str(
    imp_sub,
    block_keys,
    imp_sub$partner_polity_code,
    imp_sub$polity_code
  )
  hit <- match(exp_key, imp_key)
  keep <- which(!is.na(hit))
  if (length(keep) == 0L) {
    return(.rtb_empty_pairs(block_keys))
  }

  imp_pos <- hit[keep]
  pairs <- exp_sub[keep, block_keys, drop = FALSE]
  pairs$exporter <- exp_sub$polity_code[keep]
  pairs$importer <- exp_sub$partner_polity_code[keep]
  pairs$exp_row <- exp_sub$row_id[keep]
  pairs$imp_row <- imp_sub$row_id[imp_pos]
  pairs$exp_val <- exp_sub$value[keep]
  pairs$imp_fob <- imp_sub$value[imp_pos] / cif_fob_ratio

  ord <- .rtb_order_df(pairs, c(block_keys, "exporter", "importer"))
  tibble::as_tibble(pairs[ord, , drop = FALSE])
}

.rtb_sample_holdout <- function(pairs, block_keys, holdout_frac) {
  n_total <- nrow(pairs)
  target_n <- min(
    n_total,
    max(1L, as.integer(round(n_total * holdout_frac)))
  )
  if (target_n >= n_total) {
    return(pairs)
  }

  b_key <- .rt_block_key_str(pairs, block_keys)
  strata <- split(seq_len(n_total), b_key)
  strata <- strata[unique(b_key)]
  n_s <- lengths(strata)
  exact_q <- n_s * holdout_frac
  alloc <- as.integer(floor(exact_q))
  rem <- target_n - sum(alloc)

  if (rem > 0L) {
    frac <- exact_q - alloc
    spare <- which(alloc < n_s)
    pick_n <- min(rem, length(spare))
    ord <- order(-frac[spare], stats::runif(length(spare)))
    chosen <- spare[ord[seq_len(pick_n)]]
    alloc[chosen] <- alloc[chosen] + 1L
  }

  picked <- unlist(
    Map(.rtb_draw_indices, strata, alloc),
    use.names = FALSE
  )
  pairs[sort(picked), , drop = FALSE]
}

.rtb_draw_indices <- function(idx, k) {
  if (k <= 0L) {
    return(integer(0))
  }
  if (k >= length(idx)) {
    return(idx)
  }
  idx[sample.int(length(idx), size = k)]
}

.rtb_assign_mask_side <- function(holdout, mask_side) {
  n <- nrow(holdout)
  sides <- if (mask_side == "export") {
    rep("export", n)
  } else if (mask_side == "import") {
    rep("import", n)
  } else {
    n_exp <- as.integer(floor(n / 2))
    if (n %% 2L == 1L) {
      n_exp <- n_exp + sample(c(0L, 1L), size = 1L)
    }
    pool <- c(rep("export", n_exp), rep("import", n - n_exp))
    pool[sample.int(n)]
  }

  is_exp <- sides == "export"
  holdout$element <- sides
  holdout$polity_code <- ifelse(is_exp, holdout$exporter, holdout$importer)
  holdout$partner_polity_code <- ifelse(
    is_exp,
    holdout$importer,
    holdout$exporter
  )
  holdout$masked_row <- ifelse(is_exp, holdout$exp_row, holdout$imp_row)
  holdout$truth <- ifelse(is_exp, holdout$exp_val, holdout$imp_fob)
  holdout$partner_value <- ifelse(is_exp, holdout$imp_fob, holdout$exp_val)
  holdout
}

.rtb_run_single_mask <- function(
  data,
  prep,
  holdout,
  block_keys,
  cif_fob_ratio,
  closure,
  opt
) {
  drop_idx <- holdout$masked_row
  masked_data <- data[-drop_idx, , drop = FALSE]
  masked_prep <- prep[-drop_idx, , drop = FALSE]

  rec <- reconcile_trade_matrix(
    data = masked_data,
    cif_fob_ratio = cif_fob_ratio,
    closure = closure,
    include_uncertainty = TRUE,
    options = opt$reconcile_options
  )

  rec_hit <- .rtb_lookup_reconciled(rec, holdout, block_keys)

  sc_rec <- .rtb_score_method(
    holdout = holdout,
    block_keys = block_keys,
    regime = "single_side_mask",
    method = "mirror_reconciled",
    estimate = rec_hit$value,
    rec_meta = rec_hit
  )
  sc_zero <- .rtb_score_method(
    holdout = holdout,
    block_keys = block_keys,
    regime = "single_side_mask",
    method = "raw_zero",
    estimate = rep(0, nrow(holdout))
  )
  sc_miss <- .rtb_score_method(
    holdout = holdout,
    block_keys = block_keys,
    regime = "single_side_mask",
    method = "raw_missing",
    estimate = rep(NA_real_, nrow(holdout))
  )

  raw_gap <- .rtb_world_gaps_raw(masked_prep, block_keys, cif_fob_ratio)
  rec_gap <- .rtb_world_gaps_rec(rec, block_keys)

  gaps <- dplyr::bind_rows(
    .rtb_tag_gaps(rec_gap, "single_side_mask", "mirror_reconciled"),
    .rtb_tag_gaps(raw_gap, "single_side_mask", "raw_zero"),
    .rtb_tag_gaps(raw_gap, "single_side_mask", "raw_missing")
  )

  list(
    scores = dplyr::bind_rows(sc_rec, sc_zero, sc_miss),
    gaps = gaps
  )
}

.rtb_run_noisy_rep <- function(
  data,
  prep,
  holdout,
  block_keys,
  cif_fob_ratio,
  closure,
  opt,
  rt_opts
) {
  eps <- stats::rnorm(nrow(holdout), mean = 0, sd = opt$noise_sd_log)
  built <- .rtb_build_noisy_input(
    data = data,
    prep = prep,
    holdout = holdout,
    eps = eps,
    opt = opt,
    rt_opts = rt_opts
  )

  rec <- reconcile_trade_matrix(
    data = built$noisy_data,
    cif_fob_ratio = cif_fob_ratio,
    closure = closure,
    include_uncertainty = TRUE,
    options = built$rt_noisy_opts
  )

  rec_hit <- .rtb_lookup_reconciled(rec, holdout, block_keys)
  raw_est <- holdout$truth * exp(eps)
  unw_est <- 0.5 * (raw_est + holdout$partner_value)

  sc_rec <- .rtb_score_method(
    holdout = holdout,
    block_keys = block_keys,
    regime = "noisy_reporter",
    method = "mirror_reconciled",
    estimate = rec_hit$value,
    rec_meta = rec_hit
  )
  sc_unw <- .rtb_score_method(
    holdout = holdout,
    block_keys = block_keys,
    regime = "noisy_reporter",
    method = "unweighted_mean",
    estimate = unw_est
  )
  sc_raw <- .rtb_score_method(
    holdout = holdout,
    block_keys = block_keys,
    regime = "noisy_reporter",
    method = "raw_noisy",
    estimate = raw_est
  )

  raw_gap <- .rtb_world_gaps_raw(built$noisy_prep, block_keys, cif_fob_ratio)
  unw_gap <- .rtb_world_gaps_unw(
    built$noisy_prep,
    block_keys = block_keys,
    cif_fob_ratio = cif_fob_ratio,
    rt_opts = rt_opts
  )
  rec_gap <- .rtb_world_gaps_rec(rec, block_keys)

  gaps <- dplyr::bind_rows(
    .rtb_tag_gaps(rec_gap, "noisy_reporter", "mirror_reconciled"),
    .rtb_tag_gaps(unw_gap, "noisy_reporter", "unweighted_mean"),
    .rtb_tag_gaps(raw_gap, "noisy_reporter", "raw_noisy")
  )

  list(
    scores = dplyr::bind_rows(sc_rec, sc_unw, sc_raw),
    gaps = gaps
  )
}

.rtb_build_noisy_input <- function(data, prep, holdout, eps, opt, rt_opts) {
  noisy_data <- tibble::as_tibble(data)
  noisy_prep <- prep
  idx <- holdout$masked_row
  mult <- exp(eps)
  orig_vals <- noisy_prep$value[idx]
  noisy_vals <- orig_vals * mult

  noisy_data$value <- as.numeric(noisy_data$value)
  noisy_data$value[idx] <- noisy_vals
  noisy_prep$value[idx] <- noisy_vals

  sd_vec <- if (rt_opts$scale == "linear") {
    base_lin <- ifelse(
      prep$sd_is_linear,
      prep$obs_sd,
      pmax(abs(prep$value) * prep$obs_sd, rt_opts$sd_floor, 1e-6)
    )
    noise_lin <- orig_vals * sqrt(exp(opt$noise_sd_log^2) - 1)
    base_lin[idx] <- sqrt(base_lin[idx]^2 + noise_lin^2)
    base_lin
  } else {
    base_log <- prep$obs_sd
    base_log[idx] <- sqrt(base_log[idx]^2 + opt$noise_sd_log^2)
    base_log
  }

  sd_col_nm <- .rtb_unique_col(names(noisy_data), "..rtb_obs_sd")
  noisy_data[[sd_col_nm]] <- sd_vec
  rt_noisy_opts <- utils::modifyList(
    opt$reconcile_options,
    list(sd_col = sd_col_nm)
  )

  list(
    noisy_data = noisy_data,
    noisy_prep = noisy_prep,
    rt_noisy_opts = rt_noisy_opts
  )
}

.rtb_unique_col <- function(existing, base_name) {
  cand <- base_name
  k <- 1L
  while (cand %in% existing) {
    cand <- paste0(base_name, "_", k)
    k <- k + 1L
  }
  cand
}

.rtb_lookup_reconciled <- function(rec, holdout, block_keys) {
  trade_rec <- rec[rec$element %in% c("export", "import"), , drop = FALSE]
  rec_key <- .rtb_row_key_str(trade_rec, block_keys)
  hold_key <- .rtb_row_key_str(holdout, block_keys)
  pos <- match(hold_key, rec_key)

  n <- nrow(holdout)
  val <- rep(NA_real_, n)
  status <- rep(NA_character_, n)
  conflict <- rep(NA, n)
  sd_log <- rep(NA_real_, n)
  lower <- rep(NA_real_, n)
  upper <- rep(NA_real_, n)

  ok <- which(!is.na(pos))
  if (length(ok) > 0L) {
    r <- pos[ok]
    val[ok] <- as.numeric(trade_rec$value[r])
    status[ok] <- as.character(trade_rec$mirror_status[r])
    conflict[ok] <- as.logical(trade_rec$mirror_conflict[r])
    sd_log[ok] <- as.numeric(trade_rec$value_sd_log[r])
    lower[ok] <- as.numeric(trade_rec$value_lower[r])
    upper[ok] <- as.numeric(trade_rec$value_upper[r])
  }

  list(
    value = val,
    mirror_status = status,
    mirror_conflict = conflict,
    value_sd_log = sd_log,
    value_lower = lower,
    value_upper = upper
  )
}

.rtb_score_method <- function(
  holdout,
  block_keys,
  regime,
  method,
  estimate,
  rec_meta = NULL
) {
  n <- nrow(holdout)
  truth <- as.numeric(holdout$truth)
  est <- as.numeric(estimate)
  recovered <- is.finite(est) & est > 0

  err <- est - truth
  abs_err <- abs(err)
  abs_log <- rep(NA_real_, n)
  pos_both <- is.finite(truth) & truth > 0 & is.finite(est) & est > 0
  zero_est <- is.finite(truth) & truth > 0 & is.finite(est) & est == 0
  abs_log[pos_both] <- abs(log(est[pos_both]) - log(truth[pos_both]))
  abs_log[zero_est] <- Inf

  if (is.null(rec_meta)) {
    m_status <- rep(NA_character_, n)
    m_conflict <- rep(NA, n)
    sd_log <- rep(NA_real_, n)
    covered <- rep(NA, n)
  } else {
    m_status <- rec_meta$mirror_status
    m_conflict <- rec_meta$mirror_conflict
    sd_log <- rec_meta$value_sd_log
    has_ci <- is.finite(rec_meta$value_lower) & is.finite(rec_meta$value_upper)
    covered <- rep(NA, n)
    covered[has_ci] <- truth[has_ci] >= rec_meta$value_lower[has_ci] &
      truth[has_ci] <= rec_meta$value_upper[has_ci]
  }

  out <- dplyr::bind_cols(
    tibble::tibble(
      regime = rep(regime, n),
      method = rep(method, n)
    ),
    holdout[, block_keys, drop = FALSE]
  )
  out$polity_code <- holdout$polity_code
  out$partner_polity_code <- holdout$partner_polity_code
  out$element <- holdout$element
  out$truth <- truth
  out$partner_value <- as.numeric(holdout$partner_value)
  out$estimate <- est
  out$recovered <- recovered
  out$error <- err
  out$abs_error <- abs_err
  out$abs_log_err <- abs_log
  out$mirror_status <- m_status
  out$mirror_conflict <- m_conflict
  out$value_sd_log <- sd_log
  out$covered <- covered
  out
}

.rtb_world_gaps_raw <- function(prep, block_keys, cif_fob_ratio) {
  if (nrow(prep) == 0L) {
    return(.rtb_empty_gaps(block_keys))
  }
  is_imp <- prep$element == "import"
  signed <- ifelse(
    is_imp,
    -prep$value / cif_fob_ratio,
    prep$value
  )
  signed[!is.finite(signed)] <- 0
  .rtb_sum_block_gaps(prep, block_keys, signed)
}

.rtb_world_gaps_rec <- function(rec, block_keys) {
  trade_rec <- rec[rec$element %in% c("export", "import"), , drop = FALSE]
  if (nrow(trade_rec) == 0L) {
    return(.rtb_empty_gaps(block_keys))
  }
  signed <- ifelse(
    trade_rec$element == "import",
    -trade_rec$value,
    trade_rec$value
  )
  signed[!is.finite(signed)] <- 0
  .rtb_sum_block_gaps(trade_rec, block_keys, signed)
}

.rtb_world_gaps_unw <- function(prep, block_keys, cif_fob_ratio, rt_opts) {
  if (nrow(prep) == 0L) {
    return(.rtb_empty_gaps(block_keys))
  }
  is_unspec <- .rt_is_unspecified(
    prep$partner_polity_code,
    rt_opts$unspecified_partners
  )
  is_imp <- prep$element == "import"
  signed <- ifelse(is_imp, -prep$value / cif_fob_ratio, prep$value)
  signed[!is.finite(signed)] <- 0

  # Dual-reported bilateral pairs cancel to zero under unweighted averaging.
  bilat_idx <- which(!is_unspec & is.finite(prep$value))
  if (length(bilat_idx) > 0L) {
    b_df <- prep[bilat_idx, , drop = FALSE]
    is_e <- b_df$element == "export"
    e_idx <- bilat_idx[is_e]
    i_idx <- bilat_idx[!is_e]
    if (length(e_idx) > 0L && length(i_idx) > 0L) {
      e_key <- .rtb_pair_key_str(
        prep[e_idx, , drop = FALSE],
        block_keys,
        prep$polity_code[e_idx],
        prep$partner_polity_code[e_idx]
      )
      i_key <- .rtb_pair_key_str(
        prep[i_idx, , drop = FALSE],
        block_keys,
        prep$partner_polity_code[i_idx],
        prep$polity_code[i_idx]
      )
      hit <- match(e_key, i_key)
      matched <- which(!is.na(hit))
      if (length(matched) > 0L) {
        signed[e_idx[matched]] <- 0
        signed[i_idx[hit[matched]]] <- 0
      }
    }
  }
  .rtb_sum_block_gaps(prep, block_keys, signed)
}

.rtb_sum_block_gaps <- function(df, block_keys, signed) {
  b_key <- .rt_block_key_str(df, block_keys)
  first_pos <- which(!duplicated(b_key))
  uniq_keys <- b_key[first_pos]
  rs <- rowsum(signed, group = b_key, reorder = FALSE)
  sums <- as.numeric(rs[match(uniq_keys, rownames(rs)), 1L])
  out <- df[first_pos, block_keys, drop = FALSE]
  out$abs_world_gap <- abs(sums)
  tibble::as_tibble(out)
}

.rtb_tag_gaps <- function(gap_tbl, regime, method) {
  gap_tbl$regime <- rep(regime, nrow(gap_tbl))
  gap_tbl$method <- rep(method, nrow(gap_tbl))
  gap_tbl
}

.rtb_summarise_scores <- function(
  pair_scores,
  block_gaps,
  group_cols,
  closure
) {
  g_key <- .rt_block_key_str(pair_scores, group_cols)
  first_pos <- which(!duplicated(g_key))
  uniq_keys <- g_key[first_pos]
  g_split <- split(seq_len(nrow(pair_scores)), g_key)

  gap_key <- .rt_block_key_str(block_gaps, group_cols)
  gap_split <- split(block_gaps$abs_world_gap, gap_key)

  rows <- lapply(
    seq_along(uniq_keys),
    .rtb_summarise_one_group,
    uniq_keys = uniq_keys,
    first_pos = first_pos,
    g_split = g_split,
    gap_split = gap_split,
    pair_scores = pair_scores,
    group_cols = group_cols,
    closure = closure
  )

  out <- dplyr::bind_rows(rows)
  ord <- .rtb_order_df(out, group_cols)
  tibble::as_tibble(out[ord, , drop = FALSE])
}

.rtb_order_df <- function(df, cols) {
  do.call(order, unname(as.list(df[, cols, drop = FALSE])))
}

.rtb_summarise_one_group <- function(
  i,
  uniq_keys,
  first_pos,
  g_split,
  gap_split,
  pair_scores,
  group_cols,
  closure
) {
  k <- uniq_keys[[i]]
  g <- pair_scores[g_split[[k]], , drop = FALSE]
  bg <- gap_split[[k]]
  has_err <- is.finite(g$error)
  denom <- sum(g$truth[has_err], na.rm = TRUE)
  rel_bias <- if (any(has_err) && denom > 0) {
    sum(g$error[has_err], na.rm = TRUE) / denom
  } else {
    NA_real_
  }

  row_df <- pair_scores[first_pos[[i]], group_cols, drop = FALSE]
  row_df$closure <- closure
  row_df$n_pairs <- as.integer(nrow(g))
  row_df$n_recovered <- as.integer(sum(g$recovered, na.rm = TRUE))
  row_df$recovery_coverage <- mean(g$recovered)
  row_df$med_ale <- .rtb_safe_median(g$abs_log_err)
  row_df$mae <- .rtb_safe_mean(g$abs_error)
  row_df$rmse <- .rtb_safe_rmse(g$error)
  row_df$rel_bias <- rel_bias
  row_df$max_abs_world_gap <- .rtb_safe_max(bg)
  row_df$interval_coverage <- .rtb_safe_mean(as.numeric(g$covered))
  row_df$conflict_rate <- .rtb_safe_mean(as.numeric(g$mirror_conflict))
  row_df
}

.rtb_pair_key_str <- function(df, block_keys, exporter, importer) {
  parts <- c(
    as.list(df[, block_keys, drop = FALSE]),
    list(exporter, importer, sep = "\r")
  )
  do.call(paste, parts)
}

.rtb_row_key_str <- function(df, block_keys) {
  parts <- c(
    as.list(df[, block_keys, drop = FALSE]),
    list(df$polity_code, df$partner_polity_code, df$element, sep = "\r")
  )
  do.call(paste, parts)
}

.rtb_safe_median <- function(x) {
  if (length(x) == 0L || all(is.na(x))) {
    return(NA_real_)
  }
  stats::median(x, na.rm = TRUE)
}

.rtb_safe_mean <- function(x) {
  if (length(x) == 0L || all(is.na(x))) {
    return(NA_real_)
  }
  mean(x, na.rm = TRUE)
}

.rtb_safe_rmse <- function(x) {
  if (length(x) == 0L || all(is.na(x))) {
    return(NA_real_)
  }
  sqrt(mean(x^2, na.rm = TRUE))
}

.rtb_safe_max <- function(x) {
  if (length(x) == 0L || all(is.na(x))) {
    return(NA_real_)
  }
  max(x, na.rm = TRUE)
}

.rtb_empty_pairs <- function(block_keys) {
  out <- tibble::tibble(
    year = integer(0),
    item_cbs_code = integer(0)
  )
  if ("unit" %in% block_keys) {
    out$unit <- character(0)
  }
  out$exporter <- character(0)
  out$importer <- character(0)
  out$exp_row <- integer(0)
  out$imp_row <- integer(0)
  out$exp_val <- numeric(0)
  out$imp_fob <- numeric(0)
  out
}

.rtb_empty_gaps <- function(block_keys) {
  out <- tibble::tibble(
    year = integer(0),
    item_cbs_code = integer(0)
  )
  if ("unit" %in% block_keys) {
    out$unit <- character(0)
  }
  out$abs_world_gap <- numeric(0)
  out
}

.rtb_empty_summary <- function(extra_cols = character(0)) {
  out <- tibble::tibble(
    regime = character(0),
    method = character(0)
  )
  if ("year" %in% extra_cols) {
    out$year <- integer(0)
  }
  if ("item_cbs_code" %in% extra_cols) {
    out$item_cbs_code <- integer(0)
  }
  if ("unit" %in% extra_cols) {
    out$unit <- character(0)
  }
  out$closure <- character(0)
  out$n_pairs <- integer(0)
  out$n_recovered <- integer(0)
  out$recovery_coverage <- numeric(0)
  out$med_ale <- numeric(0)
  out$mae <- numeric(0)
  out$rmse <- numeric(0)
  out$rel_bias <- numeric(0)
  out$max_abs_world_gap <- numeric(0)
  out$interval_coverage <- numeric(0)
  out$conflict_rate <- numeric(0)
  out
}

.rtb_empty_scores <- function(has_unit) {
  out <- tibble::tibble(
    regime = character(0),
    method = character(0),
    year = integer(0),
    item_cbs_code = integer(0)
  )
  if (has_unit) {
    out$unit <- character(0)
  }
  out$polity_code <- character(0)
  out$partner_polity_code <- character(0)
  out$element <- character(0)
  out$truth <- numeric(0)
  out$partner_value <- numeric(0)
  out$estimate <- numeric(0)
  out$recovered <- logical(0)
  out$error <- numeric(0)
  out$abs_error <- numeric(0)
  out$abs_log_err <- numeric(0)
  out$mirror_status <- character(0)
  out$mirror_conflict <- logical(0)
  out$value_sd_log <- numeric(0)
  out$covered <- logical(0)
  out
}

.rtb_empty_result <- function(has_unit) {
  item_extra <- if (has_unit) {
    c("year", "item_cbs_code", "unit")
  } else {
    c("year", "item_cbs_code")
  }
  structure(
    list(
      summary = .rtb_empty_summary(),
      by_item = .rtb_empty_summary(item_extra),
      by_year = .rtb_empty_summary("year"),
      pair_scores = .rtb_empty_scores(has_unit)
    ),
    class = "whep_trade_mirror_benchmark"
  )
}
