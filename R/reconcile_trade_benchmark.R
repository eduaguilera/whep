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
    return(.rtb_carry_result(.rtb_empty_result(has_unit), data))
  }

  prep <- .rt_prepare_input(data, rt_opts, has_unit)
  prep$row_id <- seq_len(nrow(prep))

  if (is.null(seed)) {
    return(.rtb_carry_result(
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
      ),
      data
    ))
  }

  res <- withr::with_preserve_seed({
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
  .rtb_carry_result(res, data)
}

# Private helpers --------------------------------------------------------------

.rtb_carry_result <- function(res, data) {
  if (!.has_restricted_access(data)) {
    return(res)
  }
  res$summary <- whep_carry_access(res$summary, data)
  res$by_item <- whep_carry_access(res$by_item, data)
  res$by_year <- whep_carry_access(res$by_year, data)
  res$pair_scores <- whep_carry_access(res$pair_scores, data)
  res
}

.rtb_as_tibble <- function(x) {
  if (data.table::is.data.table(x)) {
    return(tibble::new_tibble(as.list(data.table::copy(x)), nrow = nrow(x)))
  }
  if (tibble::is_tibble(x)) {
    return(x)
  }
  tibble::as_tibble(x)
}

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
  pair_scores <- tibble::new_tibble(
    lapply(as.list(pair_scores), `[`, ord),
    nrow = length(ord)
  )

  score_dt <- .rtb_prep_score_dt(pair_scores)
  summary_tbl <- .rtb_summarise_scores(
    score_dt = score_dt,
    block_gaps = block_gaps,
    group_cols = c("regime", "method"),
    closure = closure
  )
  by_item_tbl <- .rtb_summarise_scores(
    score_dt = score_dt,
    block_gaps = block_gaps,
    group_cols = c("regime", "method", block_keys),
    closure = closure
  )
  by_year_tbl <- .rtb_summarise_scores(
    score_dt = score_dt,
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
  fin_pos <- !is_unspec & is.finite(prep$value) & prep$value > 0
  exp_idx <- which(fin_pos & prep$element == "export")
  imp_idx <- which(fin_pos & prep$element == "import")
  if (length(exp_idx) == 0L || length(imp_idx) == 0L) {
    return(.rtb_empty_pairs(block_keys))
  }

  join_cols <- c(block_keys, ".exp", ".imp")
  exp_dt <- data.table::setDT(c(
    lapply(as.list(prep)[block_keys], `[`, exp_idx),
    list(
      .exp = prep$polity_code[exp_idx],
      .imp = prep$partner_polity_code[exp_idx]
    )
  ))
  imp_dt <- data.table::setDT(c(
    lapply(as.list(prep)[block_keys], `[`, imp_idx),
    list(
      .exp = prep$partner_polity_code[imp_idx],
      .imp = prep$polity_code[imp_idx]
    )
  ))
  hit <- imp_dt[exp_dt, on = join_cols, mult = "first", which = TRUE]
  keep <- which(!is.na(hit))
  if (length(keep) == 0L) {
    return(.rtb_empty_pairs(block_keys))
  }

  e_sel <- exp_idx[keep]
  i_sel <- imp_idx[hit[keep]]
  pair_cols <- c(
    lapply(as.list(prep)[block_keys], `[`, e_sel),
    list(
      exporter = prep$polity_code[e_sel],
      importer = prep$partner_polity_code[e_sel],
      exp_row = prep$row_id[e_sel],
      imp_row = prep$row_id[i_sel],
      exp_val = prep$value[e_sel],
      imp_fob = prep$value[i_sel] / cif_fob_ratio
    )
  )
  pairs <- tibble::new_tibble(pair_cols, nrow = length(e_sel))
  ord <- .rtb_order_df(pairs, c(block_keys, "exporter", "importer"))
  tibble::new_tibble(lapply(pair_cols, `[`, ord), nrow = length(ord))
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
  noisy_data <- .rtb_as_tibble(data)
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
  tr_idx <- which(rec$element == "export" | rec$element == "import")
  n <- nrow(holdout)
  val <- rep.int(NA_real_, n)
  status <- rep.int(NA_character_, n)
  conflict <- rep.int(NA, n)
  sd_log <- rep.int(NA_real_, n)
  lower <- rep.int(NA_real_, n)
  upper <- rep.int(NA_real_, n)

  if (length(tr_idx) > 0L && n > 0L) {
    join_cols <- c(block_keys, "polity_code", "partner_polity_code", "element")
    rec_dt <- data.table::setDT(lapply(as.list(rec)[join_cols], `[`, tr_idx))
    hold_dt <- data.table::setDT(as.list(holdout)[join_cols])
    for (col in block_keys) {
      rx <- rec_dt[[col]]
      hx <- hold_dt[[col]]
      if (is.integer(rx) && is.double(hx)) {
        data.table::set(rec_dt, j = col, value = as.double(rx))
      } else if (is.double(rx) && is.integer(hx)) {
        data.table::set(hold_dt, j = col, value = as.double(hx))
      }
    }
    pos <- rec_dt[hold_dt, on = join_cols, mult = "first", which = TRUE]
    ok <- which(!is.na(pos))
    if (length(ok) > 0L) {
      r <- tr_idx[pos[ok]]
      val[ok] <- as.numeric(rec$value[r])
      status[ok] <- as.character(rec$mirror_status[r])
      conflict[ok] <- as.logical(rec$mirror_conflict[r])
      sd_log[ok] <- as.numeric(rec$value_sd_log[r])
      lower[ok] <- as.numeric(rec$value_lower[r])
      upper[ok] <- as.numeric(rec$value_upper[r])
    }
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
  abs_log <- rep.int(NA_real_, n)
  pos_truth <- is.finite(truth) & truth > 0 & is.finite(est)
  pos_both <- pos_truth & est > 0
  zero_est <- pos_truth & est == 0
  if (any(pos_both)) {
    abs_log[pos_both] <- abs(log(est[pos_both]) - log(truth[pos_both]))
  }
  if (any(zero_est)) {
    abs_log[zero_est] <- Inf
  }

  if (is.null(rec_meta)) {
    m_status <- rep.int(NA_character_, n)
    m_conflict <- rep.int(NA, n)
    sd_log <- rep.int(NA_real_, n)
    covered <- rep.int(NA, n)
  } else {
    m_status <- rec_meta$mirror_status
    m_conflict <- rec_meta$mirror_conflict
    sd_log <- rec_meta$value_sd_log
    has_ci <- is.finite(rec_meta$value_lower) & is.finite(rec_meta$value_upper)
    covered <- rep.int(NA, n)
    if (any(has_ci)) {
      covered[has_ci] <- truth[has_ci] >= rec_meta$value_lower[has_ci] &
        truth[has_ci] <= rec_meta$value_upper[has_ci]
    }
  }

  cols <- c(
    list(regime = rep.int(regime, n), method = rep.int(method, n)),
    as.list(holdout)[block_keys],
    list(
      polity_code = holdout$polity_code,
      partner_polity_code = holdout$partner_polity_code,
      element = holdout$element,
      truth = truth,
      partner_value = as.numeric(holdout$partner_value),
      estimate = est,
      recovered = recovered,
      error = err,
      abs_error = abs_err,
      abs_log_err = abs_log,
      mirror_status = m_status,
      mirror_conflict = m_conflict,
      value_sd_log = sd_log,
      covered = covered
    )
  )
  tibble::new_tibble(cols, nrow = n)
}

.rtb_world_gaps_raw <- function(prep, block_keys, cif_fob_ratio) {
  if (nrow(prep) == 0L) {
    return(.rtb_empty_gaps(block_keys))
  }
  signed <- as.numeric(prep$value)
  is_imp <- prep$element == "import"
  if (any(is_imp)) {
    signed[is_imp] <- -signed[is_imp] / cif_fob_ratio
  }
  signed[!is.finite(signed)] <- 0
  .rtb_sum_block_gaps(prep, block_keys, signed)
}

.rtb_world_gaps_rec <- function(rec, block_keys) {
  tr_idx <- which(rec$element == "export" | rec$element == "import")
  if (length(tr_idx) == 0L) {
    return(.rtb_empty_gaps(block_keys))
  }
  signed <- as.numeric(rec$value[tr_idx])
  is_imp <- rec$element[tr_idx] == "import"
  if (any(is_imp)) {
    signed[is_imp] <- -signed[is_imp]
  }
  signed[!is.finite(signed)] <- 0
  .rtb_sum_block_gaps(rec, block_keys, signed, rows = tr_idx)
}

.rtb_world_gaps_unw <- function(prep, block_keys, cif_fob_ratio, rt_opts) {
  if (nrow(prep) == 0L) {
    return(.rtb_empty_gaps(block_keys))
  }
  is_unspec <- .rt_is_unspecified(
    prep$partner_polity_code,
    rt_opts$unspecified_partners
  )
  signed <- as.numeric(prep$value)
  is_imp <- prep$element == "import"
  if (any(is_imp)) {
    signed[is_imp] <- -signed[is_imp] / cif_fob_ratio
  }
  signed[!is.finite(signed)] <- 0

  # Dual-reported bilateral pairs cancel to zero under unweighted averaging.
  bilat_ok <- !is_unspec & is.finite(prep$value)
  e_idx <- which(bilat_ok & prep$element == "export")
  i_idx <- which(bilat_ok & prep$element != "export")
  if (length(e_idx) > 0L && length(i_idx) > 0L) {
    join_cols <- c(block_keys, ".exp", ".imp")
    exp_dt <- data.table::setDT(c(
      lapply(as.list(prep)[block_keys], `[`, e_idx),
      list(
        .exp = prep$polity_code[e_idx],
        .imp = prep$partner_polity_code[e_idx]
      )
    ))
    imp_dt <- data.table::setDT(c(
      lapply(as.list(prep)[block_keys], `[`, i_idx),
      list(
        .exp = prep$partner_polity_code[i_idx],
        .imp = prep$polity_code[i_idx]
      )
    ))
    hit <- imp_dt[exp_dt, on = join_cols, mult = "first", which = TRUE]
    matched <- which(!is.na(hit))
    if (length(matched) > 0L) {
      signed[e_idx[matched]] <- 0
      signed[i_idx[hit[matched]]] <- 0
    }
  }
  .rtb_sum_block_gaps(prep, block_keys, signed)
}

.rtb_sum_block_gaps <- function(df, block_keys, signed, rows = NULL) {
  key_cols <- as.list(df)[block_keys]
  if (!is.null(rows)) {
    key_cols <- lapply(key_cols, `[`, rows)
  }
  dt <- data.table::setDT(c(key_cols, list(.signed = signed)))
  res <- dt[, eval(quote(list(.s = sum(.signed)))), by = block_keys]
  out_cols <- c(as.list(res)[block_keys], list(abs_world_gap = abs(res$.s)))
  tibble::new_tibble(out_cols, nrow = nrow(res))
}

.rtb_tag_gaps <- function(gap_tbl, regime, method) {
  n <- nrow(gap_tbl)
  cols <- as.list(gap_tbl)
  cols$regime <- rep.int(regime, n)
  cols$method <- rep.int(method, n)
  tibble::new_tibble(cols, nrow = n)
}

.rtb_prep_score_dt <- function(pair_scores) {
  n <- nrow(pair_scores)
  err <- pair_scores$error
  ae <- pair_scores$abs_error
  truth <- pair_scores$truth
  cov <- pair_scores$covered
  conf <- pair_scores$mirror_conflict

  fin_err <- is.finite(err)
  err_fin <- numeric(n)
  tr_fin <- numeric(n)
  if (any(fin_err)) {
    err_fin[fin_err] <- err[fin_err]
    tr_fin[fin_err] <- truth[fin_err]
  }
  ae_ok <- !is.na(ae)
  ae_z <- numeric(n)
  if (any(ae_ok)) {
    ae_z[ae_ok] <- ae[ae_ok]
  }
  e_ok <- !is.na(err)
  e2_z <- numeric(n)
  if (any(e_ok)) {
    e2_z[e_ok] <- err[e_ok]^2
  }
  cov_ok <- !is.na(cov)
  cov_z <- integer(n)
  if (any(cov_ok)) {
    cov_z[cov_ok] <- as.integer(cov[cov_ok])
  }
  conf_ok <- !is.na(conf)
  conf_z <- integer(n)
  if (any(conf_ok)) {
    conf_z[conf_ok] <- as.integer(conf[conf_ok])
  }

  keep_keys <- intersect(
    c("regime", "method", "year", "item_cbs_code", "unit"),
    names(pair_scores)
  )
  data.table::setDT(c(
    as.list(pair_scores)[keep_keys],
    list(
      .rec = as.integer(pair_scores$recovered),
      .ale = pair_scores$abs_log_err,
      .ae_z = ae_z,
      .ae_ok = as.integer(ae_ok),
      .e2_z = e2_z,
      .e_ok = as.integer(e_ok),
      .err_fin = err_fin,
      .tr_fin = tr_fin,
      .fin_ok = as.integer(fin_err),
      .cov_z = cov_z,
      .cov_ok = as.integer(cov_ok),
      .conf_z = conf_z,
      .conf_ok = as.integer(conf_ok)
    )
  ))
}

.rtb_summarise_scores <- function(
  score_dt,
  block_gaps,
  group_cols,
  closure
) {
  j_agg <- call(
    "list",
    n_pairs = quote(.N),
    n_recovered = quote(sum(.rec)),
    med_ale = call("median", as.name(".ale"), na.rm = TRUE),
    s_ae = quote(sum(.ae_z)),
    n_ae = quote(sum(.ae_ok)),
    s_e2 = quote(sum(.e2_z)),
    n_e = quote(sum(.e_ok)),
    s_err = quote(sum(.err_fin)),
    s_tr = quote(sum(.tr_fin)),
    n_fin = quote(sum(.fin_ok)),
    s_cov = quote(sum(.cov_z)),
    n_cov = quote(sum(.cov_ok)),
    s_conf = quote(sum(.conf_z)),
    n_conf = quote(sum(.conf_ok))
  )
  agg <- score_dt[, eval(j_agg), by = group_cols]

  n_out <- nrow(agg)
  max_gap <- rep.int(NA_real_, n_out)
  bg_ok <- which(!is.na(block_gaps$abs_world_gap))
  if (length(bg_ok) > 0L) {
    g_dt <- data.table::setDT(c(
      lapply(as.list(block_gaps)[group_cols], `[`, bg_ok),
      list(.gap = block_gaps$abs_world_gap[bg_ok])
    ))
    j_gap <- call("list", .mg = call("max", as.name(".gap")))
    g_agg <- g_dt[, eval(j_gap), by = group_cols]
    agg_keys <- data.table::setDT(as.list(agg)[group_cols])
    for (col in group_cols) {
      gx <- g_agg[[col]]
      ax <- agg_keys[[col]]
      if (is.integer(gx) && is.double(ax)) {
        data.table::set(g_agg, j = col, value = as.double(gx))
      } else if (is.double(gx) && is.integer(ax)) {
        data.table::set(agg_keys, j = col, value = as.double(ax))
      }
    }
    pos <- g_agg[agg_keys, on = group_cols, which = TRUE]
    hit <- which(!is.na(pos))
    if (length(hit) > 0L) {
      max_gap[hit] <- g_agg$.mg[pos[hit]]
    }
  }

  mae <- rep.int(NA_real_, n_out)
  ok_ae <- agg$n_ae > 0L
  if (any(ok_ae)) {
    mae[ok_ae] <- agg$s_ae[ok_ae] / agg$n_ae[ok_ae]
  }
  rmse <- rep.int(NA_real_, n_out)
  ok_e <- agg$n_e > 0L
  if (any(ok_e)) {
    rmse[ok_e] <- sqrt(agg$s_e2[ok_e] / agg$n_e[ok_e])
  }
  rel_bias <- rep.int(NA_real_, n_out)
  ok_rb <- agg$n_fin > 0L & agg$s_tr > 0
  if (any(ok_rb)) {
    rel_bias[ok_rb] <- agg$s_err[ok_rb] / agg$s_tr[ok_rb]
  }
  int_cov <- rep.int(NA_real_, n_out)
  ok_cov <- agg$n_cov > 0L
  if (any(ok_cov)) {
    int_cov[ok_cov] <- agg$s_cov[ok_cov] / agg$n_cov[ok_cov]
  }
  conf_rate <- rep.int(NA_real_, n_out)
  ok_conf <- agg$n_conf > 0L
  if (any(ok_conf)) {
    conf_rate[ok_conf] <- agg$s_conf[ok_conf] / agg$n_conf[ok_conf]
  }

  out_cols <- c(
    as.list(agg)[group_cols],
    list(
      closure = rep.int(closure, n_out),
      n_pairs = as.integer(agg$n_pairs),
      n_recovered = as.integer(agg$n_recovered),
      recovery_coverage = agg$n_recovered / agg$n_pairs,
      med_ale = as.numeric(agg$med_ale),
      mae = mae,
      rmse = rmse,
      rel_bias = rel_bias,
      max_abs_world_gap = max_gap,
      interval_coverage = int_cov,
      conflict_rate = conf_rate
    )
  )
  out <- tibble::new_tibble(out_cols, nrow = n_out)
  ord <- .rtb_order_df(out, group_cols)
  tibble::new_tibble(lapply(out_cols, `[`, ord), nrow = n_out)
}

.rtb_order_df <- function(df, cols) {
  do.call(order, unname(as.list(df)[cols]))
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
