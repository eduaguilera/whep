#!/usr/bin/env Rscript
# Standalone offline end-to-end verification and benchmark of the WHEP
# statistical gapfilling, splicing, donor-share, trade mirror, and Stone-Byron
# reconciliation stack on native polity_code panels (Policies 7, 8, 9, 11).

if (!isNamespaceLoaded("whep")) {
  if (
    file.exists("DESCRIPTION") &&
      requireNamespace("pkgload", quietly = TRUE)
  ) {
    pkgload::load_all(quiet = TRUE)
  } else {
    library(whep)
  }
}

build_eu_panel <- function() {
  polities <- tibble::tribble(
    ~polity_code,    ~region_un_sub,    ~base_val, ~trend, ~proxy_beta,
    "ESP-1800-2025", "Southern Europe", 5200,      0.018,  0.85,
    "PRT-1800-2025", "Southern Europe", 900,       0.014,  0.80,
    "ITA-1947-2025", "Southern Europe", 7100,      0.016,  0.90,
    "GRC-1947-2025", "Southern Europe", 1800,      0.015,  0.82,
    "FRA-1919-2025", "Western Europe",  34000,     0.020,  0.95,
    "DEU-1990-2025", "Western Europe",  22000,     0.019,  0.92,
    "NLD-1830-2025", "Western Europe",  1200,      0.017,  0.88,
    "BEL-1831-2025", "Western Europe",  1650,      0.016,  0.86
  )
  years <- 1995L:2023L
  t_idx <- years - 1995L

  rows <- purrr::pmap(
    polities,
    function(polity_code, region_un_sub, base_val, trend, proxy_beta) {
      cyc <- 0.04 * sin(2 * pi * t_idx / 7)
      proxy <- 100 * exp(0.020 * t_idx + 0.5 * cyc)
      val <- base_val *
        exp(
          trend * t_idx + proxy_beta * (log(proxy / proxy[1L]) - 0.020 * t_idx)
        )
      tibble::tibble(
        polity_code = rep(polity_code, length(years)),
        region_un_sub = rep(region_un_sub, length(years)),
        item_cbs_code = rep(2511L, length(years)),
        year = years,
        value_true = val,
        proxy_driver = proxy
      )
    }
  )
  dplyr::bind_rows(rows)
}

run_stage <- function(label, fn) {
  t0 <- proc.time()[["elapsed"]]
  res <- fn()
  dt <- proc.time()[["elapsed"]] - t0
  cat(sprintf("[PASS] %-44s (%.2fs)\n", label, dt))
  list(label = label, elapsed_s = dt, result = res)
}

cat("=====================================================================\n")
cat("WHEP GAPFILLING STACK END-TO-END VERIFICATION (NATIVE polity_code)\n")
cat("=====================================================================\n\n")

truth_panel <- build_eu_panel()

s1 <- run_stage("1. Layer 2: Precision pooling & conflicts", function() {
  modern <- dplyr::filter(truth_panel, .data$year >= 2000L)
  src_a <- dplyr::mutate(
    modern,
    source = "FAOSTAT_new",
    fao_flag = "A",
    value = .data$value_true
  )
  src_b <- dplyr::mutate(
    modern,
    source = "FAOSTAT_old",
    fao_flag = "E",
    value = dplyr::if_else(
      .data$polity_code == "ESP-1800-2025" & .data$year == 2015L,
      .data$value_true * 1.95,
      .data$value_true * 1.04
    )
  ) |>
    dplyr::filter(!(.data$polity_code == "PRT-1800-2025" & .data$year == 2020L))

  multi <- dplyr::bind_rows(src_a, src_b)
  multi_snap <- multi

  emp_rel <- whep::estimate_source_reliability(
    src_a,
    src_b,
    value,
    by = c("polity_code", "item_cbs_code", "year")
  )
  pooled <- whep::pool_sources_precision(
    multi,
    value,
    source,
    time_col = year,
    .by = c("polity_code", "item_cbs_code"),
    options = list(flag_col = "fao_flag", conflict_z = 3)
  )
  consol <- whep::consolidate_sources(
    multi,
    value,
    source,
    time_col = year,
    .by = c("polity_code", "item_cbs_code"),
    mode = "precision",
    reliability = whep::default_flag_reliability(),
    conflict_z = 3,
    include_uncertainty = TRUE
  )

  stopifnot(
    identical(multi, multi_snap),
    nrow(emp_rel) == 1L,
    is.finite(emp_rel$mad_sd),
    nrow(pooled) == nrow(modern),
    nrow(consol) == nrow(modern)
  )

  esp15 <- dplyr::filter(
    pooled,
    .data$polity_code == "ESP-1800-2025",
    .data$year == 2015L
  )
  prt20_p <- dplyr::filter(
    pooled,
    .data$polity_code == "PRT-1800-2025",
    .data$year == 2020L
  )
  prt20_t <- dplyr::filter(
    modern,
    .data$polity_code == "PRT-1800-2025",
    .data$year == 2020L
  )
  stopifnot(
    isTRUE(esp15$conflict),
    esp15$max_z > 3,
    abs(prt20_p$value - prt20_t$value_true) < 1e-12,
    all(consol$method_consolidation == "precision"),
    any(consol$conflict_flag)
  )

  list(pooled = pooled, consol = consol, emp_rel = emp_rel)
})

s2 <- run_stage("2. Overlap splicing (ratio/interp/diff)", function() {
  old_src <- truth_panel |>
    dplyr::filter(.data$year <= 2004L) |>
    dplyr::transmute(
      polity_code = .data$polity_code,
      item_cbs_code = .data$item_cbs_code,
      year = .data$year,
      value = .data$value_true * 0.85,
      fao_flag = "E"
    )
  new_src <- s1$result$pooled |>
    dplyr::select("polity_code", "item_cbs_code", "year", "value") |>
    dplyr::mutate(fao_flag = "A")

  spl_ratio <- whep::splice_panel_sources(
    old_src,
    new_src,
    value,
    time_col = year,
    .by = c("polity_code", "item_cbs_code"),
    method = "ratio",
    include_uncertainty = TRUE,
    options = list(flag_col = "fao_flag", min_overlap = 3L)
  )
  spl_interp <- whep::splice_panel_sources(
    old_src,
    new_src,
    value,
    time_col = year,
    .by = c("polity_code", "item_cbs_code"),
    method = "interp",
    options = list(min_overlap = 3L)
  )
  spl_diff <- whep::splice_panel_sources(
    old_src,
    new_src,
    value,
    time_col = year,
    .by = c("polity_code", "item_cbs_code"),
    method = "difference",
    options = list(min_overlap = 3L)
  )

  anchor_chk <- dplyr::inner_join(
    dplyr::select(
      spl_ratio,
      "polity_code",
      "item_cbs_code",
      "year",
      spliced = "value"
    ),
    dplyr::select(
      new_src,
      "polity_code",
      "item_cbs_code",
      "year",
      modern = "value"
    ),
    by = c("polity_code", "item_cbs_code", "year")
  )
  max_anchor_diff <- max(abs(anchor_chk$spliced - anchor_chk$modern))
  stopifnot(
    nrow(spl_ratio) == nrow(truth_panel),
    all(spl_ratio$splice_status == "linked"),
    all(spl_ratio$imputation_status[spl_ratio$year < 2000L] == "spliced"),
    all(spl_ratio$imputation_status[spl_ratio$year >= 2000L] == "observed"),
    max_anchor_diff == 0,
    all(spl_ratio$n_overlap == 5L),
    all(is.finite(spl_ratio$value_sd_log)),
    all(spl_interp$splice_status == "linked"),
    all(spl_diff$splice_status == "linked")
  )

  list(
    spliced = spl_ratio,
    max_anchor_diff = max_anchor_diff
  )
})

s3 <- run_stage("3. Step 0: classify_panel_cells() handoff", function() {
  panel_gap <- s2$result$spliced |>
    dplyr::select("polity_code", "item_cbs_code", "year", "value") |>
    dplyr::left_join(
      dplyr::select(
        truth_panel,
        "polity_code",
        "item_cbs_code",
        "year",
        "region_un_sub",
        "proxy_driver",
        "value_true"
      ),
      by = c("polity_code", "item_cbs_code", "year")
    ) |>
    dplyr::mutate(
      fao_flag = dplyr::if_else(
        .data$polity_code == "GRC-1947-2025" & .data$year %in% 2008L:2009L,
        "E",
        "A"
      )
    )

  # Inject leading backcast gap, interior gap, and flat carry-forward run.
  panel_gap$value[
    panel_gap$polity_code == "ESP-1800-2025" & panel_gap$year %in% 1995L:1999L
  ] <- NA_real_
  panel_gap$value[
    panel_gap$polity_code == "FRA-1919-2025" & panel_gap$year %in% 2010L:2012L
  ] <- NA_real_
  ita_flat <- panel_gap$polity_code == "ITA-1947-2025" &
    panel_gap$year %in% 2017L:2019L
  panel_gap$value[ita_flat] <- panel_gap$value[
    panel_gap$polity_code == "ITA-1947-2025" & panel_gap$year == 2017L
  ]

  # Add a secondary structural-zero / not-applicable item for BEL.
  extra_rows <- tibble::tribble(
    ~polity_code,    ~region_un_sub,   ~item_cbs_code, ~year, ~value,  ~proxy_driver, ~value_true, ~fao_flag,
    "BEL-1831-2025", "Western Europe", 2563L,          2020L, NA_real_, 160,          0,           "A",
    "BEL-1831-2025", "Western Europe", 2563L,          2021L, NA_real_, 163,          NA_real_,    "A"
  )
  panel_in <- dplyr::bind_rows(panel_gap, extra_rows)

  sz_keys <- tibble::tibble(
    polity_code = "BEL-1831-2025",
    item_cbs_code = 2563L,
    year = 2020L
  )
  na_keys <- tibble::tibble(
    polity_code = "BEL-1831-2025",
    item_cbs_code = 2563L,
    year = 2021L
  )
  brk_keys <- tibble::tibble(
    polity_code = "DEU-1990-2025",
    item_cbs_code = 2511L,
    year = 2010L
  )

  classified <- whep::classify_panel_cells(
    panel_in,
    value,
    time_col = year,
    .by = c("polity_code", "item_cbs_code"),
    options = list(
      flag_col = "fao_flag",
      structural_zeros = sz_keys,
      not_applicable = na_keys,
      breaks = brk_keys,
      carry_forward_min = 3L
    )
  )

  valid_states <- c(
    "observed",
    "published_zero",
    "structural_zero",
    "not_applicable",
    "missing"
  )
  sz_row <- dplyr::filter(
    classified,
    .data$polity_code == "BEL-1831-2025",
    .data$item_cbs_code == 2563L,
    .data$year == 2020L
  )
  na_row <- dplyr::filter(
    classified,
    .data$polity_code == "BEL-1831-2025",
    .data$item_cbs_code == 2563L,
    .data$year == 2021L
  )
  deu_seg <- dplyr::filter(
    classified,
    .data$polity_code == "DEU-1990-2025",
    .data$item_cbs_code == 2511L
  )
  ita_cf <- dplyr::filter(
    classified,
    .data$polity_code == "ITA-1947-2025",
    .data$year %in% 2017L:2019L
  )
  esp_lead <- dplyr::filter(
    classified,
    .data$polity_code == "ESP-1800-2025",
    .data$year %in% 1995L:1999L
  )
  fra_int <- dplyr::filter(
    classified,
    .data$polity_code == "FRA-1919-2025",
    .data$year %in% 2010L:2012L
  )

  stopifnot(
    all(classified$status %in% valid_states),
    sz_row$status == "structural_zero",
    sz_row$value == 0,
    na_row$status == "not_applicable",
    is.na(na_row$value),
    all(ita_cf$weak_obs),
    all(esp_lead$gap_position == "backward"),
    all(fra_int$gap_position == "interior"),
    all(fra_int$gap_length == 4L),
    max(deu_seg$segment_id) == 2L
  )

  list(classified = classified)
})

s4 <- run_stage("4. Layer 1: All 6 impute_whep_panel() methods", function() {
  cls <- s3$result$classified
  cls_snap <- cls
  methods_vec <- c(
    "ssm_peer",
    "ssm_proxy",
    "monotone_cubic",
    "kalman_llt",
    "donor_share",
    "leave_open"
  )

  common_opts <- list(
    flag_col = "fao_flag",
    status_col = "status",
    segment_col = "segment_id",
    weak_obs_col = "weak_obs",
    peer_by = "region_un_sub",
    proxy_col = "proxy_driver",
    proxy_beta = "eb",
    polity_col = "polity_code",
    donor_options = list(mode = "growth", min_donors = 3L),
    denoise_observed = FALSE
  )

  fits <- rlang::set_names(methods_vec) |>
    purrr::map(function(m) {
      res <- whep::impute_whep_panel(
        cls,
        value,
        time_col = year,
        .by = c("polity_code", "item_cbs_code"),
        method = m,
        options = common_opts
      )

      obs_idx <- res$status == "observed"
      max_obs_diff <- max(abs(res$value[obs_idx] - res$value_raw[obs_idx]))
      sz_idx <- res$polity_code == "BEL-1831-2025" &
        res$item_cbs_code == 2563L &
        res$year == 2020L
      na_idx <- res$polity_code == "BEL-1831-2025" &
        res$item_cbs_code == 2563L &
        res$year == 2021L

      stopifnot(
        nrow(res) == nrow(cls),
        max_obs_diff == 0,
        res$value[sz_idx] == 0,
        is.na(res$value[na_idx])
      )

      gap_rows <- (res$polity_code == "ESP-1800-2025" &
        res$year %in% 1995L:1999L) |
        (res$polity_code == "FRA-1919-2025" & res$year %in% 2010L:2012L)

      if (identical(m, "leave_open")) {
        stopifnot(
          all(is.na(res$value[gap_rows])),
          all(res$status[gap_rows] == "unfilled")
        )
      } else {
        stopifnot(
          all(is.finite(res$value[gap_rows])),
          all(res$value[gap_rows] > 0)
        )
      }

      if (m %in% c("ssm_peer", "ssm_proxy", "kalman_llt")) {
        stopifnot(
          all(is.finite(res$sd_log[gap_rows])),
          all(res$lower[gap_rows] <= res$value_estimate[gap_rows]),
          all(res$value_estimate[gap_rows] <= res$upper[gap_rows])
        )
      }
      res
    })

  # Also exercise cross-sectional fill_donor_share() directly.
  xsec <- truth_panel |>
    dplyr::filter(.data$year == 2020L) |>
    dplyr::mutate(
      value = dplyr::if_else(
        .data$polity_code == "ESP-1800-2025",
        NA_real_,
        .data$value_true
      )
    )
  dnr_direct <- whep::fill_donor_share(
    xsec,
    value,
    polity_col = polity_code,
    time_col = year,
    method = "ratio_of_sums",
    include_uncertainty = TRUE,
    options = list(
      mode = "share",
      item_col = "item_cbs_code",
      min_donors = 3L
    )
  )
  esp_dnr <- dplyr::filter(dnr_direct, .data$polity_code == "ESP-1800-2025")
  stopifnot(
    identical(cls, cls_snap),
    is.finite(esp_dnr$value),
    esp_dnr$value > 0,
    esp_dnr$donor_level == "L2_region_un_sub",
    esp_dnr$n_donors == 3L
  )

  list(fits = fits, donor_direct = dnr_direct)
})

s5 <- run_stage("5. Masking benchmark & conformal SD calibration", function() {
  bm_methods <- c(
    "ssm_peer",
    "ssm_proxy",
    "monotone_cubic",
    "kalman_llt",
    "donor_share",
    "interp_log",
    "carry_last",
    "leave_open"
  )
  bm <- whep::benchmark_panel_model(
    truth_panel,
    value_true,
    time_col = year,
    .by = c("polity_code", "item_cbs_code"),
    methods = bm_methods,
    options = list(
      scenarios = c(
        "short_interior",
        "long_interior",
        "backcast",
        "mnar_trough"
      ),
      short_len = 3L,
      long_len = 6L,
      backcast_len = 6L,
      mnar_len = 4L,
      min_obs = 15L,
      level = 0.90,
      seed = 42L,
      model_options = list(
        peer_by = "region_un_sub",
        proxy_col = "proxy_driver",
        proxy_beta = "eb",
        polity_col = "polity_code",
        donor_options = list(mode = "growth", min_donors = 3L)
      )
    )
  )
  cal <- whep::calibrate_panel_sd(bm, level = 0.90, min_cells = 5L)

  cal_ssm <- dplyr::filter(cal, .data$method == "ssm_proxy")
  re_imp <- whep::impute_whep_panel(
    s3$result$classified,
    value,
    time_col = year,
    .by = c("polity_code", "item_cbs_code"),
    method = "ssm_proxy",
    options = list(
      flag_col = "fao_flag",
      status_col = "status",
      segment_col = "segment_id",
      weak_obs_col = "weak_obs",
      peer_by = "region_un_sub",
      proxy_col = "proxy_driver",
      proxy_beta = "eb",
      sd_scale = cal_ssm
    )
  )

  stopifnot(
    inherits(bm, "whep_panel_benchmark"),
    nrow(bm$summary) == length(bm_methods) * 4L,
    nrow(cal) > 0L,
    all(
      is.finite(re_imp$sd_log[
        re_imp$polity_code == "ESP-1800-2025" & re_imp$year %in% 1995L:1999L
      ])
    )
  )

  list(bm = bm, cal = cal)
})

s6 <- run_stage("6. Layer 4: Trade mirror & world balance", function() {
  trade_in <- tibble::tribble(
    ~year, ~item_cbs_code, ~polity_code,    ~partner_polity_code, ~element, ~value, ~fao_flag,
    2020L, 2511L,          "FRA-1919-2025", "ESP-1800-2025",      "export", 1200,   "A",
    2020L, 2511L,          "ESP-1800-2025", "FRA-1919-2025",      "import", 1365,   "E",
    2020L, 2511L,          "DEU-1990-2025", "ITA-1947-2025",      "export", 900,    "A",
    2020L, 2511L,          "ITA-1947-2025", "DEU-1990-2025",      "import", 1600,   "A",
    2020L, 2511L,          "FRA-1919-2025", "PRT-1800-2025",      "export", 400,    "A",
    2020L, 2511L,          "DEU-1990-2025", "NLD-1830-2025",      "export", 350,    "A",
    2020L, 2511L,          "NLD-1830-2025", "DEU-1990-2025",      "import", 370,    "A",
    2020L, 2511L,          "FRA-1919-2025", "UNSPECIFIED",        "export", 1100,   "A",
    2020L, 2511L,          "GRC-1947-2025", "UNSPECIFIED",        "import", 550,    "E",
    2020L, 2511L,          "BEL-1831-2025", "UNSPECIFIED",        "import", 250,    "E"
  )

  tr_soft <- whep::reconcile_trade_matrix(
    trade_in,
    cif_fob_ratio = 1.05,
    closure = "soft",
    include_uncertainty = TRUE
  )
  tr_exact <- whep::reconcile_trade_matrix(
    trade_in,
    cif_fob_ratio = 1.05,
    closure = "exact",
    include_uncertainty = TRUE
  )

  soft_exp <- sum(tr_soft$value[tr_soft$element == "export"])
  soft_imp <- sum(tr_soft$value[tr_soft$element == "import"])
  soft_res <- tr_soft$value[tr_soft$element == "reconcile_residual"]
  exact_exp <- sum(tr_exact$value[tr_exact$element == "export"])
  exact_imp <- sum(tr_exact$value[tr_exact$element == "import"])

  prt_rec <- dplyr::filter(
    tr_soft,
    .data$polity_code == "PRT-1800-2025",
    .data$partner_polity_code == "FRA-1919-2025",
    .data$element == "import"
  )
  deu_ita <- dplyr::filter(
    tr_soft,
    .data$polity_code == "DEU-1990-2025",
    .data$partner_polity_code == "ITA-1947-2025",
    .data$element == "export"
  )

  stopifnot(
    length(soft_res) == 1L,
    abs((soft_exp - soft_imp) - soft_res) < 1e-8,
    any(tr_soft$polity_code == "WORLD_RESIDUAL"),
    all(tr_soft$value[tr_soft$element != "reconcile_residual"] >= 0),
    abs(exact_exp - exact_imp) < 1e-8,
    !any(tr_exact$polity_code == "WORLD_RESIDUAL"),
    all(tr_exact$value >= 0),
    nrow(prt_rec) == 1L,
    abs(prt_rec$value - 400) < 1e-9,
    isTRUE(deu_ita$mirror_conflict)
  )

  list(
    tr_soft = tr_soft,
    tr_exact = tr_exact,
    soft_disc = soft_res,
    exact_gap = abs(exact_exp - exact_imp)
  )
})

s7 <- run_stage("7. Layer 3: CBS Stone-Byron (soft vs exact)", function() {
  prod_2020 <- s4$result$fits$ssm_proxy |>
    dplyr::filter(.data$item_cbs_code == 2511L, .data$year == 2020L) |>
    dplyr::transmute(
      year = .data$year,
      polity_code = .data$polity_code,
      item_cbs_code = .data$item_cbs_code,
      production = .data$value,
      production_sd = pmax(0.03 * .data$value, 1)
    )

  trade_agg <- s6$result$tr_exact |>
    dplyr::filter(.data$element %in% c("export", "import")) |>
    dplyr::summarise(
      value = sum(.data$value),
      .by = c("year", "polity_code", "item_cbs_code", "element")
    ) |>
    tidyr::pivot_wider(
      names_from = "element",
      values_from = "value",
      values_fill = 0
    )

  cbs_prior <- prod_2020 |>
    dplyr::left_join(
      trade_agg,
      by = c("year", "polity_code", "item_cbs_code")
    ) |>
    dplyr::mutate(
      export = dplyr::coalesce(.data$export, 0),
      import = dplyr::coalesce(.data$import, 0),
      stock_withdrawal = 0,
      stock_addition = 0,
      dom_sup = pmax(.data$production + .data$import - .data$export, 100),
      food = 0.52 * .data$dom_sup,
      feed = dplyr::if_else(
        .data$polity_code == "NLD-1830-2025",
        10,
        0.24 * .data$dom_sup
      ),
      seed = 0.05 * .data$dom_sup,
      processing = 0.10 * .data$dom_sup,
      other_uses = dplyr::if_else(
        .data$polity_code == "NLD-1830-2025",
        0.55 * .data$dom_sup,
        0.15 * .data$dom_sup
      ),
      export_sd = pmax(0.04 * .data$export, 1),
      import_sd = pmax(0.04 * .data$import, 1),
      food_sd = 0.12 * .data$food,
      feed_sd = pmax(0.35 * .data$feed, 150),
      seed_sd = 0.10 * .data$seed,
      processing_sd = 0.18 * .data$processing,
      other_uses_sd = 0.30 * .data$other_uses
    ) |>
    dplyr::select(-"dom_sup")

  rec_disc <- whep::reconcile_cbs_balances(
    cbs_prior,
    closure = "discrepancy",
    options = list(discrepancy_rel_sd = 0.05)
  )
  rec_exact <- whep::reconcile_cbs_balances(
    cbs_prior,
    closure = "exact",
    options = list(mc_draws = 80L, seed = 42L)
  )

  chk_disc <- whep::check_supply_use_balance(rec_disc, tol = 1e-6)
  chk_exact <- whep::check_supply_use_balance(rec_exact, tol = 1e-6)

  qty_cols <- c(
    "production",
    "import",
    "stock_withdrawal",
    "export",
    "food",
    "feed",
    "seed",
    "processing",
    "other_uses",
    "stock_addition"
  )
  min_exact_val <- min(as.matrix(rec_exact[, qty_cols]))

  # High-precision production should move proportionally less than other_uses.
  rel_prod <- mean(
    abs(rec_exact$production - cbs_prior$production) / cbs_prior$production
  )
  rel_other <- mean(
    abs(rec_exact$other_uses - cbs_prior$other_uses) / cbs_prior$other_uses
  )

  stopifnot(
    all(rec_disc$balance_feasible),
    any(abs(rec_disc$balance_discrepancy) > 1e-6),
    all(chk_disc$accounting_balanced),
    all(rec_exact$balance_feasible),
    all(rec_exact$balance_discrepancy == 0),
    all(chk_exact$balanced),
    all(chk_exact$accounting_balanced),
    min_exact_val >= 0,
    any(rec_exact$balance_bound_active),
    all(is.finite(rec_exact$feed_sd_mc)),
    rel_prod < rel_other
  )

  list(
    rec_disc = rec_disc,
    rec_exact = rec_exact,
    chk_disc = chk_disc,
    chk_exact = chk_exact,
    rel_prod = rel_prod,
    rel_other = rel_other
  )
})

cat("\n--- Benchmark Summary (benchmark_panel_model) ---\n")
print(
  s5$result$bm$summary |>
    dplyr::select(
      "scenario",
      "method",
      "n_cells",
      "mean_mae_log",
      "med_mae_log",
      "mean_crps",
      "coverage"
    ),
  n = 40L
)

cat("\n--- Conformal Calibration Summary (calibrate_panel_sd) ---\n")
print(s5$result$cal, n = 40L)

cat("\n--- End-to-End Conservation & Policy Summary ---\n")
cat(sprintf(
  "Splicing max anchor diff (Policy 8):      %.3e\n",
  s2$result$max_anchor_diff
))
cat(sprintf(
  "Trade soft world residual (Policy 9):     %.3f (exact gap: %.3e)\n",
  s6$result$soft_disc,
  s6$result$exact_gap
))
cat(sprintf(
  "CBS discrepancy max accounting_diff:      %.3e (all balanced: %s)\n",
  max(abs(s7$result$chk_disc$accounting_diff)),
  all(s7$result$chk_disc$accounting_balanced)
))
cat(sprintf(
  "CBS exact max supply-use abs_diff:        %.3e (all balanced: %s)\n",
  max(s7$result$chk_exact$abs_diff),
  all(s7$result$chk_exact$balanced)
))
cat(sprintf(
  "CBS mean rel move (prod vs other_uses):   %.4f vs %.4f\n",
  s7$result$rel_prod,
  s7$result$rel_other
))
cat("ALL END-TO-END GAPFILLING STACK CHECKS PASSED.\n")
