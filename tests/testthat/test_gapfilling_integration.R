.gf_int_eu_panel <- function() {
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
  years <- 1998L:2022L
  t_idx <- years - 1998L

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

.gf_int_trade_fixture <- function() {
  tibble::tribble(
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
}

testthat::test_that("full gapfilling stack composes on native polity_code with Policy 8 & 9 invariants", {
  truth <- .gf_int_eu_panel()

  # Layer 2: Multi-source precision pooling and conflict flagging.
  modern <- dplyr::filter(truth, .data$year >= 2002L)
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

  pooled <- whep::pool_sources_precision(
    multi,
    value,
    source,
    time_col = year,
    .by = c("polity_code", "item_cbs_code"),
    options = list(flag_col = "fao_flag", conflict_z = 3)
  )
  testthat::expect_message(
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
    ),
    "conflict"
  )

  testthat::expect_identical(multi, multi_snap)
  testthat::expect_equal(nrow(pooled), nrow(modern))
  testthat::expect_equal(nrow(consol), nrow(modern))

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
  testthat::expect_true(isTRUE(esp15$conflict))
  testthat::expect_gt(esp15$max_z, 3)
  testthat::expect_equal(prt20_p$value, prt20_t$value_true, tolerance = 1e-12)
  testthat::expect_true(all(consol$method_consolidation == "precision"))
  testthat::expect_true(any(consol$conflict_flag))

  # Overlap splicing onto historical series (Policy 8 modern anchor fidelity).
  old_src <- truth |>
    dplyr::filter(.data$year <= 2005L) |>
    dplyr::transmute(
      polity_code = .data$polity_code,
      item_cbs_code = .data$item_cbs_code,
      year = .data$year,
      value = .data$value_true * 0.85,
      fao_flag = "E"
    )
  new_src <- pooled |>
    dplyr::select("polity_code", "item_cbs_code", "year", "value") |>
    dplyr::mutate(fao_flag = "A")

  spliced <- whep::splice_panel_sources(
    old_src,
    new_src,
    value,
    time_col = year,
    .by = c("polity_code", "item_cbs_code"),
    method = "ratio",
    include_uncertainty = TRUE,
    options = list(flag_col = "fao_flag", min_overlap = 3L)
  )

  anchor_chk <- dplyr::inner_join(
    dplyr::select(
      spliced,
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
  testthat::expect_equal(nrow(spliced), nrow(truth))
  testthat::expect_true(all(spliced$splice_status == "linked"))
  testthat::expect_true(
    all(spliced$imputation_status[spliced$year < 2002L] == "spliced")
  )
  testthat::expect_true(
    all(spliced$imputation_status[spliced$year >= 2002L] == "observed")
  )
  testthat::expect_equal(
    max(abs(anchor_chk$spliced - anchor_chk$modern)),
    0
  )
  testthat::expect_true(all(is.finite(spliced$value_sd_log)))

  # Step 0: classify_panel_cells() with gaps, carry-forward, zeros, and break.
  panel_gap <- spliced |>
    dplyr::select("polity_code", "item_cbs_code", "year", "value") |>
    dplyr::left_join(
      dplyr::select(
        truth,
        "polity_code",
        "item_cbs_code",
        "year",
        "region_un_sub",
        "proxy_driver"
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

  panel_gap$value[
    panel_gap$polity_code == "ESP-1800-2025" & panel_gap$year %in% 1998L:2001L
  ] <- NA_real_
  panel_gap$value[
    panel_gap$polity_code == "FRA-1919-2025" & panel_gap$year %in% 2010L:2012L
  ] <- NA_real_
  ita_flat <- panel_gap$polity_code == "ITA-1947-2025" &
    panel_gap$year %in% 2017L:2019L
  panel_gap$value[ita_flat] <- panel_gap$value[
    panel_gap$polity_code == "ITA-1947-2025" & panel_gap$year == 2017L
  ]

  extra_rows <- tibble::tribble(
    ~polity_code,    ~region_un_sub,   ~item_cbs_code, ~year, ~value,   ~proxy_driver, ~fao_flag,
    "BEL-1831-2025", "Western Europe", 2563L,          2020L, NA_real_, 160,           "A",
    "BEL-1831-2025", "Western Europe", 2563L,          2021L, NA_real_, 163,           "A"
  )
  panel_in <- dplyr::bind_rows(panel_gap, extra_rows)

  classified <- whep::classify_panel_cells(
    panel_in,
    value,
    time_col = year,
    .by = c("polity_code", "item_cbs_code"),
    options = list(
      flag_col = "fao_flag",
      structural_zeros = tibble::tibble(
        polity_code = "BEL-1831-2025",
        item_cbs_code = 2563L,
        year = 2020L
      ),
      not_applicable = tibble::tibble(
        polity_code = "BEL-1831-2025",
        item_cbs_code = 2563L,
        year = 2021L
      ),
      breaks = tibble::tibble(
        polity_code = "DEU-1990-2025",
        item_cbs_code = 2511L,
        year = 2010L
      ),
      carry_forward_min = 3L
    )
  )

  cls_snap <- classified
  testthat::expect_true(all(
    classified$status %in%
      c(
        "observed",
        "published_zero",
        "structural_zero",
        "not_applicable",
        "missing"
      )
  ))
  testthat::expect_equal(
    classified$value[
      classified$polity_code == "BEL-1831-2025" &
        classified$item_cbs_code == 2563L &
        classified$year == 2020L
    ],
    0
  )
  testthat::expect_true(is.na(
    classified$value[
      classified$polity_code == "BEL-1831-2025" &
        classified$item_cbs_code == 2563L &
        classified$year == 2021L
    ]
  ))
  testthat::expect_true(all(classified$weak_obs[
    classified$polity_code == "ITA-1947-2025" & classified$year %in% 2017L:2019L
  ]))
  testthat::expect_true(all(classified$weak_obs[
    classified$polity_code == "GRC-1947-2025" & classified$year %in% 2008L:2009L
  ]))
  testthat::expect_true(all(
    classified$gap_position[
      classified$polity_code == "ESP-1800-2025" &
        classified$year %in% 1998L:2001L
    ] ==
      "backward"
  ))
  testthat::expect_equal(
    max(classified$segment_id[
      classified$polity_code == "DEU-1990-2025" &
        classified$item_cbs_code == 2511L
    ]),
    2L
  )

  # Layer 1: Compose all 6 impute_whep_panel() methods with Policy 8 checks.
  methods_vec <- c(
    "ssm_peer",
    "ssm_proxy",
    "monotone_cubic",
    "kalman_llt",
    "donor_share",
    "leave_open"
  )
  imp_opts <- list(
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
        classified,
        value,
        time_col = year,
        .by = c("polity_code", "item_cbs_code"),
        method = m,
        options = imp_opts
      )
      obs_idx <- res$status == "observed"
      testthat::expect_equal(
        max(abs(res$value[obs_idx] - res$value_raw[obs_idx])),
        0
      )
      sz_idx <- res$polity_code == "BEL-1831-2025" &
        res$item_cbs_code == 2563L &
        res$year == 2020L
      na_idx <- res$polity_code == "BEL-1831-2025" &
        res$item_cbs_code == 2563L &
        res$year == 2021L
      testthat::expect_equal(res$value[sz_idx], 0)
      testthat::expect_true(is.na(res$value[na_idx]))

      gap_rows <- (res$polity_code == "ESP-1800-2025" &
        res$year %in% 1998L:2001L) |
        (res$polity_code == "FRA-1919-2025" & res$year %in% 2010L:2012L)
      if (identical(m, "leave_open")) {
        testthat::expect_true(all(is.na(res$value[gap_rows])))
        testthat::expect_true(all(res$status[gap_rows] == "unfilled"))
      } else {
        testthat::expect_true(all(is.finite(res$value[gap_rows])))
        testthat::expect_true(all(res$value[gap_rows] > 0))
      }
      if (m %in% c("ssm_peer", "ssm_proxy", "kalman_llt")) {
        testthat::expect_true(all(is.finite(res$sd_log[gap_rows])))
        testthat::expect_true(all(
          res$lower[gap_rows] <= res$value_estimate[gap_rows]
        ))
        testthat::expect_true(all(
          res$value_estimate[gap_rows] <= res$upper[gap_rows]
        ))
      }
      res
    })
  testthat::expect_identical(classified, cls_snap)

  # Layer 4: Trade mirror & Policy 9 soft vs exact world balance closure.
  trade_in <- .gf_int_trade_fixture()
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
  testthat::expect_length(soft_res, 1L)
  testthat::expect_equal(soft_exp - soft_imp, soft_res, tolerance = 1e-8)
  testthat::expect_true(any(tr_soft$polity_code == "WORLD_RESIDUAL"))

  exact_exp <- sum(tr_exact$value[tr_exact$element == "export"])
  exact_imp <- sum(tr_exact$value[tr_exact$element == "import"])
  testthat::expect_equal(exact_exp, exact_imp, tolerance = 1e-8)
  testthat::expect_false(any(tr_exact$polity_code == "WORLD_RESIDUAL"))
  testthat::expect_true(all(tr_exact$value >= 0))

  # Layer 3: CBS supply-use Stone-Byron reconciliation from Layer 1 + Layer 4.
  prod_2020 <- fits$ssm_proxy |>
    dplyr::filter(.data$item_cbs_code == 2511L, .data$year == 2020L) |>
    dplyr::transmute(
      year = .data$year,
      polity_code = .data$polity_code,
      item_cbs_code = .data$item_cbs_code,
      production = .data$value,
      production_sd = pmax(0.03 * .data$value, 1)
    )

  trade_agg <- tr_exact |>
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
    options = list(mc_draws = 50L, seed = 42L)
  )

  chk_disc <- whep::check_supply_use_balance(rec_disc, tol = 1e-6)
  chk_exact <- whep::check_supply_use_balance(rec_exact, tol = 1e-6)

  testthat::expect_true(all(rec_disc$balance_feasible))
  testthat::expect_true(any(abs(rec_disc$balance_discrepancy) > 1e-6))
  testthat::expect_true(all(chk_disc$accounting_balanced))

  testthat::expect_true(all(rec_exact$balance_feasible))
  testthat::expect_true(all(rec_exact$balance_discrepancy == 0))
  testthat::expect_true(all(chk_exact$balanced))
  testthat::expect_true(all(chk_exact$accounting_balanced))
  testthat::expect_true(any(rec_exact$balance_bound_active))
  testthat::expect_true(all(is.finite(rec_exact$feed_sd_mc)))

  rel_prod <- mean(
    abs(rec_exact$production - cbs_prior$production) / cbs_prior$production
  )
  rel_other <- mean(
    abs(rec_exact$other_uses - cbs_prior$other_uses) / cbs_prior$other_uses
  )
  testthat::expect_lt(rel_prod, rel_other)

  if (requireNamespace("pointblank", quietly = TRUE)) {
    pointblank::expect_col_exists(rec_exact, "polity_code")
    pointblank::expect_col_vals_not_null(rec_exact, "production")
    pointblank::expect_col_vals_equal(chk_exact, "balanced", TRUE)
    pointblank::expect_col_vals_equal(chk_disc, "accounting_balanced", TRUE)
  }
})

testthat::test_that("benchmark_panel_model() and calibrate_panel_sd() cover all 6 methods offline", {
  truth <- .gf_int_eu_panel()
  bm_methods <- c(
    "ssm_peer",
    "ssm_proxy",
    "monotone_cubic",
    "kalman_llt",
    "donor_share",
    "leave_open"
  )

  bm <- whep::benchmark_panel_model(
    truth,
    value_true,
    time_col = year,
    .by = c("polity_code", "item_cbs_code"),
    methods = bm_methods,
    options = list(
      scenarios = c("short_interior", "backcast"),
      short_len = 3L,
      backcast_len = 5L,
      min_obs = 15L,
      level = 0.90,
      seed = 7L,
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

  testthat::expect_s3_class(bm, "whep_panel_benchmark")
  testthat::expect_equal(nrow(bm$summary), length(bm_methods) * 2L)
  lo_rows <- dplyr::filter(bm$summary, .data$method == "leave_open")
  testthat::expect_true(all(is.na(lo_rows$mean_mae_log)))
  fill_rows <- dplyr::filter(bm$summary, .data$method != "leave_open")
  testthat::expect_true(all(is.finite(fill_rows$mean_mae_log)))
  testthat::expect_gt(nrow(cal), 0L)
})
