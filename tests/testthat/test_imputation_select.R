# Offline tests for multi-candidate dispatcher and headline selector

.sel_hostile_orders <- function(data) {
  n <- nrow(data)
  scramble <- c(seq(2L, n, by = 2L), seq(1L, n, by = 2L))
  list(
    as_given = data,
    reversed = data[rev(seq_len(n)), ],
    scrambled = data[scramble, ]
  )
}

testthat::test_that("impute_series dispatches all registered engines cleanly", {
  yrs <- 2010:2020
  t_idx <- seq_along(yrs) - 1L
  base_growth <- exp(0.05 * t_idx)

  # Four Southern Europe polities (whep::polity_regions) for donor_share + peer
  panel <- tibble::tibble(
    polity_code = rep(
      c("ESP-1800-2025", "PRT-1800-2025", "ITA-1947-2025", "GRC-1947-2025"),
      each = length(yrs)
    ),
    region_grp = rep("south_eu", 4L * length(yrs)),
    year = rep(yrs, times = 4L),
    proxy = c(
      10 * base_growth,
      5 * base_growth,
      12 * base_growth,
      4 * base_growth
    ),
    value = c(
      # ESP: backward gap (2010), short interior (2013-2014), forward gap (2020)
      c(
        NA_real_,
        100 * base_growth[2:3],
        NA_real_,
        NA_real_,
        100 * base_growth[6:10],
        NA_real_
      ),
      50 * base_growth,
      120 * base_growth,
      40 * base_growth
    )
  )

  all_methods <- c(
    "ssm_proxy",
    "ssm_peer",
    "ssm_local",
    "kalman_llt",
    "proxy_growth",
    "donor_share",
    "monotone_cubic",
    "interp_log",
    "linear",
    "interp_linear",
    "carry_last",
    "leave_open"
  )

  res <- impute_series(
    panel,
    value,
    methods = all_methods,
    include_uncertainty = FALSE,
    options = list(
      proxy_col = "proxy",
      peer_by = "region_grp",
      donor_options = list(min_donors = 3L, mode = "growth")
    )
  )

  testthat::expect_s3_class(res, "tbl_df")
  testthat::expect_equal(nrow(res), nrow(panel) * length(all_methods))
  testthat::expect_setequal(unique(res$candidate), all_methods)

  # Policy 8: lean schema omits uncertainty columns by default
  unc_cols <- c(
    "imputation_status",
    "value_sd_log",
    "value_lower",
    "value_upper"
  )
  testthat::expect_false(any(unc_cols %in% names(res)))

  # Observed values untouched identically across every single candidate
  for (m in all_methods) {
    sub <- res[res$candidate == m, , drop = FALSE]
    obs_rows <- sub$cell_status == "observed"
    orig_ord <- dplyr::arrange(panel, .data$polity_code, .data$year)
    testthat::expect_equal(
      sub$value[obs_rows],
      orig_ord$value[obs_rows],
      tolerance = 1e-14
    )
    testthat::expect_true(all(sub$method_imputed[obs_rows] == "observed"))
  }

  # leave_open keeps all missing cells NA with method_imputed == "leave_open"
  lo <- res[res$candidate == "leave_open" & res$cell_status == "missing", ]
  testthat::expect_true(all(is.na(lo$value)))
  testthat::expect_true(all(lo$method_imputed == "leave_open"))

  # monotone_cubic fills interior gaps monotonically and leaves edges NA
  mc <- res[
    res$candidate == "monotone_cubic" & res$polity_code == "ESP-1800-2025",
  ]
  testthat::expect_true(is.na(mc$value[mc$year == 2010L]))
  testthat::expect_true(is.na(mc$value[mc$year == 2020L]))
  testthat::expect_true(all(is.finite(mc$value[mc$year %in% c(2013L, 2014L)])))
  testthat::expect_true(all(diff(mc$value[mc$year %in% 2011:2019]) > 0))

  # ssm_proxy and proxy_growth recover exact proportional growth trajectory
  for (pm in c("ssm_proxy", "proxy_growth")) {
    esp_p <- res[res$candidate == pm & res$polity_code == "ESP-1800-2025", ]
    truth <- 100 * base_growth
    testthat::expect_equal(esp_p$value, truth, tolerance = 0.05)
  }

  # kalman_llt fills both interior and edge gaps with finite positive values
  kl <- res[
    res$candidate == "kalman_llt" & res$polity_code == "ESP-1800-2025",
  ]
  testthat::expect_true(all(is.finite(kl$value) & kl$value > 0))
})

testthat::test_that("structural_zeros.csv rules keep zeros 0 and NA inapplicable", {
  sz_reg <- read_structural_zeros()

  # Panel mixing:
  # - CHE-1800-2025 marine fish 2762 production (structural_zero in registry)
  # - CHE-1800-2025 marine fish 2762 import (NOT structural_zero; must impute!)
  # - ESP-1800-2025 palm oil 2577 seed (not_applicable via "*" rule in registry)
  panel <- tibble::tribble(
    ~polity_code,    ~item_cbs_code, ~element,     ~year, ~value,
    "CHE-1800-2025", "2762",         "production", 2018L, NA_real_,
    "CHE-1800-2025", "2762",         "production", 2019L, NA_real_,
    "CHE-1800-2025", "2762",         "production", 2020L, NA_real_,
    "CHE-1800-2025", "2762",         "import",     2018L, 100,
    "CHE-1800-2025", "2762",         "import",     2019L, NA_real_,
    "CHE-1800-2025", "2762",         "import",     2020L, 120,
    "ESP-1800-2025", "2577",         "seed",       2018L, NA_real_,
    "ESP-1800-2025", "2577",         "seed",       2019L, 5,
    "ESP-1800-2025", "2577",         "seed",       2020L, NA_real_
  )

  cands <- impute_series(
    panel,
    value,
    methods = c("ssm_local", "linear", "monotone_cubic", "leave_open"),
    options = list(
      .by = c("item_cbs_code", "element"),
      structural_zeros = sz_reg
    )
  )

  # Structural zeros stay strictly 0 across all candidates
  sz_rows <- cands[
    cands$polity_code == "CHE-1800-2025" & cands$element == "production",
  ]
  testthat::expect_true(all(sz_rows$cell_status == "structural_zero"))
  testthat::expect_true(all(sz_rows$value == 0))
  testthat::expect_true(all(sz_rows$method_imputed == "structural_zero"))

  # Landlocked marine fish IMPORTS are still imputed (not falsely zeroed)
  imp_2019 <- cands[
    cands$polity_code == "CHE-1800-2025" &
      cands$element == "import" &
      cands$year == 2019L &
      cands$candidate == "linear",
  ]
  testthat::expect_equal(imp_2019$cell_status, "missing")
  testthat::expect_equal(imp_2019$value, 110, tolerance = 1e-12)

  # Processed oil seed stays NA_real_ (not_applicable), overriding raw 5
  na_rows <- cands[
    cands$polity_code == "ESP-1800-2025" & cands$element == "seed",
  ]
  testthat::expect_true(all(na_rows$cell_status == "not_applicable"))
  testthat::expect_true(all(is.na(na_rows$value)))
  testthat::expect_true(all(na_rows$method_imputed == "not_applicable"))

  # Both tree and stacking headlines preserve structural zeros & not_applicable
  for (strat in c("tree", "stacking")) {
    hl <- select_headline(cands, value, strategy = strat)
    hl_sz <- hl[
      hl$polity_code == "CHE-1800-2025" & hl$element == "production",
    ]
    hl_na <- hl[hl$polity_code == "ESP-1800-2025" & hl$element == "seed", ]
    testthat::expect_true(all(hl_sz$value == 0))
    testthat::expect_true(all(hl_sz$method_imputed == "structural_zero"))
    testthat::expect_true(all(is.na(hl_na$value)))
    testthat::expect_true(all(hl_na$method_imputed == "not_applicable"))
  }
})

testthat::test_that("structural zero does not contaminate adjacent interpolation", {
  panel <- tibble::tribble(
    ~polity_code,    ~year, ~value,
    "ESP-1800-2025", 2018L, 100,
    "ESP-1800-2025", 2019L, NA_real_,
    "ESP-1800-2025", 2020L, NA_real_,
    "ESP-1800-2025", 2021L, 160
  )
  sz_key <- tibble::tribble(
    ~polity_code,    ~year,
    "ESP-1800-2025", 2020L
  )

  cands <- impute_series(
    panel,
    value,
    methods = c("linear", "ssm_local"),
    options = list(structural_zeros = sz_key)
  )
  lin <- cands[cands$candidate == "linear", ]
  # 2020 is structural_zero (0), 2019 interpolates between 100 (2018) and 160 (2021) -> 120
  testthat::expect_equal(lin$value[lin$year == 2020L], 0)
  testthat::expect_equal(lin$value[lin$year == 2019L], 120, tolerance = 1e-12)
})

testthat::test_that("impute_series never crosses polity or break boundaries", {
  panel <- tibble::tribble(
    ~polity_code,    ~year, ~value,
    "ESP-1800-2025", 1988L, 100,
    "ESP-1800-2025", 1989L, NA_real_,
    "ESP-1800-2025", 1990L, NA_real_,
    "ESP-1800-2025", 1991L, 500,
    "PRT-1800-2025", 1988L, NA_real_,
    "PRT-1800-2025", 1989L, NA_real_
  )
  brk <- tibble::tribble(
    ~polity_code,    ~year,
    "ESP-1800-2025", 1990L
  )

  cands <- impute_series(
    panel,
    value,
    methods = c("linear", "monotone_cubic", "ssm_local"),
    options = list(breaks = brk)
  )

  # PRT has zero anchors so must remain NA across all within-series methods
  prt <- cands[cands$polity_code == "PRT-1800-2025", ]
  testthat::expect_true(all(is.na(prt$value)))

  # ESP 1989 is in segment 1 (only 100), ESP 1990 is in segment 2 (only 500)
  esp_lin <- cands[
    cands$polity_code == "ESP-1800-2025" & cands$candidate == "linear",
  ]
  testthat::expect_equal(esp_lin$segment_id, c(1L, 1L, 2L, 2L))
  testthat::expect_equal(esp_lin$value[esp_lin$year == 1989L], 100)
  testthat::expect_equal(esp_lin$value[esp_lin$year == 1990L], 500)

  # monotone_cubic must NOT bridge across the 1990 break
  esp_mc <- cands[
    cands$polity_code == "ESP-1800-2025" & cands$candidate == "monotone_cubic",
  ]
  testthat::expect_true(is.na(esp_mc$value[esp_mc$year == 1989L]))
  testthat::expect_true(is.na(esp_mc$value[esp_mc$year == 1990L]))
})

testthat::test_that("select_headline hard tree routes regimes and horizon caps", {
  # Annual panel covering all tree branches:
  # - ESP (2000..2022), observed at 2012, 2014, 2022:
  #     2000: backward dist=12 > max_horizon 8 -> beyond_horizon -> leave_open
  #     2007: backward dist=5 <= 8 -> extrap_backward -> proxy_growth
  #     2013: interior gap_length=2 <= 3 -> interior_short -> ssm_local
  #     2017: interior gap_length=8 > 3 -> interior_long -> proxy_growth
  # - Four Southern Europe peers in 2022 (mean (160+50+150+100)/4 = 115)
  # - MLT completely unanchored in 2022 -> unanchored -> donor_share
  esp_yrs <- 2000:2022
  esp_val <- rep(NA_real_, length(esp_yrs))
  esp_val[esp_yrs == 2012L] <- 100
  esp_val[esp_yrs == 2014L] <- 110
  esp_val[esp_yrs == 2022L] <- 160
  esp_prx <- seq(60, 160, length.out = length(esp_yrs))

  panel <- dplyr::bind_rows(
    tibble::tibble(
      polity_code = "ESP-1800-2025",
      year = esp_yrs,
      value = esp_val,
      proxy = esp_prx
    ),
    tibble::tribble(
      ~polity_code,    ~year, ~value,   ~proxy,
      "PRT-1800-2025", 2022L, 50,       50,
      "ITA-1947-2025", 2022L, 150,      150,
      "GRC-1947-2025", 2022L, 100,      100,
      "MLT-1964-2025", 2022L, NA_real_, NA_real_
    )
  )

  cands <- impute_series(
    panel,
    value,
    methods = c(
      "proxy_growth",
      "ssm_local",
      "donor_share",
      "linear",
      "leave_open"
    ),
    options = list(
      proxy_col = "proxy",
      donor_options = list(min_donors = 3L, mode = "share")
    )
  )

  hl <- select_headline(
    cands,
    value,
    strategy = "tree",
    options = list(short_gap_max = 3L, max_horizon = 8L)
  )

  esp <- hl[hl$polity_code == "ESP-1800-2025", ]
  testthat::expect_equal(esp$headline_node[esp$year == 2000L], "beyond_horizon")
  testthat::expect_equal(esp$method_imputed[esp$year == 2000L], "leave_open")
  testthat::expect_true(is.na(esp$value[esp$year == 2000L]))

  testthat::expect_equal(
    esp$headline_node[esp$year == 2007L],
    "extrap_backward"
  )
  testthat::expect_equal(esp$method_imputed[esp$year == 2007L], "proxy_growth")

  testthat::expect_equal(esp$headline_node[esp$year == 2013L], "interior_short")
  testthat::expect_equal(esp$method_imputed[esp$year == 2013L], "ssm_local")

  testthat::expect_equal(esp$headline_node[esp$year == 2017L], "interior_long")
  testthat::expect_equal(esp$method_imputed[esp$year == 2017L], "proxy_growth")

  mlt <- hl[hl$polity_code == "MLT-1964-2025", ]
  testthat::expect_equal(mlt$headline_node, "unanchored")
  testthat::expect_equal(mlt$method_imputed, "donor_share")
  testthat::expect_equal(mlt$value, 115, tolerance = 1e-12)

  # Higher-priority NA candidate (monotone_cubic on backward edge) falls through
  edge_cands <- impute_series(
    panel[panel$polity_code == "ESP-1800-2025", ],
    value,
    methods = c("monotone_cubic", "linear")
  )
  hl_edge <- select_headline(edge_cands, value, strategy = "tree")
  testthat::expect_equal(
    hl_edge$method_imputed[hl_edge$year == 2007L],
    "linear"
  )

  # Custom decision-tree rule table overrides default priority
  custom_rules <- tibble::tribble(
    ~node_id,   ~gap_position, ~max_gap_length, ~min_distance, ~max_distance, ~priority_methods,
    "all_lin",  "*",           Inf,             0,             Inf,           "linear;leave_open"
  )
  hl_custom <- select_headline(
    cands,
    value,
    strategy = "tree",
    options = list(rules = custom_rules)
  )
  esp_c <- hl_custom[
    hl_custom$polity_code == "ESP-1800-2025" &
      hl_custom$cell_status == "missing",
  ]
  testthat::expect_true(all(esp_c$headline_node == "all_lin"))
  testthat::expect_true(all(esp_c$method_imputed == "linear"))
})

testthat::test_that("select_headline stacking supports inverse-MSE, AIC, and benchmark", {
  # Synthetic candidate table with known exact candidate values on one missing cell
  cands <- tibble::tribble(
    ~polity_code,    ~year, ~value, ~candidate,   ~method_imputed, ~cell_status, ~gap_position, ~distance, ~gap_length, ~value_sd_log,
    "ESP-1800-2025", 2019L, 100,    "ssm_local",  "observed",      "observed",   "observed",    0L,        NA_integer_, 0.03,
    "ESP-1800-2025", 2019L, 100,    "linear",     "observed",      "observed",   "observed",    0L,        NA_integer_, 0.03,
    "ESP-1800-2025", 2020L, 100,    "ssm_local",  "ssm_local",     "missing",    "interior",    1L,        2L,          0.10,
    "ESP-1800-2025", 2020L, 200,    "linear",     "linear",        "missing",    "interior",    1L,        2L,          0.30,
    "ESP-1800-2025", 2020L, NA_real_, "leave_open", "leave_open",  "missing",    "interior",    1L,        2L,          NA_real_
  )

  # 1. Inverse-MSE on log scale: mse = 0.01 vs 0.09 -> weights 0.9 vs 0.1
  mse_tbl <- tibble::tribble(
    ~candidate,  ~mse,
    "ssm_local", 0.01,
    "linear",    0.09
  )
  hl_mse <- select_headline(
    cands,
    value,
    strategy = "stacking",
    include_uncertainty = TRUE,
    options = list(scores = mse_tbl, stacking_scale = "log")
  )
  row_2020 <- hl_mse[hl_mse$year == 2020L, ]
  exp_log <- exp(0.9 * log(100) + 0.1 * log(200))
  testthat::expect_equal(row_2020$value, exp_log, tolerance = 1e-12)
  testthat::expect_equal(row_2020$method_imputed, "stacked")
  testthat::expect_equal(row_2020$selected_candidate, "ssm_local+linear")
  testthat::expect_equal(row_2020$headline_node, "stacking_inv_mse")
  testthat::expect_equal(row_2020$selection_strategy, "stacking")

  # Total variance includes both within-method and between-candidate spread
  mu_log <- log(exp_log)
  between_v <- 0.9 * (log(100) - mu_log)^2 + 0.1 * (log(200) - mu_log)^2
  within_v <- 0.9 * 0.10^2 + 0.1 * 0.30^2
  testthat::expect_equal(
    row_2020$value_sd_log,
    sqrt(within_v + between_v),
    tolerance = 1e-12
  )
  testthat::expect_lt(row_2020$value_lower, row_2020$value)
  testthat::expect_gt(row_2020$value_upper, row_2020$value)

  # Observed cell untouched and never stacked
  row_2019 <- hl_mse[hl_mse$year == 2019L, ]
  testthat::expect_equal(row_2019$value, 100)
  testthat::expect_equal(row_2019$method_imputed, "observed")

  # 2. Akaike (AIC) weights on linear scale
  aic_tbl <- tibble::tribble(
    ~candidate,  ~aic,
    "ssm_local", 10,
    "linear",    14
  )
  hl_aic <- select_headline(
    cands,
    value,
    strategy = "stacking",
    options = list(scores = aic_tbl, stacking_scale = "linear")
  )
  w_raw <- c(1, exp(-2))
  w_norm <- w_raw / sum(w_raw)
  testthat::expect_equal(
    hl_aic$value[hl_aic$year == 2020L],
    w_norm[[1L]] * 100 + w_norm[[2L]] * 200,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    hl_aic$headline_node[hl_aic$year == 2020L],
    "stacking_aic"
  )

  # 3. Inverse-variance stacking when scores = NULL and value_sd_log present
  hl_iv <- select_headline(
    cands,
    value,
    strategy = "stacking",
    options = list(stacking_scale = "linear")
  )
  w_iv <- c(1 / 0.10^2, 1 / 0.30^2)
  w_iv <- w_iv / sum(w_iv)
  testthat::expect_equal(
    hl_iv$value[hl_iv$year == 2020L],
    w_iv[[1L]] * 100 + w_iv[[2L]] * 200,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    hl_iv$headline_node[hl_iv$year == 2020L],
    "stacking_inv_var"
  )

  # 4. Direct integration with benchmark_panel_model() output
  yrs_b <- 2001:2020
  t_b <- seq_along(yrs_b) - 1L
  b_panel <- tibble::tibble(
    polity_code = rep(
      c("ESP-1800-2025", "PRT-1800-2025"),
      each = length(yrs_b)
    ),
    year = rep(yrs_b, times = 2L),
    value = c(100 * exp(0.04 * t_b), 80 * exp(0.03 * t_b))
  )
  bench <- benchmark_panel_model(
    b_panel,
    value,
    .by = "polity_code",
    methods = c("ssm_local", "interp_log"),
    options = list(scenarios = "short_interior", seed = 7L)
  )
  b_miss <- b_panel
  b_miss$value[b_miss$polity_code == "ESP-1800-2025" & b_miss$year == 2010L] <-
    NA_real_
  b_cands <- impute_series(
    b_miss,
    value,
    methods = c("ssm_local", "interp_log")
  )
  hl_bench <- select_headline(
    b_cands,
    value,
    strategy = "stacking",
    options = list(scores = bench)
  )
  row_b <- hl_bench[
    hl_bench$polity_code == "ESP-1800-2025" & hl_bench$year == 2010L,
  ]
  testthat::expect_equal(row_b$method_imputed, "stacked")
  testthat::expect_equal(row_b$headline_node, "stacking_inv_mse")
  testthat::expect_true(is.finite(row_b$value) && row_b$value > 0)
})

testthat::test_that("opt-in uncertainty, order invariance, immutability, empty inputs", {
  panel <- tibble::tribble(
    ~polity_code,    ~year, ~value,
    "ESP-1800-2025", 2016L, 100,
    "ESP-1800-2025", 2017L, NA_real_,
    "ESP-1800-2025", 2018L, 121,
    "ESP-1800-2025", 2019L, 133,
    "ESP-1800-2025", 2020L, NA_real_,
    "PRT-1800-2025", 2016L, 50,
    "PRT-1800-2025", 2017L, 55,
    "PRT-1800-2025", 2018L, NA_real_,
    "PRT-1800-2025", 2019L, 67,
    "PRT-1800-2025", 2020L, 74
  )

  # Order invariance across hostile row orders
  orders <- .sel_hostile_orders(panel)
  res_list <- purrr::map(
    orders,
    function(df) {
      impute_series(
        df,
        value,
        methods = c("ssm_local", "kalman_llt", "linear", "leave_open"),
        include_uncertainty = TRUE
      )
    }
  )
  testthat::expect_equal(res_list$as_given, res_list$reversed)
  testthat::expect_equal(res_list$as_given, res_list$scrambled)

  hl_list <- purrr::map(
    res_list,
    function(cands) select_headline(cands, value, include_uncertainty = TRUE)
  )
  testthat::expect_equal(hl_list$as_given, hl_list$reversed)
  testthat::expect_equal(hl_list$as_given, hl_list$scrambled)

  # Caller data.table is never mutated in place
  dt_in <- data.table::as.data.table(panel)
  dt_snap <- data.table::copy(dt_in)
  res_dt <- impute_series(dt_in, value, methods = c("ssm_local", "linear"))
  testthat::expect_equal(dt_in, dt_snap)
  testthat::expect_s3_class(res_dt, "tbl_df")

  # Empty input returns typed zero-row tibble
  empty_in <- panel[0L, ]
  emp_c <- impute_series(empty_in, value, include_uncertainty = FALSE)
  emp_c_u <- impute_series(empty_in, value, include_uncertainty = TRUE)
  testthat::expect_equal(nrow(emp_c), 0L)
  testthat::expect_false("value_sd_log" %in% names(emp_c))
  testthat::expect_true(all(
    c("imputation_status", "value_sd_log", "value_lower", "value_upper") %in%
      names(emp_c_u)
  ))

  emp_h <- select_headline(emp_c, value, include_uncertainty = FALSE)
  emp_h_u <- select_headline(emp_c_u, value, include_uncertainty = TRUE)
  testthat::expect_equal(nrow(emp_h), 0L)
  testthat::expect_false("value_sd_log" %in% names(emp_h))
  testthat::expect_true("value_sd_log" %in% names(emp_h_u))
})

testthat::test_that("impute_series and select_headline validate failure branches", {
  panel <- tibble::tribble(
    ~polity_code,    ~year, ~value,
    "ESP-1800-2025", 2019L, 100,
    "ESP-1800-2025", 2020L, NA_real_
  )

  # Missing required covariates
  testthat::expect_error(
    impute_series(panel, value, methods = "ssm_proxy")
  )
  testthat::expect_error(
    impute_series(panel, value, methods = "proxy_growth")
  )
  testthat::expect_error(
    impute_series(panel, value, methods = "ssm_peer")
  )
  # Unknown option and invalid method
  testthat::expect_error(
    impute_series(panel, value, methods = "not_a_method")
  )
  testthat::expect_error(
    impute_series(panel, value, options = list(bogus_opt = 1))
  )
  # Duplicate keys
  dup_panel <- dplyr::bind_rows(panel, panel[1L, ])
  testthat::expect_error(impute_series(dup_panel, value))

  # Negative observed value fails log-scale kalman_llt loudly
  neg_panel <- tibble::tribble(
    ~polity_code,    ~year, ~value,
    "ESP-1800-2025", 2018L, -10,
    "ESP-1800-2025", 2019L, 100,
    "ESP-1800-2025", 2020L, 120,
    "ESP-1800-2025", 2021L, NA_real_
  )
  testthat::expect_error(
    impute_series(neg_panel, value, methods = "kalman_llt")
  )

  # Planned temporal_disagg catalogue entry aborts cleanly
  testthat::expect_error(
    impute_series(panel, value, methods = "temporal_disagg"),
    class = "whep_method_not_implemented"
  )

  # Invalid select_headline inputs
  cands <- impute_series(panel, value, methods = c("linear", "leave_open"))
  testthat::expect_error(select_headline(cands, value, strategy = "invalid"))
  testthat::expect_error(
    select_headline(
      cands,
      value,
      strategy = "stacking",
      options = list(scores = tibble::tibble(candidate = "linear", mse = -1))
    )
  )
  testthat::expect_error(
    select_headline(
      cands,
      value,
      strategy = "tree",
      options = list(rules = tibble::tibble(node_id = "bad"))
    )
  )
})

testthat::test_that("monotone_cubic fills non-monotone gaps without overshoot", {
  nonmono_cases <- list(
    peak = tibble::tibble(
      polity_code = rep("ESP-1800-2025", 5L),
      year = 2010:2014,
      value = c(10, 30, NA_real_, 20, 10)
    ),
    trough = tibble::tibble(
      polity_code = rep("ESP-1800-2025", 5L),
      year = 2010:2014,
      value = c(30, 10, NA_real_, 25, 30)
    ),
    multi_hump = tibble::tibble(
      polity_code = rep("ESP-1800-2025", 12L),
      year = 2000:2011,
      value = c(
        NA_real_,
        10,
        30,
        NA_real_,
        NA_real_,
        20,
        15,
        NA_real_,
        NA_real_,
        45,
        40,
        NA_real_
      )
    ),
    plateau_peak = tibble::tibble(
      polity_code = rep("ESP-1800-2025", 7L),
      year = 2010:2016,
      value = c(10, 30, NA_real_, 30, NA_real_, 10, NA_real_)
    ),
    irregular = tibble::tibble(
      polity_code = rep("ESP-1800-2025", 6L),
      year = c(1950L, 1960L, 1965L, 1972L, 1980L, 2000L),
      value = c(10, 50, NA_real_, NA_real_, 20, 40)
    ),
    signed = tibble::tibble(
      polity_code = rep("ESP-1800-2025", 6L),
      year = 2010:2015,
      value = c(-20, 10, NA_real_, -5, NA_real_, 25)
    ),
    published_zero_trough = tibble::tibble(
      polity_code = rep("ESP-1800-2025", 6L),
      year = 2010:2015,
      value = c(20, 0, NA_real_, 10, NA_real_, 30)
    ),
    near_const_jitter = tibble::tibble(
      polity_code = rep("ESP-1800-2025", 5L),
      year = 2010:2014,
      value = c(100, 100 + 1e-13, NA_real_, 100, NA_real_)
    )
  )

  for (nm in names(nonmono_cases)) {
    df <- nonmono_cases[[nm]]
    res <- impute_series(df, value, methods = "monotone_cubic")

    is_anc <- res$cell_status %in% c("observed", "published_zero")
    is_int <- res$cell_status == "missing" & res$gap_position == "interior"
    is_edge <- res$cell_status == "missing" &
      res$gap_position %in% c("backward", "forward")

    # Observed and published-zero anchors stay exact (Policy 8)
    testthat::expect_identical(res$value[is_anc], df$value[is_anc])

    # Interior gaps are finite, marked monotone_cubic, and never overshoot
    testthat::expect_true(all(is.finite(res$value[is_int])))
    testthat::expect_true(all(res$method_imputed[is_int] == "monotone_cubic"))

    t_anc <- res$year[is_anc]
    v_anc <- res$value[is_anc]
    left_idx <- findInterval(res$year[is_int], t_anc)
    lo <- pmin(v_anc[left_idx], v_anc[left_idx + 1L])
    hi <- pmax(v_anc[left_idx], v_anc[left_idx + 1L])
    testthat::expect_true(all(res$value[is_int] >= lo - 1e-12))
    testthat::expect_true(all(res$value[is_int] <= hi + 1e-12))

    # Leading/trailing edges stay NA (interior-only contract)
    testthat::expect_true(all(is.na(res$value[is_edge])))

    # Matches impute_whep_panel() identically on interior gaps (non-zero series)
    if (!identical(nm, "published_zero_trough")) {
      pm <- impute_whep_panel(
        df,
        value,
        .by = "polity_code",
        method = "monotone_cubic"
      )
      testthat::expect_equal(
        res$value[is_int],
        pm$value[is_int],
        tolerance = 1e-14
      )
    }
  }

  # Order invariance across hostile row orders on non-monotone multi-hump series
  orders <- .sel_hostile_orders(nonmono_cases$multi_hump)
  ord_res <- purrr::map(
    orders,
    function(df) impute_series(df, value, methods = "monotone_cubic")
  )
  testthat::expect_equal(ord_res$as_given, ord_res$reversed)
  testthat::expect_equal(ord_res$as_given, ord_res$scrambled)

  # select_headline() routes interior to monotone_cubic and edges to linear
  cands <- impute_series(
    nonmono_cases$multi_hump,
    value,
    methods = c("monotone_cubic", "linear")
  )
  hl <- select_headline(cands, value, strategy = "tree")
  testthat::expect_true(all(
    hl$method_imputed[hl$gap_position == "interior"] == "monotone_cubic"
  ))
  testthat::expect_true(all(
    hl$method_imputed[hl$gap_position %in% c("backward", "forward")] == "linear"
  ))
})

testthat::test_that("monotone_cubic keeps exact Hyman parity on monotone data", {
  mono_cases <- list(
    inc = tibble::tibble(
      polity_code = rep("ESP-1800-2025", 7L),
      year = 2010:2016,
      value = c(100, 110, NA_real_, NA_real_, 160, 210, NA_real_)
    ),
    dec = tibble::tibble(
      polity_code = rep("ESP-1800-2025", 6L),
      year = 2010:2015,
      value = c(200, 170, NA_real_, 120, NA_real_, 90)
    ),
    constant = tibble::tibble(
      polity_code = rep("ESP-1800-2025", 5L),
      year = 2010:2014,
      value = c(100, 100, NA_real_, 100, 100)
    ),
    flat_plateau = tibble::tibble(
      polity_code = rep("ESP-1800-2025", 6L),
      year = 2010:2015,
      value = c(10, 10, NA_real_, 20, NA_real_, 20)
    ),
    two_anchor = tibble::tibble(
      polity_code = rep("ESP-1800-2025", 5L),
      year = 2010:2014,
      value = c(100, NA_real_, NA_real_, 160, NA_real_)
    )
  )

  for (df in mono_cases) {
    res <- impute_series(df, value, methods = "monotone_cubic")
    is_anc <- is.finite(df$value)
    is_int <- is.na(df$value) &
      df$year > min(df$year[is_anc]) &
      df$year < max(df$year[is_anc])
    ref <- stats::splinefun(
      df$year[is_anc],
      df$value[is_anc],
      method = "hyman"
    )(df$year[is_int])
    testthat::expect_identical(res$value[is_int], ref)
  }

  # 0-anchor and 1-anchor segments leave missing cells NA
  for (vals in list(rep(NA_real_, 4L), c(NA_real_, 50, NA_real_, NA_real_))) {
    df_short <- tibble::tibble(
      polity_code = rep("ESP-1800-2025", 4L),
      year = 2010:2013,
      value = vals
    )
    res_short <- impute_series(df_short, value, methods = "monotone_cubic")
    testthat::expect_true(all(is.na(res_short$value[is.na(vals)])))
  }
})


testthat::test_that("vectorized select_headline covers all tree and stacking branches", {
  cands <- tibble::tribble(
    ~polity_code, ~year, ~candidate,   ~value,   ~cell_status,      ~gap_position, ~distance, ~gap_length, ~value_sd_log, ~imputation_status, ~method_imputed,
    "A",          2000L, "linear",     100,      "observed",        "observed",    0L,        0L,          0.03,          "observed",         "observed",
    "A",          2000L, "ssm_local",  100,      "observed",        "observed",    0L,        0L,          0.03,          "observed",         "observed",
    "A",          2001L, "linear",     5,        "published_zero",  "observed",    0L,        0L,          NA_real_,      "published_zero",   "published_zero",
    "A",          2001L, "ssm_local",  5,        "published_zero",  "observed",    0L,        0L,          NA_real_,      "published_zero",   "published_zero",
    "A",          2002L, "linear",     120,      "missing",         "interior",    1L,        2L,          0.10,          "imputed",          "linear",
    "A",          2002L, "ssm_local",  125,      "missing",         "interior",    1L,        2L,          0.05,          "imputed",          "ssm_local",
    "A",          2003L, "custom_alt", 88,       "missing",         "interior",    1L,        2L,          0.08,          "imputed",          "custom_alt",
    "A",          2003L, "linear",     NA_real_, "missing",         "interior",    1L,        2L,          NA_real_,      "unfilled",         NA_character_,
    "A",          2004L, "linear",     NA_real_, "missing",         "forward",     12L,       NA_integer_, NA_real_,      "unfilled",         NA_character_,
    "A",          2004L, "leave_open", NA_real_, "missing",         "forward",     12L,       NA_integer_, NA_real_,      "left_open",        "leave_open",
    "A",          2005L, "linear",     NA_real_, "missing",         "forward",     3L,        NA_integer_, NA_real_,      "unfilled",         NA_character_,
    "A",          2005L, "ssm_local",  NA_real_, "missing",         "forward",     3L,        NA_integer_, NA_real_,      "unfilled",         NA_character_
  )

  hl_tree <- select_headline(
    cands,
    value,
    strategy = "tree",
    include_uncertainty = TRUE,
    options = list(max_horizon = 10)
  )
  testthat::expect_identical(nrow(hl_tree), 6L)
  testthat::expect_equal(hl_tree$value[[1L]], 100)
  testthat::expect_equal(hl_tree$value[[2L]], 0)
  testthat::expect_identical(hl_tree$selected_candidate[[3L]], "ssm_local")
  testthat::expect_identical(hl_tree$headline_node[[3L]], "interior_short")
  testthat::expect_identical(hl_tree$selected_candidate[[4L]], "custom_alt")
  testthat::expect_identical(
    hl_tree$headline_node[[4L]],
    "interior_short_other"
  )
  testthat::expect_identical(hl_tree$selected_candidate[[5L]], "leave_open")
  testthat::expect_identical(hl_tree$headline_node[[5L]], "beyond_horizon")
  testthat::expect_true(is.na(hl_tree$selected_candidate[[6L]]))
  testthat::expect_identical(
    hl_tree$headline_node[[6L]],
    "extrap_forward_unfilled"
  )

  cands_s <- tibble::tribble(
    ~polity_code, ~year, ~candidate,   ~value,   ~cell_status, ~gap_position, ~distance, ~gap_length, ~value_sd_log, ~imputation_status,
    "B",          2000L, "c1",         100,      "missing",    "interior",    1L,        2L,          0.05,          "imputed",
    "B",          2000L, "c2",         144,      "missing",    "interior",    1L,        2L,          0.10,          "imputed",
    "B",          2001L, "c1",         100,      "missing",    "backward",    2L,        NA_integer_, 0.10,          "imputed",
    "B",          2001L, "c3",         121,      "missing",    "backward",    2L,        NA_integer_, 0.20,          "imputed",
    "B",          2002L, "c1",         100,      "missing",    "forward",     2L,        NA_integer_, NA_real_,      "imputed",
    "B",          2002L, "c3",         120,      "missing",    "forward",     2L,        NA_integer_, NA_real_,      "imputed",
    "B",          2003L, "c1",         -10,      "missing",    "interior",    1L,        2L,          0.10,          "imputed",
    "B",          2003L, "c2",         30,       "missing",    "interior",    1L,        2L,          0.10,          "imputed",
    "B",          2004L, "c1",         50,       "missing",    "forward",     15L,       NA_integer_, 0.10,          "imputed",
    "B",          2004L, "leave_open", NA_real_, "missing",    "forward",     15L,       NA_integer_, NA_real_,      "left_open",
    "B",          2005L, "c1",         75,       "missing",    "interior",    1L,        2L,          0.07,          "imputed",
    "B",          2005L, "c2",         NA_real_, "missing",    "interior",    1L,        2L,          NA_real_,      "unfilled"
  )
  scores_aic <- tibble::tribble(
    ~candidate, ~gap_position, ~aic,
    "c1",       "interior",    10,
    "c2",       "interior",    10
  )

  hl_st <- select_headline(
    cands_s,
    value,
    strategy = "stacking",
    include_uncertainty = TRUE,
    options = list(scores = scores_aic, score_metric = "aic", max_horizon = 10)
  )
  testthat::expect_identical(hl_st$headline_node[[1L]], "stacking_aic")
  testthat::expect_identical(hl_st$selected_candidate[[1L]], "c1+c2")
  testthat::expect_equal(hl_st$value[[1L]], 120, tolerance = 1e-12)
  testthat::expect_identical(hl_st$headline_node[[2L]], "stacking_inv_var")
  testthat::expect_identical(hl_st$headline_node[[3L]], "stacking_equal")
  testthat::expect_equal(hl_st$value[[4L]], 10, tolerance = 1e-12)
  testthat::expect_identical(hl_st$headline_node[[5L]], "beyond_horizon")
  testthat::expect_identical(hl_st$headline_node[[6L]], "stacking_single")
  testthat::expect_equal(hl_st$value[[6L]], 75, tolerance = 1e-12)
})
