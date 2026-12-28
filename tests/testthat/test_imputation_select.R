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

testthat::test_that("impute_series supports custom names, item_col, dedup, and CI levels", {
  panel <- tibble::tribble(
    ~entity,         ~item_prod_code, ~elem,   ~yr,   ~val,
    "ESP-1800-2025", "15",            "yield", 2018L, 3.0,
    "ESP-1800-2025", "15",            "yield", 2019L, NA_real_,
    "ESP-1800-2025", "15",            "yield", 2020L, 5.0,
    "ESP-1800-2025", "44",            "yield", 2019L, 3.0,
    "ESP-1800-2025", "71",            "yield", 2019L, 4.0,
    "ESP-1800-2025", "75",            "yield", 2019L, 5.0
  )

  # Unquoted vs string column names match identically; duplicate methods dedup
  c_unq <- whep::impute_series(
    panel,
    val,
    polity_col = entity,
    time_col = yr,
    methods = c("linear", "linear", "donor_share", "leave_open"),
    include_uncertainty = TRUE,
    options = list(
      item_col = "item_prod_code",
      .by = "elem",
      donor_options = list(min_donors = 3L),
      level = 0.50
    )
  )
  c_str <- whep::impute_series(
    panel,
    "val",
    polity_col = "entity",
    time_col = "yr",
    methods = c("linear", "donor_share", "leave_open"),
    include_uncertainty = TRUE,
    options = list(
      item_col = "item_prod_code",
      .by = "elem",
      donor_options = list(min_donors = 3L),
      level = 0.50
    )
  )
  testthat::expect_identical(c_unq, c_str)
  testthat::expect_setequal(
    unique(c_unq$candidate),
    c("donor_share", "leave_open", "linear")
  )
  testthat::expect_identical(
    attr(c_unq, "whep_series_by"),
    c("item_prod_code", "elem")
  )

  # donor_share inside impute_series resolves L1 sibling cereals (mean = 4.0)
  dnr_row <- c_unq[
    c_unq$candidate == "donor_share" &
      c_unq$item_prod_code == "15" &
      c_unq$yr == 2019L,
  ]
  testthat::expect_equal(dnr_row$val, 4.0, tolerance = 1e-12)
  testthat::expect_identical(dnr_row$imputation_status, "imputed")

  # select_headline inherits whep_series_by automatically for custom key columns
  hl_50 <- whep::select_headline(
    c_unq,
    "val",
    polity_col = "entity",
    time_col = "yr",
    strategy = "tree",
    include_uncertainty = TRUE,
    options = list(level = 0.50)
  )
  hl_95 <- whep::select_headline(
    c_unq,
    val,
    polity_col = entity,
    time_col = yr,
    strategy = "tree",
    include_uncertainty = TRUE,
    options = list(level = 0.95)
  )
  testthat::expect_identical(nrow(hl_50), nrow(panel))
  testthat::expect_identical(nrow(hl_95), nrow(panel))

  # Verify exact log-normal CI scaling with level = 0.50 vs 0.95
  c_95 <- whep::impute_series(
    panel,
    val,
    polity_col = entity,
    time_col = yr,
    methods = "donor_share",
    include_uncertainty = TRUE,
    options = list(
      item_col = "item_prod_code",
      .by = "elem",
      donor_options = list(min_donors = 3L),
      level = 0.95
    )
  )
  d50 <- dnr_row
  d95 <- c_95[c_95$item_prod_code == "15" & c_95$yr == 2019L, ]
  z50 <- stats::qnorm(0.75)
  z95 <- stats::qnorm(0.975)
  testthat::expect_equal(
    d50$value_lower,
    d50$val * exp(-z50 * d50$value_sd_log),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    d95$value_upper,
    d95$val * exp(z95 * d95$value_sd_log),
    tolerance = 1e-12
  )
  testthat::expect_lt(d95$value_lower, d50$value_lower)
  testthat::expect_gt(d95$value_upper, d50$value_upper)
})

testthat::test_that("impute_series forwards method options, kalman_llt edges, and all-NA", {
  # panel_options max_distance + beyond_cap ("flag" vs "leave_open")
  cap_df <- tibble::tibble(
    polity_code = rep("ESP-1800-2025", 9L),
    year = 2012:2020,
    value = c(
      100,
      110,
      120,
      130,
      NA_real_,
      NA_real_,
      NA_real_,
      NA_real_,
      NA_real_
    )
  )
  c_flag <- whep::impute_series(
    cap_df,
    value,
    methods = "ssm_local",
    include_uncertainty = TRUE,
    options = list(
      panel_options = list(max_distance = 2L, beyond_cap = "flag")
    )
  )
  testthat::expect_identical(
    c_flag$imputation_status[c_flag$year == 2017L],
    "imputed"
  )
  testthat::expect_true(all(
    c_flag$imputation_status[c_flag$year >= 2018L] == "beyond_cap"
  ))
  testthat::expect_true(all(is.finite(c_flag$value[c_flag$year >= 2018L])))

  c_open <- whep::impute_series(
    cap_df,
    value,
    methods = "ssm_local",
    include_uncertainty = TRUE,
    options = list(
      panel_options = list(max_distance = 2L, beyond_cap = "leave_open")
    )
  )
  testthat::expect_true(all(is.na(c_open$value[c_open$year >= 2018L])))
  testthat::expect_true(all(
    c_open$imputation_status[c_open$year >= 2018L] == "beyond_cap"
  ))

  # linear_options: log_space = TRUE geometric mean & disabled edge fills
  lin_df <- tibble::tribble(
    ~polity_code,    ~year, ~value,
    "ESP-1800-2025", 2017L, NA_real_,
    "ESP-1800-2025", 2018L, 100,
    "ESP-1800-2025", 2019L, NA_real_,
    "ESP-1800-2025", 2020L, 400,
    "ESP-1800-2025", 2021L, NA_real_
  )
  c_lin <- whep::impute_series(
    lin_df,
    value,
    methods = "linear",
    options = list(
      linear_options = list(
        log_space = TRUE,
        fill_forward = FALSE,
        fill_backward = FALSE
      )
    )
  )
  testthat::expect_true(is.na(c_lin$value[c_lin$year == 2017L]))
  testthat::expect_equal(
    c_lin$value[c_lin$year == 2019L],
    200,
    tolerance = 1e-12
  )
  testthat::expect_true(is.na(c_lin$value[c_lin$year == 2021L]))

  # proxy_options: max_gap = 1 leaves a 2-year gap unfilled while filling 1-year
  prx_df <- tibble::tribble(
    ~polity_code,    ~year, ~value,   ~proxy,
    "ESP-1800-2025", 2015L, 100,      10,
    "ESP-1800-2025", 2016L, NA_real_, 12,
    "ESP-1800-2025", 2017L, 140,      14,
    "ESP-1800-2025", 2018L, NA_real_, 16,
    "ESP-1800-2025", 2019L, NA_real_, 18,
    "ESP-1800-2025", 2020L, 200,      20
  )
  c_prx <- whep::impute_series(
    prx_df,
    value,
    methods = "proxy_growth",
    options = list(
      proxy_col = "proxy",
      proxy_options = list(max_gap = 1, max_gap_linear = 0)
    )
  )
  testthat::expect_equal(
    c_prx$value[c_prx$year == 2016L],
    120,
    tolerance = 1e-12
  )
  testthat::expect_true(all(is.na(c_prx$value[
    c_prx$year %in% c(2018L, 2019L)
  ])))

  # carry_forward_min toggles weak_obs on a 3-year flat run; donor_method & rel
  cf_df <- tibble::tribble(
    ~polity_code,    ~year, ~value,   ~flag, ~sd_obs,
    "ESP-1800-2025", 2018L, 100,      "A",   0.04,
    "ESP-1800-2025", 2019L, 100,      "A",   0.04,
    "ESP-1800-2025", 2020L, 100,      "A",   0.04,
    "ESP-1800-2025", 2021L, NA_real_, NA,    NA_real_,
    "PRT-1800-2025", 2021L, 80,       "A",   0.02,
    "ITA-1947-2025", 2021L, 100,      "B",   0.20,
    "GRC-1947-2025", 2021L, 140,      "B",   0.20
  )
  rel_tbl <- tibble::tribble(
    ~flag, ~obs_sd_log,
    "A",   0.02,
    "B",   0.20
  )
  c_cf2 <- whep::impute_series(
    cf_df,
    value,
    methods = "donor_share",
    options = list(
      flag_col = "flag",
      reliability = rel_tbl,
      carry_forward_min = 2L,
      donor_method = "median",
      donor_options = list(min_donors = 3L)
    )
  )
  c_cf5 <- whep::impute_series(
    cf_df,
    value,
    methods = "donor_share",
    options = list(
      obs_sd_col = "sd_obs",
      carry_forward_min = 5L,
      donor_method = "inverse_variance",
      donor_options = list(min_donors = 3L)
    )
  )
  esp_cf2 <- c_cf2[c_cf2$polity_code == "ESP-1800-2025", ]
  esp_cf5 <- c_cf5[c_cf5$polity_code == "ESP-1800-2025", ]
  testthat::expect_true(any(esp_cf2$weak_obs))
  testthat::expect_false(any(esp_cf5$weak_obs))
  testthat::expect_equal(
    esp_cf2$value[esp_cf2$year == 2021L],
    100,
    tolerance = 1e-12
  )
  # inverse_variance weights PRT (sd=0.02) heavily -> value pulled near 80
  testthat::expect_lt(esp_cf5$value[esp_cf5$year == 2021L], 85)

  # kalman_llt: constant anchors (sd=0), < 3 positive anchors, published_zero
  kl_df <- tibble::tribble(
    ~polity_code,    ~year, ~value,
    "ESP-1800-2025", 2016L, 50,
    "ESP-1800-2025", 2017L, 50,
    "ESP-1800-2025", 2018L, NA_real_,
    "ESP-1800-2025", 2019L, 50,
    "ESP-1800-2025", 2020L, NA_real_,
    "PRT-1800-2025", 2016L, 0,
    "PRT-1800-2025", 2017L, 20,
    "PRT-1800-2025", 2018L, NA_real_,
    "PRT-1800-2025", 2019L, 30
  )
  c_kl <- whep::impute_series(
    kl_df,
    value,
    methods = "kalman_llt",
    include_uncertainty = TRUE
  )
  esp_kl <- c_kl[c_kl$polity_code == "ESP-1800-2025", ]
  testthat::expect_equal(
    esp_kl$value[esp_kl$year %in% c(2018L, 2020L)],
    c(50, 50),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    esp_kl$value_sd_log[esp_kl$year %in% c(2018L, 2020L)],
    c(0, 0),
    tolerance = 1e-12
  )
  prt_kl <- c_kl[c_kl$polity_code == "PRT-1800-2025", ]
  testthat::expect_equal(prt_kl$value[prt_kl$year == 2016L], 0)
  testthat::expect_true(is.na(prt_kl$value[prt_kl$year == 2018L]))
  testthat::expect_identical(
    prt_kl$imputation_status[prt_kl$year == 2018L],
    "unfilled"
  )

  # 1-row all-NA panel and all-NA proxy_growth fast exit
  one_na <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    year = 2020L,
    value = NA_real_,
    proxy = 10,
    grp = "g1"
  )
  c_one <- whep::impute_series(
    one_na,
    value,
    methods = c(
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
    ),
    include_uncertainty = TRUE,
    options = list(proxy_col = "proxy", peer_by = "grp")
  )
  testthat::expect_identical(nrow(c_one), 12L)
  testthat::expect_true(all(is.na(c_one$value)))
  testthat::expect_identical(
    c_one$imputation_status[c_one$candidate == "leave_open"],
    "left_open"
  )
  testthat::expect_true(all(
    c_one$imputation_status[c_one$candidate != "leave_open"] == "unfilled"
  ))
})

testthat::test_that("impute_series merges custom structural_zeros registry and not_applicable", {
  panel <- tibble::tribble(
    ~polity_code,    ~item_cbs_code, ~year, ~value,
    "ESP-1800-2025", "100",          2018L, 50,
    "ESP-1800-2025", "100",          2019L, NA_real_,
    "ESP-1800-2025", "100",          2020L, NA_real_,
    "ESP-1800-2025", "100",          2021L, 110,
    "ESP-1800-2025", "200",          2018L, 0,
    "ESP-1800-2025", "200",          2019L, NA_real_,
    "ESP-1800-2025", "200",          2020L, 40
  )

  # Registry omitting element column, with an unrelated item_code_type and an
  # unrecognized decision row (both safely ignored)
  sz_custom <- tibble::tribble(
    ~polity_code,    ~item_code_type, ~item_code, ~start_year, ~end_year, ~decision,
    "ESP-1800-2025", "item_cbs_code", "100",      2019L,       2019L,     "structural_zero",
    "*",             "item_cbs_code", "100",      2020L,       2020L,     "not_applicable",
    "ESP-1800-2025", "missing_type",  "100",      2018L,       2021L,     "structural_zero",
    "ESP-1800-2025", "item_cbs_code", "200",      2019L,       2019L,     "ignored_status"
  )
  na_extra <- tibble::tribble(
    ~polity_code,    ~item_cbs_code, ~year,
    "ESP-1800-2025", "200",          2019L
  )

  cands <- whep::impute_series(
    panel,
    value,
    methods = c("linear", "monotone_cubic"),
    options = list(
      .by = "item_cbs_code",
      structural_zeros = sz_custom,
      not_applicable = na_extra
    )
  )
  lin <- cands[cands$candidate == "linear", ]
  i100 <- lin[lin$item_cbs_code == "100", ]
  i200 <- lin[lin$item_cbs_code == "200", ]

  testthat::expect_identical(
    i100$cell_status,
    c("observed", "structural_zero", "not_applicable", "observed")
  )
  testthat::expect_equal(i100$value[c(1L, 2L, 4L)], c(50, 0, 110))
  testthat::expect_true(is.na(i100$value[[3L]]))
  testthat::expect_identical(
    i200$cell_status,
    c("published_zero", "not_applicable", "observed")
  )
  testthat::expect_equal(i200$value[[1L]], 0)
  testthat::expect_true(is.na(i200$value[[2L]]))

  # 0-row structural_zeros registry is a clean no-op
  c_empty_reg <- whep::impute_series(
    panel,
    value,
    methods = "linear",
    options = list(
      .by = "item_cbs_code",
      structural_zeros = sz_custom[0L, ]
    )
  )
  i100_e <- c_empty_reg[c_empty_reg$item_cbs_code == "100", ]
  testthat::expect_equal(i100_e$value, c(50, 70, 90, 110), tolerance = 1e-12)
})

testthat::test_that("select_headline tree handles zero-missing, fallback, open-fallback, minimal cols", {
  # Zero missing cells: observed, published_zero, structural_zero, not_applicable
  no_miss <- tibble::tribble(
    ~polity_code, ~year, ~candidate, ~value, ~cell_status,      ~gap_position, ~distance, ~gap_length,
    "A",          2000L, "c1",       42,     "observed",        "observed",    0L,        0L,
    "A",          2001L, "c1",       99,     "published_zero",  "observed",    0L,        0L,
    "A",          2002L, "c1",       99,     "structural_zero", "observed",    0L,        0L,
    "A",          2003L, "c1",       99,     "not_applicable",  "observed",    0L,        0L
  )
  hl_nm <- whep::select_headline(no_miss, value, strategy = "tree")
  testthat::expect_equal(hl_nm$value[1:3], c(42, 0, 0))
  testthat::expect_true(is.na(hl_nm$value[[4L]]))
  testthat::expect_true(all(is.na(hl_nm$selected_candidate)))
  testthat::expect_identical(hl_nm$headline_node, no_miss$cell_status)

  # Missing cells testing unmatched rule fallbacks, open-fallback, empty prio,
  # min_distance/max_distance bounds, and omitted optional columns
  cands <- tibble::tribble(
    ~polity_code, ~year, ~candidate,   ~value,   ~cell_status, ~gap_position, ~distance, ~gap_length,
    "A",          2001L, "c1",         55,       "missing",    "unmatched",   1L,        1L,
    "A",          2002L, "leave_open", NA_real_, "missing",    "unmatched",   1L,        1L,
    "A",          2003L, "c1",         NA_real_, "missing",    "unmatched",   1L,        1L,
    "A",          2004L, "c1",         NA_real_, "missing",    "interior",    3L,        2L,
    "A",          2004L, "leave_open", NA_real_, "missing",    "interior",    3L,        2L,
    "A",          2005L, "c2",         77,       "missing",    "forward",     2L,        NA_integer_,
    "A",          2006L, "c1",         88,       "missing",    "backward",    1L,        NA_integer_,
    "A",          2006L, "leave_open", NA_real_, "missing",    "backward",    1L,        NA_integer_
  )
  rules <- tibble::tribble(
    ~node_id,   ~gap_position, ~max_gap_length, ~min_distance, ~max_distance, ~priority_methods,
    "int_mid",  "interior",    5,               2,             4,             "c1",
    "fwd_none", "forward",     Inf,             0,             Inf,           ""
  )

  hl <- whep::select_headline(
    cands,
    value,
    strategy = "tree",
    include_uncertainty = TRUE,
    options = list(rules = rules)
  )
  testthat::expect_identical(hl$headline_node[[1L]], "fallback_other")
  testthat::expect_equal(hl$value[[1L]], 55)
  testthat::expect_identical(hl$headline_node[[2L]], "fallback_open")
  testthat::expect_identical(hl$imputation_status[[2L]], "left_open")
  testthat::expect_identical(hl$headline_node[[3L]], "fallback_unfilled")
  testthat::expect_identical(hl$imputation_status[[3L]], "unfilled")
  testthat::expect_identical(hl$headline_node[[4L]], "int_mid_open")
  testthat::expect_identical(hl$selected_candidate[[4L]], "leave_open")
  testthat::expect_identical(hl$headline_node[[5L]], "fwd_none_other")
  testthat::expect_equal(hl$value[[5L]], 77)

  # max_horizon = 0 routes distance >= 1 backward/forward to beyond_horizon
  hl_h0 <- whep::select_headline(
    cands[cands$year == 2006L, ],
    value,
    strategy = "tree",
    options = list(max_horizon = 0)
  )
  testthat::expect_identical(hl_h0$headline_node, "beyond_horizon")
  testthat::expect_identical(hl_h0$selected_candidate, "leave_open")

  # data.table input is never mutated in place
  dt_c <- data.table::as.data.table(cands)
  snap_c <- serialize(dt_c, NULL)
  hl_dt <- whep::select_headline(dt_c, value, strategy = "tree")
  testthat::expect_identical(serialize(dt_c, NULL), snap_c)
  testthat::expect_s3_class(hl_dt, "tbl_df")
})

testthat::test_that("select_headline stacking enforces weight invariants, score_metric, and edges", {
  # Multi-cell candidate table covering k = 3, k = 2, k = 1, k = 0 (open and
  # unfilled), agreement, zero-mean linear, mixed sign, sd = 0, and NA gap_pos
  cands <- tibble::tribble(
    ~polity_code, ~year, ~candidate,   ~value,   ~cell_status, ~gap_position, ~distance, ~gap_length, ~value_sd_log,
    "P",          2001L, "c1",         100,      "missing",    "interior",    1L,        2L,          0.10,
    "P",          2001L, "c2",         200,      "missing",    "interior",    1L,        2L,          0.20,
    "P",          2001L, "c3",         400,      "missing",    "interior",    1L,        2L,          0.30,
    "P",          2002L, "c1",         50,       "missing",    "forward",     2L,        NA_integer_, 0.10,
    "P",          2002L, "c2",         50,       "missing",    "forward",     2L,        NA_integer_, 0.20,
    "P",          2003L, "c1",         -10,      "missing",    "backward",    2L,        NA_integer_, 0.10,
    "P",          2003L, "c2",         10,       "missing",    "backward",    2L,        NA_integer_, 0.10,
    "P",          2004L, "c1",         100,      "missing",    NA_character_, 1L,        1L,          0,
    "P",          2004L, "c2",         400,      "missing",    NA_character_, 1L,        1L,          0.20,
    "P",          2005L, "leave_open", NA_real_, "missing",    "forward",     1L,        NA_integer_, NA_real_,
    "P",          2006L, "c1",         NA_real_, "missing",    "forward",     1L,        NA_integer_, NA_real_
  )

  # score_metric = "auto" picks weight > mse > aic; weight scale invariance
  sc_multi <- tibble::tribble(
    ~candidate, ~weight, ~mse,  ~aic,
    "c1",       2,       0.01,  20,
    "c2",       1,       0.04,  10,
    "c3",       5,       0.09,  30
  )
  hl_w1 <- whep::select_headline(
    cands,
    value,
    strategy = "stacking",
    include_uncertainty = TRUE,
    options = list(scores = sc_multi, score_metric = "auto")
  )
  sc_scaled <- dplyr::mutate(sc_multi, weight = .data$weight * 17.5)
  hl_w2 <- whep::select_headline(
    cands,
    value,
    strategy = "stacking",
    include_uncertainty = TRUE,
    options = list(scores = sc_scaled, score_metric = "weight")
  )
  testthat::expect_equal(hl_w1, hl_w2, tolerance = 1e-14)

  # k = 3 cell: labels ordered by descending weight (c3=5/8, c1=2/8, c2=1/8)
  r1 <- hl_w1[hl_w1$year == 2001L, ]
  testthat::expect_identical(r1$headline_node, "stacking_weights")
  testthat::expect_identical(r1$selected_candidate, "c3+c1+c2")
  exp_v1 <- exp((5 / 8) * log(400) + (2 / 8) * log(100) + (1 / 8) * log(200))
  testthat::expect_equal(r1$value, exp_v1, tolerance = 1e-12)
  testthat::expect_gt(r1$value, 100)
  testthat::expect_lt(r1$value, 400)

  # Equal-value invariant: identical 50s yield exact 50 and zero between-var
  r2 <- hl_w1[hl_w1$year == 2002L, ]
  testthat::expect_equal(r2$value, 50, tolerance = 1e-12)
  testthat::expect_equal(
    r2$value_sd_log,
    sqrt((2 / 3) * 0.10^2 + (1 / 3) * 0.20^2),
    tolerance = 1e-12
  )

  # Non-positive cell auto-switches to linear; mean ~ 0 -> value_sd_log = NA
  r3 <- hl_w1[hl_w1$year == 2003L, ]
  testthat::expect_equal(
    r3$value,
    (2 / 3) * (-10) + (1 / 3) * 10,
    tolerance = 1e-12
  )
  testthat::expect_true(is.finite(r3$value_sd_log))

  # Zero-mean linear cell produces NA_real_ relative SD
  eq_zero <- cands[cands$year == 2003L, ]
  hl_z0 <- whep::select_headline(
    eq_zero,
    value,
    strategy = "stacking",
    include_uncertainty = TRUE,
    options = list(stacking_scale = "linear")
  )
  testthat::expect_equal(hl_z0$value, 0, tolerance = 1e-12)
  testthat::expect_true(is.na(hl_z0$value_sd_log))

  # n_keep == 0 with leave_open vs without leave_open
  r5 <- hl_w1[hl_w1$year == 2005L, ]
  r6 <- hl_w1[hl_w1$year == 2006L, ]
  testthat::expect_identical(r5$headline_node, "stacking_open")
  testthat::expect_identical(r5$imputation_status, "left_open")
  testthat::expect_identical(r6$headline_node, "stacking_unfilled")
  testthat::expect_identical(r6$imputation_status, "unfilled")

  # Explicit score_metric = "mse" and "aic" override weight column
  hl_mse <- whep::select_headline(
    cands[cands$year == 2001L, ],
    value,
    strategy = "stacking",
    options = list(scores = sc_multi, score_metric = "mse")
  )
  hl_aic <- whep::select_headline(
    cands[cands$year == 2001L, ],
    value,
    strategy = "stacking",
    options = list(scores = sc_multi, score_metric = "aic")
  )
  testthat::expect_identical(hl_mse$headline_node, "stacking_inv_mse")
  testthat::expect_identical(hl_mse$selected_candidate, "c1+c2+c3")
  testthat::expect_identical(hl_aic$headline_node, "stacking_aic")
  testthat::expect_identical(hl_aic$selected_candidate, "c2+c1+c3")

  # gap_position scores: exact match, "*" wildcard, and fallback for NA gap_pos
  sc_gp <- tibble::tribble(
    ~candidate, ~gap_position, ~weight,
    "c1",       "interior",    9,
    "c2",       "interior",    1,
    "c1",       "*",           1,
    "c2",       "*",           3
  )
  hl_gp <- whep::select_headline(
    cands[cands$year %in% c(2001L, 2002L, 2004L) & cands$candidate != "c3", ],
    value,
    strategy = "stacking",
    options = list(scores = sc_gp)
  )
  testthat::expect_identical(hl_gp$selected_candidate[[1L]], "c1+c2")
  testthat::expect_identical(hl_gp$selected_candidate[[2L]], "c2+c1")
  # NA gap_position uses mean across rows: c1 mean = 5, c2 mean = 2 -> c1+c2
  testthat::expect_identical(hl_gp$selected_candidate[[3L]], "c1+c2")

  # Empty whep_panel_benchmark & sd = 0 both fall back cleanly to stacking_equal
  empty_bench <- structure(
    list(
      cell_errors = tibble::tibble(
        method = character(0),
        gap_position = character(0),
        abs_log_err = numeric(0)
      )
    ),
    class = "whep_panel_benchmark"
  )
  hl_fb <- whep::select_headline(
    cands[cands$year == 2004L, ],
    value,
    strategy = "stacking",
    include_uncertainty = TRUE,
    options = list(scores = empty_bench)
  )
  testthat::expect_identical(hl_fb$headline_node, "stacking_equal")
  testthat::expect_equal(hl_fb$value, 200, tolerance = 1e-12)

  # exclude_candidates removes c3 and reduces 3-candidate cell to c1+c2
  hl_ex <- whep::select_headline(
    cands[cands$year == 2001L, ],
    value,
    strategy = "stacking",
    options = list(
      scores = sc_multi,
      exclude_candidates = c("leave_open", "c3")
    )
  )
  testthat::expect_identical(hl_ex$selected_candidate, "c1+c2")

  # exclude_candidates = NULL keeps all finite candidates
  hl_null_ex <- whep::select_headline(
    cands[cands$year == 2001L, ],
    value,
    strategy = "stacking",
    options = list(scores = sc_multi, exclude_candidates = NULL)
  )
  testthat::expect_identical(hl_null_ex$selected_candidate, "c3+c1+c2")
})

testthat::test_that("impute_series and select_headline carry restricted provenance", {
  base_tbl <- tibble::tribble(
    ~polity_code,    ~item,   ~year, ~value,
    "ESP-1800-2025", "wheat", 2018L, 100,
    "ESP-1800-2025", "wheat", 2019L, NA_real_,
    "ESP-1800-2025", "wheat", 2020L, 120
  )
  pub_cands <- whep::impute_series(
    base_tbl,
    value,
    methods = c("ssm_local", "interp_log"),
    options = list(.by = "item")
  )
  testthat::expect_false(inherits(pub_cands, "whep_restricted_tbl"))
  testthat::expect_identical(whep::whep_data_access(pub_cands), "unknown")

  rest_tbl <- whep::whep_carry_access(
    dplyr::mutate(base_tbl, data_access = "restricted")
  ) |>
    dplyr::select(-dplyr::all_of("data_access"))

  r_cands <- whep::impute_series(
    rest_tbl,
    value,
    methods = c("ssm_local", "interp_log"),
    options = list(.by = "item")
  )
  r_cands_empty <- whep::impute_series(
    rest_tbl[0L, ],
    value,
    methods = c("ssm_local", "interp_log"),
    options = list(.by = "item")
  )
  testthat::expect_s3_class(r_cands, "whep_restricted_tbl")
  testthat::expect_identical(whep::whep_data_access(r_cands), "restricted")
  testthat::expect_identical(attr(r_cands, "whep_series_by"), "item")
  testthat::expect_s3_class(r_cands_empty, "whep_restricted_tbl")
  testthat::expect_identical(
    whep::whep_data_access(r_cands_empty),
    "restricted"
  )

  # Restricted candidates propagate through tree, stacking, and 0-row outputs
  for (strat in c("tree", "stacking")) {
    hl_r <- whep::select_headline(r_cands, value, strategy = strat)
    hl_re <- whep::select_headline(r_cands_empty, value, strategy = strat)
    testthat::expect_s3_class(hl_r, "whep_restricted_tbl")
    testthat::expect_identical(whep::whep_data_access(hl_r), "restricted")
    testthat::expect_s3_class(hl_re, "whep_restricted_tbl")
    testthat::expect_identical(whep::whep_data_access(hl_re), "restricted")
  }

  # Public candidates + restricted scores tibble propagates restricted access
  sc_rest <- whep::whep_carry_access(
    tibble::tribble(
      ~candidate,   ~mse, ~data_access,
      "ssm_local",  0.01, "restricted",
      "interp_log", 0.04, "restricted"
    )
  ) |>
    dplyr::select(-dplyr::all_of("data_access"))
  hl_sc <- whep::select_headline(
    pub_cands,
    value,
    strategy = "stacking",
    options = list(scores = sc_rest)
  )
  hl_sc_empty <- whep::select_headline(
    pub_cands[0L, ],
    value,
    strategy = "stacking",
    options = list(scores = sc_rest)
  )
  testthat::expect_s3_class(hl_sc, "whep_restricted_tbl")
  testthat::expect_identical(whep::whep_data_access(hl_sc), "restricted")
  testthat::expect_s3_class(hl_sc_empty, "whep_restricted_tbl")
  testthat::expect_identical(whep::whep_data_access(hl_sc_empty), "restricted")

  # Public candidates + restricted benchmark_panel_model() propagates access
  yrs_b <- 2001:2012
  t_b <- seq_along(yrs_b) - 1L
  b_rest <- whep::whep_carry_access(
    tibble::tibble(
      polity_code = rep(
        c("ESP-1800-2025", "PRT-1800-2025"),
        each = length(yrs_b)
      ),
      year = rep(yrs_b, times = 2L),
      value = c(100 * exp(0.03 * t_b), 80 * exp(0.02 * t_b)),
      data_access = "restricted"
    )
  ) |>
    dplyr::select(-dplyr::all_of("data_access"))
  bench_r <- whep::benchmark_panel_model(
    b_rest,
    value,
    .by = "polity_code",
    methods = c("ssm_local", "interp_log"),
    options = list(scenarios = "short_interior", seed = 11L)
  )
  hl_br <- whep::select_headline(
    pub_cands,
    value,
    strategy = "stacking",
    options = list(scores = bench_r)
  )
  testthat::expect_identical(whep::whep_data_access(hl_br), "restricted")
})

testthat::test_that("impute_series and select_headline reject remaining invalid inputs", {
  panel <- tibble::tribble(
    ~polity_code,    ~year, ~value,   ~proxy,
    "ESP-1800-2025", 2019L, 100,      10,
    "ESP-1800-2025", 2020L, NA_real_, 12
  )

  # impute_series argument & option guards
  testthat::expect_error(whep::impute_series("bad", value), "data frame")
  testthat::expect_error(whep::impute_series(panel, NULL), "column name")
  testthat::expect_error(
    whep::impute_series(panel, value, include_uncertainty = NA),
    "TRUE"
  )
  testthat::expect_error(
    whep::impute_series(panel, value, methods = character(0)),
    "non-empty"
  )
  testthat::expect_error(
    whep::impute_series(panel, value, options = "bad"),
    "named list"
  )
  testthat::expect_error(
    whep::impute_series(panel, value, options = list(1L)),
    "named"
  )
  testthat::expect_error(
    whep::impute_series(panel, value, options = list(level = 1)),
    "\\(0, 1\\)"
  )
  testthat::expect_error(
    whep::impute_series(panel, value, options = list(carry_forward_min = 1L)),
    ">= 2"
  )
  testthat::expect_error(
    whep::impute_series(panel, value, options = list(donor_options = "bad")),
    "named list"
  )
  testthat::expect_error(
    whep::impute_series(panel, value, options = list(panel_options = "bad")),
    "named list"
  )
  testthat::expect_error(
    whep::impute_series(panel, value, options = list(linear_options = "bad")),
    "named list"
  )
  testthat::expect_error(
    whep::impute_series(panel, value, options = list(proxy_options = "bad")),
    "named list"
  )
  testthat::expect_error(
    whep::impute_series(
      panel,
      value,
      methods = "linear",
      options = list(linear_options = list(bogus = TRUE))
    ),
    "Unknown"
  )
  testthat::expect_error(
    whep::impute_series(
      panel,
      value,
      methods = "proxy_growth",
      options = list(proxy_col = "proxy", proxy_options = list(bogus = 1))
    ),
    "Unknown"
  )
  testthat::expect_error(
    whep::impute_series(panel, value, options = list(.by = c(""))),
    "character"
  )
  testthat::expect_error(
    whep::impute_series(
      dplyr::mutate(panel, value = c("a", "b")),
      value,
      methods = "linear"
    ),
    "numeric"
  )
  testthat::expect_error(
    whep::impute_series(
      dplyr::mutate(panel, value = c(Inf, 1)),
      value,
      methods = "linear"
    ),
    "Inf or NaN"
  )
  testthat::expect_error(
    whep::impute_series(
      dplyr::mutate(panel, polity_code = c(1L, 1L)),
      value,
      methods = "linear"
    ),
    "character"
  )
  testthat::expect_error(
    whep::impute_series(
      dplyr::mutate(panel, year = c(2019.5, 2020)),
      value,
      methods = "linear"
    ),
    "integer-valued"
  )

  # select_headline argument, rules, and scores guards
  cands <- whep::impute_series(
    panel,
    value,
    methods = c("linear", "leave_open")
  )
  testthat::expect_error(whep::select_headline("bad", value), "data frame")
  testthat::expect_error(
    whep::select_headline(dplyr::select(cands, -"gap_length"), value),
    "not found"
  )
  testthat::expect_error(
    whep::select_headline(dplyr::bind_rows(cands, cands[1L, ]), value),
    "Duplicate"
  )
  testthat::expect_error(
    whep::select_headline(cands, value, include_uncertainty = 1L),
    "TRUE"
  )
  testthat::expect_error(
    whep::select_headline(cands, value, options = list(short_gap_max = 0L)),
    "integer >= 1"
  )
  testthat::expect_error(
    whep::select_headline(cands, value, options = list(max_horizon = -1)),
    "non-negative"
  )
  testthat::expect_error(
    whep::select_headline(cands, value, options = list(exclude_candidates = 1)),
    "character"
  )
  testthat::expect_error(
    whep::select_headline(
      cands,
      value,
      strategy = "tree",
      options = list(
        rules = tibble::tibble(
          node_id = character(0),
          gap_position = character(0),
          max_gap_length = numeric(0),
          min_distance = numeric(0),
          max_distance = numeric(0),
          priority_methods = character(0)
        )
      )
    ),
    "at least one"
  )
  testthat::expect_error(
    whep::select_headline(
      cands,
      value,
      strategy = "stacking",
      options = list(scores = "bad")
    ),
    "candidate"
  )
  testthat::expect_error(
    whep::select_headline(
      cands,
      value,
      strategy = "stacking",
      options = list(scores = tibble::tibble(candidate = "linear"))
    ),
    "weight"
  )
  testthat::expect_error(
    whep::select_headline(
      cands,
      value,
      strategy = "stacking",
      options = list(
        scores = tibble::tibble(candidate = "linear", mse = 0.1),
        score_metric = "aic"
      )
    ),
    "not found"
  )
  testthat::expect_error(
    whep::select_headline(
      cands,
      value,
      strategy = "stacking",
      options = list(
        scores = tibble::tibble(candidate = "linear", weight = 0)
      )
    ),
    "> 0"
  )
})

testthat::test_that("select_headline stacking handles empty-string and NA gap_position safely", {
  cands_empty <- tibble::tribble(
    ~polity_code,    ~year, ~candidate, ~value, ~cell_status, ~gap_position, ~distance, ~gap_length,
    "ESP-1800-2025", 2020L, "linear",   10,     "missing",    "",            1L,        1L,
    "ESP-1800-2025", 2020L, "spline",   20,     "missing",    "",            1L,        1L,
    "ESP-1800-2025", 2021L, "linear",   10,     "missing",    "interior",    1L,        1L,
    "ESP-1800-2025", 2021L, "spline",   20,     "missing",    "interior",    1L,        1L
  )

  # 1. Empty gap_position with no "" or "*" row in scores falls back to mean
  sc_no_star <- tibble::tribble(
    ~candidate, ~gap_position, ~weight,
    "linear",   "interior",    0.8,
    "spline",   "interior",    0.2,
    "linear",   "forward",     0.6,
    "spline",   "forward",     0.4
  )
  res_fb <- whep::select_headline(
    cands_empty,
    value,
    strategy = "stacking",
    include_uncertainty = TRUE,
    options = list(scores = sc_no_star)
  )
  row_empty_fb <- res_fb |> dplyr::filter(.data$year == 2020L)
  row_int_fb <- res_fb |> dplyr::filter(.data$year == 2021L)
  testthat::expect_equal(
    row_empty_fb$value,
    exp(0.7 * log(10) + 0.3 * log(20)),
    tolerance = 1e-12
  )
  testthat::expect_equal(row_empty_fb$headline_node, "stacking_weights")
  testthat::expect_equal(row_empty_fb$imputation_status, "imputed")
  testthat::expect_equal(
    row_int_fb$value,
    exp(0.8 * log(10) + 0.2 * log(20)),
    tolerance = 1e-12
  )

  # 2. Empty gap_position uses "*" wildcard when provided
  sc_star <- tibble::tribble(
    ~candidate, ~gap_position, ~weight,
    "linear",   "interior",    0.8,
    "spline",   "interior",    0.2,
    "linear",   "*",           0.25,
    "spline",   "*",           0.75
  )
  res_star <- whep::select_headline(
    cands_empty,
    value,
    strategy = "stacking",
    options = list(scores = sc_star)
  )
  row_empty_star <- res_star |> dplyr::filter(.data$year == 2020L)
  testthat::expect_equal(
    row_empty_star$value,
    exp(0.25 * log(10) + 0.75 * log(20)),
    tolerance = 1e-12
  )

  # 3. Explicit "" row in scores matches empty gap_position without affecting others
  sc_exact_empty <- tibble::tribble(
    ~candidate, ~gap_position, ~weight,
    "linear",   "interior",    0.8,
    "spline",   "interior",    0.2,
    "linear",   "",            0.1,
    "spline",   "",            0.9
  )
  res_exact <- whep::select_headline(
    cands_empty,
    value,
    strategy = "stacking",
    options = list(scores = sc_exact_empty)
  )
  row_empty_ex <- res_exact |> dplyr::filter(.data$year == 2020L)
  row_int_ex <- res_exact |> dplyr::filter(.data$year == 2021L)
  testthat::expect_equal(
    row_empty_ex$value,
    exp(0.1 * log(10) + 0.9 * log(20)),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    row_int_ex$value,
    exp(0.8 * log(10) + 0.2 * log(20)),
    tolerance = 1e-12
  )

  # 4. NA gap_position rows in scores must not break wildcard/fallback lookup
  sc_with_na <- tibble::tribble(
    ~candidate, ~gap_position, ~weight,
    "linear",   NA_character_, 0.9,
    "spline",   NA_character_, 0.1,
    "linear",   "*",           0.4,
    "spline",   "*",           0.6
  )
  res_na_sc <- whep::select_headline(
    cands_empty,
    value,
    strategy = "stacking",
    options = list(scores = sc_with_na)
  )
  row_int_na <- res_na_sc |> dplyr::filter(.data$year == 2021L)
  testthat::expect_equal(
    row_int_na$value,
    exp(0.4 * log(10) + 0.6 * log(20)),
    tolerance = 1e-12
  )
})

testthat::test_that("select_headline stacking propagates NA when any candidate lacks valid sd", {
  # Partial missing SD with close candidate estimates: previously wvar_l stayed
  # 0 and emitted sqrt(bvar_l) ~ 0.005 even though c1 had sd = 0.50 and c2 had
  # unknown sd = NA (#1773).
  cands_na_sd <- tibble::tribble(
    ~polity_code,    ~year, ~candidate, ~value, ~cell_status, ~gap_position, ~distance, ~gap_length, ~value_sd_log,
    "ESP-1800-2025", 2020L, "c1",       100,    "missing",    "interior",    1L,        2L,          0.50,
    "ESP-1800-2025", 2020L, "c2",       101,    "missing",    "interior",    1L,        2L,          NA_real_,
    "ESP-1800-2025", 2021L, "c1",       100,    "missing",    "interior",    1L,        2L,          NA_real_,
    "ESP-1800-2025", 2021L, "c2",       120,    "missing",    "interior",    1L,        2L,          NA_real_,
    "ESP-1800-2025", 2022L, "c1",       100,    "missing",    "interior",    1L,        2L,          -0.10,
    "ESP-1800-2025", 2022L, "c2",       120,    "missing",    "interior",    1L,        2L,          0.20,
    "ESP-1800-2025", 2023L, "c1",       100,    "missing",    "interior",    1L,        2L,          0.10,
    "ESP-1800-2025", 2023L, "c2",       120,    "missing",    "interior",    1L,        2L,          0.20
  )
  sc_eq <- tibble::tribble(
    ~candidate, ~weight,
    "c1",       0.5,
    "c2",       0.5
  )
  hl <- whep::select_headline(
    cands_na_sd,
    value,
    strategy = "stacking",
    include_uncertainty = TRUE,
    options = list(scores = sc_eq, stacking_scale = "log")
  )

  # Point estimates remain intact for all years
  testthat::expect_true(all(is.finite(hl$value)))
  testthat::expect_equal(
    hl$value[hl$year == 2020L],
    exp(0.5 * log(100) + 0.5 * log(101)),
    tolerance = 1e-12
  )

  # Partial NA, all NA, and negative SD must propagate NA instead of wvar_l = 0
  for (yr in c(2020L, 2021L, 2022L)) {
    row <- hl[hl$year == yr, ]
    testthat::expect_true(is.na(row$value_sd_log))
    testthat::expect_true(is.na(row$value_lower))
    testthat::expect_true(is.na(row$value_upper))
  }

  # Control: all finite non-negative SDs still produce exact total SD and CIs
  r_ok <- hl[hl$year == 2023L, ]
  mu_ok <- 0.5 * log(100) + 0.5 * log(120)
  exp_sd <- sqrt(
    0.5 *
      0.10^2 +
      0.5 * 0.20^2 +
      0.5 * (log(100) - mu_ok)^2 +
      0.5 * (log(120) - mu_ok)^2
  )
  testthat::expect_equal(r_ok$value_sd_log, exp_sd, tolerance = 1e-12)
  testthat::expect_true(is.finite(r_ok$value_lower))
  testthat::expect_true(is.finite(r_ok$value_upper))
})
