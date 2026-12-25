# Offline tests for J13 aggregate flag rules and headline policy diagnostics

.imp_test_hostile_orders <- function(df) {
  n <- nrow(df)
  scramble <- c(seq(2L, n, by = 2L), seq(1L, n, by = 2L))
  list(
    as_given = df,
    reversed = df[rev(seq_len(n)), ],
    scrambled = df[scramble, ]
  )
}

# compute_aggregate_flags() ----------------------------------------------------

testthat::test_that("compute_aggregate_flags implements all three J13 rules", {
  tbl <- tibble::tribble(
    ~region, ~year, ~value, ~flag,
    # Group G1 with 100 pct official (including blank "" and Official)
    "G1",    2020L, 100,    "A",
    "G1",    2020L, 50,     "",
    "G1",    2020L, 50,     "Official",
    # Group G2 with 80 pct official/semi-official and 20 pct imputed
    "G2",    2020L, 60,     "A",
    "G2",    2020L, 20,     "X",
    "G2",    2020L, 20,     "I",
    # Group G3 with 50 pct official and 50 pct estimated
    "G3",    2020L, 50,     "A",
    "G3",    2020L, 50,     "E",
    # Group G4 with 100 pct non-official (E and carry_forward)
    "G4",    2020L, 90,     "E",
    "G4",    2020L, 10,     "carry_forward",
    # Group G5 with tiny positive estimated share below 0.05 pct
    "G5",    2020L, 9999,   "A",
    "G5",    2020L, 1,      "E"
  )

  res_est <- compute_aggregate_flags(
    tbl,
    group_cols = c("region", "year"),
    rule = "estimated_share"
  )
  res_wk <- compute_aggregate_flags(
    tbl,
    group_cols = c("region", "year"),
    rule = "weakest_flag"
  )
  res_fao <- compute_aggregate_flags(
    tbl,
    group_cols = c("region", "year"),
    rule = "fao_two_thirds"
  )

  # Shared invariants across all three rules
  for (res in list(res_est, res_wk, res_fao)) {
    testthat::expect_s3_class(res, "tbl_df")
    testthat::expect_equal(nrow(res), 5L)
    testthat::expect_equal(
      res$official_share + res$estimated_share,
      rep(1, 5L),
      tolerance = 1e-14
    )
    testthat::expect_equal(res$n_components, c(3L, 3L, 2L, 2L, 2L))
    testthat::expect_equal(res$aggregate_value, c(200, 100, 100, 100, 10000))
  }
  testthat::expect_equal(res_est$official_share, res_wk$official_share)
  testthat::expect_equal(res_est$official_share, res_fao$official_share)
  testthat::expect_equal(
    res_est$official_share,
    c(1.0, 0.8, 0.5, 0.0, 0.9999),
    tolerance = 1e-12
  )

  # Rule-specific aggregate flags and flag_rule stamps
  testthat::expect_equal(res_est$flag_rule, rep("estimated_share", 5L))
  testthat::expect_equal(
    res_est$aggregate_flag,
    c("A", "E(20.0%)", "E(50.0%)", "E(100.0%)", "E(<0.1%)")
  )

  testthat::expect_equal(res_wk$flag_rule, rep("weakest_flag", 5L))
  testthat::expect_equal(
    res_wk$aggregate_flag,
    c("A", "I", "E", "carry_forward", "E")
  )

  testthat::expect_equal(res_fao$flag_rule, rep("fao_two_thirds", 5L))
  testthat::expect_equal(
    res_fao$aggregate_flag,
    c("A", "A", "E", "E", "A")
  )

  # Strict official_flags excluding semi-official "X" flips G2 (60% < 2/3)
  res_strict <- compute_aggregate_flags(
    tbl,
    group_cols = c("region", "year"),
    rule = "fao_two_thirds",
    official_flags = c("A", "Official", "")
  )
  g2_strict <- res_strict[res_strict$region == "G2", ]
  testthat::expect_equal(g2_strict$official_share, 0.6, tolerance = 1e-12)
  testthat::expect_equal(g2_strict$aggregate_flag, "E")

  if (requireNamespace("pointblank", quietly = TRUE)) {
    pointblank::expect_col_exists(res_est, "aggregate_flag")
    pointblank::expect_col_exists(res_est, "official_share")
    pointblank::expect_col_exists(res_est, "estimated_share")
    pointblank::expect_col_exists(res_est, "n_components")
    pointblank::expect_col_exists(res_est, "flag_rule")
    pointblank::expect_col_vals_in_set(res_fao, "aggregate_flag", c("A", "E"))
  }
})

testthat::test_that("compute_aggregate_flags excludes zero and NA components", {
  tbl <- tibble::tribble(
    ~region, ~year, ~value,   ~flag,
    # Active A only; zero I/carry_forward and NA unknown flag must be ignored
    "R1",    2020L, 120,      "A",
    "R1",    2020L, 0,        "I",
    "R1",    2020L, 0,        "carry_forward",
    "R1",    2020L, NA_real_, "UNMAPPED_ZERO_NA",
    "R1",    2020L, 0,        "UNMAPPED_ZERO",
    # All-zero group: 0 contributing components, aggregate_value == 0, NA flag
    "R2",    2020L, 0,        "A",
    "R2",    2020L, 0,        "E",
    # All-NA group: 0 contributing components, aggregate_value == NA, NA flag
    "R3",    2020L, NA_real_, "A",
    "R3",    2020L, NA_real_, "I"
  )

  # Zero/NA rows with unmapped flags must NOT emit unknown-flag warnings
  for (r in c("estimated_share", "weakest_flag", "fao_two_thirds")) {
    res <- testthat::expect_no_warning(
      compute_aggregate_flags(tbl, c("region", "year"), rule = r)
    )
    r1 <- res[res$region == "R1", ]
    r2 <- res[res$region == "R2", ]
    r3 <- res[res$region == "R3", ]

    testthat::expect_equal(r1$n_components, 1L)
    testthat::expect_equal(r1$aggregate_value, 120)
    testthat::expect_equal(r1$aggregate_flag, "A")
    testthat::expect_equal(r1$official_share, 1)
    testthat::expect_equal(r1$estimated_share, 0)

    testthat::expect_equal(r2$n_components, 0L)
    testthat::expect_equal(r2$aggregate_value, 0)
    testthat::expect_true(is.na(r2$aggregate_flag))
    testthat::expect_true(is.na(r2$official_share))
    testthat::expect_true(is.na(r2$estimated_share))

    testthat::expect_equal(r3$n_components, 0L)
    testthat::expect_true(is.na(r3$aggregate_value))
    testthat::expect_true(is.na(r3$aggregate_flag))
    testthat::expect_true(is.na(r3$official_share))
    testthat::expect_true(is.na(r3$estimated_share))
  }
})

testthat::test_that("compute_aggregate_flags honours exact 2/3 FAO boundary", {
  tbl <- tibble::tribble(
    ~grp,       ~value,      ~flag,
    # Exact 2/3 (integer weights)
    "exact_int", 200,        "A",
    "exact_int", 100,        "E",
    # Exact 2/3 via decimal sums prone to IEEE-754 ULP drift
    "exact_dec", 0.2,        "A",
    "exact_dec", 0.4,        "A",
    "exact_dec", 0.3,        "I",
    # Just below 2/3 by 1e-6
    "below",     2 / 3 - 1e-6, "A",
    "below",     1 / 3 + 1e-6, "E",
    # Just above 2/3 by 1e-6
    "above",     2 / 3 + 1e-6, "A",
    "above",     1 / 3 - 1e-6, "E"
  )

  res <- compute_aggregate_flags(
    tbl,
    group_cols = "grp",
    rule = "fao_two_thirds",
    threshold = 2 / 3
  )
  flags <- stats::setNames(res$aggregate_flag, res$grp)
  testthat::expect_equal(flags[["exact_int"]], "A")
  testthat::expect_equal(flags[["exact_dec"]], "A")
  testthat::expect_equal(flags[["below"]], "E")
  testthat::expect_equal(flags[["above"]], "A")

  # Custom threshold = 0.80 flips exact 2/3 to "E"
  res_80 <- compute_aggregate_flags(
    tbl,
    group_cols = "grp",
    rule = "fao_two_thirds",
    threshold = 0.80
  )
  testthat::expect_true(all(res_80$aggregate_flag == "E"))
})

testthat::test_that("compute_aggregate_flags handles unknown flags and ties", {
  # Unknown string flag and NA flag on active rows warn and act conservatively
  unk_tbl <- tibble::tribble(
    ~grp, ~value, ~flag,
    "U1", 200,    "A",
    "U1", 100,    "Z_CUSTOM",
    "U2", 100,    "A",
    "U2", 100,    NA_character_,
    "U3", 100,    "A",
    "U3", 50,     "M"
  )

  box <- new.env(parent = emptyenv())
  testthat::expect_warning(
    box$res_wk <- compute_aggregate_flags(
      unk_tbl,
      "grp",
      rule = "weakest_flag"
    ),
    class = "whep_unknown_flag_warning"
  )
  wk_map <- stats::setNames(box$res_wk$aggregate_flag, box$res_wk$grp)
  testthat::expect_equal(wk_map[["U1"]], "Z_CUSTOM")
  testthat::expect_equal(wk_map[["U2"]], "unknown")
  testthat::expect_equal(wk_map[["U3"]], "M")

  testthat::expect_warning(
    box$res_fao <- compute_aggregate_flags(
      unk_tbl,
      "grp",
      rule = "fao_two_thirds"
    ),
    class = "whep_unknown_flag_warning"
  )
  fao_map <- stats::setNames(box$res_fao$aggregate_flag, box$res_fao$grp)
  # U1 has 200/300 = 2/3 official -> "A"; U2 has 100/200 = 0.5 -> "E"
  testthat::expect_equal(fao_map[["U1"]], "A")
  testthat::expect_equal(fao_map[["U2"]], "E")

  # Equal-SD tie breaking in weakest_flag is mass-then-registry ordered and
  # strictly invariant to hostile input row permutations
  tie_tbl <- tibble::tribble(
    ~grp, ~value, ~flag,
    # E (0.15) vs F (0.15): F has strictly larger mass (80 vs 20) -> F wins
    "T1", 20,     "E",
    "T1", 80,     "F",
    # E (0.15) vs F (0.15): equal mass (50 vs 50) -> registry order puts E first
    "T2", 50,     "F",
    "T2", 50,     "E",
    # Signed components (+100 A, -100 E) use abs(value) weights (50/50)
    "S1", 100,    "A",
    "S1", -100,   "E"
  )

  orders <- .imp_test_hostile_orders(tie_tbl)
  ord_res <- purrr::map(
    orders,
    function(df) compute_aggregate_flags(df, "grp", rule = "weakest_flag")
  )
  testthat::expect_equal(ord_res$as_given, ord_res$reversed)
  testthat::expect_equal(ord_res$as_given, ord_res$scrambled)

  t_map <- stats::setNames(
    ord_res$as_given$aggregate_flag,
    ord_res$as_given$grp
  )
  testthat::expect_equal(t_map[["T1"]], "F")
  testthat::expect_equal(t_map[["T2"]], "E")
  s1 <- ord_res$as_given[ord_res$as_given$grp == "S1", ]
  testthat::expect_equal(s1$aggregate_value, 0)
  testthat::expect_equal(s1$official_share, 0.5)
  testthat::expect_equal(s1$estimated_share, 0.5)
  testthat::expect_equal(s1$aggregate_flag, "E")

  # Custom official_flags recognises a custom code without warning in share rules
  custom_tbl <- tibble::tribble(
    ~grp, ~value, ~flag,
    "C1", 80,     "C_OFF",
    "C1", 20,     "E"
  )
  res_custom_fao <- testthat::expect_no_warning(
    compute_aggregate_flags(
      custom_tbl,
      "grp",
      rule = "fao_two_thirds",
      official_flags = c("A", "C_OFF")
    )
  )
  testthat::expect_equal(res_custom_fao$aggregate_flag, "A")
  testthat::expect_equal(res_custom_fao$official_share, 0.8, tolerance = 1e-12)

  # Custom reliability table overrides default ranking
  custom_rel <- tibble::tribble(
    ~flag, ~obs_sd_log, ~tier,
    "E",   0.05,        "official",
    "A",   0.30,        "imputed"
  )
  res_custom_rel <- compute_aggregate_flags(
    tibble::tribble(~grp, ~value, ~flag, "R", 50, "A", "R", 50, "E"),
    "grp",
    rule = "weakest_flag",
    reliability = custom_rel
  )
  testthat::expect_equal(res_custom_rel$aggregate_flag, "A")
})

testthat::test_that("compute_aggregate_flags handles types, empty, dt, errors", {
  # Quoted column names, factor flag column, data.table immutability
  df <- tibble::tribble(
    ~grp, ~qty, ~obs_flag,
    "A",  100,  "A",
    "A",  50,   "E"
  )
  df$obs_flag <- factor(df$obs_flag, levels = c("A", "E"))

  dt <- data.table::as.data.table(df)
  dt_snap <- data.table::copy(dt)
  res_dt <- compute_aggregate_flags(
    dt,
    group_cols = "grp",
    value_col = "qty",
    flag_col = "obs_flag",
    rule = "fao_two_thirds"
  )
  testthat::expect_equal(dt, dt_snap)
  testthat::expect_s3_class(res_dt, "tbl_df")
  testthat::expect_equal(res_dt$aggregate_flag, "A")

  # Empty table returns typed zero-row tibble
  emp <- compute_aggregate_flags(
    df[0L, ],
    group_cols = "grp",
    value_col = qty,
    flag_col = obs_flag
  )
  testthat::expect_equal(nrow(emp), 0L)
  testthat::expect_true(all(
    c(
      "grp",
      "aggregate_value",
      "aggregate_flag",
      "official_share",
      "estimated_share",
      "n_components",
      "flag_rule"
    ) %in%
      names(emp)
  ))

  # Error branches
  testthat::expect_error(compute_aggregate_flags("not_df", "grp"))
  testthat::expect_error(compute_aggregate_flags(
    df,
    character(0),
    qty,
    obs_flag
  ))
  testthat::expect_error(compute_aggregate_flags(df, NULL, qty, obs_flag))
  testthat::expect_error(compute_aggregate_flags(
    df,
    c("grp", "grp"),
    qty,
    obs_flag
  ))
  testthat::expect_error(compute_aggregate_flags(df, "qty", qty, obs_flag))
  testthat::expect_error(compute_aggregate_flags(
    df,
    "missing_col",
    qty,
    obs_flag
  ))
  testthat::expect_error(compute_aggregate_flags(
    df,
    "grp",
    qty,
    obs_flag,
    rule = "bogus"
  ))
  testthat::expect_error(compute_aggregate_flags(
    df,
    "grp",
    qty,
    obs_flag,
    threshold = 0
  ))
  testthat::expect_error(compute_aggregate_flags(
    df,
    "grp",
    qty,
    obs_flag,
    threshold = 1.1
  ))
  testthat::expect_error(compute_aggregate_flags(
    df,
    "grp",
    qty,
    obs_flag,
    official_flags = character(0)
  ))
  testthat::expect_error(compute_aggregate_flags(
    df,
    "grp",
    qty,
    obs_flag,
    official_flags = NA_character_
  ))

  bad_val <- tibble::tibble(grp = "A", value = Inf, flag = "A")
  testthat::expect_error(compute_aggregate_flags(bad_val, "grp"))

  bad_type <- tibble::tibble(grp = "A", value = "ten", flag = "A")
  testthat::expect_error(compute_aggregate_flags(bad_type, "grp"))

  bad_flg <- tibble::tibble(grp = "A", value = 10, flag = 1L)
  testthat::expect_error(compute_aggregate_flags(bad_flg, "grp"))

  bad_rel <- tibble::tibble(
    flag = c("A", "A"),
    obs_sd_log = c(0.03, 0.05),
    tier = c("official", "official")
  )
  testthat::expect_error(compute_aggregate_flags(
    df,
    "grp",
    qty,
    obs_flag,
    reliability = bad_rel
  ))

  neg_rel <- tibble::tibble(flag = "A", obs_sd_log = -0.1, tier = "official")
  testthat::expect_error(compute_aggregate_flags(
    df,
    "grp",
    qty,
    obs_flag,
    reliability = neg_rel
  ))
})

# diagnose_headline_policy() ---------------------------------------------------

testthat::test_that("diagnose_headline_policy compares 2x2 grid without truth", {
  yrs <- 2005L:2020L
  t_idx <- seq_along(yrs) - 1L
  panel <- tibble::tibble(
    polity_code = rep(c("ESP-1800-2025", "PRT-1800-2025"), each = length(yrs)),
    year = rep(yrs, times = 2L),
    value = c(
      # ESP: 6-year backward gap (2005-2010), 2-year interior gap (2015-2016)
      c(
        rep(NA_real_, 6L),
        100 * exp(0.06 * t_idx[7:10]),
        NA_real_,
        NA_real_,
        100 * exp(0.06 * t_idx[13:16])
      ),
      # PRT: 4-year backward gap (2005-2008)
      c(rep(NA_real_, 4L), 50 * exp(0.04 * t_idx[5:16]))
    )
  )

  # Deliberately omit "leave_open" from candidates to verify synthesis works
  cands <- impute_series(
    panel,
    value,
    methods = c("ssm_local", "kalman_llt", "linear"),
    include_uncertainty = TRUE
  )

  diag <- diagnose_headline_policy(
    cands,
    value,
    max_horizon = 3L
  )

  testthat::expect_s3_class(diag, "whep_headline_policy_diag")
  testthat::expect_named(
    diag,
    c("summary", "pairwise", "flag_shifts", "headlines")
  )

  sm <- diag$summary
  testthat::expect_equal(nrow(sm), 4L)
  testthat::expect_equal(
    sm$policy,
    c(
      "tree__flag",
      "tree__leave_open",
      "stacking__flag",
      "stacking__leave_open"
    )
  )
  # Lean schema without truth omits truth-evaluation columns
  testthat::expect_false(any(
    c("n_truth_eval", "med_ale", "rmse", "rms_log_err", "coverage") %in%
      names(sm)
  ))

  # Exact missing and beyond-cap counts:
  # ESP: 6 backward (3 with dist > 3) + 2 interior = 8 missing, 3 beyond
  # PRT: 4 backward (1 with dist > 3) = 4 missing, 1 beyond
  # Total: 12 missing, 4 beyond cap
  testthat::expect_true(all(sm$n_cells == 32L))
  testthat::expect_true(all(sm$n_missing_cells == 12L))
  testthat::expect_true(all(sm$n_beyond_cap == 4L))

  flag_rows <- sm[sm$beyond_cap == "flag", ]
  lo_rows <- sm[sm$beyond_cap == "leave_open", ]
  testthat::expect_true(all(flag_rows$n_na == 0L))
  testthat::expect_true(all(flag_rows$na_rate == 0))
  testthat::expect_true(all(lo_rows$n_na == 4L))
  testthat::expect_equal(lo_rows$na_rate, c(4 / 12, 4 / 12), tolerance = 1e-12)

  # Dropping far-horizon extrapolations narrows mean log interval width
  t_flag <- sm[sm$policy == "tree__flag", ]
  t_lo <- sm[sm$policy == "tree__leave_open", ]
  testthat::expect_lt(t_lo$mean_width_log, t_flag$mean_width_log)

  # Baseline policy has 0 divergence and 0 flag shifts; stacking diverges > 0
  testthat::expect_equal(t_flag$med_rel_divergence, 0)
  testthat::expect_equal(t_flag$max_rel_divergence, 0)
  testthat::expect_equal(t_flag$flag_shift_rate, 0)
  testthat::expect_gt(
    sm$max_rel_divergence[sm$policy == "stacking__flag"],
    0
  )
  # leave_open shifts exactly the 4 beyond-cap cells out of 12 missing cells
  testthat::expect_equal(t_lo$flag_shift_rate, 4 / 12, tolerance = 1e-12)

  # Pairwise table covers all choose(4, 2) = 6 unordered pairs
  testthat::expect_equal(nrow(diag$pairwise), 6L)
  p_tree_bcap <- diag$pairwise[
    diag$pairwise$policy_a == "tree__flag" &
      diag$pairwise$policy_b == "tree__leave_open",
  ]
  testthat::expect_equal(p_tree_bcap$n_overlap, 8L)
  testthat::expect_equal(p_tree_bcap$n_only_a_na, 0L)
  testthat::expect_equal(p_tree_bcap$n_only_b_na, 4L)
  testthat::expect_equal(p_tree_bcap$n_status_shifts, 4L)

  # Policy 8 invariant: observed values untouched across every headline
  obs_ref <- dplyr::arrange(panel, .data$polity_code, .data$year)
  obs_mask <- is.finite(obs_ref$value)
  for (pol in names(diag$headlines)) {
    hl <- diag$headlines[[pol]]
    testthat::expect_equal(
      hl$value[obs_mask],
      obs_ref$value[obs_mask],
      tolerance = 1e-14
    )
    testthat::expect_true(all(hl$imputation_status[obs_mask] == "observed"))
  }

  # flag_shifts shares sum to 1 within each policy
  for (pol in unique(diag$flag_shifts$policy)) {
    sub <- diag$flag_shifts[diag$flag_shifts$policy == pol, ]
    testthat::expect_equal(sum(sub$n_cells), 32L)
    testthat::expect_equal(sum(sub$share), 1, tolerance = 1e-14)
  }
})

testthat::test_that("diagnose_headline_policy computes exact truth metrics", {
  # Hand-built candidate table with exact closed-form point & CI expectations
  cands <- tibble::tribble(
    ~polity_code,    ~year, ~value,   ~candidate,  ~method_imputed, ~cell_status, ~gap_position, ~distance, ~gap_length, ~value_sd_log,
    "ESP-1800-2025", 2018L, 100,      "ssm_local", "observed",      "observed",   "observed",    0L,        NA_integer_, 0.03,
    "ESP-1800-2025", 2018L, 100,      "linear",    "observed",      "observed",   "observed",    0L,        NA_integer_, 0.03,
    # Within-cap missing cell (dist = 1 <= 1): ssm_local=100, linear=144
    "ESP-1800-2025", 2019L, 100,      "ssm_local", "ssm_local",     "missing",    "forward",     1L,        2L,          0.10,
    "ESP-1800-2025", 2019L, 144,      "linear",    "linear",        "missing",    "forward",     1L,        2L,          0.10,
    # Beyond-cap missing cell (dist = 2 > 1): ssm_local=200, linear=200
    "ESP-1800-2025", 2020L, 200,      "ssm_local", "ssm_local",     "missing",    "forward",     2L,        2L,          0.20,
    "ESP-1800-2025", 2020L, 200,      "linear",    "linear",        "missing",    "forward",     2L,        2L,          0.20
  )

  # Truth with column named "truth"
  # 2019 truth = 110 (inside 90% CI for 100 with sd=0.10: [84.8, 117.9])
  # 2020 truth = 350 (outside 90% CI for 200 with sd=0.20: [143.9, 277.9])
  truth_tbl <- tibble::tribble(
    ~polity_code,    ~year, ~truth,
    "ESP-1800-2025", 2018L, 100,
    "ESP-1800-2025", 2019L, 110,
    "ESP-1800-2025", 2020L, 350
  )

  diag <- diagnose_headline_policy(
    cands,
    value,
    options = list(max_horizon = 1L, level = 0.90),
    truth = truth_tbl
  )
  sm <- diag$summary

  # tree__flag evaluates both missing cells: est = (100, 200), truth = (110, 350)
  tf <- sm[sm$policy == "tree__flag", ]
  exp_ale_tf <- stats::median(abs(c(log(100 / 110), log(200 / 350))))
  exp_rmse_tf <- sqrt(mean(c((100 - 110)^2, (200 - 350)^2)))
  exp_rle_tf <- sqrt(mean(c(log(100 / 110)^2, log(200 / 350)^2)))
  testthat::expect_equal(tf$n_truth_eval, 2L)
  testthat::expect_equal(tf$med_ale, exp_ale_tf, tolerance = 1e-12)
  testthat::expect_equal(tf$rmse, exp_rmse_tf, tolerance = 1e-12)
  testthat::expect_equal(tf$rms_log_err, exp_rle_tf, tolerance = 1e-12)
  testthat::expect_equal(tf$coverage, 0.5, tolerance = 1e-12)

  # tree__leave_open evaluates only 2019 (within cap): est = 100, truth = 110
  tlo <- sm[sm$policy == "tree__leave_open", ]
  testthat::expect_equal(tlo$n_truth_eval, 1L)
  testthat::expect_equal(tlo$med_ale, abs(log(100 / 110)), tolerance = 1e-12)
  testthat::expect_equal(tlo$rmse, 10, tolerance = 1e-12)
  testthat::expect_equal(tlo$coverage, 1.0, tolerance = 1e-12)

  # stacking__leave_open combines equal-SD (0.10 vs 0.10) on log scale:
  # geometric mean sqrt(100 * 144) = 120
  slo <- sm[sm$policy == "stacking__leave_open", ]
  testthat::expect_equal(slo$n_truth_eval, 1L)
  testthat::expect_equal(slo$med_ale, abs(log(120 / 110)), tolerance = 1e-12)
  testthat::expect_equal(slo$rmse, 10, tolerance = 1e-12)
  testthat::expect_equal(slo$coverage, 1.0, tolerance = 1e-12)

  # Truth table using value column name (or custom truth_col) yields same result
  truth_same <- dplyr::rename(truth_tbl, value = "truth")
  diag_same <- diagnose_headline_policy(
    cands,
    value,
    max_horizon = 1L,
    truth = truth_same
  )
  testthat::expect_equal(diag_same$summary, diag$summary)

  # Explicit MSE scores + custom baseline_policy shift stacking weights cleanly
  mse_scores <- tibble::tribble(
    ~candidate,  ~mse,
    "ssm_local", 0.01,
    "linear",    0.09
  )
  diag_sc <- diagnose_headline_policy(
    cands,
    value,
    options = list(
      max_horizon = 1L,
      scores = mse_scores,
      baseline_policy = "stacking__flag"
    ),
    truth = truth_tbl
  )
  sf_row <- diag_sc$summary[diag_sc$summary$policy == "stacking__flag", ]
  testthat::expect_equal(sf_row$med_rel_divergence, 0)
  testthat::expect_equal(sf_row$max_rel_divergence, 0)
  testthat::expect_equal(sf_row$flag_shift_rate, 0)
  exp_2019_wt <- exp(0.9 * log(100) + 0.1 * log(144))
  testthat::expect_equal(
    diag_sc$headlines$stacking__flag$value[
      diag_sc$headlines$stacking__flag$year == 2019L
    ],
    exp_2019_wt,
    tolerance = 1e-12
  )
})

testthat::test_that("diagnose_headline_policy handles edge cases, order, errors", {
  yrs <- 2015L:2020L
  panel <- tibble::tibble(
    polity_code = rep("ESP-1800-2025", length(yrs)),
    item_code = rep("wheat", length(yrs)),
    year = yrs,
    value = c(NA_real_, NA_real_, 100, NA_real_, 121, 133)
  )
  cands <- impute_series(
    panel,
    value,
    methods = c("ssm_local", "linear", "leave_open"),
    include_uncertainty = TRUE,
    options = list(.by = "item_code")
  )

  # Order invariance across hostile row orders and data.table immutability
  orders <- .imp_test_hostile_orders(cands)
  d_list <- purrr::map(
    orders,
    function(df) {
      diagnose_headline_policy(
        df,
        value,
        .by = "item_code",
        max_horizon = 1L
      )
    }
  )
  testthat::expect_equal(d_list$as_given$summary, d_list$reversed$summary)
  testthat::expect_equal(d_list$as_given$summary, d_list$scrambled$summary)
  testthat::expect_equal(d_list$as_given$pairwise, d_list$reversed$pairwise)

  dt_c <- data.table::as.data.table(cands)
  dt_snap <- data.table::copy(dt_c)
  d_dt <- diagnose_headline_policy(
    dt_c,
    value,
    .by = "item_code",
    max_horizon = 1L
  )
  testthat::expect_equal(dt_c, dt_snap)
  testthat::expect_equal(d_dt$summary, d_list$as_given$summary)

  # Upstream beyond_cap from impute_whep_panel() recognized across tree+stacking
  cands_up <- impute_series(
    panel,
    value,
    methods = c("ssm_local", "linear"),
    include_uncertainty = TRUE,
    options = list(
      .by = "item_code",
      panel_options = list(max_distance = 1L, beyond_cap = "flag")
    )
  )
  d_up <- diagnose_headline_policy(cands_up, value, .by = "item_code")
  testthat::expect_true(all(d_up$summary$n_beyond_cap == 1L))
  testthat::expect_equal(
    d_up$summary$n_na[d_up$summary$beyond_cap == "leave_open"],
    c(1L, 1L)
  )

  # max_interior_gap cap applies to interior gaps too
  d_int <- diagnose_headline_policy(
    cands,
    value,
    .by = "item_code",
    max_interior_gap = 0L
  )
  testthat::expect_true(all(d_int$summary$n_beyond_cap == 1L))

  # Single policy produces 0-row pairwise table cleanly
  d_one <- diagnose_headline_policy(
    cands,
    value,
    .by = "item_code",
    strategies = "tree",
    beyond_cap = "flag"
  )
  testthat::expect_equal(nrow(d_one$summary), 1L)
  testthat::expect_equal(nrow(d_one$pairwise), 0L)

  # Empty candidates returns valid zero-cell diagnostic
  d_emp <- diagnose_headline_policy(
    cands[0L, ],
    value,
    .by = "item_code",
    truth = panel[0L, ]
  )
  testthat::expect_equal(nrow(d_emp$summary), 4L)
  testthat::expect_true(all(d_emp$summary$n_cells == 0L))
  testthat::expect_true(all(d_emp$summary$n_truth_eval == 0L))
  testthat::expect_equal(nrow(d_emp$flag_shifts), 0L)

  # All-observed panel and leave_open-only candidates produce finite/NA cleanly
  full_panel <- panel
  full_panel$value <- c(80, 90, 100, 110, 121, 133)
  cands_obs <- impute_series(
    full_panel,
    value,
    methods = c("ssm_local", "linear"),
    options = list(.by = "item_code")
  )
  d_obs <- diagnose_headline_policy(cands_obs, value, .by = "item_code")
  testthat::expect_true(all(d_obs$summary$n_missing_cells == 0L))
  testthat::expect_true(all(is.na(d_obs$summary$na_rate)))
  testthat::expect_true(all(d_obs$summary$overall_na_rate == 0))

  cands_lo_only <- impute_series(
    panel,
    value,
    methods = "leave_open",
    options = list(.by = "item_code")
  )
  d_lo_only <- diagnose_headline_policy(
    cands_lo_only,
    value,
    .by = "item_code"
  )
  testthat::expect_true(all(d_lo_only$summary$na_rate == 1))
  testthat::expect_true(all(is.na(d_lo_only$summary$max_rel_divergence)))

  # Error branches
  testthat::expect_error(diagnose_headline_policy("not_df"))
  testthat::expect_error(diagnose_headline_policy(cands[, 1:2], value))
  testthat::expect_error(
    diagnose_headline_policy(cands, value, .by = "item_code", bogus_arg = 1)
  )
  testthat::expect_error(
    diagnose_headline_policy(cands, value, .by = "item_code", 123)
  )
  testthat::expect_error(
    diagnose_headline_policy(
      cands,
      value,
      options = list(.by = "item_code", bogus = 1)
    )
  )
  testthat::expect_error(
    diagnose_headline_policy(
      cands,
      value,
      .by = "item_code",
      strategies = "bogus"
    )
  )
  testthat::expect_error(
    diagnose_headline_policy(
      cands,
      value,
      .by = "item_code",
      beyond_cap = "bogus"
    )
  )
  testthat::expect_error(
    diagnose_headline_policy(
      cands,
      value,
      .by = "item_code",
      max_horizon = -1
    )
  )
  testthat::expect_error(
    diagnose_headline_policy(
      cands,
      value,
      .by = "item_code",
      baseline_policy = "nonexistent__flag"
    )
  )
  testthat::expect_error(
    diagnose_headline_policy(
      cands,
      value,
      .by = "item_code",
      truth = "not_df"
    )
  )
  testthat::expect_error(
    diagnose_headline_policy(
      cands,
      value,
      .by = "item_code",
      truth = dplyr::bind_rows(full_panel, full_panel[1L, ])
    )
  )
  bad_truth <- full_panel
  bad_truth$value[1L] <- Inf
  testthat::expect_error(
    diagnose_headline_policy(
      cands,
      value,
      .by = "item_code",
      truth = bad_truth
    )
  )

  # Existing select_headline() defaults remain strictly unchanged (Policy 18)
  formals_hl <- formals(select_headline)
  testthat::expect_identical(
    eval(formals_hl$strategy),
    c("tree", "stacking")
  )
  testthat::expect_false(isTRUE(formals_hl$include_uncertainty))
})

testthat::test_that("imputation_policy preserves restricted provenance without selfref", {
  tbl <- tibble::tribble(
    ~region, ~year, ~value, ~flag,
    "EU",    2020L, 100,    "A",
    "EU",    2020L, 50,     "E",
    "US",    2020L, 200,    "I"
  )
  r_tbl <- whep::whep_carry_access(
    dplyr::mutate(tbl, data_access = "restricted")
  ) |>
    dplyr::select(-"data_access")

  for (r in c("estimated_share", "weakest_flag", "fao_two_thirds")) {
    out <- compute_aggregate_flags(r_tbl, c("region", "year"), rule = r)
    testthat::expect_s3_class(out, "whep_restricted_tbl")
    testthat::expect_identical(whep::whep_data_access(out), "restricted")
    testthat::expect_null(attr(out, ".internal.selfref"))
  }

  out_emp <- compute_aggregate_flags(r_tbl[0L, ], c("region", "year"))
  testthat::expect_s3_class(out_emp, "whep_restricted_tbl")
  testthat::expect_identical(whep::whep_data_access(out_emp), "restricted")
  testthat::expect_null(attr(out_emp, ".internal.selfref"))

  out_pub <- compute_aggregate_flags(tbl, c("region", "year"))
  testthat::expect_identical(whep::whep_data_access(out_pub), "unknown")
  testthat::expect_null(attr(out_pub, ".internal.selfref"))

  # data.table caller immutability & output isolation after setorderv()
  dt_in <- data.table::data.table(
    region = c("US", "EU", "EU"),
    year = c(2021L, 2020L, 2020L),
    value = c(200, 100, 50),
    flag = c("I", "A", "E")
  )
  snap_dt <- serialize(dt_in, NULL)
  conv <- whep:::.imp_as_tibble(dt_in)
  agg_dt <- compute_aggregate_flags(dt_in, c("region", "year"))
  testthat::expect_identical(serialize(dt_in, NULL), snap_dt)
  snap_conv <- serialize(conv, NULL)
  snap_agg <- serialize(agg_dt, NULL)
  data.table::setorderv(dt_in, "year")
  testthat::expect_identical(serialize(conv, NULL), snap_conv)
  testthat::expect_identical(serialize(agg_dt, NULL), snap_agg)
})

testthat::test_that("compute_aggregate_flags weakest_flag tier ladder & ties", {
  # Full severity ordering: NA > unmapped > M > carry_forward > I > E > X > A
  ladder <- tibble::tribble(
    ~grp, ~value, ~flag,
    "L1", 50,     "A",
    "L1", 50,     "X",
    "L2", 50,     "X",
    "L2", 50,     "E",
    "L3", 50,     "E",
    "L3", 50,     "I",
    "L4", 50,     "I",
    "L4", 50,     "carry_forward",
    "L5", 50,     "carry_forward",
    "L5", 50,     "M",
    "L6", 50,     "M",
    "L6", 50,     "Z_UNMAPPED",
    "L7", 50,     "Z_UNMAPPED",
    "L7", 50,     NA_character_
  )

  box <- new.env(parent = emptyenv())
  testthat::expect_warning(
    box$res <- compute_aggregate_flags(ladder, "grp", rule = "weakest_flag"),
    class = "whep_unknown_flag_warning"
  )
  got <- stats::setNames(box$res$aggregate_flag, box$res$grp)
  testthat::expect_identical(
    unname(got[paste0("L", seq_len(7L))]),
    c("X", "E", "I", "carry_forward", "M", "Z_UNMAPPED", "unknown")
  )

  # Equal obs_sd_log breaks ties by tier severity BEFORE component mass
  tier_rel <- tibble::tribble(
    ~flag, ~obs_sd_log, ~tier,
    "O1",  0.03,        "official",
    "E1",  0.20,        "estimated",
    "I1",  0.20,        "imputed"
  )
  tier_tbl <- tibble::tribble(
    ~grp, ~value, ~flag,
    "T",  900,    "E1",
    "T",  10,     "I1"
  )
  res_tier <- compute_aggregate_flags(
    tier_tbl,
    "grp",
    rule = "weakest_flag",
    reliability = tier_rel
  )
  testthat::expect_identical(res_tier$aggregate_flag, "I1")

  # Equal-mass unmapped flags break ties deterministically by label order
  unmap_tbl <- tibble::tribble(
    ~grp, ~value, ~flag,
    "U",  50,     "Z_BETA",
    "U",  50,     "Z_ALPHA"
  )
  orders <- .imp_test_hostile_orders(unmap_tbl)
  unmap_out <- purrr::map(orders, function(df) {
    res_box <- new.env(parent = emptyenv())
    testthat::expect_warning(
      res_box$val <- compute_aggregate_flags(df, "grp", rule = "weakest_flag"),
      class = "whep_unknown_flag_warning"
    )
    res_box$val
  })
  testthat::expect_identical(unmap_out$as_given$aggregate_flag, "Z_ALPHA")
  testthat::expect_identical(unmap_out$as_given, unmap_out$reversed)
  testthat::expect_identical(unmap_out$as_given, unmap_out$scrambled)
})

testthat::test_that("compute_aggregate_flags boundaries, edge types & errors", {
  # Exact estimated_share formatting threshold: <0.0005 vs ==0.0005 vs 1.0
  fmt_tbl <- tibble::tribble(
    ~grp,     ~value, ~flag,
    "zero",   100,    "A",
    "lt_005", 2000,   "A",
    "lt_005", 1,      "E",
    "eq_005", 1999,   "A",
    "eq_005", 1,      "E",
    "all_e",  50,     "E",
    "neg",    -30,    "A",
    "neg",    -70,    "I"
  )
  res_fmt <- compute_aggregate_flags(fmt_tbl, "grp", rule = "estimated_share")
  fmap <- stats::setNames(res_fmt$aggregate_flag, res_fmt$grp)
  testthat::expect_identical(fmap[["zero"]], "A")
  testthat::expect_identical(fmap[["lt_005"]], "E(<0.1%)")
  testthat::expect_identical(fmap[["eq_005"]], "E(0.1%)")
  testthat::expect_identical(fmap[["all_e"]], "E(100.0%)")
  testthat::expect_identical(fmap[["neg"]], "E(70.0%)")
  testthat::expect_true(all(
    res_fmt$official_share >= 0 & res_fmt$official_share <= 1
  ))
  testthat::expect_true(all(
    res_fmt$estimated_share >= 0 & res_fmt$estimated_share <= 1
  ))
  testthat::expect_equal(
    res_fmt$official_share + res_fmt$estimated_share,
    rep(1, nrow(res_fmt)),
    tolerance = 1e-14
  )

  # threshold = 1 requires 100% official share for "A"
  res_t1 <- compute_aggregate_flags(
    fmt_tbl,
    "grp",
    rule = "fao_two_thirds",
    threshold = 1
  )
  t1_map <- stats::setNames(res_t1$aggregate_flag, res_t1$grp)
  testthat::expect_identical(t1_map[["zero"]], "A")
  testthat::expect_identical(t1_map[["lt_005"]], "E")

  # Single-row input, grouped_df (non-empty and 0-row) always return ungrouped
  one_tbl <- dplyr::group_by(
    tibble::tibble(region = "EU", year = 2020L, value = 42, flag = "A"),
    region
  )
  res_one <- compute_aggregate_flags(one_tbl, c("region", "year"))
  testthat::expect_false(dplyr::is_grouped_df(res_one))
  testthat::expect_equal(nrow(res_one), 1L)
  testthat::expect_identical(res_one$aggregate_flag, "A")

  res_g0 <- compute_aggregate_flags(one_tbl[0L, ], c("region", "year"))
  testthat::expect_false(dplyr::is_grouped_df(res_g0))
  testthat::expect_equal(nrow(res_g0), 0L)

  # NA group keys stay distinct from literal string "NA"
  na_grp_tbl <- tibble::tribble(
    ~grp,          ~value, ~flag,
    "NA",          100,    "A",
    NA_character_, 50,     "E"
  )
  res_na_grp <- compute_aggregate_flags(na_grp_tbl, "grp")
  testthat::expect_equal(nrow(res_na_grp), 2L)
  testthat::expect_equal(sum(is.na(res_na_grp$grp)), 1L)
  testthat::expect_equal(
    res_na_grp$aggregate_value[!is.na(res_na_grp$grp)],
    100
  )
  testthat::expect_equal(res_na_grp$aggregate_value[is.na(res_na_grp$grp)], 50)

  # All-NA logical value and flag columns return 0-component group without error
  all_na_tbl <- tibble::tibble(g = c("A", "A"), v = c(NA, NA), f = c(NA, NA))
  res_all_na <- testthat::expect_no_warning(
    compute_aggregate_flags(all_na_tbl, "g", value_col = v, flag_col = f)
  )
  testthat::expect_equal(res_all_na$n_components, 0L)
  testthat::expect_true(is.na(res_all_na$aggregate_value))
  testthat::expect_true(is.na(res_all_na$aggregate_flag))

  # Custom reliability without tier column works when official_flags supplied
  rel_no_tier <- tibble::tibble(flag = c("A", "E"), obs_sd_log = c(0.03, 0.15))
  res_nt <- compute_aggregate_flags(
    tibble::tibble(g = c("x", "x"), value = c(10, 10), flag = c("A", "E")),
    "g",
    rule = "weakest_flag",
    official_flags = "A",
    reliability = rel_no_tier
  )
  testthat::expect_identical(res_nt$aggregate_flag, "E")

  # 0-row reliability with explicit official_flags works without crashing
  res_r0 <- compute_aggregate_flags(
    tibble::tibble(g = "x", value = 10, flag = "A"),
    "g",
    rule = "estimated_share",
    official_flags = "A",
    reliability = rel_no_tier[0L, ]
  )
  testthat::expect_identical(res_r0$aggregate_flag, "A")

  # Additional validation error branches
  ok_df <- tibble::tibble(grp = "A", value = 10, flag = "A")
  testthat::expect_error(
    compute_aggregate_flags(ok_df, "grp", value_col = NULL)
  )
  testthat::expect_error(
    compute_aggregate_flags(ok_df, "grp", flag_col = NULL)
  )
  testthat::expect_error(compute_aggregate_flags(ok_df, ""))
  testthat::expect_error(compute_aggregate_flags(ok_df, NA_character_))
  testthat::expect_error(compute_aggregate_flags(ok_df, "flag"))
  testthat::expect_error(compute_aggregate_flags(ok_df, "grp", threshold = NA))
  testthat::expect_error(compute_aggregate_flags(ok_df, "grp", threshold = Inf))
  testthat::expect_error(
    compute_aggregate_flags(ok_df, "grp", threshold = c(0.5, 0.6))
  )
  testthat::expect_error(
    compute_aggregate_flags(ok_df, "grp", threshold = "0.5")
  )
  testthat::expect_error(
    compute_aggregate_flags(
      tibble::tibble(grp = "A", value = NaN, flag = "A"),
      "grp"
    )
  )
  testthat::expect_error(
    compute_aggregate_flags(
      tibble::tibble(grp = "A", value = -Inf, flag = "A"),
      "grp"
    )
  )
  testthat::expect_error(
    compute_aggregate_flags(ok_df, "grp", reliability = "not_df")
  )
  testthat::expect_error(
    compute_aggregate_flags(
      ok_df,
      "grp",
      reliability = tibble::tibble(flag = "A")
    )
  )
  testthat::expect_error(
    compute_aggregate_flags(
      ok_df,
      "grp",
      reliability = tibble::tibble(flag = "A", obs_sd_log = 0.03)
    )
  )
  testthat::expect_error(
    compute_aggregate_flags(
      ok_df,
      "grp",
      reliability = tibble::tibble(
        flag = NA_character_,
        obs_sd_log = 0.03,
        tier = "official"
      )
    )
  )
  testthat::expect_error(
    compute_aggregate_flags(
      ok_df,
      "grp",
      reliability = tibble::tibble(
        flag = "A",
        obs_sd_log = 0,
        tier = "official"
      )
    )
  )
  testthat::expect_error(
    compute_aggregate_flags(
      ok_df,
      "grp",
      reliability = tibble::tibble(
        flag = "A",
        obs_sd_log = Inf,
        tier = "official"
      )
    )
  )
  testthat::expect_error(
    compute_aggregate_flags(
      ok_df,
      "grp",
      reliability = tibble::tibble(
        flag = "E",
        obs_sd_log = 0.15,
        tier = "estimated"
      )
    )
  )
})

testthat::test_that("diagnose_headline_policy invariants, edge cases & access", {
  # Custom column names (area, yr, qty) and candidates without uncertainty cols
  panel_alt <- tibble::tibble(
    area = rep("ESP-1800-2025", 7L),
    crop = rep("barley", 7L),
    yr = 2014L:2020L,
    qty = c(NA_real_, 80, NA_real_, 100, 110, NA_real_, NA_real_)
  )
  cands_nou <- impute_series(
    panel_alt,
    qty,
    polity_col = area,
    time_col = yr,
    methods = c("ssm_local", "linear"),
    include_uncertainty = FALSE,
    options = list(.by = "crop")
  )

  # Inherits attr(candidates, "whep_series_by") and works with string col args
  diag_nou <- diagnose_headline_policy(
    cands_nou,
    value_col = "qty",
    polity_col = "area",
    time_col = "yr",
    max_horizon = 0L
  )
  sm <- diag_nou$summary
  testthat::expect_equal(nrow(sm), 4L)
  # max_horizon = 0 marks all 3 edge missing cells (1 bwd + 2 fwd) beyond cap;
  # the 1 interior cell stays within cap
  testthat::expect_true(all(sm$n_missing_cells == 4L))
  testthat::expect_true(all(sm$n_beyond_cap == 3L))
  testthat::expect_true(all(sm$n_imputed + sm$n_na == sm$n_missing_cells))
  testthat::expect_true(all(sm$na_rate >= 0 & sm$na_rate <= 1))
  testthat::expect_true(all(sm$overall_na_rate >= 0 & sm$overall_na_rate <= 1))
  testthat::expect_true(all(sm$flag_shift_rate >= 0 & sm$flag_shift_rate <= 1))

  # Pairwise invariants across all choose(4, 2) = 6 pairs
  pw <- diag_nou$pairwise
  testthat::expect_equal(nrow(pw), 6L)
  testthat::expect_true(all(
    pw$n_overlap + pw$n_only_a_na + pw$n_only_b_na <= 4L
  ))
  testthat::expect_equal(pw$status_shift_rate, pw$n_status_shifts / 4L)
  fin_pw <- is.finite(pw$med_rel_divergence) & is.finite(pw$max_rel_divergence)
  testthat::expect_true(all(
    pw$med_rel_divergence[fin_pw] <= pw$max_rel_divergence[fin_pw] + 1e-12
  ))

  # Duplicate strategies / beyond_cap entries deduplicate cleanly
  diag_dup <- diagnose_headline_policy(
    cands_nou,
    qty,
    polity_col = area,
    time_col = yr,
    strategies = c("tree", "tree"),
    beyond_cap = c("flag", "flag")
  )
  testthat::expect_equal(nrow(diag_dup$summary), 1L)
  testthat::expect_equal(nrow(diag_dup$pairwise), 0L)

  # 0-row candidates built without uncertainty still succeeds cleanly
  diag_nou0 <- diagnose_headline_policy(
    cands_nou[0L, ],
    qty,
    polity_col = area,
    time_col = yr
  )
  testthat::expect_equal(nrow(diag_nou0$summary), 4L)
  testthat::expect_true(all(diag_nou0$summary$n_cells == 0L))

  # Zero/negative/NA truth + custom truth_col + 0-row truth
  truth_edge <- tibble::tibble(
    area = rep("ESP-1800-2025", 7L),
    crop = rep("barley", 7L),
    yr = 2014L:2020L,
    obs_ref = c(0, 80, -5, 100, 110, NA_real_, 130)
  )
  diag_te <- diagnose_headline_policy(
    cands_nou,
    qty,
    polity_col = area,
    time_col = yr,
    options = list(truth_col = "obs_ref", strategies = "tree"),
    truth = truth_edge
  )
  # 3 missing cells have finite truth (2014=0, 2016=-5, 2020=130)
  tf <- diag_te$summary[diag_te$summary$policy == "tree__flag", ]
  testthat::expect_equal(tf$n_truth_eval, 3L)
  testthat::expect_true(is.finite(tf$rmse))
  testthat::expect_true(is.finite(tf$med_ale))

  diag_t0 <- diagnose_headline_policy(
    cands_nou,
    qty,
    polity_col = area,
    time_col = yr,
    options = list(truth_col = "obs_ref", strategies = "tree"),
    truth = truth_edge[0L, ]
  )
  testthat::expect_true(all(diag_t0$summary$n_truth_eval == 0L))
  testthat::expect_true(all(is.na(diag_t0$summary$rmse)))

  # Zero-reference relative divergence helper: (0, 0) -> 0; (5, 0) excluded
  testthat::expect_equal(
    whep:::.imp_rel_divergence(c(0, 5, 12), c(0, 0, 10)),
    c(0, 0.2),
    tolerance = 1e-14
  )

  # Restricted provenance propagates from candidates OR truth to all 4 slots
  cands_r <- whep::whep_carry_access(
    dplyr::mutate(cands_nou, data_access = "restricted")
  ) |>
    dplyr::select(-"data_access")
  diag_cr <- diagnose_headline_policy(
    cands_r,
    qty,
    polity_col = area,
    time_col = yr,
    strategies = "tree"
  )
  testthat::expect_identical(whep::whep_data_access(diag_cr), "restricted")
  testthat::expect_identical(
    whep::whep_data_access(diag_cr$summary),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(diag_cr$pairwise),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(diag_cr$flag_shifts),
    "restricted"
  )
  for (hl in diag_cr$headlines) {
    testthat::expect_identical(whep::whep_data_access(hl), "restricted")
    testthat::expect_null(attr(hl, ".internal.selfref"))
  }

  truth_r <- whep::whep_carry_access(
    dplyr::mutate(truth_edge, data_access = "restricted")
  ) |>
    dplyr::select(-"data_access")
  diag_tr <- diagnose_headline_policy(
    cands_nou,
    qty,
    polity_col = area,
    time_col = yr,
    options = list(truth_col = "obs_ref", strategies = "tree"),
    truth = truth_r
  )
  testthat::expect_identical(whep::whep_data_access(diag_tr), "restricted")
  testthat::expect_identical(
    whep::whep_data_access(diag_tr$summary),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(diag_tr$pairwise),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(diag_tr$flag_shifts),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(diag_tr$headlines$tree__flag),
    "restricted"
  )

  # Remaining diagnostic validation error branches
  testthat::expect_error(
    diagnose_headline_policy(cands_nou, qty, area, yr, options = "bad")
  )
  testthat::expect_error(
    diagnose_headline_policy(cands_nou, qty, area, yr, options = list(1L))
  )
  testthat::expect_error(
    diagnose_headline_policy(cands_nou, qty, area, yr, strategies = character())
  )
  testthat::expect_error(
    diagnose_headline_policy(
      cands_nou,
      qty,
      area,
      yr,
      strategies = NA_character_
    )
  )
  testthat::expect_error(
    diagnose_headline_policy(cands_nou, qty, area, yr, beyond_cap = character())
  )
  testthat::expect_error(
    diagnose_headline_policy(cands_nou, qty, area, yr, max_horizon = NA_real_)
  )
  testthat::expect_error(
    diagnose_headline_policy(cands_nou, qty, area, yr, max_interior_gap = -1)
  )
  testthat::expect_error(
    diagnose_headline_policy(
      cands_nou,
      qty,
      area,
      yr,
      max_interior_gap = NA_real_
    )
  )
  testthat::expect_error(
    diagnose_headline_policy(cands_nou, qty, area, yr, truth_col = "")
  )
  testthat::expect_error(
    diagnose_headline_policy(cands_nou, qty, area, yr, baseline_policy = "")
  )
  testthat::expect_error(
    diagnose_headline_policy(
      cands_nou,
      qty,
      area,
      yr,
      truth = tibble::tibble(area = "ESP-1800-2025", qty = 10)
    )
  )
  testthat::expect_error(
    diagnose_headline_policy(
      cands_nou,
      qty,
      area,
      yr,
      truth_col = "missing_col",
      truth = truth_edge
    )
  )
  testthat::expect_error(
    diagnose_headline_policy(
      cands_nou,
      qty,
      area,
      yr,
      truth_col = "obs_ref",
      truth = dplyr::mutate(truth_edge, obs_ref = "text")
    )
  )
  testthat::expect_error(
    diagnose_headline_policy(
      cands_nou,
      qty,
      area,
      yr,
      truth_col = "obs_ref",
      truth = dplyr::mutate(truth_edge, obs_ref = NaN)
    )
  )
})

# Regression tests for IP-1, IP-2, IP-3 ---------------------------------------

testthat::test_that("IP-1: restricted provenance carries from scores & reliability", {
  mk_r <- function(x) {
    whep::whep_carry_access(dplyr::mutate(x, data_access = "restricted")) |>
      dplyr::select(-"data_access")
  }

  # compute_aggregate_flags carries restricted access from reliability (non-empty & 0-row)
  rel_r <- mk_r(tibble::tribble(
    ~flag, ~obs_sd_log, ~tier,
    "A",   0.03,        "official",
    "E",   0.15,        "estimated"
  ))
  tbl_pub <- tibble::tibble(
    region = c("EU", "EU"),
    year = c(2020L, 2020L),
    value = c(100, 50),
    flag = c("A", "E")
  )
  for (rl in c("estimated_share", "weakest_flag", "fao_two_thirds")) {
    out_r <- whep::compute_aggregate_flags(
      tbl_pub,
      c("region", "year"),
      rule = rl,
      reliability = rel_r
    )
    testthat::expect_identical(whep::whep_data_access(out_r), "restricted")
    testthat::expect_s3_class(out_r, "whep_restricted_tbl")
  }
  out_r0 <- whep::compute_aggregate_flags(
    tbl_pub[0L, ],
    c("region", "year"),
    reliability = rel_r
  )
  testthat::expect_identical(whep::whep_data_access(out_r0), "restricted")
  testthat::expect_s3_class(out_r0, "whep_restricted_tbl")

  # diagnose_headline_policy carries restricted access from options$scores
  yrs <- 2010L:2015L
  pm <- tibble::tibble(
    polity_code = rep("ESP-1800-2025", length(yrs)),
    year = yrs,
    value = c(100, NA_real_, 120, NA_real_, 140, 150)
  )
  cands <- whep::impute_series(
    pm,
    value,
    methods = c("ssm_local", "linear"),
    include_uncertainty = TRUE
  )
  sc_r <- mk_r(tibble::tibble(
    candidate = c("ssm_local", "linear"),
    weight = c(0.6, 0.4)
  ))
  dg_sc <- whep::diagnose_headline_policy(cands, value, scores = sc_r)
  testthat::expect_identical(
    whep::whep_data_access(dg_sc$summary),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(dg_sc$pairwise),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(dg_sc$flag_shifts),
    "restricted"
  )
  for (hl in dg_sc$headlines) {
    testthat::expect_identical(whep::whep_data_access(hl), "restricted")
  }

  # Also propagates from a restricted whep_panel_benchmark list in options$scores
  bench_r <- structure(
    list(
      cell_errors = mk_r(tibble::tribble(
        ~method,     ~gap_position, ~abs_log_err,
        "ssm_local", "interior",    0.05,
        "linear",    "interior",    0.10
      ))
    ),
    class = "whep_panel_benchmark"
  )
  dg_bm <- whep::diagnose_headline_policy(cands, value, scores = bench_r)
  testthat::expect_identical(
    whep::whep_data_access(dg_bm$summary),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(dg_bm$pairwise),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(dg_bm$flag_shifts),
    "restricted"
  )
})

testthat::test_that("IP-2: .imp_composite_key distinguishes NA from literal 'NA'", {
  df_k <- tibble::tibble(
    polity = c("NA", NA_character_, "N", "\x01NA", "a\x1fb", "a"),
    grp = c("x", "x", "x", "x", "c", "b\x1fc"),
    year = rep(2020L, 6L)
  )
  keys <- whep:::.imp_composite_key(df_k, c("polity", "grp", "year"))
  testthat::expect_equal(anyDuplicated(keys), 0L)
  testthat::expect_false(anyNA(keys))
  testthat::expect_equal(
    length(whep:::.imp_composite_key(df_k[0L, ], c("polity", "year"))),
    0L
  )

  # End-to-end: truth resolution, upstream beyond_cap & leave_open synthesis
  cands_na <- tibble::tribble(
    ~polity_code,    ~grp,          ~year, ~value, ~candidate,  ~cell_status, ~gap_position, ~distance, ~gap_length, ~imputation_status,
    "ESP-1800-2025", "NA",          2019L, 100,    "ssm_local", "observed",   "observed",    0L,        NA_integer_, "observed",
    "ESP-1800-2025", "NA",          2020L, 110,    "ssm_local", "missing",    "forward",     1L,        NA_integer_, "imputed",
    "ESP-1800-2025", NA_character_, 2019L, 200,    "ssm_local", "observed",   "observed",    0L,        NA_integer_, "observed",
    "ESP-1800-2025", NA_character_, 2020L, 220,    "ssm_local", "missing",    "forward",     1L,        NA_integer_, "beyond_cap"
  )
  truth_na <- tibble::tribble(
    ~polity_code,    ~grp,          ~year, ~truth,
    "ESP-1800-2025", "NA",          2019L, 100,
    "ESP-1800-2025", "NA",          2020L, 115,
    "ESP-1800-2025", NA_character_, 2019L, 200,
    "ESP-1800-2025", NA_character_, 2020L, 230
  )

  lo_out <- whep:::.imp_ensure_leave_open(
    cands_na,
    "value",
    c("polity_code", "grp", "year")
  )
  testthat::expect_equal(nrow(lo_out), 8L)

  dg <- whep::diagnose_headline_policy(
    cands_na,
    value,
    options = list(.by = "grp", strategies = "tree"),
    truth = truth_na
  )
  hl_flag <- dg$headlines$tree__flag
  r_lit <- hl_flag[!is.na(hl_flag$grp) & hl_flag$year == 2020L, ]
  r_na <- hl_flag[is.na(hl_flag$grp) & hl_flag$year == 2020L, ]
  testthat::expect_identical(r_lit$imputation_status, "imputed")
  testthat::expect_identical(r_na$imputation_status, "beyond_cap")

  hl_lo <- dg$headlines$tree__leave_open
  r_lit_lo <- hl_lo[!is.na(hl_lo$grp) & hl_lo$year == 2020L, ]
  r_na_lo <- hl_lo[is.na(hl_lo$grp) & hl_lo$year == 2020L, ]
  testthat::expect_equal(r_lit_lo$value, 110)
  testthat::expect_identical(r_lit_lo$imputation_status, "imputed")
  testthat::expect_true(is.na(r_na_lo$value))
  testthat::expect_identical(r_na_lo$imputation_status, "left_open")

  sm_flag <- dg$summary[dg$summary$policy == "tree__flag", ]
  testthat::expect_equal(sm_flag$n_truth_eval, 2L)
  testthat::expect_equal(
    sm_flag$rmse,
    sqrt(mean(c((110 - 115)^2, (220 - 230)^2))),
    tolerance = 1e-12
  )
})

testthat::test_that("IP-3: .imp_resolve_reliability rejects NaN & non-numeric obs_sd_log", {
  ok_df <- tibble::tibble(grp = "EU", value = 100, flag = "A")

  # NaN obs_sd_log aborts cleanly
  testthat::expect_no_warning(
    testthat::expect_error(
      whep::compute_aggregate_flags(
        ok_df,
        "grp",
        reliability = tibble::tibble(
          flag = c("A", "E"),
          obs_sd_log = c(0.03, NaN),
          tier = c("official", "estimated")
        )
      ),
      regexp = "NaN"
    )
  )

  # Character obs_sd_log (invalid and numeric-looking and 0-row) aborts with no warning
  testthat::expect_no_warning(
    testthat::expect_error(
      whep::compute_aggregate_flags(
        ok_df,
        "grp",
        reliability = tibble::tibble(
          flag = c("A", "E"),
          obs_sd_log = c("0.03", "bad"),
          tier = c("official", "estimated")
        )
      ),
      regexp = "numeric"
    )
  )
  testthat::expect_no_warning(
    testthat::expect_error(
      whep::compute_aggregate_flags(
        ok_df,
        "grp",
        reliability = tibble::tibble(
          flag = c("A", "E"),
          obs_sd_log = c("0.03", "0.15"),
          tier = c("official", "estimated")
        )
      ),
      regexp = "numeric"
    )
  )
  testthat::expect_no_warning(
    testthat::expect_error(
      whep::compute_aggregate_flags(
        ok_df,
        "grp",
        official_flags = "A",
        reliability = tibble::tibble(
          flag = character(0),
          obs_sd_log = character(0)
        )
      ),
      regexp = "numeric"
    )
  )

  # Legitimate NA_real_ and all-NA logical obs_sd_log remain accepted
  res_na_rel <- whep::compute_aggregate_flags(
    ok_df,
    "grp",
    official_flags = "A",
    reliability = tibble::tibble(flag = "M", obs_sd_log = NA)
  )
  testthat::expect_identical(res_na_rel$aggregate_flag, "A")
})
