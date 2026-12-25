#!/usr/bin/env Rscript
# Real-data verification of the WHEP panel imputation and balance reconciliation
# model against locally cached FAOSTAT pins. Not part of the offline test suite.

.vpm_pins_dir <- function(env_dir = Sys.getenv("WHEP_PINS_CACHE_DIR", "")) {
  if (rlang::is_string(env_dir) && nzchar(trimws(env_dir))) {
    return(path.expand(trimws(env_dir)))
  }
  file.path(rappdirs::user_cache_dir("pins"), "url")
}

.vpm_find_pin <- function(name, pins_dir = .vpm_pins_dir()) {
  hits <- list.files(
    pins_dir,
    pattern = paste0("^", name, "\\.parquet$"),
    recursive = TRUE,
    full.names = TRUE
  )
  if (length(hits) == 0L) {
    cli::cli_abort(
      "Cached pin {.val {name}} not found under {.path {pins_dir}}."
    )
  }
  mtimes <- file.info(hits)$mtime
  idx <- which.max(mtimes)
  if (length(idx) == 0L) {
    return(hits[[1L]])
  }
  hits[[idx]]
}

.vpm_select_top_ie <- function(elig_series, n = 6L) {
  top_ie <- elig_series[, .N, by = .(item_code, element)][N >= 15]
  if (nrow(top_ie) < n) {
    cli::cli_abort(
      "Need at least {n} eligible (item, element) series, found {nrow(top_ie)}."
    )
  }
  top_ie[order(-N)][seq_len(n)]
}

.vpm_slice_cbs_blocks <- function(cbs_wide, max_blocks = 1000L) {
  eligible <- cbs_wide[production + import > 10]
  if (nrow(eligible) == 0L) {
    cli::cli_abort(
      "No eligible CBS blocks found with production + import > 10."
    )
  }
  eligible[seq_len(min(as.integer(max_blocks), nrow(eligible)))]
}

.vpm_main <- function() {
  suppressPackageStartupMessages({
    library(arrow)
    library(data.table)
    library(dplyr)
    library(tibble)
  })

  pkgload::load_all(quiet = TRUE)

  pins_dir <- .vpm_pins_dir()
  find_pin <- function(name) .vpm_find_pin(name, pins_dir = pins_dir)

  cat("=====================================================================\n")
  cat("1. EMPIRICAL OBSERVATION RELIABILITY (FAOSTAT PRODUCTION VINTAGES)\n")
  cat("=====================================================================\n")

  prod_new <- as.data.table(read_parquet(find_pin("faostat-production")))
  prod_old <- as.data.table(read_parquet(find_pin("faostat-production-old")))

  p_new <- tibble::as_tibble(prod_new[
    is.finite(Value) & Value > 0,
    .(
      area_code = as.integer(`Area Code`),
      item_code = as.integer(`Item Code`),
      element_code = as.integer(`Element Code`),
      year = as.integer(Year),
      value = as.numeric(Value),
      flag = as.character(Flag)
    )
  ])
  p_old <- tibble::as_tibble(prod_old[
    is.finite(Value) & Value > 0,
    .(
      area_code = as.integer(AreaCode),
      item_code = as.integer(ItemCode),
      element_code = as.integer(ElementCode),
      year = as.integer(Year),
      value = as.numeric(Value)
    )
  ])

  rel_emp <- estimate_source_reliability(
    p_new,
    p_old,
    value,
    by = c("area_code", "item_code", "element_code", "year"),
    stratum = "flag"
  )
  print(rel_emp)

  cat(
    "\n=====================================================================\n"
  )
  cat("2. REAL-DATA MASKING BENCHMARK + HELD-OUT CONFORMAL CALIBRATION\n")
  cat("=====================================================================\n")

  area_reg <- unique(as.data.table(polity_area_crosswalk)[
    !is.na(area_code) & !is.na(region),
    .(
      area_code = as.integer(area_code),
      region = as.character(region)
    )
  ])

  dt_all <- prod_new[
    Element %in%
      c("Production", "Yield", "Stocks") &
      Year >= 1961 &
      Year <= 2023 &
      is.finite(Value) &
      Value > 0,
    .(
      area_code = as.integer(`Area Code`),
      item_code = as.integer(`Item Code`),
      element = as.character(Element),
      year = as.integer(Year),
      value = as.numeric(Value),
      fao_flag = as.character(Flag)
    )
  ]
  dt_all <- merge(dt_all, area_reg, by = "area_code", all.x = TRUE)
  dt_all[is.na(region), region := "Other"]

  # Pick 6 items with rich multi-country regional coverage so peers exist!
  set.seed(123)
  elig_series <- dt_all[,
    .(
      n_yr = .N,
      frac_a = mean(fao_flag == "A"),
      y_min = min(year),
      y_max = max(year)
    ),
    by = .(area_code, item_code, element, region)
  ][n_yr >= 50 & frac_a >= 0.6 & y_min <= 1963 & y_max >= 2020]

  top_ie <- .vpm_select_top_ie(elig_series, n = 6L)
  panel_dt <- merge(
    dt_all,
    top_ie[, .(item_code, element)],
    by = c("item_code", "element")
  )

  # Split top 6 items into 3 calibration items vs 3 disjoint held-out test items,
  # keeping ALL countries per item so regional peer groups stay intact!
  cal_ie <- top_ie[c(1L, 3L, 5L), .(item_code, element)]
  test_ie <- top_ie[c(2L, 4L, 6L), .(item_code, element)]

  cal_focus <- tibble::as_tibble(merge(
    panel_dt,
    cal_ie,
    by = c("item_code", "element")
  ))
  test_focus <- tibble::as_tibble(merge(
    panel_dt,
    test_ie,
    by = c("item_code", "element")
  ))

  cat(sprintf(
    "Calibration panel: %d rows across %d (item, element) | Held-out test panel: %d rows across %d (item, element)\n",
    nrow(cal_focus),
    nrow(cal_ie),
    nrow(test_focus),
    nrow(test_ie)
  ))

  t0 <- proc.time()[3]
  bm_cal <- benchmark_panel_model(
    cal_focus,
    value,
    time_col = year,
    .by = c("area_code", "item_code", "element"),
    methods = c(
      "ssm_peer",
      "ssm_local",
      "interp_log",
      "interp_linear",
      "carry_last"
    ),
    options = list(
      scenarios = c(
        "short_interior",
        "long_interior",
        "backcast",
        "mnar_trough"
      ),
      short_len = 3L,
      long_len = 12L,
      backcast_len = 15L,
      mnar_len = 6L,
      max_series = 80L,
      model_options = list(
        flag_col = "fao_flag",
        peer_by = c("region", "item_code", "element")
      ),
      seed = 42L
    )
  )
  cat(sprintf("Calibration benchmark ran in %.2fs\n", proc.time()[3] - t0))
  print(bm_cal$summary, n = 30)
  cat("\n--- Empirical Horizon Caps (tolerance_log = 0.25) ---\n")
  print(bm_cal$horizon_caps, n = 30)

  cal_tbl <- calibrate_panel_sd(bm_cal, level = 0.90)
  cat("\n--- Conformal Calibration Factors (fitted on calibration fold) ---\n")
  print(cal_tbl, n = 30)

  # Evaluate raw vs calibrated coverage on HELD-OUT test items!
  bm_raw_test <- benchmark_panel_model(
    test_focus,
    value,
    time_col = year,
    .by = c("area_code", "item_code", "element"),
    methods = c("ssm_peer", "ssm_local", "carry_last"),
    options = list(
      scenarios = c(
        "short_interior",
        "long_interior",
        "backcast",
        "mnar_trough"
      ),
      short_len = 3L,
      long_len = 12L,
      backcast_len = 15L,
      mnar_len = 6L,
      max_series = 80L,
      model_options = list(
        flag_col = "fao_flag",
        peer_by = c("region", "item_code", "element")
      ),
      seed = 99L
    )
  )

  cal_peer <- dplyr::filter(cal_tbl, method == "ssm_peer") |>
    dplyr::select(gap_position, scale_factor)
  bm_cal_test <- benchmark_panel_model(
    test_focus,
    value,
    time_col = year,
    .by = c("area_code", "item_code", "element"),
    methods = "ssm_peer",
    options = list(
      scenarios = c(
        "short_interior",
        "long_interior",
        "backcast",
        "mnar_trough"
      ),
      short_len = 3L,
      long_len = 12L,
      backcast_len = 15L,
      mnar_len = 6L,
      max_series = 80L,
      model_options = list(
        flag_col = "fao_flag",
        peer_by = c("region", "item_code", "element"),
        sd_scale = cal_peer
      ),
      seed = 99L
    )
  )

  cat("\n--- HELD-OUT 90% COVERAGE: Raw vs Conformal-Calibrated ssm_peer ---\n")
  cov_cmp <- bm_raw_test$summary |>
    dplyr::filter(method == "ssm_peer") |>
    dplyr::select(
      scenario,
      raw_cov90 = coverage,
      raw_width = mean_width_log,
      mae_log = mean_mae_log,
      raw_crps = mean_crps
    ) |>
    dplyr::left_join(
      bm_cal_test$summary |>
        dplyr::select(
          scenario,
          cal_cov90 = coverage,
          cal_width = mean_width_log,
          cal_crps = mean_crps
        ),
      by = "scenario"
    )
  print(cov_cmp)

  cat(
    "\n=====================================================================\n"
  )
  cat(
    "3. REAL-DATA FBS SOURCE POOLING, SPLICING & CBS BALANCE RECONCILIATION\n"
  )
  cat("=====================================================================\n")

  fbs_new <- as.data.table(read_parquet(find_pin("faostat-fbs-new")))
  fbs_old <- as.data.table(read_parquet(find_pin("faostat-fbs-old")))

  # 3A. Multi-source precision pooling on 2010-2013 Wheat Food overlap (Item Code 2511)
  fn_w <- fbs_new[
    `Item Code` == 2511 &
      Element == "Food" &
      Year %in% 2010:2013 &
      is.finite(Value) &
      Value >= 0,
    .(
      area_code = as.integer(`Area Code`),
      year = as.integer(Year),
      value = as.numeric(Value),
      flag = as.character(Flag),
      source = "FBS_New"
    )
  ]
  fo_w <- fbs_old[
    `Item Code` == 2511 &
      Element == "Food" &
      Year %in% 2010:2013 &
      is.finite(Value) &
      Value >= 0,
    .(
      area_code = as.integer(`Area Code`),
      year = as.integer(Year),
      value = as.numeric(Value),
      flag = as.character(Flag),
      source = "FBS_Old"
    )
  ]
  pooled_w <- pool_sources_precision(
    tibble::as_tibble(rbind(fn_w, fo_w)),
    value,
    source,
    time_col = year,
    .by = "area_code",
    options = list(flag_col = "flag")
  )
  cat(sprintf(
    "FBS Wheat Food 2010-2013 pooled: %d cells, %d multi-source, %d conflicts (%.1f%%)\n",
    nrow(pooled_w),
    sum(pooled_w$n_sources >= 2L),
    sum(pooled_w$conflict, na.rm = TRUE),
    100 * mean(pooled_w$conflict[pooled_w$n_sources >= 2L], na.rm = TRUE)
  ))

  # 3B. Splicing Old FBS (1990-2013) -> New FBS (2010-2022) for Wheat Food
  s_old <- tibble::as_tibble(fbs_old[
    `Item Code` == 2511 &
      Element == "Food" &
      Year %in% 1990:2013 &
      is.finite(Value) &
      Value > 0,
    .(
      area_code = as.integer(`Area Code`),
      year = as.integer(Year),
      value = as.numeric(Value)
    )
  ])
  s_new <- tibble::as_tibble(fbs_new[
    `Item Code` == 2511 &
      Element == "Food" &
      Year %in% 2010:2022 &
      is.finite(Value) &
      Value > 0,
    .(
      area_code = as.integer(`Area Code`),
      year = as.integer(Year),
      value = as.numeric(Value)
    )
  ])
  spliced_w <- splice_panel_sources(
    s_old,
    s_new,
    value,
    time_col = year,
    .by = "area_code",
    method = "ratio"
  )
  cat(sprintf(
    "FBS Wheat Food 1990-2022 spliced: %d rows across %d countries | linked: %d | seam_unlinked: %d | median splice_spread: %.2f\n",
    nrow(spliced_w),
    dplyr::n_distinct(spliced_w$area_code),
    dplyr::n_distinct(spliced_w$area_code[spliced_w$splice_status == "linked"]),
    dplyr::n_distinct(spliced_w$area_code[
      spliced_w$splice_status == "seam_unlinked"
    ]),
    stats::median(spliced_w$splice_spread, na.rm = TRUE)
  ))

  # 3C. CBS balance reconciliation on 1,000 real 2018 FAOSTAT FBS blocks + check_supply_use_balance()
  col_map <- c(
    Production = "production",
    `Import quantity` = "import",
    `Export quantity` = "export",
    `Stock Variation` = "stock_variation",
    Food = "food",
    Feed = "feed",
    Seed = "seed",
    Processing = "processing",
    Losses = "losses",
    `Other uses (non-food)` = "other_uses"
  )
  cbs_long <- fbs_new[
    Year == 2018 & Element %in% names(col_map) & is.finite(Value),
    .(
      area_code = as.integer(`Area Code`),
      item_cbs_code = as.integer(`Item Code`),
      year = as.integer(Year),
      elem = unname(col_map[Element]),
      val = as.numeric(Value)
    )
  ]
  cbs_wide <- dcast(
    cbs_long,
    area_code + item_cbs_code + year ~ elem,
    value.var = "val",
    fun.aggregate = sum,
    fill = 0
  )
  cbs_wide <- .vpm_slice_cbs_blocks(cbs_wide, max_blocks = 1000L)
  # Split signed stock_variation into stock_withdrawal / stock_addition for check_supply_use_balance()
  cbs_in <- tibble::as_tibble(cbs_wide) |>
    dplyr::mutate(
      stock_withdrawal = pmax(-stock_variation, 0),
      stock_addition = pmax(stock_variation, 0)
    ) |>
    dplyr::select(-stock_variation)

  t1 <- proc.time()[3]
  rec_exact <- reconcile_cbs_balances(cbs_in, closure = "exact")
  t_exact <- proc.time()[3] - t1
  chk_exact <- check_supply_use_balance(rec_exact, tol = 1e-5)

  rec_disc <- reconcile_cbs_balances(cbs_in, closure = "discrepancy")
  chk_disc <- check_supply_use_balance(rec_disc, tol = 1e-5)

  cat(sprintf(
    "CBS exact closure (%d real blocks in %.2fs): feasible=%d/%d | balanced=%d/%d | bound_active=%d | max_abs_diff=%.2e\n",
    nrow(cbs_in),
    t_exact,
    sum(rec_exact$balance_feasible),
    nrow(cbs_in),
    sum(chk_exact$balanced),
    nrow(cbs_in),
    sum(rec_exact$balance_bound_active),
    max(chk_exact$abs_diff)
  ))
  cat(sprintf(
    "CBS discrepancy closure (%d real blocks): accounting_balanced=%d/%d | median |discrepancy|/supply=%.3f%%\n",
    nrow(cbs_in),
    sum(chk_disc$accounting_balanced),
    nrow(cbs_in),
    100 *
      stats::median(
        abs(rec_disc$balance_discrepancy) / pmax(chk_disc$supply, 1e-6)
      )
  ))
  invisible(NULL)
}

if (sys.nframe() == 0L) {
  .vpm_main()
}
