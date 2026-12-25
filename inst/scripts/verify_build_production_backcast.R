.vbpb_check_post_agreement <- function(post_cmp, tol = 1e-6) {
  if (nrow(post_cmp) == 0L) {
    cli::cli_abort("Post-1961 comparison is empty; no matched rows to check.")
  }
  n_post_mismatch <- sum(is.na(post_cmp$val_leg) | is.na(post_cmp$val_ssm))
  max_post_diff <- max(abs(post_cmp$val_leg - post_cmp$val_ssm), na.rm = TRUE)
  if (
    n_post_mismatch != 0L || !is.finite(max_post_diff) || max_post_diff >= tol
  ) {
    cli::cli_abort(
      "Post-1961 agreement failed: mismatch={n_post_mismatch}, max_abs_diff={max_post_diff}."
    )
  }
  list(n_post_mismatch = n_post_mismatch, max_post_diff = max_post_diff)
}

.vbpb_check_crop_conservation <- function(c50_ok, tol = 1e-5) {
  if (nrow(c50_ok) == 0L) {
    cli::cli_abort(
      "1950 crop conservation check is empty; no valid rows to check."
    )
  }
  max_rel_crop <- max(
    abs(c50_ok$tonnes - c50_ok$ha * c50_ok$t_ha) / c50_ok$tonnes
  )
  if (!is.finite(max_rel_crop) || max_rel_crop >= tol) {
    cli::cli_abort(
      "1950 crop conservation failed: max_rel_crop={max_rel_crop}."
    )
  }
  max_rel_crop
}

.vbpb_main <- function() {
  pkgload::load_all(quiet = TRUE)
  suppressPackageStartupMessages({
    library(dplyr)
    library(data.table)
  })

  cat("=====================================================================\n")
  cat("END-TO-END REAL-DATA CHECK: build_primary_production(1950, 1965)\n")
  cat("=====================================================================\n")

  t0 <- proc.time()
  legacy <- suppressMessages(build_primary_production(
    start_year = 1950,
    end_year = 1965,
    backcast_method = "legacy"
  ))
  el_leg <- (proc.time() - t0)[["elapsed"]]

  # Default backcast_method = "ssm_proxy", federation_land = "auto"
  # (-> "successor_union"), include_uncertainty = TRUE for diagnostics.
  t1 <- proc.time()
  ssm <- suppressMessages(build_primary_production(
    start_year = 1950,
    end_year = 1965,
    include_uncertainty = TRUE
  ))
  el_ssm <- (proc.time() - t1)[["elapsed"]]

  cat(sprintf(
    "Legacy: %.1fs | %d rows (%d pre-1962)\n",
    el_leg,
    nrow(legacy),
    sum(legacy$year < 1962)
  ))
  cat(sprintf(
    "SSM:    %.1fs | %d rows (%d pre-1962)\n\n",
    el_ssm,
    nrow(ssm),
    sum(ssm$year < 1962)
  ))

  # 1. Duplicate key check
  key_cols <- c("year", "area_code", "item_prod_code", "unit")
  n_dup_ssm <- anyDuplicated(as.data.table(ssm)[, ..key_cols])
  cat("Duplicate keys in ssm_proxy output:", n_dup_ssm, "\n")
  stopifnot(n_dup_ssm == 0L)

  # 2. Post-1961 exact agreement check (1962-1965)
  post_leg <- as.data.table(legacy)[
    year >= 1962,
    .(val_leg = value),
    keyby = key_cols
  ]
  post_ssm <- as.data.table(ssm)[
    year >= 1962,
    .(val_ssm = value),
    keyby = key_cols
  ]
  post_cmp <- merge(post_leg, post_ssm, by = key_cols, all = TRUE)
  post_res <- .vbpb_check_post_agreement(post_cmp, tol = 1e-6)
  cat(sprintf(
    "Post-1961 (1962-1965): matched=%d | missing_side=%d | max_abs_diff=%.3e\n",
    nrow(post_cmp),
    post_res$n_post_mismatch,
    post_res$max_post_diff
  ))

  # 3. Pre-1962 source & imputation_status breakdown
  cat("\nPre-1962 source counts (ssm_proxy):\n")
  print(sort(
    table(ssm$source[ssm$year < 1962], useNA = "ifany"),
    decreasing = TRUE
  ))
  na_src <- ssm[ssm$year < 1962 & is.na(ssm$source), ]
  cat("Pre-1962 NA-source rows:", nrow(na_src), "\n")
  stopifnot(nrow(na_src) == 0L)
  cat("\nImputation status counts (all years):\n")
  print(table(ssm$imputation_status, useNA = "ifany"))

  # 4. Policy 10: Pre-1962 coverage & automatic dissolved federation rescue
  # Check mass/area/stock units (legacy still emits flat `t_head` rows without land)
  qty_units <- c("tonnes", "ha", "heads")
  areas_leg_50 <- unique(legacy$area_code[
    legacy$year == 1950 & legacy$unit %in% qty_units
  ])
  areas_ssm_50 <- unique(ssm$area_code[
    ssm$year == 1950 & ssm$unit %in% qty_units
  ])
  fed_codes <- c(15L, 51L, 228L, 248L)
  fed_leg <- intersect(fed_codes, areas_leg_50)
  fed_ssm <- intersect(fed_codes, areas_ssm_50)
  cat(sprintf(
    "\n1950 areas covered: legacy=%d | ssm_proxy=%d | newly rescued=%d\n",
    length(areas_leg_50),
    length(areas_ssm_50),
    length(setdiff(areas_ssm_50, areas_leg_50))
  ))
  cat(sprintf(
    "Dissolved federations (15/51/228/248) in 1950: legacy=[%s] | ssm_proxy=[%s]\n",
    paste(sort(fed_leg), collapse = ","),
    paste(sort(fed_ssm), collapse = ",")
  ))
  stopifnot(all(c(51L, 228L, 248L) %in% fed_ssm))

  # 5. Physical conservation check in 1950: crops tonnes == ha * t_ha
  c50 <- as.data.table(ssm)[year == 1950 & unit %in% c("ha", "t_ha", "tonnes")]
  c50_w <- dcast(c50, area_code + item_prod_code ~ unit, value.var = "value")
  c50_ok <- c50_w[
    is.finite(ha) & is.finite(t_ha) & is.finite(tonnes) & tonnes > 0
  ]
  max_rel_crop <- .vbpb_check_crop_conservation(c50_ok, tol = 1e-5)
  cat(sprintf(
    "1950 crop conservation (n=%d): max |tonnes - ha*t_ha|/tonnes = %.3e\n",
    nrow(c50_ok),
    max_rel_crop
  ))

  # 6. Uncertainty sanity checks
  ssm_pos_unc <- ssm[is.finite(ssm$value_sd_log) & ssm$value > 0, ]
  stopifnot(
    all(ssm_pos_unc$value_lower > 0),
    all(ssm_pos_unc$value_lower <= ssm_pos_unc$value + 1e-9),
    all(ssm_pos_unc$value <= ssm_pos_unc$value_upper + 1e-9)
  )
  cat(sprintf(
    "Uncertainty sanity: %d/%d rows carry finite SD | all 90%% CIs valid\n",
    nrow(ssm_pos_unc),
    nrow(ssm)
  ))

  # 7. Policy 8: 1961 shock countries (Spain & China) 1950 vs 1961 comparison
  print_country_cmp <- function(ac, cname, items) {
    cat(sprintf(
      "\n=== %s (%d) 1950 vs 1961 (legacy vs ssm_proxy with 90%% CI) ===\n",
      cname,
      ac
    ))
    sub_l <- legacy |>
      filter(
        area_code == ac,
        item_prod_code %in% items,
        year %in% c(1950, 1961),
        unit %in% c("ha", "tonnes", "heads", "t_head")
      ) |>
      select(year, item_prod_code, unit, leg_val = value, leg_src = source)
    sub_s <- ssm |>
      filter(
        area_code == ac,
        item_prod_code %in% items,
        year %in% c(1950, 1961),
        unit %in% c("ha", "tonnes", "heads", "t_head")
      ) |>
      select(
        year,
        item_prod_code,
        unit,
        ssm_val = value,
        sd_log = value_sd_log,
        low90 = value_lower,
        high90 = value_upper,
        ssm_src = source
      )
    cmp <- full_join(sub_l, sub_s, by = c("year", "item_prod_code", "unit")) |>
      arrange(item_prod_code, unit, year) |>
      mutate(
        pct_diff = round(100 * (ssm_val - leg_val) / leg_val, 1),
        leg_val = signif(leg_val, 4),
        ssm_val = signif(ssm_val, 4),
        low90 = signif(low90, 3),
        high90 = signif(high90, 3),
        sd_log = round(sd_log, 3)
      )
    print(cmp, n = 40)
  }

  print_country_cmp(203L, "SPAIN", c(15, 866, 1034, 1057, 867))
  print_country_cmp(41L, "CHINA", c(15, 27, 56, 1034, 1035, 867))

  # 8. World 1950 totals
  cat("\n=== WORLD 1950 TOTALS (Mt or M heads): legacy vs ssm_proxy ===\n")
  w_items <- tibble::tribble(
  ~item_prod_code, ~label, ~unit,
  15, "Wheat", "tonnes",
  56, "Maize", "tonnes",
  27, "Rice (milled)", "tonnes",
  961, "Cattle (non-dairy)", "heads",
  960, "Cattle (dairy)", "heads",
  1049, "Pigs", "heads",
  1053, "Chickens (broilers)", "heads",
  1052, "Chickens (layers)", "heads",
  976, "Sheep", "heads"
)
  leg_50 <- legacy |>
    filter(year == 1950) |>
    inner_join(w_items, by = c("item_prod_code", "unit"))
  ssm_50 <- ssm |>
    filter(year == 1950) |>
    inner_join(w_items, by = c("item_prod_code", "unit"))
  shared_50 <- inner_join(
    leg_50 |> select(area_code, label, unit, leg_v = value),
    ssm_50 |>
      select(area_code, label, unit, ssm_v = value, sd_log = value_sd_log),
    by = c("area_code", "label", "unit")
  )
  w_shared <- shared_50 |>
    summarise(
      legacy_M = round(sum(leg_v, na.rm = TRUE) / 1e6, 2),
      ssm_same_areas_M = round(sum(ssm_v, na.rm = TRUE) / 1e6, 2),
      med_sd_log = round(median(sd_log, na.rm = TRUE), 3),
      .by = c(label, unit)
    )
  w_tot <- ssm_50 |>
    summarise(
      ssm_all_areas_M = round(sum(value, na.rm = TRUE) / 1e6, 2),
      .by = c(label, unit)
    )
  w_cmp <- left_join(w_shared, w_tot, by = c("label", "unit")) |>
    mutate(
      same_area_pct = round(100 * (ssm_same_areas_M - legacy_M) / legacy_M, 1),
      all_area_pct = round(100 * (ssm_all_areas_M - legacy_M) / legacy_M, 1)
    )
  print(w_cmp, n = 20)

  # 9. Policy 10: Pre-1961 calibration check vs genuine historical crop yields
  cat(
    "\n=== POLICY 10: Pre-1961 (1900-1960) crop-yield fallback calibration ===\n"
  )
  iy <- as.data.table(whep:::.read_int_yields(years = 1900:1961))
  gp <- whep:::.read_backcast_covariates(years = 1900:1961)
  if (!is.null(gp) && nrow(iy) > 0L) {
    iy[, year := as.integer(year)]
    iy_g <- merge(iy, gp, by = c("year", "area_code"))
    iy_g[, sid := paste(area_code, item_prod_code, sep = "_")]
    cnt_iy <- iy_g[,
      .(has61 = any(year == 1961L), n_pre = sum(year < 1961L)),
      by = sid
    ]
    iy_g <- iy_g[sid %in% cnt_iy[has61 == TRUE & n_pre >= 30L, sid]]
    anc61 <- iy_g[year == 1961L, .(sid, y61 = yield, p61 = pop)]
    iy_ev <- merge(iy_g[year < 1961L], anc61, by = "sid")
    hist_ctry <- c(203L, 231L, 229L, 68L, 79L, 110L, 228L, 51L, 248L)
    eval_sub <- function(d, label) {
      rbindlist(lapply(c(0.0, 0.25, 0.50, 0.75), function(b) {
        e <- abs(log((d$y61 * (d$pop / d$p61)^b) / d$yield))
        data.table(
          subset = label,
          beta = b,
          n_series = uniqueN(d$sid),
          med_abs_log = round(median(e, na.rm = TRUE), 4),
          mean_abs_log = round(mean(e, na.rm = TRUE), 4)
        )
      }))
    }
    cal_tbl <- rbind(
      eval_sub(iy_ev, "all_int_yields_1900_1960"),
      eval_sub(
        iy_ev[area_code %in% hist_ctry],
        "major_hist_countries_1900_1960"
      )
    )
    print(cal_tbl)
  }
  invisible(NULL)
}

if (sys.nframe() == 0L) {
  .vbpb_main()
}
