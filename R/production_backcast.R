# Probabilistic state-space pre-1962 back-casting and uncertainty propagation
# for `build_primary_production()`.
#
# Covariate choices follow empirical 20- and 40-year FAOSTAT holdout benchmarks
# (Policy 7) and pre-1961 historical calibration against `international-yields`
# (Policy 10):
#   - Crops (ha, tonnes): LUH2 Cropland (population fallback)
#   - Granivores (pigs, poultry heads): population (agriland fallback)
#   - Grazers (cattle, sheep, goats, etc.): geometric mean of agriland and pop
#   - Livestock yields (t_head, t_LU): damped GDPpc^0.25 (pop^0.25 fallback;
#     ssm_local fallback when neither covariate is available)
#   - Crop yields (t_ha): `international-yields` (pop^0.50 fallback)
#
# Pre-1961 anchors use flag-weighted observation SDs from
# `default_flag_reliability()` combined with de-trended single-year anomaly
# down-weighting over the 1961-1965 anchor window (Policy 8), while keeping
# all observed values untouched (`denoise_observed = FALSE`).

.ssm_backcast_sd_scale <- function() {
  tibble::tibble(
    gap_position = c("backward", "interior", "forward"),
    scale_factor = c(2.0, 1.53, 2.0)
  )
}

.granivore_anim_codes <- function() {
  ac <- whep::animals_codes
  gran <- ac[!is.na(ac$Graniv_grazers) & ac$Graniv_grazers == "Granivores", ]
  unique(stats::na.omit(as.numeric(c(gran$Item_Code, gran$item_cbs_code))))
}

.bc_col_as_char <- function(col_nm, df) {
  as.character(df[[col_nm]])
}

.bc_composite_key <- function(df, cols) {
  if (length(cols) == 1L) {
    return(as.character(df[[cols]]))
  }
  parts <- lapply(cols, .bc_col_as_char, df = df)
  do.call(paste, c(parts, list(sep = "\x1f")))
}

.read_backcast_covariates <- function(
  years,
  land_areas = NULL,
  federation_land = "none"
) {
  raw <- tryCatch(
    .read_input("gdp-population", years = years, year_col = "Year"),
    error = function(e) NULL
  )
  if (is.null(raw) || nrow(raw) == 0L) {
    return(NULL)
  }
  .build_backcast_pop_wide(
    raw,
    land_areas = land_areas,
    federation_land = federation_land
  )
}

.build_backcast_pop_wide <- function(
  pop_raw,
  land_areas = NULL,
  federation_land = "none"
) {
  dt <- data.table::as.data.table(pop_raw)
  req <- c("Year", "area_code", "pop")
  if (!all(req %in% names(dt))) {
    return(NULL)
  }
  has_gdppc <- "GDPpc" %in% names(dt)
  yr_vec <- as.integer(dt[["Year"]])
  iso_vec <- as.character(dt[["area_code"]])
  pop_vec <- as.numeric(dt[["pop"]])
  gdp_vec <- if (has_gdppc) {
    as.numeric(dt[["GDPpc"]])
  } else {
    rep(NA_real_, nrow(dt))
  }

  keep <- !is.na(yr_vec) &
    !is.na(iso_vec) &
    nzchar(iso_vec) &
    is.finite(pop_vec) &
    pop_vec > 0
  if (!any(keep)) {
    return(NULL)
  }

  dt_iso <- data.table::data.table(
    year = yr_vec[keep],
    iso3c = iso_vec[keep],
    pop = pop_vec[keep],
    gdppc = gdp_vec[keep]
  )
  years <- sort(unique(dt_iso[["year"]]))

  direct_bridge <- .backcast_direct_bridge(years, land_areas = land_areas)
  direct_out <- .aggregate_pop_by_bridge(dt_iso, direct_bridge)

  # Policy 10: prefer native BLX/CSK/SUN/YUG rows present in `gdp-population`;
  # fall back to successor-union aggregation only for (year, area_code) pairs
  # lacking a native row.
  fed_out <- NULL
  if (
    identical(federation_land, "successor_union") &&
      !is.null(land_areas) &&
      all(c("iso3c", "area_code") %in% names(land_areas))
  ) {
    fed <- .federation_land_bridge(data.table::as.data.table(land_areas))
    if (nrow(fed) > 0L) {
      n_fed <- nrow(fed)
      fed_bridge <- data.table::data.table(
        iso3c = rep(as.character(fed[["iso3c"]]), times = length(years)),
        year = rep(years, each = n_fed),
        area_code = rep(as.integer(fed[["area_code"]]), times = length(years))
      )
      fed_bridge <- unique(fed_bridge)
      fed_out <- .aggregate_pop_by_bridge(dt_iso, fed_bridge)
      if (!is.null(fed_out) && !is.null(direct_out) && nrow(direct_out) > 0L) {
        direct_keys <- paste(
          direct_out[["year"]],
          direct_out[["area_code"]],
          sep = "\x1f"
        )
        fed_keys <- paste(
          fed_out[["year"]],
          fed_out[["area_code"]],
          sep = "\x1f"
        )
        fed_out <- fed_out[!(fed_keys %in% direct_keys)]
      }
    }
  }

  parts <- list(direct_out, fed_out)
  parts <- parts[!vapply(parts, is.null, logical(1L))]
  parts <- parts[vapply(parts, nrow, integer(1L)) > 0L]
  if (length(parts) == 0L) {
    return(NULL)
  }
  out <- data.table::rbindlist(parts, use.names = TRUE)
  out[]
}

.backcast_direct_bridge <- function(years, land_areas = NULL) {
  parts <- list()
  if (
    !is.null(land_areas) &&
      all(c("iso3c", "area_code") %in% names(land_areas))
  ) {
    la <- data.table::as.data.table(land_areas)
    iso <- as.character(la[["iso3c"]])
    ac <- as.integer(la[["area_code"]])
    ok <- !is.na(iso) & nzchar(iso) & !is.na(ac)
    if (any(ok)) {
      if ("year" %in% names(la)) {
        la_yr <- as.integer(la[["year"]])
        ok <- ok & !is.na(la_yr) & (la_yr %in% years)
        if (any(ok)) {
          parts[[length(parts) + 1L]] <- unique(data.table::data.table(
            iso3c = iso[ok],
            year = la_yr[ok],
            area_code = ac[ok]
          ))
        }
      } else {
        pairs <- unique(data.table::data.table(
          iso3c = iso[ok],
          area_code = ac[ok]
        ))
        parts[[length(parts) + 1L]] <- data.table::data.table(
          iso3c = rep(pairs[["iso3c"]], times = length(years)),
          year = rep(years, each = nrow(pairs)),
          area_code = rep(pairs[["area_code"]], times = length(years))
        )
      }
    }
  }

  # Policy 11 / #1718: year-aware ISO3 -> area_code bridge from
  # `whep::polity_area_crosswalk`.
  cw_bridge <- data.table::as.data.table(.iso3_year_area_bridge(
    years = years,
    code_col = "polity_area_code",
    include_unmapped = TRUE,
    collapse_pre_split = TRUE
  ))
  if (nrow(cw_bridge) > 0L) {
    cw_bridge <- unique(data.table::data.table(
      iso3c = as.character(cw_bridge[["iso3c"]]),
      year = as.integer(cw_bridge[["year"]]),
      area_code = as.integer(cw_bridge[["area_code"]])
    ))
    if (length(parts) > 0L) {
      covered <- paste(
        parts[[1L]][["iso3c"]],
        parts[[1L]][["year"]],
        sep = "\x1f"
      )
      cw_keys <- paste(cw_bridge[["iso3c"]], cw_bridge[["year"]], sep = "\x1f")
      cw_bridge <- cw_bridge[!(cw_keys %in% covered)]
    }
    if (nrow(cw_bridge) > 0L) {
      parts[[length(parts) + 1L]] <- cw_bridge
    }
  }

  if (length(parts) == 0L) {
    return(data.table::data.table(
      iso3c = character(0),
      year = integer(0),
      area_code = integer(0)
    ))
  }
  unique(data.table::rbindlist(parts, use.names = TRUE))
}

.aggregate_pop_by_bridge <- function(dt_iso, bridge) {
  if (is.null(bridge) || nrow(bridge) == 0L || nrow(dt_iso) == 0L) {
    return(NULL)
  }
  joined <- merge(
    dt_iso,
    bridge,
    by = c("iso3c", "year"),
    allow.cartesian = TRUE,
    sort = FALSE
  )
  if (nrow(joined) == 0L) {
    return(NULL)
  }
  joined_pop <- joined[["pop"]]
  joined_gdp <- joined[["gdppc"]]
  ok_gdp <- is.finite(joined_gdp) &
    joined_gdp > 0 &
    is.finite(joined_pop) &
    joined_pop > 0
  data.table::set(
    joined,
    j = "..gdp_num",
    value = ifelse(ok_gdp, joined_gdp * joined_pop, 0)
  )
  data.table::set(
    joined,
    j = "..gdp_den",
    value = ifelse(ok_gdp, joined_pop, 0)
  )

  out <- joined[,
    list(
      pop = sum(.SD[["pop"]], na.rm = TRUE),
      ..gdp_num = sum(.SD[["..gdp_num"]], na.rm = TRUE),
      ..gdp_den = sum(.SD[["..gdp_den"]], na.rm = TRUE)
    ),
    by = c("year", "area_code")
  ]
  pop_sum <- out[["pop"]]
  pop_sum[pop_sum <= 0] <- NA_real_
  gdp_den <- out[["..gdp_den"]]
  gdp_w <- ifelse(gdp_den > 0, out[["..gdp_num"]] / gdp_den, NA_real_)
  gdp_w[!is.finite(gdp_w) | gdp_w <= 0] <- NA_real_

  data.table::data.table(
    year = as.integer(out[["year"]]),
    area_code = as.integer(out[["area_code"]]),
    pop = pop_sum,
    gdppc = gdp_w
  )
}

.theil_sen_slope <- function(x, y) {
  n <- length(x)
  if (n < 2L) {
    return(0)
  }
  idx_i <- rep(seq_len(n - 1L), times = rev(seq_len(n - 1L)))
  idx_j <- sequence(rev(seq_len(n - 1L)), from = seq.int(2L, n))
  dx <- x[idx_j] - x[idx_i]
  ok <- dx > 0
  if (!any(ok)) {
    return(0)
  }
  stats::median((y[idx_j[ok]] - y[idx_i[ok]]) / dx[ok])
}

.yield_flag_lookup <- function(df) {
  if (!("fao_flag" %in% names(df))) {
    return(NULL)
  }
  dt <- data.table::as.data.table(df)
  flg <- as.character(dt[["fao_flag"]])
  unt <- as.character(dt[["unit"]])
  keep <- (unt %in% c("tonnes", "t")) & !is.na(flg) & nzchar(flg)
  if (!any(keep)) {
    return(NULL)
  }
  sub <- data.table::data.table(
    year = as.integer(dt[["year"]][keep]),
    area_code = as.integer(dt[["area_code"]][keep]),
    item_prod_code = dt[["item_prod_code"]][keep],
    fao_flag = flg[keep]
  )
  out <- sub[,
    list(
      fao_flag = if (data.table::uniqueN(.SD[["fao_flag"]]) == 1L) {
        .SD[["fao_flag"]][1L]
      } else {
        NA_character_
      }
    ),
    by = c("year", "area_code", "item_prod_code")
  ]
  out[!is.na(out[["fao_flag"]])]
}

# Policy 8: Flag-weighted + de-trended robust pre-1961 anchor observation SD.
# Maps FAOSTAT flags through `default_flag_reliability()` and inflates `obs_sd`
# on the first observed anchor year in `anchor_window` (1961-1965) when it is a
# single-year outlier relative to BOTH the Theil-Sen de-trended level and the
# flat median of the remaining anchor years. Genuine monotonic trends do not
# trigger inflation, and series with pre-1961 `historical_*` anchors stay
# untouched.
.compute_robust_anchor_sd <- function(
  dt,
  group_cols,
  value_col,
  proxy_col = NULL,
  beta_col = NULL,
  flag_col = NULL,
  anchor_window = 1961L:1965L,
  k_thresh = 3.0,
  min_dev = 0.08,
  sd_mult = 2.0
) {
  n <- nrow(dt)
  if (n == 0L) {
    return(numeric(0))
  }

  out_sd <- rep(0.03, n)
  if (!is.null(flag_col) && flag_col %in% names(dt)) {
    rel <- default_flag_reliability()
    flgs <- as.character(dt[[flag_col]])
    mapped <- as.numeric(rel$obs_sd_log[match(flgs, as.character(rel$flag))])
    mapped[is.na(mapped)] <- 0.20
    out_sd <- mapped
  }

  yr <- as.integer(dt[["year"]])
  val <- as.numeric(dt[[value_col]])
  pos_val <- is.finite(val) & val > 0

  win_lo <- min(anchor_window)
  win_hi <- max(anchor_window)

  if (!is.null(proxy_col) && proxy_col %in% names(dt)) {
    px <- as.numeric(dt[[proxy_col]])
    ok_px <- is.finite(px) & px > 0
    beta_v <- if (!is.null(beta_col) && beta_col %in% names(dt)) {
      bv <- as.numeric(dt[[beta_col]])
      bv[!is.finite(bv)] <- 1.0
      bv
    } else {
      rep(1.0, n)
    }
  } else {
    px <- rep(1.0, n)
    ok_px <- rep(TRUE, n)
    beta_v <- rep(0.0, n)
  }

  in_win <- pos_val & ok_px & !is.na(yr) & yr >= win_lo & yr <= win_hi
  if (!any(in_win)) {
    return(pmax(out_sd, 1e-4))
  }

  skey <- .bc_composite_key(dt, group_cols)
  has_pre <- unique(skey[pos_val & !is.na(yr) & yr < win_lo])

  cand_idx <- which(in_win & !(skey %in% has_pre))
  if (length(cand_idx) == 0L) {
    return(pmax(out_sd, 1e-4))
  }

  z_cand <- log(val[cand_idx]) - beta_v[cand_idx] * log(px[cand_idx])
  yr_cand <- yr[cand_idx]
  groups <- split(seq_along(cand_idx), skey[cand_idx])

  for (g in groups) {
    if (length(g) < 4L) {
      next
    }
    ord <- order(yr_cand[g])
    g <- g[ord]
    yrs_g <- yr_cand[g]
    z_g <- z_cand[g]

    yrs_rest <- yrs_g[-1L]
    z_rest <- z_g[-1L]
    sl <- .theil_sen_slope(yrs_rest, z_rest)
    sl_cap <- max(-0.15, min(0.15, sl))

    z_hat_trend <- stats::median(z_rest - sl_cap * (yrs_rest - yrs_g[[1L]]))
    z_hat_level <- stats::median(z_rest)
    dev_eff <- min(abs(z_g[[1L]] - z_hat_trend), abs(z_g[[1L]] - z_hat_level))

    resid_rest <- z_rest - (z_hat_trend + sl_cap * (yrs_rest - yrs_g[[1L]]))
    sc <- max(0.025, 1.4826 * stats::median(abs(resid_rest)))

    if (is.finite(dev_eff) && dev_eff > max(min_dev, k_thresh * sc)) {
      row_i <- cand_idx[[g[[1L]]]]
      out_sd[[row_i]] <- sqrt(out_sd[[row_i]]^2 + (sd_mult * dev_eff)^2)
    }
  }

  pmax(out_sd, 1e-4)
}

.fill_pre_faostat_ssm <- function(
  df,
  land_wide,
  pop_wide = NULL,
  join_keys = c("year", "area"),
  land_label = "LUH2"
) {
  id_cols <- c(
    "area_code",
    "item_prod",
    "item_prod_code",
    "item_cbs",
    "item_cbs_code",
    "land_use",
    "live_anim",
    "live_anim_code",
    "unit"
  )
  livestock_units <- c("t_head", "t_LU")
  fill_cols <- setdiff(id_cols, c("live_anim", "live_anim_code"))

  pre_years <- df |>
    dplyr::filter(.data$year < 1962) |>
    dplyr::pull(.data$year) |>
    unique() |>
    sort()

  anchor_end <- 1975L
  base_rows <- df |>
    dplyr::filter(
      .data$year <= anchor_end,
      !is.na(.data$area),
      !is.na(.data$area_code),
      !is.na(.data$item_prod),
      !is.na(.data$item_prod_code),
      !is.na(.data$unit)
    )

  pre_base <- base_rows |>
    dplyr::filter(.data$year < 1962) |>
    dplyr::mutate(
      .observed_value = !is.na(.data$value),
      .observed_source = .data$source
    )

  if (nrow(pre_base) == 0L || length(pre_years) == 0L) {
    out <- df
    if (!rlang::has_name(out, ".backcast_sd_log")) {
      out$.backcast_sd_log <- NA_real_
    }
    return(out)
  }

  pre <- .complete_year_nesting_dt(
    pre_base,
    id_cols = id_cols,
    years = pre_years
  ) |>
    .label_completed_rows(id_cols)

  post_anchor <- data.table::as.data.table(
    base_rows |>
      dplyr::filter(.data$year >= 1962, .data$year <= anchor_end)
  )
  data.table::set(
    post_anchor,
    j = ".observed_value",
    value = !is.na(post_anchor[["value"]])
  )
  data.table::set(
    post_anchor,
    j = ".observed_source",
    value = post_anchor[["source"]]
  )

  if (nrow(post_anchor) > 0L) {
    anchor_key_set <- unique(.bc_composite_key(pre, id_cols))
    post_keys <- .bc_composite_key(post_anchor, id_cols)
    post_anchor <- post_anchor[post_keys %in% anchor_key_set]
  }

  panel <- data.table::rbindlist(
    list(pre, post_anchor),
    use.names = TRUE,
    fill = TRUE
  )
  panel <- merge(
    panel,
    data.table::as.data.table(land_wide),
    by = join_keys,
    all.x = TRUE,
    sort = FALSE
  )
  .warn_unmatched_land(
    panel[panel[["year"]] < 1962L],
    land_wide,
    join_keys,
    livestock_units
  )

  if (!is.null(pop_wide) && "area_code" %in% join_keys) {
    pw <- data.table::as.data.table(pop_wide)
    data.table::set(
      panel,
      j = "area_code_int",
      value = as.integer(panel[["area_code"]])
    )
    pw_join <- data.table::data.table(
      year = as.integer(pw[["year"]]),
      area_code_int = as.integer(pw[["area_code"]]),
      pop = as.numeric(pw[["pop"]]),
      gdppc = as.numeric(pw[["gdppc"]])
    )
    panel <- merge(
      panel,
      pw_join,
      by = c("year", "area_code_int"),
      all.x = TRUE,
      sort = FALSE
    )
    data.table::set(panel, j = "area_code_int", value = NULL)
  } else {
    data.table::set(panel, j = "pop", value = NA_real_)
    data.table::set(panel, j = "gdppc", value = NA_real_)
  }

  id_key <- .bc_composite_key(panel, id_cols)
  is_hist_row <- (panel[[".observed_value"]] %in% TRUE) &
    !is.na(panel[[".observed_source"]]) &
    stringr::str_starts(panel[[".observed_source"]], "historical_")
  hist_keys <- unique(id_key[is_hist_row])
  data.table::set(
    panel,
    j = ".historical_anchor",
    value = id_key %in% hist_keys
  )

  panel <- .assign_ssm_backcast_proxies(
    panel,
    fill_cols,
    livestock_units,
    land_label
  )

  fill_key <- .bc_composite_key(panel, fill_cols)
  px_vec <- panel[["..proxy"]]
  yr_vec <- panel[["year"]]
  ok_px <- is.finite(px_vec) & px_vec > 0
  can_px_keys <- intersect(
    unique(fill_key[ok_px & yr_vec < 1962L]),
    unique(fill_key[ok_px & yr_vec >= 1961L])
  )
  liv_y_keys <- unique(fill_key[panel[["unit"]] %in% livestock_units])

  can_proxy_vec <- fill_key %in% can_px_keys
  is_liv_y_vec <- fill_key %in% liv_y_keys

  data.table::set(panel, j = ".val_filled", value = panel[["value"]])
  data.table::set(panel, j = ".backcast_sd_log", value = NA_real_)

  flag_nm <- if ("fao_flag" %in% names(panel)) "fao_flag" else NULL
  drop_imp_cols <- c(
    "value_raw",
    "value_estimate",
    "status",
    "method",
    "sd_log",
    "lower",
    "upper",
    "distance",
    "gap_position"
  )

  proxy_dt <- panel[can_proxy_vec]
  if (nrow(proxy_dt) > 0L) {
    data.table::set(
      proxy_dt,
      j = "..anchor_obs_sd",
      value = .compute_robust_anchor_sd(
        proxy_dt,
        group_cols = fill_cols,
        value_col = "value",
        proxy_col = "..proxy",
        beta_col = "..proxy_beta",
        flag_col = flag_nm
      )
    )
    imp_res <- impute_whep_panel(
      proxy_dt,
      value_col = value,
      time_col = year,
      .by = fill_cols,
      method = "ssm_proxy",
      options = list(
        proxy_col = "..proxy",
        proxy_beta_col = "..proxy_beta",
        obs_sd_col = "..anchor_obs_sd",
        sd_scale = .ssm_backcast_sd_scale(),
        denoise_observed = FALSE
      )
    )
    proxy_dt <- data.table::as.data.table(imp_res)
    data.table::set(proxy_dt, j = ".val_filled", value = proxy_dt[["value"]])
    data.table::set(
      proxy_dt,
      j = ".backcast_sd_log",
      value = proxy_dt[["sd_log"]]
    )
    data.table::set(proxy_dt, j = drop_imp_cols, value = NULL)
    data.table::set(proxy_dt, j = "..anchor_obs_sd", value = NULL)
  }

  local_dt <- panel[!can_proxy_vec & is_liv_y_vec]
  if (nrow(local_dt) > 0L) {
    data.table::set(
      local_dt,
      j = "..anchor_obs_sd",
      value = .compute_robust_anchor_sd(
        local_dt,
        group_cols = fill_cols,
        value_col = "value",
        proxy_col = NULL,
        flag_col = flag_nm
      )
    )
    imp_res_l <- impute_whep_panel(
      local_dt,
      value_col = value,
      time_col = year,
      .by = fill_cols,
      method = "ssm_local",
      options = list(
        obs_sd_col = "..anchor_obs_sd",
        sd_scale = .ssm_backcast_sd_scale(),
        denoise_observed = FALSE
      )
    )
    local_dt <- data.table::as.data.table(imp_res_l)
    data.table::set(local_dt, j = ".val_filled", value = local_dt[["value"]])
    data.table::set(
      local_dt,
      j = ".backcast_sd_log",
      value = local_dt[["sd_log"]]
    )
    data.table::set(local_dt, j = "..ssm_source", value = "SSM_local_yield")
    data.table::set(local_dt, j = drop_imp_cols, value = NULL)
    data.table::set(local_dt, j = "..anchor_obs_sd", value = NULL)
  }

  unfilled_dt <- panel[!can_proxy_vec & !is_liv_y_vec]

  combined <- data.table::rbindlist(
    list(proxy_dt, local_dt, unfilled_dt),
    use.names = TRUE,
    fill = TRUE
  )
  pre_out <- combined[combined[["year"]] < 1962L]

  obs_flag <- pre_out[[".observed_value"]] %in% TRUE
  obs_src <- pre_out[[".observed_source"]]
  hist_anc <- pre_out[[".historical_anchor"]] %in% TRUE
  ssm_src <- pre_out[["..ssm_source"]]

  val_final <- data.table::fifelse(
    obs_flag,
    pre_out[["value"]],
    pre_out[[".val_filled"]]
  )
  src_final <- data.table::fifelse(
    obs_flag & !is.na(obs_src),
    obs_src,
    data.table::fifelse(
      !is.na(val_final) & hist_anc,
      paste0("historical_", ssm_src),
      data.table::fifelse(!is.na(val_final), ssm_src, NA_character_)
    )
  )
  sd_final <- pre_out[[".backcast_sd_log"]]
  sd_final[obs_flag] <- NA_real_

  data.table::set(pre_out, j = "value", value = val_final)
  data.table::set(pre_out, j = "source", value = src_final)
  data.table::set(pre_out, j = ".backcast_sd_log", value = sd_final)

  drop_cols <- intersect(
    c(
      ".observed_value",
      ".observed_source",
      ".historical_anchor",
      ".land_label",
      "pop",
      "gdppc",
      "..proxy",
      "..proxy_beta",
      "..ssm_source",
      ".val_filled"
    ),
    names(pre_out)
  )
  if (length(drop_cols) > 0L) {
    data.table::set(pre_out, j = drop_cols, value = NULL)
  }

  post <- data.table::as.data.table(df |> dplyr::filter(.data$year > 1961))
  data.table::set(post, j = ".backcast_sd_log", value = NA_real_)

  dplyr::bind_rows(tibble::as_tibble(pre_out), tibble::as_tibble(post))
}

.assign_ssm_backcast_proxies <- function(
  panel,
  fill_cols,
  livestock_units,
  land_label
) {
  gran_codes <- .granivore_anim_codes()
  anim_code <- dplyr::coalesce(
    suppressWarnings(as.numeric(panel[["live_anim_code"]])),
    suppressWarnings(as.numeric(panel[["item_prod_code"]]))
  )
  is_gran <- !is.na(anim_code) & (anim_code %in% gran_codes)
  is_liv_yield <- panel[["unit"]] %in% livestock_units
  is_crop <- !is_liv_yield & (panel[["land_use"]] %in% "Cropland")
  is_liv_stock <- !is_liv_yield &
    !is_crop &
    (panel[["unit"]] %in% c("heads", "LU"))
  is_liv_tonnes <- !is_liv_yield & !is_crop & !is_liv_stock

  row_label <- if (rlang::has_name(panel, ".land_label")) {
    dplyr::coalesce(panel[[".land_label"]], land_label)
  } else {
    rep(land_label, nrow(panel))
  }

  crop_v <- panel[["Cropland"]]
  agri_v <- panel[["agriland"]]
  pop_v <- panel[["pop"]]
  gdp_v <- panel[["gdppc"]]
  yr_v <- panel[["year"]]

  ok_crop <- is.finite(crop_v) & crop_v > 0
  ok_agri <- is.finite(agri_v) & agri_v > 0
  ok_pop <- is.finite(pop_v) & pop_v > 0
  ok_gdp <- is.finite(gdp_v) & gdp_v > 0

  fkey <- .bc_composite_key(panel, fill_cols)
  pre_mask <- yr_v < 1962L
  anc_mask <- yr_v >= 1961L

  has_crop <- fkey %in%
    intersect(
      unique(fkey[ok_crop & pre_mask]),
      unique(fkey[ok_crop & anc_mask])
    )
  has_agri <- fkey %in%
    intersect(
      unique(fkey[ok_agri & pre_mask]),
      unique(fkey[ok_agri & anc_mask])
    )
  has_pop <- fkey %in%
    intersect(unique(fkey[ok_pop & pre_mask]), unique(fkey[ok_pop & anc_mask]))
  has_gdp <- fkey %in%
    intersect(unique(fkey[ok_gdp & pre_mask]), unique(fkey[ok_gdp & anc_mask]))

  n <- nrow(panel)
  stock_px <- rep(NA_real_, n)
  stock_src <- rep(NA_character_, n)

  is_liv_main <- is_liv_stock | is_liv_tonnes

  idx_gran_pop <- is_liv_main & is_gran & has_pop
  stock_px[idx_gran_pop] <- pop_v[idx_gran_pop]
  stock_src[idx_gran_pop] <- "SSM_pop"

  idx_gran_agri <- is_liv_main & is_gran & !has_pop & has_agri
  stock_px[idx_gran_agri] <- agri_v[idx_gran_agri]
  stock_src[idx_gran_agri] <- paste0(row_label[idx_gran_agri], "_SSM_agriland")

  idx_graz_both <- is_liv_main & !is_gran & has_agri & has_pop
  stock_px[idx_graz_both] <- sqrt(agri_v[idx_graz_both] * pop_v[idx_graz_both])
  stock_src[idx_graz_both] <- paste0(
    row_label[idx_graz_both],
    "_SSM_agriland_pop"
  )

  idx_graz_agri <- is_liv_main & !is_gran & has_agri & !has_pop
  stock_px[idx_graz_agri] <- agri_v[idx_graz_agri]
  stock_src[idx_graz_agri] <- paste0(row_label[idx_graz_agri], "_SSM_agriland")

  idx_graz_pop <- is_liv_main & !is_gran & !has_agri & has_pop
  stock_px[idx_graz_pop] <- pop_v[idx_graz_pop]
  stock_src[idx_graz_pop] <- "SSM_pop"

  yield_px <- rep(NA_real_, n)
  yield_px[has_gdp] <- gdp_v[has_gdp]
  yield_px[!has_gdp & has_pop] <- pop_v[!has_gdp & has_pop]

  proxy_vec <- rep(NA_real_, n)
  beta_vec <- rep(1.0, n)
  src_vec <- rep(NA_character_, n)

  idx_c_land <- is_crop & has_crop
  proxy_vec[idx_c_land] <- crop_v[idx_c_land]
  src_vec[idx_c_land] <- paste0(row_label[idx_c_land], "_SSM_cropland")

  idx_c_pop <- is_crop & !has_crop & has_pop
  proxy_vec[idx_c_pop] <- pop_v[idx_c_pop]
  src_vec[idx_c_pop] <- "SSM_pop"

  proxy_vec[is_liv_stock] <- stock_px[is_liv_stock]
  src_vec[is_liv_stock] <- stock_src[is_liv_stock]

  has_yp_lt <- is_liv_tonnes & is.finite(yield_px) & yield_px > 0
  proxy_vec[is_liv_tonnes] <- stock_px[is_liv_tonnes]
  proxy_vec[has_yp_lt] <- stock_px[has_yp_lt] * (yield_px[has_yp_lt]^0.25)
  src_vec[is_liv_tonnes] <- stock_src[is_liv_tonnes]

  idx_ly_gdp <- is_liv_yield & has_gdp
  proxy_vec[idx_ly_gdp] <- gdp_v[idx_ly_gdp]
  beta_vec[idx_ly_gdp] <- 0.25
  src_vec[idx_ly_gdp] <- "SSM_gdppc_yield"

  idx_ly_pop <- is_liv_yield & !has_gdp & has_pop
  proxy_vec[idx_ly_pop] <- pop_v[idx_ly_pop]
  beta_vec[idx_ly_pop] <- 0.25
  src_vec[idx_ly_pop] <- "SSM_pop_yield"

  data.table::set(panel, j = "..proxy", value = proxy_vec)
  data.table::set(panel, j = "..proxy_beta", value = beta_vec)
  data.table::set(panel, j = "..ssm_source", value = src_vec)
  panel
}

.backcast_crop_yields_ssm <- function(
  wide,
  pop_wide = NULL,
  flag_lookup = NULL
) {
  if (!data.table::is.data.table(wide)) {
    data.table::setDT(wide)
  }
  by_cols <- c("area_code", "item_prod_code")

  data.table::set(wide, j = ".sd_log_t_ha", value = NA_real_)
  w_key <- .bc_composite_key(wide, by_cols)
  need_mask <- wide[["year"]] < 1961L &
    is.na(wide[["t_ha"]]) &
    !is.na(wide[["ha"]]) &
    wide[["ha"]] > 0
  need_keys <- unique(w_key[need_mask])
  if (length(need_keys) == 0L) {
    return(wide)
  }

  sub <- wide[(w_key %in% need_keys) & wide[["year"]] <= 1975L]

  if (!is.null(pop_wide)) {
    pw <- data.table::as.data.table(pop_wide)
    pw_join <- data.table::data.table(
      year = as.integer(pw[["year"]]),
      area_code = as.integer(pw[["area_code"]]),
      ..pop_y = as.numeric(pw[["pop"]])
    )
    sub <- merge(
      sub,
      pw_join,
      by = c("year", "area_code"),
      all.x = TRUE,
      sort = FALSE
    )
  } else {
    data.table::set(sub, j = "..pop_y", value = NA_real_)
  }

  skey <- .bc_composite_key(sub, by_cols)
  yr_s <- sub[["year"]]
  iy_v <- as.numeric(sub[["yield"]])
  pop_v <- as.numeric(sub[["..pop_y"]])
  ok_iy <- is.finite(iy_v) & iy_v > 0
  ok_pop <- is.finite(pop_v) & pop_v > 0

  iy_keys <- intersect(
    unique(skey[ok_iy & yr_s < 1961L]),
    unique(skey[ok_iy & yr_s >= 1961L])
  )
  pop_keys <- intersect(
    unique(skey[ok_pop & yr_s < 1961L]),
    unique(skey[ok_pop & yr_s >= 1961L])
  )

  has_iy <- skey %in% iy_keys
  has_pop <- skey %in% pop_keys
  y_proxy <- ifelse(has_iy, iy_v, ifelse(has_pop, pop_v, NA_real_))
  y_beta <- ifelse(has_iy, 1.0, 0.5)

  data.table::set(sub, j = "..y_proxy", value = y_proxy)
  data.table::set(sub, j = "..y_beta", value = y_beta)

  # Keep rows <= 1961 plus post-1961 rows where the chosen yield proxy is
  # active. For `international-yields` (which ends at 1961 and is already
  # synchronized to FAOSTAT 1961), dropping inactive 1962-1975 rows prevents a
  # zero-drift pull from 1962; for `pop^0.50` fallback (active through 1975),
  # all 1961-1975 rows enter robust multi-year anchoring.
  keep_sub <- sub[["year"]] <= 1961L |
    (is.finite(sub[["..y_proxy"]]) & sub[["..y_proxy"]] > 0)
  sub <- sub[keep_sub]

  sub_agg <- sub[,
    list(
      t_ha = mean(.SD[["t_ha"]], na.rm = TRUE),
      ..y_proxy = mean(.SD[["..y_proxy"]], na.rm = TRUE),
      ..y_beta = .SD[["..y_beta"]][1L]
    ),
    by = c("area_code", "item_prod_code", "year")
  ]
  tha_v <- sub_agg[["t_ha"]]
  tha_v[is.nan(tha_v)] <- NA_real_
  data.table::set(sub_agg, j = "t_ha", value = tha_v)
  yp_v <- sub_agg[["..y_proxy"]]
  yp_v[is.nan(yp_v)] <- NA_real_
  data.table::set(sub_agg, j = "..y_proxy", value = yp_v)

  flag_nm <- NULL
  if (
    !is.null(flag_lookup) &&
      nrow(flag_lookup) > 0L &&
      all(
        c("year", "area_code", "item_prod_code", "fao_flag") %in%
          names(flag_lookup)
      )
  ) {
    sub_agg <- merge(
      sub_agg,
      flag_lookup,
      by = c("year", "area_code", "item_prod_code"),
      all.x = TRUE,
      sort = FALSE
    )
    flag_nm <- "fao_flag"
  }

  data.table::set(
    sub_agg,
    j = "..anchor_obs_sd",
    value = .compute_robust_anchor_sd(
      sub_agg,
      group_cols = by_cols,
      value_col = "t_ha",
      proxy_col = "..y_proxy",
      beta_col = "..y_beta",
      flag_col = flag_nm
    )
  )

  imp <- impute_whep_panel(
    sub_agg,
    value_col = t_ha,
    time_col = year,
    .by = by_cols,
    method = "ssm_proxy",
    options = list(
      proxy_col = "..y_proxy",
      proxy_beta_col = "..y_beta",
      obs_sd_col = "..anchor_obs_sd",
      sd_scale = .ssm_backcast_sd_scale(),
      denoise_observed = FALSE
    )
  )
  imp_dt <- data.table::as.data.table(imp)
  ok_imp <- imp_dt[["year"]] < 1961L &
    is.finite(imp_dt[["t_ha"]]) &
    imp_dt[["t_ha"]] > 0
  imp_dt <- imp_dt[ok_imp]

  if (nrow(imp_dt) > 0L) {
    join_cols <- c("area_code", "item_prod_code", "year")
    w_jkey <- .bc_composite_key(wide, join_cols)
    i_jkey <- .bc_composite_key(imp_dt, join_cols)
    idx <- match(w_jkey, i_jkey)
    fill_row <- !is.na(idx) & is.na(wide[["t_ha"]])
    if (any(fill_row)) {
      t_vec <- wide[["t_ha"]]
      s_vec <- wide[[".sd_log_t_ha"]]
      t_vec[fill_row] <- imp_dt[["t_ha"]][idx[fill_row]]
      s_vec[fill_row] <- imp_dt[["sd_log"]][idx[fill_row]]
      data.table::set(wide, j = "t_ha", value = t_vec)
      data.table::set(wide, j = ".sd_log_t_ha", value = s_vec)
    }
  }
  wide
}

.production_uncertainty_lookup <- function(prod_long, wide_with_y_sd = NULL) {
  by_cols <- .production_flag_key()
  dt <- data.table::as.data.table(prod_long)
  if (!(".backcast_sd_log" %in% names(dt))) {
    return(data.table::data.table())
  }
  bc_v <- dt[[".backcast_sd_log"]]
  dt_ok <- dt[is.finite(bc_v) & bc_v >= 0]
  base_sd <- dt_ok[,
    list(.sd_log = mean(.SD[[".backcast_sd_log"]], na.rm = TRUE)),
    by = by_cols
  ]
  data.table::set(base_sd, j = "unit", value = as.character(base_sd[["unit"]]))

  if (
    is.null(wide_with_y_sd) ||
      !(".sd_log_t_ha" %in% names(wide_with_y_sd))
  ) {
    return(base_sd)
  }

  w <- data.table::as.data.table(wide_with_y_sd)
  y_sd_v <- w[[".sd_log_t_ha"]]
  w_y <- w[is.finite(y_sd_v) & y_sd_v >= 0]
  key_meta <- setdiff(by_cols, "unit")
  y_rows <- w_y[, key_meta, with = FALSE]
  data.table::set(y_rows, j = "unit", value = "t_ha")
  data.table::set(y_rows, j = ".sd_log", value = w_y[[".sd_log_t_ha"]])

  ha_sub <- base_sd[base_sd[["unit"]] == "ha"]
  ha_sd <- ha_sub[,
    list(.sd_ha = mean(.SD[[".sd_log"]], na.rm = TRUE)),
    by = c("year", "area_code", "item_prod_code")
  ]
  y_sd_key <- y_rows[,
    list(.sd_y = mean(.SD[[".sd_log"]], na.rm = TRUE)),
    by = c("year", "area_code", "item_prod_code")
  ]

  w_t <- w[
    w[["year"]] < 1961L & !is.na(w[["ha"]]) & !is.na(w[["tonnes"]]),
    key_meta,
    with = FALSE
  ]
  prop_dt <- merge(
    w_t,
    ha_sd,
    by = c("year", "area_code", "item_prod_code"),
    all.x = TRUE,
    sort = FALSE
  )
  prop_dt <- merge(
    prop_dt,
    y_sd_key,
    by = c("year", "area_code", "item_prod_code"),
    all.x = TRUE,
    sort = FALSE
  )
  sd_ha_v <- prop_dt[[".sd_ha"]]
  sd_y_v <- prop_dt[[".sd_y"]]
  sd_t_v <- ifelse(
    is.finite(sd_ha_v) & is.finite(sd_y_v),
    sqrt(sd_ha_v^2 + sd_y_v^2),
    dplyr::coalesce(sd_ha_v, sd_y_v)
  )
  ok_t <- is.finite(sd_t_v)
  t_rows <- prop_dt[ok_t, key_meta, with = FALSE]
  data.table::set(t_rows, j = "unit", value = "tonnes")
  data.table::set(t_rows, j = ".sd_log", value = sd_t_v[ok_t])

  all_sd <- data.table::rbindlist(
    list(base_sd[base_sd[["unit"]] != "t_ha"], y_rows),
    use.names = TRUE,
    fill = TRUE
  )
  if (nrow(t_rows) > 0L) {
    is_pre_t <- all_sd[["unit"]] == "tonnes" & all_sd[["year"]] < 1961L
    all_sd <- data.table::rbindlist(
      list(all_sd[!is_pre_t], t_rows, all_sd[is_pre_t]),
      use.names = TRUE,
      fill = TRUE
    )
  }
  all_sd[,
    list(.sd_log = .SD[[".sd_log"]][1L]),
    by = by_cols
  ]
}

.attach_production_uncertainty <- function(df, unc_lookup) {
  dt <- data.table::as.data.table(df)
  data.table::set(dt, j = ".backcast_sd_log", value = NA_real_)
  if (is.null(unc_lookup) || nrow(unc_lookup) == 0L) {
    return(dt)
  }
  join_cols <- .production_flag_key()
  dt_key <- .bc_composite_key(dt, join_cols)
  ul_key <- .bc_composite_key(unc_lookup, join_cols)
  idx <- match(dt_key, ul_key)
  hit <- !is.na(idx)
  if (any(hit)) {
    sd_vec <- dt[[".backcast_sd_log"]]
    sd_vec[hit] <- unc_lookup[[".sd_log"]][idx[hit]]
    data.table::set(dt, j = ".backcast_sd_log", value = sd_vec)
  }
  dt
}

.finalise_prod_uncertainty <- function(df, level = 0.90) {
  out <- tibble::as_tibble(df)
  src <- as.character(out$source)
  flg <- as.character(out$fao_flag)
  unt <- as.character(out$unit)
  val <- as.numeric(out$value)

  is_obs_src <- !is.na(flg) |
    src %in% c("FAOSTAT_prod", "EuropeAgriDB") |
    (!is.na(src) & stringr::str_starts(src, "historical_"))
  is_imp_src <- !is.na(src) &
    (stringr::str_starts(src, "LUH2_cropland") |
      stringr::str_starts(src, "LUH2_agriland") |
      stringr::str_starts(src, "LUH2_polity_") |
      stringr::str_starts(src, "LUH2_SSM_") |
      stringr::str_starts(src, "SSM_") |
      stringr::str_starts(src, "historical_LUH2_") |
      stringr::str_starts(src, "historical_SSM_") |
      src == "historical_fill_linear" |
      stringr::str_starts(src, "fill_linear") |
      stringr::str_starts(src, "imputed_") |
      stringr::str_starts(src, "DM_yield_estimate") |
      src == "Estimated")
  is_derived_unit <- unt %in%
    c("t_ha", "t_LU", "t_head", "LU", "heads", "slaughtered_heads") |
    (!is.na(src) & src == "LUH2_grassland")

  imp_status <- ifelse(
    is_imp_src,
    "imputed",
    ifelse(
      !is.na(flg),
      "observed",
      ifelse(
        is_derived_unit,
        "derived",
        ifelse(is_obs_src, "observed", "derived")
      )
    )
  )

  rel <- default_flag_reliability()
  flag_sd <- as.numeric(rel$obs_sd_log[match(flg, as.character(rel$flag))])

  bc_sd <- if (".backcast_sd_log" %in% names(out)) {
    as.numeric(out$.backcast_sd_log)
  } else {
    rep(NA_real_, nrow(out))
  }

  sd_log <- dplyr::coalesce(bc_sd, flag_sd)
  sd_log[is.na(sd_log) & imp_status == "observed"] <- 0.15

  z <- stats::qnorm(0.5 + level / 2)
  has_pos <- is.finite(val) & val > 0 & is.finite(sd_log) & sd_log >= 0
  is_zero <- is.finite(val) & val == 0

  lower <- rep(NA_real_, nrow(out))
  upper <- rep(NA_real_, nrow(out))
  lower[has_pos] <- val[has_pos] * exp(-z * sd_log[has_pos])
  upper[has_pos] <- val[has_pos] * exp(z * sd_log[has_pos])
  lower[is_zero] <- 0
  upper[is_zero] <- 0
  sd_log[is_zero] <- 0

  out$imputation_status <- imp_status
  out$value_sd_log <- sd_log
  out$value_lower <- lower
  out$value_upper <- upper
  out$.backcast_sd_log <- NULL
  out
}
