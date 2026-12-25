.prepare_historical_cbs <- function(historical_data, years) {
  if (is.null(historical_data)) {
    return(.empty_historical_cbs())
  }

  raw <- .read_historical_production(historical_data)
  if (nrow(raw) == 0L) {
    return(whep_carry_access(.empty_historical_cbs(), historical_data, raw))
  }

  missing <- setdiff(c("year", "value"), names(raw))
  has_polity <- any(c("polity_code", "reporting_polity_code") %in% names(raw))
  has_legacy <- any(c("area_code", "polity_area_code") %in% names(raw))
  has_item_code <- any(c("item_cbs_code", "item_prod_code") %in% names(raw))
  if (
    length(missing) > 0L ||
      (!has_polity && !has_legacy) ||
      !has_item_code
  ) {
    cli::cli_abort(
      c(
        "{.arg historical_data} is missing required CBS columns.",
        "x" = paste0(
          "Required columns: {.field year}, {.field value}, a polity or ",
          "legacy area code column, and one of {.field item_cbs_code} or ",
          "{.field item_prod_code}."
        ),
        if (length(missing) > 0L) {
          c("x" = "Missing: {.field {missing}}.")
        }
      )
    )
  }

  raw <- tibble::as_tibble(raw)
  n_in <- nrow(raw)
  unit <- .normalise_historical_unit(
    .coalesce_historical_cols(raw, c("unit", "Unit"))
  )
  element <- .coalesce_historical_cols(raw, c("element", "Element"))
  source <- .coalesce_historical_cols(raw, c("source", "raw_source"))
  source <- data.table::fifelse(is.na(source) | source == "", "unknown", source)
  source <- data.table::fifelse(
    startsWith(source, "historical_"),
    source,
    paste0("historical_", source)
  )

  polity_code <- .coalesce_historical_cols(
    raw,
    c("polity_code", "reporting_polity_code")
  )
  item_cbs_code <- if ("item_cbs_code" %in% names(raw)) {
    suppressWarnings(as.integer(as.numeric(raw$item_cbs_code)))
  } else {
    rep(NA_integer_, nrow(raw))
  }
  item_prod_code <- if ("item_prod_code" %in% names(raw)) {
    .normalise_historical_code(raw$item_prod_code)
  } else {
    rep(NA_character_, nrow(raw))
  }

  is_kt <- !is.na(unit) & .chr_in(unit, c("1000 tonnes", "1000 t"))
  value_multiplier <- data.table::fifelse(is_kt, 1000, 1)
  is_t <- !is.na(unit) &
    .chr_in(unit, c("t", "tonne", "tonnes", "1000 tonnes", "1000 t"))
  unit <- data.table::fifelse(is_t, "tonnes", unit)
  element <- data.table::fifelse(
    (is.na(element) | element == "") & !is.na(unit) & unit == "tonnes",
    "production",
    element
  )

  dt <- data.table::data.table(
    year = suppressWarnings(as.integer(raw$year)),
    polity_code = as.character(polity_code),
    area = .coalesce_historical_cols(
      raw,
      c("area", "area_name", "reporting_polity_name", "raw_country")
    ),
    item_cbs = .coalesce_historical_cols(
      raw,
      c("item_cbs", "item_cbs_name")
    ),
    item_cbs_code = item_cbs_code,
    item_prod_code = item_prod_code,
    element = as.character(element),
    unit = unit,
    value = suppressWarnings(as.numeric(raw$value)) * value_multiplier,
    source = source
  )
  if (has_legacy) {
    legacy_vals <- .coalesce_historical_cols(
      raw,
      c("area_code", "polity_area_code")
    )
    dt[, area_code := suppressWarnings(as.integer(as.numeric(legacy_vals)))]
    .report_historical_no_area(raw, dt$area_code, dt$year, years)
  }
  dt <- .harmonize_element_names(dt)

  valid_elements <- c(
    "domestic_supply",
    "production",
    "import",
    "export",
    "stock_variation",
    "food",
    "feed",
    "seed",
    "other_uses",
    "processing",
    "processing_primary"
  )
  dt <- dt[
    year %in%
      years &
      element %in% valid_elements &
      (is.na(unit) | unit == "" | unit == "tonnes") &
      !is.na(value) &
      is.finite(value)
  ]
  if (has_legacy) {
    dt <- dt[!is.na(area_code)]
  } else {
    dt <- dt[!is.na(polity_code) & nzchar(trimws(polity_code))]
  }
  if (nrow(dt) == 0L) {
    return(whep_carry_access(
      .empty_historical_cbs(include_legacy = has_legacy),
      historical_data,
      raw
    ))
  }

  if (has_legacy) {
    area_lookup <- .current_area_lookup(include_unmapped = TRUE)
    area_lookup <- unique(
      area_lookup[
        !is.na(area_code),
        .(area_code = as.integer(area_code), area_name)
      ],
      by = "area_code"
    )
    a_idx <- match(dt[["area_code"]], area_lookup[["area_code"]])
    dt[, area := data.table::fcoalesce(area_lookup[["area_name"]][a_idx], area)]
    need_polity <- is.na(dt$polity_code) | !nzchar(trimws(dt$polity_code))
    if (any(need_polity)) {
      dt[
        need_polity,
        polity_code := .resolve_area_year_polity(
          dt[["area_code"]][need_polity],
          year
        )
      ]
    }
  } else {
    need_label <- is.na(dt$area) | !nzchar(trimws(dt$area))
    if (any(need_label)) {
      dt[need_label, area := .polity_display_name(polity_code)]
    }
  }

  cbs_lookup <- data.table::as.data.table(whep::items_full)[
    !is.na(item_cbs_code),
    .(
      item_cbs_code = suppressWarnings(as.integer(as.numeric(item_cbs_code))),
      item_cbs_lookup = item_cbs
    )
  ]
  cbs_lookup <- unique(cbs_lookup, by = "item_cbs_code")
  prod_lookup <- data.table::as.data.table(whep::items_prod_full)[
    !is.na(item_prod_code) & !is.na(item_cbs_code),
    .(
      item_prod_code = as.character(item_prod_code),
      item_cbs_code_from_prod = suppressWarnings(
        as.integer(as.numeric(item_cbs_code))
      ),
      item_cbs_from_prod = item_cbs
    )
  ]
  prod_lookup <- unique(prod_lookup, by = "item_prod_code")

  ic_idx <- match(dt[["item_cbs_code"]], cbs_lookup[["item_cbs_code"]])
  ip_idx <- match(dt[["item_prod_code"]], prod_lookup[["item_prod_code"]])
  dt[, `:=`(
    item_cbs_code = data.table::fcoalesce(
      item_cbs_code,
      prod_lookup[["item_cbs_code_from_prod"]][ip_idx]
    ),
    item_cbs = data.table::fcoalesce(
      cbs_lookup[["item_cbs_lookup"]][ic_idx],
      prod_lookup[["item_cbs_from_prod"]][ip_idx],
      item_cbs
    )
  )]
  dt <- dt[
    !is.na(polity_code) &
      !is.na(area) &
      !is.na(item_cbs) &
      !is.na(item_cbs_code)
  ]
  if (nrow(dt) == 0L) {
    return(whep_carry_access(
      .empty_historical_cbs(include_legacy = has_legacy),
      historical_data,
      raw
    ))
  }

  # #778: `items_full` above has just overwritten every 2807 label with the
  # canonical "Rice and products", so the item name can no longer say whether
  # the row is paddy or milled -- only the source can. Keyed on source, a
  # historical rice row lands on the same milled-equivalent tonnage here as the
  # same row does through `build_primary_production()`.
  dt <- .fix_item_codes(dt, paddy_by_source = TRUE)
  key_cols <- c(
    "year",
    "polity_code",
    "item_cbs",
    "item_cbs_code",
    "element"
  )
  # Rank every row once, compute exact GForce mean value + first area, and take
  # the lowest-ranked (then alphabetical) non-NA source per group.
  dt[, .src_rank := .cbs_source_rank(source, year)]
  dt[is.na(.src_rank), .src_rank := .Machine$integer.max]
  val <- dt[,
    .(area = data.table::first(area), value = mean(value, na.rm = TRUE)),
    by = key_cols
  ]
  if (has_legacy) {
    leg_map <- unique(
      dt[, c("polity_code", "area_code"), with = FALSE],
      by = "polity_code"
    )
    val[,
      area_code := leg_map[["area_code"]][match(
        polity_code,
        leg_map$polity_code
      )]
    ]
  }
  src <- dt[!is.na(source)]
  data.table::setorderv(src, c(key_cols, ".src_rank", "source"))
  src <- unique(src, by = key_cols)
  s_hit <- .cbs_match_key_rows(src, val, key_cols)
  data.table::set(val, j = "source", value = src[["source"]][s_hit])
  out <- val[!is.nan(val[["value"]])]
  if (nrow(out) < n_in) {
    cli::cli_alert_info(
      "Kept {nrow(out)} of {n_in} harmonized historical CBS row{?s} after year/schema filtering and duplicate collapse"
    )
  }

  out_cols <- .historical_cbs_cols(include_legacy = has_legacy)
  res <- .cbs_dt_to_tibble(out[, out_cols, with = FALSE])
  whep_carry_access(res, historical_data, raw)
}

.empty_historical_cbs <- function(include_legacy = FALSE) {
  out <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    area = character(),
    item_cbs = character(),
    item_cbs_code = integer(),
    element = character(),
    source = character(),
    value = double()
  )
  if (isTRUE(include_legacy)) {
    out[["area_code"]] <- integer()
    out <- dplyr::relocate(out, "area_code", .after = "area")
  }
  out
}

.historical_cbs_cols <- function(include_legacy = FALSE) {
  legacy <- if (isTRUE(include_legacy)) "area_code" else character()
  c(
    "year",
    "polity_code",
    "area",
    legacy,
    "item_cbs",
    "item_cbs_code",
    "element",
    "source",
    "value"
  )
}

# Boundary-1 resolution from legacy `(area_code, year)` to `polity_code` using
# the reporting-era backcast anchor (Policy 1 & PR #1724: never invents
# pre-1961 polities).
.resolve_area_year_polity <- function(codes, years) {
  n <- length(codes)
  if (n == 0L) {
    return(character(0L))
  }
  ac <- suppressWarnings(as.integer(codes))
  yr <- suppressWarnings(as.integer(years))
  valid <- !is.na(ac) & !is.na(yr)
  out <- rep(NA_character_, n)
  if (!any(valid)) {
    return(out)
  }
  ac_v <- ac[valid]
  yr_v <- yr[valid]
  key <- .pack_area_year(ac_v, yr_v) %||% paste(ac_v, yr_v, sep = "_")
  keep <- !duplicated(key)
  u_keys <- data.table::data.table(year = yr_v[keep], area_code = ac_v[keep])
  res <- .add_polity_columns_dt(
    u_keys,
    code_col = "area_code",
    year_col = "year",
    include_unmapped = TRUE,
    backcast_anchor = 1961L
  )
  out[valid] <- as.character(res[["polity_code"]])[match(key, key[keep])]
  out
}

.ensure_cbs_hist_polity <- function(dt, drop_legacy = FALSE) {
  out <- if (data.table::is.data.table(dt)) {
    data.table::copy(dt)
  } else {
    data.table::setDT(as.list(dt))
  }
  has_legacy <- "area_code" %in% names(out) && "year" %in% names(out)
  if (
    "polity_code" %in%
      names(out) &&
      (nrow(out) == 0L || !all(is.na(out$polity_code)))
  ) {
    if (!is.character(out[["polity_code"]])) {
      data.table::set(
        out,
        j = "polity_code",
        value = as.character(out[["polity_code"]])
      )
    }
    if (has_legacy && nrow(out) > 0L) {
      pc_v <- out[["polity_code"]]
      u_pc <- unique(pc_v)
      bad_u <- is.na(u_pc) | !nzchar(trimws(u_pc))
      if (any(bad_u)) {
        need <- is.na(pc_v) | .chr_in(pc_v, u_pc[bad_u & !is.na(u_pc)])
        out[
          need,
          polity_code := .resolve_area_year_polity(
            out[["area_code"]][need],
            year
          )
        ]
      }
    }
  } else if (
    "reporting_polity_code" %in%
      names(out) &&
      (nrow(out) == 0L || !all(is.na(out$reporting_polity_code)))
  ) {
    out[, polity_code := as.character(reporting_polity_code)]
  } else if (has_legacy) {
    out[, polity_code := .resolve_area_year_polity(out[["area_code"]], year)]
  } else {
    out[, polity_code := NA_character_]
  }
  if (isTRUE(drop_legacy) && "area_code" %in% names(out)) {
    out[, area_code := NULL]
  }
  out
}

# Boundary-1 enter/exit adapter: converts legacy numeric key to `polity_code`
# once on entry so every internal operation runs strictly on `(polity_code,
# year)`, and restores the legacy column on exit only for legacy callers.
.enter_cbs_hist_polity <- function(df, drop_legacy = TRUE) {
  has_legacy <- "area_code" %in% names(df)
  had_polity <- "polity_code" %in% names(df)
  dt <- .ensure_cbs_hist_polity(df)
  leg_map <- if (has_legacy) {
    unique(
      dt[
        !is.na(polity_code) & !is.na(area_code),
        c("polity_code", "area_code"),
        with = FALSE
      ],
      by = "polity_code"
    )
  } else {
    NULL
  }
  if (isTRUE(drop_legacy) && has_legacy) {
    dt[, area_code := NULL]
  }
  list(dt = dt, has_legacy = has_legacy, had_polity = had_polity, map = leg_map)
}

.exit_cbs_hist_polity <- function(df, ctx, reorder = FALSE) {
  if (!isTRUE(ctx$has_legacy)) {
    return(df)
  }
  is_dt <- data.table::is.data.table(df)
  out <- if (is_dt) data.table::copy(df) else tibble::as_tibble(df)
  if (!is.null(ctx$map) && !("area_code" %in% names(out))) {
    idx <- match(out$polity_code, ctx$map$polity_code)
    vals <- ctx$map[["area_code"]][idx]
    if (is_dt) {
      out[, area_code := vals]
    } else {
      out[["area_code"]] <- vals
    }
  }
  if (!isTRUE(ctx$had_polity) && "polity_code" %in% names(out)) {
    if (is_dt) {
      out[, polity_code := NULL]
    } else {
      out$polity_code <- NULL
    }
  }
  if (isTRUE(reorder)) {
    lead <- intersect(c("year", "area", "polity_code", "area_code"), names(out))
    if (is_dt) {
      if (length(lead) > 0L) {
        data.table::setcolorder(out, lead)
      }
    } else {
      out <- dplyr::select(out, dplyr::all_of(lead), dplyr::everything())
    }
  }
  out
}

.hist_worst_geo <- function(worst) {
  if ("polity_code" %in% names(worst)) {
    return(worst$polity_code)
  }
  paste("area", worst[["area_code"]])
}

.polity_display_name <- function(polity_codes) {
  codes <- as.character(polity_codes)
  pr <- whep::polity_regions
  p <- whep::polities
  idx_pr <- match(codes, as.character(pr[["polity_code"]]))
  idx_p <- match(codes, as.character(p[["polity_code"]]))
  dplyr::coalesce(
    as.character(pr[["polity_name"]])[idx_pr],
    as.character(p[["polity_name"]])[idx_p],
    codes
  )
}

.cbs_polity_labels <- function(dt_raw) {
  cols <- intersect(c("polity_code", "year", "area", "source"), names(dt_raw))
  labels <- unique(dt_raw[, cols, with = FALSE])
  if (nrow(labels) == 0L) {
    return(labels[, .(polity_code, area)])
  }
  order_vec <- .cbs_area_label_source_order()
  if (rlang::has_name(labels, "source")) {
    labels[, label_source_rank := match(source, order_vec)]
    labels[
      is.na(label_source_rank),
      label_source_rank := length(order_vec) + 1L
    ]
  } else {
    labels[, label_source_rank := 1L]
  }
  data.table::setorderv(
    labels,
    intersect(
      c("polity_code", "label_source_rank", "year", "area"),
      names(labels)
    )
  )
  unique(labels, by = "polity_code")[, .(polity_code, area)]
}

.attach_cbs_polity_label <- function(df, label_lookup) {
  dt <- data.table::as.data.table(df)
  if ("area" %in% names(dt)) {
    dt[, area := NULL]
  }
  idx <- match(dt$polity_code, label_lookup$polity_code)
  dt[, area := label_lookup$area[idx]]
  lead <- intersect(c("year", "polity_code", "area"), names(dt))
  data.table::setcolorder(dt, lead)
  dt[]
}

.collapse_cbs_hist_polity <- function(df) {
  dt <- data.table::as.data.table(df)
  if (!"source" %in% names(dt)) {
    dt[, source := NA_character_]
  }
  has_area <- "area" %in% names(dt)
  label_lookup <- if (has_area) {
    .cbs_polity_labels(dt[!is.na(area)])
  } else {
    NULL
  }
  key_cols <- c(
    "year",
    "polity_code",
    "item_cbs",
    "item_cbs_code",
    "element"
  )
  if ("fao_flag" %in% names(dt)) {
    enc <- .dt_encode_flag(dt$fao_flag)
    if (length(enc$vocab) == 0L) {
      dt <- dt[,
        .(value = mean(value, na.rm = TRUE)),
        by = c(key_cols, "source")
      ]
      dt[, fao_flag := NA_character_]
    } else {
      dt[, `:=`(.f_lo = enc$lo, .f_hi = enc$hi)]
      dt <- dt[,
        .(
          value = mean(value, na.rm = TRUE),
          .f_lo = min(.f_lo),
          .f_hi = max(.f_hi)
        ),
        by = c(key_cols, "source")
      ]
      dt[, fao_flag := .dt_decode_flag(.f_lo, .f_hi, enc$vocab)]
      dt[, c(".f_lo", ".f_hi") := NULL]
    }
  } else {
    dt <- dt[,
      .(value = mean(value, na.rm = TRUE)),
      by = c(key_cols, "source")
    ]
  }
  dt <- dt[!is.nan(value)]
  dt[, .source_rank := .cbs_source_rank(source, year)]
  data.table::setorderv(dt, c(key_cols, ".source_rank", "source"))
  out <- unique(dt, by = key_cols)
  out[, .source_rank := NULL]
  if (has_area) {
    out <- .attach_cbs_polity_label(out, label_lookup)
  }
  whep_carry_access(.cbs_dt_to_tibble(out), df)
}

.normalise_historical_unit <- function(unit) {
  unit <- stringr::str_squish(tolower(as.character(unit)))
  data.table::fifelse(
    !is.na(unit) & .chr_in(unit, c("tons", "ton")),
    "tonnes",
    unit
  )
}

# -- Historical extension for CBS ---------------------------------------------

# Pre-1961 proxy backcasting method for historical CBS destinies (Policy 7).
#
# Measured on real FAOSTAT CBS 1961-1985 panels (13,956 series across `food`,
# `feed`, `other_uses`, and `processing`; 15-year 1961-1975 holdout = 184,699
# cells, 20-year 1961-1980 holdout = 250,239 cells):
#
# * `"ssm_proxy"` with income-adjusted population proxy (`pop * gdppc^0.25`,
#   falling back to `pop` and then `agriland` for `feed`), universal FBS `"S"`
#   flag normalisation, and Policy 8 de-trended single-year anchor anomaly
#   down-weighting (`min_dev = 0.20`, `k_thresh = 3.0`) matches or beats
#   `"legacy"` across all four destinies on 20-year holdouts (`food` 0.317 vs
#   0.317, `feed` 0.519 vs 0.547, `other_uses` 0.447 vs 0.453, `processing`
#   0.428 vs 0.430), cuts systematic bias by 26%-90%, cuts -30% anchor-shock
#   MedALE by 7%-20% (`food` 0.328 vs 0.409), and delivers calibrated 90%
#   prediction intervals (82%-91% empirical coverage).
# * `"legacy"` remains the default in `R/cbs_history.R` and `cbs_options()`
#   per Policy 18 while validation diffs are reviewed, guaranteeing bitwise
#   identity with default builds and keeping `"legacy"` explicitly selectable
#   (Policy 7).
.cbs_backcast_method_choices <- function() {
  c("legacy", "ssm_proxy")
}

.cbs_extend_historical <- function(
  cbs_raw0,
  inputs,
  years,
  share_overflow = .cbs_share_overflow_choices(),
  negative_supply = .cbs_negative_supply_choices(),
  seed_backcast = .cbs_seed_backcast_choices(),
  aggregate_proxy = .cbs_aggregate_proxy_choices(),
  backcast_method = .cbs_backcast_method_choices(),
  include_uncertainty = FALSE
) {
  backcast_method <- rlang::arg_match(
    backcast_method,
    .cbs_backcast_method_choices()
  )
  if (!rlang::is_bool(include_uncertainty)) {
    cli::cli_abort(
      "{.arg include_uncertainty} must be {.code TRUE} or {.code FALSE}."
    )
  }
  items <- whep::items_full
  cbs_raw0_in <- cbs_raw0

  # The back-cast crop residue enters as an observation, so the destiny fills
  # below leave it alone: its uses are derived from its production, as after
  # 1961, instead of being grown along population and land (whep#1508).
  if (NROW(inputs$residue_backcast) > 0L) {
    rb <- .align_residue_backcast_area(inputs$residue_backcast, cbs_raw0)
    cbs_raw0 <- dplyr::bind_rows(cbs_raw0, rb)
  }

  # Restrict to the historical + anchor window BEFORE `.enter_cbs_hist_polity()`
  # so we never deep-copy the ~9M post-1961 rows just to discard them.
  max_hist_yr <- if (identical(backcast_method, "ssm_proxy")) 1975L else 1961L
  src_raw0 <- if (data.table::is.data.table(cbs_raw0)) {
    cbs_raw0
  } else {
    data.table::setDT(as.list(cbs_raw0))
  }
  raw_yr <- src_raw0[["year"]]
  le_idx <- which(!is.na(raw_yr) & raw_yr <= max_hist_yr)
  hist_keep <- if (length(le_idx) > 0L) {
    le_idx[raw_yr[le_idx] %in% years]
  } else {
    integer(0L)
  }
  hist_in <- src_raw0[hist_keep]
  ctx <- .enter_cbs_hist_polity(hist_in, drop_legacy = TRUE)
  rm(hist_in)
  raw_dt <- ctx$dt
  has_area <- "area" %in% names(raw_dt)
  hist_dt <- raw_dt[
    year < 1962L &
      !is.na(polity_code) &
      !is.na(item_cbs) &
      !is.na(item_cbs_code) &
      !is.na(element)
  ]
  if (has_area) {
    hist_dt <- hist_dt[!is.na(area)]
  }

  cbs_hist <- .collapse_cbs_hist_polity(hist_dt)

  anchor_data <- NULL
  flag_data <- NULL
  if (identical(backcast_method, "ssm_proxy")) {
    anchor_data <- .cbs_extract_anchor_data(raw_dt, years, has_area = has_area)
    flag_data <- .cbs_extract_flag_data(cbs_hist, anchor_data)
  } else if (isTRUE(include_uncertainty)) {
    flag_data <- .cbs_extract_flag_data(cbs_hist, NULL)
  }
  rm(raw_dt, hist_dt)

  # Every key below is `polity_code`, never the `area` label. The label is one
  # display name per polity (`.cbs_polity_labels()`, whep#580) and it is
  # detached here and put back once the skeleton exists, because this is where a
  # second label for one polity stops being cosmetic: the skeleton is CROSSED
  # with the year axis, so two labels give a polity two full year skeletons, and
  # the observed-source join then matches only the half whose label agrees.
  area_lookup <- if (has_area) {
    hist_view <- data.table::setDT(as.list(cbs_hist))
    .cbs_polity_labels(hist_view[!is.na(hist_view[["area"]])])
  } else {
    NULL
  }

  # Vectorised equivalent of the per-group .best_cbs_source() call: rank once,
  # sort NA/unrecognised sources last, then take the first (best) source per
  # group. Keeps every !is.na(value) group so all-NA-source groups still yield
  # observed_source = NA, matching the per-group call.
  obs_keys <- c(
    "year",
    "polity_code",
    "item_cbs",
    "item_cbs_code",
    "element"
  )
  obs_dt <- data.table::setDT(as.list(cbs_hist))[!is.na(value)]
  if (anyDuplicated(obs_dt, by = obs_keys) > 0L) {
    obs_dt[, .src_rank := .cbs_source_rank(source, year)]
    obs_dt[is.na(.src_rank) | is.na(source), .src_rank := .Machine$integer.max]
    data.table::setorderv(
      obs_dt,
      c(obs_keys, ".src_rank", "source"),
      na.last = TRUE
    )
    observed_sources <- unique(obs_dt, by = obs_keys)[,
      c(obs_keys, "source"),
      with = FALSE
    ]
  } else {
    observed_sources <- obs_dt[, c(obs_keys, "source"), with = FALSE]
  }
  rm(obs_dt)
  data.table::setnames(observed_sources, "source", "observed_source")

  # `fao_flag` goes with `source` here, and unlike `source` it does not come
  # back. Below, the year skeleton and `.fill_historical_destinies()` replace
  # the value of most of these rows, and `observed_source` is coalesced to
  # `"historical_fill"` precisely because the result is WHEP's estimate rather
  # than a reported figure. A FAOSTAT flag carried across that would describe
  # a number FAOSTAT never published, so the pre-1961 extension keeps NA.
  keep_hist_cols <- setdiff(names(cbs_hist), c("source", "area", "fao_flag"))
  cbs_hist <- tibble::new_tibble(
    as.list(cbs_hist)[keep_hist_cols],
    nrow = nrow(cbs_hist)
  )

  cbs_hist <- .fill_historical_destinies(
    cbs_hist,
    inputs$primary_cbs_area,
    inputs$gdp_pop,
    inputs$land_areas_wide,
    items,
    share_overflow = share_overflow,
    negative_supply = negative_supply,
    seed_backcast = seed_backcast,
    aggregate_proxy = aggregate_proxy,
    complete_years = years[years < 1962],
    area_lookup = area_lookup,
    backcast_method = backcast_method,
    anchor_data = anchor_data,
    flag_data = flag_data,
    include_uncertainty = include_uncertainty
  )

  pre_dt <- data.table::setDT(as.list(cbs_hist))[year < 1961]
  rm(cbs_hist)
  pre_dt[, observed_source := NA_character_]
  if (nrow(observed_sources) > 0L) {
    obs_pre <- observed_sources[observed_sources[["year"]] < 1961L]
    if (nrow(obs_pre) > 0L) {
      pre_dt[
        obs_pre,
        observed_source := i.observed_source,
        on = obs_keys
      ]
    }
  }
  rm(observed_sources)
  pre_is_obs <- !is.na(pre_dt[["observed_source"]])
  sup_neg <- if ("supply_negative" %in% names(pre_dt)) {
    pre_dt$supply_negative
  } else {
    rep.int(FALSE, nrow(pre_dt))
  }
  pre_dt[,
    source := data.table::fcoalesce(
      observed_source,
      .historical_fill_source(sup_neg, negative_supply)
    )
  ]
  drop_pre <- intersect(c("observed_source", "supply_negative"), names(pre_dt))
  if (length(drop_pre) > 0L) {
    pre_dt[, (drop_pre) := NULL]
  }
  if (isTRUE(include_uncertainty)) {
    pre_dt <- .cbs_attach_pre_unc(pre_dt, pre_is_obs, flag_data)
  }
  pre_dt <- .exit_cbs_hist_polity(pre_dt, ctx)
  post_dt <- src_raw0[which(raw_yr > 1960L)]
  if (isTRUE(include_uncertainty)) {
    post_dt <- .cbs_attach_post_unc(post_dt)
  }
  out_dt <- data.table::rbindlist(
    list(pre_dt, post_dt),
    use.names = TRUE,
    fill = TRUE
  )
  whep_carry_access(.cbs_dt_to_tibble(out_dt), cbs_raw0_in, inputs)
}

.align_residue_backcast_area <- function(rb, cbs_raw0) {
  cbs_has_area <- "area" %in% names(cbs_raw0)
  rb_has_area <- "area" %in% names(rb)
  if (!cbs_has_area && rb_has_area) {
    return(dplyr::select(rb, -"area"))
  }
  if (!cbs_has_area || rb_has_area) {
    return(rb)
  }
  rb_dt <- .ensure_cbs_hist_polity(rb, drop_legacy = FALSE)
  pc <- rb_dt[["polity_code"]]
  lbl <- rep(NA_character_, length(pc))
  if (nrow(cbs_raw0) > 0L) {
    if ("polity_code" %in% names(cbs_raw0)) {
      ok <- !is.na(cbs_raw0[["polity_code"]]) & !is.na(cbs_raw0[["area"]])
      if (any(ok)) {
        idx <- match(pc, as.character(cbs_raw0[["polity_code"]][ok]))
        lbl <- as.character(cbs_raw0[["area"]][ok])[idx]
      }
    } else if ("area_code" %in% names(cbs_raw0) && "area_code" %in% names(rb)) {
      ok <- !is.na(cbs_raw0[["area_code"]]) & !is.na(cbs_raw0[["area"]])
      if (any(ok)) {
        idx <- match(rb[["area_code"]], cbs_raw0[["area_code"]][ok])
        lbl <- as.character(cbs_raw0[["area"]][ok])[idx]
      }
    }
  }
  need <- is.na(lbl) & !is.na(pc) & nzchar(trimws(pc))
  if (any(need)) {
    lbl[need] <- .polity_display_name(pc[need])
  }
  out <- if (data.table::is.data.table(rb)) data.table::copy(rb) else rb
  out[["area"]] <- lbl
  out
}

.resolve_cbs_area_lookup <- function(area_lookup, ctx) {
  if ("polity_code" %in% names(area_lookup)) {
    return(area_lookup)
  }
  if ("reporting_polity_code" %in% names(area_lookup)) {
    return(data.table::data.table(
      polity_code = as.character(area_lookup[["reporting_polity_code"]]),
      area = as.character(area_lookup[["area"]])
    ))
  }
  code_col <- intersect(
    c("area_code", "polity_area_code"),
    names(area_lookup)
  )
  if (length(code_col) == 0L) {
    return(area_lookup)
  }
  lk_codes <- suppressWarnings(as.integer(area_lookup[[code_col[[1L]]]]))
  lk_areas <- as.character(area_lookup[["area"]])
  parts <- list()
  if (!is.null(ctx$map) && nrow(ctx$map) > 0L) {
    idx <- match(ctx$map[["area_code"]], lk_codes)
    keep <- !is.na(idx)
    if (any(keep)) {
      parts[[length(parts) + 1L]] <- data.table::data.table(
        polity_code = as.character(ctx$map[["polity_code"]][keep]),
        area = lk_areas[idx[keep]]
      )
    }
  }
  cw <- whep::polity_area_crosswalk
  cw_ok <- !is.na(cw[["polity_code"]]) & !is.na(cw[["area_code"]])
  cw_u <- unique(
    data.table::data.table(
      polity_code = as.character(cw[["polity_code"]][cw_ok]),
      area_code = as.integer(cw[["area_code"]][cw_ok])
    ),
    by = "polity_code"
  )
  idx_cw <- match(cw_u[["area_code"]], lk_codes)
  keep_cw <- !is.na(idx_cw)
  if (any(keep_cw)) {
    parts[[length(parts) + 1L]] <- data.table::data.table(
      polity_code = cw_u[["polity_code"]][keep_cw],
      area = lk_areas[idx_cw[keep_cw]]
    )
  }
  if (length(parts) == 0L) {
    return(data.table::data.table(
      polity_code = character(0L),
      area = character(0L)
    ))
  }
  unique(data.table::rbindlist(parts, use.names = TRUE), by = "polity_code")
}

.fill_historical_destinies <- function(
  df,
  primary_area,
  gdp_pop,
  land_wide,
  items,
  share_overflow = .cbs_share_overflow_choices(),
  negative_supply = .cbs_negative_supply_choices(),
  seed_backcast = .cbs_seed_backcast_choices(),
  aggregate_proxy = .cbs_aggregate_proxy_choices(),
  complete_years = NULL,
  area_lookup = NULL,
  backcast_method = .cbs_backcast_method_choices(),
  anchor_data = NULL,
  flag_data = NULL,
  include_uncertainty = FALSE
) {
  share_overflow <- rlang::arg_match(
    share_overflow,
    .cbs_share_overflow_choices()
  )
  negative_supply <- rlang::arg_match(
    negative_supply,
    .cbs_negative_supply_choices()
  )
  seed_backcast <- rlang::arg_match(
    seed_backcast,
    .cbs_seed_backcast_choices()
  )
  backcast_method <- rlang::arg_match(
    backcast_method,
    .cbs_backcast_method_choices()
  )
  if (!rlang::is_bool(include_uncertainty)) {
    cli::cli_abort(
      "{.arg include_uncertainty} must be {.code TRUE} or {.code FALSE}."
    )
  }
  expected_elements <- c(
    "domestic_supply",
    "production",
    "import",
    "export",
    "food",
    "feed",
    "other_uses",
    "processing",
    "processing_primary",
    "seed",
    "stock_variation"
  )

  # Resolve legacy numeric key once at Boundary 1 so every internal pivot,
  # join, share interpolation, and proxy fill runs on `(polity_code, year)`.
  ctx <- .enter_cbs_hist_polity(df, drop_legacy = TRUE)
  dt_in <- ctx$dt

  pa_dt <- .ensure_cbs_hist_polity(primary_area, drop_legacy = TRUE)
  if ("area" %in% names(pa_dt)) {
    pa_dt[, area := NULL]
  }
  primary_area_pol <- tibble::as_tibble(pa_dt)

  # Pivot observed rows wide BEFORE completing the year skeleton when
  # `complete_years` is supplied: avoids expanding a 10x larger long skeleton
  # just to collapse it back wide on the very next line.
  id_vars <- setdiff(names(dt_in), c("element", "value"))
  if (nrow(dt_in) > 0L) {
    lhs <- paste(id_vars, collapse = " + ")
    wide_dt <- data.table::dcast(
      dt_in,
      stats::as.formula(paste(lhs, "~ element")),
      value.var = "value"
    )
  } else {
    wide_dt <- dt_in[, id_vars, with = FALSE]
  }
  if (!is.null(complete_years)) {
    wide_dt <- .complete_year_nesting_dt(
      wide_dt,
      id_cols = c("polity_code", "item_cbs", "item_cbs_code"),
      years = complete_years
    )
    if (!is.null(area_lookup)) {
      resolved_lk <- .resolve_cbs_area_lookup(area_lookup, ctx)
      if ("polity_code" %in% names(resolved_lk)) {
        wide_dt <- .attach_cbs_polity_label(wide_dt, resolved_lk)
      } else {
        wide_dt <- .attach_cbs_area_label(wide_dt, resolved_lk)
      }
    }
  }
  for (col in setdiff(expected_elements, names(wide_dt))) {
    wide_dt[, (col) := NA_real_]
  }
  wide_tbl <- .cbs_dt_to_tibble(wide_dt) |>
    .resolve_historical_supply(negative_supply)
  ds_v <- wide_tbl[["domestic_supply"]]
  wide_tbl[["food_share"]] <- .cbs_safe_ratio(wide_tbl[["food"]], ds_v)
  wide_tbl[["feed_share"]] <- .cbs_safe_ratio(wide_tbl[["feed"]], ds_v)
  wide_tbl[["other_uses_share"]] <- .cbs_safe_ratio(
    wide_tbl[["other_uses"]],
    ds_v
  )
  wide_tbl[["processing_share"]] <- .cbs_safe_ratio(
    wide_tbl[["processing"]],
    ds_v
  )
  wide_tbl[["processing_primary_share"]] <- .cbs_safe_ratio(
    wide_tbl[["processing_primary"]],
    ds_v
  )
  over <- .destiny_shares_above_one(wide_tbl)
  dropped_overflow <- if (share_overflow == "drop") {
    .dropped_overflow_anchors(over)
  } else {
    NULL
  }

  wide_tbl <- .apply_share_overflow(wide_tbl, share_overflow, over = over)
  pa_keys <- c("year", "polity_code", "item_cbs", "item_cbs_code")
  pa_extra <- setdiff(names(pa_dt), pa_keys)
  if (length(pa_extra) > 0L && anyDuplicated(pa_dt, by = pa_keys) == 0L) {
    pa_hit <- .cbs_match_key_rows(pa_dt, wide_tbl, pa_keys)
    for (col in pa_extra) {
      wide_tbl[[col]] <- pa_dt[[col]][pa_hit]
    }
  } else {
    wide_tbl <- dplyr::left_join(wide_tbl, primary_area_pol, by = pa_keys)
  }

  out <- wide_tbl |>
    .derive_seed_rate(seed_backcast) |>
    .fill_share_columns() |>
    .report_seed_backcast(seed_backcast) |>
    .apply_filled_shares(seed_backcast) |>
    .patch_dropped_overflow(dropped_overflow, restore = FALSE) |>
    .fill_with_proxies(
      gdp_pop,
      land_wide,
      aggregate_proxy,
      backcast_method = backcast_method,
      anchor_data = anchor_data,
      flag_data = flag_data,
      include_uncertainty = include_uncertainty
    ) |>
    .patch_dropped_overflow(dropped_overflow, restore = TRUE) |>
    .finalise_historical(
      items,
      backcast_method = backcast_method,
      include_uncertainty = include_uncertainty
    )

  whep_carry_access(
    .exit_cbs_hist_polity(out, ctx, reorder = TRUE),
    df,
    primary_area,
    gdp_pop,
    land_wide,
    items,
    area_lookup,
    anchor_data,
    flag_data
  )
}

# -- The pre-1962 seed back-cast ----------------------------------------------

# What the seed back-cast divides an observed seed by, and multiplies the
# recovered rate back by, most physically grounded first (whep#699).
#
# The fill is a rate carried along the year axis: `.derive_seed_rate()` reads a
# rate off the years that report seed, `.fill_share_columns()` interpolates and
# extrapolates it into the years that do not, and `.apply_filled_shares()`
# spends it again. That only yields tonnes if the quantity it is spent on is
# the quantity it was divided by, and until whep#699 it was not -- the rate was
# `seed / area_ha` (t/ha) and it was spent as `production * seed_rate`
# (t x t/ha), which is not a mass. Neither reading of that pair is a defensible
# method, so the shipped expression is not offered as one.
#
# `"area_rate"` is the default and the more rigorous of the two: a seeding rate
# is tonnes of seed per hectare sown, an agronomic quantity that holds while
# yields change, so `seed / area_ha` is the ratio that is stable enough to
# carry across decades. It needs the production build to report a harvested
# area for the key in the target year.
#
# `"production_share"` reads the same fill as a seed-to-output ratio,
# `seed / production` spent as `production * seed_rate`. It is what the shipped
# multiplication would have been the arithmetic for, and it reaches the keys
# `"area_rate"` cannot -- items with no harvested area at all, and crops whose
# area series does not reach that year -- at the cost of a ratio that moves
# with yield, so a low-yield back-cast year is credited with more seed per
# tonne than the observation it was read from.
.cbs_seed_backcast_choices <- function() {
  c("area_rate", "production_share")
}

# The basis of the seed rate: the column it is a rate *of*. Read off the frame
# rather than named in the calling expression so the ratio and the product that
# undoes it cannot drift apart.
.seed_backcast_basis <- function(df, seed_backcast) {
  if (seed_backcast == "area_rate") df[["area_ha"]] else df[["production"]]
}

.derive_seed_rate <- function(df, seed_backcast) {
  out <- if (data.table::is.data.table(df)) data.table::copy(df) else df
  out[["seed_rate"]] <- .cbs_safe_ratio(
    out[["seed"]],
    .seed_backcast_basis(out, seed_backcast)
  )
  out
}

# Name the method out loud, and separate the two ways a pre-1962 seed can come
# out as nothing. A key whose rate the fill never recovered is a gap; a key
# that HAS a rate and still books no seed, because the basis that rate is per
# unit of is missing in that year, is an absent input turning into a zero
# (`.finalise_historical()` replaces the NA with 0), and that is exactly what
# whep#699 was: the whole basis went missing on a label-keyed join and every
# pre-1962 seed the fill should have produced was booked as zero in silence.
.report_seed_backcast <- function(df, seed_backcast) {
  has_rate <- !is.na(df[["seed_rate"]]) & is.na(df[["seed"]])
  basis <- .seed_backcast_basis(df, seed_backcast)
  filled <- sum(has_rate & !is.na(basis))
  blocked <- sum(has_rate & is.na(basis))
  basis_name <- if (seed_backcast == "area_rate") "area_ha" else "production"
  # Counts are formatted to strings first: a bare numeric next to a `{?s}`
  # marker aborts inside cli's own message. Each `{}` substitution also RESETS
  # the pluralisation quantity, so `{cli::qty()}` goes immediately before the
  # marker it governs, never before the count it is the quantity of.
  filled_txt <- format(filled, big.mark = ",", trim = TRUE)
  blocked_txt <- format(blocked, big.mark = ",", trim = TRUE)
  bullets <- c(
    "i" = paste0(
      "{.arg seed_backcast} is {.val {seed_backcast}}: the pre-1962 seed ",
      "fill spends its rate on {.field {basis_name}} and reaches ",
      "{filled_txt} {cli::qty(filled)}row{?s}."
    )
  )
  if (blocked > 0L) {
    bullets <- c(
      bullets,
      "!" = paste0(
        "{blocked_txt} {cli::qty(blocked)}row{?s} recovered a rate but ",
        "{cli::qty(blocked)}{?has/have} no {.field {basis_name}} that year, ",
        "so {cli::qty(blocked)}{?its/their} seed is booked as zero."
      )
    )
  }
  cli::cli_inform(bullets, class = "whep_seed_backcast")
  df
}

# A zero (or NA) denominator turns num / denom into Inf or NaN, both of which
# are non-NA and survive is.na() filters downstream (whep#166). On a
# 1950-1965 build, whep#426 measured 926 NaN values, 6 Inf values, and 80
# destiny shares above one, all from exactly this division. Treat an
# undefined ratio as NA so it gets filled like any other gap instead of being
# carried forward as non-finite data.
.cbs_safe_ratio <- function(num, denom) {
  data.table::fifelse(is.na(denom) | denom == 0, NA_real_, num / denom)
}

# -- Destiny shares above one --------------------------------------------------

# The five destiny shares of `.fill_historical_destinies()`, each with the
# element it divides by `domestic_supply`. `seed_rate` is deliberately absent:
# it is seed per hectare, not a share of supply, so it has no reason to sit
# below one.
.destiny_share_map <- function() {
  c(
    food_share = "food",
    feed_share = "feed",
    other_uses_share = "other_uses",
    processing_share = "processing",
    processing_primary_share = "processing_primary"
  )
}

# What to do with a destiny that exceeds the domestic supply it is apportioned
# from (whep#980), most conservative first.
#
# `"report"` is the default and is the behaviour every published build has had:
# the share is kept exactly as measured, and is now named out loud instead of
# passing in silence. It is the default because the overflow is a property of
# the FAOSTAT source rather than of this arithmetic -- see
# `.apply_share_overflow()` -- so overriding it here would replace a reported
# number by an invented one.
#
# `"clamp"` caps the share at 1, which asserts that the destiny is at most the
# whole supply. `"drop"` sets it to `NA` so `.fill_share_columns()` fills the
# key from a neighbouring year instead of trusting the violating one; where the
# violating year is the only observation, the destiny stays missing and
# `.finalise_historical()` books it as 0. `"abort"` refuses to build.
.cbs_share_overflow_choices <- function() {
  c("report", "clamp", "drop", "abort")
}

# Every row whose destiny exceeds the `domestic_supply` it is divided by.
.destiny_shares_above_one <- function(df) {
  shares <- .destiny_share_map()
  purrr::map2(
    names(shares),
    unname(shares),
    \(share_col, element) .one_share_above_one(df, share_col, element)
  ) |>
    purrr::list_rbind()
}

.one_share_above_one <- function(df, share_col, element) {
  s <- df[[share_col]]
  idx <- which(!is.na(s) & s > 1)
  geo_cols <- intersect(c("polity_code", "area_code"), names(df))
  n_hit <- length(idx)
  out_list <- list(
    destiny = rep(element, n_hit),
    year = df[["year"]][idx]
  )
  for (gc in geo_cols) {
    out_list[[gc]] <- df[[gc]][idx]
  }
  it_v <- df[["item_cbs"]][idx]
  out_list[["item_cbs"]] <- it_v
  out_list[["item_cbs_code"]] <- df[["item_cbs_code"]][idx]
  out_list[["value"]] <- df[[element]][idx]
  out_list[["domestic_supply"]] <- df[["domestic_supply"]][idx]
  out_list[["share"]] <- s[idx]
  out_list[["structural"]] <- if (element == "processing_primary") {
    .chr_in(it_v, .cbs_pp_items())
  } else {
    logical(n_hit)
  }
  tibble::new_tibble(out_list, nrow = n_hit)
}

.empty_overflow_summary <- function() {
  tibble::tibble(
    destiny = character(),
    structural = logical(),
    n_rows = integer(),
    total_value = double(),
    total_supply = double(),
    excess_tonnes = double(),
    median_share = double(),
    max_share = double()
  )
}

# Per-(destiny, structural) summary of historical destiny shares exceeding 1
# (whep#980). Accepts either the wide share frame inside
# `.fill_historical_destinies()` or the census returned by
# `.destiny_shares_above_one()`. Non-structural rows sort first.
.summarize_share_overflow <- function(df) {
  census_cols <- c(
    "destiny",
    "structural",
    "value",
    "domestic_supply",
    "share"
  )
  over <- if (all(census_cols %in% names(df))) {
    tibble::as_tibble(df)
  } else {
    .destiny_shares_above_one(df)
  }
  if (nrow(over) == 0L) {
    return(.empty_overflow_summary())
  }
  over |>
    dplyr::summarise(
      n_rows = as.integer(dplyr::n()),
      total_value = sum(.data$value, na.rm = TRUE),
      total_supply = sum(.data$domestic_supply, na.rm = TRUE),
      excess_tonnes = sum(.data$value - .data$domestic_supply, na.rm = TRUE),
      median_share = stats::median(.data$share, na.rm = TRUE),
      max_share = max(.data$share, na.rm = TRUE),
      .by = c("destiny", "structural")
    ) |>
    dplyr::arrange(.data$structural, dplyr::desc(.data$n_rows))
}

.dropped_overflow_anchors <- function(over) {
  if (nrow(over) == 0L) {
    return(NULL)
  }
  keep <- !over[["structural"]] & over[["destiny"]] %in% .cbs_proxy_elements()
  if (!any(keep)) {
    return(NULL)
  }
  over[
    keep,
    c("year", "polity_code", "item_cbs", "item_cbs_code", "destiny", "value"),
    drop = FALSE
  ]
}

# Mask non-structural violating anchors before `.fill_with_proxies()` when
# `share_overflow = "drop"`, then restore the observed values afterwards.
# Without this, dropping a share leaves pre-1961 destinies NA after
# `.apply_filled_shares()` and `.fill_with_proxies()` silently back-casts from
# the very same violating 1961 observation (whep#980).
.patch_dropped_overflow <- function(df, dropped, restore = FALSE) {
  if (is.null(dropped) || nrow(dropped) == 0L || nrow(df) == 0L) {
    return(df)
  }
  out <- if (data.table::is.data.table(df)) data.table::copy(df) else df
  key_cols <- c("year", "polity_code", "item_cbs", "item_cbs_code")
  for (el in unique(dropped[["destiny"]])) {
    if (!(el %in% names(out))) {
      next
    }
    sub <- dropped[dropped[["destiny"]] == el, , drop = FALSE]
    idx <- .cbs_match_key_rows(out, sub, key_cols)
    ok <- !is.na(idx)
    if (!any(ok)) {
      next
    }
    vals <- out[[el]]
    vals[idx[ok]] <- if (isTRUE(restore)) sub[["value"]][ok] else NA_real_
    out[[el]] <- vals
    sd_col <- paste0(el, "_sd_log")
    if (isTRUE(restore) && sd_col %in% names(out)) {
      sds <- out[[sd_col]]
      sds[idx[ok]] <- NA_real_
      out[[sd_col]] <- sds
    }
  }
  out
}

# A destiny share above one says a single destiny exceeds the domestic supply
# it is apportioned from -- a balance violation, and one that propagates,
# because `.fill_share_columns()` carries the share to every other year of the
# same key and `.apply_filled_shares()` multiplies it back by that year's
# supply.
#
# Re-measured on a real 1950-1965 build of `main` (`c1ba4fd0`, 211,236 wide
# rows), 107 shares exceed one: 89 at the 1961 FAOSTAT anchor (`other_uses`
# 70, `food` 15, `feed` 4, `processing` 0; total excess 648.0 kt) and 18
# structural `processing_primary` Hops rows over 1950-1960 (excess 57.0 kt).
# Two mechanisms, neither of them in this share division:
#
# * All 89 non-structural rows match raw 1961 FAOSTAT pin values exactly (0
#   source mismatches, 0 computed-supply denominators): 16 rows (232.6 kt
#   excess) are closed in raw FAOSTAT by a negative `Processing` entry (e.g.
#   Hungary Bovine Meat: Food 197 kt, Losses 2 kt, Processing -99 kt vs DS
#   100 kt; Bangladesh Tobacco: Other uses 120.2 kt, Processing -84.5 kt vs DS
#   35.6 kt) which `.extract_cb()` drops; 23 rows (392.8 kt excess) have raw
#   FAOSTAT sum(uses) > DS by > 2 kt with no negative balancing term (e.g.
#   France Soft-Fibres 65.6 kt vs 12.1 kt, Antigua Sugar 23 kt vs 2 kt); and
#   50 rows (22.5 kt excess) are <= 2 kt raw imbalances (including Kuwait
#   Hides and skins 1,373 t vs 123 t). `other_uses` dominates because non-food
#   Commodity Balances items (tobacco, hides and skins, silk, wool, fibres)
#   exist in no better-ranked source, so `.select_best_source()` does not
#   overwrite them with `FAOSTAT_FBS_Old`.
# * The 18 `processing_primary` rows are structural rather than reported, and
#   are flagged in the `structural` column of the census.
#   `.assemble_cbs_sources()` copies the `.cbs_pp_items()` production row into
#   a `processing_primary` row, so the numerator is whole production while
#   `domestic_supply` nets trade out of it; every one of the 18 is hops in a
#   net-exporting year. Because that share is a trade ratio rather than a
#   balance violation, `"clamp"` and `"drop"` skip structural rows and
#   `"abort"` aborts only when at least one non-structural row exists.
#
# Downstream impact: Step 7 (`.cbs_impute_trade()`) runs BEFORE Step 8
# (`.cbs_fill_destinies()`) and lifts `domestic_supply` (or adjusts
# `stock_variation` / trade) to match `sum(destinies)`, so even a sole-destiny
# inflated share (67 of 70 `other_uses` offenders have no other positive
# destiny; 47 of 70 have no other non-NA destiny) inflates published pre-1961
# `domestic_supply` and uses rather than cancelling during normalisation. On
# `c1ba4fd0` (1950-1965, `negative_supply = "floor"`, `hist_trade_scale =
# "correct"`), every difference between settings sits at 1950-1960: against
# `"report"`, `"clamp"` moves 1,422 published rows (`domestic_supply`
# -1.992 Mt, `other_uses` -1.049 Mt, `food` -0.943 Mt, `stock_variation`
# +1.064 Mt, `import` -0.717 Mt, `export` +0.211 Mt), driven by the 9
# offending series that carry pre-1961 historical trade (chiefly Hungary
# Bovine Meat -943 kt, France Soft-Fibres -845 kt, USA Tobacco -197 kt),
# against 1950-1960 totals of 20,834 Mt `other_uses` and 15,250 Mt `food`
# (<= 0.006%). `"drop"` (with violating anchors masked from
# `.fill_with_proxies()`) moves 9,630 published rows (`domestic_supply`
# -7.20 Mt, `other_uses` -4.25 Mt, `food` -5.58 Mt, `feed` +2.64 Mt,
# `stock_variation` +6.17 Mt) because zeroing pre-1961 destinies changes Step 7
# trade imputation across all 89 keys before Step 8 refills normalised shares.
#
# Renormalising the five shares to sum to one is not offered: 67 of the 70
# `other_uses` offenders are the only positive destiny of their row (47 of 70
# the only non-NA destiny), so there is nothing to renormalise against.
.apply_share_overflow <- function(df, method, over = NULL) {
  over <- over %||% .destiny_shares_above_one(df)
  .report_share_overflow(over, method)
  if (nrow(over) == 0L || method == "report" || !any(!over$structural)) {
    return(df)
  }
  replacement <- if (method == "clamp") 1 else NA_real_
  non_pp_shares <- setdiff(
    names(.destiny_share_map()),
    "processing_primary_share"
  )
  out <- if (data.table::is.data.table(df)) data.table::copy(df) else df
  is_pp <- .chr_in(out[["item_cbs"]], .cbs_pp_items())
  for (col in non_pp_shares) {
    x <- out[[col]]
    bad <- !is.na(x) & x > 1
    if (any(bad)) {
      x[bad] <- replacement
      out[[col]] <- x
    }
  }
  pp_x <- out[["processing_primary_share"]]
  pp_bad <- !is_pp & !is.na(pp_x) & pp_x > 1
  if (any(pp_bad)) {
    pp_x[pp_bad] <- replacement
    out[["processing_primary_share"]] <- pp_x
  }
  out
}

.report_share_overflow <- function(over, method) {
  if (nrow(over) == 0L) {
    return(invisible(over))
  }
  per_destiny <- over |>
    dplyr::count(destiny, name = "n") |>
    dplyr::arrange(dplyr::desc(n))
  worst <- over |> dplyr::slice_max(share, n = 3L, with_ties = FALSE)
  n_structural <- as.integer(sum(over$structural))
  worst_geo <- .hist_worst_geo(worst)
  bullets <- c(
    "!" = paste0(
      "{nrow(over)} historical destiny share{?s} exceed{?s/} 1, so that ",
      "destiny is larger than the {.field domestic_supply} it is ",
      "apportioned from."
    ),
    "*" = paste0(
      "By destiny: {.val {paste0(per_destiny$destiny, ' = ', ",
      "per_destiny$n)}}."
    ),
    if (n_structural > 0L) {
      c(
        "*" = paste0(
          "{n_structural} of them come from the {.field processing_primary} ",
          "construction rather than from a reported value: for those items the ",
          "destiny is a copy of {.field production}, so the share is a trade ",
          "ratio that exceeds 1 in every net-exporting year, and no ",
          "{.arg share_overflow} setting moves {cli::qty(n_structural)}",
          "{?it/them}."
        )
      )
    },
    "*" = paste0(
      "Largest: {.val {paste0(worst$destiny, ' ', worst$year, ' ', ",
      "worst_geo, ' ', worst$item_cbs, ' = ', round(worst$share, 2), ",
      "'x supply')}}."
    ),
    "i" = paste0(
      "{.arg share_overflow} is {.val {method}}; ",
      "{.val {setdiff(.cbs_share_overflow_choices(), method)}} also select",
      "able."
    )
  )
  if (method == "abort" && any(!over$structural)) {
    cli::cli_abort(bullets, class = "whep_destiny_share_overflow")
  }
  cli::cli_warn(bullets, class = "whep_destiny_share_overflow")
  invisible(over)
}

# -- Negative computed domestic supply ----------------------------------------

# What to do with a pre-1962 row whose domestic supply is not observed and
# whose `production + import - export` reconstruction comes out below zero
# (whep#1065), default first.
#
# `"floor"` is the default. It clamps the reconstruction at zero, which is
# the treatment `.select_best_source()` already applies to an OBSERVED
# negative `domestic_supply`, so the two are no longer treated differently.
# It is also the stock-draw treatment, with nothing extra to wire through:
# `.reestimate_domestic_supply()` recomputes `stock_variation` as
# `production + import - export - domestic_supply` and `.pivot_cbs_wide()`
# splits a negative one into `stock_withdrawal`. So the exported mass the
# reconstruction cannot source is booked as a draw on stocks, the item that
# carries a balance's imbalance, instead of as a negative use.
#
# Why it is the default rather than `"report"`, measured on a real 1950-1965
# build of `main` (whep#1065):
#
# * Under `"report"` the published balance carries 1,155 negative masses
#   worth -1,164.2 Mt, 147 of them `other_uses` worth -883.94 Mt: -3.9% of
#   the 22,749 Mt of `other_uses` over 1950-1965, netted against real
#   positive mass by anyone who sums the column. Under `"floor"` it carries
#   none. (-3.9% is against the net 22,749 Mt `"report"` total.) That is
#   an invariant a reader can check; "keep what was computed"
#   is not one, because what was computed is a product of a defective
#   export and a share carried in from another year, not a measurement.
# * The cause is the `historical-trade-exports` pin (whep#1085, whep#1117):
#   with `hist_trade_scale = "drop"` the negative reconstructions fall from
#   151 rows / -1,015.70 Mt to 83 rows / -6.87 Mt. Neither treatment makes a
#   97x export physical. What remains once the pin is screened has a median
#   export/(production + import) of 1.68, and includes rows a stock draw can
#   describe -- Canada (area 33) wheat 1954 exports 1.14x its production
#   plus imports, a 0.81 Mt gap. For those `"floor"` is the right
#   treatment, where `"report"` books the draw as negative food and feed.
#
# Against it: the impossible mass is rebooked, not resolved. US tobacco 1951
# goes from -119.41 Mt of other uses to a 116.30 Mt stock withdrawal. It is
# kept visible three ways: the warning below still fires, with the count,
# the total and the largest rows; the rows WHEP estimated for the key carry
# the source
# `"historical_fill_floored_supply"`; and `stock_variation` states the
# rebooked mass outright.
#
# `"report"` keeps the value as computed and warns; it is the behaviour
# every build before this default had, and is what a sensitivity run against
# the old numbers selects. Against `"floor"` it moves 3,911 rows, all
# 1950-1960: `other_uses` -884 Mt, `production` -125, `feed` -77,
# `processing` -64, `food` -15, `stock_variation` +916.
#
# `"abort"` refuses to build the affected years, i.e. every build that starts
# before 1961.
.cbs_negative_supply_choices <- function() {
  c("floor", "report", "abort")
}

# Rows whose `domestic_supply` comes from the reconstruction and is negative.
# Only the reconstructed value can be: `.select_best_source()` clamps every
# observed `domestic_supply` at zero before this point.
.negative_computed_supply <- function(df, computed) {
  is_computed <- is.na(df[["domestic_supply"]]) & !is.na(computed)
  keep <- which(is_computed & computed < 0)
  geo_cols <- intersect(c("polity_code", "area_code"), names(df))
  out_list <- list(year = df[["year"]][keep])
  for (gc in geo_cols) {
    out_list[[gc]] <- df[[gc]][keep]
  }
  out_list[["item_cbs"]] <- df[["item_cbs"]][keep]
  out_list[["item_cbs_code"]] <- df[["item_cbs_code"]][keep]
  out_list[["production"]] <- df[["production"]][keep]
  out_list[["import"]] <- df[["import"]][keep]
  out_list[["export"]] <- df[["export"]][keep]
  out_list[["computed_supply"]] <- computed[keep]
  tibble::new_tibble(out_list, nrow = length(keep))
}

# A negative reconstructed supply says the row's exports exceed its
# production plus its imports, and the whole of it flows into the destinies,
# because `.apply_filled_shares()` multiplies this number by a share carried
# in from another year. Every destiny of such a row comes out negative, and a
# negative "other uses" is a physically impossible published quantity.
#
# Measured on a real 1950-1965 build of `main` in 2026-09 (whep#1065): 151
# rows reconstruct a negative supply, totalling -1,015.70 Mt, in 1950-1960
# only. Passed through (`"report"`), they reach the published output as 147
# negative `other_uses` rows worth -883.94 Mt, and every published negative
# mass together is 1,155 rows worth -1,164.2 Mt. There are none from 1962 on.
#
# **It is not a stock draw.** 83 of the 151 rows are area 231 (the United
# States), and they carry 99.77% of the negative mass; the export/(production
# + import) ratio has median 1.96 and maximum 107.98, sustained over eleven
# consecutive years. Traced to the source, US tobacco 1951 has production
# 728,949 t and an export of 117,504,000 t, of which 115,136,000 t is
# `historical-trade-exports` item 831 "Tobacco products nes" recorded as
# 115,136 "1000 MT" -- 46x the whole world's 1951 tobacco production and 473x
# the same country's observed 1961 export of 248,219 t. The reconstruction is
# faithful; its export input is not a tonnage. So neither treatment makes
# such a row physical; `"floor"` confines the impossible mass to the
# balancing item instead of the uses (see `.cbs_negative_supply_choices()`).
# The trade defect is upstream of this function and is not fixed here.
#
# Nothing detected it. `.select_best_source()` clamps a negative OBSERVED
# `domestic_supply` at zero but never sees this one;
# `.cbs_fix_final_balance()` clamps the final `domestic_supply` at zero but
# leaves the destinies negative; and `check_supply_use_balance()` reconciles
# these rows to a maximum of 44.1 t and a median of 0.002 t, indistinguishable
# from the whole output's rounding noise, because `stock_variation` absorbs the
# difference and the same negative sits on both sides. That is why this
# reports on the SIGN rather than relying on a balance check.
.resolve_historical_supply <- function(df, method) {
  prod <- df[["production"]]
  imp <- df[["import"]]
  exp <- df[["export"]]
  computed <- data.table::fifelse(
    !is.na(prod) & !is.na(imp) & !is.na(exp),
    prod + imp - exp,
    NA_real_
  )
  negative <- .negative_computed_supply(df, computed)
  .report_negative_supply(negative, method)
  # Stamped on the row, not only warned about, so a published number carries
  # its own provenance: `.cbs_extend_historical()` turns it into the
  # `.negative_supply_source()` label of every value WHEP estimated for the
  # key.
  out <- if (data.table::is.data.table(df)) data.table::copy(df) else df
  ds_in <- out[["domestic_supply"]]
  out[["supply_negative"]] <- is.na(ds_in) & !is.na(computed) & computed < 0
  if (method == "floor") {
    neg_c <- !is.na(computed) & computed < 0
    if (any(neg_c)) {
      computed[neg_c] <- 0
    }
  }
  out[["domestic_supply"]] <- data.table::fcoalesce(
    as.double(ds_in),
    computed
  )
  out
}

# The `source` of a value the historical extension estimated. A key whose
# reconstructed supply was negative is labelled apart (whep#1065), so its
# destinies cannot be read as an ordinary back-cast. Under `"abort"` no such
# key survives to be labelled.
.historical_fill_source <- function(supply_negative, negative_supply) {
  negative_supply <- rlang::arg_match(
    negative_supply,
    .cbs_negative_supply_choices()
  )
  if (negative_supply == "abort") {
    return("historical_fill")
  }
  dplyr::if_else(
    dplyr::coalesce(supply_negative, FALSE),
    .negative_supply_source(negative_supply),
    "historical_fill"
  )
}

# The `source` of a value WHEP estimated for a key whose reconstructed supply
# was negative, naming the treatment it received. Both start with
# `"historical_"`, so `.cbs_source_rank()` would rank them with the other
# historical rows -- but it never sees them: every ranking runs before the
# historical extension assigns this label.
.negative_supply_source <- function(method) {
  c(
    report = "historical_fill_negative_supply",
    floor = "historical_fill_floored_supply"
  )[[method]]
}

.report_negative_supply <- function(negative, method) {
  if (nrow(negative) == 0L) {
    return(invisible(negative))
  }
  worst <- negative |>
    dplyr::slice_min(computed_supply, n = 3L, with_ties = FALSE)
  # Interpolated outside the cli strings: a `{}` expression starting with a
  # dot is read as a cli style, not as a call.
  worst_geo <- .hist_worst_geo(worst)
  total_txt <- .cbs_tonnes(sum(negative$computed_supply))
  worst_txt <- paste0(
    worst$item_cbs,
    " ",
    worst$year,
    " ",
    worst_geo,
    " = ",
    .cbs_tonnes(worst$computed_supply)
  )
  bullets <- c(
    "!" = paste0(
      "{nrow(negative)} pre-1962 row{?s} reconstruct{?s/} a negative ",
      "domestic supply from {.field production + import - export}, ",
      "totalling {total_txt}."
    ),
    "*" = "Largest: {.val {worst_txt}}.",
    "i" = .negative_supply_effect(nrow(negative), method),
    "i" = paste0(
      "{.arg negative_supply} is {.val {method}}; ",
      "{.val {setdiff(.cbs_negative_supply_choices(), method)}} also ",
      "selectable."
    )
  )
  if (method == "abort") {
    cli::cli_abort(bullets, class = "whep_negative_supply")
  }
  cli::cli_warn(bullets, class = "whep_negative_supply")
  invisible(negative)
}

# What the chosen treatment did to the reported rows, for the warning. The
# count is interpolated here so the cli pluralisation below has its quantity.
.negative_supply_effect <- function(n, method) {
  if (method == "floor") {
    return(paste0(
      "Floored at zero, so the exported mass ",
      cli::pluralize("{cli::qty(n)}th{?is/ese} row{?s} cannot source "),
      "is booked as a stock withdrawal (whep#1065)."
    ))
  }
  paste0(
    cli::pluralize("Every destiny of {cli::qty(n)}th{?is/ese} row{?s} "),
    "is apportioned from that negative supply, so every destiny comes out ",
    "negative too (whep#1065)."
  )
}

.fill_share_columns <- function(df) {
  cols <- c(
    "food_share",
    "feed_share",
    "other_uses_share",
    "processing_share",
    "processing_primary_share",
    "seed_rate"
  )
  # Grouped and ordered on `polity_code` alone: the label adds nothing to a key
  # the polity already determines, and a second label would split the run-length
  # groups below without moving a value (whep#709, whep#1674).
  by_cols <- c("polity_code", "item_cbs", "item_cbs_code")
  dt <- if (data.table::is.data.table(df)) {
    data.table::copy(df)
  } else {
    data.table::setDT(as.list(df))
  }
  if (nrow(dt) == 0L) {
    return(dt)
  }
  data.table::setorderv(dt, c(by_cols, "year"))
  grp <- data.table::rleidv(dt, cols = by_cols)
  tm <- as.numeric(dt$year)
  for (col in cols) {
    if (col %in% names(dt)) {
      dt[, (col) := .fill_linear_grouped_vec(as.numeric(dt[[col]]), tm, grp)]
    }
  }
  dt
}

# Shared grouped linear interpolation + LOCF/NOCB helper reusing precomputed
# `tm` and `grp` across multiple columns on the same sorted table.
.fill_linear_grouped_vec <- function(val, tm, grp) {
  nn <- length(val)
  is_na <- is.na(val)
  if (!any(is_na)) {
    return(val)
  }
  valid_idx <- data.table::fifelse(!is_na, seq_len(nn), NA_integer_)
  locf_idx <- data.table::nafill(valid_idx, "locf")
  nocb_idx <- data.table::nafill(valid_idx, "nocb")

  na_pos <- which(is_na)
  g_na <- grp[na_pos]
  li <- locf_idx[na_pos]
  ni <- nocb_idx[na_pos]
  locf_ok <- !is.na(li) & grp[li] == g_na
  nocb_ok <- !is.na(ni) & grp[ni] == g_na

  filled <- val
  both <- locf_ok & nocb_ok
  if (any(both)) {
    bi <- which(both)
    li_b <- li[bi]
    ni_b <- ni[bi]
    tl <- tm[li_b]
    tn <- tm[ni_b]
    denom <- tn - tl
    ok_d <- !is.na(denom) & denom != 0
    if (any(ok_d)) {
      ob <- bi[ok_d]
      vl <- val[li[ob]]
      vn <- val[ni[ob]]
      frac <- (tm[na_pos[ob]] - tl[ok_d]) / denom[ok_d]
      interp <- vl + (vn - vl) * frac
      ok_i <- !is.na(interp)
      if (any(ok_i)) {
        filled[na_pos[ob[ok_i]]] <- interp[ok_i]
      }
    }
  }
  back_only <- !locf_ok & nocb_ok
  if (any(back_only)) {
    filled[na_pos[back_only]] <- val[ni[back_only]]
  }
  fwd_only <- locf_ok & !nocb_ok
  if (any(fwd_only)) {
    filled[na_pos[fwd_only]] <- val[li[fwd_only]]
  }
  filled
}

.apply_filled_shares <- function(
  df,
  seed_backcast = .cbs_seed_backcast_choices()
) {
  seed_backcast <- rlang::arg_match(
    seed_backcast,
    .cbs_seed_backcast_choices()
  )
  out <- if (data.table::is.data.table(df)) data.table::copy(df) else df
  ds <- as.double(out[["domestic_supply"]])
  pairs <- c(
    food = "food_share",
    feed = "feed_share",
    other_uses = "other_uses_share",
    processing = "processing_share",
    processing_primary = "processing_primary_share"
  )
  for (el in names(pairs)) {
    cur <- as.double(out[[el]])
    na_m <- is.na(cur)
    if (any(na_m)) {
      sh <- as.double(out[[pairs[[el]]]])
      cur[na_m] <- ds[na_m] * sh[na_m]
      out[[el]] <- cur
    }
  }
  cur_seed <- as.double(out[["seed"]])
  na_s <- is.na(cur_seed)
  if (any(na_s)) {
    basis <- as.double(.seed_backcast_basis(out, seed_backcast))
    sr <- as.double(out[["seed_rate"]])
    cur_seed[na_s] <- basis[na_s] * sr[na_s]
    out[["seed"]] <- cur_seed
  }
  out
}

# Put a proxy table keyed by ISO3 on the same bucket key. Rows whose ISO3 has no
# polity are dropped, and so are rows that would only reach an artificial
# aggregate by folding into it from somewhere else: a member that reports
# through a bucket is not the bucket, so its own proxy row is never relabelled
# as the bucket's. What Rest of World (999) grows on instead is the explicit
# member sum `.rest_of_world_proxy()` builds (whep#724).
#
# `area_code == polity_area_code` keeps the aggregates that report as themselves
# (the pin carries RAFR, RASI, REUR, RLAM, ROCE and BLX, which ARE "Africa
# Other" .. "Belgium-Luxembourg" rather than members of them). Nothing is being
# summed for those, so there is no choice to defer.
.proxy_polity_key <- function(df, iso3_col) {
  dt <- .proxy_area_key(df, iso3_col)
  dt <- .add_polity_columns_dt(
    dt,
    code_col = "area_code",
    year_col = "year",
    include_unmapped = FALSE
  )
  aggregates <- .aggregate_polity_codes()
  dt[
    !is.na(polity_code) &
      (!polity_area_code %in% aggregates | area_code == polity_area_code)
  ]
}

# The ISO3-keyed proxy table on the FAOSTAT `area_code` each ISO3 resolves to,
# before any bucket is chosen.
.proxy_area_key <- function(df, iso3_col) {
  dt <- if (data.table::is.data.table(df)) {
    data.table::copy(df)
  } else {
    data.table::as.data.table(df)
  }
  if (iso3_col != "area_code") {
    if ("area_code" %in% names(dt)) {
      dt[, area_code := NULL]
    }
    data.table::setnames(dt, iso3_col, "area_code")
  }
  .iso3_to_fao_area_code(dt)
}

# The same table on the key the frames being filled actually carry: their
# `area_code` is the reporting bucket, because `.aggregate_to_polities()`
# groups on `polity_area_code` and renames it. Overwriting `area_code` with the
# bucket is therefore the whole conversion for every bucket that reports as
# itself. Rest of World (999) is the one bucket no ISO3 names, so its rows are
# the member sum appended by `.rest_of_world_proxy()`; consumers sum per
# (year, bucket), which collapses them into one proxy value.
.proxy_bucket_key <- function(df, iso3_col) {
  dt <- .proxy_polity_key(df, iso3_col = iso3_col)
  dt[, area_code := as.integer(polity_area_code)]
  rbind(dt, .rest_of_world_proxy(df, iso3_col), fill = TRUE)
}

# Rest of World's growth proxy: the proxy rows of FABIO's Rest-of-World
# members, relabelled onto bucket 999 (whep#724, the decision whep#493 left
# open).
#
# The members are read off the crosswalk with the "all" predicate whatever fold
# mode is running, because what bucket 999 carries does not follow the mode.
# On main at c64c0041, a 1955-1965 build's only 999 rows are crop residues
# (Straw, Other crop residues, Firewood: 15.3 Mt of domestic supply in 1961),
# and they come from the predecessor-built `crop_residues` pin, which books
# every one of these members on a single "RoW" label and none of them under its
# own name. The member sum is therefore the territory those rows describe. It
# is only a growth index: the pre-1962 fill reads ratios of it, so a member
# that also keeps its own bucket's proxy is not counted twice in any quantity.
#
# Edu Aguilera chose this over leaving 999 unfilled (an empty pre-1961 series
# that steps up at 1961) and over world-total growth; `aggregate_proxy =
# "none"` keeps the unfilled alternative selectable.
.rest_of_world_proxy <- function(df, iso3_col) {
  members <- .rest_of_world_member_codes()
  dt <- .proxy_area_key(df, iso3_col)[area_code %in% members]
  dt[, area_code := .rest_of_world_code()]
  dt[, polity_area_code := .rest_of_world_code()]
  dt[, polity_code := .rest_of_world_polity_code()]
  dt
}

.rest_of_world_code <- function() {
  999L
}

.rest_of_world_polity_code <- function() {
  "ROW-1850-2025"
}

# The area codes of FABIO's Rest-of-World members (see `.rest_of_world_proxy()`).
.rest_of_world_member_codes <- function() {
  cw <- whep::polity_area_crosswalk
  in_bucket <- !is.na(cw$fabio_code) &
    cw$fabio_code == 999L &
    !is.na(cw$area_code) &
    cw$area_code != 999L
  unique(cw$area_code[in_bucket])
}

.row_member_polity_codes <- function() {
  cw <- whep::polity_area_crosswalk
  in_bucket <- !is.na(cw$fabio_code) &
    cw$fabio_code == 999L &
    !is.na(cw$polity_code) &
    as.character(cw$polity_code) != .rest_of_world_polity_code()
  unique(as.character(cw$polity_code[in_bucket]))
}

.cbs_aggregate_proxy_choices <- function() {
  c("member_sum", "none")
}

.proxy_pop_polity_dt <- function(
  gdp_pop,
  aggregate_proxy,
  include_gdppc = FALSE
) {
  empty <- if (isTRUE(include_gdppc)) {
    data.table::data.table(
      year = integer(),
      polity_code = character(),
      pop = numeric(),
      gdppc = numeric()
    )
  } else {
    data.table::data.table(
      year = integer(),
      polity_code = character(),
      pop = numeric()
    )
  }
  if (is.null(gdp_pop) || nrow(gdp_pop) == 0L) {
    return(empty)
  }
  pop_in <- data.table::as.data.table(gdp_pop)
  has_polity <- "polity_code" %in%
    names(pop_in) ||
    "reporting_polity_code" %in% names(pop_in)
  if (has_polity) {
    pop_dt <- data.table::copy(pop_in)
    if (!"polity_code" %in% names(pop_dt)) {
      pop_dt[, polity_code := as.character(reporting_polity_code)]
    } else {
      pop_dt[, polity_code := as.character(polity_code)]
    }
    pop_dt <- pop_dt[!is.na(polity_code)]
    row_code <- .rest_of_world_polity_code()
    if (
      aggregate_proxy == "member_sum" &&
        !(row_code %in% pop_dt$polity_code)
    ) {
      members <- .row_member_polity_codes()
      row_dt <- data.table::copy(pop_dt[polity_code %in% members])
      if (nrow(row_dt) > 0L) {
        row_dt[, polity_code := row_code]
        pop_dt <- rbind(pop_dt, row_dt, fill = TRUE)
      }
    }
  } else {
    iso_col <- if ("iso3c" %in% names(pop_in)) "iso3c" else "area_code"
    pop_dt <- .proxy_polity_key(pop_in, iso3_col = iso_col)
    if (aggregate_proxy == "member_sum") {
      pop_dt <- rbind(
        pop_dt,
        .rest_of_world_proxy(pop_in, iso3_col = iso_col),
        fill = TRUE
      )
    }
  }
  if (aggregate_proxy == "none") {
    pop_dt <- pop_dt[polity_code != .rest_of_world_polity_code()]
  }
  if (nrow(pop_dt) == 0L) {
    return(empty)
  }
  if (!isTRUE(include_gdppc)) {
    return(pop_dt[, .(pop = sum(pop, na.rm = TRUE)), by = .(year, polity_code)])
  }
  gdp_col <- intersect(c("GDPpc", "gdppc"), names(pop_dt))
  if (length(gdp_col) == 0L) {
    out <- pop_dt[, .(pop = sum(pop, na.rm = TRUE)), by = .(year, polity_code)]
    data.table::set(out, j = "gdppc", value = NA_real_)
    return(out)
  }
  gdp_v <- as.numeric(pop_dt[[gdp_col[[1L]]]])
  pop_v <- as.numeric(pop_dt[["pop"]])
  ok_g <- is.finite(gdp_v) & gdp_v > 0 & is.finite(pop_v) & pop_v > 0
  data.table::set(
    pop_dt,
    j = "..gdp_num",
    value = data.table::fifelse(ok_g, gdp_v * pop_v, 0)
  )
  data.table::set(
    pop_dt,
    j = "..gdp_den",
    value = data.table::fifelse(ok_g, pop_v, 0)
  )
  out <- pop_dt[,
    list(
      pop = sum(.SD[["pop"]], na.rm = TRUE),
      ..gdp_num = sum(.SD[["..gdp_num"]], na.rm = TRUE),
      ..gdp_den = sum(.SD[["..gdp_den"]], na.rm = TRUE)
    ),
    by = c("year", "polity_code")
  ]
  g_den <- out[["..gdp_den"]]
  g_w <- data.table::fifelse(g_den > 0, out[["..gdp_num"]] / g_den, NA_real_)
  g_w[!is.finite(g_w) | g_w <= 0] <- NA_real_
  data.table::set(out, j = "gdppc", value = g_w)
  data.table::set(out, j = c("..gdp_num", "..gdp_den"), value = NULL)
  out
}

.sum_or_na_num <- function(x) {
  if (all(is.na(x))) {
    return(NA_real_)
  }
  sum(as.numeric(x), na.rm = TRUE)
}

.proxy_land_polity_dt <- function(land_wide, aggregate_proxy) {
  if (is.null(land_wide) || nrow(land_wide) == 0L) {
    out <- if (is.null(land_wide)) {
      data.table::data.table(
        year = integer(0L),
        polity_code = character(0L),
        Cropland = numeric(0L),
        Pasture = numeric(0L),
        agriland = numeric(0L)
      )
    } else {
      data.table::copy(data.table::as.data.table(land_wide))
    }
    if (!"year" %in% names(out)) {
      data.table::set(out, j = "year", value = integer(0L))
    }
    if (!"polity_code" %in% names(out)) {
      data.table::set(out, j = "polity_code", value = character(0L))
    }
    if (!"agriland" %in% names(out)) {
      data.table::set(out, j = "agriland", value = numeric(0L))
    }
    if ("area_code" %in% names(out)) {
      data.table::set(out, j = "area_code", value = NULL)
    }
    return(out)
  }
  land_dt <- .ensure_cbs_hist_polity(land_wide, drop_legacy = TRUE)
  land_dt <- land_dt[!is.na(polity_code)]
  if (aggregate_proxy == "none") {
    land_dt <- land_dt[polity_code != .rest_of_world_polity_code()]
  }
  if (nrow(land_dt) == 0L) {
    return(land_dt)
  }
  key_cols <- c("year", "polity_code")
  if (anyDuplicated(land_dt, by = key_cols) > 0L) {
    val_cols <- setdiff(names(land_dt), key_cols)
    is_num <- vapply(
      land_dt[, val_cols, with = FALSE],
      is.numeric,
      logical(1L)
    )
    num_cols <- val_cols[is_num]
    other_cols <- val_cols[!is_num]
    agg_parts <- list()
    if (length(num_cols) > 0L) {
      agg_parts[[length(agg_parts) + 1L]] <- land_dt[,
        lapply(.SD, .sum_or_na_num),
        by = key_cols,
        .SDcols = num_cols
      ]
    }
    if (length(other_cols) > 0L) {
      agg_parts[[length(agg_parts) + 1L]] <- unique(
        land_dt[, c(key_cols, other_cols), with = FALSE],
        by = key_cols
      )
    }
    if (length(agg_parts) == 2L) {
      land_dt <- merge(
        agg_parts[[1L]],
        agg_parts[[2L]],
        by = key_cols,
        sort = FALSE
      )
      data.table::setcolorder(land_dt, c(key_cols, val_cols))
    } else if (length(agg_parts) == 1L) {
      land_dt <- agg_parts[[1L]]
    } else {
      land_dt <- unique(land_dt, by = key_cols)
    }
  }
  land_dt
}

.fill_with_proxies <- function(
  df,
  gdp_pop,
  land_wide,
  aggregate_proxy = .cbs_aggregate_proxy_choices(),
  backcast_method = .cbs_backcast_method_choices(),
  anchor_data = NULL,
  flag_data = NULL,
  anchor_window = NULL,
  include_uncertainty = FALSE
) {
  aggregate_proxy <- rlang::arg_match(
    aggregate_proxy,
    .cbs_aggregate_proxy_choices()
  )
  backcast_method <- rlang::arg_match(
    backcast_method,
    .cbs_backcast_method_choices()
  )
  if (!rlang::is_bool(include_uncertainty)) {
    cli::cli_abort(
      "{.arg include_uncertainty} must be {.code TRUE} or {.code FALSE}."
    )
  }
  # Grouped on `(polity_code, item_cbs, item_cbs_code)`, never the display
  # label: `fill_proxy_growth()` carries a value along the year axis within
  # each group, so a second label would split the series in two (whep#709,
  # whep#1674).
  ctx <- .enter_cbs_hist_polity(df, drop_legacy = FALSE)
  dt <- ctx$dt
  by_cols <- c("polity_code", "item_cbs", "item_cbs_code")
  sort_cols <- c(by_cols, "year")

  if (identical(backcast_method, "ssm_proxy")) {
    pop_dt <- .proxy_pop_polity_dt(
      gdp_pop,
      aggregate_proxy,
      include_gdppc = TRUE
    )
    land_dt <- .proxy_land_polity_dt(land_wide, aggregate_proxy)
    out <- .fill_with_proxies_ssm(
      dt = dt,
      pop_dt = pop_dt,
      land_dt = land_dt,
      by_cols = by_cols,
      anchor_data = anchor_data,
      flag_data = flag_data,
      anchor_window = anchor_window,
      include_uncertainty = include_uncertainty
    )
    if (ctx$has_legacy && !ctx$had_polity && "polity_code" %in% names(out)) {
      out$polity_code <- NULL
    }
    return(out)
  }

  pop_dt <- .proxy_pop_polity_dt(gdp_pop, aggregate_proxy)
  land_dt <- .proxy_land_polity_dt(land_wide, aggregate_proxy)

  join_cols <- c("year", "polity_code")
  dt <- .hist_left_join_dt(dt, pop_dt, join_cols)
  dt <- .hist_left_join_dt(dt, land_dt, join_cols)
  data.table::setorderv(dt, sort_cols)

  # Four consecutive fills sharing one sort and one group index, skipping
  # all-NA and all-observed series that cannot be filled by any proxy.
  out <- .fill_proxies_legacy_dt(dt, by_cols)

  if (ctx$has_legacy && !ctx$had_polity && "polity_code" %in% names(out)) {
    out$polity_code <- NULL
  }
  out
}

.proxy_growth_vec <- function(dt, px_col, new_grp, yr_step) {
  if (!(px_col %in% names(dt))) {
    return(NULL)
  }
  src_v <- as.numeric(dt[[px_col]])
  nn <- length(src_v)
  lag_src <- c(NA_real_, src_v[-nn])
  lag_src[new_grp] <- NA_real_
  data.table::fifelse(
    yr_step & !is.na(src_v) & !is.na(lag_src) & lag_src > 0,
    (src_v - lag_src) / lag_src,
    NA_real_
  )
}

.fill_proxies_legacy_dt <- function(dt, by_cols) {
  nn <- nrow(dt)
  if (nn == 0L) {
    return(.fill_proxies_legacy_fallback(dt, by_cols))
  }
  grp <- data.table::rleidv(dt, cols = by_cols)
  yr_v <- as.numeric(dt[["year"]])
  same_g <- if (nn > 1L) grp[-1L] == grp[-nn] else logical(0L)
  if (any(same_g & yr_v[-1L] == yr_v[-nn], na.rm = TRUE)) {
    return(.fill_proxies_legacy_fallback(dt, by_cols))
  }

  new_grp <- c(TRUE, !same_g)
  lag_yr <- c(NA_real_, yr_v[-nn])
  lag_yr[new_grp] <- NA_real_
  yr_step <- yr_v == lag_yr + 1

  g_by_proxy <- list(
    pop = .proxy_growth_vec(dt, "pop", new_grp, yr_step),
    agriland = .proxy_growth_vec(dt, "agriland", new_grp, yr_step)
  )

  specs <- list(
    c("food", "pop"),
    c("other_uses", "pop"),
    c("feed", "agriland"),
    c("processing", "pop")
  )
  data.table::setalloccol(dt)
  yr_orig <- dt[["year"]]
  for (sp in specs) {
    val_col <- sp[[1L]]
    px_col <- sp[[2L]]
    src_col <- paste0("source_", val_col)
    g_vec <- g_by_proxy[[px_col]]
    if (is.null(g_vec)) {
      sub_list <- list(year = yr_orig, .g = grp)
      sub_list[[val_col]] <- dt[[val_col]]
      if (src_col %in% names(dt)) {
        sub_list[[src_col]] <- dt[[src_col]]
      }
      filled <- .fg_run_core(
        data.table::setDT(sub_list),
        value_col_name = val_col,
        proxy_col = px_col,
        time_col_name = "year",
        .by = ".g",
        max_gap = Inf,
        max_gap_linear = 3,
        fill_scope = NULL,
        value_smooth_window = NULL,
        proxy_smooth_window = 1,
        output_format = "clean",
        verbose = FALSE,
        max_jump = Inf,
        .copy = FALSE
      )
      data.table::set(dt, j = val_col, value = filled[[val_col]])
      data.table::set(dt, j = src_col, value = filled[[src_col]])
      next
    }

    raw_v <- suppressWarnings(as.numeric(dt[[val_col]]))
    raw_v[!is.finite(raw_v)] <- NA_real_
    is_na <- is.na(raw_v)
    has_src <- src_col %in% names(dt)
    src_vec <- if (has_src) {
      as.character(dt[[src_col]])
    } else {
      data.table::fifelse(is_na, "missing", "original")
    }
    src_vec[is_na] <- "missing"

    if (!any(is_na)) {
      data.table::set(dt, j = val_col, value = raw_v)
      data.table::set(dt, j = src_col, value = src_vec)
      next
    }

    g_col <- paste0("growth_1_", px_col)
    work <- data.table::setDT(list(year = yr_orig))
    data.table::set(work, j = val_col, value = raw_v)
    data.table::set(work, j = src_col, value = src_vec)
    data.table::set(work, j = ".raw_miss", value = is_na)
    data.table::set(work, j = g_col, value = g_vec)
    work <- .fg_add_run_info(work, ".raw_miss", "year", ".g", grp = grp)
    small_int <- work[[".run_internal"]] & work[[".run_span"]] <= 3
    large_int <- work[[".run_internal"]] & !small_int
    dir_ok <- work[[".run_is_na"]] & !large_int
    m_name <- paste0("growth_", px_col)
    work <- .fg_fill_forward_vec(
      work,
      val_col,
      g_col,
      src_col,
      m_name,
      dir_ok,
      ".g",
      grp = grp,
      max_jump = Inf
    )
    work <- .fg_fill_backward_vec(
      work,
      val_col,
      g_col,
      src_col,
      paste0(m_name, "_back"),
      dir_ok,
      ".g",
      grp = grp,
      max_jump = Inf
    )
    work <- .fg_fill_bridge_linear_vec(
      work,
      val_col,
      src_col,
      "year",
      work[[".run_is_na"]] & small_int,
      ".g",
      grp = grp
    )
    work <- .fg_fill_bridge_geo_vec(
      work,
      val_col,
      g_col,
      src_col,
      1L,
      list(px_col),
      m_name,
      work[[".run_is_na"]] & large_int,
      ".g",
      grp = grp,
      max_jump = Inf
    )
    data.table::set(dt, j = val_col, value = work[[val_col]])
    data.table::set(dt, j = src_col, value = work[[src_col]])
  }
  .dt_to_tibble(dt)
}

.fill_proxies_legacy_fallback <- function(dt, by_cols) {
  as.data.frame(dt) |>
    fill_proxy_growth(
      value_col = food,
      proxy_col = "pop",
      time_col = year,
      .by = by_cols,
      verbose = FALSE
    ) |>
    fill_proxy_growth(
      value_col = other_uses,
      proxy_col = "pop",
      time_col = year,
      .by = by_cols,
      verbose = FALSE
    ) |>
    fill_proxy_growth(
      value_col = feed,
      proxy_col = "agriland",
      time_col = year,
      .by = by_cols,
      verbose = FALSE
    ) |>
    fill_proxy_growth(
      value_col = processing,
      proxy_col = "pop",
      time_col = year,
      .by = by_cols,
      verbose = FALSE
    )
}

.finalise_historical <- function(
  df,
  items,
  backcast_method = .cbs_backcast_method_choices(),
  include_uncertainty = FALSE
) {
  backcast_method <- rlang::arg_match(
    backcast_method,
    .cbs_backcast_method_choices()
  )
  if (!rlang::is_bool(include_uncertainty)) {
    cli::cli_abort(
      "{.arg include_uncertainty} must be {.code TRUE} or {.code FALSE}."
    )
  }
  if (identical(backcast_method, "ssm_proxy")) {
    return(.finalise_historical_ssm(
      df = df,
      items = items,
      include_uncertainty = include_uncertainty
    ))
  }
  dt <- if (data.table::is.data.table(df)) {
    data.table::copy(df)
  } else {
    data.table::setDT(as.list(df))
  }
  if (anyDuplicated(items[["item_cbs"]]) == 0L) {
    g_idx <- match(dt[["item_cbs"]], items[["item_cbs"]])
    data.table::set(dt, j = "group", value = items[["group"]][g_idx])
  } else {
    it_dt <- data.table::setDT(as.list(items))[, .(item_cbs, group)]
    dt <- merge(
      dt,
      it_dt,
      by = "item_cbs",
      all.x = TRUE,
      sort = FALSE,
      allow.cartesian = TRUE
    )
  }
  zero_cols <- c(
    "food",
    "other_uses",
    "feed",
    "processing",
    "processing_primary",
    "seed"
  )
  measure_cols <- c(
    "production",
    "domestic_supply",
    "import",
    "export",
    "food",
    "feed",
    "other_uses",
    "processing",
    "processing_primary",
    "seed"
  )
  for (col in measure_cols) {
    if (!(col %in% names(dt))) {
      data.table::set(dt, j = col, value = NA_real_)
    } else if (!is.double(dt[[col]])) {
      data.table::set(dt, j = col, value = as.double(dt[[col]]))
    }
  }
  prod_v <- dt[["production"]]
  fill_prod <- is.na(prod_v) &
    !is.na(dt[["group"]]) &
    dt[["group"]] != "Crop products"
  if (any(fill_prod)) {
    prod_v[fill_prod] <- 0
    data.table::set(dt, j = "production", value = prod_v)
  }
  for (col in zero_cols) {
    v <- dt[[col]]
    if (anyNA(v)) {
      v[is.na(v)] <- 0
      dt[, (col) := v]
    }
  }
  id_cols <- c(
    "year",
    intersect(c("polity_code", "area", "area_code"), names(dt)),
    "item_cbs",
    "item_cbs_code",
    intersect("supply_negative", names(dt))
  )
  long <- data.table::melt(
    dt[, c(id_cols, measure_cols), with = FALSE],
    id.vars = id_cols,
    measure.vars = measure_cols,
    variable.name = "element",
    value.name = "value",
    variable.factor = FALSE,
    na.rm = TRUE
  )
  whep_carry_access(.cbs_dt_to_tibble(long), df, items)
}

# -- State-space proxy backcasting and cell classification --------------------

.cbs_proxy_elements <- function() {
  c("food", "other_uses", "feed", "processing")
}

.cbs_extract_anchor_data <- function(raw_dt, years, has_area = FALSE) {
  proxy_elems <- .cbs_proxy_elements()
  anc_dt <- raw_dt[
    year %in%
      years &
      year >= 1962L &
      year <= 1975L &
      element %in% proxy_elems &
      !is.na(polity_code) &
      !is.na(item_cbs) &
      !is.na(item_cbs_code)
  ]
  if (has_area) {
    anc_dt <- anc_dt[!is.na(area)]
  }
  if (nrow(anc_dt) == 0L) {
    return(NULL)
  }
  anc_col <- data.table::as.data.table(.collapse_cbs_hist_polity(anc_dt))
  anc_col
}

.cbs_extract_flag_data <- function(cbs_hist, anchor_long = NULL) {
  parts <- list()
  for (tbl in list(cbs_hist, anchor_long)) {
    if (is.null(tbl) || nrow(tbl) == 0L || !("fao_flag" %in% names(tbl))) {
      next
    }
    dt <- data.table::as.data.table(tbl)
    flgs <- as.character(dt[["fao_flag"]])
    keep <- !is.na(flgs) & nzchar(flgs)
    if (!any(keep)) {
      next
    }
    parts[[length(parts) + 1L]] <- data.table::data.table(
      year = as.integer(dt[["year"]][keep]),
      polity_code = as.character(dt[["polity_code"]][keep]),
      item_cbs_code = as.integer(dt[["item_cbs_code"]][keep]),
      element = as.character(dt[["element"]][keep]),
      fao_flag = flgs[keep]
    )
  }
  if (length(parts) == 0L) {
    return(NULL)
  }
  out <- data.table::rbindlist(parts, use.names = TRUE)
  unique(out, by = c("year", "polity_code", "item_cbs_code", "element"))
}

.fill_with_proxies_ssm <- function(
  dt,
  pop_dt,
  land_dt,
  by_cols,
  anchor_data = NULL,
  flag_data = NULL,
  anchor_window = NULL,
  include_uncertainty = FALSE
) {
  work <- data.table::copy(dt)
  n_orig <- nrow(work)
  proxy_elems <- .cbs_proxy_elements()
  sd_cols <- paste0(proxy_elems, "_sd_log")

  if (n_orig == 0L) {
    join_cols <- c("year", "polity_code")
    work <- merge(work, pop_dt, by = join_cols, all.x = TRUE, sort = FALSE)
    work <- merge(work, land_dt, by = join_cols, all.x = TRUE, sort = FALSE)
    if ("gdppc" %in% names(work)) {
      data.table::set(work, j = "gdppc", value = NULL)
    }
    if (isTRUE(include_uncertainty)) {
      for (sc in sd_cols) {
        data.table::set(work, j = sc, value = numeric(0))
      }
    }
    return(tibble::as_tibble(work))
  }

  data.table::set(work, j = "..is_anchor_ext", value = FALSE)

  if (!is.null(anchor_data) && nrow(anchor_data) > 0L) {
    anc_wide <- .cbs_anchor_to_wide(anchor_data, work, by_cols)
    if (!is.null(anc_wide) && nrow(anc_wide) > 0L) {
      data.table::set(anc_wide, j = "..is_anchor_ext", value = TRUE)
      work <- data.table::rbindlist(
        list(work, anc_wide),
        use.names = TRUE,
        fill = TRUE
      )
    }
  }

  join_cols <- c("year", "polity_code")
  work <- merge(work, pop_dt, by = join_cols, all.x = TRUE, sort = FALSE)
  work <- merge(work, land_dt, by = join_cols, all.x = TRUE, sort = FALSE)
  data.table::setorderv(work, c(by_cols, "year"))
  data.table::set(work, j = "..row_id", value = seq_len(nrow(work)))
  # `work` is sorted by `c(by_cols, "year")`, so an integer run-length ID
  # replaces 5x repeated composite-string hashing across proxy elements
  # (whep#777).
  work_skey <- data.table::rleidv(work, cols = by_cols)

  for (elem_col in proxy_elems) {
    if (!(elem_col %in% names(work))) {
      next
    }
    work <- .fill_cbs_destiny_ssm(
      work = work,
      elem_col = elem_col,
      by_cols = by_cols,
      flag_data = flag_data,
      anchor_window = anchor_window,
      include_uncertainty = include_uncertainty,
      skey = work_skey
    )
  }
  rm(work_skey)

  work <- work[!(work[["..is_anchor_ext"]] %in% TRUE)]
  drop_cols <- intersect(
    c("..is_anchor_ext", "..row_id", "gdppc"),
    names(work)
  )
  if (length(drop_cols) > 0L) {
    data.table::set(work, j = drop_cols, value = NULL)
  }
  data.table::setDF(work)
  attr(work, ".internal.selfref") <- NULL
  tibble::as_tibble(work)
}

.cbs_anchor_to_wide <- function(anchor_data, work, by_cols) {
  anc <- data.table::as.data.table(anchor_data)
  if (all(c("element", "value") %in% names(anc))) {
    anc <- anc[anc[["element"]] %in% .cbs_proxy_elements()]
    if (nrow(anc) == 0L) {
      return(NULL)
    }
    id_vars <- intersect(c("year", by_cols), names(anc))
    lhs <- paste(id_vars, collapse = " + ")
    anc_w <- data.table::dcast(
      anc,
      stats::as.formula(paste(lhs, "~ element")),
      value.var = "value",
      fun.aggregate = mean
    )
    for (el in intersect(.cbs_proxy_elements(), names(anc_w))) {
      v <- anc_w[[el]]
      v[is.nan(v)] <- NA_real_
      data.table::set(anc_w, j = el, value = v)
    }
  } else {
    keep_cols <- intersect(
      c("year", by_cols, .cbs_proxy_elements()),
      names(anc)
    )
    anc_w <- data.table::copy(anc[, keep_cols, with = FALSE])
  }
  work_skeys <- unique(data.table::setDT(as.list(work)[by_cols]))
  keep_s <- !is.na(.cbs_match_key_rows(work_skeys, anc_w, by_cols))
  anc_w <- anc_w[keep_s]
  if (nrow(anc_w) == 0L) {
    return(NULL)
  }
  yr_cols <- c(by_cols, "year")
  work_yr_keys <- unique(data.table::setDT(as.list(work)[yr_cols]))
  drop_y <- !is.na(.cbs_match_key_rows(work_yr_keys, anc_w, yr_cols))
  anc_w <- anc_w[!drop_y]
  if (nrow(anc_w) == 0L) {
    return(NULL)
  }
  anc_w
}

.cbs_ssm_anchor_window <- function(yrs, vals, anchor_window) {
  if (!is.null(anchor_window)) {
    return(as.integer(anchor_window))
  }
  if (any(yrs < 1961L) && any(yrs >= 1961L & yrs <= 1965L)) {
    return(1961L:1965L)
  }
  miss_yrs <- yrs[is.na(vals)]
  pos_yrs <- yrs[is.finite(vals) & vals > 0]
  if (length(miss_yrs) == 0L || length(pos_yrs) == 0L) {
    return(1961L:1965L)
  }
  after_miss <- pos_yrs[pos_yrs > min(miss_yrs)]
  if (length(after_miss) == 0L) {
    return(1961L:1965L)
  }
  a0 <- min(after_miss)
  seq.int(a0, a0 + 4L, by = 1L)
}

.cbs_anchor_flag_vec <- function(sub, elem_col, flag_data) {
  if (is.null(flag_data) || nrow(flag_data) == 0L) {
    return(NULL)
  }
  fd <- data.table::setDT(as.list(flag_data))
  fd_el <- fd[fd[["element"]] == elem_col]
  if (nrow(fd_el) == 0L) {
    return(NULL)
  }
  join_cols <- c("year", "polity_code", "item_cbs_code")
  fd_u <- unique(
    fd_el[, c(join_cols, "fao_flag"), with = FALSE],
    by = join_cols
  )
  idx <- .cbs_match_key_rows(fd_u, sub, join_cols)
  flgs <- as.character(fd_u[["fao_flag"]][idx])
  # Nearly all FAOSTAT FBS/CBS old rows carry flag "S" ("Standardized /
  # derived", obs_sd_log = 0.15). Normalising universal "S"/"SD" to baseline
  # "A" (0.03) avoids over-smoothing clean anchors while retaining full
  # down-weighting on genuinely imputed/estimated flags ("E", "I", "Im", "Fc",
  # "P") and Policy 8 single-year anomaly down-weighting.
  flgs[is.na(flgs) | flgs %in% c("S", "SD")] <- "A"
  flgs
}

.fill_cbs_destiny_ssm <- function(
  work,
  elem_col,
  by_cols,
  flag_data = NULL,
  anchor_window = NULL,
  include_uncertainty = FALSE,
  skey = NULL
) {
  sd_col <- paste0(elem_col, "_sd_log")
  if (isTRUE(include_uncertainty) && !(sd_col %in% names(work))) {
    data.table::set(work, j = sd_col, value = NA_real_)
  }

  val <- as.numeric(work[[elem_col]])
  is_orig <- !(work[["..is_anchor_ext"]] %in% TRUE)
  if (is.null(skey)) {
    skey <- .bc_group_id(work, by_cols)
  }

  has_na_keys <- unique(skey[is_orig & is.na(val)])
  if (length(has_na_keys) == 0L) {
    return(work)
  }
  has_pos_keys <- unique(skey[is.finite(val) & val > 0])
  neg_orig_keys <- unique(skey[is_orig & is.finite(val) & val < 0])
  elig_keys <- setdiff(intersect(has_na_keys, has_pos_keys), neg_orig_keys)
  if (length(elig_keys) == 0L) {
    return(work)
  }

  elig_idx <- which(skey %in% elig_keys)
  sub_cols <- unique(intersect(
    c(
      "..row_id",
      "year",
      "..is_anchor_ext",
      "pop",
      "gdppc",
      "agriland",
      elem_col,
      by_cols
    ),
    names(work)
  ))
  sub <- work[elig_idx, sub_cols, with = FALSE]
  sub_val <- as.numeric(sub[[elem_col]])
  # Mask any negative values in appended post-1961 anchor rows before log-space
  # fitting; raw observations in `work` are never modified.
  sub_val[is.finite(sub_val) & sub_val < 0] <- NA_real_

  sub_key <- skey[elig_idx]
  rm(elig_idx)
  sub_orig <- !(sub[["..is_anchor_ext"]] %in% TRUE)
  need_m <- sub_orig & is.na(sub_val)
  anc_m <- is.finite(sub_val) & sub_val > 0

  pop_v <- as.numeric(sub[["pop"]])
  gdp_v <- if ("gdppc" %in% names(sub)) {
    as.numeric(sub[["gdppc"]])
  } else {
    rep(NA_real_, nrow(sub))
  }
  agri_v <- if ("agriland" %in% names(sub)) {
    as.numeric(sub[["agriland"]])
  } else {
    rep(NA_real_, nrow(sub))
  }

  ok_pop <- is.finite(pop_v) & pop_v > 0
  ok_gdp <- is.finite(gdp_v) & gdp_v > 0
  ok_agri <- is.finite(agri_v) & agri_v > 0
  ok_pg <- ok_pop & ok_gdp

  # Per-series proxy selection (never mixing scale bases inside one series):
  # 1. `pop * gdppc^0.25` when `gdppc` covers all positive-`pop` target/anchor
  #    rows of the series (empirically best on 15- and 20-year CBS holdouts).
  # 2. `pop` when `pop` covers both target and anchor rows.
  # 3. `agriland` fallback for `feed` when `pop` is unavailable.
  pg_miss_on_pop <- unique(sub_key[ok_pop & !ok_gdp & (need_m | anc_m)])
  pg_keys <- setdiff(
    intersect(
      unique(sub_key[ok_pg & need_m]),
      unique(sub_key[ok_pg & anc_m])
    ),
    pg_miss_on_pop
  )
  pop_keys <- setdiff(
    intersect(
      unique(sub_key[ok_pop & need_m]),
      unique(sub_key[ok_pop & anc_m])
    ),
    pg_keys
  )
  agri_keys <- if (identical(elem_col, "feed")) {
    setdiff(
      intersect(
        unique(sub_key[ok_agri & need_m]),
        unique(sub_key[ok_agri & anc_m])
      ),
      c(pg_keys, pop_keys)
    )
  } else {
    integer(0L)
  }

  use_pg <- sub_key %in% pg_keys
  use_pop <- sub_key %in% pop_keys
  use_agri <- sub_key %in% agri_keys
  can_px <- use_pg | use_pop | use_agri
  if (!any(can_px)) {
    return(work)
  }

  proxy_vec <- rep(NA_real_, nrow(sub))
  proxy_vec[use_pg] <- pop_v[use_pg] * (gdp_v[use_pg]^0.25)
  proxy_vec[use_pop] <- pop_v[use_pop]
  proxy_vec[use_agri] <- agri_v[use_agri]

  keep_sub <- can_px &
    (!(sub[["..is_anchor_ext"]] %in% TRUE) |
      (is.finite(proxy_vec) & proxy_vec > 0))
  sub <- sub[keep_sub]
  sub_val <- sub_val[keep_sub]
  proxy_vec <- proxy_vec[keep_sub]

  inp <- data.table::data.table(
    ..row_id = sub[["..row_id"]],
    year = as.integer(sub[["year"]]),
    value = sub_val,
    ..proxy = proxy_vec
  )
  for (col in by_cols) {
    data.table::set(inp, j = col, value = sub[[col]])
  }

  cbs_flags <- .cbs_anchor_flag_vec(sub, elem_col, flag_data)
  flag_col_nm <- NULL
  if (!is.null(cbs_flags)) {
    data.table::set(inp, j = "..cbs_flag", value = cbs_flags)
    flag_col_nm <- "..cbs_flag"
  }

  win <- .cbs_ssm_anchor_window(inp[["year"]], inp[["value"]], anchor_window)
  obs_sd <- .compute_robust_anchor_sd(
    inp,
    group_cols = by_cols,
    value_col = "value",
    proxy_col = "..proxy",
    flag_col = flag_col_nm,
    anchor_window = win,
    k_thresh = 3.0,
    min_dev = 0.20,
    sd_mult = 2.0
  )
  data.table::set(inp, j = "..anchor_obs_sd", value = obs_sd)

  imp <- impute_whep_panel(
    inp,
    value_col = value,
    time_col = year,
    .by = by_cols,
    method = "ssm_proxy",
    options = list(
      proxy_col = "..proxy",
      proxy_beta = 1.0,
      obs_sd_col = "..anchor_obs_sd",
      sd_scale = .ssm_backcast_sd_scale(),
      denoise_observed = FALSE
    )
  )

  row_idx <- match(imp[["..row_id"]], work[["..row_id"]])
  imp_val <- as.numeric(imp[["value"]])
  imp_sd <- as.numeric(imp[["sd_log"]])
  cur_val <- as.numeric(work[[elem_col]])
  fill_ok <- !is.na(row_idx) &
    is.na(cur_val[row_idx]) &
    is.finite(imp_val) &
    !(work[["..is_anchor_ext"]][row_idx] %in% TRUE)

  if (any(fill_ok)) {
    tgt <- row_idx[fill_ok]
    cur_val[tgt] <- imp_val[fill_ok]
    data.table::set(work, j = elem_col, value = cur_val)
    if (isTRUE(include_uncertainty)) {
      cur_sd <- as.numeric(work[[sd_col]])
      cur_sd[tgt] <- imp_sd[fill_ok]
      data.table::set(work, j = sd_col, value = cur_sd)
    }
  }
  work
}

.finalise_historical_ssm <- function(df, items, include_uncertainty = FALSE) {
  dt <- if (data.table::is.data.table(df)) {
    data.table::copy(df)
  } else {
    data.table::setDT(as.list(df))
  }
  if (anyDuplicated(items[["item_cbs"]]) == 0L) {
    g_idx <- match(dt[["item_cbs"]], items[["item_cbs"]])
    data.table::set(dt, j = "group", value = items[["group"]][g_idx])
  } else {
    it_dt <- unique(
      data.table::setDT(as.list(items))[, c("item_cbs", "group"), with = FALSE],
      by = "item_cbs"
    )
    dt <- merge(
      dt,
      it_dt,
      by = "item_cbs",
      all.x = TRUE,
      sort = FALSE
    )
  }

  zero_cols <- c(
    "food",
    "other_uses",
    "feed",
    "processing",
    "processing_primary",
    "seed"
  )
  measure_cols <- c(
    "production",
    "domestic_supply",
    "import",
    "export",
    "food",
    "feed",
    "other_uses",
    "processing",
    "processing_primary",
    "seed"
  )
  for (col in measure_cols) {
    if (!(col %in% names(dt))) {
      data.table::set(dt, j = col, value = NA_real_)
    } else if (!is.double(dt[[col]])) {
      data.table::set(dt, j = col, value = as.double(dt[[col]]))
    }
  }

  geo_col <- .cbs_active_geo_col(dt)
  id_cols <- c(
    "year",
    intersect(c("polity_code", "area", "area_code"), names(dt)),
    "item_cbs",
    "item_cbs_code",
    intersect("supply_negative", names(dt))
  )

  if (nrow(dt) == 0L) {
    empty_out <- dt[, id_cols, with = FALSE]
    data.table::set(empty_out, j = "element", value = character(0))
    data.table::set(empty_out, j = "value", value = numeric(0))
    if (isTRUE(include_uncertainty)) {
      data.table::set(empty_out, j = "imputation_status", value = character(0))
      data.table::set(empty_out, j = "value_sd_log", value = numeric(0))
      data.table::set(empty_out, j = "value_lower", value = numeric(0))
      data.table::set(empty_out, j = "value_upper", value = numeric(0))
    }
    return(whep_carry_access(.cbs_dt_to_tibble(empty_out), df, items))
  }

  # A row has active balance evidence if any primary balance/destiny element is
  # observed or filled in that country-item-year.
  act_cols <- c("production", "domestic_supply", zero_cols)
  row_active <- rep(FALSE, nrow(dt))
  for (ac in act_cols) {
    v <- dt[[ac]]
    row_active <- row_active | (!is.na(v) & is.finite(v))
  }
  data.table::set(dt, j = "..row_active", value = row_active)

  sd_lookup <- NULL
  if (isTRUE(include_uncertainty)) {
    sd_lookup <- .cbs_melt_proxy_sd(dt, geo_col)
  }

  melt_ids <- c(id_cols, "group", "..row_active")
  long <- data.table::melt(
    dt[, c(melt_ids, measure_cols), with = FALSE],
    id.vars = melt_ids,
    measure.vars = measure_cols,
    variable.name = "element",
    value.name = "value",
    variable.factor = FALSE,
    na.rm = FALSE
  )
  data.table::set(long, j = "..row_id", value = seq_len(nrow(long)))

  cls_by <- c(geo_col, "item_cbs", "item_cbs_code", "element")
  n_long <- nrow(long)
  key_df <- structure(
    as.list(long)[cls_by],
    class = "data.frame",
    row.names = c(NA_integer_, -n_long)
  )
  series_id <- vctrs::vec_group_id(key_df)
  n_ser <- attr(series_id, "n")
  attributes(series_id) <- NULL
  val <- as.numeric(long[["value"]])
  elem <- as.character(long[["element"]])
  grp <- as.character(long[["group"]])
  item_nm <- as.character(long[["item_cbs"]])
  is_na <- is.na(val)

  has_pos_ser <- logical(n_ser)
  pos_m <- is.finite(val) & val > 0
  if (any(pos_m)) {
    has_pos_ser[series_id[pos_m]] <- TRUE
  }
  ever_pos <- has_pos_ser[series_id]

  # Domain structural-zero rules (passed into `classify_panel_cells()`):
  # 1. Non-processed-crop production without record -> structural zero.
  # 2. Non-primary-crop seed (animal, fish, processed, residues) -> structural 0.
  # 3. Non-pp-item `processing_primary` -> structural zero.
  # 4. Destinies never positive in an active balance series -> structural zero.
  # Missing cells in series that ARE positive elsewhere (e.g. unproxied years or
  # missing harvested area for crop seed) remain `"missing"` and are NOT zeroed.
  sz_prod <- is_na & elem == "production" & !is.na(grp) & grp != "Crop products"
  sz_seed <- is_na & elem == "seed" & !is.na(grp) & grp != "Primary crops"
  sz_pp <- is_na &
    elem == "processing_primary" &
    !.chr_in(item_nm, .cbs_pp_items())
  sz_unused <- is_na &
    .chr_in(elem, zero_cols) &
    (long[["..row_active"]] %in% TRUE) &
    !ever_pos
  is_sz <- sz_prod | sz_seed | sz_pp | sz_unused

  cls_elems <- c("production", zero_cols)
  need_ser <- logical(n_ser)
  need_row_m <- .chr_in(elem, cls_elems) & (is_na | (is.finite(val) & val == 0))
  if (any(need_row_m)) {
    need_ser[series_id[need_row_m]] <- TRUE
  }
  need_cls <- need_ser[series_id]

  cell_status <- data.table::fifelse(
    is_na,
    "missing",
    data.table::fifelse(is.finite(val) & val == 0, "published_zero", "observed")
  )

  if (any(need_cls)) {
    cls_cols <- c("..row_id", "year", cls_by, "value")
    cls_in <- long[which(need_cls), cls_cols, with = FALSE]
    sz_rows <- need_cls & is_sz
    sz_tbl <- if (any(sz_rows)) {
      unique(long[which(sz_rows), c("year", cls_by), with = FALSE])
    } else {
      NULL
    }
    cls_out <- classify_panel_cells(
      cls_in,
      value,
      time_col = year,
      .by = cls_by,
      options = list(structural_zeros = sz_tbl)
    )
    m_idx <- match(cls_out[["..row_id"]], long[["..row_id"]])
    val[m_idx] <- as.numeric(cls_out[["value"]])
    cell_status[m_idx] <- as.character(cls_out[["status"]])
    data.table::set(long, j = "value", value = val)
  }

  data.table::set(long, j = "..cell_status", value = cell_status)

  # Keep observed, imputed, published-zero, and structural-zero rows; omit
  # genuinely unobserved `"missing"` cells instead of blindly booking them as 0.
  keep <- cell_status != "missing" & !is.na(long[["value"]])
  long <- long[which(keep)]

  out_cols <- c(id_cols, "element", "value")
  if (isTRUE(include_uncertainty)) {
    sd_vec <- rep(NA_real_, nrow(long))
    if (!is.null(sd_lookup) && nrow(sd_lookup) > 0L && nrow(long) > 0L) {
      lk_cols <- c("year", geo_col, "item_cbs", "item_cbs_code", "element")
      s_idx <- .cbs_match_key_rows(sd_lookup, long, lk_cols)
      hit <- !is.na(s_idx)
      if (any(hit)) {
        sd_vec[hit] <- sd_lookup[["..sd_log"]][s_idx[hit]]
      }
    }
    st_vec <- as.character(long[["..cell_status"]])
    st_vec[st_vec == "observed" & is.finite(sd_vec)] <- "imputed"
    data.table::set(long, j = "imputation_status", value = st_vec)
    data.table::set(long, j = "value_sd_log", value = sd_vec)
    long <- .cbs_compute_unc_bounds(long)
    out_cols <- c(
      out_cols,
      "imputation_status",
      "value_sd_log",
      "value_lower",
      "value_upper"
    )
  }

  whep_carry_access(
    .cbs_dt_to_tibble(long[, out_cols, with = FALSE]),
    df,
    items
  )
}

.cbs_melt_one_sd <- function(sc, dt, key_cols) {
  el <- sub("_sd_log$", "", sc)
  sd_v <- as.numeric(dt[[sc]])
  ok <- is.finite(sd_v) & sd_v >= 0
  if (!any(ok)) {
    return(NULL)
  }
  res <- dt[ok, key_cols, with = FALSE]
  data.table::set(res, j = "element", value = el)
  data.table::set(res, j = "..sd_log", value = sd_v[ok])
  res
}

.cbs_melt_proxy_sd <- function(dt, geo_col) {
  proxy_elems <- .cbs_proxy_elements()
  sd_cols <- paste0(proxy_elems, "_sd_log")
  present <- intersect(sd_cols, names(dt))
  if (length(present) == 0L) {
    return(NULL)
  }
  key_cols <- c("year", geo_col, "item_cbs", "item_cbs_code")
  parts <- lapply(present, .cbs_melt_one_sd, dt = dt, key_cols = key_cols)
  parts <- parts[!vapply(parts, is.null, logical(1L))]
  if (length(parts) == 0L) {
    return(NULL)
  }
  data.table::rbindlist(parts, use.names = TRUE)
}

.cbs_compute_unc_bounds <- function(dt, level = 0.90) {
  n <- nrow(dt)
  val <- dt[["value"]]
  if (!is.double(val)) {
    val <- as.double(val)
  }
  sd_log <- dt[["value_sd_log"]]
  if (!is.double(sd_log)) {
    sd_log <- as.double(sd_log)
  }
  z <- stats::qnorm(0.5 + level / 2)

  has_pos <- is.finite(val) & val > 0 & is.finite(sd_log) & sd_log >= 0
  is_zero <- is.finite(val) & val == 0

  lower <- rep(NA_real_, n)
  upper <- rep(NA_real_, n)
  if (any(has_pos)) {
    hp <- which(has_pos)
    val_hp <- val[hp]
    zsd <- z * sd_log[hp]
    lower[hp] <- val_hp * exp(-zsd)
    upper[hp] <- val_hp * exp(zsd)
  }
  if (any(is_zero)) {
    lower[is_zero] <- 0
    upper[is_zero] <- 0
    sd_log[is_zero] <- 0
  }

  data.table::set(dt, j = "value_sd_log", value = sd_log)
  data.table::set(dt, j = "value_lower", value = lower)
  data.table::set(dt, j = "value_upper", value = upper)
  dt
}

.cbs_flag_to_sd <- function(flags) {
  rel <- default_flag_reliability()
  flgs <- if (is.character(flags)) flags else as.character(flags)
  out <- as.numeric(
    rel[["obs_sd_log"]][data.table::chmatch(flgs, as.character(rel[["flag"]]))]
  )
  out[is.na(out)] <- 0.15
  out
}

.cbs_attach_pre_unc <- function(pre_dt, pre_is_obs, flag_data = NULL) {
  n <- nrow(pre_dt)
  if (n == 0L) {
    data.table::set(pre_dt, j = "imputation_status", value = character(0))
    data.table::set(pre_dt, j = "value_sd_log", value = numeric(0))
    data.table::set(pre_dt, j = "value_lower", value = numeric(0))
    data.table::set(pre_dt, j = "value_upper", value = numeric(0))
    return(pre_dt)
  }
  val <- pre_dt[["value"]]
  if (!is.double(val)) {
    val <- as.double(val)
  }
  is_zero <- is.finite(val) & val == 0

  status_in <- if ("imputation_status" %in% names(pre_dt)) {
    as.character(pre_dt[["imputation_status"]])
  } else {
    data.table::fifelse(
      pre_is_obs & is_zero,
      "published_zero",
      data.table::fifelse(pre_is_obs, "observed", "imputed")
    )
  }
  sd_in <- if ("value_sd_log" %in% names(pre_dt)) {
    as.numeric(pre_dt[["value_sd_log"]])
  } else {
    rep(NA_real_, n)
  }

  st_out <- status_in
  st_out[pre_is_obs & is_zero] <- "published_zero"
  st_out[pre_is_obs & !is_zero] <- "observed"
  st_out[!pre_is_obs & !.chr_in(st_out, "structural_zero")] <- "imputed"

  sd_out <- sd_in
  obs_idx <- which(pre_is_obs & !is_zero)
  if (length(obs_idx) > 0L) {
    if (!is.null(flag_data) && nrow(flag_data) > 0L) {
      obs_flags <- rep(NA_character_, length(obs_idx))
      lk_cols <- c("year", "polity_code", "item_cbs_code", "element")
      pre_sub <- pre_dt[obs_idx, lk_cols, with = FALSE]
      idx <- .cbs_match_key_rows(flag_data, pre_sub, lk_cols)
      hit <- !is.na(idx)
      if (any(hit)) {
        obs_flags[hit] <- as.character(flag_data[["fao_flag"]][idx[hit]])
      }
      sd_out[obs_idx] <- .cbs_flag_to_sd(obs_flags)
    } else {
      sd_out[obs_idx] <- 0.15
    }
  }
  sd_out[.chr_in(st_out, c("structural_zero", "published_zero"))] <- 0

  data.table::set(pre_dt, j = "imputation_status", value = st_out)
  data.table::set(pre_dt, j = "value_sd_log", value = sd_out)
  .cbs_compute_unc_bounds(pre_dt)
}

.cbs_attach_post_unc <- function(post_dt) {
  n <- nrow(post_dt)
  if (n == 0L) {
    data.table::set(post_dt, j = "imputation_status", value = character(0))
    data.table::set(post_dt, j = "value_sd_log", value = numeric(0))
    data.table::set(post_dt, j = "value_lower", value = numeric(0))
    data.table::set(post_dt, j = "value_upper", value = numeric(0))
    return(post_dt)
  }
  val <- post_dt[["value"]]
  if (!is.double(val)) {
    val <- as.double(val)
  }
  is_zero <- is.finite(val) & val == 0
  st_out <- data.table::fifelse(is_zero, "published_zero", "observed")

  flgs <- if ("fao_flag" %in% names(post_dt)) {
    post_dt[["fao_flag"]]
  } else {
    NULL
  }
  sd_out <- if (is.null(flgs)) {
    rep(0.15, n)
  } else {
    .cbs_flag_to_sd(flgs)
  }
  if (any(is_zero)) {
    sd_out[is_zero] <- 0
  }

  data.table::set(post_dt, j = "imputation_status", value = st_out)
  data.table::set(post_dt, j = "value_sd_log", value = sd_out)
  .cbs_compute_unc_bounds(post_dt)
}

.hist_left_join_dt <- function(dt, rhs, join_cols) {
  extra <- setdiff(names(rhs), join_cols)
  if (length(extra) == 0L) {
    return(dt)
  }
  if (nrow(rhs) == 0L) {
    for (col in extra) {
      data.table::set(
        dt,
        j = col,
        value = rhs[[col]][rep(NA_integer_, nrow(dt))]
      )
    }
    return(dt)
  }
  if (anyDuplicated(rhs, by = join_cols) == 0L) {
    hit <- .cbs_match_key_rows(rhs, dt, join_cols)
    for (col in extra) {
      data.table::set(dt, j = col, value = rhs[[col]][hit])
    }
    return(dt)
  }
  merge(dt, rhs, by = join_cols, all.x = TRUE, sort = FALSE)
}
