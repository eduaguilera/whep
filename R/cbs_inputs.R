# -- Input reading for CBS -----------------------------------------------------

.cbs_read_inputs <- function(
  primary_all,
  years,
  hist_trade_scale = .hist_trade_scale_choices(),
  silk_basis = .silk_basis_choices(),
  silk_duplicate_use = .silk_duplicate_use_choices(),
  tobacco_leaf_use = .tobacco_leaf_use_choices(),
  fbs_trade_basis = .fbs_trade_basis_choices(),
  residue_backcast = .cbs_residue_backcast_choices(),
  aggregate_proxy = .cbs_aggregate_proxy_choices()
) {
  hist_trade_scale <- rlang::arg_match(
    hist_trade_scale,
    .hist_trade_scale_choices()
  )
  silk_basis <- rlang::arg_match(silk_basis, .silk_basis_choices())
  fbs_trade_basis <- rlang::arg_match(
    fbs_trade_basis,
    .fbs_trade_basis_choices()
  )
  # Reuse CB extracts from production build if available
  cb <- attr(primary_all, ".cb_extracts")
  if (.cbs_reuse_extracts(cb)) {
    fbs_new <- cb$fbs_new
    fbs_old <- cb$fbs_old
    cbs_crops <- cb$cbs_crops
    cbs_animals <- cb$cbs_animals
  } else {
    fbs_new <- .extract_cb("faostat-fbs-new", years = years)
    fbs_old <- .extract_cb("faostat-fbs-old", years = years)
    cbs_crops <- .extract_cb("faostat-cbs-old-crops", years = years)
    cbs_animals <- .extract_cb("faostat-cbs-old-animal", years = years)
  }
  palm_support <- .cbs_palm_support(
    list(fbs_new = fbs_new, fbs_old = fbs_old),
    years
  )
  # Which vintage sets the trade level of the items FBS_New books on two
  # bases (whep#1495, whep#1550).
  fbs_rebase <- .fbs_rebase_factors(fbs_new, fbs_old, fbs_trade_basis)
  .warn_fbs_rebase_absent(fbs_new, fbs_rebase, fbs_trade_basis)
  # "Processed" and "Residuals" are read only for the silk chain and removed
  # again by `.cbs_silk_mass_basis()`, whatever the method (whep#1251,
  # whep#1281).
  cbs_new <- .extract_fao(
    "faostat-cbs-new",
    years = years,
    keep_elements = c("Processed", "Residuals")
  )
  cbs_new_accounts <- attr(cbs_new, "source_accounts")
  cbs_new <- cbs_new |>
    .cbs_silk_mass_basis(silk_basis, duplicate_use = silk_duplicate_use) |>
    .cbs_tobacco_leaf_use(tobacco_leaf_use)
  attr(cbs_new, "source_accounts") <- cbs_new_accounts

  # Trade
  fao_trade <- .read_fao_trade(years = years) |>
    .trade_silk_mass_basis(silk_basis)
  fishstat_trade <- .read_fishstat_trade(years = years)
  # The screen bounds a pre-1961 reporter flow by the largest world flow
  # FAOSTAT records for the same item, so it reads its reference from the
  # FAOSTAT trade this build has already loaded -- no extra pin read
  # (whep#1085).
  trade_hist <- .read_historical_trade(
    years = years,
    reference = .hist_trade_world_reference(fao_trade),
    scale_screen = hist_trade_scale,
    reporter_reference = .hist_trade_reporter_reference(fao_trade)
  )

  # GDP over population
  gdp_pop <- .read_gdp_pop(years = years)

  # Primary production as CBS
  primary_cbs <- .primary_to_cbs(primary_all)
  primary_cbs_area <- .primary_to_cbs_area(primary_all)

  # Crop residues, and the pre-1961 years the pin does not reach grown back
  # along the crops they come from (whep#1508).
  residues <- .filter_years(get_primary_residues(), years)
  crop_residues <- .read_crop_residues(residues = residues)
  residue_backcast <- .cbs_residue_backcast(
    residues,
    primary_all,
    years,
    method = residue_backcast,
    aggregate_proxy = aggregate_proxy
  )

  # Land areas
  land_areas_wide <- .read_land_areas_wide(years = years)

  list(
    fbs_new = fbs_new,
    fbs_old = fbs_old,
    palm_support = palm_support,
    cbs_crops = cbs_crops,
    cbs_animals = cbs_animals,
    cbs_new = cbs_new,
    fao_trade = fao_trade,
    fishstat_trade = fishstat_trade,
    trade_hist = trade_hist,
    gdp_pop = gdp_pop,
    primary_cbs = primary_cbs,
    primary_cbs_area = primary_cbs_area,
    crop_residues = crop_residues,
    residue_feed_kgdm = dplyr::bind_rows(
      .residue_feed_kgdm(residues),
      attr(residue_backcast, "residue_feed_kgdm")
    ),
    residue_backcast = residue_backcast,
    land_areas_wide = land_areas_wide,
    fbs_rebase = fbs_rebase
  )
}

# The pin's `area` label is carried through untouched, because nothing keys on
# it. `.fill_with_proxies()` is this input's only consumer, reducing the pin
# onto reporting territories resolved from its ISO3 column (whep#721).
.read_gdp_pop <- function(years = NULL) {
  dt <- .read_input("gdp-population", years = years, year_col = "Year")
  if ("Year" %in% names(dt)) {
    data.table::setnames(dt, "Year", "year")
  }
  dt
}

# Enrich primary production output with CBS item names when absent.
# build_primary_production() may already return item_cbs_name; skip the join
# when the name is already present so dplyr does not suffix columns to .x/.y.
.enrich_primary_item_cbs <- function(primary_all) {
  out <- primary_all
  if ("item_cbs" %in% names(out)) {
    return(out)
  }
  if (!"item_cbs_name" %in% names(out)) {
    out <- add_item_cbs_name(out, code_column = "item_cbs_code")
  }
  dplyr::rename(out, item_cbs = item_cbs_name)
}

.cbs_has_legacy_geo <- function(df) {
  rlang::has_name(df, .cbs_legacy_geo_col())
}

# Re-attach legacy FAOSTAT code by `(year, polity_code)` when an upstream
# caller supplied it, without keying internal aggregations on it.
.cbs_carry_legacy_geo <- function(out, src) {
  legacy_col <- .cbs_legacy_geo_col()
  if (
    !rlang::has_name(src, legacy_col) ||
      rlang::has_name(out, legacy_col)
  ) {
    return(out)
  }
  lut <- data.table::as.data.table(
    as.list(src)[c("year", "polity_code", legacy_col)]
  )
  lut <- unique(
    lut[!is.na(polity_code)],
    by = c("year", "polity_code")
  )
  if (is.integer(out[["year"]])) {
    data.table::set(lut, j = "year", value = as.integer(lut[["year"]]))
  } else if (is.double(out[["year"]])) {
    data.table::set(lut, j = "year", value = as.double(lut[["year"]]))
  }
  if (data.table::is.data.table(out)) {
    return(merge(
      out,
      lut,
      by = c("year", "polity_code"),
      all.x = TRUE,
      sort = FALSE
    ))
  }
  dplyr::left_join(
    out,
    tibble::as_tibble(lut),
    by = c("year", "polity_code")
  )
}

.primary_to_cbs <- function(primary_all) {
  fodder_codes <- c(2000L, 2001L, 2002L, 2003L, 3002L)

  dt <- .ensure_polity_key(primary_all) |>
    .enrich_primary_item_cbs() |>
    as.list() |>
    data.table::as.data.table()
  dt[, element := "production"]
  dt <- dt[!is.na(item_cbs_code) & !is.na(polity_code)]
  by_cols <- c(
    "year",
    "polity_code",
    "item_cbs",
    "item_cbs_code",
    "unit",
    "element"
  )
  # The sum is over the production items that map to one CBS item, so the flag
  # of the CBS row is only defined when every one of them agrees -- a CBS
  # tonnage built from an official item and an imputed one is neither
  # (whep#581, whep#1044). Without this the flag would not survive
  # `.primary_to_cbs()` at all, and the FAOSTAT_prod rows of the CBS would stay
  # NA however faithfully `build_primary_production()` reported it. An
  # unflagged part is WHEP's own estimate, so it blocks the flag too.
  agg <- dt[, .(value = sum(value, na.rm = TRUE)), by = by_cols]
  agg <- .add_folded_fao_flags(agg, dt, by_cols, unflagged = "blocks")
  agg <- add_polity_name(agg, polity_col = "polity_code", name_col = "area")
  data.table::setDT(agg)
  agg <- agg[!is.na(area)]
  agg <- .cbs_carry_legacy_geo(agg, dt)

  feed_dt <- data.table::copy(agg[item_cbs_code %in% fodder_codes])
  feed_dt[, element := "feed"]

  out <- data.table::rbindlist(list(agg, feed_dt), use.names = TRUE)
  out[unit == "tonnes"]
}

# The harvested area the pre-1962 seed back-cast recovers its rate from.
#
# Keyed on the polity code, never on the `area` display label (whep#699).
# Dropping `area` from the aggregation keeps the historical seed join
# one-to-one without carrying duplicate labels for one territory.
.primary_to_cbs_area <- function(primary_all) {
  dt <- .ensure_polity_key(primary_all) |>
    .enrich_primary_item_cbs() |>
    as.list() |>
    data.table::as.data.table()
  dt <- dt[unit == "ha" & !is.na(item_cbs_code) & !is.na(polity_code)]
  by_cols <- c(
    "year",
    "polity_code",
    "item_cbs",
    "item_cbs_code"
  )
  agg <- dt[, .(area_ha = sum(value, na.rm = TRUE)), by = by_cols]
  .cbs_carry_legacy_geo(agg, dt)
}

# The residue rows the CBS carries, and only those.
#
# This used to copy the whole residue PRODUCTION row and relabel the copy as a
# use: `feed` for Straw and Other crop residues, `other_uses` for Firewood. So
# 100% of residue production was booked as eaten or burned, with no recovery
# rate and no feed-use fraction -- 7.21 Pg of residue feed at 2020 (fresh
# matter, first reported as dry, whep#1330), against the ~1.3 Pg the
# package's own coefficients give, and 5.74 Pg of it reaching
# feed availability, where it displaced pasture: grass demand was met as grass
# only 37% of the time while residues ran at 202% of theirs.
#
# The balance now carries only the residue that LEAVES the field.
# `production` is the recovered residue, `feed` its feed-use share and
# `other_uses` the rest, so production = feed + other_uses exactly. What stays
# on the field is not a commodity and never enters the balance; it reaches the
# soil through `residue_soil_dm_t` on the crop-NPP path, which is what stops
# the two sides of WHEP disagreeing about the same straw.
#
# Firewood is recovered like the others but is fuel, never feed, so its whole
# recovered mass is `other_uses`. Keyed on the residue item CODE rather than
# its name, unlike the name test this replaces.
.residue_cbs_elements <- function(
  res,
  bedding = "wirsenius",
  bedding_fraction = 0
) {
  feed_items <- c(2105L, 2106L) # Straw, Other crop residues
  split <- .residue_recovered_split(
    res,
    bedding = bedding,
    bedding_fraction = bedding_fraction
  )
  rec <- split$recovered
  feed_dm <- split$feed_dm_t
  is_feed_item <- as.integer(split$item_cbs_code_residue) %in% feed_items
  feed_val <- rep.int(0, length(rec))
  feed_val[is_feed_item] <- feed_dm[is_feed_item]
  other_val <- rec
  other_val[is_feed_item] <- rec[is_feed_item] - feed_dm[is_feed_item]

  prod_idx <- which(!is.na(rec) & rec > 0)
  feed_idx <- which(!is.na(feed_val) & feed_val > 0)
  other_idx <- which(!is.na(other_val) & other_val > 0)
  keep_cols <- setdiff(names(split), c("value", "recovered", "feed_dm_t"))
  idx <- c(prod_idx, feed_idx, other_idx)
  out <- split[idx, keep_cols, drop = FALSE]
  out$element <- c(
    rep.int("production", length(prod_idx)),
    rep.int("feed", length(feed_idx)),
    rep.int("other_uses", length(other_idx))
  )
  out$value <- c(rec[prod_idx], feed_val[feed_idx], other_val[other_idx])
  out
}

# Recovered residue and its feed share, per row of `get_primary_residues()`.
#
# `calculate_residue_destinies()` keys on `item_prod_code` (for the Krausmann
# recovery category) while the pinned residue table is keyed on the CBS crop
# item, so each row is bridged to the category (or categories) its CBS code
# covers. The bridge is 1:1 for 72 of the 73 CBS codes that carry a category;
# only 2570 spans two (Castor Beans and Rapeseed), and its mass is split
# weighted by production-item counts rather than assigned to whichever came
# first. The representative `item_prod_code` per category is exact, not an
# approximation: the destiny function reads nothing else from it.
#
# Units: `value` is FRESH matter (whep#1215), and so is everything derived from
# it here, `residue_dm_t` and `feed_dm_t` included -- the names are the destiny
# function's column contract, and its rates are unitless. The feed allocator
# converts to dry matter with `.residue_feed_kgdm()`.
.residue_recovered_split <- function(
  res,
  warn = TRUE,
  method_destiny = "recovery_regional",
  bedding = "wirsenius",
  bedding_fraction = 0
) {
  res <- tibble::as_tibble(res)
  crop_code <- as.integer(res$item_cbs_code_crop)
  res$item_cbs_code_crop <- crop_code
  n_res <- nrow(res)
  bridge <- .residue_krausmann_bridge()
  if (nrow(bridge) > 0L) {
    w <- as.numeric(bridge$category_weight)
    w_sum <- stats::ave(w, bridge$item_cbs_code_crop, FUN = sum)
    bridge$category_share <- w / w_sum
  } else {
    bridge$category_share <- double()
  }

  has_pol <- rlang::has_name(res, "polity_code")
  has_rep <- rlang::has_name(res, "reporting_polity_code")
  has_leg <- .cbs_has_legacy_geo(res)
  has_rk <- rlang::has_name(res, "region_krausmann")
  has_ru <- rlang::has_name(res, "region_un_sub")

  pair_info <- NULL
  if (n_res > 0L && !(has_rk && has_ru)) {
    if (has_pol || has_rep) {
      pol_vec <- as.character(
        if (has_pol) res$polity_code else res$reporting_polity_code
      )
      if (!anyNA(pol_vec) || !has_leg) {
        pair_info <- .residue_polity_pairs(pol_vec)
      }
    } else if (rlang::has_name(res, "year") && has_leg) {
      dt_ay <- data.table::data.table(
        area_code = res$area_code,
        year = res$year
      )
      u_ay <- unique(dt_ay)
      u_keyed <- .ensure_polity_key(tibble::as_tibble(u_ay))
      if (!anyNA(u_keyed$polity_code)) {
        u_pairs <- .residue_polity_pairs(as.character(u_keyed$polity_code))
        u_dt <- data.table::data.table(
          area_code = u_ay$area_code,
          year = u_ay$year,
          .pair_id = u_pairs$pair_id
        )
        pair_info <- list(
          pair_id = u_dt[
            dt_ay,
            on = c("area_code", "year"),
            ".pair_id",
            with = FALSE
          ][[1L]],
          pair_rk = u_pairs$pair_rk,
          pair_ru = u_pairs$pair_ru
        )
      }
    }
    if (is.null(pair_info) && has_leg) {
      u_areas <- unique(res$area_code)
      area_lut <- tibble::tibble(area_code = u_areas) |>
        dplyr::left_join(.residue_destiny_regions(), by = "area_code")
      pair_info <- .residue_region_pairs(
        match(res$area_code, area_lut$area_code),
        area_lut$region_krausmann,
        area_lut$region_un_sub
      )
    }
  }

  collapsed <- NULL
  if (
    n_res > 0L &&
      identical(method_destiny, "recovery_regional") &&
      !has_rk &&
      !has_ru &&
      !is.null(pair_info) &&
      !anyNA(bridge$item_cbs_code_crop)
  ) {
    collapsed <- .residue_split_grid(
      crop_code = crop_code,
      val_num = as.numeric(res$value),
      pair_info = pair_info,
      bridge = bridge,
      bedding = bedding,
      bedding_fraction = bedding_fraction
    )
  }
  if (is.null(collapsed)) {
    collapsed <- .residue_split_rowwise(
      res = res,
      bridge = bridge,
      pair_info = pair_info,
      method_destiny = method_destiny,
      bedding = bedding,
      bedding_fraction = bedding_fraction
    )
  }

  out <- res
  out$recovered <- collapsed$recovered
  out$feed_dm_t <- collapsed$feed_dm_t
  out$method_residue_destiny <- collapsed$method_residue_destiny
  out$method_residue_recovery <- collapsed$method_residue_recovery
  if (isTRUE(warn)) {
    .warn_unrecovered_residue(out)
  }
  out
}

# Compress a territory -> (region_krausmann, region_un_sub) lookup table into
# compact unique region pairs (at most ~32 pairs globally).
.residue_region_pairs <- function(terr_id, u_rk, u_ru) {
  rk_chr <- as.character(u_rk)
  ru_chr <- as.character(u_ru)
  pair_key <- paste(
    ifelse(is.na(rk_chr), "<NA>", rk_chr),
    ifelse(is.na(ru_chr), "<NA>", ru_chr),
    sep = "\r"
  )
  u_keys <- unique(pair_key)
  first_p <- data.table::chmatch(u_keys, pair_key)
  terr_to_pair <- data.table::chmatch(pair_key, u_keys)
  list(
    pair_id = terr_to_pair[terr_id],
    pair_rk = rk_chr[first_p],
    pair_ru = ru_chr[first_p]
  )
}

.residue_polity_pairs <- function(pol_vec) {
  pr <- whep::polity_regions
  p_idx <- data.table::chmatch(pol_vec, pr$polity_code)
  p_idx[is.na(p_idx)] <- nrow(pr) + 1L
  .residue_region_pairs(
    p_idx,
    c(pr$region_krausmann, NA_character_),
    c(pr$region_un_sub, NA_character_)
  )
}

# Evaluate recovery_regional destinies once per active (region pair, CBS crop)
# cell (~1,800 cells vs millions of rows) and scale by `res$value`. Falls back
# to `.residue_split_rowwise()` (returning NULL) if any active cell caps
# bedding or any row carries a negative value.
.residue_split_grid <- function(
  crop_code,
  val_num,
  pair_info,
  bridge,
  bedding,
  bedding_fraction
) {
  n_res <- length(crop_code)
  u_bc <- unique(as.integer(bridge$item_cbs_code_crop))
  n_crops <- length(u_bc) + 1L
  u_crops <- c(u_bc, NA_integer_)
  crop_id <- match(crop_code, u_bc, nomatch = n_crops)

  n_pairs <- length(pair_info$pair_rk)
  cell_id <- (pair_info$pair_id - 1L) * n_crops + crop_id
  n_grid <- n_pairs * n_crops
  cell_counts <- tabulate(cell_id, nbins = n_grid)
  active_cells <- which(cell_counts > 0L)
  n_active <- length(active_cells)

  act_pair <- ((active_cells - 1L) %/% n_crops) + 1L
  act_crop <- ((active_cells - 1L) %% n_crops) + 1L
  g_dest <- .residue_expand_bridge(
    crop_code = u_crops[act_crop],
    val_num = rep.int(1, n_active),
    reg_k = pair_info$pair_rk[act_pair],
    reg_u = pair_info$pair_ru[act_pair],
    bridge = bridge
  )
  g_dest <- withCallingHandlers(
    calculate_residue_destinies(
      g_dest,
      method = "recovery_regional",
      bedding = bedding,
      bedding_fraction = bedding_fraction
    ),
    whep_unmatched_recovery = function(w) invokeRestart("muffleWarning"),
    whep_bedding_capped = function(w) invokeRestart("muffleWarning")
  )

  g_burn_pre <- g_dest$residue_bedding_dm_t + g_dest$residue_burn_dm_t
  g_wanted <- (g_dest$residue_feed_dm_t + g_burn_pre) *
    g_dest$residue_bedding_fraction
  any_capped <- any(
    !is.na(g_wanted) & !is.na(g_burn_pre) & g_wanted > g_burn_pre
  )
  if (any_capped || any(is.infinite(val_num) | val_num < 0, na.rm = TRUE)) {
    return(NULL)
  }

  g_unm <- !g_dest$residue_recovery_matched
  if (any(g_unm)) {
    .residue_grid_unmatched(
      g_dest = g_dest,
      g_unm = g_unm,
      active_cells = active_cells,
      n_grid = n_grid,
      cell_id = cell_id,
      cell_counts = cell_counts,
      val_num = val_num
    )
  }

  g_col <- .collapse_residue_destiny(g_dest, n_active)
  rec_grid <- numeric(n_grid)
  feed_grid <- numeric(n_grid)
  rec_grid[active_cells] <- g_col$recovered
  feed_grid[active_cells] <- g_col$feed_dm_t

  rec_out <- val_num * rec_grid[cell_id]
  feed_out <- val_num * feed_grid[cell_id]
  if (anyNA(val_num)) {
    rec_out[is.na(rec_out)] <- 0
    feed_out[is.na(feed_out)] <- 0
  }
  list(
    recovered = rec_out,
    feed_dm_t = feed_out,
    method_residue_destiny = rep.int("recovery_regional", n_res),
    method_residue_recovery = rep.int("wirsenius", n_res)
  )
}

.residue_grid_unmatched <- function(
  g_dest,
  g_unm,
  active_cells,
  n_grid,
  cell_id,
  cell_counts,
  val_num
) {
  n_active <- length(active_cells)
  unm_row <- g_dest$.residue_row[g_unm]
  unm_n_act <- tabulate(unm_row, nbins = n_active)
  n_rows <- sum(as.numeric(cell_counts[active_cells]) * unm_n_act)

  unm_sh <- g_dest$residue_dm_t[g_unm]
  ok_sh <- !is.na(unm_sh)
  mass_mt <- 0
  if (any(ok_sh)) {
    sh_act <- numeric(n_active)
    sh_sum <- stats::aggregate(
      unm_sh[ok_sh],
      by = list(row = unm_row[ok_sh]),
      FUN = sum
    )
    sh_act[sh_sum$row] <- sh_sum$x
    sh_grid <- numeric(n_grid)
    sh_grid[active_cells] <- sh_act
    row_sh <- sh_grid[cell_id]
    hit <- row_sh > 0
    if (any(hit)) {
      mass_mt <- round(sum(val_num[hit] * row_sh[hit], na.rm = TRUE) / 1e6)
    }
  }
  regions <- sort(unique(dplyr::coalesce(
    as.character(g_dest$region_krausmann[g_unm]),
    "<no region>"
  )))
  .emit_unmatched_recovery(n_rows, mass_mt, regions, "report")
}

# Row-wise fallback for empty inputs, `method_destiny = "shares"`,
# caller-supplied region columns, missing geo keys, negative values, or capped
# bedding.
.residue_split_rowwise <- function(
  res,
  bridge,
  pair_info,
  method_destiny,
  bedding,
  bedding_fraction
) {
  n_res <- nrow(res)
  reg_k <- if (rlang::has_name(res, "region_krausmann")) {
    as.character(res$region_krausmann)
  } else if (!is.null(pair_info)) {
    pair_info$pair_rk[pair_info$pair_id]
  } else {
    NULL
  }
  reg_u <- if (rlang::has_name(res, "region_un_sub")) {
    as.character(res$region_un_sub)
  } else if (!is.null(pair_info)) {
    pair_info$pair_ru[pair_info$pair_id]
  } else {
    NULL
  }
  if (is.null(reg_k) || is.null(reg_u)) {
    has_geo <- rlang::has_name(res, "polity_code") ||
      rlang::has_name(res, "reporting_polity_code") ||
      .cbs_has_legacy_geo(res)
    if (n_res == 0L && has_geo) {
      if (is.null(reg_k)) {
        reg_k <- character()
      }
      if (is.null(reg_u)) {
        reg_u <- character()
      }
    } else {
      attached <- .attach_polity_residue_regions(res)
      if (is.null(reg_k) && rlang::has_name(attached, "region_krausmann")) {
        reg_k <- as.character(attached$region_krausmann)
      }
      if (is.null(reg_u) && rlang::has_name(attached, "region_un_sub")) {
        reg_u <- as.character(attached$region_un_sub)
      }
    }
  }
  yr <- if (rlang::has_name(res, "year")) res$year else NULL
  dest <- .residue_expand_bridge(
    crop_code = res$item_cbs_code_crop,
    val_num = as.numeric(res$value),
    reg_k = reg_k,
    reg_u = reg_u,
    bridge = bridge,
    year = yr
  )
  dest <- calculate_residue_destinies(
    dest,
    method = method_destiny,
    bedding = bedding,
    bedding_fraction = bedding_fraction
  )
  .collapse_residue_destiny(dest, n_res)
}

# Vectorized bridge expansion onto only the minimal columns
# `calculate_residue_destinies()` consumes.
.residue_expand_bridge <- function(
  crop_code,
  val_num,
  reg_k,
  reg_u,
  bridge,
  year = NULL
) {
  n_res <- length(crop_code)
  b_crop <- as.integer(bridge$item_cbs_code_crop)
  b_prod <- as.character(bridge$item_prod_code)
  b_share <- as.numeric(bridge$category_share)

  if (n_res == 0L) {
    row_id <- integer()
    d_prod <- character()
    d_dm <- double()
    d_rk <- if (!is.null(reg_k)) character() else NULL
    d_ru <- if (!is.null(reg_u)) character() else NULL
    d_yr <- if (!is.null(year)) year[0L] else NULL
  } else if (length(b_crop) == 0L || !anyDuplicated(b_crop)) {
    row_id <- seq_len(n_res)
    b_idx <- match(crop_code, b_crop)
    d_prod <- b_prod[b_idx]
    d_dm <- val_num * b_share[b_idx]
    d_rk <- reg_k
    d_ru <- reg_u
    d_yr <- year
  } else {
    ord_b <- order(b_crop, na.last = TRUE)
    b_crop <- b_crop[ord_b]
    b_prod <- b_prod[ord_b]
    b_share <- b_share[ord_b]
    u_bc <- unique(b_crop)
    start_bc <- match(u_bc, b_crop)
    len_bc <- tabulate(match(b_crop, u_bc), nbins = length(u_bc))

    m <- match(crop_code, u_bc)
    cnt <- rep.int(1L, n_res)
    hit <- !is.na(m)
    cnt[hit] <- len_bc[m[hit]]

    if (all(cnt == 1L)) {
      row_id <- seq_len(n_res)
      b_idx <- start_bc[m]
      d_prod <- b_prod[b_idx]
      d_dm <- val_num * b_share[b_idx]
      d_rk <- reg_k
      d_ru <- reg_u
      d_yr <- year
    } else {
      row_id <- rep.int(seq_len(n_res), cnt)
      b_idx <- start_bc[m[row_id]] + sequence(cnt) - 1L
      d_prod <- b_prod[b_idx]
      d_dm <- val_num[row_id] * b_share[b_idx]
      d_rk <- if (!is.null(reg_k)) reg_k[row_id] else NULL
      d_ru <- if (!is.null(reg_u)) reg_u[row_id] else NULL
      d_yr <- if (!is.null(year)) year[row_id] else NULL
    }
  }

  cols <- list(
    .residue_row = row_id,
    item_prod_code = d_prod,
    residue_dm_t = d_dm
  )
  if (!is.null(d_rk)) {
    cols$region_krausmann <- d_rk
  }
  if (!is.null(d_ru)) {
    cols$region_un_sub <- d_ru
  }
  if (!is.null(d_yr)) {
    cols$year <- d_yr
  }
  tibble::new_tibble(cols, nrow = length(row_id))
}

# Collapse calculate_residue_destinies() back to one row per input residue row.
# Fast-paths unique `.residue_row` entries via `tabulate()` (zero full-vector
# hashing) and aggregates only duplicated multi-category rows (e.g. CBS 2570).
#
# EVERY removed destiny enters `recovered` (feed + bedding + burn). Bedding is
# carved out of burn by calculate_residue_destinies(), so summing all three
# keeps `production = feed + other_uses` closed.
.collapse_residue_destiny <- function(dest, n_res) {
  if (n_res == 0L || nrow(dest) == 0L) {
    return(list(
      recovered = rep(NA_real_, n_res),
      feed_dm_t = rep(NA_real_, n_res),
      method_residue_destiny = rep(NA_character_, n_res),
      method_residue_recovery = rep(NA_character_, n_res)
    ))
  }
  row_id <- dest$.residue_row
  rec <- as.numeric(
    dest$residue_feed_dm_t +
      dest$residue_bedding_dm_t +
      dest$residue_burn_dm_t
  )
  feed <- as.numeric(dest$residue_feed_dm_t)
  md <- as.character(dest$method_residue_destiny)
  mr <- as.character(dest$method_residue_recovery)

  cnt <- tabulate(row_id, nbins = n_res)
  has_dup <- any(cnt > 1L)
  if (!has_dup && length(row_id) == n_res) {
    rec[is.na(rec)] <- 0
    feed[is.na(feed)] <- 0
    if (identical(row_id, seq_len(n_res))) {
      return(list(
        recovered = rec,
        feed_dm_t = feed,
        method_residue_destiny = md,
        method_residue_recovery = mr
      ))
    }
    out_rec <- rep(NA_real_, n_res)
    out_feed <- rep(NA_real_, n_res)
    out_md <- rep(NA_character_, n_res)
    out_mr <- rep(NA_character_, n_res)
    out_rec[row_id] <- rec
    out_feed[row_id] <- feed
    out_md[row_id] <- md
    out_mr[row_id] <- mr
    return(list(
      recovered = out_rec,
      feed_dm_t = out_feed,
      method_residue_destiny = out_md,
      method_residue_recovery = out_mr
    ))
  }

  out_rec <- rep(NA_real_, n_res)
  out_feed <- rep(NA_real_, n_res)
  out_md <- rep(NA_character_, n_res)
  out_mr <- rep(NA_character_, n_res)

  is_dup <- cnt[row_id] > 1L
  u_mask <- !is_dup
  if (any(u_mask)) {
    u_id <- row_id[u_mask]
    rec_u <- rec[u_mask]
    rec_u[is.na(rec_u)] <- 0
    feed_u <- feed[u_mask]
    feed_u[is.na(feed_u)] <- 0
    out_rec[u_id] <- rec_u
    out_feed[u_id] <- feed_u
    out_md[u_id] <- md[u_mask]
    out_mr[u_id] <- mr[u_mask]
  }
  if (has_dup) {
    d_pos <- which(is_dup)
    d_row <- row_id[d_pos]
    dt_dup <- data.table::data.table(
      .residue_row = d_row,
      .rc_rec = rec[d_pos],
      .rc_feed = feed[d_pos]
    )
    agg <- dt_dup[,
      .(
        recovered = sum(.rc_rec, na.rm = TRUE),
        feed_dm_t = sum(.rc_feed, na.rm = TRUE)
      ),
      by = .residue_row
    ]
    d_id <- agg$.residue_row
    first_pos <- d_pos[match(d_id, d_row)]
    out_rec[d_id] <- agg$recovered
    out_feed[d_id] <- agg$feed_dm_t
    out_md[d_id] <- md[first_pos]
    out_mr[d_id] <- mr[first_pos]
  }
  list(
    recovered = out_rec,
    feed_dm_t = out_feed,
    method_residue_destiny = out_md,
    method_residue_recovery = out_mr
  )
}

# CBS crop item -> a representative production item for each Krausmann
# recovery category it covers, WITH the number of production items that
# category covers for this CBS code, so a crop spanning two categories can be
# split by how much of it each really is.
.residue_krausmann_bridge <- function(items = whep::items_prod_full) {
  cat_k <- items$Cat_Krausmann
  keep <- !is.na(cat_k)
  if (!any(keep)) {
    return(tibble::tibble(
      item_cbs_code_crop = integer(),
      item_prod_code = character(),
      category_weight = integer()
    ))
  }
  cbs <- as.integer(items$item_cbs_code[keep])
  prod <- as.character(items$item_prod_code[keep])
  key <- paste(
    ifelse(is.na(cbs), "<NA>", as.character(cbs)),
    as.character(cat_k[keep]),
    sep = "\r"
  )
  u_key <- unique(key)
  first <- data.table::chmatch(u_key, key)
  wt <- tabulate(data.table::chmatch(key, u_key), nbins = length(u_key))
  tibble::tibble(
    item_cbs_code_crop = cbs[first],
    item_prod_code = prod[first],
    category_weight = wt
  )
}

# The two regional vocabularies the destiny split needs per territory:
# region_krausmann for the recovery rate, UN M49 sub-region for the feed-use
# fraction. They are different vocabularies on purpose (see
# .residue_destiny_recovery): region_UN_sub -> region_HANPP is not 1:1.
.residue_destiny_regions <- function() {
  .area_region_attributes(c("region_krausmann", "region_un_sub"))
}

# Attach `region_krausmann` and `region_un_sub` directly from
# `whep::polity_regions` via `chmatch()` when a residue table is keyed on
# `polity_code` (or `reporting_polity_code`).
.attach_polity_residue_regions <- function(df) {
  pol_col <- if (rlang::has_name(df, "polity_code")) {
    "polity_code"
  } else if (rlang::has_name(df, "reporting_polity_code")) {
    "reporting_polity_code"
  } else {
    NULL
  }
  if (is.null(pol_col)) {
    return(df)
  }
  pr <- whep::polity_regions
  idx <- data.table::chmatch(as.character(df[[pol_col]]), pr$polity_code)
  if (!rlang::has_name(df, "region_krausmann")) {
    df$region_krausmann <- pr$region_krausmann[idx]
  }
  if (!rlang::has_name(df, "region_un_sub")) {
    df$region_un_sub <- pr$region_un_sub[idx]
  }
  df
}

# Residue that recovers nothing leaves the balance entirely: all of it stays on
# the field, so no CBS row is written for it. That is the right default --
# inventing a recovery rate would be worse -- but it is mass leaving the CBS,
# so it is said out loud rather than simply not appearing.
#
# THREE DIFFERENT THINGS PRODUCE A ZERO HERE and this warning cannot tell them
# apart, which is why it names none of them: the recovery table really gives
# zero (18 of its 160 rows), the crop reaches no `Cat_Krausmann` category, or
# the row's region label reaches no recovery region (whep#1175).
# `calculate_residue_destinies()` separates the last two from the first, and
# warns about them itself, through `residue_recovery_matched`.
.warn_unrecovered_residue <- function(out) {
  mask <- !is.na(out$recovered) & out$recovered == 0 & out$value > 0
  if (!any(mask, na.rm = TRUE) && !anyNA(mask)) {
    return(invisible(NULL))
  }
  gone <- out[mask, ]
  items <- sort(unique(gone$item_cbs_code_crop))
  cli::cli_warn(c(
    "{nrow(gone)} crop-residue row{?s} recover nothing, so they carry no CBS
     production: {round(sum(gone$value, na.rm = TRUE) / 1e6)} Mt over
     {length(items)} crop item{?s}.",
    i = "Their recovery rate is zero -- given as zero, or missing and read as
         zero -- so the whole residue is left on the field and reaches the soil
         rather than the balance. {.field residue_recovery_matched} says
         which."
  ))
  invisible(NULL)
}

.read_crop_residues <- function(years = NULL, residues = NULL) {
  items_prod <- whep::items_prod_full

  if (is.null(residues)) {
    residues <- get_primary_residues()
  }
  res <- residues |>
    .filter_years(years) |>
    .residue_cbs_elements()

  legacy_geo <- .cbs_has_legacy_geo(res)
  legacy_col <- .cbs_legacy_geo_col()
  res <- .ensure_polity_key(res)

  # Map back to item_cbs names for CBS integration
  res <- add_item_cbs_name(res, code_column = "item_cbs_code_residue") |>
    dplyr::rename(item_cbs = item_cbs_name)

  dt <- data.table::as.data.table(res)
  dt <- dt[!is.na(item_cbs)]

  items_bridge <- data.table::as.data.table(items_prod)[,
    .(item_cbs, item_cbs_code)
  ]
  items_bridge <- unique(items_bridge, by = c("item_cbs", "item_cbs_code"))
  dt <- merge(dt, items_bridge, by = "item_cbs", all.x = TRUE, sort = FALSE)

  # Say what is dropped when legacy rows reach no polity.
  if (legacy_geo) {
    .warn_unmapped_codes(dt, "polity_code", legacy_col, "crop residues")
  }
  dt <- dt[!is.na(polity_code)]

  out <- dt[,
    .(value = sum(value, na.rm = TRUE)),
    by = c("year", "polity_code", "item_cbs", "item_cbs_code", "element")
  ]
  out <- add_polity_name(out, polity_col = "polity_code", name_col = "area")
  data.table::setDT(out)
  cw <- whep::polity_area_crosswalk
  geom_idx <- match(
    as.character(out[["polity_code"]]),
    as.character(cw[["polity_code"]])
  )
  data.table::set(
    out,
    j = "reporting_polity_code",
    value = as.character(out[["polity_code"]])
  )
  data.table::set(
    out,
    j = "reporting_polity_name",
    value = as.character(out[["area"]])
  )
  data.table::set(
    out,
    j = "reporting_polity_has_geometry",
    value = as.logical(cw[["has_geometry"]][geom_idx])
  )
  if (legacy_geo) {
    out <- .cbs_carry_legacy_geo(out, dt)
    data.table::set(
      out,
      j = "polity_area_code",
      value = as.integer(out[[legacy_col]])
    )
    data.table::setcolorder(out, c("year", legacy_col, "area"))
  } else {
    data.table::setcolorder(out, c("year", "polity_code", "area"))
  }
  out
}

# Verify cached CB extracts from a production build still carry the current
# account ledger and stock-sign convention before reusing them.
.cbs_reuse_extracts <- function(extracts) {
  sources <- c("fbs_new", "fbs_old", "cbs_crops", "cbs_animals")
  !is.null(extracts) &&
    all(rlang::has_name(extracts, sources)) &&
    purrr::every(extracts[sources], \(data) {
      !is.null(attr(data, "source_accounts")) &&
        identical(attr(data, "stock_convention"), "addition_positive")
    })
}

# -- The pre-1961 crop-residue back-cast (whep#1508) ---------------------------
#
# The `crop_residues` pin starts in 1961, so before it the balance had residue
# USES and no residue PRODUCTION. The generic back-cast grew Straw, Other crop
# residues and Firewood `feed` and `other_uses` along population and
# agricultural land, nothing grew their production, and the balance closed
# through `stock_variation`: measured on a real 1955-1965 build, 2.68 Gt of
# residue in 1955 and 2.91 Gt in 1960 booked as a draw on stocks that never
# existed.
#
# The crop the residue comes from is produced before 1961, so the residue is
# grown back along it, per area, crop and residue item, and then split into
# recovered production, feed and other uses by `.residue_cbs_elements()`, the
# same split every 1961+ row gets. Production therefore equals feed plus other
# uses in every back-cast year, as it does after 1961.
#
# What it grows along is the choice of `build_commodity_balances()`'s
# `residue_backcast`, which documents what each moves:
#
# - `"own_method"` grows each row along the basis its first-year value was
#   built on. Cereal residue, and since whep#1561 the residue of every
#   non-cereal IPCC Table 11.2 gives a line for, is recomputed with
#   `calculate_crop_residues()` from production and harvested area
#   (`.residue_ratio_corrected()`), so it grows along that estimator applied
#   to the earlier year's crops, yield response included. Every other row is
#   the predecessor's product-times-ratio model or a per-product anchor, so
#   it grows along crop production; an oil
#   palm row anchored per hectare grows along harvested area. The pin's
#   harvest-index change factor is not shipped (`get_primary_residues()`), so
#   for those rows it is held at its 1961 value -- assumed, unverified: older
#   varieties had lower harvest indices, which would put more residue on each
#   tonne of crop.
# - `"production_ratio"` grows every row along its crop's production.
# - `"area_rate"` grows every row along its crop's harvested area.
.cbs_residue_backcast_choices <- function() {
  c("own_method", "production_ratio", "area_rate")
}

# The back-cast residue as CBS rows on the reporting bucket, with the source
# label that marks them as WHEP's estimate rather than a reported figure.
.cbs_residue_backcast <- function(
  residues,
  primary_all,
  years,
  method = .cbs_residue_backcast_choices(),
  aggregate_proxy = .cbs_aggregate_proxy_choices()
) {
  method <- rlang::arg_match(method, .cbs_residue_backcast_choices())
  legacy_geo <- .cbs_has_legacy_geo(residues)
  legacy_col <- .cbs_legacy_geo_col()
  rows <- .backcast_crop_residues(
    residues,
    primary_all,
    years,
    method = method,
    aggregate_proxy = aggregate_proxy
  )
  if (nrow(rows) == 0L) {
    if (legacy_geo) {
      return(.empty_historical_cbs())
    }
    return(tibble::tibble(
      year = integer(),
      area = character(),
      polity_code = character(),
      item_cbs = character(),
      item_cbs_code = integer(),
      element = character(),
      source = character(),
      value = double()
    ))
  }
  read_rows <- .read_crop_residues(residues = rows) |>
    tibble::as_tibble()
  key_col <- if (legacy_geo) legacy_col else "polity_code"
  out <- read_rows |>
    dplyr::mutate(
      year = as.integer(.data$year),
      item_cbs_code = as.integer(.data$item_cbs_code),
      source = .residue_backcast_source(method)
    ) |>
    dplyr::select(
      "year",
      "area",
      dplyr::all_of(key_col),
      "item_cbs",
      "item_cbs_code",
      "element",
      "source",
      "value"
    )
  if (legacy_geo) {
    out[[legacy_col]] <- as.integer(out[[legacy_col]])
  } else {
    out$polity_code <- as.character(out$polity_code)
  }
  attr(out, "residue_feed_kgdm") <- .residue_feed_kgdm(rows)
  out
}

# Pre-1962 back-cast values outrank every other source in
# `.cbs_source_rank()` because the label starts with `"historical_"`.
.residue_backcast_source <- function(method) {
  paste0("historical_residue_", method)
}

# Gross residue rows (the `get_primary_residues()` schema) for every year of
# `years` before the first year `residues` reports. Each (polity, crop, residue
# item) keeps the ratio of its residue to its basis in that first year, spent
# on the basis of the earlier year. A year in which production reports no such
# crop gets no residue: there is nothing for it to be the residue of.
.backcast_crop_residues <- function(
  residues,
  primary_all,
  years,
  method = .cbs_residue_backcast_choices(),
  aggregate_proxy = .cbs_aggregate_proxy_choices()
) {
  method <- rlang::arg_match(method, .cbs_residue_backcast_choices())
  residues <- tibble::as_tibble(residues)
  legacy_geo <- .cbs_has_legacy_geo(residues)
  legacy_col <- .cbs_legacy_geo_col()
  if (nrow(residues) == 0L) {
    return(.empty_residue_backcast(legacy_geo = legacy_geo))
  }
  anchor_year <- min(residues$year)
  target <- as.integer(years[years < anchor_year])
  if (length(target) == 0L) {
    return(.empty_residue_backcast(legacy_geo = legacy_geo))
  }
  first <- .residue_backcast_rows(residues, anchor_year, method)
  proxy <- .residue_backcast_proxy(
    primary_all,
    c(target, anchor_year),
    dplyr::distinct(first, .data$basis, .data$item_cbs_code_crop),
    aggregate_proxy
  )
  anchor <- .residue_backcast_anchor(first, proxy)
  .report_residue_backcast(anchor)
  keys <- c("year", "proxy_polity_code", "item_cbs_code_crop", "basis")
  anchor |>
    dplyr::filter(.data$proxy > 0) |>
    dplyr::mutate(
      per_proxy = .data$value / .data$proxy,
      dm_per_proxy = .data$value_dm / .data$proxy
    ) |>
    dplyr::select(
      "polity_code",
      dplyr::any_of(legacy_col),
      "proxy_polity_code",
      "item_cbs_code_crop",
      "item_cbs_code_residue",
      "basis",
      "method_residue",
      "per_proxy",
      "dm_per_proxy"
    ) |>
    tidyr::expand_grid(year = target) |>
    dplyr::inner_join(proxy, by = keys) |>
    dplyr::mutate(
      value = .data$per_proxy * .data$proxy,
      value_dm = .data$dm_per_proxy * .data$proxy
    ) |>
    dplyr::select(
      "year",
      dplyr::any_of(legacy_col),
      "polity_code",
      "item_cbs_code_crop",
      "item_cbs_code_residue",
      "value",
      "value_dm",
      "method_residue"
    ) |>
    dplyr::filter(.data$value > 0)
}

.empty_residue_backcast <- function(legacy_geo = TRUE) {
  base <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    item_cbs_code_crop = integer(),
    item_cbs_code_residue = integer(),
    value = double(),
    value_dm = double(),
    method_residue = character()
  )
  if (legacy_geo) {
    base <- tibble::add_column(base, area_code = integer(), .after = "year")
  }
  base
}

.row_member_polities <- function() {
  cw <- whep::polity_area_crosswalk
  row_code <- .rest_of_world_polity_code()
  in_bucket <- !is.na(cw$fabio_code) &
    cw$fabio_code == 999L &
    !is.na(cw$polity_code) &
    cw$polity_code != row_code
  unique(as.character(cw$polity_code[in_bucket]))
}

# The first-year residue rows, each stamped with the basis it grows along.
.residue_backcast_rows <- function(residues, anchor_year, method) {
  legacy_col <- .cbs_legacy_geo_col()
  res <- residues |>
    dplyr::filter(.data$year == anchor_year) |>
    .ensure_polity_key() |>
    dplyr::filter(!is.na(.data$polity_code))
  fallback_polity <- if (rlang::has_name(res, "polity_area_code")) {
    fb_tbl <- tibble::tibble(
      year = as.integer(res$year),
      polity_area_code = as.integer(res$polity_area_code)
    )
    .ensure_polity_key(
      fb_tbl,
      year_col = "year",
      polity_col = "fallback_polity_code",
      area_col = "polity_area_code"
    )$fallback_polity_code
  } else {
    as.character(res$polity_code)
  }
  out <- res |>
    dplyr::mutate(
      year = as.integer(.data$year),
      polity_code = as.character(.data$polity_code),
      fallback_polity_code = as.character(fallback_polity),
      item_cbs_code_crop = as.integer(.data$item_cbs_code_crop),
      item_cbs_code_residue = as.integer(.data$item_cbs_code_residue),
      basis = .residue_backcast_basis(.data$method_residue, method)
    )
  if (rlang::has_name(out, legacy_col)) {
    out[[legacy_col]] <- as.integer(out[[legacy_col]])
  }
  dplyr::select(
    out,
    "year",
    "polity_code",
    "fallback_polity_code",
    dplyr::any_of(legacy_col),
    "item_cbs_code_crop",
    "item_cbs_code_residue",
    "value",
    "value_dm",
    "method_residue",
    "basis"
  )
}

# What a residue row grows along: `"production"`, `"area"`, or the name of the
# `calculate_crop_residues()` method its first-year value was computed with.
.residue_backcast_basis <- function(method_residue, method) {
  if (method == "production_ratio") {
    return(rep("production", length(method_residue)))
  }
  if (method == "area_rate") {
    return(rep("area", length(method_residue)))
  }
  estimators <- rlang::fn_fmls(calculate_crop_residues)$method |> eval()
  dplyr::case_when(
    method_residue %in% estimators ~ method_residue,
    method_residue == "malaysia_nbs_per_hectare" ~ "area",
    .default = "production"
  )
}

# The first-year rows with the value of their basis in that year, in the
# territory each is read against.
#
# The territory is the residue row's own `polity_code`, with two exceptions the
# production build may not carry directly. Rest of World (`ROW-1850-2025`) is
# the summed members `.residue_backcast_proxy()` appends under
# `aggregate_proxy = "member_sum"`, as in `.fill_with_proxies()` (whep#724).
# And a polity production does not report at all is read through its fallback
# polity (e.g., legacy pin Sudan 276 resolving through former Sudan 206).
.residue_backcast_anchor <- function(first, proxy) {
  carried <- c(
    unique(proxy$proxy_polity_code),
    .rest_of_world_polity_code()
  )
  first |>
    dplyr::mutate(
      proxy_polity_code = dplyr::if_else(
        .data$polity_code %in% carried,
        .data$polity_code,
        .data$fallback_polity_code
      )
    ) |>
    dplyr::left_join(
      proxy,
      by = c("year", "proxy_polity_code", "item_cbs_code_crop", "basis")
    )
}

# Each basis per year, polity and CBS crop item, for the crops that need it.
.residue_backcast_proxy <- function(
  primary_all,
  years,
  needs,
  aggregate_proxy = .cbs_aggregate_proxy_choices()
) {
  aggregate_proxy <- rlang::arg_match(
    aggregate_proxy,
    .cbs_aggregate_proxy_choices()
  )
  crops <- .residue_backcast_crops(primary_all, years)
  proxy <- needs |>
    dplyr::summarise(
      crop_codes = list(.data$item_cbs_code_crop),
      .by = "basis"
    ) |>
    purrr::pmap(\(basis, crop_codes) {
      .residue_basis_values(
        dplyr::filter(crops, .data$item_cbs_code_crop %in% crop_codes),
        basis
      )
    }) |>
    dplyr::bind_rows(.residue_basis_values(crops[0, ], "production"))
  if (aggregate_proxy == "member_sum") {
    members <- .row_member_polities()
    proxy <- dplyr::bind_rows(
      proxy,
      proxy |>
        dplyr::filter(.data$polity_code %in% members) |>
        dplyr::mutate(polity_code = .rest_of_world_polity_code())
    )
  }
  dt <- data.table::as.data.table(proxy)
  dt[, proxy := as.numeric(proxy)]
  dt <- dt[,
    .(proxy = sum(proxy, na.rm = TRUE)),
    by = c("year", "polity_code", "item_cbs_code_crop", "basis")
  ]
  data.table::setnames(dt, "polity_code", "proxy_polity_code")
  tibble::as_tibble(dt)
}

# Crop production (t) and harvested area (ha) per year, polity and production
# item, with the CBS crop item each maps to.
.residue_backcast_crops <- function(primary_all, years) {
  keyed <- .ensure_polity_key(primary_all)
  dt <- data.table::as.data.table(keyed)[
    unit %in%
      c("tonnes", "ha") &
      year %in% years &
      !is.na(item_cbs_code) &
      !is.na(value) &
      !is.na(polity_code)
  ]
  dt <- dt[,
    .(value = sum(value)),
    by = .(
      year = as.integer(year),
      polity_code = as.character(polity_code),
      item_cbs_code_crop = as.integer(item_cbs_code),
      item_prod_code = as.character(item_prod_code),
      unit
    )
  ]
  data.table::dcast(
    dt,
    year + polity_code + item_cbs_code_crop + item_prod_code ~ unit,
    value.var = "value",
    fill = NA_real_
  ) |>
    tibble::as_tibble() |>
    ensure_columns(tibble::tibble(tonnes = double(), ha = double())) |>
    dplyr::rename(production_t = "tonnes", area_ha = "ha")
}

# One basis's values per production item. An estimator basis needs both a
# production and a harvested area, as it does in `.residue_cereal_production()`.
.residue_basis_values <- function(crops, basis) {
  use_polity <- rlang::has_name(crops, "polity_code") &&
    (nrow(crops) == 0L || !anyNA(crops$polity_code))
  geo_col <- if (use_polity) "polity_code" else .cbs_legacy_geo_col()
  keys <- c("year", geo_col, "item_cbs_code_crop")
  if (basis %in% c("production", "area")) {
    col <- if (basis == "production") "production_t" else "area_ha"
    return(
      crops |>
        dplyr::select(dplyr::all_of(keys), proxy = dplyr::all_of(col)) |>
        dplyr::mutate(basis = basis)
    )
  }
  filtered <- crops |>
    dplyr::filter(.data$production_t > 0, .data$area_ha > 0)
  with_region <- if (use_polity) {
    pr <- whep::polity_regions
    idx <- match(as.character(filtered$polity_code), pr$polity_code)
    dplyr::mutate(filtered, region_hanpp = pr$region_hanpp[idx])
  } else {
    dplyr::left_join(
      filtered,
      dplyr::select(
        .residue_area_regions(),
        dplyr::all_of(.cbs_legacy_geo_col()),
        "region_hanpp"
      ),
      by = "area_code"
    )
  }
  with_region |>
    calculate_crop_residues(method = basis) |>
    dplyr::select(dplyr::all_of(keys), proxy = "residue_dm_t") |>
    dplyr::mutate(basis = basis)
}

# Say how much first-year residue could not be grown back, because production
# reports no crop for it to grow along in that year. It is left out of every
# earlier year rather than given a residue with nothing behind it.
.report_residue_backcast <- function(anchor) {
  lost <- anchor[is.na(anchor$proxy) | anchor$proxy <= 0, ]
  if (nrow(lost) == 0L) {
    return(invisible(NULL))
  }
  n_rows <- nrow(lost)
  tonnes <- .cbs_tonnes(sum(lost$value))
  share <- round(100 * sum(lost$value) / sum(anchor$value), 2)
  first_year <- min(anchor$year)
  areas <- sort(unique(lost$polity_code))
  cli::cli_inform(
    c(
      "i" = "{n_rows} first-year crop-residue row{?s} find{?s/} no crop
        production or area to grow back along, so
        {cli::qty(n_rows)}{?it is/they are} not back-cast before
        {first_year}: {tonnes}, {share}% of that year's residue.",
      " " = "Areas: {.val {areas}}."
    ),
    class = "whep_residue_backcast"
  )
  invisible(NULL)
}

.read_land_areas_wide <- function(
  years = NULL,
  geographic_key = c("area_code", "polity_code")
) {
  geographic_key <- rlang::arg_match(geographic_key)
  legacy_col <- .cbs_legacy_geo_col()
  land_areas <- .read_land_areas(years = years)
  varnames_cropland <- c(
    "c3ann",
    "c3per",
    "c4ann",
    "c4per",
    "c3nfx"
  )
  varnames_pasture <- c("pastr", "range")

  keyed <- .proxy_bucket_key(land_areas, iso3_col = "iso3c")
  row_mask <- is.na(keyed[["polity_code"]]) &
    keyed[[legacy_col]] == .rest_of_world_code()
  if (any(row_mask)) {
    data.table::set(
      keyed,
      i = which(row_mask),
      j = "polity_code",
      value = .rest_of_world_polity_code()
    )
  }

  land_wide <- keyed |>
    dplyr::mutate(
      land_use = dplyr::if_else(
        Land_Use %in% varnames_cropland,
        "Cropland",
        dplyr::if_else(Land_Use %in% varnames_pasture, "Pasture", "Other")
      )
    ) |>
    dplyr::filter(land_use != "Other", !is.na(.data$polity_code)) |>
    dplyr::summarise(
      area_mha = sum(Area_Mha, na.rm = TRUE),
      .by = c(year, polity_code, land_use)
    ) |>
    tidyr::pivot_wider(
      names_from = land_use,
      values_from = area_mha
    )

  if (!"Cropland" %in% names(land_wide)) {
    land_wide$Cropland <- 0
  }
  if (!"Pasture" %in% names(land_wide)) {
    land_wide$Pasture <- 0
  }
  land_wide <- land_wide |>
    dplyr::mutate(agriland = .data$Cropland + .data$Pasture)
  if (identical(geographic_key, legacy_col)) {
    land_wide <- .cbs_carry_legacy_geo(land_wide, keyed) |>
      dplyr::select(-"polity_code") |>
      dplyr::relocate("year", dplyr::all_of(legacy_col))
  }
  land_wide
}
