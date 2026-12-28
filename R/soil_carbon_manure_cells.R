# Cropland manure carbon placed on the cells where the livestock are
# (whep#1307).
#
# Under `method_manure_placement = "livestock"` the manure carbon of
# build_soil_carbon_inputs() follows the herds, the way the gridded nitrogen
# balance's manure does since whep#1300 (R/n_balance_grid_manure.R): the feed
# intake is the local grain (.run_redistribute_local(), national demand spread
# to cells by gridded head shares on the carbon path's own cell support), and
# the manure engine runs at "subnational", so each cell's collected manure is
# allocated over that cell's crops under the fixed 170 kg N/ha ceiling and
# what a cell cannot hold is trucked to neighbouring cells with room, the
# rest over-applied on the cell itself (.sci_place_cell_manure()). The
# engine's crop layer is the very cell-crop area this file divides carbon by,
# that year's crop weights renormalised to the FAOSTAT harvested area, so the
# cap binds on the hectares the density is formed over.
#
# `"crop_area"` keeps the national grain: the polity's manure is allocated to
# its crops by harvested area and each polity-crop is fanned out to cells by
# crop area, like residue and roots. Livestock location never enters it.

# The cell-grain inputs of the livestock placement, resolved once per build.
# A supplied `data$manure` must already be keyed on cells: a national stream
# carries no location to follow, and gridding it by crop area under this name
# would be the silent fallback the method argument exists to prevent.
.sci_cell_manure_inputs <- function(data, years) {
  if (!is.null(data$manure)) {
    return(list(manure = .sci_check_cell_manure(data$manure)))
  }
  list(intake_ctx = .sci_cell_intake_context(years))
}

.sci_check_cell_manure <- function(manure) {
  if (
    is.data.frame(manure) &&
      !rlang::has_name(manure, "territory") &&
      (.has_populated_polity_key(manure, "polity_code") ||
        .has_populated_polity_key(manure, "reporting_polity_code"))
  ) {
    resolved <- .ensure_polity_key(manure)
    manure$territory <- as.character(resolved$polity_code)
  }
  .check_columns(manure, c("year", "territory", "sub_territory"), "manure")
  if (anyNA(manure$sub_territory)) {
    cli::cli_abort(
      c(
        "{.code data$manure} has national rows ({.field sub_territory} is
         {.val {NA}}), which cannot be placed where the livestock are.",
        i = "Supply the {.code applied} stream of
             {.fun build_livestock_nutrient_flows} run at
             {.val subnational}, or pass
             {.code method_manure_placement = 'crop_area'}."
      ),
      class = "whep_sci_manure_grain_mismatch"
    )
  }
  manure
}

# The production and commodity balances the local feed engine reads, sliced
# to the requested years and normalised once for every year of the build.
.sci_cell_intake_context <- function(years) {
  .local_run_context(
    "ipcc",
    "historical",
    production = get_primary_production(years = years),
    cbs = get_wide_cbs(years = years)
  )
}

# One year's realised feed intake at the local grain, its heads and grass
# ceiling placed on `country_grid` (the carbon path's own cell support), with
# the settings the nitrogen balance uses (.n_livestock_intake()).
.sci_cell_intake <- function(yr, ctx, country_grid) {
  .local_year_engine(yr, ctx, country_grid)$result
}

# One year's cropland manure on cells, as gridded component rows, plus what
# could not be placed. NULL under "crop_area", whose manure is already among
# the polity-crop components.
.sci_year_cell_manure <- function(yr, d, weights) {
  if (d$manure_placement != "livestock") {
    return(NULL)
  }
  cell_area <- .sci_manure_cell_area(weights, yr, d$harvested_area)
  applied <- if (is.null(d$cell_manure$manure)) {
    .sci_cell_applied(yr, d, cell_area)
  } else {
    m <- d$cell_manure$manure
    keep <- !is.na(m$year) & as.integer(m$year) == as.integer(yr)
    whep_carry_access(m[keep, , drop = FALSE], m)
  }
  .sci_place_cell_manure(applied, cell_area)
}

# The year's cell-crop area: the crop weights renormalised to the FAOSTAT
# national harvested area exactly as .sci_join_weights() does, so the manure
# lands on the hectares the residue and root carbon of that cell-crop are
# divided by. With a national area supplied, a crop without one is left out,
# as it carries no other carbon (the NPP chain needs harvested area too) and
# the nitrogen layer leaves it out as well (.n_manure_crop_layer()).
.sci_manure_cell_area <- function(weights, yr, harvested_area) {
  w_in <- weights
  ha_in <- harvested_area
  yr_int <- as.integer(yr)
  fast_dt <- data.table::is.data.table(weights) &&
    rlang::has_name(weights, "polity_code") &&
    !rlang::has_name(weights, "area_code") &&
    !rlang::has_name(weights, "reporting_polity_code") &&
    !rlang::has_name(weights, "year") &&
    is.character(weights$item_prod_code)
  if (fast_dt) {
    if (nrow(weights) > 0L) {
      .validate_polity_key_vec(unique(weights$polity_code), "polity_code")
    }
    w_dt <- weights
  } else {
    if (data.table::is.data.table(weights)) {
      weights <- data.table::copy(weights)
    }
    w_cols <- as.list(weights)
    attr(w_cols, ".internal.selfref") <- NULL
    w_cols$year <- rep(yr_int, nrow(weights))
    w_dt <- .sci_fast_polity_only(data.table::setDT(w_cols))
    if (!is.character(w_dt$item_prod_code)) {
      data.table::set(
        w_dt,
        j = "item_prod_code",
        value = as.character(w_dt$item_prod_code)
      )
    }
  }
  faostat <- .sci_manure_faostat_area(harvested_area, yr = yr_int)
  if (!is.null(faostat)) {
    join_keys <- if (fast_dt) {
      c("polity_code", "item_prod_code")
    } else {
      c("polity_code", "item_prod_code", "year")
    }
    if (nrow(faostat) == 0L) {
      lst <- list(
        lon = numeric(0L),
        lat = numeric(0L),
        polity_code = character(0L),
        item_prod_code = character(0L),
        year = integer(0L),
        crop_area_ha = numeric(0L)
      )
      return(whep_carry_access(tibble::new_tibble(lst, nrow = 0L), w_in, ha_in))
    }
    f_dt <- data.table::setDT(as.list(faostat))
    .sci_check_unique_keys(
      f_dt,
      c("polity_code", "item_prod_code", "year"),
      "harvested_area"
    )
    res_dt <- w_dt[
      f_dt,
      on = join_keys,
      nomatch = NULL,
      allow.cartesian = TRUE
    ]
    data.table::set(
      res_dt,
      j = "crop_area_ha",
      value = as.numeric(res_dt$area_weight) *
        as.numeric(res_dt$faostat_area_ha)
    )
    lst <- list(
      lon = res_dt$lon,
      lat = res_dt$lat,
      polity_code = res_dt$polity_code,
      item_prod_code = res_dt$item_prod_code,
      year = res_dt$year,
      crop_area_ha = res_dt$crop_area_ha
    )
    return(whep_carry_access(
      tibble::new_tibble(lst, nrow = nrow(res_dt)),
      w_in,
      ha_in
    ))
  }
  lst <- list(
    lon = w_dt$lon,
    lat = w_dt$lat,
    polity_code = w_dt$polity_code,
    item_prod_code = w_dt$item_prod_code,
    year = if (fast_dt) rep(yr_int, nrow(w_dt)) else w_dt$year,
    crop_area_ha = w_dt$crop_area_ha
  )
  whep_carry_access(
    tibble::new_tibble(lst, nrow = nrow(w_dt)),
    w_in,
    ha_in
  )
}

.sci_fast_polity_only <- function(dt, allow_static = FALSE) {
  if (
    rlang::has_name(dt, "polity_code") &&
      !rlang::has_name(dt, "area_code") &&
      !rlang::has_name(dt, "reporting_polity_code")
  ) {
    vals <- dt$polity_code
    if (length(vals) > 0L) {
      .validate_polity_key_vec(unique(vals), "polity_code")
    }
    return(dt)
  }
  pol <- .cb_to_polity_only(dt, allow_static = allow_static)
  pol_cols <- as.list(pol)
  attr(pol_cols, ".internal.selfref") <- NULL
  data.table::setDT(pol_cols)
}

.sci_manure_faostat_area <- function(harvested_area, yr = NULL) {
  .crop_alloc_table_years(harvested_area)
  if (is.null(harvested_area) || nrow(harvested_area) == 0L) {
    return(NULL)
  }
  if (!is.null(yr)) {
    yr_match <- as.integer(harvested_area$year) == as.integer(yr)
    if (!all(yr_match)) {
      harvested_area <- harvested_area[yr_match, , drop = FALSE]
    }
    if (nrow(harvested_area) == 0L) {
      return(tibble::tibble(
        polity_code = character(0L),
        item_prod_code = character(0L),
        year = integer(0L),
        faostat_area_ha = numeric(0L)
      ))
    }
  }
  harvested_area <- .ensure_polity_key(harvested_area)
  area <- as.numeric(harvested_area$faostat_area_ha)
  keep <- is.finite(area) & area > 0
  tibble::new_tibble(
    list(
      polity_code = as.character(harvested_area$polity_code[keep]),
      item_prod_code = as.character(harvested_area$item_prod_code[keep]),
      year = as.integer(harvested_area$year[keep]),
      faostat_area_ha = area[keep]
    ),
    nrow = sum(keep)
  )
}

# The manure engine on one year's cell intake, with the fixed 170 kg N/ha
# ceiling (EU Nitrates Directive 91/676/EEC) at "subnational". Un-transportable
# surplus fills remaining cropland room within the same polity before spilling
# proportionally by cropland area (`disposal_method = "polity_room"`), preventing
# trace-cropland cells from receiving unphysical manure densities while
# conserving 100% of polity manure mass.
.sci_cell_applied <- function(yr, d, cell_area) {
  intake <- .sci_cell_intake(yr, d$cell_manure$intake_ctx, d$country_grid)
  if (rlang::has_name(intake, "territory")) {
    intake$territory <- .nb_territory_to_polity(
      intake$territory,
      intake$year
    )
  }
  crops <- tibble::tibble(
    year = cell_area$year,
    territory = as.character(cell_area$polity_code),
    sub_territory = .cell_id(cell_area$lon, cell_area$lat),
    crop = cell_area$item_prod_code,
    manure_n_receptivity = cell_area$crop_area_ha,
    crop_area_ha = cell_area$crop_area_ha
  )
  build_livestock_nutrient_flows(
    intake,
    resolution = "subnational",
    methods = list(
      allocation = list(
        cap_method = "fixed_ceiling",
        disposal_method = "polity_room"
      )
    ),
    gridded = list(crops = crops)
  )$applied
}

.sci_place_cell_manure <- function(applied, cell_area) {
  applied_in <- applied
  ca_in <- cell_area
  if (data.table::is.data.table(cell_area)) {
    cell_area <- data.table::copy(cell_area)
  }
  ca_cols <- as.list(cell_area)
  attr(ca_cols, ".internal.selfref") <- NULL
  ca_dt <- .sci_fast_polity_only(
    data.table::setDT(ca_cols),
    allow_static = TRUE
  )
  if (!is.character(ca_dt$item_prod_code)) {
    data.table::set(
      ca_dt,
      j = "item_prod_code",
      value = as.character(ca_dt$item_prod_code)
    )
  }
  keys <- c("lon", "lat", "polity_code", "item_prod_code", "year")
  idx_cols <- c("polity_code", "year", "lon", "lat", "item_prod_code")
  .sci_index_check_unique(ca_dt, idx_cols, "cell_area")
  ca_area <- as.numeric(ca_dt[["crop_area_ha"]])
  ca_pos <- is.finite(ca_area) & ca_area > 0
  if (!all(ca_pos)) {
    ca_dt <- ca_dt[ca_pos]
    data.table::setindexv(ca_dt, idx_cols)
  }
  data.table::set(ca_dt, j = ".sci_hit", value = rep(1L, nrow(ca_dt)))

  rows <- .sci_cell_manure_rows(applied)
  k_dt <- data.table::setDT(as.list(rows$kept))

  m_dt <- ca_dt[k_dt, on = idx_cols, nomatch = NA, allow.cartesian = TRUE]
  hit <- !is.na(m_dt[[".sci_hit"]])
  direct_dt <- m_dt[hit]
  miss_dt <- m_dt[!hit, c(keys, "c_mass_mg", "n_mass_mg"), with = FALSE]
  in_cell <- .sci_spread_manure(
    miss_dt,
    ca_dt,
    c("lon", "lat", "polity_code", "year"),
    on_cols = c("polity_code", "year", "lon", "lat")
  )
  in_polity <- .sci_spread_manure(
    in_cell$unplaced,
    ca_dt,
    c("polity_code", "year"),
    on_cols = c("polity_code", "year")
  )
  reallocated_dt <- if (
    nrow(in_cell$unplaced) > 0L && nrow(in_polity$unplaced) > 0L
  ) {
    in_cell$unplaced[
      !in_polity$unplaced[, c("polity_code", "year"), with = FALSE],
      on = c("polity_code", "year")
    ]
  } else {
    in_cell$unplaced
  }
  out_cols <- c(keys, "c_mass_mg", "n_mass_mg", "crop_area_ha")
  all_dt <- data.table::rbindlist(
    list(
      direct_dt[, out_cols, with = FALSE],
      in_cell$rows[, out_cols, with = FALSE],
      in_polity$rows[, out_cols, with = FALSE]
    ),
    use.names = TRUE
  )
  data.table::set(
    all_dt,
    j = "input_type",
    value = rep("manure", nrow(all_dt))
  )
  data.table::setcolorder(
    all_dt,
    c(keys, "input_type", "c_mass_mg", "n_mass_mg", "crop_area_ha")
  )
  list(
    rows = whep_carry_access(.ma_dt_to_tibble(all_dt), applied_in, ca_in),
    over_cap = whep_carry_access(rows$over_cap, applied_in, ca_in),
    reallocated = whep_carry_access(
      .ma_dt_to_tibble(reallocated_dt),
      applied_in,
      ca_in
    ),
    dropped = whep_carry_access(
      .ma_dt_to_tibble(in_polity$unplaced),
      applied_in,
      ca_in
    )
  )
}

.sci_index_check_unique <- function(dt, keys, arg_name) {
  data.table::setindexv(dt, keys)
  if (nrow(dt) <= 1L) {
    return(invisible(dt))
  }
  idx_nm <- paste0("__", paste(keys, collapse = "__"))
  ord <- attr(attr(dt, "index"), idx_nm, exact = TRUE)
  mg <- if (!is.null(ord)) attr(ord, "maxgrpn") else NULL
  if (!is.null(mg)) {
    if (mg > 1L) {
      cli::cli_abort(
        "Duplicate {.field {keys}} keys found in {.arg {arg_name}}.",
        class = "whep_sci_duplicate_keys"
      )
    }
    return(invisible(dt))
  }
  .sci_check_unique_keys(dt, keys, arg_name)
}

.sci_check_unique_keys <- function(dt, keys, arg_name) {
  if (nrow(dt) > 1L && anyDuplicated(dt, by = keys) > 0L) {
    cli::cli_abort(
      "Duplicate {.field {keys}} keys found in {.arg {arg_name}}.",
      class = "whep_sci_duplicate_keys"
    )
  }
  invisible(dt)
}

.sci_cell_manure_rows <- function(applied) {
  applied_in <- applied
  if (data.table::is.data.table(applied)) {
    applied <- data.table::copy(applied)
  }
  lu <- applied$land_use
  crop_idx <- which(!is.na(lu) & lu == "Cropland")
  if (length(crop_idx) == 0L) {
    empty_oc <- as.list(applied[0L, , drop = FALSE])
    attr(empty_oc, ".internal.selfref") <- NULL
    if (!rlang::has_name(empty_oc, "applied_n")) {
      empty_oc$applied_n <- numeric(0L)
    }
    if (!rlang::has_name(empty_oc, "over_cap")) {
      empty_oc$over_cap <- logical(0L)
    }
    return(list(
      kept = whep_carry_access(
        tibble::tibble(
          lon = numeric(),
          lat = numeric(),
          polity_code = character(),
          item_prod_code = character(),
          year = integer(),
          c_mass_mg = numeric(),
          n_mass_mg = numeric()
        ),
        applied_in
      ),
      over_cap = whep_carry_access(
        tibble::new_tibble(empty_oc, nrow = 0L),
        applied_in
      )
    ))
  }

  n_crop <- length(crop_idx)
  cell <- .parse_cell_id(applied$sub_territory[crop_idx])
  lon_v <- round(cell$lon, 2)
  lat_v <- round(cell$lat, 2)
  yr_v <- as.integer(applied$year[crop_idx])
  if (rlang::has_name(applied, "territory")) {
    terr_chr <- as.character(applied$territory[crop_idx])
    pol_val <- .sci_resolve_terr_polity(terr_chr, yr_v)
  } else {
    pol_src <- .ensure_polity_key(applied[crop_idx, , drop = FALSE])$polity_code
    pol_val <- .sci_resolve_terr_polity(as.character(pol_src), yr_v)
  }

  crop_v <- applied$crop[crop_idx]
  u_crop <- unique(crop_v)
  crop_map <- .sci_manure_crop_prod_code(u_crop)
  prod_v <- crop_map[match(crop_v, u_crop)]
  app_c <- applied$applied_c[crop_idx]
  app_n <- if (rlang::has_name(applied, "applied_n")) {
    applied$applied_n[crop_idx]
  } else {
    rep(NA_real_, n_crop)
  }
  oc_v <- if (rlang::has_name(applied, "over_cap")) {
    applied$over_cap[crop_idx]
  } else {
    rep(NA, n_crop)
  }

  g_dt <- data.table::setDT(list(
    lon = lon_v,
    lat = lat_v,
    polity_code = pol_val,
    item_prod_code = prod_v,
    year = yr_v,
    applied_c = app_c,
    applied_n = app_n
  ))
  kept <- g_dt[,
    .(
      c_mass_mg = sum(applied_c, na.rm = TRUE),
      n_mass_mg = sum(applied_n)
    ),
    by = c("lon", "lat", "polity_code", "item_prod_code", "year")
  ]

  oc_local <- which(oc_v %in% TRUE)
  oc_src <- applied[crop_idx[oc_local], , drop = FALSE]
  oc_cols <- as.list(oc_src)
  attr(oc_cols, ".internal.selfref") <- NULL
  if (!rlang::has_name(oc_cols, "applied_n")) {
    oc_cols$applied_n <- app_n[oc_local]
  }
  if (!rlang::has_name(oc_cols, "over_cap")) {
    oc_cols$over_cap <- oc_v[oc_local]
  }
  oc_cols$lon <- lon_v[oc_local]
  oc_cols$lat <- lat_v[oc_local]
  oc_cols$polity_code <- pol_val[oc_local]
  oc_cols$item_prod_code <- prod_v[oc_local]
  oc_cols$year <- yr_v[oc_local]
  over_cap <- tibble::new_tibble(oc_cols, nrow = length(oc_local))

  list(
    kept = whep_carry_access(.ma_dt_to_tibble(kept), applied_in),
    over_cap = whep_carry_access(over_cap, applied_in)
  )
}

.sci_resolve_terr_polity <- function(terr_chr, yr_int) {
  n <- length(terr_chr)
  if (n == 0L) {
    return(character(0L))
  }
  y1 <- yr_int[[1L]]
  if (!is.na(y1) && !anyNA(yr_int) && all(yr_int == y1)) {
    u_terr <- unique(terr_chr)
    u_pol <- .nb_territory_to_polity(u_terr, rep(y1, length(u_terr)))
    return(u_pol[match(terr_chr, u_terr)])
  }
  pair_dt <- data.table::setDT(list(t = terr_chr, y = yr_int))
  u_idx <- which(!duplicated(pair_dt))
  u_dt <- pair_dt[u_idx]
  u_pol <- .nb_territory_to_polity(u_dt$t, u_dt$y)
  u_pol[u_dt[pair_dt, on = c("t", "y"), which = TRUE]]
}

.sci_spread_manure <- function(rows, cell_area, by, on_cols = by) {
  r_dt <- if (data.table::is.data.table(rows)) {
    rows
  } else {
    data.table::setDT(as.list(rows))
  }
  if (
    data.table::is.data.table(cell_area) &&
      rlang::has_name(cell_area, ".sci_hit")
  ) {
    ca_dt <- cell_area
  } else {
    if (data.table::is.data.table(cell_area)) {
      cell_area <- data.table::copy(cell_area)
    }
    ca_cols <- as.list(cell_area)
    attr(ca_cols, ".internal.selfref") <- NULL
    ca_cols[[".sci_hit"]] <- rep(1L, nrow(cell_area))
    ca_dt <- data.table::setDT(ca_cols)
  }
  ca_area <- as.numeric(ca_dt[["crop_area_ha"]])
  ca_pos <- is.finite(ca_area) & ca_area > 0
  if (!all(ca_pos)) {
    ca_dt <- ca_dt[ca_pos]
  }
  if (nrow(r_dt) == 0L) {
    empty_r <- ca_dt[0L]
    data.table::set(empty_r, j = ".sci_hit", value = NULL)
    data.table::set(empty_r, j = "c_mass_mg", value = numeric(0L))
    data.table::set(empty_r, j = "n_mass_mg", value = numeric(0L))
    empty_u <- r_dt[0L, c(by, "c_mass_mg", "n_mass_mg"), with = FALSE]
    return(list(rows = empty_r, unplaced = empty_u))
  }
  per_group <- r_dt[,
    .(c_mass_mg = sum(c_mass_mg), n_mass_mg = sum(n_mass_mg)),
    by = by
  ]
  data.table::set(
    per_group,
    j = ".sci_pg",
    value = seq_len(nrow(per_group))
  )
  joined <- ca_dt[
    per_group,
    on = on_cols,
    nomatch = NA,
    allow.cartesian = TRUE
  ]
  hit <- !is.na(joined[[".sci_hit"]])
  unplaced <- joined[!hit, c(by, "c_mass_mg", "n_mass_mg"), with = FALSE]
  matched_ca <- joined[hit]
  if (nrow(matched_ca) > 0L) {
    tot_m <- matched_ca[,
      lapply(.SD, sum),
      by = ".sci_pg",
      .SDcols = "crop_area_ha"
    ]
    pg_idx <- match(matched_ca[[".sci_pg"]], tot_m[[".sci_pg"]])
    sh <- matched_ca[["crop_area_ha"]] / tot_m[["crop_area_ha"]][pg_idx]
    data.table::set(
      matched_ca,
      j = "c_mass_mg",
      value = matched_ca[["c_mass_mg"]] * sh
    )
    data.table::set(
      matched_ca,
      j = "n_mass_mg",
      value = matched_ca[["n_mass_mg"]] * sh
    )
    data.table::set(matched_ca, j = c(".sci_hit", ".sci_pg"), value = NULL)
  } else {
    matched_ca <- ca_dt[0L]
    data.table::set(matched_ca, j = ".sci_hit", value = NULL)
    data.table::set(matched_ca, j = "c_mass_mg", value = numeric(0L))
    data.table::set(matched_ca, j = "n_mass_mg", value = numeric(0L))
  }
  list(rows = matched_ca, unplaced = unplaced)
}

# Report, once over every year, the over-cap manure kept, the manure moved
# off a crop-less cell and the manure no cropland could take. `[[`, not `$`:
# under "crop_area" no year contributes a row and the bound tables have no
# columns at all.
.sci_report_cell_manure <- function(parts) {
  over <- .sci_sum_part(parts, "over_cap", "applied_c")
  if (over > 0) {
    cli::cli_inform(
      c(
        i = "{.val {round(over)}} t C of cropland manure above the 170 kg N/ha
             cap is kept on cropland, as the nitrogen balance keeps it
             (whep#805)."
      ),
      class = "whep_sci_manure_over_cap_kept"
    )
  }
  moved <- .sci_sum_part(parts, "reallocated", "c_mass_mg")
  if (moved > 0) {
    cli::cli_inform(
      c(
        i = "{.val {round(moved)}} t C of cropland manure sits on cells with no
             crop on the support and is spread over its polity's cropland by
             area."
      ),
      class = "whep_sci_manure_reallocated"
    )
  }
  .sci_warn_manure_no_cropland(dplyr::bind_rows(purrr::map(parts, "dropped")))
}

.sci_sum_part <- function(parts, part, column) {
  total <- 0
  for (p in parts) {
    tbl <- if (is.list(p)) p[[part]] else NULL
    if (!is.null(tbl) && rlang::has_name(tbl, column)) {
      total <- total + sum(tbl[[column]], na.rm = TRUE)
    }
  }
  total
}

.sci_warn_manure_no_cropland <- function(dropped) {
  lost <- sum(dropped[["c_mass_mg"]], na.rm = TRUE)
  if (lost <= 0) {
    return(invisible(NULL))
  }
  codes <- sort(unique(dropped$polity_code))
  cli::cli_warn(
    c(
      "{.val {round(lost, 3)}} t C of cropland manure is in
       {cli::qty(length(codes))}polit{?y/ies} with no cropland cell on the
       support and is dropped from the carbon input.",
      i = "Affected {.field polity_code}: {.val {codes}}."
    ),
    class = "whep_sci_manure_no_cropland"
  )
}
