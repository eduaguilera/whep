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
    dplyr::filter(d$cell_manure$manure, as.integer(.data$year) == yr)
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
  weights <- .cb_align_polity_tables(list(x = weights))$x
  geo_key <- .spatial_geo_key(weights)
  w_dt <- data.table::setDT(as.list(weights))
  w_dt[, year := yr]
  faostat <- .sci_manure_faostat_area(harvested_area, geo_key)
  if (!is.null(faostat)) {
    join_keys <- c(geo_key, "item_prod_code", "year")
    f_dt <- unique(data.table::setDT(as.list(faostat[join_keys])))
    w_dt <- w_dt[f_dt, on = join_keys, nomatch = NULL]
    w_dt <- .sci_manure_rescale_dt(w_dt, faostat, join_keys)
  }
  cells <- .ma_dt_to_tibble(w_dt)
  cells[c("lon", "lat", geo_key, "item_prod_code", "year", "crop_area_ha")]
}

.sci_manure_faostat_area <- function(harvested_area, geo_key) {
  .crop_alloc_table_years(harvested_area)
  if (is.null(harvested_area) || nrow(harvested_area) == 0L) {
    return(NULL)
  }
  if (geo_key == "polity_code") {
    harvested_area <- .ensure_polity_key(harvested_area)
  }
  area <- as.numeric(harvested_area$faostat_area_ha)
  keep <- is.finite(area) & area > 0
  geo_val <- if (geo_key == "polity_code") {
    as.character(harvested_area$polity_code[keep])
  } else {
    as.integer(harvested_area[[geo_key]][keep])
  }
  tibble::tibble(
    "{geo_key}" := geo_val,
    item_prod_code = as.character(harvested_area$item_prod_code[keep]),
    year = as.integer(harvested_area$year[keep]),
    faostat_area_ha = area[keep]
  )
}

.sci_manure_rescale_dt <- function(w_dt, faostat, join_keys) {
  f_dt <- data.table::as.data.table(faostat)
  out <- f_dt[w_dt, on = join_keys]
  out[,
    crop_area_ha := data.table::fifelse(
      is.finite(faostat_area_ha) & faostat_area_ha > 0,
      as.numeric(area_weight) * as.numeric(faostat_area_ha),
      as.numeric(crop_area_ha)
    )
  ]
  out[, faostat_area_ha := NULL]
  out
}

# The manure engine on one year's cell intake, with the fixed 170 kg N/ha
# ceiling (EU Nitrates Directive 91/676/EEC) at "subnational". Un-transportable
# surplus fills remaining cropland room within the same polity before spilling
# proportionally by cropland area (`disposal_method = "polity_room"`), preventing
# trace-cropland cells from receiving unphysical manure densities while
# conserving 100% of polity manure mass.
.sci_cell_applied <- function(yr, d, cell_area) {
  intake <- .sci_cell_intake(yr, d$cell_manure$intake_ctx, d$country_grid)
  geo_key <- .spatial_geo_key(cell_area)
  if (geo_key == "polity_code" && rlang::has_name(intake, "territory")) {
    intake$territory <- .sci_resolve_manure_territory(
      intake$territory,
      intake$year,
      geo_key = "polity_code"
    )
  }
  crops <- tibble::tibble(
    year = cell_area$year,
    territory = as.character(cell_area[[geo_key]]),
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
  cell_area <- .cb_align_polity_tables(list(x = cell_area))$x
  geo_key <- .spatial_geo_key(cell_area)
  rows <- .sci_cell_manure_rows(applied, geo_key = geo_key)
  keys <- c("lon", "lat", geo_key, "item_prod_code", "year")
  k_dt <- data.table::setDT(as.list(rows$kept))
  ca_dt <- data.table::setDT(as.list(cell_area))

  direct_dt <- ca_dt[k_dt, on = keys, nomatch = NULL]
  miss_dt <- k_dt[!ca_dt, on = keys]
  in_cell <- .sci_spread_manure(
    miss_dt,
    ca_dt,
    c("lon", "lat", geo_key, "year")
  )
  in_polity <- .sci_spread_manure(
    in_cell$unplaced,
    ca_dt,
    c(geo_key, "year")
  )
  out_cols <- c(keys, "c_mass_mg", "n_mass_mg", "crop_area_ha")
  all_dt <- data.table::rbindlist(
    list(
      direct_dt[, out_cols, with = FALSE],
      in_cell$rows[, out_cols, with = FALSE],
      in_polity$rows[, out_cols, with = FALSE]
    ),
    use.names = TRUE
  )
  all_dt[, input_type := "manure"]
  data.table::setcolorder(
    all_dt,
    c(keys, "input_type", "c_mass_mg", "n_mass_mg", "crop_area_ha")
  )
  list(
    rows = .ma_dt_to_tibble(all_dt),
    over_cap = rows$over_cap,
    reallocated = .ma_dt_to_tibble(in_cell$unplaced),
    dropped = .ma_dt_to_tibble(in_polity$unplaced)
  )
}

.sci_cell_manure_rows <- function(applied, geo_key = "polity_code") {
  dt <- data.table::setDT(as.list(applied))
  if (!rlang::has_name(dt, "applied_n")) {
    dt[, applied_n := NA_real_]
  }
  if (!rlang::has_name(dt, "over_cap")) {
    dt[, over_cap := NA]
  }
  crop_dt <- dt[land_use == "Cropland"]
  if (nrow(crop_dt) == 0L) {
    empty_geo <- if (geo_key == "polity_code") character() else integer()
    return(list(
      kept = tibble::tibble(
        lon = numeric(),
        lat = numeric(),
        "{geo_key}" := empty_geo,
        item_prod_code = character(),
        year = integer(),
        c_mass_mg = numeric(),
        n_mass_mg = numeric()
      ),
      over_cap = .ma_dt_to_tibble(crop_dt)
    ))
  }
  cell <- .parse_cell_id(crop_dt$sub_territory)
  terr_src <- if (rlang::has_name(crop_dt, "territory")) {
    crop_dt$territory
  } else {
    .ensure_polity_key(crop_dt)$polity_code
  }
  geo_val <- .sci_resolve_manure_territory(terr_src, crop_dt$year, geo_key)
  u_crop <- unique(crop_dt$crop)
  crop_map <- .sci_manure_crop_prod_code(u_crop)
  crop_dt[, `:=`(
    lon = round(cell$lon, 2),
    lat = round(cell$lat, 2),
    item_prod_code = crop_map[match(crop, u_crop)],
    year = as.integer(year)
  )]
  data.table::set(crop_dt, j = geo_key, value = geo_val)
  kept <- crop_dt[,
    .(
      c_mass_mg = sum(applied_c, na.rm = TRUE),
      n_mass_mg = sum(applied_n)
    ),
    by = c("lon", "lat", geo_key, "item_prod_code", "year")
  ]
  over_cap <- crop_dt[over_cap %in% TRUE]
  list(
    kept = .ma_dt_to_tibble(kept),
    over_cap = .ma_dt_to_tibble(over_cap)
  )
}

.sci_resolve_manure_territory <- function(
  territory,
  year,
  geo_key = "polity_code"
) {
  terr <- as.character(territory)
  if (geo_key == "area_code") {
    u_terr <- unique(terr)
    ac_map <- .manure_territory_to_area_code(u_terr)
    return(ac_map[match(terr, u_terr)])
  }
  as_int <- suppressWarnings(as.integer(terr))
  is_num <- !is.na(as_int) & !is.na(terr)
  if (!any(is_num)) {
    return(terr)
  }
  num_ac <- as_int[is_num]
  num_yr <- as.integer(year[is_num])
  pair <- paste(num_ac, num_yr, sep = "\r")
  keep <- !duplicated(pair)
  uniq <- tibble::tibble(area_code = num_ac[keep], year = num_yr[keep])
  resolved <- .ensure_polity_key(uniq)
  terr[is_num] <- resolved$polity_code[match(pair, pair[keep])]
  terr
}

.sci_spread_manure <- function(rows, cell_area, by) {
  r_dt <- if (data.table::is.data.table(rows)) {
    rows
  } else {
    data.table::setDT(as.list(rows))
  }
  ca_dt <- if (data.table::is.data.table(cell_area)) {
    cell_area
  } else {
    data.table::setDT(as.list(cell_area))
  }
  if (nrow(r_dt) == 0L) {
    empty_r <- ca_dt[0L]
    empty_r[, `:=`(c_mass_mg = numeric(), n_mass_mg = numeric())]
    empty_u <- r_dt[0L, c(by, "c_mass_mg", "n_mass_mg"), with = FALSE]
    return(list(rows = empty_r, unplaced = empty_u))
  }
  per_group <- r_dt[,
    .(c_mass_mg = sum(c_mass_mg), n_mass_mg = sum(n_mass_mg)),
    by = by
  ]
  tot_a <- ca_dt[, .(tot_crop_ha = sum(crop_area_ha)), by = by]
  matched_ca <- ca_dt[
    per_group,
    on = by,
    nomatch = NULL,
    allow.cartesian = TRUE
  ]
  if (nrow(matched_ca) > 0L) {
    matched_ca[tot_a, tot_crop_ha := i.tot_crop_ha, on = by]
    matched_ca[, .sh := crop_area_ha / tot_crop_ha]
    matched_ca[, `:=`(
      c_mass_mg = c_mass_mg * .sh,
      n_mass_mg = n_mass_mg * .sh
    )]
    matched_ca[, c("tot_crop_ha", ".sh") := NULL]
  } else {
    matched_ca <- ca_dt[0L]
    matched_ca[, `:=`(c_mass_mg = numeric(), n_mass_mg = numeric())]
  }
  unplaced <- per_group[!tot_a, on = by]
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
  sum(dplyr::bind_rows(purrr::map(parts, part))[[column]], na.rm = TRUE)
}

.sci_warn_manure_no_cropland <- function(dropped) {
  lost <- sum(dropped[["c_mass_mg"]], na.rm = TRUE)
  if (lost <= 0) {
    return(invisible(NULL))
  }
  geo_key <- .spatial_geo_key(dropped)
  codes <- sort(unique(dropped[[geo_key]]))
  cli::cli_warn(
    c(
      "{.val {round(lost, 3)}} t C of cropland manure is in
       {cli::qty(length(codes))}polit{?y/ies} with no cropland cell on the
       support and is dropped from the carbon input.",
      i = "Affected {.field {geo_key}}: {.val {codes}}."
    ),
    class = "whep_sci_manure_no_cropland"
  )
}
