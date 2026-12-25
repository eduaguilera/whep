# The leaching drivers of the Meisinger drainage cascade and of IMAGE-GNM's
# root zone, built by WHEP on the balance grid key for build_n_loss_drivers().
#
# Every driver is a source layer joined on the cell (lon, lat), the polity
# (polity_code), the commodity balance item and the year, never on a name:
# - LPJmL deep seepage (`drainage_mm`, Meisinger) and total runoff
#   (`runoff_mm`, IMAGE-GNM) are whole-cell quantities, so both water regime
#   rows of a cell share them. A balance cell off the LPJmL grid takes its
#   nearest LPJmL land cell's water, stamped with the distance.
# - The HWSD layers (hydraulic properties, FAO texture and drainage class,
#   topsoil mass) and IMAGE-GNM's runoff fraction and slope are static. A
#   cell a layer lacks takes its nearest neighbour's value, stamped with the
#   distance, as read_soil_hydraulic() does for its own target grid.
# - Soil organic carbon is the carbon balance's 0-30 cm stock of the row's
#   land use (cropland for crop rows, grassland for the grass item) over the
#   HWSD topsoil mass; soil organic matter is that carbon times the SOM:SOC
#   factor of n_attenuation_constants.
# - The C input of the C:N attenuation is the crop's own soil carbon input
#   (build_soil_carbon_inputs(), pooled to the commodity balance item) on crop
#   rows and the carbon balance's grassland input on the grass item; the
#   balance divides it by its own non-SOM N input (calculate_n_leaching()
#   reads the ratio as cn_input).
# - The root-zone depth is FAO-56 Table 22's maximum effective rooting depth
#   of the row's production items, pooled by WHEP's own hectares of each in
#   the row's water regime (the rule irrigation depth is pooled by).
# A row without a crop item carries no N; its drivers are declared values
# that cannot move a number, and a row of that kind carrying N is refused.

# ---- Methods ----------------------------------------------------------------

# The leaching method and driver options, validated.
.nld_methods <- function(methods) {
  methods <- as.list(methods)
  valid <- c(
    "leaching",
    "som_source",
    "som_factor",
    "root_depth",
    "dry_climate"
  )
  unknown <- setdiff(names(methods), valid)
  if (length(unknown) > 0L) {
    cli::cli_abort(
      "Unknown {.arg methods} {cli::qty(length(unknown))}name{?s}:
       {.val {unknown}}. Use {.val {valid}}.",
      class = "whep_n_loss_drivers_methods"
    )
  }
  leaching <- methods[["leaching"]] %||% "ipcc_fracleach"
  som_source <- methods[["som_source"]] %||% "carbon_balance"
  som_factor <- methods[["som_factor"]] %||% "pribyl_2010"
  root_depth <- methods[["root_depth"]] %||% "by_regime"
  dry_climate <- methods[["dry_climate"]] %||% "MED"
  list(
    leaching = rlang::arg_match(
      leaching,
      c(
        "ipcc_fracleach",
        "fracleach_surplus",
        "meisinger_drainage",
        "image_gnm"
      )
    ),
    som_source = rlang::arg_match(som_source, c("carbon_balance", "hwsd")),
    som_factor = rlang::arg_match(som_factor, c("pribyl_2010", "conventional")),
    root_depth = rlang::arg_match(
      root_depth,
      c("by_regime", "midpoint", "upper", "lower", "topsoil_30cm", "top_1m")
    ),
    dry_climate = rlang::arg_match(dry_climate, c("MED", "NA"))
  )
}

# The leaching driver columns each method's table carries, after the key.
.nld_leaching_cols <- function(leaching = "ipcc_fracleach") {
  base <- c("moisture_regime", "method_moisture_regime", "climate_fill_km")
  soil <- c(
    "land_use",
    "soil_field_capacity",
    "soil_wilting_point",
    "method_soil_hydraulic",
    "method_som"
  )
  switch(
    leaching,
    ipcc_fracleach = ,
    fracleach_surplus = base,
    meisinger_drainage = c(
      base,
      "climate",
      "method_climate",
      "irrig_cat",
      "tillage",
      "method_tillage",
      soil,
      "soil_porosity",
      "som_share",
      "c_input_t",
      "c_input_mgc_ha",
      "method_c_input",
      "drainage_mm",
      "method_drainage",
      "root_depth_cm",
      "method_root_depth"
    ),
    image_gnm = c(
      base,
      soil,
      "soil_organic_carbon_pct",
      "runoff_mm",
      "method_runoff",
      "surface_runoff_fraction",
      "slope_m_per_km",
      "method_image_gnm_runoff",
      "temp_c_annual_mean",
      "soil_texture_class",
      "method_soil_texture_fao",
      "soil_drainage_class",
      "method_soil_drainage"
    )
  )
}

# The commodity balance sentinel of grassland rows, the one
# .nb_grazed_coords() and build_n_inputs()' manure engine give them.
.nld_grass_item <- function() {
  3000L
}

# ---- Assembly ---------------------------------------------------------------

# The leaching drivers of `opts$leaching` on the classified rows (one per
# balance key, with the normalised join columns of .nld_check_rows()).
.nld_leaching_drivers <- function(drivers, opts, data, spec) {
  if (opts$leaching %in% c("ipcc_fracleach", "fracleach_surplus")) {
    return(drivers)
  }
  .nld_check_no_item_n(drivers)
  cell_dt <- unique(data.table::data.table(
    lon = drivers$.lon,
    lat = drivers$.lat
  ))
  cells <- tibble::new_tibble(
    list(lon = cell_dt$lon, lat = cell_dt$lat),
    nrow = nrow(cell_dt)
  )
  years <- sort(unique(drivers$.year))
  cb <- if (opts$som_source == "carbon_balance") {
    .nld_carbon_balance(data)
  } else {
    NULL
  }
  out <- drivers
  out$land_use <- data.table::fifelse(
    out$.item %in% .nld_grass_item(),
    "Grassland",
    "Cropland"
  )
  out <- out |>
    .nld_join_hydraulic(cells, data) |>
    .nld_join_som(cells, data, opts, cb = cb)
  if (opts$leaching == "meisinger_drainage") {
    return(.nld_meisinger(out, cells, years, data, opts, cb = cb))
  }
  .nld_image_gnm(out, cells, years, data, spec)
}

.nld_meisinger <- function(out, cells, years, data, opts, cb = NULL) {
  n <- nrow(out)
  out$irrig_cat <- data.table::fifelse(
    out$water_regime == "irrigated",
    "Irrigated",
    "Rainfed"
  )
  # The Meisinger table's synthetic block has only Tillage rows, so no
  # value could change it (calculate_n_leaching()).
  out$tillage <- rep("Tillage", n)
  out$method_tillage <- rep("constant_tillage", n)
  out |>
    .nld_join_water("drainage", cells, years, data) |>
    .nld_join_root_depth(data, years, opts$root_depth) |>
    .nld_join_c_input(data, years, cb = cb)
}

.nld_image_gnm <- function(out, cells, years, data, spec) {
  out |>
    .nld_join_water("runoff", cells, years, data) |>
    .nld_join_gnm_runoff(cells, data) |>
    .nld_join_temperature(cells, years, data, spec) |>
    .nld_join_soil_classes(cells, data)
}

# A row without a crop item is a soil organic matter sequestration row or a
# row only an output term opened, and carries no input N: its leaching
# drivers are then declared values that move nothing. One that carries N, or
# whose N is not supplied, would be leached on drivers no crop defines.
.nld_check_no_item_n <- function(drivers) {
  bad <- is.na(drivers$.item) & !drivers$.n_input_t %in% 0
  if (!any(bad)) {
    return(invisible(drivers))
  }
  n_bad <- sum(bad)
  n_t <- sum(drivers$.n_input_t[bad], na.rm = TRUE)
  cli::cli_abort(
    c(
      "{n_bad} balance row{?s} without a crop item carr{?ies/y} N or no
       supplied {.field n_input_t}.",
      x = "Their leaching drivers (root depth, carbon input) are defined by a
           crop; {signif(n_t, 6)} t N would be leached on none.",
      i = "Allocate the N to crop items before building the drivers."
    ),
    class = "whep_n_loss_drivers_no_item_n"
  )
}

# ---- Nearest-neighbour fill -------------------------------------------------

# Exact nearest donor cell (great-circle distance, first in donor order on
# ties) using latitude-sorted binary search bounds (`|lat2 - lat1| * km_per_deg
# <= great_circle_km`) followed by exact haversine distance evaluation.
.nld_nearest_cells <- function(missing, donors) {
  n_m <- nrow(missing)
  if (n_m == 0L) {
    return(tibble::tibble(
      lon = double(),
      lat = double(),
      donor_lon = double(),
      donor_lat = double(),
      climate_fill_km = double()
    ))
  }
  d_lon <- donors$lon
  d_lat <- donors$lat
  n_d <- length(d_lon)
  ord <- order(d_lat)
  lat_s <- d_lat[ord]
  lon_s <- d_lon[ord]
  m_lon <- missing$lon
  m_lat <- missing$lat
  pos <- findInterval(m_lat, lat_s)
  km_per_deg <- pi / 180 * 6371.0088
  res <- lapply(seq_len(n_m), \(i) {
    .nld_nearest_one(
      m_lon[[i]],
      m_lat[[i]],
      pos[[i]],
      lon_s,
      lat_s,
      ord,
      n_d,
      km_per_deg
    )
  })
  best_idx <- vapply(res, `[[`, integer(1L), 1L)
  best_km <- vapply(res, `[[`, numeric(1L), 2L)
  tibble::new_tibble(
    list(
      lon = m_lon,
      lat = m_lat,
      donor_lon = d_lon[best_idx],
      donor_lat = d_lat[best_idx],
      climate_fill_km = best_km
    ),
    nrow = n_m
  )
}

.nld_nearest_one <- function(mlo, mla, p, lon_s, lat_s, ord, n_d, km_per_deg) {
  w_lo <- max(1L, p - 64L)
  w_hi <- min(n_d, p + 64L)
  w_km <- .great_circle_km(mlo, mla, lon_s[w_lo:w_hi], lat_s[w_lo:w_hi])
  ub <- min(w_km)
  dlat <- ub / km_per_deg + 1e-6
  lo <- findInterval(mla - dlat, lat_s, left.open = TRUE) + 1L
  hi <- findInterval(mla + dlat, lat_s)
  if (lo > hi) {
    lo <- w_lo
    hi <- w_hi
  }
  km <- .great_circle_km(mlo, mla, lon_s[lo:hi], lat_s[lo:hi])
  mk <- min(km)
  ties <- which(km == mk)
  list(min(ord[lo - 1L + ties]), mk)
}

# The layer's values on every cell of `cells`: a cell's own where the layer
# holds all `cols` there (every year, for a yearly layer), else the values of
# the nearest layer cell that holds them, by great-circle distance between
# cell centres, with the distance in `fill_km` (NA on a cell's own values).
.nld_nearest_fill <- function(layer, cells, cols, label) {
  by_year <- rlang::has_name(layer, "year")
  layer_r <- .nld_round_cells(layer)
  donors <- .nld_complete_cells(layer_r, cols, by_year)
  dt_donors <- data.table::data.table(lon = donors$lon, lat = donors$lat)
  dt_cells <- data.table::data.table(lon = cells$lon, lat = cells$lat)
  dt_lkey <- data.table::data.table(lon = layer_r$lon, lat = layer_r$lat)
  own_cells <- if (nrow(dt_donors) > 0L && nrow(dt_cells) > 0L) {
    dt_donors[dt_cells, on = c("lon", "lat"), nomatch = NULL]
  } else {
    dt_donors[integer(0L)]
  }
  keep_own <- if (nrow(own_cells) > 0L && nrow(dt_lkey) > 0L) {
    !is.na(own_cells[dt_lkey, on = c("lon", "lat"), which = TRUE])
  } else {
    rep(FALSE, nrow(layer_r))
  }
  own <- layer_r[keep_own, , drop = FALSE]
  own$fill_km <- rep(NA_real_, nrow(own))
  lack_mask <- if (nrow(dt_donors) > 0L && nrow(dt_cells) > 0L) {
    is.na(dt_donors[dt_cells, on = c("lon", "lat"), which = TRUE])
  } else {
    rep(TRUE, nrow(cells))
  }
  lacking <- cells[lack_mask, , drop = FALSE]
  if (nrow(lacking) == 0L) {
    return(whep_carry_access(own, layer))
  }
  if (nrow(donors) == 0L) {
    cli::cli_abort(
      "The {label} layer holds {.field {cols}} on no cell.",
      class = c("whep_n_loss_drivers_layer", "whep_absent_input")
    )
  }
  # One row per lacking cell, but one donor can be the nearest cell of
  # several lacking cells, and a yearly layer holds one donor row per year:
  # many lacking cells meet many donor rows.
  nearest <- .nld_nearest_cells(lacking, donors)
  dt_near <- data.table::data.table(
    lon = nearest$lon,
    lat = nearest$lat,
    donor_lon = nearest$donor_lon,
    donor_lat = nearest$donor_lat,
    fill_km = nearest$climate_fill_km
  )
  dt_donor_layer <- data.table::as.data.table(layer_r)
  data.table::setnames(
    dt_donor_layer,
    c("lon", "lat"),
    c("donor_lon", "donor_lat")
  )
  filled <- dt_donor_layer[
    dt_near,
    on = c("donor_lon", "donor_lat"),
    nomatch = NULL,
    allow.cartesian = TRUE
  ]
  filled[, c("donor_lon", "donor_lat") := NULL]
  cli::cli_inform(
    "{nrow(lacking)} balance cell{?s} without the {label} layer took the
     nearest cell's value{?s} (at most {round(max(nearest$climate_fill_km))}
     km away).",
    class = "whep_n_loss_drivers_nearest"
  )
  combined <- data.table::rbindlist(list(own, filled), use.names = TRUE)
  out <- tibble::new_tibble(as.list(combined), nrow = nrow(combined))
  whep_carry_access(out, layer)
}

.nld_round_cells <- function(layer) {
  out <- if (tibble::is_tibble(layer)) layer else tibble::as_tibble(layer)
  out$lon <- round(as.numeric(out$lon), 2)
  out$lat <- round(as.numeric(out$lat), 2)
  whep_carry_access(out, layer)
}

# The cells holding every column (in every year of a yearly layer).
.nld_complete_cells <- function(layer, cols, by_year) {
  n <- nrow(layer)
  if (n == 0L) {
    return(tibble::tibble(lon = double(), lat = double()))
  }
  ok <- rep(TRUE, n)
  for (col in cols) {
    v <- layer[[col]]
    if (is.numeric(v)) {
      ok <- ok & is.finite(v)
    } else {
      ok <- ok & !is.na(v)
    }
  }
  if (!by_year) {
    dt_pos <- data.table::data.table(lon = layer$lon, lat = layer$lat)
    if (anyDuplicated(dt_pos, by = c("lon", "lat")) == 0L) {
      keep <- which(ok)
      return(tibble::new_tibble(
        list(lon = layer$lon[keep], lat = layer$lat[keep]),
        nrow = length(keep)
      ))
    }
  }
  n_years <- if (by_year) data.table::uniqueN(layer$year) else 1L
  dt <- data.table::data.table(
    lon = layer$lon,
    lat = layer$lat,
    ok = as.integer(ok),
    one = rep(1L, n)
  )
  agg <- dt[, lapply(.SD, sum), .SDcols = c("ok", "one"), by = c("lon", "lat")]
  keep <- agg$ok == n_years & agg$one == n_years
  tibble::new_tibble(
    list(lon = agg$lon[keep], lat = agg$lat[keep]),
    nrow = sum(keep)
  )
}

# The stamp field of a filled cell.
.nld_fill_field <- function(fill_km, field) {
  data.table::fifelse(
    is.na(fill_km),
    "",
    paste0(";", field, "=", round(fill_km, 1), "km")
  )
}

# ---- Water --------------------------------------------------------------------

# LPJmL's annual deep seepage ("drainage") or total runoff ("runoff"), per
# cell and year, onto every row of the cell. `data$lpjml_drainage` /
# `data$lpjml_runoff` replace the read; both are read_lpjml_hydrology()
# annual tables (`lon`, `lat`, `year`, `value`).
.nld_join_water <- function(rows, var, cells, years, data) {
  out_col <- if (var == "drainage") "drainage_mm" else "runoff_mm"
  method_col <- if (var == "drainage") "method_drainage" else "method_runoff"
  source <- if (var == "drainage") "lpjml_seepage" else "lpjml_total_runoff"
  table <- data[[paste0("lpjml_", var)]] %||%
    read_lpjml_hydrology(var, years = years, monthly = FALSE)
  table <- .nld_check_water(table, var, years)
  nf <- .nld_nearest_fill(table, cells, "value", paste("LPJmL", var))
  filled <- tibble::new_tibble(
    rlang::set_names(
      list(
        nf$lon,
        nf$lat,
        as.integer(nf$year),
        nf$value,
        paste0(source, .nld_fill_field(nf$fill_km, "nearest_lpjml_cell"))
      ),
      c(".lon", ".lat", ".year", out_col, method_col)
    ),
    nrow = nrow(nf)
  ) |>
    whep_carry_access(nf)
  .nld_left_join(rows, filled, by = c(".lon", ".lat", ".year"))
}

.nld_check_water <- function(table, var, years) {
  .check_columns(table, c("lon", "lat", "year", "value"), paste("LPJmL", var))
  yr_int <- as.integer(table$year)
  table <- table[yr_int %in% years, , drop = FALSE]
  supplied <- paste0("data$lpjml_", var)
  check_inputs_supplied(
    table,
    rlang::set_names("value", paste("LPJmL", var)),
    details = c(
      i = paste(
        "Set WHEP_LPJML_RUN_DIR to a finished LPJmL run, or supply",
        supplied,
        "(lon, lat, year, value; mm/yr)."
      )
    )
  )
  absent <- setdiff(years, as.integer(table$year))
  if (length(absent) > 0L) {
    cli::cli_abort(
      "The LPJmL {.val {var}} table holds no rows for {.val {absent}}.",
      class = c("whep_n_loss_drivers_layer", "whep_absent_input")
    )
  }
  table
}

# ---- Soil -------------------------------------------------------------------

# HWSD hydraulic properties by dominant USDA texture class
# (read_soil_hydraulic(): t_field, t_wilt, porosity), on every row of a cell.
.nld_join_hydraulic <- function(rows, cells, data) {
  cols <- c("t_field", "t_wilt", "porosity")
  layer <- data$soil_hydraulic %||% read_soil_hydraulic()
  .check_columns(layer, c("lon", "lat", cols), "soil_hydraulic")
  check_inputs_supplied(
    layer,
    c(
      "field capacity" = "t_field",
      "wilting point" = "t_wilt",
      "porosity" = "porosity"
    )
  )
  nf <- layer[c("lon", "lat", cols)] |>
    whep_carry_access(layer) |>
    .nld_nearest_fill(cells, cols, "HWSD hydraulic")
  filled <- tibble::new_tibble(
    list(
      .lon = nf$lon,
      .lat = nf$lat,
      soil_field_capacity = nf$t_field,
      soil_wilting_point = nf$t_wilt,
      soil_porosity = nf$porosity,
      method_soil_hydraulic = paste0(
        "hwsd_usda_texture_class",
        .nld_fill_field(nf$fill_km, "nearest_hwsd_cell")
      )
    ),
    nrow = nrow(nf)
  ) |>
    whep_carry_access(nf)
  .nld_left_join(rows, filled, by = c(".lon", ".lat"))
}

# The FAO texture and drainage classes of IMAGE-GNM's Table 2, from HWSD.
.nld_join_soil_classes <- function(rows, cells, data) {
  texture <- (data$soil_texture_fao %||% read_soil_texture_fao()) |>
    .nld_class_layer("soil_texture_fao", "method_soil_texture_fao", cells)
  names(texture)[names(texture) == "soil_texture_fao"] <- "soil_texture_class"
  drainage <- (data$soil_drainage %||% read_soil_drainage()) |>
    .nld_class_layer("soil_drainage_class", "method_soil_drainage", cells)
  rows |>
    .nld_left_join(texture, by = c(".lon", ".lat")) |>
    .nld_left_join(drainage, by = c(".lon", ".lat"))
}

# One HWSD class layer on every balance cell, its stamp carrying the fill.
.nld_class_layer <- function(layer, class_col, method_col, cells) {
  .check_columns(layer, c("lon", "lat", class_col, method_col), class_col)
  nf <- layer[c("lon", "lat", class_col, method_col)] |>
    whep_carry_access(layer) |>
    .nld_nearest_fill(cells, class_col, paste("HWSD", class_col))
  tibble::new_tibble(
    rlang::set_names(
      list(
        nf$lon,
        nf$lat,
        nf[[class_col]],
        paste0(
          nf[[method_col]],
          .nld_fill_field(nf$fill_km, "nearest_hwsd_cell")
        )
      ),
      c(".lon", ".lat", class_col, method_col)
    ),
    nrow = nrow(nf)
  ) |>
    whep_carry_access(nf)
}

# Soil organic carbon over the HWSD topsoil mass: a mass fraction, as
# `soil_organic_carbon_pct` (percent) and, times the SOM:SOC factor, as the
# soil organic matter share `som_share` (fraction) Meisinger's bins read.
.nld_join_som <- function(rows, cells, data, opts, cb = NULL) {
  factor_name <- if (opts$som_factor == "pribyl_2010") {
    "som_soc_factor_pribyl"
  } else {
    "som_soc_factor_conventional"
  }
  factor <- .n_constant(factor_name)
  mass <- .nld_soil_mass(cells, data)
  with_mass <- .nld_left_join(rows, mass, by = c(".lon", ".lat"))
  soc <- if (opts$som_source == "carbon_balance") {
    .nld_carbon_stock(with_mass, data, cb = cb)
  } else {
    out_h <- with_mass
    out_h$.soc_mgc_ha <- out_h$soc_obs_mgc_ha
    out_h$.soc_source <- rep("hwsd_topsoil_oc", nrow(out_h))
    out_h
  }
  out <- .nld_check_som(soc)
  oc_fraction <- out$.soc_mgc_ha / out$soil_mass_mg_ha
  out$som_share <- oc_fraction * factor
  out$soil_organic_carbon_pct <- 100 * oc_fraction
  out$method_som <- paste0(
    out$.soc_source,
    ";som_factor=",
    factor,
    ";",
    out$.mass_method
  )
  out$.soc_mgc_ha <- NULL
  out$.soc_source <- NULL
  out$soil_mass_mg_ha <- NULL
  out$soc_obs_mgc_ha <- NULL
  out$.mass_method <- NULL
  out
}

.nld_soil_mass <- function(cells, data) {
  cols <- c("soil_mass_mg_ha", "soc_obs_mgc_ha")
  layer <- data$soil_mass %||% read_hwsd_topsoil_mass()
  .check_columns(layer, c("lon", "lat", cols), "soil_mass")
  check_inputs_supplied(layer, c("topsoil mass" = "soil_mass_mg_ha"))
  nf <- layer[c("lon", "lat", cols)] |>
    whep_carry_access(layer) |>
    .nld_nearest_fill(cells, cols, "HWSD topsoil mass")
  tibble::new_tibble(
    list(
      .lon = nf$lon,
      .lat = nf$lat,
      soil_mass_mg_ha = nf$soil_mass_mg_ha,
      soc_obs_mgc_ha = nf$soc_obs_mgc_ha,
      .mass_method = paste0(
        "hwsd_topsoil_mass",
        .nld_fill_field(nf$fill_km, "nearest_hwsd_cell")
      )
    ),
    nrow = nrow(nf)
  ) |>
    whep_carry_access(nf)
}

# The carbon balance's 0-30 cm stock of each row's land use: the cell's
# cropland classes (area-weighted) for crop rows and rows without an item,
# its grassland for the grass item. A cell-polity the carbon balance lacks
# takes the mean stock of the same land use over the cell's other polities,
# stamped: the soil of a cell is one soil.
.nld_carbon_stock <- function(rows, data, cb = NULL) {
  cb_all <- cb %||% .nld_carbon_balance(data)
  keep <- !is.na(cb_all$land_use)
  cb_lu <- cb_all[keep, , drop = FALSE]
  if (nrow(cb_lu) == 0L) {
    stock <- tibble::tibble(
      .lon = double(),
      .lat = double(),
      .polity = character(),
      .year = integer(),
      land_use = character(),
      .soc_mgc_ha = double()
    )
    cell <- tibble::tibble(
      .lon = double(),
      .lat = double(),
      .year = integer(),
      land_use = character(),
      .cell_soc = double()
    )
  } else {
    val <- cb_lu$stock_mgc_ha
    ar <- cb_lu$area_ha
    ok <- !is.na(val)
    dt <- data.table::data.table(
      .lon = cb_lu$.lon,
      .lat = cb_lu$.lat,
      .polity = cb_lu$.polity,
      .year = cb_lu$.year,
      land_use = cb_lu$land_use,
      w_ok = data.table::fifelse(ok & !is.na(ar), ar, 0),
      wv_ok = data.table::fifelse(ok & !is.na(ar) & ar != 0, val * ar, 0),
      na_w = as.integer(ok & is.na(ar)),
      v_ok = data.table::fifelse(ok, val, 0),
      n_ok = as.integer(ok)
    )
    by_stock <- c(".lon", ".lat", ".polity", ".year", "land_use")
    st_dt <- dt[,
      lapply(.SD, sum),
      .SDcols = c("w_ok", "wv_ok", "na_w", "v_ok", "n_ok"),
      by = by_stock
    ]
    soc_val <- data.table::fifelse(
      st_dt$w_ok > 0,
      data.table::fifelse(
        st_dt$na_w > 0L,
        NA_real_,
        st_dt$wv_ok / st_dt$w_ok
      ),
      st_dt$v_ok / st_dt$n_ok
    )
    stock <- tibble::new_tibble(
      list(
        .lon = st_dt$.lon,
        .lat = st_dt$.lat,
        .polity = st_dt$.polity,
        .year = st_dt$.year,
        land_use = st_dt$land_use,
        .soc_mgc_ha = soc_val
      ),
      nrow = nrow(st_dt)
    )
    dt_cell_in <- data.table::data.table(
      .lon = st_dt$.lon,
      .lat = st_dt$.lat,
      .year = st_dt$.year,
      land_use = st_dt$land_use,
      .soc_mgc_ha = soc_val
    )
    cell_dt <- dt_cell_in[,
      lapply(.SD, mean),
      .SDcols = ".soc_mgc_ha",
      by = c(".lon", ".lat", ".year", "land_use")
    ]
    cell <- tibble::new_tibble(
      list(
        .lon = cell_dt$.lon,
        .lat = cell_dt$.lat,
        .year = cell_dt$.year,
        land_use = cell_dt$land_use,
        .cell_soc = cell_dt$.soc_mgc_ha
      ),
      nrow = nrow(cell_dt)
    )
  }
  out <- rows |>
    .nld_left_join(
      stock,
      by = c(".lon", ".lat", ".polity", ".year", "land_use")
    ) |>
    .nld_left_join(cell, by = c(".lon", ".lat", ".year", "land_use"))
  out$.soc_source <- data.table::fifelse(
    is.na(out$.soc_mgc_ha) & !is.na(out$.cell_soc),
    "carbon_balance_soc;cell_other_polity",
    "carbon_balance_soc"
  )
  out$.soc_mgc_ha <- data.table::fcoalesce(out$.soc_mgc_ha, out$.cell_soc)
  out$.cell_soc <- NULL
  .nld_nearest_stock(out, cell)
}

# A cell the carbon balance holds no stock of the row's land use in (it runs
# on the CRU and LPJmL grids only, whep#1095) takes the stock of the nearest
# cell holding that land use in the same year, stamped with the distance
# (maintainer decision D77, 2026-10-14). A land use the carbon balance holds
# nowhere stays missing, for .nld_check_som() to judge.
.nld_nearest_stock <- function(rows, cell) {
  lack_mask <- is.na(rows$.soc_mgc_ha) & !is.na(rows$land_use)
  if (!any(lack_mask)) {
    return(rows)
  }
  lacking <- unique(data.table::data.table(
    .lon = rows$.lon[lack_mask],
    .lat = rows$.lat[lack_mask],
    .year = rows$.year[lack_mask],
    land_use = rows$land_use[lack_mask]
  ))
  u_lu <- unique(lacking$land_use)
  parts <- lapply(u_lu, \(lu) {
    sub_lu <- lacking[lacking$land_use == lu]
    c_mask <- cell$land_use == lu
    if (!any(c_mask)) {
      return(NULL)
    }
    res <- .nld_nearest_by_year(
      sub_lu,
      cell$.lon[c_mask],
      cell$.lat[c_mask],
      cell$.year[c_mask],
      cell$.cell_soc[c_mask],
      ".cell_soc"
    )
    if (is.null(res)) {
      return(NULL)
    }
    res$land_use <- rep(lu, nrow(res))
    res
  })
  parts <- purrr::compact(parts)
  if (length(parts) == 0L) {
    return(rows)
  }
  bound <- data.table::rbindlist(parts, use.names = TRUE)
  filled <- tibble::new_tibble(
    list(
      .lon = bound$lon,
      .lat = bound$lat,
      .year = bound$.year,
      land_use = bound$land_use,
      .near_soc = bound$.cell_soc,
      .near_km = bound$fill_km
    ),
    nrow = nrow(bound)
  )
  out <- .nld_left_join(
    rows,
    filled,
    by = c(".lon", ".lat", ".year", "land_use")
  )
  take <- is.na(out$.soc_mgc_ha) & !is.na(out$.near_soc)
  if (any(take)) {
    out$.soc_source[take] <- paste0(
      "carbon_balance_soc;nearest_cell_same_land_use=",
      round(out$.near_km[take], 1),
      "km"
    )
    out$.soc_mgc_ha[take] <- out$.near_soc[take]
  }
  out$.near_soc <- NULL
  out$.near_km <- NULL
  out
}

# Nearest donor lookup across years; when every lacking year shares the exact
# same donor coordinate grid, solves the geometry once and reuses it across
# years.
.nld_nearest_by_year <- function(
  lacking_dt,
  d_lon,
  d_lat,
  d_yr,
  d_val,
  val_nm
) {
  u_yrs <- unique(lacking_dt$.year)
  yr_masks <- lapply(u_yrs, \(yr) which(d_yr == yr))
  non_empty <- vapply(yr_masks, \(m) length(m) > 0L, logical(1L))
  if (!any(non_empty)) {
    return(NULL)
  }
  u_yrs <- u_yrs[non_empty]
  yr_masks <- yr_masks[non_empty]
  ref_m <- yr_masks[[1L]]
  ref_lon <- d_lon[ref_m]
  ref_lat <- d_lat[ref_m]
  same_grid <- length(u_yrs) > 1L &&
    all(vapply(
      yr_masks[-1L],
      \(m) identical(d_lon[m], ref_lon) && identical(d_lat[m], ref_lat),
      logical(1L)
    ))
  if (same_grid) {
    u_lack <- unique(lacking_dt[, c(".lon", ".lat"), with = FALSE])
    near <- .nld_nearest_cells(
      tibble::new_tibble(
        list(lon = u_lack$.lon, lat = u_lack$.lat),
        nrow = nrow(u_lack)
      ),
      tibble::new_tibble(
        list(lon = ref_lon, lat = ref_lat),
        nrow = length(ref_lon)
      )
    )
    dt_near <- data.table::data.table(
      .lon = near$lon,
      .lat = near$lat,
      donor_lon = near$donor_lon,
      donor_lat = near$donor_lat,
      fill_km = near$climate_fill_km
    )
    sub_l <- lacking_dt[lacking_dt$.year %in% u_yrs]
    n_idx <- dt_near[sub_l, on = c(".lon", ".lat"), which = TRUE]
    dt_src <- data.table::data.table(
      donor_lon = d_lon,
      donor_lat = d_lat,
      .year = d_yr
    )
    dt_q <- data.table::data.table(
      donor_lon = dt_near$donor_lon[n_idx],
      donor_lat = dt_near$donor_lat[n_idx],
      .year = sub_l$.year
    )
    s_idx <- dt_src[
      dt_q,
      on = c("donor_lon", "donor_lat", ".year"),
      which = TRUE
    ]
    out_list <- rlang::set_names(
      list(
        sub_l$.lon,
        sub_l$.lat,
        sub_l$.year,
        dt_near$fill_km[n_idx],
        d_val[s_idx]
      ),
      c("lon", "lat", ".year", "fill_km", val_nm)
    )
    return(tibble::new_tibble(out_list, nrow = nrow(sub_l)))
  }
  parts <- lapply(seq_along(u_yrs), \(i) {
    yr <- u_yrs[[i]]
    m <- yr_masks[[i]]
    sub_l <- lacking_dt[lacking_dt$.year == yr]
    donors <- tibble::new_tibble(
      rlang::set_names(
        list(d_lon[m], d_lat[m], d_val[m]),
        c("lon", "lat", val_nm)
      ),
      nrow = length(m)
    )
    res <- .nld_nearest_donor(
      tibble::new_tibble(
        list(lon = sub_l$.lon, lat = sub_l$.lat),
        nrow = nrow(sub_l)
      ),
      donors
    )
    res$.year <- rep(yr, nrow(res))
    res
  })
  data.table::rbindlist(parts, use.names = TRUE)
}

# Each lacking cell with the values of its nearest donor cell and the
# distance in `fill_km`; no rows when there is no donor.
.nld_nearest_donor <- function(lacking, donors) {
  if (nrow(donors) == 0L) {
    out <- donors
    out$fill_km <- double()
    return(out)
  }
  nearest <- .nld_nearest_cells(lacking, donors)
  dt_d <- data.table::data.table(lon = donors$lon, lat = donors$lat)
  dt_n <- data.table::data.table(
    lon = nearest$donor_lon,
    lat = nearest$donor_lat
  )
  idx <- dt_d[dt_n, on = c("lon", "lat"), which = TRUE]
  val_cols <- setdiff(names(donors), c("lon", "lat"))
  out_list <- c(
    list(
      lon = nearest$lon,
      lat = nearest$lat,
      fill_km = nearest$climate_fill_km
    ),
    lapply(donors[val_cols], \(v) v[idx])
  )
  tibble::new_tibble(out_list, nrow = nrow(nearest))
}

# The carbon balance in the drivers' join form, its land use mapped to the
# drivers' Cropland/Grassland (crop groups are cropland too); other classes
# (natural, urban) carry no balance row and map to NA.
.nld_carbon_balance <- function(data) {
  cb <- data$carbon_balance
  if (is.null(cb)) {
    cli::cli_abort(
      c(
        "The Meisinger and IMAGE-GNM leaching drivers read the carbon
         balance, and {.code data$carbon_balance} is absent.",
        i = "Supply a gridded {.fn build_carbon_balance} result covering the
             balance years (the balance passes its own
             {.code data$carbon_balance} on), or use
             {.code methods$som_source = \"hwsd\"} for the soil carbon."
      ),
      class = c("whep_n_loss_drivers_carbon_balance", "whep_absent_input")
    )
  }
  cols <- c(
    "lon",
    "lat",
    "land_use",
    "year",
    "stock_mgc_ha",
    "c_input_mgc_ha",
    "area_ha"
  )
  .check_columns(cb, cols, "carbon_balance")
  geo_val <- .nld_polity_values(cb, "carbon_balance")
  check_inputs_supplied(cb, c("soil organic carbon stock" = "stock_mgc_ha"))
  lower <- stringr::str_to_lower(cb$land_use)
  lu <- data.table::fifelse(
    .soc_is_cropland(lower),
    "Cropland",
    data.table::fifelse(lower == "grassland", "Grassland", NA_character_)
  )
  tibble::new_tibble(
    list(
      .lon = round(as.numeric(cb$lon), 2),
      .lat = round(as.numeric(cb$lat), 2),
      .polity = geo_val,
      .year = as.integer(cb$year),
      land_use = lu,
      stock_mgc_ha = cb$stock_mgc_ha,
      c_input_mgc_ha = cb$c_input_mgc_ha,
      area_ha = cb$area_ha
    ),
    nrow = nrow(cb)
  ) |>
    whep_carry_access(cb)
}

# An area-weighted mean, or the plain mean where the classes carry no area.
.nld_area_mean <- function(value, area) {
  ok <- !is.na(value)
  if (sum(area[ok], na.rm = TRUE) > 0) {
    stats::weighted.mean(value[ok], area[ok], na.rm = TRUE)
  } else {
    mean(value[ok])
  }
}

# A row carrying N without a soil carbon stock has no soil organic matter
# class, and is refused. A row without N leaches nothing, so its carbon is
# declared from HWSD's own topsoil carbon (the share's selectable source),
# stamped `zero_n_row`.
.nld_check_som <- function(rows) {
  missing <- is.na(rows$.soc_mgc_ha)
  bad <- missing & !rows$.n_input_t %in% 0
  if (any(bad)) {
    n_t <- signif(sum(rows$.n_input_t[bad], na.rm = TRUE), 6)
    cli::cli_abort(
      c(
        "{sum(bad)} balance row{?s} carrying N {?has/have} no soil organic
         carbon of {?its/their} land use ({n_t} t N).",
        i = "The carbon balance holds no stock of the row's land use in any
             cell of the year; supply one that covers it."
      ),
      class = c("whep_n_loss_drivers_soc", "whep_absent_input")
    )
  }
  out <- rows
  if (any(missing)) {
    out$.soc_source[missing] <- "hwsd_topsoil_oc;zero_n_row"
    out$.soc_mgc_ha[missing] <- out$soc_obs_mgc_ha[missing]
  }
  out
}

# ---- Carbon input of the C:N attenuation --------------------------------------

# The C carried into the soil with the row's inputs (t C per year): the
# crop's own soil carbon input pooled to its commodity balance item on crop
# rows, the carbon balance's grassland input on the grass item. Both regime
# rows of an item take the item's whole C: the balance divides it by the
# item's whole non-SOM N, so both carry the crop's C:N.
.nld_join_c_input <- function(rows, data, years, cb = NULL) {
  crop <- .nld_crop_carbon(data, years)
  cb_all <- cb %||% .nld_carbon_balance(data)
  g_mask <- cb_all$land_use %in% "Grassland" & cb_all$.year %in% years
  cb_grass <- cb_all[g_mask, , drop = FALSE]
  if (nrow(cb_grass) == 0L) {
    grass <- tibble::tibble(
      .lon = double(),
      .lat = double(),
      .polity = character(),
      .year = integer(),
      .grass_c_t = double()
    )
  } else {
    dt_g <- data.table::data.table(
      .lon = cb_grass$.lon,
      .lat = cb_grass$.lat,
      .polity = cb_grass$.polity,
      .year = cb_grass$.year,
      c_t = cb_grass$c_input_mgc_ha * cb_grass$area_ha
    )
    g_agg <- dt_g[,
      lapply(.SD, sum),
      .SDcols = "c_t",
      by = c(".lon", ".lat", ".polity", ".year")
    ]
    grass <- tibble::new_tibble(
      list(
        .lon = g_agg$.lon,
        .lat = g_agg$.lat,
        .polity = g_agg$.polity,
        .year = g_agg$.year,
        .grass_c_t = g_agg$c_t
      ),
      nrow = nrow(g_agg)
    )
  }
  grass_item <- .nld_grass_item()
  out <- rows |>
    .nld_left_join(crop, by = c(".lon", ".lat", ".polity", ".item", ".year")) |>
    .nld_left_join(grass, by = c(".lon", ".lat", ".polity", ".year"))
  no_item <- is.na(out$.item)
  is_grass <- !no_item & out$.item == grass_item
  out$c_input_t <- data.table::fifelse(
    no_item,
    NA_real_,
    data.table::fifelse(is_grass, out$.grass_c_t, out$.crop_c_t)
  )
  out$method_c_input <- data.table::fifelse(
    no_item,
    "no_crop_item",
    data.table::fifelse(
      is.na(out$c_input_t),
      "no_carbon_input",
      data.table::fifelse(
        is_grass,
        "carbon_balance_grassland",
        "soil_carbon_inputs_per_crop"
      )
    )
  )
  out$.crop_c_t <- NULL
  out$.grass_c_t <- NULL
  out |>
    .nld_nearest_grass_c(cb_grass) |>
    .nld_inform_c_input()
}

# A grass row whose cell-polity the carbon balance holds no grassland in
# takes the grassland C input density (Mg C/ha/yr, its area-weighted mean)
# of the nearest cell holding grassland in the same year, stamped with the
# distance (maintainer decision D78, 2026-10-14, as D77 does for the stock).
# The density is carried as `c_input_mgc_ha`: the balance puts it on the
# key's own grass area (.nb_derive_cn_input()), which only the balance knows.
.nld_nearest_grass_c <- function(rows, cb_grass) {
  rows$c_input_mgc_ha <- rep(NA_real_, nrow(rows))
  lacking <- rows$.item %in% .nld_grass_item() & is.na(rows$c_input_t)
  if (!any(lacking) || nrow(cb_grass) == 0L) {
    return(rows)
  }
  dt_d <- data.table::data.table(
    .lon = cb_grass$.lon,
    .lat = cb_grass$.lat,
    .year = cb_grass$.year,
    c_t = cb_grass$c_input_mgc_ha * cb_grass$area_ha,
    area_ha = cb_grass$area_ha
  )
  d_agg <- dt_d[,
    lapply(.SD, sum),
    .SDcols = c("c_t", "area_ha"),
    by = c(".lon", ".lat", ".year")
  ]
  dens_val <- d_agg$c_t / d_agg$area_ha
  fin <- is.finite(dens_val)
  if (!any(fin)) {
    return(rows)
  }
  d_lon <- d_agg$.lon[fin]
  d_lat <- d_agg$.lat[fin]
  d_yr <- d_agg$.year[fin]
  d_val <- dens_val[fin]
  cells <- unique(data.table::data.table(
    .lon = rows$.lon[lacking],
    .lat = rows$.lat[lacking],
    .year = rows$.year[lacking]
  ))
  bound <- .nld_nearest_by_year(cells, d_lon, d_lat, d_yr, d_val, ".density")
  if (is.null(bound) || nrow(bound) == 0L) {
    return(rows)
  }
  filled <- tibble::new_tibble(
    list(
      .lon = bound$lon,
      .lat = bound$lat,
      .year = bound$.year,
      .density = bound$.density,
      .near_km = bound$fill_km
    ),
    nrow = nrow(bound)
  )
  out <- .nld_left_join(rows, filled, by = c(".lon", ".lat", ".year"))
  take <- lacking & !is.na(out$.density)
  if (any(take)) {
    out$c_input_mgc_ha[take] <- out$.density[take]
    out$method_c_input[take] <- paste0(
      "carbon_balance_grassland;nearest_cell_same_land_use=",
      round(out$.near_km[take], 1),
      "km"
    )
  }
  out$.density <- NULL
  out$.near_km <- NULL
  out
}

# A crop row carrying N whose crop has no carbon input in its cell and
# polity keeps no C here (`no_carbon_input`): the balance gives it its
# item's C:N in the polity, else globally (maintainer decision D78,
# 2026-10-14; .nb_derive_cn_input()), and refuses an item with none. The
# count is reported so the fill is never silent.
.nld_inform_c_input <- function(rows) {
  open <- rows$method_c_input == "no_carbon_input" & !rows$.n_input_t %in% 0
  if (any(open)) {
    n_t <- signif(sum(rows$.n_input_t[open], na.rm = TRUE), 6)
    cli::cli_inform(
      "{sum(open)} balance row{?s} carrying N ({n_t} t N) {?has/have} no soil
       carbon input in {?its/their} cell and polity; the balance gives
       {?it/them} the item's polity C:N, stamped.",
      class = "whep_n_loss_drivers_c_input_fill"
    )
  }
  rows
}

# build_soil_carbon_inputs()' per-crop carbon mass, pooled to the commodity
# balance item.
.nld_crop_carbon <- function(data, years) {
  inputs <- data$carbon_inputs %||%
    build_soil_carbon_inputs(
      resolution = "grid",
      years = years,
      data = purrr::compact(list(country_grid = data$country_grid))
    )
  cols <- c(
    "lon",
    "lat",
    "item_prod_code",
    "year",
    "total_c_input_mgc_ha_yr",
    "crop_area_ha"
  )
  .check_columns(inputs, cols, "carbon_inputs")
  geo_val <- .nld_polity_values(inputs, "carbon_inputs")
  check_inputs_supplied(
    inputs,
    c("soil carbon input" = "total_c_input_mgc_ha_yr")
  )
  yr_int <- as.integer(inputs$year)
  in_yr <- yr_int %in% years
  if (!any(in_yr)) {
    return(tibble::tibble(
      .lon = double(),
      .lat = double(),
      .polity = character(),
      .year = integer(),
      .item = integer(),
      .crop_c_t = double()
    ))
  }
  prod_code <- .as_integer_quiet(inputs$item_prod_code[in_yr])
  pc_map <- .lid_prod_cbs()
  m_idx <- match(prod_code, pc_map$item_prod_code)
  keep <- !is.na(m_idx)
  if (!any(keep)) {
    return(tibble::tibble(
      .lon = double(),
      .lat = double(),
      .polity = character(),
      .year = integer(),
      .item = integer(),
      .crop_c_t = double()
    ))
  }
  src <- which(in_yr)[keep]
  dt <- data.table::data.table(
    .lon = round(as.numeric(inputs$lon[src]), 2),
    .lat = round(as.numeric(inputs$lat[src]), 2),
    .polity = geo_val[src],
    .year = yr_int[src],
    .item = pc_map$item_cbs_code[m_idx[keep]],
    c_t = inputs$total_c_input_mgc_ha_yr[src] * inputs$crop_area_ha[src]
  )
  agg <- dt[,
    lapply(.SD, sum),
    .SDcols = "c_t",
    by = c(".lon", ".lat", ".polity", ".year", ".item")
  ]
  tibble::new_tibble(
    list(
      .lon = agg$.lon,
      .lat = agg$.lat,
      .polity = agg$.polity,
      .year = agg$.year,
      .item = agg$.item,
      .crop_c_t = agg$c_t
    ),
    nrow = nrow(agg)
  ) |>
    whep_carry_access(inputs)
}

# ---- Root-zone depth ----------------------------------------------------------

# The root-zone depth (cm) of each row. Under the FAO-56 points it is the
# maximum effective rooting depth Zr of FAO-56 Table 22 (Allen et al. 1998,
# fao56_root_depth) of the row's production items, pooled by WHEP's own
# hectares of each in the row's water regime, the rule the irrigation depth
# of a pooled item follows. "by_regime" takes the upper end of each range on
# rainfed rows and the lower end on irrigated rows. Table 22, footnote 1:
# "The smaller values for Zr may be used for irrigation scheduling and the
# larger values for modeling soil water stress or for rainfed conditions."
# The footnote names a purpose (scheduling), not a shallower irrigated root
# system, so the lower end on irrigated rows is a provisional reading;
# "upper" applies the modelling end to both regimes. An item whose
# production items hold no hectares in the regime takes the plain mean over
# them, stamped. A row without a crop item takes the HWSD topsoil depth.
.nld_join_root_depth <- function(rows, data, years, point) {
  if (point %in% c("topsoil_30cm", "top_1m")) {
    depth <- if (point == "topsoil_30cm") {
      .n_constant("root_depth_topsoil_cm")
    } else {
      100 * .n_constant("image_gnm_tawc_depth_m")
    }
    n <- nrow(rows)
    out <- rows
    out$root_depth_cm <- rep(depth, n)
    out$method_root_depth <- rep(paste0("fixed_", point), n)
    return(out)
  }
  prod <- .nld_prod_root_depth(point)
  topsoil <- .n_constant("root_depth_topsoil_cm")
  out <- rows |>
    .nld_left_join(
      .nld_pooled_root_depth(prod, data, years),
      by = c(".lon", ".lat", ".polity", ".item", ".year", "water_regime")
    ) |>
    .nld_left_join(
      .nld_item_root_depth(prod),
      by = c(".item", "water_regime")
    )
  no_item <- is.na(out$.item)
  has_pooled <- !no_item & !is.na(out$.pooled_cm)
  has_item <- !no_item & !has_pooled & !is.na(out$.item_cm)
  out$root_depth_cm <- data.table::fifelse(
    no_item,
    topsoil,
    data.table::fifelse(has_pooled, out$.pooled_cm, out$.item_cm)
  )
  pfx <- paste0("fao56_", point)
  out$method_root_depth <- data.table::fifelse(
    no_item,
    "no_crop_item_topsoil_30cm",
    data.table::fifelse(
      has_pooled,
      data.table::fifelse(out$.pooled_proxy, paste0(pfx, ";proxy"), pfx),
      data.table::fifelse(
        has_item,
        data.table::fifelse(
          out$.item_proxy,
          paste0(pfx, ";proxy;unweighted_no_regime_area"),
          paste0(pfx, ";unweighted_no_regime_area")
        ),
        NA_character_
      )
    )
  )
  out <- .nld_check_root_depth(out, topsoil)
  out$.pooled_cm <- NULL
  out$.pooled_proxy <- NULL
  out$.item_cm <- NULL
  out$.item_proxy <- NULL
  out
}

# Per production item and water regime, the depth (cm) of the chosen point
# of its Table 22 range, and whether the row is a stated proxy.
.nld_prod_root_depth <- function(point) {
  table <- whep::fao56_root_depth |>
    dplyr::filter(
      .data$method_root_depth != "none",
      !is.na(.data$depth_min_m),
      !is.na(.data$depth_max_m)
    ) |>
    dplyr::transmute(
      item_prod_code = .as_integer_quiet(.data$item_prod_code),
      min_cm = 100 * .data$depth_min_m,
      max_cm = 100 * .data$depth_max_m,
      proxy = .data$method_root_depth == "proxy"
    )
  rainfed <- switch(
    point,
    by_regime = table$max_cm,
    midpoint = (table$min_cm + table$max_cm) / 2,
    upper = table$max_cm,
    lower = table$min_cm
  )
  irrigated <- switch(
    point,
    by_regime = table$min_cm,
    midpoint = (table$min_cm + table$max_cm) / 2,
    upper = table$max_cm,
    lower = table$min_cm
  )
  dplyr::bind_rows(
    dplyr::mutate(table, water_regime = "rainfed", depth_cm = .env$rainfed),
    dplyr::mutate(table, water_regime = "irrigated", depth_cm = .env$irrigated)
  ) |>
    dplyr::select("item_prod_code", "water_regime", "depth_cm", "proxy")
}

# The depth of each cell's commodity balance item and water regime, pooled
# over its production items by WHEP's hectares of each in that regime.
.nld_pooled_root_depth <- function(prod, data, years) {
  areas <- data$regime_areas %||%
    .sci_engine_crops(
      years,
      data$country_grid %||% .sci_read_country_grid(geographic_key = "polity")
    )
  if (!rlang::has_name(areas, "polity_code")) {
    areas <- .nb_enter_polity(areas)$data
  }
  checked <- .nld_check_areas(areas)
  in_yr <- checked$year %in% years
  empty <- tibble::tibble(
    .lon = double(),
    .lat = double(),
    .polity = character(),
    .item = integer(),
    .year = integer(),
    water_regime = character(),
    .pooled_cm = double(),
    .pooled_proxy = logical()
  )
  if (!any(in_yr)) {
    return(whep_carry_access(empty, areas))
  }
  chk <- checked[in_yr, , drop = FALSE]
  p_rf <- prod[prod$water_regime == "rainfed", , drop = FALSE]
  p_ir <- prod[prod$water_regime == "irrigated", , drop = FALSE]
  rf_part <- .nld_regime_depth_part(chk, "rainfed_ha", "rainfed", p_rf)
  ir_part <- .nld_regime_depth_part(chk, "irrigated_ha", "irrigated", p_ir)
  parts <- purrr::compact(list(rf_part, ir_part))
  if (length(parts) == 0L) {
    return(whep_carry_access(empty, areas))
  }
  dt <- data.table::rbindlist(parts, use.names = TRUE)
  agg <- dt[,
    lapply(.SD, sum),
    .SDcols = c("dw", "w", "prx"),
    by = c(".lon", ".lat", ".polity", ".item", ".year", "water_regime")
  ]
  tibble::new_tibble(
    list(
      .lon = agg$.lon,
      .lat = agg$.lat,
      .polity = agg$.polity,
      .item = agg$.item,
      .year = agg$.year,
      water_regime = agg$water_regime,
      .pooled_cm = agg$dw / agg$w,
      .pooled_proxy = agg$prx > 0L
    ),
    nrow = nrow(agg)
  ) |>
    whep_carry_access(areas)
}

.nld_check_areas <- function(areas) {
  .check_columns(areas, .lid_area_cols(), "regime_areas")
  key <- c("lon", "lat", "polity_code", "item_prod_code", "year")
  out <- tibble::new_tibble(
    list(
      lon = round(as.numeric(areas$lon), 2),
      lat = round(as.numeric(areas$lat), 2),
      polity_code = as.character(areas$polity_code),
      item_prod_code = .as_integer_quiet(areas$item_prod_code),
      year = as.integer(areas$year),
      rainfed_ha = as.numeric(areas$rainfed_ha),
      irrigated_ha = as.numeric(areas$irrigated_ha)
    ),
    nrow = nrow(areas)
  )
  .lid_check_area_values(out)
  if (nrow(out) > 0L) {
    dt <- data.table::as.data.table(out)
    if (anyDuplicated(dt, by = key) > 0L) {
      dt <- dt[,
        lapply(.SD, sum),
        .SDcols = c("rainfed_ha", "irrigated_ha"),
        by = key
      ]
      out <- tibble::new_tibble(as.list(dt), nrow = nrow(dt))
    }
  }
  pc_map <- .lid_prod_cbs()
  out$item_cbs_code <- pc_map$item_cbs_code[
    match(out$item_prod_code, pc_map$item_prod_code)
  ]
  .lid_drop_unbalanced(out)
}

.nld_regime_depth_part <- function(chk, ha_col, regime, prod_sub) {
  w <- chk[[ha_col]]
  pos <- !is.na(w) & w > 0
  if (!any(pos)) {
    return(NULL)
  }
  idx <- which(pos)
  m <- match(chk$item_prod_code[idx], prod_sub$item_prod_code)
  keep <- !is.na(m)
  if (!any(keep)) {
    return(NULL)
  }
  src <- idx[keep]
  pm <- m[keep]
  w_k <- w[src]
  data.table::data.table(
    .lon = chk$lon[src],
    .lat = chk$lat[src],
    .polity = as.character(chk$polity_code[src]),
    .item = chk$item_cbs_code[src],
    .year = chk$year[src],
    water_regime = rep(regime, length(src)),
    dw = prod_sub$depth_cm[pm] * w_k,
    w = w_k,
    prx = as.integer(prod_sub$proxy[pm])
  )
}

# The plain mean depth over a commodity balance item's production items.
.nld_item_root_depth <- function(prod) {
  prod |>
    dplyr::inner_join(
      .lid_prod_cbs(),
      by = "item_prod_code",
      relationship = "many-to-many"
    ) |>
    dplyr::rename(.item = "item_cbs_code") |>
    dplyr::summarise(
      .item_cm = mean(.data$depth_cm),
      .item_proxy = any(.data$proxy),
      .by = c(".item", "water_regime")
    )
}

# A crop row carrying N whose item has no Table 22 depth has no root zone,
# and is refused. One without N leaches nothing and takes the topsoil depth,
# stamped.
.nld_check_root_depth <- function(rows, topsoil) {
  missing <- is.na(rows$root_depth_cm)
  bad <- missing & !rows$.n_input_t %in% 0
  if (any(bad)) {
    items <- sort(unique(rows$.item[bad]))
    cli::cli_abort(
      c(
        "{sum(bad)} balance row{?s} carrying N {?has/have} no root-zone
         depth.",
        i = "Commodity balance items no {.code whep::fao56_root_depth} row
             covers: {.val {items}}."
      ),
      class = c("whep_n_loss_drivers_root_depth", "whep_absent_input")
    )
  }
  out <- rows
  if (any(missing)) {
    out$root_depth_cm[missing] <- topsoil
    out$method_root_depth[missing] <- "no_fao56_row_zero_n_topsoil_30cm"
  }
  out
}

# ---- IMAGE-GNM layers -----------------------------------------------------------

# IMAGE-GNM's surface runoff fraction and median slope (read_image_gnm_runoff()).
.nld_join_gnm_runoff <- function(rows, cells, data) {
  cols <- c("surface_runoff_fraction", "slope_m_per_km")
  layer <- data$image_gnm_runoff %||% read_image_gnm_runoff()
  .check_columns(layer, c("lon", "lat", cols), "image_gnm_runoff")
  check_inputs_supplied(layer, c("surface runoff fraction" = cols[[1]]))
  nf <- layer[c("lon", "lat", cols)] |>
    whep_carry_access(layer) |>
    .nld_nearest_fill(cells, cols, "IMAGE-GNM runoff")
  filled <- tibble::new_tibble(
    list(
      .lon = nf$lon,
      .lat = nf$lat,
      surface_runoff_fraction = nf$surface_runoff_fraction,
      slope_m_per_km = nf$slope_m_per_km,
      method_image_gnm_runoff = paste0(
        "image_gnm_supplement",
        .nld_fill_field(nf$fill_km, "nearest_image_gnm_cell")
      )
    ),
    nrow = nrow(nf)
  ) |>
    whep_carry_access(nf)
  .nld_left_join(rows, filled, by = c(".lon", ".lat"))
}

# The year's CRU mean annual temperature of the cell, from the climate the
# moisture regime read (a cell off CRU's land mask takes its nearest CRU land
# cell's, as its class does).
.nld_join_temperature <- function(rows, cells, years, data, spec) {
  climate <- data$.cru_climate %||% .cmr_source_climate(data, spec)
  check_inputs_supplied(
    climate$table,
    c("prec_mm", "pet_mm"),
    details = c(i = "Supply annual totals in mm per year.")
  )
  temp <- .nld_fill_temperature(climate$table, cells, years)
  out <- .nld_left_join(rows, temp, by = c(".lon", ".lat", ".year"))
  missing <- is.na(out$temp_c_annual_mean)
  if (any(missing)) {
    cli::cli_abort(
      "{sum(missing)} balance row{?s} {?has/have} no CRU mean annual
       temperature in {?its/their} year.",
      class = c("whep_n_loss_drivers_temperature", "whep_absent_input")
    )
  }
  out
}

# Fast data.table + .nld_nearest_cells equivalent of .cmr_nearest_climate()
# restricted to the `mat_c` column needed by IMAGE-GNM, preserving exact
# multi-variable donor selection and tie-breaking.
.nld_fill_temperature <- function(table, cells, years) {
  clim_cols <- .moisture_climate_cols()
  dt_cells <- unique(data.table::data.table(
    lon = round(as.numeric(cells$lon), 2),
    lat = round(as.numeric(cells$lat), 2)
  ))
  dt_t <- data.table::data.table(
    lon = round(as.numeric(table$lon), 2),
    lat = round(as.numeric(table$lat), 2),
    year = as.integer(table$year)
  )
  n_t <- nrow(dt_t)
  for (col in clim_cols) {
    dt_t[[paste0(col, "_n")]] <- as.integer(!is.na(table[[col]]))
  }
  dt_t[["n_rows"]] <- rep(1L, n_t)
  n_years <- data.table::uniqueN(dt_t$year)
  cnt_cols <- c(paste0(clim_cols, "_n"), "n_rows")
  cov_dt <- dt_t[, lapply(.SD, sum), .SDcols = cnt_cols, by = c("lon", "lat")]
  has_dup_yr <- anyDuplicated(dt_t, by = c("lon", "lat", "year")) > 0L
  if (has_dup_yr) {
    uy <- unique(dt_t[, c("lon", "lat", "year"), with = FALSE])
    uy[["n_uy"]] <- rep(1L, nrow(uy))
    uy_cnt <- uy[, lapply(.SD, sum), .SDcols = "n_uy", by = c("lon", "lat")]
    uy_idx <- uy_cnt[cov_dt, on = c("lon", "lat"), which = TRUE]
    years_full <- uy_cnt$n_uy[uy_idx] == n_years
  } else {
    years_full <- cov_dt$n_rows == n_years
  }
  cov_idx <- cov_dt[dt_cells, on = c("lon", "lat"), which = TRUE]
  lack_cols <- lapply(clim_cols, \(col) {
    cnt <- cov_dt[[paste0(col, "_n")]][cov_idx]
    has_var <- !is.na(cnt) & cnt > 0L
    data.table::fifelse(has_var, "", paste0("+", col))
  })
  lack_key <- sub("^\\+", "", do.call(paste0, lack_cols))
  lacks_mat <- nzchar(lack_key) & grepl("(^|\\+)mat_c($|\\+)", lack_key)
  own_cells <- dt_cells[!lacks_mat]
  t_yr_mask <- dt_t$year %in% years
  dt_mat_yr <- data.table::data.table(
    lon = dt_t$lon[t_yr_mask],
    lat = dt_t$lat[t_yr_mask],
    year = dt_t$year[t_yr_mask],
    mat_c = table$mat_c[t_yr_mask]
  )
  own_temp <- if (nrow(own_cells) > 0L && nrow(dt_mat_yr) > 0L) {
    dt_mat_yr[own_cells, on = c("lon", "lat"), nomatch = NULL]
  } else {
    dt_mat_yr[integer(0L)]
  }
  filled_parts <- list()
  unique_keys <- unique(lack_key[nzchar(lack_key)])
  if (length(unique_keys) > 0L) {
    donor_lists <- lapply(unique_keys, \(key) {
      vars <- stringr::str_split_1(key, "\\+")
      ok_d <- years_full
      for (v in vars) {
        ok_d <- ok_d & (cov_dt[[paste0(v, "_n")]] == cov_dt$n_rows)
      }
      d_sub <- cov_dt[ok_d, c("lon", "lat"), with = FALSE]
      data.table::setorderv(d_sub, c("lon", "lat"))
      d_sub
    })
    donorless <- vapply(donor_lists, \(d) nrow(d) == 0L, logical(1L))
    if (any(donorless)) {
      vars <- unique(unlist(lapply(
        unique_keys[donorless],
        \(k) stringr::str_split_1(k, "\\+")
      )))
      cli::cli_abort(
        c(
          "No cell of the climate table holds {.field {vars}} in every year read
           to lend it to a cell without it.",
          i = "Every variable a cell lacks needs a cell with the full record."
        ),
        class = c("whep_moisture_regime_no_donor", "whep_absent_input")
      )
    }
    for (k_i in seq_along(unique_keys)) {
      key <- unique_keys[[k_i]]
      if (!grepl("(^|\\+)mat_c($|\\+)", key)) {
        next
      }
      grp_cells <- dt_cells[lack_key == key]
      donors_k <- donor_lists[[k_i]]
      near <- .nld_nearest_cells(
        tibble::new_tibble(
          list(lon = grp_cells$lon, lat = grp_cells$lat),
          nrow = nrow(grp_cells)
        ),
        tibble::new_tibble(
          list(lon = donors_k$lon, lat = donors_k$lat),
          nrow = nrow(donors_k)
        )
      )
      dt_near <- data.table::data.table(
        lon = near$lon,
        lat = near$lat,
        donor_lon = near$donor_lon,
        donor_lat = near$donor_lat
      )
      dt_src <- data.table::data.table(
        donor_lon = dt_mat_yr$lon,
        donor_lat = dt_mat_yr$lat,
        year = dt_mat_yr$year,
        mat_c = dt_mat_yr$mat_c
      )
      copied <- dt_src[
        dt_near,
        on = c("donor_lon", "donor_lat"),
        nomatch = NULL,
        allow.cartesian = TRUE
      ]
      copied[, c("donor_lon", "donor_lat") := NULL]
      filled_parts[[length(filled_parts) + 1L]] <- copied
    }
  }
  all_temp <- data.table::rbindlist(
    c(list(own_temp), filled_parts),
    use.names = TRUE
  )
  all_temp <- unique(all_temp)
  tibble::new_tibble(
    list(
      .lon = all_temp$lon,
      .lat = all_temp$lat,
      .year = all_temp$year,
      temp_c_annual_mean = all_temp$mat_c
    ),
    nrow = nrow(all_temp)
  )
}
