#' @title Typologies of Josette
#'
#' @description
#' Typologies of provinces in Spain based on nitrogen (N) production
#' data of crops and livestock, considering multiple data inputs and
#' producing classification maps and data frames.
#'
#' @param make_map If TRUE a map of the typologies will be created.
#'
#' @param shapefile_path Optional path to a Natural Earth 10m admin-1
#'   states/provinces shapefile. When `NULL` (default) the layer is
#'   downloaded from <https://www.naturalearthdata.com> on first use and
#'   cached locally; set `options(whep.provinces_shapefile = )` to point at
#'   an existing copy instead.
#'
#' @param map_year The year for which the typology map is created.
#'
#' @param example If `TRUE`, return a small example output without reading the
#'   remote inputs or the Natural Earth layer. Default is `FALSE`. The example
#'   output carries the three data elements only, not the `df_inputs_plots`
#'   plot, so that it needs no plotting package.
#'
#' @return A named list with `typologies_df` (the typology classification per
#'   year and province), `n_input_df` (the N soil inputs the classification
#'   read), `imported_feed_share_df` (the imported-feed share per year and
#'   province) and `df_inputs_plots` (a `ggplot` of N inputs by typology).
#'
#' @export
#'
#' @examples
#' create_typologies_of_josette(example = TRUE)$typologies_df
create_typologies_of_josette <- function(
  make_map = TRUE,
  shapefile_path = NULL,
  map_year = 1980,
  example = FALSE
) {
  if (example) {
    return(.example_typologies_josette())
  }
  rlang::check_installed(
    if (make_map) c("sf", "ggplot2") else "ggplot2",
    "to build Josette's Spanish typologies and plots."
  )
  if (make_map) {
    shapefile_path <- .provinces_shapefile(shapefile_path)
  }

  # Load datasets
  data <- .load_inputs_josette(if (make_map) shapefile_path else NULL)

  consumption <- .calculate_consumption_prod(data$grafs_prod_destiny_git)
  food_consumption_df <- consumption$food_consumption
  production_df <- consumption$production

  crop_feed <- .calculate_crop_prod_feed(
    data$grafs_prod_destiny_git
  )
  cropland_prod_df <- crop_feed$cropland_prod
  animal_ingestion_df <- crop_feed$animal_ingestion

  intensive_list <- .calculate_imported_feed(
    data$Livestock_Prod_ygps,
    data$livestock_units,
    data$NPP_ygpit,
    data$PIE_FullDestinies_FM,
    data$grafs_prod_destiny_git
  )

  seminatural_df <- .calculate_natural_feed_share(
    data$grafs_prod_destiny_git
  )
  feed_domestic_df <- .calculate_feed_domestic_share(
    data$PIE_FullDestinies_FM,
    intensive_list$lu_totals,
    data$codes_coefs_item,
    data$biomass_coefs
  )
  manure_share_df <- .calculate_manure_share(data$n_input_df)

  by_yp <- c("Year", "Province_name")
  typ_dt <- .typo_slice_dt(
    food_consumption_df,
    names(food_consumption_df)
  )
  join_list <- list(
    production_df,
    cropland_prod_df,
    animal_ingestion_df,
    intensive_list$livestock_density_df,
    intensive_list$imported_feed_share_df,
    seminatural_df,
    feed_domestic_df,
    manure_share_df
  )
  for (rhs in join_list) {
    rhs_dt <- .typo_slice_dt(rhs, names(rhs))
    typ_dt <- .typo_dt_left_join(typ_dt, rhs_dt, by_yp)
  }
  typologies_df <- .typo_dt_to_tbl(
    typ_dt,
    food_consumption_df,
    production_df,
    cropland_prod_df,
    animal_ingestion_df,
    intensive_list$livestock_density_df,
    intensive_list$imported_feed_share_df,
    seminatural_df,
    feed_domestic_df,
    manure_share_df
  )

  typologies_df <- .assign_typologies(typologies_df)
  typologies_df <- .typo_dt_to_tbl(
    unique(.typo_slice_dt(
      typologies_df,
      c("Year", "Province_name", "Typology")
    )),
    typologies_df
  )

  if (make_map) {
    .create_typologies_map_josette(typologies_df, shapefile_path, map_year)
  }

  df_inputs_plots <- .create_bar_plots_inputs(
    typologies_df = typologies_df,
    n_input_df = data$n_input_df,
    imported_feed_share_df = feed_domestic_df
  )

  list(
    typologies_df = typologies_df,
    n_input_df = data$n_input_df,
    imported_feed_share_df = intensive_list$imported_feed_share_df,
    df_inputs_plots = df_inputs_plots
  )
}

#' @title Load input datasets -------------------------------------------------
#' @description Loads all necessary datasets, including shapefiles for
#' Spanish provinces.
#' @param shapefile_path The local path where the input data are located.
#' @keywords internal
#' @noRd
.load_inputs_josette <- function(shapefile_path = NULL) {
  list(
    Livestock_Prod_ygps = whep_read_file("livestock_prod_ygps"),
    livestock_units = whep_read_file("livestock_units"),
    codes_coefs_item = whep_read_file("codes_coefs_items_full"),
    NPP_ygpit = whep_read_file("npp_ygpit"),
    grafs_prod_destiny_git = .grafs_prod_destiny_legacy(),
    PIE_FullDestinies_FM = whep_read_file("pie_full_destinies_fm"),
    biomass_coefs = whep::biomass_coefs,
    sf_provinces_spain = if (!is.null(shapefile_path)) {
      .read_spain_provinces(shapefile_path)
    },
    # N soil inputs are computed by the package rather than read from a
    # precomputed file, so they follow the current n_balance pin (including
    # the corrected Excreta) instead of a frozen snapshot.
    n_input_df = create_n_soil_inputs() |>
      dplyr::rename(
        Year = year,
        Province_name = province_name,
        Box = box,
        MgN_dep = deposition,
        MgN_fix = fixation,
        MgN_syn = synthetic,
        MgN_manure = manure,
        MgN_urban = urban
      )
  )
}

#' @title Calculate food consumption and total production----------------------
#' @description Calculated N from food consumption and agricultural
#' production per province and year.
#' @param grafs_prod_destiny_git Data frame containing nitrogen data by
#' destiny and box.
#' @return A list with two tibbles: 'food_consumption' and 'production'.
#' @keywords internal
#' @noRd
.calculate_consumption_prod <- function(grafs_prod_destiny_git) {
  prod_dests <- c("Food", "Feed", "Other_uses", "Export", "Import")
  ds <- grafs_prod_destiny_git[["Destiny"]]
  keep <- which(ds %in% prod_dests)
  if (length(keep) == 0L) {
    yr0 <- grafs_prod_destiny_git[["Year"]][0L]
    pr0 <- grafs_prod_destiny_git[["Province_name"]][0L]
    m0 <- double(0L)
    return(list(
      food_consumption = whep_carry_access(
        tibble::tibble(
          Year = yr0,
          Province_name = pr0,
          Food_Consumption_MgN = m0
        ),
        grafs_prod_destiny_git
      ),
      production = whep_carry_access(
        tibble::tibble(
          Year = yr0,
          Province_name = pr0,
          Production_MgN = m0
        ),
        grafs_prod_destiny_git
      )
    ))
  }

  ds_k <- ds[keep]
  mgn_k <- as.double(grafs_prod_destiny_git[["MgN"]][keep])
  is_food <- ds_k == "Food"
  is_imp <- ds_k == "Import"
  dt <- data.table::setDT(list(
    Year = grafs_prod_destiny_git[["Year"]][keep],
    Province_name = grafs_prod_destiny_git[["Province_name"]][keep],
    food_mgn = data.table::fifelse(is_food, mgn_k, NA_real_),
    n_food = as.integer(is_food),
    pos_mgn = data.table::fifelse(is_imp, 0, mgn_k),
    imp_mgn = data.table::fifelse(is_imp, mgn_k, 0)
  ))
  agg <- dt[,
    lapply(.SD, sum, na.rm = TRUE),
    by = c("Year", "Province_name"),
    .SDcols = c("food_mgn", "n_food", "pos_mgn", "imp_mgn")
  ]
  data.table::setorderv(agg, c("Year", "Province_name"))

  f_mask <- agg[["n_food"]] > 0L
  food_consumption <- whep_carry_access(
    tibble::new_tibble(
      list(
        Year = agg[["Year"]][f_mask],
        Province_name = agg[["Province_name"]][f_mask],
        Food_Consumption_MgN = agg[["food_mgn"]][f_mask]
      ),
      nrow = sum(f_mask)
    ),
    grafs_prod_destiny_git
  )

  production <- whep_carry_access(
    tibble::new_tibble(
      list(
        Year = agg[["Year"]],
        Province_name = agg[["Province_name"]],
        Production_MgN = agg[["pos_mgn"]] - agg[["imp_mgn"]]
      ),
      nrow = nrow(agg)
    ),
    grafs_prod_destiny_git
  )

  list(
    food_consumption = food_consumption,
    production = production
  )
}

#' @title Calculate Crop Production and Animal Feed Ingestion------------------
#' @description Calculates total cropland N production and N ingested by animals
#' @param grafs_prod_destiny_git Data frame containing N data by destiny and box
#' @return A list with two tibbles: 'cropland_prod' and 'animal_ingestion'.
#' @keywords internal
#' @noRd
.calculate_crop_prod_feed <- function(grafs_prod_destiny_git) {
  prod_dests <- c("Food", "Feed", "Other_uses", "Export", "Import")
  bx <- grafs_prod_destiny_git[["Box"]]
  ds <- grafs_prod_destiny_git[["Destiny"]]

  # Cropland production
  crop_keep <- which(!is.na(bx) & bx == "Cropland" & ds %in% prod_dests)
  if (length(crop_keep) == 0L) {
    cropland_prod <- whep_carry_access(
      tibble::tibble(
        Year = grafs_prod_destiny_git[["Year"]][0L],
        Province_name = grafs_prod_destiny_git[["Province_name"]][0L],
        Cropland_Production_MgN = double(0L)
      ),
      grafs_prod_destiny_git
    )
  } else {
    is_imp <- ds[crop_keep] == "Import"
    cm <- as.double(grafs_prod_destiny_git[["MgN"]][crop_keep])
    c_dt <- data.table::setDT(list(
      Year = grafs_prod_destiny_git[["Year"]][crop_keep],
      Province_name = grafs_prod_destiny_git[["Province_name"]][crop_keep],
      pos_mgn = data.table::fifelse(is_imp, 0, cm),
      imp_mgn = data.table::fifelse(is_imp, cm, 0)
    ))
    c_agg <- c_dt[,
      lapply(.SD, sum, na.rm = TRUE),
      by = c("Year", "Province_name"),
      .SDcols = c("pos_mgn", "imp_mgn")
    ]
    data.table::setorderv(c_agg, c("Year", "Province_name"))
    cropland_prod <- whep_carry_access(
      tibble::new_tibble(
        list(
          Year = c_agg[["Year"]],
          Province_name = c_agg[["Province_name"]],
          Cropland_Production_MgN = c_agg[["pos_mgn"]] - c_agg[["imp_mgn"]]
        ),
        nrow = nrow(c_agg)
      ),
      grafs_prod_destiny_git
    )
  }

  # Animal ingestion (Feed)
  feed_keep <- which(!is.na(ds) & ds == "Feed")
  animal_ingestion <- .typo_sum_by(
    grafs_prod_destiny_git,
    by_cols = c("Year", "Province_name"),
    sum_cols = "MgN",
    out_names = "Animal_Ingestion_MgN",
    keep = feed_keep
  )

  list(
    cropland_prod = cropland_prod,
    animal_ingestion = animal_ingestion
  )
}

#' @title Decision: Livestock density > 1 LU/ha UAA & >33% animal feed
#' from imports
#'
#' @description
#' Calculates livestock unit totals, livestock density per UAA (Utilized
#' Agricultural Area), and the share of imported feed at the province level.
#'
#' @param livestock_df A data frame containing livestock production per year
#' and province.
#' @param livestock_units_df A data frame with livestock unit (LU) coefficients
#' for different categories.
#' @param npp_df A data frame with net primary production (NPP) and agricultural
#'  area (UAA) data.
#' @param feed_df A data frame containing feed data including import, export,
#' and production.
#' @param destiny_df A data frame from GRAFS showing nitrogen fluxes by
#' destination and box.
#'
#' @return A list containing LU per province and year, Livestock Density,
#' share of imported feed
#' @keywords internal
#' @noRd
.calculate_imported_feed <- function(
  livestock_df,
  livestock_units_df,
  npp_df,
  feed_df,
  destiny_df
) {
  lu_coefs <- .prepare_lu_coefs(livestock_units_df)
  lu_detailed <- .calculate_lu_totals(livestock_df, lu_coefs)
  lu_totals <- .aggregate_lu_totals(lu_detailed)
  area_uaa <- .aggregate_area_aa(npp_df)
  livestock_density_df <- .calculate_livestock_density(lu_totals, area_uaa)

  feed_import_by_province <- .calculate_feed_import_share(feed_df, lu_totals)

  ds <- destiny_df[["Destiny"]]
  bx <- destiny_df[["Box"]]
  dom_keep <- which(!is.na(ds) & ds == "Feed" & !is.na(bx) & bx == "Cropland")
  domestic_feed_by_province <- .typo_sum_by(
    destiny_df,
    by_cols = c("Year", "Province_name"),
    sum_cols = "MgN",
    out_names = "Domestic_feed_MgN",
    keep = dom_keep
  )

  imported_feed_share_df <- .calculate_imported_feed_share(
    feed_import_by_province,
    domestic_feed_by_province
  )

  list(
    lu_totals = lu_totals,
    livestock_density_df = livestock_density_df,
    imported_feed_share_df = imported_feed_share_df
  )
}

#' @title Decision: >50% animal feed from Semi-natural agroecosystems
#' @description Calculates the share of feed N that comes from semi-natural
#' agroecosystems.
#' @param destiny_df Data frame of N data by destiny and box.
#' @return A tibble with 'Year', 'Province_name', and 'SemiNatural_feed_share'.
#' @keywords internal
#' @noRd
.calculate_natural_feed_share <- function(destiny_df) {
  ds <- destiny_df[["Destiny"]]
  keep <- which(!is.na(ds) & ds == "Feed")
  if (length(keep) == 0L) {
    empty <- tibble::tibble(
      Year = destiny_df[["Year"]][0L],
      Province_name = destiny_df[["Province_name"]][0L],
      SemiNatural_feed_MgN = double(0L),
      Total_feed_MgN = double(0L),
      SemiNatural_feed_share = double(0L)
    )
    return(whep_carry_access(empty, destiny_df))
  }

  bx <- destiny_df[["Box"]][keep]
  is_semi <- !is.na(bx) & bx == "Semi_natural_agroecosystems"
  mgn <- as.double(destiny_df[["MgN"]][keep])
  dt <- data.table::setDT(list(
    Year = destiny_df[["Year"]][keep],
    Province_name = destiny_df[["Province_name"]][keep],
    SemiNatural_feed_MgN = data.table::fifelse(is_semi, mgn, NA_real_),
    Total_feed_MgN = mgn,
    n_semi = as.integer(is_semi)
  ))
  agg <- dt[,
    lapply(.SD, sum, na.rm = TRUE),
    by = c("Year", "Province_name"),
    .SDcols = c("SemiNatural_feed_MgN", "Total_feed_MgN", "n_semi")
  ]
  agg <- agg[agg[["n_semi"]] > 0L, ]
  if (nrow(agg) > 0L) {
    data.table::setorderv(agg, c("Year", "Province_name"))
  }
  out <- tibble::new_tibble(
    list(
      Year = agg[["Year"]],
      Province_name = agg[["Province_name"]],
      SemiNatural_feed_MgN = agg[["SemiNatural_feed_MgN"]],
      Total_feed_MgN = agg[["Total_feed_MgN"]],
      SemiNatural_feed_share = .typo_safe_div(
        agg[["SemiNatural_feed_MgN"]],
        agg[["Total_feed_MgN"]]
      )
    ),
    nrow = nrow(agg)
  )
  whep_carry_access(out, destiny_df)
}

#' @title Decision: >25% animal feed from local crop ---------------------------
#' @description Calculate domestic feed supply by province.
#' @param feed_df Data frame of feed data (PIE_FullDestinies_FM).
#' @param lu_df Data frame with livestock unit totals per province and year.
#' @return A tibble with domestic feed share.
#' @keywords internal
#' @noRd
.calculate_feed_domestic_share <- function(
  feed_df,
  lu_df,
  codes_coefs_item,
  biomass_coefs
) {
  # Filter relevant feed rows before joining biomass coefficients
  el <- feed_df[["Element"]]
  ds <- feed_df[["Destiny"]]
  keep <- which(
    el %in% c("Production", "Export", "Import") & !is.na(ds) & ds == "Feed"
  )

  if (length(keep) == 0L) {
    f_yr <- data.table::setDT(list(
      Year = feed_df[["Year"]][0L],
      Production = double(0L),
      Export = double(0L),
      Import = double(0L)
    ))
  } else {
    f_dt <- .typo_slice_dt(
      feed_df,
      c("Year", "Item", "Element", "Value_destiny"),
      keep = keep
    )
    cc_dt <- .typo_slice_dt(codes_coefs_item, c("item", "Name_biomass"))
    data.table::setnames(cc_dt, "item", "Item")
    bc_dt <- .typo_slice_dt(
      biomass_coefs,
      c("Name_biomass", "Product_kgDM_kgFM", "Product_kgN_kgDM")
    )
    f_dt <- .typo_dt_left_join(f_dt, cc_dt, "Item")
    f_dt <- .typo_dt_left_join(f_dt, bc_dt, "Name_biomass")

    val_n <- as.double(f_dt[["Value_destiny"]]) *
      f_dt[["Product_kgDM_kgFM"]] *
      f_dt[["Product_kgN_kgDM"]]
    f_el <- f_dt[["Element"]]
    sum_dt <- data.table::setDT(list(
      Year = f_dt[["Year"]],
      Production = data.table::fifelse(f_el == "Production", val_n, 0),
      Export = data.table::fifelse(f_el == "Export", val_n, 0),
      Import = data.table::fifelse(f_el == "Import", val_n, 0)
    ))
    f_yr <- sum_dt[,
      lapply(.SD, sum, na.rm = TRUE),
      by = "Year",
      .SDcols = c("Production", "Export", "Import")
    ]
  }

  lu_dt <- .typo_slice_dt(lu_df, c("Year", "Province_name", "LU_total"))
  lu_yr <- lu_dt[,
    lapply(.SD, sum, na.rm = TRUE),
    by = "Year",
    .SDcols = "LU_total"
  ]

  yr_vec <- lu_dt[["Year"]]
  m_lu <- match(yr_vec, lu_yr[["Year"]])
  m_f <- match(yr_vec, f_yr[["Year"]])
  lu_share <- .typo_safe_div(lu_dt[["LU_total"]], lu_yr[["LU_total"]][m_lu])
  prod_prov <- lu_share * f_yr[["Production"]][m_f]
  imp_prov <- lu_share * f_yr[["Import"]][m_f]
  exp_prov <- lu_share * f_yr[["Export"]][m_f]
  net_imp <- imp_prov - exp_prov
  dom_net <- prod_prov - exp_prov
  local_sh <- .typo_safe_div(dom_net, dom_net + imp_prov)

  out <- tibble::new_tibble(
    list(
      Year = yr_vec,
      Province_name = lu_dt[["Province_name"]],
      LU_total = lu_dt[["LU_total"]],
      LU_share = lu_share,
      Production_prov = prod_prov,
      Import_prov = imp_prov,
      Export_prov = exp_prov,
      Net_feed_import = net_imp,
      local_feed_share = local_sh
    ),
    nrow = nrow(lu_dt)
  )
  whep_carry_access(out, feed_df, lu_df, codes_coefs_item, biomass_coefs)
}


#' @title Decision: >25% cropland N input from manure--------------------------
#' @description Calculates the share of cropland N inputs, coming from manure.
#' @param n_input_df Data frame of N inputs.
#' @return A tibble with 'Year', 'Province_name', and 'Manure_share'.
#' @keywords internal
#' @noRd
.calculate_manure_share <- function(n_input_df) {
  bx <- n_input_df[["Box"]]
  keep <- which(!is.na(bx) & bx == "Cropland")
  n_cols <- c("MgN_manure", "MgN_dep", "MgN_fix", "MgN_syn", "MgN_urban")
  dt <- .typo_slice_dt(
    n_input_df,
    c("Year", "Province_name", n_cols),
    keep = keep
  )
  agg <- dt[,
    lapply(.SD, sum, na.rm = TRUE),
    by = c("Year", "Province_name"),
    .SDcols = n_cols
  ]
  if (nrow(agg) > 0L) {
    data.table::setorderv(agg, c("Year", "Province_name"))
  }
  mgn_tot <- agg[["MgN_dep"]] +
    agg[["MgN_fix"]] +
    agg[["MgN_syn"]] +
    agg[["MgN_manure"]] +
    agg[["MgN_urban"]]
  data.table::set(agg, j = "MgN_total", value = mgn_tot)
  data.table::set(
    agg,
    j = "Manure_share",
    value = .typo_safe_div(agg[["MgN_manure"]], mgn_tot)
  )
  out <- .typo_dt_to_tbl(agg, n_input_df) |>
    dplyr::group_by(.data$Year)
  whep_carry_access(out, n_input_df)
}

#' @title Assign Typologies----------------------------------------------------
#' @description Applies classifications to assign each province to one of the
#' typologies.
#' @param df A tibble containing all required indicator variables.
#' @return A tibble with 'Year', 'Province_name', and 'Typology'.
#' @keywords internal
#' @noRd
.assign_typologies <- function(df) {
  typ <- data.table::fcase(
    df[["Food_Consumption_MgN"]] > df[["Production_MgN"]]                ,
    "Urban system"                                                       ,
    df[["Cropland_Production_MgN"]] > 1.5 * df[["Animal_Ingestion_MgN"]] ,
    "Specialized stockless cropping system"                              ,
    df[["Livestock_density"]] > 1 & df[["Imported_feed_share"]] > 0.33   ,
    "Specialized livestock system"                                       ,
    df[["SemiNatural_feed_share"]] > 0.5                                 ,
    "Grass-based crop & livestock system"                                ,
    df[["local_feed_share"]] > 0.05 & df[["Manure_share"]] > 0.05        ,
    "Forage-based crop & livestock system"                               ,
    default = "Disconnected crop & livestock system"
  )
  out <- tibble::new_tibble(
    list(
      Year = df[["Year"]],
      Province_name = df[["Province_name"]],
      Typology = typ
    ),
    nrow = nrow(df)
  )
  if (data.table::is.data.table(df)) {
    out <- tibble::new_tibble(
      list(
        Year = data.table::copy(df[["Year"]]),
        Province_name = data.table::copy(df[["Province_name"]]),
        Typology = typ
      ),
      nrow = nrow(df)
    )
  }
  whep_carry_access(out, df)
}

#' @title Create map-----------------------------------------------------------
#' @description Generates a map of typologies for Spanish provinces for a
#' specified year using ggplot2 and sf.
#' @param typologies_df A tibble with province-level typologies.
#' @param shapefile_path Path to the shapefile.
#' @param map_year Year for which the map should be drawn.
#' @return A ggplot2 object displaying the typology map.
#' @keywords internal
#' @noRd
.create_typologies_map_josette <- function(
  typologies_df,
  shapefile_path,
  map_year
) {
  rlang::check_installed(
    c("sf", "ggplot2"),
    "to draw the Spanish typologies map."
  )
  sf_provinces <- .read_spain_provinces(shapefile_path) |>
    .clean_spain_provinces(out_col = "name", drop_balears = TRUE)

  typologies_year <- typologies_df |>
    dplyr::filter(Year == map_year) |>
    dplyr::filter(
      !Province_name %in%
        c(
          "Las_Palmas",
          "Tenerife",
          "Illes_Balears"
        )
    )

  sf_provinces_filtered <- sf_provinces |>
    dplyr::filter(name %in% typologies_year$Province_name)

  map_data <- sf_provinces_filtered |>
    dplyr::rename(Province_name = name) |>
    dplyr::inner_join(typologies_year, by = "Province_name")

  map_typologies_josette <- ggplot2::ggplot(map_data) +
    ggplot2::geom_sf(ggplot2::aes(fill = Typology)) +
    ggplot2::scale_fill_manual(
      values = c(
        "Urban system" = "#FF6666",
        "Specialized stockless cropping system" = "#FFEB00",
        "Grass-based crop & livestock system" = "#66a61e",
        "Forage-based crop & livestock system" = "#FFA500",
        "Disconnected crop & livestock system" = "#FFFF99",
        "Specialized livestock system" = "#FF0000"
      )
    ) +
    ggplot2::labs(title = paste("Typologies in Spain for", map_year)) +
    ggplot2::theme_minimal()

  print(map_typologies_josette)
}

#' @title Create stacked bar plots for N inputs --------------------------------
#' @description Stacked bar plots by province and typology, taking N deposition,
#' fixation, synthetic fertilizer, net feed import into account.
#'
#' @param typologies_df A data frame with columns Year, Province_name, Typology
#' @param n_input_df A data frame with N input values by Year and Province_name
#' @return A plot showing stacked bar plots of inputs by typology.
#' @param year The year to filter the data for plotting
#' @keywords internal
#' @noRd

.create_bar_plots_inputs <- function(
  typologies_df,
  n_input_df,
  imported_feed_share_df
) {
  rlang::check_installed(
    "ggplot2",
    "to draw the nitrogen-input typology plots."
  )
  # Filter datasets to those years
  typologies_df_filtered <- typologies_df |>
    dplyr::group_by(Year, Province_name) |>
    dplyr::summarise(Typology = dplyr::first(Typology), .groups = "drop")

  n_inputs_agg <- n_input_df |>
    dplyr::group_by(Year, Province_name) |>
    dplyr::summarise(
      Deposition = sum(MgN_dep, na.rm = TRUE),
      Fixation = sum(MgN_fix, na.rm = TRUE),
      Synthetic_fert = sum(MgN_syn, na.rm = TRUE),
      .groups = "drop"
    )

  feed_import_agg <- imported_feed_share_df |>
    dplyr::group_by(Year, Province_name) |>
    dplyr::summarise(
      Net_feed_import = sum(Net_feed_import, na.rm = TRUE),
      .groups = "drop"
    )

  # Join all data
  df_joined <- n_inputs_agg |>
    dplyr::left_join(feed_import_agg, by = c("Year", "Province_name")) |>
    dplyr::left_join(typologies_df_filtered, by = c("Year", "Province_name"))

  # Convert to long format
  df_long <- df_joined |>
    tidyr::pivot_longer(
      cols = c("Deposition", "Fixation", "Synthetic_fert", "Net_feed_import"),
      names_to = "N_input_type",
      values_to = "N_input_value"
    )

  # Aggregate by typology and year, convert to GgN
  df_plot <- df_long |>
    dplyr::group_by(Year, Typology, N_input_type) |>
    dplyr::summarise(
      N_input_value = sum(N_input_value, na.rm = TRUE) / 1000,
      .groups = "drop"
    )

  # Create stacked bar plot
  year_breaks <- df_plot$Year |>
    unique() |>
    sort()
  year_breaks <- year_breaks[year_breaks %% 20 == 0]

  df_plot$N_input_type <- factor(
    df_plot$N_input_type,
    levels = c(
      "Synthetic_fert",
      "Fixation",
      "Deposition",
      "Net_feed_import"
    )
  )

  if (nrow(df_plot) == 0L) {
    return(
      ggplot2::ggplot(
        df_plot,
        ggplot2::aes(
          x = factor(Year),
          y = N_input_value,
          fill = N_input_type
        )
      ) +
        ggplot2::labs(
          title = "Nitrogen Inputs by Typology",
          x = "Year",
          y = "Nitrogen Input (GgN)",
          fill = "Input Type"
        ) +
        ggplot2::theme_minimal()
    )
  }

  p <- ggplot2::ggplot(
    df_plot,
    ggplot2::aes(
      x = factor(Year),
      y = N_input_value,
      fill = N_input_type
    )
  ) +
    ggplot2::geom_bar(stat = "identity", position = "stack") +
    ggplot2::facet_wrap(~Typology, scales = "free_y") +
    ggplot2::scale_x_discrete(breaks = year_breaks) +
    ggplot2::scale_fill_manual(
      values = c(
        "Net_feed_import" = "dodgerblue4",
        "Deposition" = "gray40",
        "Fixation" = "olivedrab4",
        "Synthetic_fert" = "red4"
      )
    ) +
    ggplot2::labs(
      title = "Nitrogen Inputs by Typology",
      x = "Year",
      y = "Nitrogen Input (GgN)",
      fill = "Input Type"
    ) +
    ggplot2::theme_minimal() +
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1))

  print(p)
  df_plot

  # Additional plot: Total N inputs by typology over time-----------------------

  # Aggregate total N inputs per province and year
  df_total_input_typ <- df_long |>
    dplyr::group_by(Year, Province_name) |>
    dplyr::summarise(
      Total_N_input = sum(N_input_value, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::left_join(typologies_df_filtered, by = c("Year", "Province_name")) |>
    dplyr::group_by(Year, Typology) |>
    dplyr::summarise(
      Total_N_input = sum(Total_N_input, na.rm = TRUE) / 1000,
      .groups = "drop"
    )

  typology_colors <- c(
    "Forage-based crop & livestock system" = "#FFA500",
    "Disconnected crop & livestock system" = "#FFFF99",
    "Specialized stockless cropping system" = "#FFEB00",
    "Specialized livestock system" = "#FF0000",
    "Grass-based crop & livestock system" = "#66a61e",
    "Urban system" = "#FF6666"
  )

  df_total_input_typ$Typology <- factor(
    df_total_input_typ$Typology,
    levels = names(typology_colors)
  )

  # Define year breaks
  year_breaks_typ <- df_total_input_typ$Year |>
    unique() |>
    sort()
  year_breaks_typ <- year_breaks_typ[year_breaks_typ %% 20 == 0]

  # Create stacked bar plot
  p_typology_stack <- ggplot2::ggplot(
    df_total_input_typ,
    ggplot2::aes(
      x = factor(Year),
      y = Total_N_input,
      fill = Typology
    )
  ) +
    ggplot2::geom_bar(stat = "identity") +
    ggplot2::scale_x_discrete(breaks = year_breaks_typ) +
    ggplot2::scale_fill_manual(values = typology_colors) +
    ggplot2::labs(
      title = "Total Nitrogen Inputs in Spain by Typology",
      x = "Year",
      y = "Total Nitrogen Input (GgN)",
      fill = "Typology"
    ) +
    ggplot2::theme_minimal() +
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1))

  print(p_typology_stack)

  # Relative share of N inputs by typology (in %) ------------------------------

  # Aggregate total N inputs per province and year
  df_total_input_typ_pct <- df_long |>
    dplyr::group_by(Year, Province_name) |>
    dplyr::summarise(
      Total_N_input = sum(N_input_value, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::left_join(typologies_df_filtered, by = c("Year", "Province_name")) |>
    dplyr::group_by(Year, Typology) |>
    dplyr::summarise(
      Total_N_input = sum(Total_N_input, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::group_by(Year) |>
    dplyr::mutate(
      Total_N_input_all = sum(Total_N_input, na.rm = TRUE),
      Percent_N_input = .typo_safe_div(Total_N_input, Total_N_input_all) * 100
    ) |>
    dplyr::ungroup()

  # Keep the same color mapping for typologies
  df_total_input_typ_pct$Typology <- factor(
    df_total_input_typ_pct$Typology,
    levels = names(typology_colors)
  )

  # Define x-axis breaks (every 20 years)
  year_breaks_typ_pct <- df_total_input_typ_pct$Year |>
    unique() |>
    sort()
  year_breaks_typ_pct <- year_breaks_typ_pct[year_breaks_typ_pct %% 20 == 0]

  # Create stacked bar plot with percentages
  p_typology_pct <- ggplot2::ggplot(
    df_total_input_typ_pct,
    ggplot2::aes(
      x = factor(Year),
      y = Percent_N_input,
      fill = Typology
    )
  ) +
    ggplot2::geom_bar(stat = "identity") +
    ggplot2::scale_x_discrete(breaks = year_breaks_typ_pct) +
    ggplot2::scale_fill_manual(values = typology_colors) +
    ggplot2::labs(
      title = "Nitrogen Inputs by Typology in Spain (%)",
      x = "Year",
      y = "Share of Total N Input (%)",
      fill = "Typology"
    ) +
    ggplot2::theme_minimal() +
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1))

  print(p_typology_pct)
}
