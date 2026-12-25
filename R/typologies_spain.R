#'
#'
create_typologies_spain <- function(
  n_prov_destiny = NULL,
  make_map = TRUE,
  shapefile_path = NULL,
  map_year = 1860
) {
  if (make_map) {
    rlang::check_installed(
      c("sf", "ggplot2", "ggpattern"),
      "to draw the Spanish typologies map."
    )
    shapefile_path <- .provinces_shapefile(shapefile_path)
  }
  if (is.null(n_prov_destiny)) {
    n_prov_destiny <- create_n_prov_destiny()
  }

  livestock_prod_ygps <- whep_read_file("stock_prod_ygps")
  npp_ygpit <- whep_read_file("npp_ygpit")

  lu_mapping <- tibble::tribble(
    ~Animal_class,   ~LU_head,
    "Dairy_cows",     1,
    "Cattle",         0.8,
    "Sheep_goats",    0.1,
    "Equines",        0.8,
    "Pigs",           0.3,
    "Hogs",           0.5,
    "Broilers",       0.007,
    "Hens",           0.014,
    "Other_birds",    0.03,
    "Turkeys",        0.03,
    "Ducks",          0.01,
    "Geese",          0.02,
    "Ostriches",      0.35,
    "Small_birds",    0.001,
    "Rabbits",        0.02,
    "Bees",           0.01
  )

  livestockcat_to_class <- tibble::tribble(
    ~Livestock_cat,    ~Animal_class,
    "Cattle_milk",     "Dairy_cows",
    "Cattle_meat",     "Cattle",
    "Sheep",           "Sheep_goats",
    "Goats",           "Sheep_goats",
    "Donkeys_mules",   "Equines",
    "Horses",          "Equines",
    "Pigs",            "Pigs",
    "Hogs",            "Hogs",
    "Poultry",         "Hens",
    "Rabbits",         "Rabbits",
    "Bees",            "Bees"
  )

  lu_df <- .calculate_lu_total(
    livestock_prod_ygps,
    livestockcat_to_class,
    lu_mapping
  )

  npp_agg <- .spain_aggregate_npp(npp_ygpit)
  by_yp <- c("Year", "Province_name")
  area_dt <- data.table::setDT(list(
    Year = npp_agg[["Year"]],
    Province_name = npp_agg[["Province_name"]],
    Area_ha = npp_agg[["Area_ha"]]
  ))
  lu_dt <- .typo_slice_dt(lu_df, c(by_yp, "LU_total"))
  ld_dt <- .typo_dt_left_join(lu_dt, area_dt, by_yp)
  area_v <- ld_dt[["Area_ha"]]
  area_v[is.na(area_v) | area_v == 0] <- NA_real_
  data.table::set(ld_dt, j = "Area_ha", value = area_v)
  data.table::set(
    ld_dt,
    j = "Livestock_density",
    value = ld_dt[["LU_total"]] / area_v
  )
  data.table::setnames(ld_dt, by_yp, c("year", "province_name"))

  crop_mask <- npp_agg[["n_crop"]] > 0L
  prod_dt <- data.table::setDT(list(
    year = npp_agg[["Year"]][crop_mask],
    province_name = npp_agg[["Province_name"]][crop_mask],
    Prod_MgN_total = npp_agg[["Prod_MgN_total"]][crop_mask],
    Area_ha_crops = npp_agg[["Area_ha_crops"]][crop_mask]
  ))
  crop_area_v <- prod_dt[["Area_ha_crops"]]
  crop_area_v[is.na(crop_area_v) | crop_area_v == 0] <- NA_real_
  data.table::set(
    prod_dt,
    j = "crop_productivity",
    value = prod_dt[["Prod_MgN_total"]] / crop_area_v * 1000
  )

  ind_dt <- .spain_compute_indicators(n_prov_destiny)
  by_lc <- c("year", "province_name")
  ind_dt <- .typo_dt_left_join(ind_dt, ld_dt, by_lc)
  ind_dt <- .typo_dt_left_join(ind_dt, prod_dt, by_lc)

  for (col in names(ind_dt)) {
    v <- ind_dt[[col]]
    if (is.numeric(v)) {
      na_mask <- is.na(v)
      if (any(na_mask)) {
        v[na_mask] <- if (is.integer(v)) 0L else 0
        data.table::set(ind_dt, j = col, value = v)
      }
    }
  }
  data.table::set(ind_dt, j = "year", value = as.numeric(ind_dt[["year"]]))
  if (nrow(ind_dt) > 0L) {
    data.table::setorderv(ind_dt, by_lc)
  }

  indicators <- tibble::new_tibble(as.list(ind_dt), nrow = nrow(ind_dt)) |>
    .classify_typology_base(.typology_thresholds())
  indicators[["Typology"]] <- data.table::fifelse(
    indicators[["pop_consumption"]] > indicators[["production_total"]],
    "Urban systems",
    indicators[["Typology_base"]],
    na = indicators[["Typology_base"]]
  )
  indicators <- indicators |>
    dplyr::group_by(.data$year) |>
    whep_carry_access(n_prov_destiny, livestock_prod_ygps, npp_ygpit)

  if (make_map) {
    sf_provinces <- .read_spain_provinces(shapefile_path) |>
      .clean_spain_provinces()

    filtered_indicators <- indicators |>
      dplyr::filter(year == map_year) |>
      dplyr::select(year, province_name, Typology, Typology_base) |>
      dplyr::mutate(
        pattern_type = ifelse(Typology == "Urban systems", "stripe", "none"),
        pattern_fill = "Urban systems"
      )

    typologies_map <- sf_provinces |>
      dplyr::inner_join(
        filtered_indicators,
        by = c("name_clean" = "province_name")
      )

    typology_colors <- .spain_typology_colors()

    typologies_map$Typology_base <- factor(
      typologies_map$Typology_base,
      levels = c(
        "Specialized cropping systems (intensive)",
        "Specialized cropping systems (extensive)",
        "Specialized livestock systems (intensive)",
        "Specialized livestock systems (extensive)",
        "Disconnected crop-livestock systems (intensive)",
        "Disconnected crop-livestock systems (extensive)",
        "Connected crop-livestock systems (intensive)",
        "Connected crop-livestock systems (extensive)",
        "Semi-natural agroecosystems"
      )
    )

    p <- ggplot2::ggplot(typologies_map) +
      ggpattern::geom_sf_pattern(
        ggplot2::aes(
          fill = Typology_base,
          pattern = pattern_type,
          pattern_fill = pattern_fill
        ),
        color = "black",
        pattern_angle = 45,
        pattern_density = 0.5,
        pattern_spacing = 0.03
      ) +
      ggplot2::scale_fill_manual(
        values = typology_colors[names(typology_colors) != "Urban systems"],
        name = "Typologies",
        drop = TRUE,
        guide = ggplot2::guide_legend(
          order = 1,
          override.aes = list(pattern = "none")
        )
      ) +
      ggpattern::scale_pattern_fill_manual(
        values = c("Urban systems" = typology_colors["Urban systems"]),
        na.value = NA,
        guide = ggplot2::guide_legend(
          title = NULL,
          override.aes = list(
            fill = "white",
            pattern = "stripe"
          ),
          order = 2
        )
      ) +
      ggplot2::labs(title = paste("Typologies in Spain for", map_year)) +
      ggplot2::theme_minimal()
    print(p)
  }
  indicators
}

#' @title Aggregate livestock units per province-year -------------------------
#' @description `stock_prod_ygps` carries one row per derived product (e.g.
#' four rows for Pigs: offal, fat, meat, lard), each repeating the same
#' province-level `Stock_Number`. Deduplicating to one Stock_Number per
#' Year/Province_name/Livestock_cat before multiplying by the LU coefficient
#' avoids inflating every category's head count by however many products it
#' has (observed 2-6x depending on species). `grafs_plot_df.R` and
#' `Typologies_Julia.R`'s `.calculate_lu_totals()` already do this; this
#' helper applies the same fix here.
#'
#' @param livestock_prod_ygps Output of `whep_read_file("stock_prod_ygps")`.
#' @param livestockcat_to_class Lookup from Livestock_cat to Animal_class.
#' @param lu_mapping Lookup from Animal_class to LU_head.
#'
#' @return A tibble with Year, Province_name, LU_total.
#' @keywords internal
#' @noRd
.calculate_lu_total <- function(
  livestock_prod_ygps,
  livestockcat_to_class,
  lu_mapping
) {
  base_cols <- c("Year", "Province_name", "Livestock_cat", "Stock_Number")
  dt <- unique(.typo_slice_dt(livestock_prod_ygps, base_cols))
  if (nrow(dt) == 0L) {
    empty <- tibble::tibble(
      Year = livestock_prod_ygps[["Year"]][0L],
      Province_name = livestock_prod_ygps[["Province_name"]][0L],
      LU_total = double(0L)
    )
    return(whep_carry_access(
      empty,
      livestock_prod_ygps,
      livestockcat_to_class,
      lu_mapping
    ))
  }

  cat_dt <- .typo_slice_dt(
    livestockcat_to_class,
    c("Livestock_cat", "Animal_class")
  )
  lu_dt <- .typo_slice_dt(lu_mapping, c("Animal_class", "LU_head"))
  dt <- .typo_dt_left_join(dt, cat_dt, "Livestock_cat")
  dt <- .typo_dt_left_join(dt, lu_dt, "Animal_class")

  luh <- as.double(dt[["LU_head"]])
  luh[is.na(luh)] <- 0
  stk <- as.double(dt[["Stock_Number"]])
  stk[is.na(stk)] <- 0
  data.table::set(dt, j = "LU_total", value = stk * luh)

  agg <- dt[,
    lapply(.SD, sum, na.rm = TRUE),
    by = c("Year", "Province_name"),
    .SDcols = "LU_total"
  ]
  data.table::setorderv(agg, c("Year", "Province_name"))
  .typo_dt_to_tbl(agg, livestock_prod_ygps, livestockcat_to_class, lu_mapping)
}

.spain_aggregate_npp <- function(npp_ygpit) {
  lu <- npp_ygpit[["LandUse"]]
  is_crop <- !is.na(lu) & lu == "Cropland"
  area_v <- as.double(npp_ygpit[["Area_ygpit_ha"]])
  prod_v <- as.double(npp_ygpit[["Prod_MgN"]])
  dt <- data.table::setDT(list(
    Year = npp_ygpit[["Year"]],
    Province_name = npp_ygpit[["Province_name"]],
    Area_ha = area_v,
    Prod_MgN_total = data.table::fifelse(is_crop, prod_v, NA_real_),
    Area_ha_crops = data.table::fifelse(is_crop, area_v, NA_real_),
    n_crop = as.integer(is_crop)
  ))
  dt[,
    lapply(.SD, sum, na.rm = TRUE),
    by = c("Year", "Province_name"),
    .SDcols = c("Area_ha", "Prod_MgN_total", "Area_ha_crops", "n_crop")
  ]
}

.spain_compute_indicators <- function(n_prov_destiny) {
  n_dt <- .typo_slice_dt(
    n_prov_destiny,
    c("year", "province_name", "origin", "destiny", "box", "mg_n")
  )
  if (nrow(n_dt) == 0L) {
    return(data.table::data.table(
      year = n_prov_destiny[["year"]][0L],
      province_name = n_prov_destiny[["province_name"]][0L],
      production_crops = double(0L),
      production_seminatural = double(0L),
      production_total = double(0L),
      pop_consumption = double(0L),
      animal_ingestion = double(0L),
      imported_feed_share = double(0L),
      local_feed_share = double(0L),
      feed_from_seminatural_share = double(0L),
      Manure_share = double(0L),
      synthetic_share = double(0L)
    ))
  }

  n_agg <- n_dt[,
    lapply(.SD, sum, na.rm = TRUE),
    by = c("year", "province_name", "origin", "destiny", "box"),
    .SDcols = "mg_n"
  ]

  orig <- n_agg[["origin"]]
  dest <- n_agg[["destiny"]]
  val <- as.double(n_agg[["mg_n"]])

  o_crop <- !is.na(orig) & orig == "Cropland"
  o_sn <- !is.na(orig) & orig == "semi_natural_agroecosystems"
  o_lv <- !is.na(orig) & orig == "Livestock"
  o_out <- !is.na(orig) & orig == "Outside"
  o_syn <- !is.na(orig) & orig == "Synthetic"
  o_man_src <- o_lv |
    o_syn |
    (!is.na(orig) & (orig == "Fixation" | orig == "Deposition"))
  o_syn_src <- o_man_src | (!is.na(orig) & orig == "People")

  d_food <- !is.na(dest) & dest == "population_food"
  d_feed <- !is.na(dest) &
    (dest == "livestock_mono" | dest == "livestock_rum")
  d_prod_tot <- d_food |
    d_feed |
    (!is.na(dest) &
      dest %in%
        c(
          "population_food_inedible",
          "population_other_uses",
          "aquaculture",
          "export"
        ))
  d_crop <- !is.na(dest) & dest == "Cropland"
  d_land <- d_crop | (!is.na(dest) & dest == "semi_natural_agroecosystems")

  # population_food_inedible counts in production_total; pop_consumption is
  # deliberately edible-basis only (destiny == "population_food").
  m_dt <- data.table::setDT(list(
    year = n_agg[["year"]],
    province_name = n_agg[["province_name"]],
    production_crops = data.table::fifelse(o_crop, val, 0),
    production_seminatural = data.table::fifelse(o_sn, val, 0),
    production_total = data.table::fifelse(
      (o_crop | o_lv | o_sn) & d_prod_tot,
      val,
      0
    ),
    pop_consumption = data.table::fifelse(d_food, val, 0),
    animal_ingestion = data.table::fifelse(d_feed, val, 0),
    imp_feed_n = data.table::fifelse(o_out & d_feed, val, 0),
    loc_feed_n = data.table::fifelse((o_crop | o_sn) & d_feed, val, 0),
    sn_feed_n = data.table::fifelse(o_sn & d_feed, val, 0),
    feed_den = data.table::fifelse((o_crop | o_sn | o_out) & d_feed, val, 0),
    man_n = data.table::fifelse(o_lv & d_land, val, 0),
    man_den = data.table::fifelse(o_man_src & d_land, val, 0),
    syn_n = data.table::fifelse(o_syn & d_crop, val, 0),
    syn_den = data.table::fifelse(o_syn_src & d_crop, val, 0)
  ))

  sum_cols <- setdiff(names(m_dt), c("year", "province_name"))
  agg <- m_dt[,
    lapply(.SD, sum, na.rm = TRUE),
    by = c("year", "province_name"),
    .SDcols = sum_cols
  ]
  f_den <- agg[["feed_den"]]
  data.table::setDT(list(
    year = agg[["year"]],
    province_name = agg[["province_name"]],
    production_crops = agg[["production_crops"]],
    production_seminatural = agg[["production_seminatural"]],
    production_total = agg[["production_total"]],
    pop_consumption = agg[["pop_consumption"]],
    animal_ingestion = agg[["animal_ingestion"]],
    imported_feed_share = agg[["imp_feed_n"]] / f_den,
    local_feed_share = agg[["loc_feed_n"]] / f_den,
    feed_from_seminatural_share = agg[["sn_feed_n"]] / f_den,
    Manure_share = agg[["man_n"]] / agg[["man_den"]],
    synthetic_share = agg[["syn_n"]] / agg[["syn_den"]]
  ))
}

# --- Typology classification ------------------------------------------------

#' @title Default typology classification thresholds -------------------------
#' @description The single source of truth for the cut-offs that define the
#' typologies. `create_typologies_spain()` classifies with these, and
#' `run_typology_sensitivity()` perturbs them one at a time; keeping both on
#' one list is what stops the baseline and the sensitivity analysis from
#' silently diverging.
#'
#' @return A named list of thresholds.
#' @keywords internal
#' @noRd
# The 0.25/0.3 density cutoffs are an empirical whole-province calibration,
# retained following Alice's recorded discussion with Edu, not literature
# constants: https://github.com/eduaguilera/whep/pull/984#issuecomment-5914291539
# run_typology_area_sensitivity() reports the separate UAA-based scenarios.
.typology_thresholds <- function() {
  list(
    synthetic_crop_int = 0.4,
    crop_productivity_int = 10,
    synthetic_crop_ext = 0.4,
    crop_productivity_ext = 10,
    livestock_density_int = 0.3,
    imported_feed_int = 0.6,
    feed_seminatural_int = 0.4,
    livestock_density_ext_lo = 0.25,
    livestock_density_ext_hi = 0.3,
    imported_feed_ext = 0.6,
    feed_seminatural_ext = 0.4,
    local_feed_connected = 0.3,
    manure_connected = 0.25,
    crop_productivity_connected = 30,
    local_feed_disconnected = 0.6,
    manure_disconnected = 0.6
  )
}

#' @title Assign the base typology from indicator values ----------------------
#' @description Applies the typology decision rules to an indicator table.
#' Order matters: the branches are evaluated top to bottom, so the
#' semi-natural test pre-empts the rest and the disconnected-extensive label
#' is the fallback.
#'
#' @param indicators Indicator table with the columns referenced below.
#' @param th Threshold list, e.g. `.typology_thresholds()`.
#'
#' @return `indicators` with a `Typology_base` column.
#' @keywords internal
#' @noRd
.classify_typology_base <- function(indicators, th) {
  if (data.table::is.data.table(indicators)) {
    indicators <- data.table::copy(indicators)
  }
  p_sn <- indicators[["production_seminatural"]]
  p_cr <- indicators[["production_crops"]]
  a_ing <- indicators[["animal_ingestion"]]
  s_sh <- indicators[["synthetic_share"]]
  c_pr <- indicators[["crop_productivity"]]
  l_dn <- indicators[["Livestock_density"]]
  i_fd <- indicators[["imported_feed_share"]]
  f_sn <- indicators[["feed_from_seminatural_share"]]
  l_fd <- indicators[["local_feed_share"]]
  m_sh <- indicators[["Manure_share"]]

  crop_dom <- p_cr > a_ing
  conn_base <- l_fd > th$local_feed_connected & m_sh > th$manure_connected

  typ_base <- data.table::fcase(
    p_sn > p_cr                                                                                                                             ,
    "Semi-natural agroecosystems"                                                                                                           ,
    crop_dom & s_sh > th$synthetic_crop_int & c_pr >= th$crop_productivity_int                                                              ,
    "Specialized cropping systems (intensive)"                                                                                              ,
    crop_dom & s_sh <= th$synthetic_crop_ext & c_pr < th$crop_productivity_ext                                                              ,
    "Specialized cropping systems (extensive)"                                                                                              ,
    l_dn > th$livestock_density_int & i_fd > th$imported_feed_int & f_sn < th$feed_seminatural_int                                          ,
    "Specialized livestock systems (intensive)"                                                                                             ,
    l_dn > th$livestock_density_ext_lo & l_dn <= th$livestock_density_ext_hi & i_fd > th$imported_feed_ext & f_sn < th$feed_seminatural_ext ,
    "Specialized livestock systems (extensive)"                                                                                             ,
    conn_base & c_pr >= th$crop_productivity_connected                                                                                      ,
    "Connected crop-livestock systems (intensive)"                                                                                          ,
    conn_base & c_pr < th$crop_productivity_connected                                                                                       ,
    "Connected crop-livestock systems (extensive)"                                                                                          ,
    l_fd < th$local_feed_disconnected & m_sh < th$manure_disconnected                                                                       ,
    "Disconnected crop-livestock systems (intensive)"                                                                                       ,
    default = "Disconnected crop-livestock systems (extensive)"
  )
  indicators[["Typology_base"]] <- typ_base
  indicators
}

.spain_typology_colors <- function() {
  c(
    "Specialized cropping systems (intensive)" = "#F7DD5A",
    "Specialized cropping systems (extensive)" = "#FFF7C2",
    "Specialized livestock systems (intensive)" = "#b3001b",
    "Specialized livestock systems (extensive)" = "#C94F6B",
    "Disconnected crop-livestock systems (intensive)" = "#E67E00",
    "Disconnected crop-livestock systems (extensive)" = "#F6A640",
    "Connected crop-livestock systems (intensive)" = "#7A4F20",
    "Connected crop-livestock systems (extensive)" = "#AF814B",
    "Semi-natural agroecosystems" = "#66a61e",
    "Urban systems" = "#6A5ACD"
  )
}
