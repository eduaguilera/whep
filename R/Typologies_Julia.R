#' @title Typologies of Julia
#'
#' @description
#' Typologies of provinces in Spain based on nitrogen (N) production
#' data of crops and livestock, using various input datasets and generating
#' classification maps and data frames.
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
#'   remote inputs or the Natural Earth layer. Default is `FALSE`.
#'
#' @returns
#' A tibble with the classification of Spanish provinces into typologies for
#' `map_year`. It contains the following columns:
#' - `Province_name`: The name of the Spanish province.
#' - `Typologie`: Assigned typology category for each province. This is based
#'                on thresholds in livestock density (livestock units per
#'                hectare of agricultural area), crop N productivity (kg N
#'                harvested per hectare of cropland), and the semi-natural and
#'                imported shares of feed. The typologies are:
#'   - `Specialized cropping system`
#'   - `Extensive cropping system`
#'   - `Extensive mixed crop-livestock system`
#'   - `Intensive mixed crop-livestock system`
#'   - `Specialized livestock-farming system`
#'
#' @export
#'
#' @examples
#' create_typologies_grafs_spain(example = TRUE)
create_typologies_grafs_spain <- function(
  make_map = TRUE,
  shapefile_path = NULL,
  map_year = 1980,
  example = FALSE
) {
  if (example) {
    return(.ex_typologies_grafs_spain())
  }
  if (make_map) {
    rlang::check_installed(
      c("sf", "ggplot2"),
      "to draw the Spanish GRAFS typologies map."
    )
    shapefile_path <- .provinces_shapefile(shapefile_path)
  }

  # Load datasets
  data <- .load_inputs_typologies_julia(if (make_map) shapefile_path else NULL)
  data$sf_provinces <- if (!is.null(data$sf_provinces_spain)) {
    .clean_spain_provinces(
      data$sf_provinces_spain,
      out_col = "name"
    )
  }
  data$Livestock_Prod_ygps$Province_name <- stringi::stri_trans_general(
    data$Livestock_Prod_ygps$Province_name,
    "Latin-ASCII"
  )

  # Prepare LU coefficients with Livestock_cat mapping
  lu_coefs_mapped <- .prepare_lu_coefs(data$livestock_units)

  # Merge livestock data with LU coefficients and calculate totals
  lu_totals_detailed <- .calculate_lu_totals(
    data$Livestock_Prod_ygps,
    lu_coefs_mapped
  )

  # Aggregate LU_total per Year, Province
  lu_aggregated <- .aggregate_lu_totals(lu_totals_detailed)

  # Aggregate Area
  area_aggregated <- .aggregate_area_aa(data$NPP_ygpit)

  # Calculate livestock density
  livestock_density <- .calculate_livestock_density(
    lu_aggregated,
    area_aggregated
  )

  # Calculate cropland productivity
  cropland_productivity <- .aggregate_crop_productivity(data$NPP_ygpit)

  # Calculate feed share (semi_natural feed / total feed)
  feed_share <- .calculate_semi_nat_feed_share(data$GRAFS_Prod_Destiny_git)

  # Use feed supply from GRAFS_Prod_Destiny_git + LU data
  feed_domestic_prov <- .calculate_feed_domest_supply(
    data$GRAFS_Prod_Destiny_git,
    lu_aggregated
  )

  # Calculate feed import per province based on national imports & LU shares
  feed_import_by_province <- .calculate_feed_import_share(
    data$PIE_FullDestinies_FM,
    lu_aggregated
  )

  # Calculate imported feed share at province level
  feed_imported_share <- .calculate_imported_feed_share(
    feed_import_by_province,
    feed_domestic_prov
  )

  typologies_result <- .assign_decision_tree(
    livestock_density,
    cropland_productivity,
    feed_share,
    feed_imported_share,
    sf_provinces = data$sf_provinces,
    year = map_year
  )

  if (make_map) {
    typologies_df <- typologies_result$Typologies
    map_plot <- typologies_result$Typologies_map
  } else {
    typologies_df <- typologies_result$Typologies
    map_plot <- NULL
  }

  typologies_df
}

#' @title Load input datasets --------------------------------------------------
#'
#' @param shapefile_path The local path where the input data are located.
#'
#' @keywords internal
#' @noRd
.load_inputs_typologies_julia <- function(shapefile_path = NULL) {
  list(
    Livestock_Prod_ygps = whep_read_file("livestock_prod_ygps"),
    livestock_units = whep_read_file("livestock_units"),
    NPP_ygpit = whep_read_file("npp_ygpit"),
    GRAFS_Prod_Destiny_git = .grafs_prod_destiny_legacy(),
    PIE_FullDestinies_FM = whep_read_file("pie_full_destinies_fm"),
    sf_provinces_spain = if (!is.null(shapefile_path)) {
      .read_spain_provinces(shapefile_path)
    }
  )
}

#' @title Read the Spanish provinces layer -------------------------------------
#'
#' @param shapefile_path Path to a Natural Earth admin-1 shapefile.
#'
#' @keywords internal
#' @noRd
.read_spain_provinces <- function(shapefile_path) {
  rlang::check_installed("sf", "to read the Spanish provinces shapefile.")
  layer_name <- tools::file_path_sans_ext(basename(shapefile_path))

  sf::st_read(
    shapefile_path,
    query = paste0("SELECT * FROM ", layer_name, " WHERE iso_a2 = 'ES'"),
    quiet = TRUE
  )
}

.clean_spain_provinces <- function(
  sf_provinces,
  out_col = "name_clean",
  drop_balears = FALSE
) {
  expected_cols <- c("NAME_1", "name", "NAME", "province")
  province_col <- intersect(expected_cols, colnames(sf_provinces))[1L]
  if (is.na(province_col)) {
    cli::cli_abort(
      paste0(
        "{.arg sf_provinces} must contain one of the province name columns: ",
        "{.field {expected_cols}}."
      )
    )
  }

  cleaned <- stringi::stri_trans_general(
    sf_provinces[[province_col]],
    "Latin-ASCII"
  )
  cleaned <- gsub(" ", "_", cleaned)
  rename_map <- c(
    La_Rioja = "Rioja",
    Alava = "Araba",
    Lerida = "Lleida",
    Castellon = "Castello",
    La_Coruna = "A_Coruna",
    Orense = "Ourense",
    Gerona = "Girona"
  )
  matched <- match(cleaned, names(rename_map))
  cleaned[!is.na(matched)] <- unname(rename_map[matched[!is.na(matched)]])
  sf_provinces[[out_col]] <- cleaned

  drop_names <- c("Las_Palmas", "Tenerife", if (drop_balears) "Illes_Balears")
  sf_provinces[!sf_provinces[[out_col]] %in% drop_names, ]
}

#' @title Legacy view of the GRAFS N flows -------------------------------------
#'
#' @description
#' Both typologies were written against the precomputed
#' `GRAFS_Prod_Destiny_git.csv` file. `create_n_prov_destiny()` now computes
#' the same flows, but with a different schema and vocabulary, so the whole
#' translation lives here instead of in every downstream helper:
#'
#' - `destiny == "population_food"` (and its `population_food_inedible`
#'   remainder, see `.split_food_inedible_loss()`) becomes `Destiny ==
#'   "Food"`.
#' - `destiny == "population_other_uses"` becomes `Destiny == "Other_uses"`.
#' - `destiny` in `livestock_rum`/`livestock_mono` becomes `Destiny == "Feed"`.
#' - `destiny == "export"` becomes `Destiny == "Export"`.
#' - `box == "semi_natural_agroecosystems"` becomes
#'   `Box == "Semi_natural_agroecosystems"`.
#' - Soil-input rows (origin Deposition, Fixation, Synthetic, Livestock,
#'   People) are dropped: the legacy file did not contain them.
#'
#' The legacy file had no `"Import"` destiny either. Its Food/Feed/Other_uses
#' rows are gross use (imports included) and imports are repeated as separate
#' `"Import"` rows, which is why downstream code computes production as
#' `Food + Feed + Other_uses + Export - Import`. Imported flows are
#' `origin == "Outside"` here and already carry their real destiny, so they
#' are emitted twice, once under that destiny and once as `"Import"`, which
#' reproduces the legacy convention exactly rather than double counting.
#'
#' @param prod_destiny Tibble of N flows from `create_n_prov_destiny()`.
#'
#' @keywords internal
#' @noRd
.grafs_prod_destiny_legacy <- function(
  prod_destiny = create_n_prov_destiny()
) {
  req_cols <- c(
    "province_name",
    "year",
    "item",
    "irrig_cat",
    "box",
    "origin",
    "destiny",
    "mg_n"
  )
  if (!all(rlang::has_name(prod_destiny, req_cols))) {
    .rename_destiny_pascal(prod_destiny)
  }

  legacy_keys <- c(
    "population_food",
    # population_food_inedible is the remainder .split_food_inedible_loss()
    # (n_prov_destiny.R) split out of population_food; the legacy vocabulary
    # predates that split, so fold it back into "Food" or it would be
    # silently dropped by the filter below.
    "population_food_inedible",
    "population_other_uses",
    "livestock_rum",
    "livestock_mono",
    "export"
  )
  legacy_vals <- c("Food", "Food", "Other_uses", "Feed", "Feed", "Export")

  d_idx <- match(prod_destiny[["destiny"]], legacy_keys)
  keep <- which(!is.na(d_idx))
  if (length(keep) == 0L) {
    empty <- tibble::tibble(
      Year = prod_destiny[["year"]][0L],
      Province_name = prod_destiny[["province_name"]][0L],
      Item = prod_destiny[["item"]][0L],
      Box = character(0L),
      Destiny = character(0L),
      MgN = prod_destiny[["mg_n"]][0L]
    )
    return(whep_carry_access(empty, prod_destiny))
  }

  yr <- prod_destiny[["year"]][keep]
  prov <- prod_destiny[["province_name"]][keep]
  itm <- prod_destiny[["item"]][keep]
  bx <- prod_destiny[["box"]][keep]
  semi_mask <- !is.na(bx) & bx == "semi_natural_agroecosystems"
  if (any(semi_mask)) {
    bx[semi_mask] <- "Semi_natural_agroecosystems"
  }
  orig <- prod_destiny[["origin"]][keep]
  mgn <- prod_destiny[["mg_n"]][keep]
  dest <- legacy_vals[d_idx[keep]]

  out_idx <- which(!is.na(orig) & orig == "Outside")
  n_out <- length(out_idx)
  dt <- if (n_out > 0L) {
    data.table::setDT(list(
      Year = c(yr, yr[out_idx]),
      Province_name = c(prov, prov[out_idx]),
      Item = c(itm, itm[out_idx]),
      Box = c(bx, bx[out_idx]),
      Destiny = c(dest, rep.int("Import", n_out)),
      MgN = c(mgn, mgn[out_idx])
    ))
  } else {
    data.table::setDT(list(
      Year = yr,
      Province_name = prov,
      Item = itm,
      Box = bx,
      Destiny = dest,
      MgN = mgn
    ))
  }

  agg <- dt[,
    lapply(.SD, sum, na.rm = TRUE),
    by = c("Year", "Province_name", "Item", "Box", "Destiny"),
    .SDcols = "MgN"
  ]
  .typo_dt_to_tbl(agg, prod_destiny)
}

#' @title Prepare LU coefficients with Livestock_cat mapping -------------------
#'
#' @description
#' The `livestock_units` pin already maps each `Livestock_cat` to its
#' `Animal_class` and livestock-unit coefficient, so no hardcoded mapping is
#' needed.
#'
#' @param livestock_units_df Tibble from the `livestock_units` pin.
#' @keywords internal
#' @noRd
.prepare_lu_coefs <- function(livestock_units_df) {
  cols <- c("Livestock_cat", "Animal_class", "LU_head")
  dt <- .typo_slice_dt(livestock_units_df, cols)
  out <- unique(dt)
  .typo_dt_to_tbl(out, livestock_units_df)
}

#' @title Calculate LU_total per row -------------------------------------------
#'
#' @param livestock_df A data frame containing livestock data.
#' @param lu_coefs_df A data frame with livestock unit coefficients.
#'
#' @return A tibble with columns 'Year', 'Province_name', 'Livestock_cat',
#' 'Animal_class', Stock_Number', 'LU_head', and 'LU_total'.
#' @keywords internal
#' @noRd
.calculate_lu_totals <- function(livestock_df, lu_coefs_df) {
  base_cols <- c("Year", "Province_name", "Livestock_cat", "Stock_Number")
  dt <- unique(.typo_slice_dt(livestock_df, base_cols))
  if (nrow(dt) == 0L) {
    empty <- tibble::tibble(
      Year = livestock_df[["Year"]][0L],
      Province_name = livestock_df[["Province_name"]][0L],
      Livestock_cat = livestock_df[["Livestock_cat"]][0L],
      Animal_class = lu_coefs_df[["Animal_class"]][0L],
      Stock_Number = livestock_df[["Stock_Number"]][0L],
      LU_head = lu_coefs_df[["LU_head"]][0L],
      LU_total = double(0L)
    )
    return(whep_carry_access(empty, livestock_df, lu_coefs_df))
  }

  coef_dt <- unique(.typo_slice_dt(
    lu_coefs_df,
    c("Livestock_cat", "Animal_class", "LU_head")
  ))
  if (anyDuplicated(coef_dt[["Livestock_cat"]]) == 0L) {
    m <- match(dt[["Livestock_cat"]], coef_dt[["Livestock_cat"]])
    out <- tibble::new_tibble(
      list(
        Year = dt[["Year"]],
        Province_name = dt[["Province_name"]],
        Livestock_cat = dt[["Livestock_cat"]],
        Animal_class = coef_dt[["Animal_class"]][m],
        Stock_Number = dt[["Stock_Number"]],
        LU_head = coef_dt[["LU_head"]][m],
        LU_total = dt[["Stock_Number"]] * coef_dt[["LU_head"]][m]
      ),
      nrow = nrow(dt)
    )
    return(whep_carry_access(out, livestock_df, lu_coefs_df))
  }

  joined <- coef_dt[dt, on = "Livestock_cat", allow.cartesian = TRUE]
  data.table::set(
    joined,
    j = "LU_total",
    value = joined[["Stock_Number"]] * joined[["LU_head"]]
  )
  out_cols <- c(
    "Year",
    "Province_name",
    "Livestock_cat",
    "Animal_class",
    "Stock_Number",
    "LU_head",
    "LU_total"
  )
  data.table::setcolorder(joined, out_cols)
  joined <- unique(joined)
  .typo_dt_to_tbl(joined, livestock_df, lu_coefs_df)
}

#' @title Aggregate LU_total ---------------------------------------------------
#' @description Aggregates total land use (LU_total) by year and province.
#'
#' @param lu_detailed_df A data frame containing columns 'Year',
#' 'Province_name', and 'LU_total'.
#'
#' @return A tibble with total land use summed for each year and province,
#' sorted by year and province.
#' @keywords internal
#' @noRd
.aggregate_lu_totals <- function(lu_detailed_df) {
  .typo_sum_by(
    lu_detailed_df,
    by_cols = c("Year", "Province_name"),
    sum_cols = "LU_total"
  )
}

#' @title Aggregate Area AA ----------------------------------------------------
#' @description Aggregates the area (Area_ygpit_ha) by year and province.
#'
#' @param npp_df A data frame containing the columns 'Year', 'Province_name',
#' and 'Area_ygpit_ha'.
#'
#' @return A tibble with the sum of areas per year and province.
#' @keywords internal
#' @noRd
.aggregate_area_aa <- function(npp_df) {
  .typo_sum_by(
    npp_df,
    by_cols = c("Year", "Province_name"),
    sum_cols = "Area_ygpit_ha",
    out_names = "Area_ha"
  )
}

#' @title Calculate livestock density ------------------------------------------
#'
#' @param lu_totals_df A data frame containing livestock total data.
#' @param area_df A data frame containing area information.
#'
#' @return A tibble with columns 'Year', 'Province_name', 'LU_total', 'Area_ha',
#' and 'Livestock_density' (LU_total divided by Area_ha).
#' @keywords internal
#' @noRd
.calculate_livestock_density <- function(lu_totals_df, area_df) {
  by_cols <- c("Year", "Province_name")
  x_dt <- .typo_slice_dt(lu_totals_df, c(by_cols, "LU_total"))
  y_dt <- .typo_slice_dt(area_df, c(by_cols, "Area_ha"))
  joined <- .typo_dt_left_join(x_dt, y_dt, by_cols)
  data.table::set(
    joined,
    j = "Livestock_density",
    value = .typo_safe_div(joined[["LU_total"]], joined[["Area_ha"]])
  )
  data.table::setcolorder(
    joined,
    c("Year", "Province_name", "LU_total", "Area_ha", "Livestock_density")
  )
  data.table::setorderv(joined, by_cols)
  .typo_dt_to_tbl(joined, lu_totals_df, area_df)
}

#' @title Aggregate Productivity for Cropland ----------------------------------
#'
#' @param npp_df A data frame containing columns 'Year', 'Province_name',
#' 'LandUse','Prod_MgN', and 'Area_ygpit_ha'.
#'
#' @return A tibble grouped by year and province with total production,
#' total cropland area, and productivity in kg N per hectare.
#' @keywords internal
#' @noRd
.aggregate_crop_productivity <- function(npp_df) {
  lu <- npp_df[["LandUse"]]
  keep <- which(!is.na(lu) & lu == "Cropland")
  dt <- .typo_slice_dt(
    npp_df,
    c("Year", "Province_name", "Prod_MgN", "Area_ygpit_ha"),
    keep = keep
  )
  agg <- dt[,
    lapply(.SD, sum, na.rm = TRUE),
    by = c("Year", "Province_name"),
    .SDcols = c("Prod_MgN", "Area_ygpit_ha")
  ]
  data.table::setnames(
    agg,
    c("Prod_MgN", "Area_ygpit_ha"),
    c("Prod_MgN_total", "Area_ha_cropland")
  )
  data.table::set(
    agg,
    j = "Productivity_kgN_ha",
    value = .typo_safe_div(
      agg[["Prod_MgN_total"]],
      agg[["Area_ha_cropland"]]
    ) *
      1000
  )
  data.table::setorderv(agg, c("Year", "Province_name"))
  .typo_dt_to_tbl(agg, npp_df)
}

#' @title Aggregate Feed from Semi natural agroecosystems for Grassland > 60%
#' of Livestock intake from Grassland
#'
#' @param df A data frame containing columns'Year','Province_name','Box',
#'' Destiny', and'MgN'.
#'
#' @return A tibble grouped by year and province with the total feed nitrogen
#' (MgN) from semi-natural agroecosystems.
#' @keywords internal
#' @noRd
.aggregate_semi_nat_feed_mgn <- function(df) {
  bx <- df[["Box"]]
  ds <- df[["Destiny"]]
  keep <- which(
    !is.na(bx) &
      bx == "Semi_natural_agroecosystems" &
      !is.na(ds) &
      ds == "Feed"
  )
  .typo_sum_by(
    df,
    by_cols = c("Year", "Province_name"),
    sum_cols = "MgN",
    out_names = "Semi_nat_feed_MgN",
    keep = keep
  )
}

#' @title Aggregate Feed from Cropland ----------------------------------------
#'
#' @param df A data frame containing columns 'Year', 'Province_name',
#' 'Box', 'Destiny', and 'MgN'.
#'
#' @return A tibble grouped by year and province with the total cropland feed
#' nitrogen (MgN).
#' @keywords internal
#' @noRd
.aggregate_cropland_feed_mgn <- function(df) {
  bx <- df[["Box"]]
  ds <- df[["Destiny"]]
  keep <- which(
    !is.na(bx) & bx == "Cropland" & !is.na(ds) & ds == "Feed"
  )
  .typo_sum_by(
    df,
    by_cols = c("Year", "Province_name"),
    sum_cols = "MgN",
    out_names = "Cropland_feed_MgN",
    keep = keep
  )
}

#' Aggregate total feed from all boxes (Feed destiny) -------------------------
#'
#' @param df A data frame containing nitrogen data with columns including
#' 'Year', 'Province_name', 'Destiny', 'Box', and 'MgN'.
#'
#' @return A tibble with total feed nitrogen (MgN) summed by year and province.
#' @keywords internal
#' @noRd
.aggregate_total_feed_mgn <- function(df) {
  bx <- df[["Box"]]
  ds <- df[["Destiny"]]
  keep <- which(
    !is.na(ds) &
      ds == "Feed" &
      !is.na(bx) &
      (bx == "Semi_natural_agroecosystems" | bx == "Cropland")
  )
  .typo_sum_by(
    df,
    by_cols = c("Year", "Province_name"),
    sum_cols = "MgN",
    out_names = "Total_feed_MgN",
    keep = keep
  )
}

#' @title Calculate Feed share (between semi natural agroecosystems and total
#' feed)
#'
#' @param df A data frame containing nitrogen data with columns including
#' 'Year', 'Province_name', 'Destiny', 'Box', and 'MgN'.
#'
#' @return A data frame including the share of feed from semi natural
#' agroecosystems
#' @keywords internal
#' @noRd
.calculate_semi_nat_feed_share <- function(df) {
  bx <- df[["Box"]]
  ds <- df[["Destiny"]]
  is_semi <- !is.na(bx) & bx == "Semi_natural_agroecosystems"
  keep <- which(
    !is.na(ds) & ds == "Feed" & (is_semi | (!is.na(bx) & bx == "Cropland"))
  )
  if (length(keep) == 0L) {
    empty <- tibble::tibble(
      Year = df[["Year"]][0L],
      Province_name = df[["Province_name"]][0L],
      Total_feed_MgN = double(0L),
      Semi_nat_feed_MgN = double(0L),
      Semi_nat_share = double(0L)
    )
    return(whep_carry_access(empty, df))
  }

  mgn <- as.double(df[["MgN"]][keep])
  dt <- data.table::setDT(list(
    Year = df[["Year"]][keep],
    Province_name = df[["Province_name"]][keep],
    Total_feed_MgN = mgn,
    Semi_nat_feed_MgN = data.table::fifelse(is_semi[keep], mgn, NA_real_)
  ))
  agg <- dt[,
    lapply(.SD, sum, na.rm = TRUE),
    by = c("Year", "Province_name"),
    .SDcols = c("Total_feed_MgN", "Semi_nat_feed_MgN")
  ]
  data.table::set(
    agg,
    j = "Semi_nat_share",
    value = .typo_safe_div(
      agg[["Semi_nat_feed_MgN"]],
      agg[["Total_feed_MgN"]]
    )
  )
  data.table::setorderv(agg, c("Year", "Province_name"))
  .typo_dt_to_tbl(agg, df)
}

#' @title Calculate feed domestic supply ---------------------------------------
#'
#' @param grafs_df A data frame containing GRAFS data with the columns Destiny',
#' 'Year', 'Province_name', and 'MgN'.
#' @param lu_df A data frame with land use data.
#'
#' @return A tibble with columns 'Year', 'Province_name', and
#' 'Domestic_feed_MgN' representing the total domestic feed supply in MgN.
#' @keywords internal
#' @noRd
.calculate_feed_domest_supply <- function(grafs_df, lu_df) {
  ds <- grafs_df[["Destiny"]]
  keep <- which(!is.na(ds) & ds == "Feed")
  by_cols <- c("Year", "Province_name")
  dom_dt <- .typo_slice_dt(grafs_df, c(by_cols, "MgN"), keep = keep)
  dom_agg <- dom_dt[,
    lapply(.SD, sum, na.rm = TRUE),
    by = by_cols,
    .SDcols = "MgN"
  ]
  data.table::setnames(dom_agg, "MgN", "Domestic_feed_MgN")
  data.table::setorderv(dom_agg, by_cols)

  lu_sub <- .typo_slice_dt(lu_df, c(by_cols, "LU_total"))
  joined <- .typo_dt_left_join(dom_agg, lu_sub, by_cols)
  data.table::setcolorder(
    joined,
    c("Year", "Province_name", "Domestic_feed_MgN", "LU_total")
  )
  .typo_dt_to_tbl(joined, grafs_df, lu_df)
}

#' @title Calculate feed import per province -----------------------------------
#'
#' @param feed_df A data frame containing feed data.
#' @param lu_df A data frame with land use information.
#'
#' @return A tibble with columns 'Year', 'Province_name', 'LU_total',
#' 'LU_share', and 'Feed_import_MgN', where 'Feed_import_MgN' is the estimated
#'  feed import allocated to each province.
#' @keywords internal
#' @noRd
.calculate_feed_import_share <- function(feed_df, lu_df) {
  el <- feed_df[["Element"]]
  ds <- feed_df[["Destiny"]]
  keep <- which(
    !is.na(el) & el == "Import" & !is.na(ds) & ds == "Feed"
  )
  f_dt <- .typo_slice_dt(feed_df, c("Year", "Value_destiny"), keep = keep)
  f_agg <- f_dt[,
    lapply(.SD, sum, na.rm = TRUE),
    by = "Year",
    .SDcols = "Value_destiny"
  ]

  lu_dt <- .typo_slice_dt(lu_df, c("Year", "Province_name", "LU_total"))
  lu_yr <- lu_dt[,
    lapply(.SD, sum, na.rm = TRUE),
    by = "Year",
    .SDcols = "LU_total"
  ]

  yr_vec <- lu_dt[["Year"]]
  m_lu <- match(yr_vec, lu_yr[["Year"]])
  m_imp <- match(yr_vec, f_agg[["Year"]])
  lu_share <- .typo_safe_div(lu_dt[["LU_total"]], lu_yr[["LU_total"]][m_lu])
  feed_imp <- lu_share * f_agg[["Value_destiny"]][m_imp]

  out <- tibble::new_tibble(
    list(
      Year = yr_vec,
      Province_name = lu_dt[["Province_name"]],
      LU_total = lu_dt[["LU_total"]],
      LU_share = lu_share,
      Feed_import_MgN = feed_imp
    ),
    nrow = nrow(lu_dt)
  )
  whep_carry_access(out, feed_df, lu_df)
}

#' @title Calculate feed share of imported/consumed feed -----------------------
#'
#' @param feed_import_by_province A data frame containing imported feed data.
#' @param domestic_feed_by_province A data frame containing domestic feed data.
#'
#' @return A data frame with the imported feed share.
#' @keywords internal
#' @noRd
.calculate_imported_feed_share <- function(
  feed_import_by_province,
  domestic_feed_by_province
) {
  # Both inputs carry LU_total, derived from the same aggregated LU table, so
  # joining them unsuffixed would produce LU_total.x / LU_total.y and the
  # select() below would find no LU_total at all. Keep the import-side copy.
  by_cols <- c("Year", "Province_name")
  x_dt <- .typo_slice_dt(
    feed_import_by_province,
    c(by_cols, "LU_total", "Feed_import_MgN")
  )
  y_dt <- .typo_slice_dt(
    domestic_feed_by_province,
    c(by_cols, "Domestic_feed_MgN")
  )
  joined <- .typo_dt_left_join(x_dt, y_dt, by_cols)
  tot <- joined[["Domestic_feed_MgN"]] + joined[["Feed_import_MgN"]]
  share <- .typo_safe_div(joined[["Feed_import_MgN"]], tot)

  out <- tibble::new_tibble(
    list(
      Year = joined[["Year"]],
      Province_name = joined[["Province_name"]],
      LU_total = joined[["LU_total"]],
      Feed_import_MgN = joined[["Feed_import_MgN"]],
      Domestic_feed_MgN = joined[["Domestic_feed_MgN"]],
      Total_feed_MgN = tot,
      Imported_feed_share = share
    ),
    nrow = nrow(joined)
  )
  whep_carry_access(out, feed_import_by_province, domestic_feed_by_province)
}

#' @title Assign Typologies and optionally plot map----------------------------
#'
#' @param livestock_density A data frame with livestock density values.
#' @param productivity A data frame with productivity (kgN/ha) values.
#' @param semi_nat_share A data frame with semi-natural agroecosystem share.
#' @param imported_feed_share A data frame with share of imported feed.
#' @param sf_provinces An sf object with province geometries.
#' @param year Integer specifying the year for which typologies are assigned.
#'
#' @return A tibble with province names and their assigned farming system
#' typology for the specified year.
#' @keywords internal
#' @noRd
.assign_decision_tree <- function(
  livestock_density,
  productivity,
  semi_nat_share,
  imported_feed_share,
  sf_provinces = NULL,
  year
) {
  joined_all <- livestock_density |>
    dplyr::inner_join(productivity, by = c("Year", "Province_name")) |>
    dplyr::inner_join(semi_nat_share, by = c("Year", "Province_name")) |>
    dplyr::inner_join(imported_feed_share, by = c("Year", "Province_name")) |>
    whep_carry_access(
      livestock_density,
      productivity,
      semi_nat_share,
      imported_feed_share
    )

  ld <- joined_all[["Livestock_density"]]
  prod <- joined_all[["Productivity_kgN_ha"]]
  sn <- joined_all[["Semi_nat_share"]]
  imp <- joined_all[["Imported_feed_share"]]
  typ_vec <- data.table::fcase(
    ld < 0.4 & prod > 60                    ,
    "Specialized cropping system"           ,
    ld < 0.4 & prod <= 60                   ,
    "Extensive cropping system"             ,
    ld >= 0.4 & sn > 0.6                    ,
    "Extensive mixed crop-livestock system" ,
    ld >= 0.4 & sn <= 0.6 & imp < 0.5       ,
    "Intensive mixed crop-livestock system" ,
    ld >= 0.4 & sn <= 0.6 & imp >= 0.5      ,
    "Specialized livestock-farming system"  ,
    default = NA_character_
  )

  yr_col <- joined_all[["Year"]]
  prov_col <- joined_all[["Province_name"]]
  keep_yr <- !is.na(yr_col) & yr_col == year
  typologies <- whep_carry_access(
    tibble::new_tibble(
      list(
        Province_name = prov_col[keep_yr],
        Typologie = typ_vec[keep_yr]
      ),
      nrow = sum(keep_yr)
    ),
    joined_all
  )

  map <- if (!is.null(sf_provinces)) {
    rlang::check_installed(
      c("ggplot2", "sf"),
      "to draw the Spanish typologies map."
    )
    sf_provinces_filtered <- sf_provinces |>
      dplyr::rename(Province_name = name) |>
      dplyr::inner_join(typologies, by = "Province_name")

    ggplot2::ggplot(sf_provinces_filtered) +
      ggplot2::geom_sf(ggplot2::aes(fill = Typologie), color = "white") +
      ggplot2::scale_fill_manual(
        values = c(
          "Specialized cropping system" = "#FFD700",
          "Extensive cropping system" = "#FFFF99",
          "Extensive mixed crop-livestock system" = "#66a61e",
          "Intensive mixed crop-livestock system" = "#d95f02",
          "Specialized livestock-farming system" = "#7570b3"
        ),
        na.value = "grey80"
      ) +
      ggplot2::labs(
        title = paste("Typologies by Province -", year),
        fill = "Typologie"
      ) +
      ggplot2::theme_minimal()
  }

  all_dt <- data.table::setDT(list(
    Year = data.table::copy(yr_col),
    Province_name = data.table::copy(prov_col),
    Typologie = typ_vec
  ))
  data.table::setorderv(all_dt, c("Year", "Province_name"))
  typologies_all_years <- .typo_dt_to_tbl(all_dt, joined_all)

  list(
    Typologies = typologies,
    Typologies_map = map,
    Typologies_all_years = typologies_all_years
  )
}

# Shared data.table helpers for Spanish typology modules -----------------------

.typo_dt_to_tbl <- function(dt, ...) {
  out <- tibble::new_tibble(as.list(dt), nrow = nrow(dt))
  whep_carry_access(out, ...)
}

.typo_slice_dt <- function(df, cols, keep = NULL) {
  if (is.null(keep)) {
    if (data.table::is.data.table(df)) {
      return(data.table::copy(df[, cols, with = FALSE]))
    }
    return(data.table::setDT(as.list(df)[cols]))
  }
  lst <- lapply(cols, function(nm) df[[nm]][keep])
  names(lst) <- cols
  data.table::setDT(lst)
}

.typo_sum_by <- function(
  df,
  by_cols,
  sum_cols,
  out_names = sum_cols,
  keep = NULL,
  sort_by = by_cols
) {
  dt <- .typo_slice_dt(df, c(by_cols, sum_cols), keep = keep)
  agg <- dt[,
    lapply(.SD, sum, na.rm = TRUE),
    by = by_cols,
    .SDcols = sum_cols
  ]
  if (!identical(sum_cols, out_names)) {
    data.table::setnames(agg, sum_cols, out_names)
  }
  if (!is.null(sort_by) && nrow(agg) > 0L) {
    data.table::setorderv(agg, sort_by)
  }
  .typo_dt_to_tbl(agg, df)
}

.typo_safe_div <- function(num, den) {
  out <- as.double(num) / as.double(den)
  out[!is.na(den) & den == 0] <- NA_real_
  out
}

.typo_dt_left_join <- function(x_dt, y_dt, by_cols) {
  x_work <- data.table::copy(x_dt)
  y_work <- data.table::copy(y_dt)
  for (k in by_cols) {
    tx <- typeof(x_work[[k]])
    ty <- typeof(y_work[[k]])
    if (tx != ty && is.numeric(x_work[[k]]) && is.numeric(y_work[[k]])) {
      data.table::set(x_work, j = k, value = as.double(x_work[[k]]))
      data.table::set(y_work, j = k, value = as.double(y_work[[k]]))
    }
  }
  y_cols <- setdiff(names(y_work), by_cols)
  out_cols <- c(names(x_work), setdiff(y_cols, names(x_work)))
  if (anyDuplicated(y_work, by = by_cols) == 0L) {
    idx <- y_work[x_work[, by_cols, with = FALSE], on = by_cols, which = TRUE]
    for (col in y_cols) {
      data.table::set(x_work, j = col, value = y_work[[col]][idx])
    }
    return(x_work)
  }
  overlap <- intersect(setdiff(names(x_work), by_cols), y_cols)
  x_join <- if (length(overlap) > 0L) {
    x_work[, setdiff(names(x_work), overlap), with = FALSE]
  } else {
    x_work
  }
  out <- y_work[x_join, on = by_cols, allow.cartesian = TRUE]
  data.table::setcolorder(out, out_cols)
  out
}
