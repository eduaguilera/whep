#' @title Nitrogen (N) soil inputs for Spain
#'
#' @description
#' Calculates total nitrogen inputs to soils in Spain at the provincial level.
#' This includes contributions from:
#' - Atmospheric deposition (`deposition`)
#' - Biological nitrogen fixation (`fixation`)
#' - Synthetic fertilizers (`synthetic`)
#' - Manure (excreta, solid, liquid) (`manure`)
#' - Urban sources (`urban`)
#'
#' Special land use categories and items are aggregated:
#' - Semi-natural agroecosystems (e.g., Dehesa, Pasture_Shrubland)
#' - Firewood biomass (e.g., Conifers, Holm oak)
#'
#' @param example If `TRUE`, return a small example output without downloading
#'   remote data. Default is `FALSE`.
#'
#' @return A tibble containing:
#'   - `year`: Year
#'   - `province_name`: Spanish province
#'   - `item`: Crop, land use, or biomass item
#'   - `irrig_cat`: Irrigation form (irrigated or rainfed)
#'   - `box`: Land use or ecosystem box for aggregation
#'   - `deposition`: N input from atmospheric deposition (Mg)
#'   - `fixation`: N input from biological N fixation (Mg)
#'   - `synthetic`: N input from synthetic fertilizers (Mg)
#'   - `manure`: N input from livestock manure (Mg)
#'   - `urban`: N input from urban sources (Mg)
#'
#' @export
#'
#' @examples
#' create_n_soil_inputs(example = TRUE)
create_n_soil_inputs <- function(example = FALSE) {
  if (example) {
    return(.example_create_n_soil_inputs())
  }
  .calculate_n_soil_inputs(
    whep_read_file("n_balance_ygpit_all"),
    whep_read_file("codes_coefs")
  ) |>
    dplyr::rename_with(tolower)
}

#' @title Assign some special items to Boxes
#' @return A named list with assigned items.
#' @keywords internal
#' @noRd
.assign_items <- function() {
  list(
    semi_natural_agroecosystems = c(
      "Dehesa",
      "Forest_high",
      "Forest_low",
      "Other",
      "Pasture_Shrubland"
    ),
    Firewood_biomass = c(
      "Conifers",
      "Holm oak",
      "Holm oak forest",
      "Mediterranean shrubland"
    )
  )
}

#' @title Calculate N Inputs
#' @description Merges N balance data with items and aggregates deposition,
#' fixation, synthetic, urban, and manure inputs for each combination of year,
#' province, item, and box.
#'
#' @param n_balance_ygpit_all A data frame containing nitrogen balance data.
#' @param names_biomass_cb A data frame merging biomass names to item names.
#'
#' @return One tibble: 'n_soil_inputs'
#' @keywords internal
#' @noRd
.nsi_as_dt <- function(x) {
  if (data.table::is.data.table(x)) {
    data.table::copy(x)
  } else {
    data.table::as.data.table(x)
  }
}

.nsi_to_tbl <- function(dt, ...) {
  out <- tibble::new_tibble(as.list(dt), nrow = nrow(dt))
  whep_carry_access(out, ...)
}

.nsi_check_cols <- function(df, required, arg, call = rlang::caller_env()) {
  missing <- required[!rlang::has_name(df, required)]
  if (length(missing) > 0L) {
    cli::cli_abort(
      "{.arg {arg}} is missing required {cli::qty(length(missing))}column{?s}:
       {.field {missing}}.",
      class = "whep_missing_columns",
      call = call
    )
  }
  invisible(NULL)
}

.calculate_n_soil_inputs <- function(
  n_balance_ygpit_all,
  names_biomass_cb
) {
  .nsi_check_cols(
    n_balance_ygpit_all,
    c(
      "Year",
      "Province_name",
      "Name_biomass",
      "LandUse",
      "Irrig_cat",
      "Deposition",
      "BNF",
      "Synthetic",
      "Excreta",
      "Solid",
      "Liquid",
      "Urban"
    ),
    "n_balance_ygpit_all"
  )
  .nsi_check_cols(
    names_biomass_cb,
    c("Name_biomass", "Item"),
    "names_biomass_cb"
  )
  categories <- .assign_items()
  nb_dt <- .nsi_as_dt(n_balance_ygpit_all)
  cb_dt <- .nsi_as_dt(names_biomass_cb)
  items_dt <- unique(cb_dt[, c("Name_biomass", "Item"), with = FALSE])
  items_dt <- items_dt[!is.na(items_dt[["Name_biomass"]])]
  if (anyDuplicated(items_dt[["Name_biomass"]]) > 0L) {
    dup_nb <- unique(
      items_dt[["Name_biomass"]][duplicated(items_dt[["Name_biomass"]])]
    )
    cli::cli_abort(
      c(
        "{.arg names_biomass_cb} maps {length(dup_nb)} {.field Name_biomass}
         value{?s} to multiple {.field Item} values: {.val {dup_nb}}.",
        i = "A many-to-many join would duplicate nitrogen inputs."
      ),
      class = "whep_n_soil_inputs_duplicate_map"
    )
  }

  if (nrow(nb_dt) == 0L) {
    empty <- tibble::tibble(
      Year = nb_dt[["Year"]],
      Province_name = nb_dt[["Province_name"]],
      Item = character(),
      Irrig_cat = nb_dt[["Irrig_cat"]],
      Box = character(),
      deposition = double(),
      fixation = double(),
      synthetic = double(),
      manure = double(),
      urban = double()
    )
    return(whep_carry_access(empty, n_balance_ygpit_all, names_biomass_cb))
  }

  idx <- match(nb_dt[["Name_biomass"]], items_dt[["Name_biomass"]])
  item_vec <- as.character(items_dt[["Item"]][idx])
  nb_src <- nb_dt

  is_fw <- nb_src[["Name_biomass"]] %in% categories$Firewood_biomass
  item_vec[is_fw] <- "Firewood"

  box_vec <- as.character(nb_src[["LandUse"]])
  is_sn <- box_vec %in% categories$semi_natural_agroecosystems
  box_vec[is_sn] <- "semi_natural_agroecosystems"

  exc <- as.double(nb_src[["Excreta"]])
  sol <- as.double(nb_src[["Solid"]])
  liq <- as.double(nb_src[["Liquid"]])
  manure_vec <- if (anyNA(exc) || anyNA(sol) || anyNA(liq)) {
    data.table::fifelse(
      is.na(exc) & is.na(sol) & is.na(liq),
      NA_real_,
      data.table::fcoalesce(exc, 0) +
        data.table::fcoalesce(sol, 0) +
        data.table::fcoalesce(liq, 0)
    )
  } else {
    exc + sol + liq
  }

  dt <- data.table::data.table(
    Year = nb_src[["Year"]],
    Province_name = nb_src[["Province_name"]],
    Item = item_vec,
    Irrig_cat = nb_src[["Irrig_cat"]],
    Box = box_vec,
    deposition = nb_src[["Deposition"]],
    fixation = nb_src[["BNF"]],
    synthetic = nb_src[["Synthetic"]],
    manure = manure_vec,
    urban = nb_src[["Urban"]]
  )

  grp_cols <- c("Year", "Province_name", "Item", "Irrig_cat", "Box")
  val_cols <- c("deposition", "fixation", "synthetic", "manure", "urban")
  agg <- dt[, lapply(.SD, sum, na.rm = TRUE), by = grp_cols, .SDcols = val_cols]
  data.table::setorderv(agg, c("Year", "Province_name"), na.last = TRUE)
  .nsi_to_tbl(agg, n_balance_ygpit_all, names_biomass_cb)
}

#' @title N production for Spain
#'
#' @description Calculates N production at the provincial level in Spain.
#' Production is derived from consumption, export, import, and other uses.
#'
#' @param example If `TRUE`, return a small example output without downloading
#'   remote data. Default is `FALSE`.
#'
#' @return A tibble containing:
#'   - `year`: Year
#'   - `province_name`: Spanish province
#'   - `item`: Product item
#'   - `box`: Ecosystem box
#'   - `prod`: Produced N (Mg)
#'
#' @export
#'
#' @examples
#' create_n_production(example = TRUE)
create_n_production <- function(example = FALSE) {
  if (example) {
    return(.example_create_n_production())
  }
  create_n_prov_destiny() |>
    .calculate_n_production()
}

#' @title Calculate N Production
#' @description Internal function to calculate nitrogen production.
#' @param grafs_prod_destiny A data frame with consumption, export, import data.
#' @return A tibble with production and import values.
#' @keywords internal
#' @noRd
.calculate_n_production <- function(grafs_prod_destiny) {
  bx_all <- grafs_prod_destiny[["box"]]
  keep <- !is.na(bx_all)
  grp_cols <- c("year", "province_name", "item", "box")

  if (!any(keep)) {
    empty <- tibble::tibble(
      year = grafs_prod_destiny[["year"]][0L],
      province_name = grafs_prod_destiny[["province_name"]][0L],
      item = grafs_prod_destiny[["item"]][0L],
      box = bx_all[0L],
      prod = double()
    )
    return(whep_carry_access(empty, grafs_prod_destiny))
  }

  # population_food_inedible is the remainder .split_food_inedible_loss()
  # (n_prov_destiny.R) split out of population_food -- it was still produced,
  # so it belongs in this total or NUE would be understated by exactly the
  # inedible fraction.
  prod_destinies <- c(
    "livestock_rum",
    "livestock_mono",
    "aquaculture",
    "population_food",
    "population_food_inedible",
    "population_other_uses",
    "export"
  )
  bx <- bx_all[keep]
  dst <- grafs_prod_destiny[["destiny"]][keep]
  prod_val <- as.numeric(grafs_prod_destiny[["mg_n"]][keep])
  zero_mask <- is.na(prod_val) | bx == "Fish" | !(dst %in% prod_destinies)
  prod_val[zero_mask] <- 0

  dt <- data.table::data.table(
    year = grafs_prod_destiny[["year"]][keep],
    province_name = grafs_prod_destiny[["province_name"]][keep],
    item = grafs_prod_destiny[["item"]][keep],
    box = bx,
    prod = prod_val
  )
  agg <- dt[, lapply(.SD, sum, na.rm = TRUE), by = grp_cols, .SDcols = "prod"]
  data.table::setorderv(agg, grp_cols, na.last = TRUE)
  .nsi_to_tbl(agg, grafs_prod_destiny)
}

#' @title N soil inputs and Nitrogen Use Efficiency (NUE) for crop
#'
#' @description
#' N inputs (deposition, fixation, synthetic fertilizers, urban sources, manure)
#' and N production in Spain from 1860 to the present for the GRAFS model at the
#' provincial level.
#' The crop NUE is defined as the percentage of produced nitrogen relative to
#' the total nitrogen inputs to the soil.
#' Total soil inputs are calculated as:
#' inputs = deposition + fixation + synthetic + manure + urban
#'
#' @param example If `TRUE`, return a small example output without downloading
#'   remote data. Default is `FALSE`.
#'
#' @returns
#' A tibble containing nitrogen input, production, and NUE data.
#'   It includes the following columns:
#'   - `year`: Year.
#'   - `province_name`: The Spanish province.
#'   - `item`: The item which was produced, defined in `names_biomass_cb`.
#'   - `box`: One of the two systems of the GRAFS model: cropland or
#'            semi-natural agroecosystems.
#'   - `deposition`: Atmospheric nitrogen deposition in megagrams (Mg).
#'   - `fixation`: Nitrogen fixation in megagrams (Mg).
#'   - `synthetic`: Synthetic nitrogen fertilizer applied to the land in
#'                  megagrams (Mg).
#'   - `manure`: Nitrogen in manure applied to the land in megagrams (Mg).
#'   - `urban`: Nitrogen in wastewater from human sources in megagrams (Mg).
#'   - `prod`: Produced nitrogen in megagrams (Mg).
#'   - `inputs`: Total nitrogen inputs in megagrams (Mg).
#'
#' @export
#'
#' @examples
#' calculate_nue_crops(example = TRUE)
calculate_nue_crops <- function(example = FALSE) {
  if (example) {
    return(.example_calculate_nue_crops())
  }
  soil_raw <- create_n_soil_inputs()
  soil_dt <- .nsi_as_dt(soil_raw)
  grp <- c("year", "province_name", "item", "box")
  in_cols <- c("deposition", "fixation", "synthetic", "manure", "urban")
  soil_agg <- soil_dt[,
    lapply(.SD, sum, na.rm = TRUE),
    by = grp,
    .SDcols = in_cols
  ]
  data.table::setorderv(soil_agg, grp, na.last = TRUE)

  n_prod_data <- create_n_production()
  prod_dt <- .nsi_as_dt(n_prod_data)
  joined <- prod_dt[soil_agg, on = grp, nomatch = NULL, allow.cartesian = TRUE]
  inputs_vec <- joined[["deposition"]] +
    joined[["fixation"]] +
    joined[["synthetic"]] +
    joined[["manure"]] +
    joined[["urban"]]
  prod_vec <- joined[["prod"]]
  keep <- !is.na(joined[["box"]]) &
    !is.na(prod_vec) &
    !is.na(inputs_vec) &
    prod_vec > 0 &
    inputs_vec > 0
  out <- tibble::new_tibble(
    list(
      year = joined[["year"]][keep],
      province_name = joined[["province_name"]][keep],
      item = joined[["item"]][keep],
      box = joined[["box"]][keep],
      nue = prod_vec[keep] / inputs_vec[keep] * 100
    ),
    nrow = sum(keep)
  )
  whep_carry_access(out, soil_raw, n_prod_data)
}

#' @title NUE for Livestock
#'
#' @description
#' Calculates Nitrogen Use Efficiency (NUE) for livestock categories
#' (excluding pets).
#'
#' The livestock NUE is defined as the percentage of nitrogen in livestock
#' products relative to the nitrogen in feed intake:
#' nue = prod_n / feed_n * 100
#'
#' Additionally, a mass balance is calculated to check the recovery of N in
#' products and excretion relative to feed intake:
#' mass_balance = (prod_n + excretion_n) / feed_n
#'
#' @param example If `TRUE`, return a small example output without downloading
#'   remote data. Default is `FALSE`.
#'
#' @return A tibble containing:
#'   - `year`: Year
#'   - `province_name`: Spanish province
#'   - `livestock_cat`: Livestock category
#'   - `item`: Produced item
#'   - `prod_n`: Nitrogen in livestock products (Mg)
#'   - `feed_n`: Nitrogen in feed intake (Mg)
#'   - `excretion_n`: Nitrogen excreted (Mg)
#'   - `nue`: Nitrogen Use Efficiency (%)
#'   - `mass_balance`: Mass balance ratio (%)
#'
#' @export
#'
#' @examples
#' calculate_nue_livestock(example = TRUE)
calculate_nue_livestock <- function(example = FALSE) {
  if (example) {
    return(.ex_calc_nue_livestock())
  }
  raw_intake <- whep_read_file("intake_ygiac")
  dt_in <- .nsi_as_dt(raw_intake)
  data.table::setnames(dt_in, tolower(names(dt_in)))
  keep_in <- !is.na(dt_in[["livestock_cat"]]) &
    dt_in[["livestock_cat"]] != "Pets"
  dt_in <- dt_in[keep_in]
  in_grp <- c("year", "province_name", "livestock_cat")
  intake_n <- dt_in[,
    lapply(.SD, sum, na.rm = TRUE),
    by = in_grp,
    .SDcols = "intake_mgn"
  ]
  data.table::setnames(intake_n, "intake_mgn", "feed_n")
  data.table::setorderv(intake_n, in_grp, na.last = TRUE)
  intake_n <- .nsi_to_tbl(intake_n, raw_intake)

  raw_prod <- whep_read_file("stock_prod_ygps")
  dt_pr <- .nsi_as_dt(raw_prod)
  data.table::setnames(dt_pr, tolower(names(dt_pr)))
  # The pin keys products as item_cbs; the rest of the pipeline (and this
  # function's output) uses the data-layer name `item`.
  data.table::setnames(dt_pr, "item_cbs", "item")
  dt_pr <- dt_pr[!is.na(dt_pr[["prod_mgn"]])]
  pr_grp <- c("year", "province_name", "livestock_cat", "item")
  prod_n <- dt_pr[,
    lapply(.SD, sum, na.rm = TRUE),
    by = pr_grp,
    .SDcols = "prod_mgn"
  ]
  data.table::setnames(prod_n, "prod_mgn", "prod_n")
  data.table::setorderv(prod_n, pr_grp, na.last = TRUE)
  prod_n <- .nsi_to_tbl(prod_n, raw_prod)

  raw_excr <- whep_read_file("n_excretion_ygs")
  dt_ex <- .nsi_as_dt(raw_excr)
  data.table::setnames(dt_ex, tolower(names(dt_ex)))
  keep_ex <- !is.na(dt_ex[["livestock_cat"]]) &
    dt_ex[["livestock_cat"]] != "Pets"
  dt_ex <- dt_ex[keep_ex]
  excretion_n <- dt_ex[,
    lapply(.SD, sum, na.rm = TRUE),
    by = in_grp,
    .SDcols = "n_excr_mgn"
  ]
  data.table::setnames(excretion_n, "n_excr_mgn", "excretion_n")
  data.table::setorderv(excretion_n, in_grp, na.last = TRUE)
  excretion_n <- .nsi_to_tbl(excretion_n, raw_excr)

  .combine_nue_livestock(intake_n, prod_n, excretion_n)
}

#' @title Combine livestock N flows into NUE and mass balance
#' @description Joins per-category feed and excretion N with per-item product
#' N. Per-item `nue` is computed row-wise, while `mass_balance` is computed at
#' the `(year, province_name, livestock_cat)` level so excretion (which is a
#' category-level flow) is counted once rather than once per produced item.
#' @param intake_n Feed N per year, province, and livestock category.
#' @param prod_n Product N per year, province, livestock category, and item.
#' @param excretion_n Excreted N per year, province, and livestock category.
#' @return A tibble with per-item `nue` and category-level `mass_balance`.
#' @keywords internal
#' @noRd
.combine_nue_livestock <- function(intake_n, prod_n, excretion_n) {
  key <- c("year", "province_name", "livestock_cat")
  dt_in <- .nsi_as_dt(intake_n)
  dt_pr <- .nsi_as_dt(prod_n)
  dt_ex <- .nsi_as_dt(excretion_n)
  if (nrow(dt_ex) > 0L && anyDuplicated(dt_ex, by = key) > 0L) {
    dt_ex <- dt_ex[,
      lapply(.SD, function(x) {
        if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE)
      }),
      by = key,
      .SDcols = "excretion_n"
    ]
  }

  joined <- dt_pr[dt_in, on = key, nomatch = NULL, allow.cartesian = TRUE]
  joined <- dt_ex[joined, on = key, allow.cartesian = TRUE]

  if (nrow(joined) == 0L) {
    empty <- tibble::tibble(
      year = joined[["year"]],
      province_name = joined[["province_name"]],
      livestock_cat = joined[["livestock_cat"]],
      item = joined[["item"]],
      prod_n = double(),
      feed_n = double(),
      excretion_n = double(),
      nue = double(),
      mass_balance = double()
    )
    return(whep_carry_access(empty, intake_n, prod_n, excretion_n))
  }

  prod_totals <- joined[, lapply(.SD, sum), by = key, .SDcols = "prod_n"]
  prod_sum <- prod_totals[
    joined[, key, with = FALSE],
    on = key
  ][["prod_n"]]

  prod_vec <- joined[["prod_n"]]
  feed_vec <- joined[["feed_n"]]
  excr_vec <- joined[["excretion_n"]]
  zero_feed <- !is.na(feed_vec) & feed_vec == 0

  out <- tibble::new_tibble(
    list(
      year = joined[["year"]],
      province_name = joined[["province_name"]],
      livestock_cat = joined[["livestock_cat"]],
      item = joined[["item"]],
      prod_n = prod_vec,
      feed_n = feed_vec,
      excretion_n = excr_vec,
      nue = ifelse(zero_feed, NA_real_, prod_vec / feed_vec * 100),
      mass_balance = ifelse(
        zero_feed,
        NA_real_,
        (prod_sum + excr_vec) / feed_vec
      )
    ),
    nrow = nrow(joined)
  )
  whep_carry_access(out, intake_n, prod_n, excretion_n)
}

#' @title System NUE
#'
#' @description
#' Calculates the NUE for Spain at the provincial level.
#' The system NUE is defined as the percentage of total nitrogen production
#' (`total_prod`) relative to the sum of all nitrogen inputs (`inputs`) into the
#' soil system.
#'
#' @param n_soil_inputs A tibble of nitrogen soil input (deposition, fixation,
#'   synthetic, manure, urban). If not provided and `example = FALSE`, it will
#'   be computed from `create_n_soil_inputs()`.
#' @param example If `TRUE`, return a small example output without downloading
#'   remote data. Default is `FALSE`.
#'
#' @return A tibble with the following columns:
#'   - `year`: Year
#'   - `province_name`: Spanish province
#'   - `total_prod`: Total nitrogen production (Mg)
#'   - `inputs`: Total nitrogen inputs (Mg)
#'   - `nue_system`: System-level Nitrogen Use Efficiency (%)
#'
#' @export
#'
#' @examples
#' calculate_system_nue(example = TRUE)
calculate_system_nue <- function(
  n_soil_inputs = create_n_soil_inputs(),
  example = FALSE
) {
  if (example) {
    return(.example_calculate_system_nue())
  }
  grp <- c("year", "province_name")
  in_cols <- c("deposition", "fixation", "synthetic", "manure", "urban")
  soil_dt <- .nsi_as_dt(n_soil_inputs)
  soil_agg <- soil_dt[,
    lapply(.SD, sum, na.rm = TRUE),
    by = grp,
    .SDcols = in_cols
  ]
  data.table::setorderv(soil_agg, grp, na.last = TRUE)

  nb_raw <- whep_read_file("n_balance_ygpit_all")
  sp_raw <- whep_read_file("stock_prod_ygps")
  dt_nb <- .nsi_as_dt(nb_raw)
  data.table::setnames(dt_nb, tolower(names(dt_nb)))
  dt_sp <- .nsi_as_dt(sp_raw)
  data.table::setnames(dt_sp, tolower(names(dt_sp)))
  out_dt <- data.table::rbindlist(
    list(
      dt_nb[, c("year", "province_name", "prod_mgn"), with = FALSE],
      dt_sp[, c("year", "province_name", "prod_mgn"), with = FALSE]
    ),
    use.names = TRUE
  )
  total_outputs <- out_dt[,
    lapply(.SD, sum, na.rm = TRUE),
    by = grp,
    .SDcols = "prod_mgn"
  ]
  data.table::setnames(total_outputs, "prod_mgn", "total_prod")
  data.table::setorderv(total_outputs, grp, na.last = TRUE)

  joined <- soil_agg[total_outputs, on = grp, allow.cartesian = TRUE]
  inputs_vec <- joined[["deposition"]] +
    joined[["fixation"]] +
    joined[["synthetic"]] +
    joined[["manure"]] +
    joined[["urban"]]
  tp_vec <- joined[["total_prod"]]
  zero_in <- !is.na(inputs_vec) & inputs_vec == 0
  out <- tibble::new_tibble(
    list(
      year = joined[["year"]],
      province_name = joined[["province_name"]],
      total_prod = tp_vec,
      inputs = inputs_vec,
      nue_system = ifelse(zero_in, NA_real_, tp_vec / inputs_vec * 100)
    ),
    nrow = nrow(joined)
  )
  whep_carry_access(out, n_soil_inputs, nb_raw, sp_raw)
}
