# Canonical polity code for Spain (1800-2025).
.spain_polity_code <- "ESP-1800-2025"

#' @title GRAFS Nitrogen (N) flows
#'
#' @description
#' Provides N flows of the Spanish agro-food system on a provincial level
#' between 1860 and 2020. This dataset is the base of the GRAFS model and
#' contains data in megagrams of N (MgN) for each year, province, item, origin
#' and destiny. Thereby, the origin column represents where N comes from, which
#' includes N soil inputs, imports and production. The destiny column shows
#' where N goes to, which includes export, population food, population other
#' uses and feed or cropland (in case of N soil inputs).
#' Processed items, residues, woody crops, grazed weeds are taken into account.
#'
#' @param example If `TRUE`, return a small example output without downloading
#'   remote data. Default is `FALSE`.
#' @param wood_n_method How the nitrogen concentration of the two wood items
#'   is chosen. Both harvested `Wood` and the forest and shrubland residue
#'   booked as `Firewood` map to the single `Average wood` row of
#'   [biomass_coefs], although one is stemwood and the other branches and
#'   bark. One of:
#'   - `"tissue"` (default): price each by its own tissue, using the pooled
#'     medians of Thurner et al. (2025), 0.0010 kg N per kg dry matter for
#'     stem sapwood (`Wood`) and 0.0035 for branches (`Firewood`).
#'   - `"single"`: use the shared `Average wood` cell for both, 0.0030, which
#'     is a branch concentration and carries `Wood` about 3 times too high.
#'
#'   Thurner, M., Yu, K., Manzoni, S., Prokushkin, A., Thurner, M. A., Wang,
#'   Z., and Hickler, T. (2025). Nitrogen concentrations in boreal and
#'   temperate tree tissues vary with tree age/size, growth rate, and climate.
#'   *Biogeosciences* 22(5), 1475-1493. \doi{10.5194/bg-22-1475-2025}.
#'
#' @return
#' A final tibble containing N flow data by origin and destiny.
#' It includes the following columns:
#'   - `year`: The year in which the recorded event occurred.
#'   - `province_name`: The Spanish province where the data is from.
#'   - `item`: The item which was produced, defined in `names_biomass_cb`.
#'   - `irrig_cat`: Irrigation form (irrigated or rainfed)
#'   - `box`: One of the GRAFS model systems: cropland,
#'   Semi-natural agroecosystems, Livestock, Fish, or Agro-industry.
#'   - `origin`: The origin category of N: Cropland,
#'   Semi-natural agroecosystems, Livestock (manure), People (waste water),
#'   Deposition, Fixation, Synthetic, or Outside. Fish and Agro-industry are
#'   `box` values, not origins; their nitrogen enters as Outside.
#'   - `destiny`: The destiny category of N: population_food (edible-basis;
#'   see `.split_food_inedible_loss()`), population_food_inedible (the
#'   inedible fraction of the same food, split out of population_food so
#'   nothing is silently discarded from the total), population_other_uses,
#'   livestock_mono, livestock_rum (feed), aquaculture (feed too, but into
#'   the Fish box rather than Livestock -- aquaculture has no land-based
#'   production of its own, see issue #379), export,
#'   processing_losses (N not credited to a processed output),
#'   Cropland and semi_natural_agroecosystems (for N soil inputs).
#'   - `mg_n`: Nitrogen amount in megagrams (Mg).
#'
#' @export
#'
#' @examples
#' create_n_prov_destiny(example = TRUE)
create_n_prov_destiny <- function(
  example = FALSE,
  wood_n_method = c("tissue", "single")
) {
  wood_n_method <- rlang::arg_match(wood_n_method)
  if (example) {
    return(.example_create_n_prov_destiny())
  }
  .build_n_prov_destiny_raw(wood_n_method) |>
    # Aquaculture feed intake (intake_ygiac, #379) has no per-province
    # breakdown in the source data -- it is reported as Province_name ==
    # "National" instead of a real province. Left in, it would show up as a
    # phantom 51st "province" that cannot be mapped to any real one.
    # create_n_nat_destiny() still sees it (it calls .build_n_prov_destiny_raw()
    # itself, unfiltered), so the amount is not lost -- it belongs to Spain's
    # national total, not to any province.
    dplyr::filter(province_name != "National") |>
    .split_food_inedible_loss()
}

# The body of create_n_prov_destiny() before the Edible_portion split,
# extracted so create_n_nat_destiny() can aggregate the whole-commodity
# provincial data first and apply its own split afterwards -- see
# .split_food_inedible_loss() for why the split cannot run before either
# pipeline's internal trade/demand balance.
.build_n_prov_destiny_raw <- function(
  wood_n_method = "tissue",
  return_support = FALSE
) {
  codes_coefs_items_full <- whep_read_file("codes_coefs_items_full")
  biomass_coefs <- whep::biomass_coefs
  pie_full_destinies_fm <- whep_read_file("pie_full_destinies_fm")
  livestock_prod_ygps <- whep_read_file("stock_prod_ygps")
  crop_area_npp_no_fallow <- whep_read_file("crop_area_npp_ygpitr_no_fallow")
  npp_ygpit <- whep_read_file("npp_ygpit")
  codes_coefs <- whep_read_file("codes_coefs")
  intake_ygiac <- whep_read_file("intake_ygiac")
  population_yg <- whep_read_file("population_yg")
  n_balance_ygpit_all <- whep_read_file("n_balance_ygpit_all")

  biomass_item_merged <- .merge_items_biomass(npp_ygpit, codes_coefs)
  n_soil_inputs <- .calculate_n_soil_inputs(n_balance_ygpit_all, codes_coefs)

  livestock_product_items <- codes_coefs_items_full |>
    dplyr::filter(group %in% c("Livestock products", "Livestock")) |>
    dplyr::pull(item)

  add_feed_output <- .add_feed(
    intake_ygiac |>
      dplyr::filter(!item_cbs %in% livestock_product_items)
  )

  prod_combined_boxes <- biomass_item_merged |>
    .aggregate_crop_seminatural(
      .summarise_crops_residues(crop_area_npp_no_fallow)
    ) |>
    .combine_production_boxes(
      .prepare_livestock_production(livestock_prod_ygps)
    )

  # Processing spends post-seed supply; use that same denominator for shares
  # and excess so seed removal cannot silently shrink observed processing.
  prod_combined_boxes_no_seeds <- biomass_item_merged |>
    .remove_seeds_from_system(pie_full_destinies_fm, prod_combined_boxes)
  national_production <- .national_item_production(prod_combined_boxes_no_seeds)
  first_year <- min(national_production$Year, na.rm = TRUE)
  last_year <- max(national_production$Year, na.rm = TRUE)

  processing_coefs <- get_processing_coefs(years = 1961:last_year)

  spain_coefs_observed <- .spain_processing_coefs(processing_coefs)
  spain_coefs <- spain_coefs_observed |>
    .backfill_processing_cf(first_year) |>
    .forwardfill_processing_cf(last_year)
  processing_shares <- .calculate_processing_shares(
    spain_coefs_observed,
    national_production
  ) |>
    .backfill_processing_shares(first_year) |>
    .forwardfill_processing_shares(last_year)
  # The excess is only surfaced as a warning (#1014), not booked anywhere:
  # crediting it to processed_fm as well as to the primary item's own
  # import both attribute the same N twice. The generic local/import trade
  # split below (.calculate_trade()) already books the processed item's
  # own resulting shortfall as that item's import.
  .calculate_processing_excess(
    spain_coefs_observed,
    national_production
  ) |>
    .warn_processing_excess()

  processed <- .calculate_processed_amounts(
    prod_combined_boxes_no_seeds,
    processing_shares,
    spain_coefs,
    coefs = list(
      items = codes_coefs_items_full,
      biomass = biomass_coefs
    ),
    include_support = return_support
  )

  food_and_other_uses <- population_yg |>
    .forwardfill_population(last_year) |>
    .calculate_population_share() |>
    .calculate_food_and_other_uses(pie_full_destinies_fm)

  grafs_prod_item_trade <- processed$non_processed |>
    .add_grass_wood(biomass_coefs) |>
    .prepare_prod_data(
      processed$processed_items,
      codes_coefs_items_full
    ) |>
    .convert_fm_dm_n(biomass_coefs, wood_n_method) |>
    .combine_destinies(add_feed_output$feed_intake, food_and_other_uses) |>
    .convert_to_items_n(
      codes_coefs_items_full,
      biomass_coefs,
      wood_n_method
    ) |>
    .calculate_trade() |>
    .finalize_prod_destiny(
      codes_coefs_items_full,
      n_soil_inputs,
      add_feed_output$feed_share_rum_mono
    ) |>
    .add_n_soil_inputs(n_soil_inputs) |>
    dplyr::bind_rows(processed$processing_losses) |>
    dplyr::select(
      year = Year,
      province_name = Province_name,
      item = Item,
      irrig_cat = Irrig_cat,
      box = Box,
      origin = Origin,
      destiny = Destiny,
      mg_n = MgN
    )
  if (return_support) {
    return(list(
      flows = grafs_prod_item_trade,
      processing_support = dplyr::bind_rows(
        processed$processing_support,
        .crop_residue_support(
          processed$non_processed,
          list(items = codes_coefs_items_full, biomass = biomass_coefs),
          wood_n_method
        )
      )
    ))
  }
  grafs_prod_item_trade
}

#' @title GRAFS Nitrogen (N) flows – National Spain
#'
#' @description
#' Provides N flows of the Spanish agro-food system on a national level
#' between 1860 and 2020. This dataset is the national equivalent of the
#' provincial GRAFS model and represents Spain as a single system without
#' internal trade between provinces. All production, consumption and soil
#' inputs are aggregated nationally before calculating trade with the
#' outside.
#'
#' @param example If `TRUE`, return a small example output without downloading
#'   remote data. Default is `FALSE`.
#'
#' @return
#' A final tibble containing national N flow data by origin and destiny.
#' It includes the following columns:
#'   - `year`: The year in which the recorded event occurred.
#'   - `item`: The item which was produced, defined in `names_biomass_cb`.
#'   - `irrig_cat`: Irrigation form (irrigated or rainfed)
#'   - `box`: One of the GRAFS model systems: cropland,
#'   Semi-natural agroecosystems, Livestock, Fish, or Agro-industry.
#'   - `origin`: The origin category of N: Cropland,
#'   Semi-natural agroecosystems, Livestock (manure), People (waste water),
#'   Deposition, Fixation, Synthetic, or Outside. Fish and Agro-industry are
#'   `box` values, not origins; their nitrogen enters as Outside.
#'   - `destiny`: The destiny category of N: population_food (edible-basis;
#'   see `.split_food_inedible_loss()`), population_food_inedible (the
#'   inedible fraction of the same food, split out of population_food so
#'   nothing is silently discarded from the total), population_other_uses,
#'   livestock_mono, livestock_rum (feed), aquaculture (feed too, but into
#'   the Fish box rather than Livestock -- aquaculture has no land-based
#'   production of its own, see issue #379), export,
#'   processing_losses (N not credited to a processed output),
#'   Cropland and semi_natural_agroecosystems (for N soil inputs).
#'   - `mg_n`: Nitrogen amount in megagrams (Mg).
#'   - `province_name`: Set to "Spain" for all national-level rows.
#'
#' @export
#'
#' @examples
#' create_n_nat_destiny(example = TRUE)
create_n_nat_destiny <- function(example = FALSE) {
  if (example) {
    return(.example_create_n_nat_destiny())
  }
  .assemble_n_nat_destiny(.build_n_prov_destiny_raw()) |>
    .split_food_inedible_loss()
}

#' @title Aggregate provincial N destiny flows to the national level ---------
#' @description The transformation behind `create_n_nat_destiny()`, taking
#' the provincial flows as an argument so it can be tested without a live
#' `create_n_prov_destiny()` build.
#'
#' @param prov_raw Output of `create_n_prov_destiny()`, lower_snake_case
#' columns.
#'
#' @return See `create_n_nat_destiny()`.
#' @keywords internal
#' @noRd
.npd_as_dt <- function(x) {
  if (data.table::is.data.table(x)) {
    data.table::copy(x)
  } else {
    data.table::as.data.table(x)
  }
}

.npd_to_tbl <- function(dt, ...) {
  out <- tibble::new_tibble(as.list(dt), nrow = nrow(dt))
  whep_carry_access(out, ...)
}

.npd_chmatch <- function(x, table) {
  if (is.character(x) && is.character(table)) {
    data.table::chmatch(x, table)
  } else {
    match(x, table)
  }
}

.npd_in <- function(x, table) {
  if (is.character(x) && is.character(table)) {
    data.table::`%chin%`(x, table)
  } else {
    x %in% table
  }
}

.npd_expand_year_fill <- function(df, group_cols, target_year, direction) {
  dt <- .npd_as_dt(df)
  if (nrow(dt) == 0L) {
    return(.npd_to_tbl(dt, df))
  }
  ord_dir <- if (direction == "back") 1L else -1L
  data.table::setorderv(dt, "Year", order = ord_dir, na.last = TRUE)
  edge <- dt[!duplicated(dt, by = group_cols)]
  yr <- edge[["Year"]]
  keep <- if (direction == "back") {
    !is.na(yr) & yr > target_year
  } else {
    !is.na(yr) & yr < target_year
  }
  edge <- edge[keep]
  if (nrow(edge) == 0L) {
    return(.npd_to_tbl(.npd_as_dt(df), df))
  }
  starts <- if (direction == "back") {
    rep(target_year, nrow(edge))
  } else {
    edge[["Year"]] + 1
  }
  ends <- if (direction == "back") {
    edge[["Year"]] - 1
  } else {
    rep(target_year, nrow(edge))
  }
  counts <- as.integer(ends - starts + 1)
  row_idx <- rep(seq_len(nrow(edge)), times = counts)
  filled <- edge[row_idx]
  yrs_seq <- unlist(Map(seq, starts, ends), use.names = FALSE)
  filled[["Year"]] <- if (is.integer(dt[["Year"]])) {
    as.integer(yrs_seq)
  } else {
    as.numeric(yrs_seq)
  }
  combined <- data.table::rbindlist(
    list(.npd_as_dt(df), filled),
    use.names = TRUE
  )
  .npd_to_tbl(combined, df)
}

.npd_stack_destinies <- function(
  dt,
  id_cols,
  dest_cols,
  drop_nonpositive = FALSE
) {
  n <- nrow(dt)
  if (n == 0L) {
    out <- lapply(id_cols, \(cl) dt[[cl]][0L])
    names(out) <- id_cols
    out[["Destiny"]] <- character()
    out[["MgN"]] <- double()
    return(data.table::as.data.table(out))
  }
  if (drop_nonpositive) {
    parts <- vector("list", length(dest_cols))
    for (k in seq_along(dest_cols)) {
      dcol <- dest_cols[[k]]
      v <- dt[[dcol]]
      pos <- which(!is.na(v) & v > 0)
      if (length(pos) > 0L) {
        sub <- lapply(id_cols, \(cl) dt[[cl]][pos])
        names(sub) <- id_cols
        sub[["Destiny"]] <- rep(dcol, length(pos))
        sub[["MgN"]] <- as.numeric(v[pos])
        parts[[k]] <- data.table::as.data.table(sub)
      }
    }
    non_null <- Filter(Negate(is.null), parts)
    if (length(non_null) == 0L) {
      out <- lapply(id_cols, \(cl) dt[[cl]][0L])
      names(out) <- id_cols
      out[["Destiny"]] <- character()
      out[["MgN"]] <- double()
      return(data.table::as.data.table(out))
    }
    return(data.table::rbindlist(non_null, use.names = TRUE))
  }
  # Match tidyr::pivot_longer() row-interleaved order exactly.
  n_d <- length(dest_cols)
  idx <- rep(seq_len(n), each = n_d)
  out <- lapply(id_cols, \(cl) dt[[cl]][idx])
  names(out) <- id_cols
  out[["Destiny"]] <- rep(dest_cols, times = n)
  mat <- do.call(rbind, lapply(dest_cols, \(dcol) as.numeric(dt[[dcol]])))
  out[["MgN"]] <- as.numeric(mat)
  data.table::as.data.table(out)
}

.assemble_n_nat_destiny <- function(prov_raw) {
  n_raw <- nrow(prov_raw)
  if (n_raw == 0L) {
    empty <- tibble::tibble(
      year = prov_raw[["year"]][0L],
      province_name = character(),
      item = character(),
      irrig_cat = character(),
      box = character(),
      origin = character(),
      destiny = character(),
      mg_n = double()
    )
    return(whep_carry_access(empty, prov_raw))
  }

  yr <- prov_raw[["year"]]
  it <- prov_raw[["item"]]
  ir <- prov_raw[["irrig_cat"]]
  bx <- prov_raw[["box"]]
  og <- prov_raw[["origin"]]
  ds <- prov_raw[["destiny"]]
  mg <- as.numeric(prov_raw[["mg_n"]])

  # prov_lookup: dominant (Box, Irrig_cat) per Item by total MgN
  lk_dt <- data.table::data.table(
    Item = it,
    Box = bx,
    Irrig_cat = ir,
    weight = mg
  )[,
    lapply(.SD, sum, na.rm = TRUE),
    by = c("Item", "Box", "Irrig_cat"),
    .SDcols = "weight"
  ]
  data.table::setorderv(lk_dt, c("Item", "Box", "Irrig_cat"), na.last = TRUE)
  data.table::setorderv(lk_dt, "weight", order = -1L, na.last = TRUE)
  prov_lookup <- lk_dt[!duplicated(lk_dt, by = "Item")]

  # processing_losses is N the primary item's destinies never see: it must
  # stay out of the production/export residual below, or it re-inflates
  # national export exactly as it used to inflate provincial export.
  keep_prod <- !is.na(og) &
    !is.na(bx) &
    og == bx &
    !is.na(ds) &
    ds != "processing_losses"
  nat_prod_det <- if (any(keep_prod)) {
    pdt <- data.table::data.table(
      Year = yr[keep_prod],
      Item = it[keep_prod],
      Box = bx[keep_prod],
      Irrig_cat = ir[keep_prod],
      production = mg[keep_prod]
    )[,
      lapply(.SD, sum, na.rm = TRUE),
      by = c("Year", "Item", "Box", "Irrig_cat"),
      .SDcols = "production"
    ]
    data.table::setorderv(
      pdt,
      c("Year", "Item", "Box", "Irrig_cat"),
      na.last = TRUE
    )
    pdt
  } else {
    data.table::data.table(
      Year = yr[0L],
      Item = character(),
      Box = character(),
      Irrig_cat = character(),
      production = double()
    )
  }

  nat_production <- if (nrow(nat_prod_det) > 0L) {
    np <- nat_prod_det[,
      lapply(.SD, sum, na.rm = TRUE),
      by = c("Year", "Item"),
      .SDcols = "production"
    ]
    data.table::setorderv(np, c("Year", "Item"), na.last = TRUE)
    np
  } else {
    data.table::data.table(
      Year = yr[0L],
      Item = character(),
      production = double()
    )
  }

  cons_dests <- c(
    "population_food",
    "population_other_uses",
    "livestock_rum",
    "livestock_mono",
    "aquaculture"
  )
  keep_cons <- .npd_in(ds, cons_dests)
  nat_consumption <- if (any(keep_cons)) {
    cdt <- data.table::data.table(
      Year = yr[keep_cons],
      Item = it[keep_cons],
      Destiny = ds[keep_cons],
      consumption = mg[keep_cons]
    )[,
      lapply(.SD, sum, na.rm = TRUE),
      by = c("Year", "Item", "Destiny"),
      .SDcols = "consumption"
    ]
    data.table::setorderv(cdt, c("Year", "Item", "Destiny"), na.last = TRUE)
    cdt
  } else {
    data.table::data.table(
      Year = yr[0L],
      Item = character(),
      Destiny = character(),
      consumption = double()
    )
  }

  # Wide 5-destiny consumption per (Year, Item) without pivot_wider
  nat_cons_wide <- if (nrow(nat_consumption) > 0L) {
    c_ds <- nat_consumption[["Destiny"]]
    c_val <- nat_consumption[["consumption"]]
    wdt <- data.table::data.table(
      Year = nat_consumption[["Year"]],
      Item = nat_consumption[["Item"]],
      population_food = ifelse(c_ds == "population_food", c_val, 0),
      population_other_uses = ifelse(c_ds == "population_other_uses", c_val, 0),
      livestock_rum = ifelse(c_ds == "livestock_rum", c_val, 0),
      livestock_mono = ifelse(c_ds == "livestock_mono", c_val, 0),
      aquaculture = ifelse(c_ds == "aquaculture", c_val, 0)
    )[,
      lapply(.SD, sum, na.rm = TRUE),
      by = c("Year", "Item"),
      .SDcols = cons_dests
    ]
    wdt
  } else {
    data.table::data.table(
      Year = yr[0L],
      Item = character(),
      population_food = double(),
      population_other_uses = double(),
      livestock_rum = double(),
      livestock_mono = double(),
      aquaculture = double()
    )
  }

  nat_total_cons <- if (nrow(nat_consumption) > 0L) {
    ntc <- nat_consumption[,
      lapply(.SD, sum, na.rm = TRUE),
      by = c("Year", "Item"),
      .SDcols = "consumption"
    ]
    data.table::setorderv(ntc, c("Year", "Item"), na.last = TRUE)
    ntc
  } else {
    data.table::data.table(
      Year = yr[0L],
      Item = character(),
      consumption = double()
    )
  }

  nat_balance <- merge(
    nat_production,
    nat_total_cons,
    by = c("Year", "Item"),
    all = TRUE,
    sort = FALSE
  )
  bal_prod <- nat_balance[["production"]]
  bal_prod[is.na(bal_prod)] <- 0
  bal_cons <- nat_balance[["consumption"]]
  bal_cons[is.na(bal_cons)] <- 0
  bal_exp <- pmax(bal_prod - bal_cons, 0)
  bal_imp <- pmax(bal_cons - bal_prod, 0)
  nat_balance <- data.table::data.table(
    Year = nat_balance[["Year"]],
    Item = nat_balance[["Item"]],
    production = bal_prod,
    consumption = bal_cons,
    export = bal_exp,
    import = bal_imp
  )

  # Imports
  imp_bal <- nat_balance[nat_balance[["import"]] > 0]
  imports <- if (nrow(imp_bal) > 0L && nrow(nat_cons_wide) > 0L) {
    cw_p <- nat_production[nat_cons_wide, on = c("Year", "Item")]
    p_v <- cw_p[["production"]]
    p_v[is.na(p_v)] <- 0
    food <- cw_p[["population_food"]]
    other <- cw_p[["population_other_uses"]]
    f_rum <- cw_p[["livestock_rum"]]
    f_mono <- cw_p[["livestock_mono"]]
    f_aqua <- cw_p[["aquaculture"]]
    feed <- f_rum + f_mono + f_aqua
    demand <- food + other + feed
    loc <- pmin(p_v, demand)

    food_loc <- ifelse(demand > 0, loc * (food / demand), 0)
    other_loc <- ifelse(demand > 0, loc * (other / demand), 0)
    feed_loc <- ifelse(demand > 0, loc * (feed / demand), 0)

    food_gap <- pmax(food - food_loc, 0)
    other_gap <- pmax(other - other_loc, 0)
    feed_gap <- pmax(feed - feed_loc, 0)
    tot_gap <- food_gap + other_gap + feed_gap

    s_food <- ifelse(tot_gap > 0, food_gap / tot_gap, 0)
    s_other <- ifelse(tot_gap > 0, other_gap / tot_gap, 0)
    s_feed <- ifelse(tot_gap > 0, feed_gap / tot_gap, 0)

    s_rum <- ifelse(feed > 0, f_rum / feed, 0)
    s_mono <- ifelse(feed > 0, f_mono / feed, 0)
    s_aqua <- ifelse(feed > 0, f_aqua / feed, 0)

    sh_wide <- data.table::data.table(
      Year = cw_p[["Year"]],
      Item = cw_p[["Item"]],
      population_food = s_food,
      population_other_uses = s_other,
      livestock_rum = s_feed * s_rum,
      livestock_mono = s_feed * s_mono,
      aquaculture = s_feed * s_aqua
    )
    im_j <- sh_wide[imp_bal, on = c("Year", "Item")]
    im_v <- im_j[["import"]]
    for (dc in cons_dests) {
      sv <- im_j[[dc]]
      sv[is.na(sv)] <- 0
      im_j[[dc]] <- im_v * sv
    }
    lk_idx <- .npd_chmatch(im_j[["Item"]], prov_lookup[["Item"]])
    im_j[["Irrig_cat"]] <- prov_lookup[["Irrig_cat"]][lk_idx]
    im_j[["Box"]] <- prov_lookup[["Box"]][lk_idx]
    im_j[["Province_name"]] <- rep("Spain", nrow(im_j))
    im_j[["Origin"]] <- rep("Outside", nrow(im_j))
    .npd_stack_destinies(
      im_j,
      c("Year", "Province_name", "Item", "Irrig_cat", "Box", "Origin"),
      cons_dests,
      drop_nonpositive = TRUE
    )
  } else {
    NULL
  }

  # Export shares
  export_shares <- if (nrow(nat_prod_det) > 0L) {
    tp <- nat_production[
      nat_prod_det[, c("Year", "Item")],
      on = c("Year", "Item")
    ][["production"]]
    sh <- ifelse(!is.na(tp) & tp > 0, nat_prod_det[["production"]] / tp, 0)
    data.table::data.table(
      Year = nat_prod_det[["Year"]],
      Item = nat_prod_det[["Item"]],
      Box = nat_prod_det[["Box"]],
      Irrig_cat = nat_prod_det[["Irrig_cat"]],
      share = sh
    )
  } else {
    data.table::data.table(
      Year = yr[0L],
      Item = character(),
      Box = character(),
      Irrig_cat = character(),
      share = double()
    )
  }

  # Exports
  exp_bal <- nat_balance[nat_balance[["export"]] > 0]
  exports <- if (nrow(exp_bal) > 0L && nrow(export_shares) > 0L) {
    ex_j <- export_shares[
      exp_bal,
      on = c("Year", "Item"),
      allow.cartesian = TRUE
    ]
    sh_v <- ex_j[["share"]]
    sh_v[is.na(sh_v)] <- 0
    mg_e <- ex_j[["export"]] * sh_v
    pos <- which(!is.na(mg_e) & mg_e > 0)
    if (length(pos) > 0L) {
      data.table::data.table(
        Year = ex_j[["Year"]][pos],
        Province_name = rep("Spain", length(pos)),
        Item = ex_j[["Item"]][pos],
        Irrig_cat = ex_j[["Irrig_cat"]][pos],
        Box = ex_j[["Box"]][pos],
        Origin = ex_j[["Box"]][pos],
        Destiny = rep("export", length(pos)),
        MgN = mg_e[pos]
      )
    } else {
      NULL
    }
  } else {
    NULL
  }

  # Soil inputs
  soil_origins <- c(
    "Deposition",
    "Fixation",
    "Synthetic",
    "Livestock",
    "People"
  )
  soil_dests <- c("Cropland", "semi_natural_agroecosystems")
  keep_soil <- .npd_in(og, soil_origins) & .npd_in(ds, soil_dests)
  nat_soil_inputs <- if (any(keep_soil)) {
    sdt <- data.table::data.table(
      Year = yr[keep_soil],
      Item = it[keep_soil],
      Irrig_cat = ir[keep_soil],
      Box = bx[keep_soil],
      Origin = og[keep_soil],
      Destiny = ds[keep_soil],
      MgN = mg[keep_soil]
    )[,
      lapply(.SD, sum, na.rm = TRUE),
      by = c("Year", "Item", "Irrig_cat", "Box", "Origin", "Destiny"),
      .SDcols = "MgN"
    ]
    sdt[["Province_name"]] <- rep("Spain", nrow(sdt))
    sdt[,
      c(
        "Year",
        "Province_name",
        "Item",
        "Irrig_cat",
        "Box",
        "Origin",
        "Destiny",
        "MgN"
      ),
      with = FALSE
    ]
  } else {
    NULL
  }

  # Local detail
  nat_local_detail <- if (
    nrow(nat_balance) > 0L &&
      nrow(nat_consumption) > 0L &&
      nrow(export_shares) > 0L
  ) {
    loc_v <- pmin(nat_balance[["production"]], nat_balance[["consumption"]])
    loc_dt <- data.table::data.table(
      Year = nat_balance[["Year"]],
      Item = nat_balance[["Item"]],
      local = loc_v
    )[loc_v > 0]
    if (nrow(loc_dt) > 0L) {
      tc_v <- nat_total_cons[
        nat_consumption[, c("Year", "Item")],
        on = c("Year", "Item")
      ][["consumption"]]
      ds_dt <- data.table::data.table(
        Year = nat_consumption[["Year"]],
        Item = nat_consumption[["Item"]],
        Destiny = nat_consumption[["Destiny"]],
        destiny_share = ifelse(
          !is.na(tc_v) & tc_v > 0,
          nat_consumption[["consumption"]] / tc_v,
          0
        )
      )
      ld1 <- ds_dt[loc_dt, on = c("Year", "Item"), allow.cartesian = TRUE]
      ld1[["MgN_local"]] <- ld1[["local"]] * ld1[["destiny_share"]]
      ld2 <- export_shares[ld1, on = c("Year", "Item"), allow.cartesian = TRUE]
      mg_l <- ld2[["MgN_local"]] * ld2[["share"]]
      pos <- which(!is.na(ld2[["Box"]]) & !is.na(mg_l) & mg_l > 0)
      if (length(pos) > 0L) {
        data.table::data.table(
          Year = ld2[["Year"]][pos],
          Province_name = rep("Spain", length(pos)),
          Item = ld2[["Item"]][pos],
          Irrig_cat = ld2[["Irrig_cat"]][pos],
          Box = ld2[["Box"]][pos],
          Origin = ld2[["Box"]][pos],
          Destiny = ld2[["Destiny"]][pos],
          MgN = mg_l[pos]
        )
      } else {
        NULL
      }
    } else {
      NULL
    }
  } else {
    NULL
  }

  # Processing losses
  keep_pl <- !is.na(ds) & ds == "processing_losses"
  nat_pl <- if (any(keep_pl)) {
    pldt <- data.table::data.table(
      Year = yr[keep_pl],
      Item = it[keep_pl],
      Irrig_cat = ir[keep_pl],
      Box = bx[keep_pl],
      Origin = og[keep_pl],
      Destiny = ds[keep_pl],
      MgN = mg[keep_pl]
    )[,
      lapply(.SD, sum, na.rm = TRUE),
      by = c("Year", "Item", "Irrig_cat", "Box", "Origin", "Destiny"),
      .SDcols = "MgN"
    ]
    pldt[["Province_name"]] <- rep("Spain", nrow(pldt))
    pldt[,
      c(
        "Year",
        "Province_name",
        "Item",
        "Irrig_cat",
        "Box",
        "Origin",
        "Destiny",
        "MgN"
      ),
      with = FALSE
    ]
  } else {
    NULL
  }

  parts <- Filter(
    Negate(is.null),
    list(nat_local_detail, nat_soil_inputs, exports, imports, nat_pl)
  )
  if (length(parts) == 0L) {
    empty <- tibble::tibble(
      year = yr[0L],
      province_name = character(),
      item = character(),
      irrig_cat = character(),
      box = character(),
      origin = character(),
      destiny = character(),
      mg_n = double()
    )
    return(whep_carry_access(empty, prov_raw))
  }
  combined <- data.table::rbindlist(parts, use.names = TRUE)
  data.table::setorderv(
    combined,
    c("Year", "Item", "Origin", "Destiny"),
    na.last = TRUE
  )
  data.table::setnames(
    combined,
    c(
      "Year",
      "Province_name",
      "Item",
      "Irrig_cat",
      "Box",
      "Origin",
      "Destiny",
      "MgN"
    ),
    c(
      "year",
      "province_name",
      "item",
      "irrig_cat",
      "box",
      "origin",
      "destiny",
      "mg_n"
    )
  )
  .npd_to_tbl(combined, prov_raw)
}


# Splits each `population_food` row into its edible-portion-scaled nitrogen
# (kept as `population_food`) and the inedible remainder, tagged as its own
# `population_food_inedible` destiny so the total stays conserved -- see
# .build_n_prov_destiny_raw()'s roxygen note for why this runs last, after
# .calculate_trade() and every other step that needs the whole-commodity
# total. Downstream consumers that filter destiny == "population_food" (the
# GRAFS plot's {CROPS_TO_POP}/{LIVESTOCK_TO_HUMAN}, build_food_protein_destiny())
# get the edible figure automatically and consistently; a consumer that needs
# the full consumption total for its own balance (grafs_plot_df.R's
# {WASTEWATER} input, {CRPLNDTOTN}) must add population_food_inedible back in
# itself. A missing Edible_portion counts as 1, so no inedible row is created
# for that item. FAO's handbook II.2.12 prescribes waste/refuse conversion
# for edible-portion composition and as-purchased food quantities:
# https://www.fao.org/4/x9892e/X9892e02.htm . Equal N concentrations in edible
# and discarded fractions and missing fraction=1 are the temporary #361
# assumptions, not established by that source. Food-only application was
# retained in https://github.com/eduaguilera/whep/pull/984#issuecomment-5914291539 .
.split_food_inedible_loss <- function(
  destiny_df,
  codes_coefs_items_full = whep_read_file("codes_coefs_items_full"),
  biomass_coefs = whep::biomass_coefs
) {
  df_safe <- if (data.table::is.data.table(destiny_df)) {
    data.table::copy(destiny_df)
  } else {
    destiny_df
  }
  dst <- df_safe[["destiny"]]
  is_food <- !is.na(dst) & dst == "population_food"
  other_idx <- which(!is.na(dst) & dst != "population_food")
  food_idx <- which(is_food)

  if (length(food_idx) == 0L) {
    cols <- lapply(as.list(df_safe), \(v) v[other_idx])
    out <- tibble::new_tibble(cols, nrow = length(other_idx))
    return(whep_carry_access(
      out,
      destiny_df,
      codes_coefs_items_full,
      biomass_coefs
    ))
  }

  it_src <- codes_coefs_items_full[["item"]]
  nb_src <- codes_coefs_items_full[["Name_biomass"]]
  bm_src <- biomass_coefs[["Name_biomass"]]
  ed_src <- biomass_coefs[["Edible_portion"]]

  nb_matched <- nb_src[.npd_chmatch(df_safe[["item"]][food_idx], it_src)]
  ed_frac <- as.numeric(ed_src[.npd_chmatch(nb_matched, bm_src)])
  ed_frac[is.na(ed_frac)] <- 1

  mg_food <- as.numeric(df_safe[["mg_n"]][food_idx])
  edible_mg <- mg_food * ed_frac
  ined_mg_all <- mg_food * (1 - ed_frac)
  keep_ined <- which(!is.na(ined_mg_all) & ined_mg_all > 0)
  ined_idx <- food_idx[keep_ined]

  n_other <- length(other_idx)
  n_food <- length(food_idx)
  n_ined <- length(ined_idx)
  all_idx <- c(other_idx, food_idx, ined_idx)
  cols <- lapply(as.list(df_safe), \(v) v[all_idx])
  if (n_food > 0L) {
    ed_pos <- seq.int(n_other + 1L, n_other + n_food)
    cols[["mg_n"]][ed_pos] <- edible_mg
  }
  if (n_ined > 0L) {
    in_pos <- seq.int(n_other + n_food + 1L, n_other + n_food + n_ined)
    cols[["mg_n"]][in_pos] <- ined_mg_all[keep_ined]
    cols[["destiny"]][in_pos] <- "population_food_inedible"
  }
  out <- tibble::new_tibble(cols, nrow = length(all_idx))
  whep_carry_access(out, destiny_df, codes_coefs_items_full, biomass_coefs)
}

#' @title Per-capita food protein from the Spain N destiny flows
#'
#' @description
#' Converts the `population_food` nitrogen from `create_n_prov_destiny()` /
#' `create_n_nat_destiny()` into per-capita protein supply (nitrogen times
#' 6.25), for comparison against FAOSTAT (`build_food_supply()`).
#'
#' `population_food` is already edible-basis: `.split_food_inedible_loss()`
#' (applied inside both builders) moves the inedible fraction of every food
#' item into its own `population_food_inedible` destiny, so the two bases
#' this function offers are a plain choice of which destinies to sum, not a
#' second application of `Edible_portion`. Applying `Edible_portion` again
#' here would double-discount.
#'
#' @param destiny_df Output of `create_n_prov_destiny()` (per province) or
#'   `create_n_nat_destiny()` (national, `province_name` is `"Spain"`).
#' @param population A tibble with `year`, `province_name`, `population`
#'   (head count) -- e.g. `whep_read_file("population_yg")` renamed from
#'   `Year`, `Province_name`, `Pop_Mpeop_yg` (which is in millions, so needs
#'   `* 1e6`), or `read_population()` filtered to Spain for the national
#'   case.
#' @param protein_basis `"edible_portion"` (default) sums only
#'   `population_food`, matching `build_food_supply()`'s default and its best
#'   agreement with FAOSTAT. `"whole_commodity"` adds
#'   `population_food_inedible` back in, reconstructing the pre-split total.
#'
#' @return A tibble keyed by `year`, `province_name` with
#'   `protein_g_cap_day` and `method_protein_basis`.
#' @export
#'
#' @examples
#' # The head count is a round illustrative value, not a historical figure;
#' # the year and province are picked to match the toy destiny fixture.
#' population <- tibble::tibble(
#'   year = 1862,
#'   province_name = "Huesca",
#'   population = 250000
#' )
#' build_food_protein_destiny(
#'   create_n_prov_destiny(example = TRUE),
#'   population
#' )
#' build_food_protein_destiny(
#'   create_n_prov_destiny(example = TRUE),
#'   population,
#'   protein_basis = "whole_commodity"
#' )
build_food_protein_destiny <- function(
  destiny_df,
  population,
  protein_basis = c("edible_portion", "whole_commodity")
) {
  protein_basis <- rlang::arg_match(protein_basis)

  destinies <- if (protein_basis == "edible_portion") {
    "population_food"
  } else {
    c("population_food", "population_food_inedible")
  }

  keep <- .npd_in(destiny_df[["destiny"]], destinies)
  if (!any(keep) || nrow(population) == 0L) {
    empty <- tibble::tibble(
      year = destiny_df[["year"]][0L],
      province_name = character(),
      protein_g_cap_day = double(),
      method_protein_basis = character()
    )
    return(whep_carry_access(empty, destiny_df, population))
  }
  dt <- data.table::data.table(
    year = destiny_df[["year"]][keep],
    province_name = destiny_df[["province_name"]][keep],
    protein_t = as.numeric(destiny_df[["mg_n"]][keep]) * 6.25
  )[,
    lapply(.SD, sum, na.rm = TRUE),
    by = c("year", "province_name"),
    .SDcols = "protein_t"
  ]
  pop_dt <- data.table::data.table(
    year = population[["year"]],
    province_name = population[["province_name"]],
    population = as.numeric(population[["population"]])
  )
  j <- pop_dt[
    dt,
    on = c("year", "province_name"),
    nomatch = NULL,
    allow.cartesian = TRUE
  ]
  out <- tibble::new_tibble(
    list(
      year = j[["year"]],
      province_name = j[["province_name"]],
      protein_g_cap_day = j[["protein_t"]] * 1e6 / j[["population"]] / 365,
      method_protein_basis = rep(protein_basis, nrow(j))
    ),
    nrow = nrow(j)
  )
  whep_carry_access(out, destiny_df, population)
}

#' @title Production of Cropland, Livestock, and Semi-natural agroecosystems
#' @description Merge items with biomasses.
#'
#' @param npp_ygpit_csv Dataframe with N data.
#' @param names_biomass_cb Dataframe with biomass names and associated item
#' names.
#'
#' @return A list with two merged dataframes: 'crop_area_npp_merged' and
#' 'npp_ygpit_merged'.
#' @keywords internal
#' @noRd
.merge_items_biomass <- function(
  npp_ygpit_csv,
  names_biomass_cb
) {
  cb_nb <- names_biomass_cb[["Name_biomass"]]
  cb_it <- names_biomass_cb[["Item"]]
  if (anyDuplicated(cb_nb) == 0L) {
    src <- if (data.table::is.data.table(npp_ygpit_csv)) {
      data.table::copy(npp_ygpit_csv)
    } else {
      npp_ygpit_csv
    }
    cols <- as.list(src)
    cols[["Item"]] <- cb_it[.npd_chmatch(src[["Name_biomass"]], cb_nb)]
    out <- tibble::new_tibble(cols, nrow = nrow(src))
    return(whep_carry_access(out, npp_ygpit_csv, names_biomass_cb))
  }
  npp_dt <- .npd_as_dt(npp_ygpit_csv)
  cb_dt <- data.table::data.table(Name_biomass = cb_nb, Item = cb_it)
  joined <- cb_dt[npp_dt, on = "Name_biomass", allow.cartesian = TRUE]
  col_ord <- c(names(npp_ygpit_csv), setdiff("Item", names(npp_ygpit_csv)))
  out <- tibble::new_tibble(as.list(joined)[col_ord], nrow = nrow(joined))
  whep_carry_access(out, npp_ygpit_csv, names_biomass_cb)
}

#' @title Crops Production and Residues ----------------------------------------
#'
#' @param crop_area_npp_ygpitr_no_fallow Dataframe excluding fallow.
#'
#' @return A dataframe summarizing total crop production and residues per
#' province and year.
#' @keywords internal
#' @noRd
.summarise_crops_residues <- function(crop_area_npp_ygpitr_no_fallow) {
  if (nrow(crop_area_npp_ygpitr_no_fallow) == 0L) {
    empty <- tibble::tibble(
      Year = crop_area_npp_ygpitr_no_fallow[["Year"]][0L],
      Province_name = character(),
      Name_biomass = character(),
      Item = character(),
      prod_type = character(),
      LandUse = character(),
      Irrig_cat = character(),
      production_fm = double(),
      Box = character()
    )
    return(whep_carry_access(empty, crop_area_npp_ygpitr_no_fallow))
  }
  grp <- c(
    "Year",
    "Province_name",
    "Name_biomass",
    "Item",
    "prod_type",
    "Irrig_cat"
  )
  dt <- data.table::data.table(
    Year = crop_area_npp_ygpitr_no_fallow[["Year"]],
    Province_name = crop_area_npp_ygpitr_no_fallow[["Province_name"]],
    Name_biomass = crop_area_npp_ygpitr_no_fallow[["Name_biomass"]],
    Item = crop_area_npp_ygpitr_no_fallow[["item_cbs"]],
    prod_type = crop_area_npp_ygpitr_no_fallow[["Product_residue"]],
    Irrig_cat = crop_area_npp_ygpitr_no_fallow[["Irrig_cat"]],
    production_fm = as.numeric(crop_area_npp_ygpitr_no_fallow[[
      "Prod_ygpit_Mg"
    ]])
  )
  agg <- dt[,
    lapply(.SD, sum, na.rm = TRUE),
    by = grp,
    .SDcols = "production_fm"
  ]
  data.table::setorderv(agg, grp, na.last = TRUE)
  n_out <- nrow(agg)
  out <- tibble::new_tibble(
    list(
      Year = agg[["Year"]],
      Province_name = agg[["Province_name"]],
      Name_biomass = agg[["Name_biomass"]],
      Item = agg[["Item"]],
      prod_type = agg[["prod_type"]],
      LandUse = rep("Cropland", n_out),
      Irrig_cat = agg[["Irrig_cat"]],
      production_fm = agg[["production_fm"]],
      Box = rep("Cropland", n_out)
    ),
    nrow = n_out
  )
  whep_carry_access(out, crop_area_npp_ygpitr_no_fallow)
}

#' @title Combining all plant production (harvested products and residues,
#' and grazed grass) ----------------------------------------------------------
#'
#' @param npp_ygpit_merged NPP merged data including all biomasses and items.
#'
#' @return A dataframe combining products, residues, and grazed biomass.
#' @keywords internal
#' @noRd
.aggregate_crop_seminatural <- function(
  npp_ygpit_merged,
  crop_area_npp_prod_residue
) {
  lu <- npp_ygpit_merged[["LandUse"]]
  it <- npp_ygpit_merged[["Item"]]
  nb <- npp_ygpit_merged[["Name_biomass"]]

  keep_fl <- !is.na(lu) &
    lu == "Cropland" &
    !is.na(it) &
    it == "Fallow" &
    !is.na(nb) &
    nb == "Fallow"
  fallow_dt <- if (any(keep_fl)) {
    fgrp <- c(
      "Year",
      "Province_name",
      "Name_biomass",
      "Item",
      "LandUse",
      "Irrig_cat"
    )
    fdt <- data.table::data.table(
      Year = npp_ygpit_merged[["Year"]][keep_fl],
      Province_name = npp_ygpit_merged[["Province_name"]][keep_fl],
      Name_biomass = nb[keep_fl],
      Item = it[keep_fl],
      LandUse = lu[keep_fl],
      Irrig_cat = npp_ygpit_merged[["Irrig_cat"]][keep_fl],
      production_fm = as.numeric(npp_ygpit_merged[["GrazedWeeds_MgDM"]][
        keep_fl
      ])
    )[, lapply(.SD, sum, na.rm = TRUE), by = fgrp, .SDcols = "production_fm"]
    data.table::setorderv(fdt, fgrp, na.last = TRUE)
    fdt[["prod_type"]] <- rep("Grass", nrow(fdt))
    fdt[["Box"]] <- rep("Cropland", nrow(fdt))
    fdt
  } else {
    NULL
  }

  keep_sn <- !is.na(lu) & lu != "Cropland"
  sn_dt <- if (any(keep_sn)) {
    n_sn <- sum(keep_sn)
    grazed <- as.numeric(npp_ygpit_merged[["GrazedWeeds_MgDM"]][keep_sn]) +
      as.numeric(npp_ygpit_merged[["GrazedAcorns_MgDM"]][keep_sn]) +
      as.numeric(npp_ygpit_merged[["GrazedFodder_MgDM"]][keep_sn])
    prod_v <- as.numeric(npp_ygpit_merged[["Prod_ygpit_Mg"]][keep_sn])
    res_v <- as.numeric(npp_ygpit_merged[["Used_Residue_MgFM"]][keep_sn])
    idx <- rep(seq_len(n_sn), each = 3L)
    data.table::data.table(
      Year = npp_ygpit_merged[["Year"]][keep_sn][idx],
      Province_name = npp_ygpit_merged[["Province_name"]][keep_sn][idx],
      Name_biomass = nb[keep_sn][idx],
      Item = it[keep_sn][idx],
      LandUse = lu[keep_sn][idx],
      Irrig_cat = npp_ygpit_merged[["Irrig_cat"]][keep_sn][idx],
      production_fm = as.numeric(rbind(grazed, prod_v, res_v)),
      prod_type = rep(c("Grass", "Product", "Residue"), times = n_sn),
      Box = rep("semi_natural_agroecosystems", n_sn * 3L)
    )
  } else {
    NULL
  }

  parts <- Filter(
    Negate(is.null),
    list(.npd_as_dt(crop_area_npp_prod_residue), fallow_dt, sn_dt)
  )
  combined <- data.table::rbindlist(parts, use.names = TRUE, fill = TRUE)
  .npd_to_tbl(combined, npp_ygpit_merged, crop_area_npp_prod_residue)
}

#' @title Livestock Production -------------------------------------------------
#'
#' @param livestock_prod_ygps A dataframe including livestock production data.
#'
#' @return A dataframe formatted for integration with other production data.
#' @keywords internal
#' @noRd
.prepare_livestock_production <- function(livestock_prod_ygps) {
  livestock <- livestock_prod_ygps |>
    dplyr::rename(Item = item_cbs) |>
    dplyr::select(
      Year,
      Province_name,
      Item,
      Name_biomass,
      Prod_Mg
    ) |>
    dplyr::mutate(
      Box = "Livestock",
      prod_type = "Product"
    )

  livestock
}

#' @title Combine Cropland, Semi_natural_agroecosystems and Livestock ----------
#'
#' @param combined_biomasses Dataframe of crop production.
#' @param semi_natural_agroecosystems Dataframe of production from semi-natural
#' agroecosystems.
#' @param livestock Dataframe of livestock production.
#'
#' @return Combined dataframe of all production systems.
#' @keywords internal
#' @noRd
.combine_production_boxes <- function(
  combined_biomasses,
  livestock
) {
  grafs_prod_combined <- dplyr::bind_rows(
    combined_biomasses,
    livestock |>
      dplyr::rename(production_fm = Prod_Mg)
  )

  grafs_prod_combined
}

#' @title Seed production per province, based on national seed rate per Area
#' @description Calculates the amount of seeds used per province and subtracts
#' it from total production.
#' COMMENT: in a few cases, seeds are higher then production, so that we get
#' negative values. When the share is over 50%, it is therefore set back to 50%.
#'
#' @param npp_ygpit_csv Dataframe containing crop area by province.
#' @param pie_full_destinies_fm Dataframe containing domestic supply by
#' destiny, including seed usage.
#' @param grafs_prod_combined Dataframe with total production values.
#'
#' @return A dataframe with production values after subtracting seed usage.
#' @keywords internal
#' @noRd
.remove_seeds_from_system <- function(
  npp_ygpit_merged,
  pie_full_destinies_fm,
  grafs_prod_combined
) {
  lu <- npp_ygpit_merged[["LandUse"]]
  keep_c <- !is.na(lu) & lu == "Cropland"
  cropland_area <- if (any(keep_c)) {
    data.table::data.table(
      Year = npp_ygpit_merged[["Year"]][keep_c],
      Province_name = npp_ygpit_merged[["Province_name"]][keep_c],
      Item = npp_ygpit_merged[["Item"]][keep_c],
      Area_ha = as.numeric(npp_ygpit_merged[["Area_ygpit_ha"]][keep_c])
    )[,
      lapply(.SD, sum, na.rm = TRUE),
      by = c("Year", "Province_name", "Item"),
      .SDcols = "Area_ha"
    ]
  } else {
    data.table::data.table(
      Year = npp_ygpit_merged[["Year"]][0L],
      Province_name = character(),
      Item = character(),
      Area_ha = double()
    )
  }

  el <- pie_full_destinies_fm[["Element"]]
  ds <- pie_full_destinies_fm[["Destiny"]]
  keep_s <- !is.na(el) & el == "Domestic_supply" & !is.na(ds) & ds == "Seed"
  seed_rates <- if (any(keep_s) && nrow(cropland_area) > 0L) {
    seed_tot <- data.table::data.table(
      Year = pie_full_destinies_fm[["Year"]][keep_s],
      Item = pie_full_destinies_fm[["Item"]][keep_s],
      Seed_total = as.numeric(pie_full_destinies_fm[["Value_destiny"]][keep_s])
    )[,
      lapply(.SD, sum, na.rm = TRUE),
      by = c("Year", "Item"),
      .SDcols = "Seed_total"
    ]
    nat_area <- cropland_area[,
      lapply(.SD, sum, na.rm = TRUE),
      by = c("Year", "Item"),
      .SDcols = "Area_ha"
    ]
    sr <- nat_area[seed_tot, on = c("Year", "Item")]
    na_v <- sr[["Area_ha"]]
    sr_v <- ifelse(!is.na(na_v) & na_v > 0, sr[["Seed_total"]] / na_v, 0)
    seed_ref <- data.table::data.table(
      Year = sr[["Year"]],
      Item = sr[["Item"]],
      Seed_rate_per_ha = sr_v
    )
    ca_s <- seed_ref[cropland_area, on = c("Year", "Item")]
    r_v <- ca_s[["Seed_rate_per_ha"]]
    r_v[is.na(r_v)] <- 0
    data.table::data.table(
      Year = ca_s[["Year"]],
      Province_name = ca_s[["Province_name"]],
      Item = ca_s[["Item"]],
      Seeds_used_MgFM = ca_s[["Area_ha"]] * r_v
    )
  } else {
    data.table::data.table(
      Year = cropland_area[["Year"]][0L],
      Province_name = character(),
      Item = character(),
      Seeds_used_MgFM = double()
    )
  }

  # Substracting the Seed data from Production in grafs_prod_combined.
  # Seed only comes off the Product row, not Residue/Grass rows for the
  # same item.
  prod_safe <- if (data.table::is.data.table(grafs_prod_combined)) {
    data.table::copy(grafs_prod_combined)
  } else {
    grafs_prod_combined
  }
  n_p <- nrow(prod_safe)
  if (n_p == 0L) {
    return(whep_carry_access(
      tibble::new_tibble(as.list(prod_safe), nrow = 0L),
      npp_ygpit_merged,
      pie_full_destinies_fm,
      grafs_prod_combined
    ))
  }
  seeds_raw <- if (nrow(seed_rates) > 0L) {
    key_dt <- data.table::data.table(
      Year = prod_safe[["Year"]],
      Province_name = prod_safe[["Province_name"]],
      Item = prod_safe[["Item"]]
    )
    seed_rates[key_dt, on = c("Year", "Province_name", "Item")][[
      "Seeds_used_MgFM"
    ]]
  } else {
    rep(NA_real_, n_p)
  }
  seeds_raw[is.na(seeds_raw)] <- 0
  pt <- prod_safe[["prod_type"]]
  pfm <- prod_safe[["production_fm"]]
  is_prod <- pt == "Product"
  seeds_use <- ifelse(is_prod, seeds_raw, 0)
  half_p <- 0.5 * pfm
  capped <- ifelse(is_prod, ifelse(seeds_use > half_p, half_p, seeds_use), 0)
  cols <- as.list(prod_safe)
  cols[["production_fm"]] <- pfm - capped
  out <- tibble::new_tibble(cols, nrow = n_p)
  whep_carry_access(
    out,
    npp_ygpit_merged,
    pie_full_destinies_fm,
    grafs_prod_combined
  )
}

#' @title Structuring dataset (GrazedWeeds and Used_Residues in ProductionFM)
#' @description Replace production_fm with GrazedWeeds_MgDM (for Fallow).
#'
#' @param grafs_prod_combined_no_seeds Dataframe of production without seeds.
#' @param biomass_coefs Output of `whep_read_file("biomass_coefs")`, used to
#' convert grazed grass from DM to FM with the same `Residue_kgDM_kgFM`
#' coefficient `.convert_fm_dm_n()` later converts it back with, instead of
#' a second, independent hardcoded copy of that number.
#'
#' @return A dataframe with added grass and wood production.
#' @keywords internal
#' @noRd
.add_grass_wood <- function(grafs_prod_combined_no_seeds, biomass_coefs) {
  grass_dm_to_fm <- biomass_coefs[["Residue_kgDM_kgFM"]][
    !is.na(biomass_coefs[["Name_biomass"]]) &
      biomass_coefs[["Name_biomass"]] == "Grass"
  ]

  pfm <- grafs_prod_combined_no_seeds[["production_fm"]]
  keep <- !is.na(pfm)
  grp8 <- c(
    "Year",
    "Province_name",
    "Name_biomass",
    "Item",
    "Box",
    "LandUse",
    "Irrig_cat",
    "prod_type"
  )
  if (!any(keep)) {
    empty <- tibble::tibble(
      Year = grafs_prod_combined_no_seeds[["Year"]][0L],
      Province_name = character(),
      Name_biomass = character(),
      Item = character(),
      Box = character(),
      LandUse = character(),
      Irrig_cat = character(),
      prod_type = character(),
      production_fm = double()
    )
    return(whep_carry_access(
      empty,
      grafs_prod_combined_no_seeds,
      biomass_coefs
    ))
  }

  pt <- grafs_prod_combined_no_seeds[["prod_type"]][keep]
  nb <- grafs_prod_combined_no_seeds[["Name_biomass"]][keep]
  it <- grafs_prod_combined_no_seeds[["Item"]][keep]
  bx <- grafs_prod_combined_no_seeds[["Box"]][keep]
  pfm_k <- as.numeric(pfm[keep])

  is_grass <- !is.na(pt) & pt == "Grass"
  is_flw <- is_grass & !is.na(nb) & nb == "Fallow"
  is_oth_grass <- is_grass & !is_flw
  fw_bms <- c(
    "Holm oak forest",
    "Holm oak",
    "Conifers",
    "Mediterranean shrubland"
  )
  is_fw <- !is.na(pt) &
    pt == "Residue" &
    !is.na(bx) &
    bx != "Cropland" &
    .npd_in(nb, fw_bms)

  # Forest and shrubland residue outside cropland becomes `Firewood`,
  # which `codes_coefs_items_full` resolves to `Average wood` -- the
  # same row the harvested `Wood` item reads. Physically this side is
  # branches and bark and the other is stemwood, so
  # `.apply_wood_tissue_n()` prices the two apart (whep#932).
  it[is_flw] <- "Fallow"
  it[is_oth_grass] <- "Grassland"
  it[is_fw] <- "Firewood"

  nb[is_grass & !is.na(it) & it == "Grassland"] <- "Grass"
  nb[!is.na(it) & it == "Firewood"] <- "Firewood"

  conv_grass <- is_grass & !is.na(it) & it == "Grassland"
  if (any(conv_grass)) {
    pfm_k[conv_grass] <- pfm_k[conv_grass] / grass_dm_to_fm
  }

  dt <- data.table::data.table(
    Year = grafs_prod_combined_no_seeds[["Year"]][keep],
    Province_name = grafs_prod_combined_no_seeds[["Province_name"]][keep],
    Name_biomass = nb,
    Item = it,
    Box = bx,
    LandUse = grafs_prod_combined_no_seeds[["LandUse"]][keep],
    Irrig_cat = grafs_prod_combined_no_seeds[["Irrig_cat"]][keep],
    prod_type = pt,
    production_fm = pfm_k
  )
  agg <- dt[,
    lapply(.SD, sum, na.rm = TRUE),
    by = grp8,
    .SDcols = "production_fm"
  ]
  data.table::setorderv(agg, grp8, na.last = TRUE)
  .npd_to_tbl(agg, grafs_prod_combined_no_seeds, biomass_coefs)
}

#' @title Spain processing coefficients -----------------------------------------
#' @description Filters `get_processing_coefs()` down to Spain and relabels it
#' to the Item/ProcessedItem convention used throughout this file: the builder
#' names its two sides `item_cbs_code_to_process` (the primary input, e.g.
#' `"Cottonseed"`) and `item_cbs_code_processed` (the output, e.g.
#' `"Cottonseed Cake"`). Both arrive as codes, so the names are attached here.
#'
#' Spain is selected on `polity_code` (resolving legacy inputs via
#' `.ensure_polity_key()` at Boundary 1), never on a name column: joining on
#' names has caused silent drops elsewhere in the package.
#'
#' @param processing_coefs Output of `get_processing_coefs()`.
#'
#' @return A dataframe with Year, Item, ProcessedItem, value_to_process, cf.
#' @keywords internal
#' @noRd
.spain_processing_coefs <- function(processing_coefs) {
  .ensure_polity_key(processing_coefs) |>
    dplyr::filter(
      .data$polity_code == .spain_polity_code,
      !is.na(.data$final_conversion_factor),
      .data$final_conversion_factor > 0
    ) |>
    add_item_cbs_name(
      code_column = "item_cbs_code_to_process",
      name_column = "Item"
    ) |>
    add_item_cbs_name(
      code_column = "item_cbs_code_processed",
      name_column = "ProcessedItem"
    ) |>
    dplyr::transmute(
      Year = year,
      Item,
      ProcessedItem,
      value_to_process,
      cf = final_conversion_factor
    )
}

#' @title National production by item ---------------------------------------
#' @description Sums province-level production to a national total per item
#' and year, used as the denominator for processing shares.
#'
#' @param prod_combined_boxes Dataframe with production_fm by province.
#'
#' @return A dataframe with Year, Item, national_production_fm.
#' @keywords internal
#' @noRd
.national_item_production <- function(prod_combined_boxes) {
  if (nrow(prod_combined_boxes) == 0L) {
    empty <- tibble::tibble(
      Year = prod_combined_boxes[["Year"]][0L],
      Item = character(),
      national_production_fm = double()
    )
    return(whep_carry_access(empty, prod_combined_boxes))
  }
  dt <- data.table::data.table(
    Year = prod_combined_boxes[["Year"]],
    Item = prod_combined_boxes[["Item"]],
    national_production_fm = as.numeric(prod_combined_boxes[["production_fm"]])
  )[,
    lapply(.SD, sum, na.rm = TRUE),
    by = c("Year", "Item"),
    .SDcols = "national_production_fm"
  ]
  .npd_to_tbl(dt, prod_combined_boxes)
}

#' @title Processing shares by item -------------------------------------------
#' @description Computes the national fraction of each item's production
#' that goes to processing, capped at 1. An item can yield several
#' ProcessedItem outputs, which repeat the same `value_to_process` — the
#' builder carries it on the input side, so the repeats are exact rather than
#' equal up to rounding. They are collapsed to a single value per Year/Item so
#' downstream joins don't duplicate rows.
#'
#' @param spain_coefs Output of `.spain_processing_coefs()`.
#' @param national_production Output of `.national_item_production()`.
#'
#' @return A dataframe with Year, Item, share_processing.
#' @keywords internal
#' @noRd
.calculate_processing_shares <- function(
  spain_coefs,
  national_production
) {
  spain_coefs |>
    dplyr::summarise(
      value_to_process = mean(value_to_process, na.rm = TRUE),
      .by = c(Year, Item)
    ) |>
    dplyr::left_join(national_production, by = c("Year", "Item")) |>
    dplyr::mutate(
      national_production_fm = dplyr::coalesce(national_production_fm, 0),
      share_processing = dplyr::if_else(
        national_production_fm > 0,
        pmin(value_to_process / national_production_fm, 1),
        0
      )
    ) |>
    dplyr::select(Year, Item, share_processing)
}

#' @title Processing amount that exceeds domestic production -----------------
#' @description `.calculate_processing_shares()` caps the domestic-production
#' share of processing at 1, so an item whose true processing volume
#' (`value_to_process`) exceeds what the country grows itself -- Spain's
#' soybean crush runs almost entirely on imported beans -- silently drops
#' the excess instead of counting it as a raw-material import. This computes
#' that dropped amount instead of discarding it, so
#' `.calculate_processed_amounts()` can add it back as processing volume fed
#' by imports rather than domestic supply. `.warn_processing_excess()` also
#' surfaces it (#1014), so a caller who has read the warning can muffle it.
#'
#' @param spain_coefs Output of `.spain_processing_coefs()`.
#' @param national_production Output of `.national_item_production()`.
#'
#' @return A dataframe with Year, Item, value_to_process,
#' national_production_fm and excess_fm (tonnes FM of processing volume above
#' domestic production, 0 where there is none).
#' @keywords internal
#' @noRd
.calculate_processing_excess <- function(spain_coefs, national_production) {
  spain_coefs |>
    dplyr::summarise(
      value_to_process = mean(value_to_process, na.rm = TRUE),
      .by = c(Year, Item)
    ) |>
    dplyr::left_join(national_production, by = c("Year", "Item")) |>
    dplyr::mutate(
      national_production_fm = dplyr::coalesce(national_production_fm, 0),
      excess_fm = pmax(value_to_process - national_production_fm, 0)
    )
}

#' @title Warn about processing volume the share cap leaves out ---------------
#' @description Surfaces `.calculate_processing_excess()` so the capped
#' volume is never dropped silently. The warning carries class
#' `whep_processing_excess`, so a caller who has read it can muffle it.
#'
#' @param excess Output of `.calculate_processing_excess()`.
#'
#' @return `excess`, unchanged.
#' @keywords internal
#' @noRd
.warn_processing_excess <- function(excess) {
  dropped <- excess |> dplyr::filter(excess_fm > 0)
  if (nrow(dropped) == 0) {
    return(excess)
  }

  # Two different gaps: the share cap binding on an item Spain does grow
  # (soybeans), and processing of an item this pipeline never produces at
  # all (second-stage inputs such as Wine or Molasses, or unproduced oils),
  # whose share is 0 rather than capped.
  capped <- dropped |> dplyr::filter(national_production_fm > 0)
  unproduced <- dropped |> dplyr::filter(national_production_fm <= 0)
  total <- .format_tonnes(sum(dropped$excess_fm))

  cli::cli_warn(
    c(
      "Processing volume above domestic production is left out:
       {total} t FM (#1014).",
      i = "Its outputs are booked as imports of the processed items, not of
           the primary item they were made from.",
      .excess_bullets(capped, "Above domestic production (share capped at 1)"),
      .excess_bullets(unproduced, "No domestic production of the input")
    ),
    class = "whep_processing_excess"
  )

  excess
}

#' @title Bullet lines for one group of the processing excess -----------------
#' @description Formats the five largest items of `rows` as cli bullets under
#' a heading, for `.warn_processing_excess()`.
#'
#' @param rows Rows of `.calculate_processing_excess()` with `excess_fm > 0`.
#' @param heading Heading line for the group.
#'
#' @return A named character vector of cli bullets, empty when `rows` is.
#' @keywords internal
#' @noRd
.excess_bullets <- function(rows, heading) {
  if (nrow(rows) == 0) {
    return(character(0))
  }
  by_item <- rows |>
    dplyr::summarise(
      excess_fm = sum(excess_fm),
      n_years = dplyr::n_distinct(Year),
      .by = Item
    ) |>
    dplyr::arrange(dplyr::desc(excess_fm))
  top <- utils::head(by_item, 5)
  lines <- sprintf(
    "  %s: %s t over %d year%s",
    top$Item,
    .format_tonnes(top$excess_fm),
    top$n_years,
    ifelse(top$n_years == 1, "", "s")
  )
  header <- sprintf(
    "%s: %d item%s, %s t.",
    heading,
    nrow(by_item),
    ifelse(nrow(by_item) == 1, "", "s"),
    .format_tonnes(sum(by_item$excess_fm))
  )
  c("*" = header, rlang::set_names(lines, rep(" ", length(lines))))
}

#' @title Round tonnes and add thousands separators ---------------------------
#' @param x Numeric vector of tonnes.
#' @return A character vector.
#' @keywords internal
#' @noRd
.format_tonnes <- function(x) {
  format(round(x), big.mark = ",", trim = TRUE, scientific = FALSE)
}

#' @title Backfill early-year processing shares -------------------------------
#' @description `processing_coefs` only covers years from 1961 onward. For
#' each Item, its earliest observed share_processing (1961) is copied back
#' to every year from `first_year` up to (but not including) that first
#' observed year, matching the original workflow's assumption that
#' pre-1961 processing behaved like 1961.
#'
#' @param processing_shares Output of `.calculate_processing_shares()`.
#' @param first_year Earliest year present in the production data.
#'
#' @return `processing_shares` extended with backfilled early-year rows.
#' @keywords internal
#' @noRd
.backfill_processing_shares <- function(processing_shares, first_year) {
  .npd_expand_year_fill(processing_shares, "Item", first_year, "back")
}

#' @title Forward-fill late-year processing shares ----------------------------
#' @description Individual items stop being observed before production does.
#' Each Item's own latest observed share_processing is copied forward to every
#' year from that last observed year up to `last_year`, mirroring
#' `.backfill_processing_shares()`'s treatment of the pre-1961 years.
#'
#' This used to carry every item across two whole years, because the frozen
#' `processing_coefs` pin ended in 2021 while production ran further. Reading
#' `get_processing_coefs()` instead removes that: the coefficients now end
#' where FAOSTAT's own reporting does. What remains is the genuinely short
#' series -- coconuts stop in 2002, sugar cane in 2008 and palm kernels in
#' 2018 -- all of which are negligible in Spain.
#'
#' @param processing_shares Output of `.calculate_processing_shares()`.
#' @param last_year Latest year present in the production data.
#'
#' @return `processing_shares` extended with forward-filled late-year rows.
#' @keywords internal
#' @noRd
.forwardfill_processing_shares <- function(processing_shares, last_year) {
  .npd_expand_year_fill(processing_shares, "Item", last_year, "forward")
}

#' @title Backfill early-year processing cf/output mapping --------------------
#' @description `processing_coefs` only covers years from 1961 onward. For
#' each Item/ProcessedItem pair, its earliest observed row (1961) is copied
#' back to every year from `first_year` up to (but not including) that
#' first observed year. Without this, pre-1961 processed mass (subtracted
#' via the backfilled share) would have no ProcessedItem to convert into,
#' silently disappearing instead of showing up as output.
#'
#' @param spain_coefs Output of `.spain_processing_coefs()`.
#' @param first_year Earliest year present in the production data.
#'
#' @return `spain_coefs` extended with backfilled early-year rows.
#' @keywords internal
#' @noRd
.backfill_processing_cf <- function(spain_coefs, first_year) {
  .npd_expand_year_fill(
    spain_coefs,
    c("Item", "ProcessedItem"),
    first_year,
    "back"
  )
}

#' @title Forward-fill late-year processing cf/output mapping -----------------
#' @description Individual Item/ProcessedItem pairs stop being observed before
#' production does. Each pair's own latest observed row is copied forward to
#' every year from that last observed year up to `last_year`, mirroring
#' `.backfill_processing_cf()`'s treatment of the pre-1961 years.
#'
#' As with `.forwardfill_processing_shares()`, this no longer spans the two
#' years the frozen `processing_coefs` pin was missing; what remains is the
#' coconut, sugar cane and palm kernel pairs, which stop in 2002, 2008 and
#' 2018 respectively.
#'
#' @param spain_coefs Output of `.spain_processing_coefs()`.
#' @param last_year Latest year present in the production data.
#'
#' @return `spain_coefs` extended with forward-filled late-year rows.
#' @keywords internal
#' @noRd
.forwardfill_processing_cf <- function(spain_coefs, last_year) {
  .npd_expand_year_fill(
    spain_coefs,
    c("Item", "ProcessedItem"),
    last_year,
    "forward"
  )
}

#' @title Forward-fill late-year province population --------------------------
#' @description For each Province_name, its latest observed row is copied
#' forward to every year from that last observed year up to `last_year`.
#' Population changes little year to year, so reusing the last known year is a
#' safe approximation, on the same reasoning as the processing-coefficient
#' forward-fill.
#'
#' The `population_yg` pin reached only 2021 until whep#812 refreshed it to
#' 1860-2023, so in practice this now fills nothing unless production runs past
#' the population series again.
#'
#' @param population_yg Raw dataframe from `whep_read_file("population_yg")`.
#' @param last_year Latest year present in the production data.
#'
#' @return `population_yg` extended with forward-filled late-year rows.
#' @keywords internal
#' @noRd
.forwardfill_population <- function(population_yg, last_year) {
  .npd_expand_year_fill(population_yg, "Province_name", last_year, "forward")
}

#' @title Processed and non-processed production amounts -----------------------
#' @description Splits cropland production into a non-processed remainder
#' and, separately, the processed-item quantities it yields. Only Cropland
#' rows are considered for processing; other boxes pass through unchanged.
#'
#' The substitution is N-conserving by construction: the N removed from the
#' primary item is exactly the N credited to its processed outputs plus the N
#' booked as `"processing_losses"`. See `.processing_n_scaling()` for why that
#' needs enforcing and what it costs.
#'
#' Processing volume above domestic production
#' (`.calculate_processing_shares()`'s `share_processing` cap) is left out
#' of `processed_fm` here, not added back in: Spain's soybean crush runs
#' almost entirely on imported beans, and crediting that processed volume
#' to Cropland while also booking the same beans as the primary item's own
#' import (as an earlier version of this function did, #1014) double-counts
#' the N once as domestic cake production and once as an imported raw
#' material. The generic local/import trade split
#' (`.split_local_consumption()`/`.split_import_consumption()`) already
#' books the resulting shortfall in the *processed* item's own supply as
#' that item's import, correctly and without a second booking.
#' `.warn_processing_excess()` still surfaces the dropped volume so it is
#' never silently invisible.
#'
#' @param prod_combined_boxes Dataframe with production_fm by province.
#' @param processing_shares Output of `.calculate_processing_shares()`.
#' @param spain_coefs Output of `.spain_processing_coefs()`.
#' @param coefs Named list with `items` (`codes_coefs_items_full`) and
#' `biomass` (`biomass_coefs`), used to price each item's N per tonne FM.
#'
#' @return A list with 'non_processed', 'processed_items' and
#' 'processing_losses' dataframes.
#' @keywords internal
#' @noRd
.calculate_processed_amounts <- function(
  prod_combined_boxes,
  processing_shares,
  spain_coefs,
  coefs,
  include_support = FALSE
) {
  pcb_dt <- .npd_as_dt(prod_combined_boxes)
  ps_dt <- .npd_as_dt(processing_shares)
  cand_dt <- ps_dt[pcb_dt, on = c("Year", "Item"), allow.cartesian = TRUE]
  sp_v <- cand_dt[["share_processing"]]
  sp_v[is.na(sp_v)] <- 0
  bx_v <- cand_dt[["Box"]]
  sp_v[is.na(bx_v) | bx_v != "Cropland"] <- 0
  cand_dt[["share_processing"]] <- sp_v
  cand_dt[["processed_fm"]] <- cand_dt[["production_fm"]] * sp_v
  col_ord <- c(
    names(prod_combined_boxes),
    setdiff(
      c("share_processing", "processed_fm"),
      names(prod_combined_boxes)
    )
  )
  candidate <- tibble::new_tibble(
    as.list(cand_dt)[col_ord],
    nrow = nrow(cand_dt)
  ) |>
    whep_carry_access(prod_combined_boxes, processing_shares)

  outputs <- .expand_processed_items(candidate, spain_coefs, coefs$items)
  scaling <- .processing_n_scaling(candidate, outputs, coefs)

  result <- list(
    non_processed = .subtract_processed_mass(candidate, scaling),
    processed_items = .scale_processed_items(outputs, scaling),
    processing_losses = .compute_processing_losses(candidate, scaling)
  )
  if (include_support) {
    result$processing_support <- .processing_crop_support(
      candidate,
      outputs,
      scaling,
      coefs
    )
  }
  result
}


#' @title Expand processed input mass into processed item quantities -----------
#' @description Aggregates the processed input mass per item and converts it
#' into each of its processed-item outputs using the conversion factor.
#'
#' The conversion factors are per-output and are *not* co-product shares of a
#' single physical process: `R/supply_use.R` documents them as the outputs of
#' a *virtual* process (e.g. 'Wheat and products processing'), so they can sum
#' to well above 1 for one input item (5.2 for maize in Spain in 2000, where
#' beer and starch are water-diluted). Applying them all to the same input
#' mass therefore over-produces, which is why the caller rescales the result
#' via `.processing_n_scaling()`.
#'
#' @param candidate Production rows joined with share_processing and
#' processed_fm, as built by `.calculate_processed_amounts()`.
#' @param spain_coefs Output of `.spain_processing_coefs()`.
#' @param codes_coefs_items_full Item-to-group lookup (`coefs$items`), used to
#' assign each processed output its own Box instead of assuming every
#' processed item is Cropland -- the processing coefficient table
#' occasionally carries a stray coefficient mapping a Cropland input to a
#' non-cropland output (e.g. a tiny, spurious "Butter, Ghee" conversion),
#' which previously booked that output as Cropland production too.
#'
#' @return A dataframe with Year, Province_name, Name_biomass, Item, Box,
#' production_fm, prod_type and the primary Item it came from (`from_item`) —
#' one row per processed item, per province.
#' @keywords internal
#' @noRd
.expand_processed_items <- function(
  candidate,
  spain_coefs,
  codes_coefs_items_full
) {
  # Cropland is the default Box for a processed output (flour, oil, wine,
  # ...), since that is what this function is meant to represent. It is
  # overridden only when the output item's own classification is
  # unambiguously something else -- Crop products/Primary crops/crop residue
  # already map to Cropland, so they are left out of this lookup on purpose.
  grp_src <- codes_coefs_items_full[["group"]]
  grp_src[!is.na(grp_src) & grp_src == "Additives"] <- "Agro-industry"
  item_box_src <- rep(NA_character_, length(grp_src))
  item_box_src[.npd_in(grp_src, c("Livestock products", "Livestock"))] <-
    "Livestock"
  is_af <- .npd_in(grp_src, c("Agro-industry", "Fish"))
  item_box_src[is_af] <- grp_src[is_af]
  box_items <- codes_coefs_items_full[["item"]]

  if (nrow(candidate) == 0L || nrow(spain_coefs) == 0L) {
    empty <- tibble::tibble(
      Year = candidate[["Year"]][0L],
      Province_name = character(),
      Name_biomass = character(),
      Item = character(),
      from_item = character(),
      Box = character(),
      production_fm = double(),
      prod_type = character()
    )
    return(whep_carry_access(
      empty,
      candidate,
      spain_coefs,
      codes_coefs_items_full
    ))
  }

  c_dt <- data.table::data.table(
    Year = candidate[["Year"]],
    Province_name = candidate[["Province_name"]],
    Name_biomass = candidate[["Name_biomass"]],
    Item = candidate[["Item"]],
    processed_fm = as.numeric(candidate[["processed_fm"]])
  )[,
    lapply(.SD, sum, na.rm = TRUE),
    by = c("Year", "Province_name", "Name_biomass", "Item"),
    .SDcols = "processed_fm"
  ]
  sc_dt <- data.table::data.table(
    Year = spain_coefs[["Year"]],
    Item = spain_coefs[["Item"]],
    ProcessedItem = spain_coefs[["ProcessedItem"]],
    cf = as.numeric(spain_coefs[["cf"]])
  )
  j <- sc_dt[c_dt, on = c("Year", "Item"), allow.cartesian = TRUE]
  j <- j[!is.na(j[["ProcessedItem"]])]
  if (nrow(j) == 0L) {
    empty <- tibble::tibble(
      Year = candidate[["Year"]][0L],
      Province_name = character(),
      Name_biomass = character(),
      Item = character(),
      from_item = character(),
      Box = character(),
      production_fm = double(),
      prod_type = character()
    )
    return(whep_carry_access(
      empty,
      candidate,
      spain_coefs,
      codes_coefs_items_full
    ))
  }

  if (anyDuplicated(box_items) == 0L) {
    ib <- item_box_src[.npd_chmatch(j[["ProcessedItem"]], box_items)]
    bx <- ifelse(is.na(ib), "Cropland", ib)
    n_j <- nrow(j)
    out <- tibble::new_tibble(
      list(
        Year = j[["Year"]],
        Province_name = j[["Province_name"]],
        Name_biomass = j[["Name_biomass"]],
        Item = j[["ProcessedItem"]],
        from_item = j[["Item"]],
        Box = bx,
        production_fm = j[["processed_fm"]] * j[["cf"]],
        prod_type = rep("Product", n_j)
      ),
      nrow = n_j
    )
    return(whep_carry_access(
      out,
      candidate,
      spain_coefs,
      codes_coefs_items_full
    ))
  }
  box_dt <- data.table::data.table(
    ProcessedItem = box_items,
    item_box = item_box_src
  )
  j2 <- box_dt[j, on = "ProcessedItem", allow.cartesian = TRUE]
  ib <- j2[["item_box"]]
  bx <- ifelse(is.na(ib), "Cropland", ib)
  n_j <- nrow(j2)
  out <- tibble::new_tibble(
    list(
      Year = j2[["Year"]],
      Province_name = j2[["Province_name"]],
      Name_biomass = j2[["Name_biomass"]],
      Item = j2[["ProcessedItem"]],
      from_item = j2[["Item"]],
      Box = bx,
      production_fm = j2[["processed_fm"]] * j2[["cf"]],
      prod_type = rep("Product", n_j)
    ),
    nrow = n_j
  )
  whep_carry_access(out, candidate, spain_coefs, codes_coefs_items_full)
}

#' @title N-conserving scaling for the processing substitution -----------------
#' @description Nitrogen is an element: milling, crushing and fermenting can
#' move it between products but cannot create or destroy it. The raw
#' conversion factors respect neither bound — measured against the pins, the
#' unscaled substitution created up to +7.8% of Spain's annual production N
#' (maize/wheat/barley, whose factors sum to ~5) and destroyed up to 2.8%
#' (grapes, olives and sugar beet, whose outputs — wine, oil, sugar — are
#' nearly N-free). This computes, per province-year and primary item, the two
#' factors that close the balance:
#'
#' - `output_scale` caps the processed outputs at the N actually available in
#'   the input, scaling all of an input's outputs equally so their relative
#'   mix is untouched.
#' - `processing_loss_n` is the N removed from the primary item that the
#'   named outputs do not account for.
#'
#' The whole of the primary item's processed mass leaves its own accounting;
#' the share of its N not credited to a named output is not discarded, it is
#' tracked separately as a `"processing_losses"` destiny by
#' `.compute_processing_losses()` (grape pomace, olive cake, beet pulp and
#' similar agro-industry residues), so the balance stays exact without
#' attributing that N to the primary item's own destinies.
#'
#' @param candidate Production rows with processed_fm, as built by
#' `.calculate_processed_amounts()`.
#' @param outputs Output of `.expand_processed_items()`.
#' @param coefs Named list with `items` and `biomass` coefficient tables.
#'
#' @return A dataframe with Year, Province_name, Name_biomass, Item,
#' output_scale, remove_mass and processing_loss_n.
#' @keywords internal
#' @noRd
.processing_n_scaling <- function(candidate, outputs, coefs) {
  key <- c("Year", "Province_name", "Name_biomass", "Item")

  pfm_c <- candidate[["processed_fm"]]
  keep_in <- !is.na(pfm_c) & pfm_c > 0
  n_in_dt <- if (any(keep_in)) {
    in_agg <- data.table::data.table(
      Year = candidate[["Year"]][keep_in],
      Province_name = candidate[["Province_name"]][keep_in],
      Name_biomass = candidate[["Name_biomass"]][keep_in],
      Item = candidate[["Item"]][keep_in],
      processed_fm = as.numeric(pfm_c[keep_in])
    )[,
      lapply(.SD, sum, na.rm = TRUE),
      by = key,
      .SDcols = "processed_fm"
    ]
    in_priced <- .add_product_n_per_fm(
      tibble::new_tibble(as.list(in_agg), nrow = nrow(in_agg)),
      coefs
    )
    data.table::data.table(
      Year = in_priced[["Year"]],
      Province_name = in_priced[["Province_name"]],
      Name_biomass = in_priced[["Name_biomass"]],
      Item = in_priced[["Item"]],
      n_in = in_priced[["processed_fm"]] * in_priced[["n_per_fm"]]
    )
  } else {
    data.table::data.table(
      Year = candidate[["Year"]][0L],
      Province_name = character(),
      Name_biomass = character(),
      Item = character(),
      n_in = double()
    )
  }

  # Priced on the output item, then re-keyed to the primary item it came from.
  n_out_dt <- if (nrow(outputs) > 0L) {
    op <- .add_product_n_per_fm(outputs, coefs)
    npf <- op[["n_per_fm"]]
    pfm_o <- as.numeric(op[["production_fm"]])
    out_raw <- data.table::data.table(
      Year = op[["Year"]],
      Province_name = op[["Province_name"]],
      Name_biomass = op[["Name_biomass"]],
      Item = op[["from_item"]],
      n_out = pfm_o * npf,
      n_missing = as.integer(is.na(npf) & !is.na(pfm_o) & pfm_o > 0)
    )
    out_raw[,
      lapply(.SD, sum, na.rm = TRUE),
      by = key,
      .SDcols = c("n_out", "n_missing")
    ]
  } else {
    data.table::data.table(
      Year = candidate[["Year"]][0L],
      Province_name = character(),
      Name_biomass = character(),
      Item = character(),
      n_out = double(),
      n_missing = integer()
    )
  }

  merged <- merge(
    n_in_dt,
    n_out_dt,
    by = key,
    all = TRUE,
    sort = FALSE,
    allow.cartesian = TRUE
  )
  n_in_v <- merged[["n_in"]]
  n_out_v <- merged[["n_out"]]
  n_out_v[is.na(n_out_v)] <- 0
  # A missing input coefficient makes the input's N unknown, so any output
  # N would be created from nothing: drop the substitution for that item
  # rather than guess a coefficient — neither remove its mass nor track a
  # processing loss for it.
  priced <- !is.na(n_in_v) & n_in_v > 0
  ratio <- ifelse(priced, n_out_v / n_in_v, 0)
  out_scale <- pmin(1, ifelse(ratio > 0, 1 / ratio, 0))
  rem_mass <- ifelse(priced, 1, 0)
  loss_n <- ifelse(priced, pmax(n_in_v - n_out_v, 0), 0)

  warn_df <- tibble::new_tibble(
    list(
      Item = merged[["Item"]],
      n_in = n_in_v,
      n_out = n_out_v,
      n_missing = merged[["n_missing"]]
    ),
    nrow = nrow(merged)
  )
  .warn_unpriced_processing(warn_df)

  out <- tibble::new_tibble(
    list(
      Year = merged[["Year"]],
      Province_name = merged[["Province_name"]],
      Name_biomass = merged[["Name_biomass"]],
      Item = merged[["Item"]],
      output_scale = out_scale,
      remove_mass = rem_mass,
      processing_loss_n = loss_n
    ),
    nrow = nrow(merged)
  )
  whep_carry_access(out, candidate, outputs)
}

#' @title N content per tonne of fresh matter, product basis -------------------
#' @description Replicates the coefficient choice `.convert_fm_dm_n()` makes
#' for `prod_type == "Product"` rows, so the conservation scaling and the
#' final FM to N conversion cannot drift apart.
#'
#' @param df Dataframe with `Item` and `Name_biomass` (the primary biomass).
#' @param coefs Named list with `items` and `biomass` coefficient tables.
#'
#' @return `df` with an added `n_per_fm` column (tonnes N per tonne FM).
#' @keywords internal
#' @noRd
.add_product_n_per_fm <- function(df, coefs) {
  df_safe <- if (data.table::is.data.table(df)) data.table::copy(df) else df
  n_d <- nrow(df_safe)
  if (n_d == 0L) {
    cols <- as.list(df_safe)
    cols[["n_per_fm"]] <- double()
    return(whep_carry_access(tibble::new_tibble(cols, nrow = 0L), df))
  }
  it_src <- coefs$items[["item"]]
  nb_src <- coefs$items[["Name_biomass"]]
  bm_dt <- unique(data.table::data.table(
    Name_biomass = coefs$biomass[["Name_biomass"]],
    Product_kgDM_kgFM = coefs$biomass[["Product_kgDM_kgFM"]],
    Product_kgN_kgDM = coefs$biomass[["Product_kgN_kgDM"]],
    N_kgN_kgFM = coefs$biomass[["N_kgN_kgFM"]]
  ))

  if (
    anyDuplicated(it_src) == 0L &&
      anyDuplicated(bm_dt[["Name_biomass"]]) == 0L
  ) {
    it_v <- df_safe[["Item"]]
    nb_v <- df_safe[["Name_biomass"]]
    item_bm <- nb_src[.npd_chmatch(it_v, it_src)]
    bm_match <- ifelse(
      .npd_in(it_v, .special_biomass_items()),
      nb_v,
      ifelse(is.na(item_bm), nb_v, item_bm)
    )
    b_idx <- .npd_chmatch(bm_match, bm_dt[["Name_biomass"]])
    prod_n <- bm_dt[["Product_kgDM_kgFM"]][b_idx] *
      bm_dt[["Product_kgN_kgDM"]][b_idx]
    n_per_fm <- .grafs_product_n_density(
      bm_match,
      bm_dt[["N_kgN_kgFM"]][b_idx],
      prod_n
    )
    cols <- as.list(df_safe)
    cols[["n_per_fm"]] <- n_per_fm
    out <- tibble::new_tibble(cols, nrow = n_d)
    return(whep_carry_access(out, df))
  }

  it_dt <- data.table::data.table(Item = it_src, item_biomass = nb_src)
  w_dt <- it_dt[.npd_as_dt(df_safe), on = "Item", allow.cartesian = TRUE]
  it_v <- w_dt[["Item"]]
  nb_v <- w_dt[["Name_biomass"]]
  item_bm <- w_dt[["item_biomass"]]
  bm_match <- ifelse(
    .npd_in(it_v, .special_biomass_items()),
    nb_v,
    ifelse(is.na(item_bm), nb_v, item_bm)
  )
  w_dt[["biomass_match"]] <- bm_match
  data.table::setnames(bm_dt, "Name_biomass", "biomass_match")
  w_dt <- bm_dt[w_dt, on = "biomass_match", allow.cartesian = TRUE]
  n_per_fm <- .grafs_product_n_density(
    w_dt[["biomass_match"]],
    w_dt[["N_kgN_kgFM"]],
    w_dt[["Product_kgDM_kgFM"]] * w_dt[["Product_kgN_kgDM"]]
  )
  out_cols <- c(names(df_safe), "n_per_fm")
  cols <- as.list(w_dt)[names(df_safe)]
  cols[["n_per_fm"]] <- n_per_fm
  out <- tibble::new_tibble(cols[out_cols], nrow = nrow(w_dt))
  whep_carry_access(out, df)
}

#' @title Items whose conversion coefficients come from the primary biomass ----
#' @description Aggregate items that carry no biomass coefficients of their
#' own and fall back to the primary biomass of the row they came from.
#'
#' @return A character vector of item names.
#' @keywords internal
#' @noRd
.special_biomass_items <- function() {
  c(
    "Nuts and products",
    "Vegetables, Other",
    "Fruits, Other",
    "Cereals, Other",
    "Pulses, Other and products"
  )
}

#' @title Warn about processing flows that cannot be priced in N --------------
#' @description Surfaces the two cases where the conservation scaling has to
#' drop a substitution instead of balancing it, so a missing coefficient can
#' never silently zero a real flow.
#'
#' @param scaling Scaling table built inside `.processing_n_scaling()`.
#'
#' @return `scaling`, unchanged.
#' @keywords internal
#' @noRd
.warn_unpriced_processing <- function(scaling) {
  no_input_coef <- scaling |>
    dplyr::filter(is.na(n_in) | n_in <= 0, n_out > 0) |>
    dplyr::distinct(Item) |>
    dplyr::pull(Item)

  if (length(no_input_coef) > 0) {
    cli::cli_warn(c(
      "Dropped the processing substitution for {length(no_input_coef)} item{?s}
       with no usable product N coefficient.",
      i = "Item{?s}: {.val {no_input_coef}}."
    ))
  }

  unpriced_outputs <- scaling |>
    dplyr::filter(dplyr::coalesce(n_missing, 0L) > 0) |>
    dplyr::distinct(Item) |>
    dplyr::pull(Item)

  if (length(unpriced_outputs) > 0) {
    cli::cli_warn(c(
      "{length(unpriced_outputs)} primary item{?s} ha{?s/ve} processed outputs
       with no product N coefficient; their N is counted as zero.",
      i = "Item{?s}: {.val {unpriced_outputs}}."
    ))
  }

  scaling
}

#' @title Remove the processed mass from the primary item ---------------------
#' @description Subtracts the full `processed_fm` from each production row
#' whose input could be priced in N (`remove_mass == 1`). The N it carries is
#' reassigned by `.scale_processed_items()` (to the named outputs) and
#' `.compute_processing_losses()` (to the `"processing_losses"` destiny), so
#' none of it stays with the primary item. An unpriced substitution is
#' dropped entirely instead: its mass stays untouched.
#'
#' @param candidate Production rows with processed_fm.
#' @param scaling Output of `.processing_n_scaling()`.
#'
#' @return `candidate` with production_fm reduced and helper columns dropped.
#' @keywords internal
#' @noRd
.subtract_processed_mass <- function(candidate, scaling) {
  c_dt <- .npd_as_dt(candidate)
  key <- c("Year", "Province_name", "Name_biomass", "Item")
  s_dt <- data.table::data.table(
    Year = scaling[["Year"]],
    Province_name = scaling[["Province_name"]],
    Name_biomass = scaling[["Name_biomass"]],
    Item = scaling[["Item"]],
    remove_mass = scaling[["remove_mass"]]
  )
  j <- s_dt[c_dt, on = key, allow.cartesian = TRUE]
  rm_v <- j[["remove_mass"]]
  # Structural zero: `scaling` holds every key with positive processed
  # mass, so a missing remove_mass marks a row nothing was processed from.
  rm_v[is.na(rm_v)] <- 0
  j[["production_fm"]] <- j[["production_fm"]] - j[["processed_fm"]] * rm_v
  keep_cols <- setdiff(names(candidate), c("share_processing", "processed_fm"))
  out <- tibble::new_tibble(as.list(j)[keep_cols], nrow = nrow(j))
  whep_carry_access(out, candidate, scaling)
}

#' @title Track the N lost to processing as its own destiny --------------------
#' @description The share of a primary item's N not credited to a named
#' processed output (`processing_loss_n`, from `.processing_n_scaling()`) is
#' allocated back across that item's Irrig_cat rows in proportion to their
#' share of processed_fm, and tagged with `destiny = "processing_losses"`
#' instead of being left inside the primary item's own destinies. Downstream
#' surplus calculations only recognise a fixed set of tracked output
#' destinies, so this falls into surplus automatically: in particular
#' `.create_land_surplus_df()` computes cropland surplus as inputs minus
#' tracked outputs, so every Mg booked here raises reported cropland N
#' surplus by the same amount it removes from `export`. That is the
#' methodological choice this destiny embodies — the residue (grape pomace,
#' olive cake, beet pulp) is counted as surplus rather than as product,
#' pending explicit by-product items.
#'
#' @param candidate Production rows with processed_fm, as built by
#' `.calculate_processed_amounts()`.
#' @param scaling Output of `.processing_n_scaling()`.
#'
#' @return A dataframe with Year, Province_name, Item, Irrig_cat, Box, Origin,
#' Destiny and MgN, matching the shape of `.add_exports()`.
#' @keywords internal
#' @noRd
.npd_empty_proc_losses <- function(candidate, scaling) {
  whep_carry_access(
    tibble::tibble(
      Year = candidate[["Year"]][0L],
      Province_name = character(),
      Item = character(),
      Irrig_cat = character(),
      Box = character(),
      Origin = character(),
      Destiny = character(),
      MgN = double()
    ),
    candidate,
    scaling
  )
}

.compute_processing_losses <- function(candidate, scaling) {
  key <- c("Year", "Province_name", "Name_biomass", "Item")
  pfm <- candidate[["processed_fm"]]
  keep_c <- !is.na(pfm) & pfm > 0
  pln <- scaling[["processing_loss_n"]]
  keep_s <- !is.na(pln) & pln > 0
  if (!any(keep_c) || !any(keep_s)) {
    return(.npd_empty_proc_losses(candidate, scaling))
  }
  c_dt <- data.table::data.table(
    Year = candidate[["Year"]][keep_c],
    Province_name = candidate[["Province_name"]][keep_c],
    Name_biomass = candidate[["Name_biomass"]][keep_c],
    Item = candidate[["Item"]][keep_c],
    Irrig_cat = candidate[["Irrig_cat"]][keep_c],
    processed_fm = as.numeric(pfm[keep_c])
  )
  s_dt <- data.table::data.table(
    Year = scaling[["Year"]][keep_s],
    Province_name = scaling[["Province_name"]][keep_s],
    Name_biomass = scaling[["Name_biomass"]][keep_s],
    Item = scaling[["Item"]][keep_s],
    processing_loss_n = as.numeric(pln[keep_s])
  )
  j <- s_dt[c_dt, on = key, nomatch = NULL, allow.cartesian = TRUE]
  if (nrow(j) == 0L) {
    return(.npd_empty_proc_losses(candidate, scaling))
  }
  tot <- j[, lapply(.SD, sum, na.rm = TRUE), by = key, .SDcols = "processed_fm"]
  denom <- tot[j[, key, with = FALSE], on = key][["processed_fm"]]
  mg_v <- j[["processing_loss_n"]] * (j[["processed_fm"]] / denom)
  agg <- data.table::data.table(
    Year = j[["Year"]],
    Province_name = j[["Province_name"]],
    Item = j[["Item"]],
    Irrig_cat = j[["Irrig_cat"]],
    MgN = mg_v
  )[,
    lapply(.SD, sum, na.rm = TRUE),
    by = c("Year", "Province_name", "Item", "Irrig_cat"),
    .SDcols = "MgN"
  ]
  agg <- agg[!is.na(agg[["MgN"]]) & agg[["MgN"]] > 0]
  n_a <- nrow(agg)
  out <- tibble::new_tibble(
    list(
      Year = agg[["Year"]],
      Province_name = agg[["Province_name"]],
      Item = agg[["Item"]],
      Irrig_cat = agg[["Irrig_cat"]],
      Box = rep("Cropland", n_a),
      Origin = rep("Cropland", n_a),
      Destiny = rep("processing_losses", n_a),
      MgN = agg[["MgN"]]
    ),
    nrow = n_a
  )
  whep_carry_access(out, candidate, scaling)
}

#' @title Apply the N cap to the processed item quantities ---------------------
#' @description Scales each processed output so the N credited to an input's
#' outputs never exceeds the N the input actually carried.
#'
#' @param outputs Output of `.expand_processed_items()`.
#' @param scaling Output of `.processing_n_scaling()`.
#'
#' Every output must find its scaling row. `.processing_n_scaling()` builds
#' `scaling` from a full join that keeps every output key, so a missing row
#' means the two tables came from different inputs: a broken contract, not
#' an absent quantity. It aborts rather than scale that output to zero,
#' which would delete the output's whole processed production while the N
#' balance still closed (#1034).
#'
#' @return `outputs` with production_fm scaled and `from_item` dropped.
#' @keywords internal
#' @noRd
.scale_processed_items <- function(outputs, scaling) {
  .check_processing_scale_rows(outputs, scaling)
  o_dt <- .npd_as_dt(outputs)
  if (nrow(o_dt) == 0L) {
    keep_cols <- setdiff(names(outputs), "from_item")
    return(whep_carry_access(
      tibble::new_tibble(as.list(o_dt)[keep_cols], nrow = 0L),
      outputs,
      scaling
    ))
  }
  s_dt <- data.table::data.table(
    Year = scaling[["Year"]],
    Province_name = scaling[["Province_name"]],
    Name_biomass = scaling[["Name_biomass"]],
    from_item = scaling[["Item"]],
    output_scale = scaling[["output_scale"]]
  )
  j <- s_dt[
    o_dt,
    on = c("Year", "Province_name", "Name_biomass", "from_item"),
    allow.cartesian = TRUE
  ]
  j[["production_fm"]] <- j[["production_fm"]] * j[["output_scale"]]
  keep_cols <- setdiff(names(outputs), "from_item")
  out <- tibble::new_tibble(as.list(j)[keep_cols], nrow = nrow(j))
  whep_carry_access(out, outputs, scaling)
}

#' @title Abort on processed outputs with no scaling row ----------------------
#' @description Guard for `.scale_processed_items()`: every output's
#' primary-item key must occur in `scaling`.
#'
#' @param outputs Output of `.expand_processed_items()`.
#' @param scaling Output of `.processing_n_scaling()`.
#'
#' @return `outputs`, unchanged.
#' @keywords internal
#' @noRd
.check_processing_scale_rows <- function(outputs, scaling) {
  if (nrow(outputs) == 0L) {
    return(outputs)
  }
  o_keys <- data.table::data.table(
    Year = outputs[["Year"]],
    Province_name = outputs[["Province_name"]],
    Name_biomass = outputs[["Name_biomass"]],
    from_item = outputs[["from_item"]]
  )
  s_keys <- data.table::data.table(
    Year = scaling[["Year"]],
    Province_name = scaling[["Province_name"]],
    Name_biomass = scaling[["Name_biomass"]],
    from_item = scaling[["Item"]]
  )
  hit <- s_keys[
    o_keys,
    on = c("Year", "Province_name", "Name_biomass", "from_item"),
    which = TRUE,
    mult = "first"
  ]
  unscaled <- unique(o_keys[["from_item"]][is.na(hit)])

  if (length(unscaled) > 0L) {
    cli::cli_abort(
      c(
        "{length(unscaled)} primary item{?s} ha{?s/ve} processed outputs
         with no N scaling row.",
        i = "Item{?s}: {.val {unscaled}}.",
        i = "{.arg outputs} and {.arg scaling} must come from the same
             {.fn .calculate_processed_amounts} call."
      ),
      class = "whep_processing_scale_missing"
    )
  }

  outputs
}

#' @title Match structure of grafs_prod_combined_no_seeds ----------------------
#' @description Combines grass, wood and processed item data into a unified
#' structure and merges biomass names.
#'
#' @param grafs_prod_added Data with added grass and wood production.
#' @param processed_data Dataframe with processed item values.
#' @param codes_coefs_items_full Dataframe with item-to-biomass names.
#'
#' @return A unified dataframe with complete production data for items.
#' @keywords internal
#' @noRd
.prepare_prod_data <- function(
  grafs_prod_added,
  processed_data,
  codes_coefs_items_full
) {
  keep_cols <- c(
    "Year",
    "Province_name",
    "Name_biomass",
    "Item",
    "Box",
    "LandUse",
    "Irrig_cat",
    "prod_type",
    "production_fm"
  )
  g_dt <- .npd_as_dt(grafs_prod_added)[, keep_cols, with = FALSE]
  parts <- if (nrow(processed_data) > 0L) {
    list(g_dt, .npd_as_dt(processed_data))
  } else {
    list(g_dt)
  }
  prep <- data.table::rbindlist(parts, use.names = TRUE, fill = TRUE)
  if (nrow(prep) == 0L) {
    cols <- as.list(prep)
    out <- tibble::new_tibble(
      list(
        Year = cols[["Year"]],
        Province_name = cols[["Province_name"]],
        Name_biomass_primary = cols[["Name_biomass"]],
        Name_biomass = character(),
        Item = cols[["Item"]],
        Box = cols[["Box"]],
        LandUse = cols[["LandUse"]],
        Irrig_cat = cols[["Irrig_cat"]],
        prod_type = cols[["prod_type"]],
        production_fm = cols[["production_fm"]]
      ),
      nrow = 0L
    )
    return(whep_carry_access(
      out,
      grafs_prod_added,
      processed_data,
      codes_coefs_items_full
    ))
  }
  data.table::setorderv(
    prep,
    c("Year", "Province_name", "Name_biomass", "Item"),
    na.last = TRUE
  )
  data.table::setnames(prep, "Name_biomass", "Name_biomass_primary")

  it_src <- codes_coefs_items_full[["item"]]
  nb_src <- codes_coefs_items_full[["Name_biomass"]]
  if (anyDuplicated(it_src) == 0L) {
    nb_m <- nb_src[.npd_chmatch(prep[["Item"]], it_src)]
    nb_prim <- prep[["Name_biomass_primary"]]
    nb_out <- ifelse(!is.na(nb_m), nb_m, nb_prim)
    all_cols <- names(prep)
    p_idx <- match("Name_biomass_primary", all_cols)
    new_ord <- append(all_cols, "Name_biomass", after = p_idx)
    col_list <- as.list(prep)
    col_list[["Name_biomass"]] <- nb_out
    out <- tibble::new_tibble(col_list[new_ord], nrow = nrow(prep))
    return(whep_carry_access(
      out,
      grafs_prod_added,
      processed_data,
      codes_coefs_items_full
    ))
  }
  it_dt <- data.table::data.table(Item = it_src, Name_biomass = nb_src)
  j <- it_dt[prep, on = "Item", allow.cartesian = TRUE]
  nb_m <- j[["Name_biomass"]]
  nb_prim <- j[["Name_biomass_primary"]]
  j[["Name_biomass"]] <- ifelse(!is.na(nb_m), nb_m, nb_prim)
  all_cols <- names(prep)
  p_idx <- match("Name_biomass_primary", all_cols)
  new_ord <- append(all_cols, "Name_biomass", after = p_idx)
  out <- tibble::new_tibble(as.list(j)[new_ord], nrow = nrow(j))
  whep_carry_access(
    out,
    grafs_prod_added,
    processed_data,
    codes_coefs_items_full
  )
}

#' @title Convert Fresh Matter (FM) to Dry Matter (DM) and finally to N
#' @description Define a list of special items that require using the primary
#' biomass name for selecting conversion coefficients.
#'
#' @param added_grass_wood_merged Dataframe with production values and biomass.
#' @param biomass_coefs Dataframe with FM→DM and DM→N conversion coefficients
#' for each biomass.
#'
#' @return A dataframe with total dry matter and N production.
#' @keywords internal
#' @noRd
.convert_fm_dm_n <- function(
  added_grass_wood_merged,
  biomass_coefs,
  wood_n_method = "tissue",
  return_origin = FALSE
) {
  wood_n_method <- rlang::arg_match(wood_n_method, c("tissue", "single"))
  src <- if (data.table::is.data.table(added_grass_wood_merged)) {
    data.table::copy(added_grass_wood_merged)
  } else {
    added_grass_wood_merged
  }
  n_s <- nrow(src)
  if (n_s == 0L && !return_origin) {
    empty <- tibble::tibble(
      Year = src[["Year"]][0L],
      Province_name = character(),
      Item = character(),
      Box = character(),
      LandUse = character(),
      Irrig_cat = character(),
      prod_type = character(),
      production_n = double()
    )
    return(whep_carry_access(empty, added_grass_wood_merged, biomass_coefs))
  }

  it_v <- src[["Item"]]
  bm_match <- ifelse(
    .npd_in(it_v, .special_biomass_items()),
    src[["Name_biomass_primary"]],
    src[["Name_biomass"]]
  )

  bc_nb <- biomass_coefs[["Name_biomass"]]
  if (anyDuplicated(bc_nb) == 0L) {
    b_idx <- .npd_chmatch(bm_match, bc_nb)
    p_dm <- biomass_coefs[["Product_kgDM_kgFM"]][b_idx]
    p_n <- biomass_coefs[["Product_kgN_kgDM"]][b_idx]
    r_dm <- biomass_coefs[["Residue_kgDM_kgFM"]][b_idx]
    r_n <- biomass_coefs[["Residue_kgN_kgDM"]][b_idx]
    d_n <- biomass_coefs[["N_kgN_kgFM"]][b_idx]
    if (wood_n_method == "tissue") {
      wt <- .wood_tissue_n()
      w_idx <- .npd_chmatch(it_v, wt[["Item"]])
      w_val <- wt[["wood_tissue_kgN_kgDM"]][w_idx]
      r_n <- ifelse(!is.na(w_val), w_val, r_n)
    }
    r_dm <- ifelse(is.na(r_dm), p_dm, r_dm)
    r_n <- ifelse(is.na(r_n), p_n, r_n)

    pt <- src[["prod_type"]]
    pfm <- src[["production_fm"]]
    is_rg <- .npd_in(pt, c("Residue", "Grass"))
    prod_n <- ifelse(
      is_rg,
      pfm * r_dm * r_n,
      pfm * .grafs_product_n_density(bm_match, d_n, p_dm * p_n)
    )

    if (return_origin) {
      cols <- as.list(src)
      cols[["Biomass_match"]] <- bm_match
      cols[["Product_kgDM_kgFM"]] <- p_dm
      cols[["Product_kgN_kgDM"]] <- p_n
      cols[["Residue_kgDM_kgFM"]] <- r_dm
      cols[["Residue_kgN_kgDM"]] <- r_n
      cols[["N_kgN_kgFM"]] <- d_n
      cols[["production_n"]] <- prod_n
      out <- tibble::new_tibble(cols, nrow = n_s)
      return(whep_carry_access(out, added_grass_wood_merged, biomass_coefs))
    }

    keep <- !(is.na(it_v) & !is.na(prod_n) & prod_n == 0)
    grp7 <- c(
      "Year",
      "Province_name",
      "Item",
      "Box",
      "LandUse",
      "Irrig_cat",
      "prod_type"
    )
    dt <- data.table::data.table(
      Year = src[["Year"]][keep],
      Province_name = src[["Province_name"]][keep],
      Item = it_v[keep],
      Box = src[["Box"]][keep],
      LandUse = src[["LandUse"]][keep],
      Irrig_cat = src[["Irrig_cat"]][keep],
      prod_type = pt[keep],
      production_n = prod_n[keep]
    )
    agg <- dt[,
      lapply(.SD, sum, na.rm = TRUE),
      by = grp7,
      .SDcols = "production_n"
    ]
    data.table::setorderv(agg, grp7, na.last = TRUE)
    return(.npd_to_tbl(agg, added_grass_wood_merged, biomass_coefs))
  }

  # Fallback when biomass_coefs has duplicate Name_biomass rows
  w_dt <- .npd_as_dt(src)
  w_dt[["Biomass_match"]] <- bm_match
  bc_dt <- data.table::data.table(
    Biomass_match = bc_nb,
    Product_kgDM_kgFM = biomass_coefs[["Product_kgDM_kgFM"]],
    Product_kgN_kgDM = biomass_coefs[["Product_kgN_kgDM"]],
    Residue_kgDM_kgFM = biomass_coefs[["Residue_kgDM_kgFM"]],
    Residue_kgN_kgDM = biomass_coefs[["Residue_kgN_kgDM"]],
    N_kgN_kgFM = biomass_coefs[["N_kgN_kgFM"]]
  )
  j <- bc_dt[w_dt, on = "Biomass_match", allow.cartesian = TRUE]
  r_n <- j[["Residue_kgN_kgDM"]]
  if (wood_n_method == "tissue") {
    wt <- .wood_tissue_n()
    w_val <- wt[["wood_tissue_kgN_kgDM"]][.npd_chmatch(
      j[["Item"]],
      wt[["Item"]]
    )]
    r_n <- ifelse(!is.na(w_val), w_val, r_n)
  }
  p_dm <- j[["Product_kgDM_kgFM"]]
  p_n <- j[["Product_kgN_kgDM"]]
  r_dm <- ifelse(
    is.na(j[["Residue_kgDM_kgFM"]]),
    p_dm,
    j[["Residue_kgDM_kgFM"]]
  )
  r_n <- ifelse(is.na(r_n), p_n, r_n)
  j[["Residue_kgDM_kgFM"]] <- r_dm
  j[["Residue_kgN_kgDM"]] <- r_n
  pt <- j[["prod_type"]]
  pfm <- j[["production_fm"]]
  prod_n <- ifelse(
    .npd_in(pt, c("Residue", "Grass")),
    pfm * r_dm * r_n,
    pfm *
      .grafs_product_n_density(
        j[["Biomass_match"]],
        j[["N_kgN_kgFM"]],
        p_dm * p_n
      )
  )
  j[["production_n"]] <- prod_n
  if (return_origin) {
    out_cols <- c(
      names(src),
      "Biomass_match",
      "Product_kgDM_kgFM",
      "Product_kgN_kgDM",
      "Residue_kgDM_kgFM",
      "Residue_kgN_kgDM",
      "N_kgN_kgFM",
      "production_n"
    )
    out <- tibble::new_tibble(as.list(j)[out_cols], nrow = nrow(j))
    return(whep_carry_access(out, added_grass_wood_merged, biomass_coefs))
  }
  keep <- !(is.na(j[["Item"]]) & !is.na(prod_n) & prod_n == 0)
  grp7 <- c(
    "Year",
    "Province_name",
    "Item",
    "Box",
    "LandUse",
    "Irrig_cat",
    "prod_type"
  )
  agg <- j[
    keep,
    lapply(.SD, sum, na.rm = TRUE),
    by = grp7,
    .SDcols = "production_n"
  ]
  data.table::setorderv(agg, grp7, na.last = TRUE)
  .npd_to_tbl(agg, added_grass_wood_merged, biomass_coefs)
}

#' @title Consumption (Destinies) ---------------------------------------------
#'
#' @description Intake Livestock: sum all data (FM_Mg) for the same Year,
#' Province_name, Item. Calculates feed shares for ruminant and monogastric
#' animals.
#'
#' @param feed_intake A dataframe with feed intake data in FM.
#'
#' @return A dataframe with the total FM_Mg per year, province, and item.
#' @keywords internal
#' @noRd
.add_feed <- function(feed_intake) {
  if (nrow(feed_intake) == 0L) {
    empty_in <- whep_carry_access(
      tibble::tibble(
        Year = feed_intake[["Year"]][0L],
        Province_name = character(),
        Item = character(),
        feed = double(),
        food_pets = double()
      ),
      feed_intake
    )
    empty_sh <- whep_carry_access(
      tibble::tibble(
        Year = feed_intake[["Year"]][0L],
        Province_name = character(),
        Item = character(),
        share_rum = double(),
        share_mono = double(),
        share_aqua = double()
      ),
      feed_intake
    )
    return(list(feed_intake = empty_in, feed_share_rum_mono = empty_sh))
  }
  lv_keys <- c(
    "Cattle_meat",
    "Cattle_milk",
    "Goats",
    "Sheep",
    "Donkeys_mules",
    "Horses",
    "Pigs",
    "Poultry",
    "Rabbits",
    "Fur animals",
    "Other",
    "Other_birds",
    "Pets",
    "Aquaculture"
  )
  lv_code <- c(
    1L,
    1L,
    1L,
    1L,
    1L,
    1L,
    2L,
    2L,
    2L,
    2L,
    2L,
    2L,
    3L,
    4L
  )
  code_v <- lv_code[data.table::chmatch(
    as.character(feed_intake[["Livestock_cat"]]),
    lv_keys
  )]
  amt_clean <- as.numeric(feed_intake[["intake_MgFM"]])
  amt_clean[is.na(amt_clean)] <- 0
  n_f <- length(amt_clean)

  rum_v <- numeric(n_f)
  mono_v <- numeric(n_f)
  pets_v <- numeric(n_f)
  aqua_v <- numeric(n_f)
  i1 <- which(code_v == 1L)
  i2 <- which(code_v == 2L)
  i3 <- which(code_v == 3L)
  i4 <- which(code_v == 4L)
  if (length(i1) > 0L) {
    rum_v[i1] <- amt_clean[i1]
  }
  if (length(i2) > 0L) {
    mono_v[i2] <- amt_clean[i2]
  }
  if (length(i3) > 0L) {
    pets_v[i3] <- amt_clean[i3]
  }
  if (length(i4) > 0L) {
    aqua_v[i4] <- amt_clean[i4]
  }

  dt <- data.table::data.table(
    Year = feed_intake[["Year"]],
    Province_name = feed_intake[["Province_name"]],
    Item = feed_intake[["item_cbs"]],
    ruminant = rum_v,
    monogastric = mono_v,
    pets = pets_v,
    aquaculture = aqua_v
  )
  agg <- dt[,
    lapply(.SD, sum, na.rm = TRUE),
    by = c("Year", "Province_name", "Item"),
    .SDcols = c("ruminant", "monogastric", "pets", "aquaculture")
  ]
  rum <- agg[["ruminant"]]
  mono <- agg[["monogastric"]]
  pets <- agg[["pets"]]
  aqua <- agg[["aquaculture"]]
  feed_tot <- rum + mono + aqua
  pos <- feed_tot > 0
  n_a <- nrow(agg)

  feed_tbl <- tibble::new_tibble(
    list(
      Year = agg[["Year"]],
      Province_name = agg[["Province_name"]],
      Item = agg[["Item"]],
      feed = feed_tot,
      food_pets = pets
    ),
    nrow = n_a
  ) |>
    whep_carry_access(feed_intake)

  share_tbl <- tibble::new_tibble(
    list(
      Year = agg[["Year"]],
      Province_name = agg[["Province_name"]],
      Item = agg[["Item"]],
      share_rum = data.table::fifelse(pos, rum / feed_tot, 0),
      share_mono = data.table::fifelse(pos, mono / feed_tot, 0),
      share_aqua = data.table::fifelse(pos, aqua / feed_tot, 0)
    ),
    nrow = n_a
  ) |>
    whep_carry_access(feed_intake)

  list(feed_intake = feed_tbl, feed_share_rum_mono = share_tbl)
}

#' @title Population
#' @description Use column Pop_Mpeop_yg. Calculate the share of population
#' (population in each province divided through whole population in
#' Spain to get the share).
#'
#' @param population_share A dataframe with population data.
#'
#' @return A dataframe including population shares.
#' @keywords internal
#' @noRd
.calculate_population_share <- function(
  population_share
) {
  n_p <- nrow(population_share)
  if (n_p == 0L) {
    empty <- tibble::tibble(
      Year = population_share[["Year"]][0L],
      Province_name = character(),
      Pop_Mpeop_yg = double(),
      Pop_share = double()
    )
    return(whep_carry_access(empty, population_share))
  }
  yr <- population_share[["Year"]]
  pop <- as.numeric(population_share[["Pop_Mpeop_yg"]])
  u_yr <- unique(yr)
  gid <- match(yr, u_yr)
  tot <- as.numeric(rowsum(pop, group = gid, reorder = FALSE, na.rm = TRUE))[
    gid
  ]
  out <- tibble::new_tibble(
    list(
      Year = yr,
      Province_name = population_share[["Province_name"]],
      Pop_Mpeop_yg = population_share[["Pop_Mpeop_yg"]],
      Pop_share = pop / tot
    ),
    nrow = n_p
  )
  whep_carry_access(out, population_share)
}

#' @title Food and Other uses---------------------------------------------------
#' @description Sum all Elements for food and other uses and multiply by
#' population share
#'
#' @param pie_full_destinies_fm A dataframe containing domestic supply food and
#' other uses.
#' @param population_share A dataframe containing population share by province.
#'
#' @return A dataframe including food and other uses consumption per province
#' and item.
#' @keywords internal
#' @noRd
.calculate_food_and_other_uses <- function(
  population_share,
  pie_full_destinies_fm
) {
  el <- pie_full_destinies_fm[["Element"]]
  ds <- pie_full_destinies_fm[["Destiny"]]
  keep <- !is.na(el) &
    el == "Domestic_supply" &
    .npd_in(ds, c("Food", "Other_uses"))
  if (!any(keep)) {
    empty <- tibble::tibble(
      Year = pie_full_destinies_fm[["Year"]][0L],
      Province_name = character(),
      Item = character(),
      food = double(),
      other_uses = double()
    )
    return(whep_carry_access(empty, population_share, pie_full_destinies_fm))
  }
  ds_k <- ds[keep]
  val_k <- as.numeric(pie_full_destinies_fm[["Value_destiny"]][keep])
  yr_k <- pie_full_destinies_fm[["Year"]][keep]
  it_k <- pie_full_destinies_fm[["Item"]][keep]

  agg_long <- data.table::data.table(
    Year = yr_k,
    Item = it_k,
    Destiny = ds_k,
    Total_value = val_k
  )[,
    lapply(.SD, sum, na.rm = TRUE),
    by = c("Year", "Item", "Destiny"),
    .SDcols = "Total_value"
  ]
  data.table::setorderv(agg_long, c("Year", "Item", "Destiny"), na.last = TRUE)

  yi <- unique(agg_long[, c("Year", "Item")])
  food_dt <- agg_long[
    agg_long[["Destiny"]] == "Food",
    c("Year", "Item", "Total_value")
  ]
  other_dt <- agg_long[
    agg_long[["Destiny"]] == "Other_uses",
    c("Year", "Item", "Total_value")
  ]
  data.table::setnames(food_dt, "Total_value", "Food")
  data.table::setnames(other_dt, "Total_value", "Other_uses")
  wide <- other_dt[food_dt[yi, on = c("Year", "Item")], on = c("Year", "Item")]

  pop_dt <- data.table::data.table(
    Year = population_share[["Year"]],
    Province_name = population_share[["Province_name"]],
    Pop_share = as.numeric(population_share[["Pop_share"]])
  )
  j <- pop_dt[wide, on = "Year", allow.cartesian = TRUE]
  ps <- j[["Pop_share"]]
  out <- tibble::new_tibble(
    list(
      Year = j[["Year"]],
      Province_name = j[["Province_name"]],
      Item = j[["Item"]],
      food = ps * j[["Food"]],
      other_uses = ps * j[["Other_uses"]]
    ),
    nrow = nrow(j)
  )
  whep_carry_access(out, population_share, pie_full_destinies_fm)
}

#' @title Combine all destinies ------------------------------------------------
#' @description Merges food, feed, and other uses into one dataset.
#'
#' @param grafs_prod_item Dataframe production data for items.
#' @param feed_intake Feed intake values per province and item.
#' @param prov_food_other_uses Food and Other uses per province and item.
#'
#' @return A combined dataframe with food, feed, and other uses.
#' @keywords internal
#' @noRd
#'
.combine_destinies <- function(
  grafs_prod_item,
  feed_intake,
  prov_food_other_uses
) {
  key5 <- c("Year", "Province_name", "Item", "Box", "Irrig_cat")
  key3 <- c("Year", "Province_name", "Item")

  prod_sum <- if (nrow(grafs_prod_item) > 0L) {
    pdt <- data.table::data.table(
      Year = grafs_prod_item[["Year"]],
      Province_name = grafs_prod_item[["Province_name"]],
      Item = grafs_prod_item[["Item"]],
      Box = grafs_prod_item[["Box"]],
      Irrig_cat = grafs_prod_item[["Irrig_cat"]],
      production_n = as.numeric(grafs_prod_item[["production_n"]])
    )[, lapply(.SD, sum, na.rm = TRUE), by = key5, .SDcols = "production_n"]
    data.table::setorderv(pdt, key5, na.last = TRUE)
    pdt
  } else {
    data.table::data.table(
      Year = grafs_prod_item[["Year"]][0L],
      Province_name = character(),
      Item = character(),
      Box = character(),
      Irrig_cat = character(),
      production_n = double()
    )
  }

  feed_clean <- if (nrow(feed_intake) > 0L) {
    fdt <- data.table::data.table(
      Year = feed_intake[["Year"]],
      Province_name = feed_intake[["Province_name"]],
      Item = feed_intake[["Item"]],
      feed = as.numeric(feed_intake[["feed"]]),
      food_pets = as.numeric(feed_intake[["food_pets"]])
    )[,
      lapply(.SD, sum, na.rm = TRUE),
      by = key3,
      .SDcols = c("feed", "food_pets")
    ]
    data.table::setorderv(fdt, key3, na.last = TRUE)
    fdt
  } else {
    data.table::data.table(
      Year = prod_sum[["Year"]][0L],
      Province_name = character(),
      Item = character(),
      feed = double(),
      food_pets = double()
    )
  }

  food_clean <- if (nrow(prov_food_other_uses) > 0L) {
    oudt <- data.table::data.table(
      Year = prov_food_other_uses[["Year"]],
      Province_name = prov_food_other_uses[["Province_name"]],
      Item = prov_food_other_uses[["Item"]],
      food = as.numeric(prov_food_other_uses[["food"]]),
      other_uses = as.numeric(prov_food_other_uses[["other_uses"]])
    )[,
      lapply(.SD, sum, na.rm = TRUE),
      by = key3,
      .SDcols = c("food", "other_uses")
    ]
    data.table::setorderv(oudt, key3, na.last = TRUE)
    oudt
  } else {
    data.table::data.table(
      Year = prod_sum[["Year"]][0L],
      Province_name = character(),
      Item = character(),
      food = double(),
      other_uses = double()
    )
  }

  # Feed for pets is assigned to food.
  comb <- merge(
    merge(
      prod_sum,
      food_clean,
      by = key3,
      all = TRUE,
      sort = FALSE,
      allow.cartesian = TRUE
    ),
    feed_clean,
    by = key3,
    all = TRUE,
    sort = FALSE,
    allow.cartesian = TRUE
  )
  n_c <- nrow(comb)
  if (n_c == 0L) {
    empty <- tibble::tibble(
      Year = prod_sum[["Year"]][0L],
      Province_name = character(),
      Item = character(),
      Box = character(),
      Irrig_cat = character(),
      production_n = double(),
      food = double(),
      other_uses = double(),
      feed = double()
    )
    return(whep_carry_access(
      empty,
      grafs_prod_item,
      feed_intake,
      prov_food_other_uses
    ))
  }

  fd_v <- comb[["food"]]
  fd_v[is.na(fd_v)] <- 0
  fp_v <- comb[["food_pets"]]
  fp_v[is.na(fp_v)] <- 0
  food_v <- fd_v + fp_v

  oth_v <- comb[["other_uses"]]
  oth_v[is.na(oth_v)] <- 0
  feed_v <- comb[["feed"]]
  feed_v[is.na(feed_v)] <- 0
  pn_v <- comb[["production_n"]]
  pn_v[is.na(pn_v)] <- 0
  comb[["production_n"]] <- pn_v

  # Compute production_total and group row count in two C-level passes instead
  # of per-group R evaluation across >100k groups.
  prod_tots <- comb[,
    lapply(.SD, sum, na.rm = TRUE),
    by = key3,
    .SDcols = "production_n"
  ]
  grp_cnts <- comb[, list(grp_n = .N), by = key3]
  k_dt <- comb[, key3, with = FALSE]
  pt_v <- prod_tots[k_dt, on = key3][["production_n"]]
  gn_v <- grp_cnts[k_dt, on = key3][["grp_n"]]

  share_v <- data.table::fifelse(pt_v > 0, pn_v / pt_v, 1 / gn_v)
  out <- tibble::new_tibble(
    list(
      Year = comb[["Year"]],
      Province_name = comb[["Province_name"]],
      Item = comb[["Item"]],
      Box = comb[["Box"]],
      Irrig_cat = comb[["Irrig_cat"]],
      production_n = pn_v,
      food = food_v * share_v,
      other_uses = oth_v * share_v,
      feed = feed_v * share_v
    ),
    nrow = n_c
  )
  whep_carry_access(out, grafs_prod_item, feed_intake, prov_food_other_uses)
}

#' @title Finalizing data
#' @description Final merging of Item and Name_biomass and converting FM to DM,
#' and DM to N.
#'
#' @param grafs_prod_item_combined Dataframe with FM values for food, feed,
#' and other uses.
#' @param codes_coefs_items_full Dataframe linking items to biomass names.
#' @param biomass_coefs Dataframe including conversion factors
#' (DM/FM and N/DM).
#'
#' @return A dataframe with food, feed, and other uses in MgN.
#' @keywords internal
#' @noRd
.convert_to_items_n <- function(
  grafs_prod_item_combined,
  codes_coefs_items_full = whep_read_file("codes_coefs_items_full"),
  biomass_coefs = whep::biomass_coefs,
  wood_n_method = "tissue"
) {
  wood_n_method <- rlang::arg_match(wood_n_method, c("tissue", "single"))
  n_in <- nrow(grafs_prod_item_combined)
  if (n_in == 0L) {
    empty <- tibble::tibble(
      Year = grafs_prod_item_combined[["Year"]][0L],
      Province_name = character(),
      Item = character(),
      Name_biomass = character(),
      prod_type = character(),
      Box = character(),
      Irrig_cat = character(),
      production_n = double(),
      food = double(),
      other_uses = double(),
      feed = double()
    )
    return(whep_carry_access(
      empty,
      grafs_prod_item_combined,
      codes_coefs_items_full,
      biomass_coefs
    ))
  }

  it_src <- codes_coefs_items_full[["item"]]
  nb_src <- codes_coefs_items_full[["Name_biomass"]]
  bc_nb <- biomass_coefs[["Name_biomass"]]

  if (anyDuplicated(it_src) == 0L && anyDuplicated(bc_nb) == 0L) {
    it_v <- grafs_prod_item_combined[["Item"]]
    nb_v <- nb_src[.npd_chmatch(it_v, it_src)]
    pt_v <- rep("Product", n_in)
    pt_v[.npd_in(nb_v, c("Grass", "Fallow"))] <- "Grass"
    pt_v[!is.na(nb_v) & nb_v == "Average wood"] <- "Residue"

    b_idx <- .npd_chmatch(nb_v, bc_nb)
    p_dm <- biomass_coefs[["Product_kgDM_kgFM"]][b_idx]
    p_n <- biomass_coefs[["Product_kgN_kgDM"]][b_idx]
    r_dm <- biomass_coefs[["Residue_kgDM_kgFM"]][b_idx]
    r_n <- biomass_coefs[["Residue_kgN_kgDM"]][b_idx]
    d_n <- biomass_coefs[["N_kgN_kgFM"]][b_idx]
    if (wood_n_method == "tissue") {
      wt <- .wood_tissue_n()
      w_val <- wt[["wood_tissue_kgN_kgDM"]][.npd_chmatch(it_v, wt[["Item"]])]
      r_n <- ifelse(!is.na(w_val), w_val, r_n)
    }

    is_rg <- .npd_in(pt_v, c("Residue", "Grass"))
    rg_fac <- r_dm * r_n
    prod_fac <- p_dm * p_n
    fac_food <- ifelse(
      is_rg,
      rg_fac,
      .grafs_product_n_density(nb_v, d_n, prod_fac, food = TRUE)
    )
    fac_raw <- ifelse(
      is_rg,
      rg_fac,
      .grafs_product_n_density(nb_v, d_n, prod_fac, food = FALSE)
    )

    out <- tibble::new_tibble(
      list(
        Year = grafs_prod_item_combined[["Year"]],
        Province_name = grafs_prod_item_combined[["Province_name"]],
        Item = it_v,
        Name_biomass = nb_v,
        prod_type = pt_v,
        Box = grafs_prod_item_combined[["Box"]],
        Irrig_cat = grafs_prod_item_combined[["Irrig_cat"]],
        production_n = grafs_prod_item_combined[["production_n"]],
        food = grafs_prod_item_combined[["food"]] * fac_food,
        other_uses = grafs_prod_item_combined[["other_uses"]] * fac_raw,
        feed = grafs_prod_item_combined[["feed"]] * fac_raw
      ),
      nrow = n_in
    )
    return(whep_carry_access(
      out,
      grafs_prod_item_combined,
      codes_coefs_items_full,
      biomass_coefs
    ))
  }

  # Fallback when lookup tables contain duplicate keys
  g_dt <- .npd_as_dt(grafs_prod_item_combined)
  it_dt <- data.table::data.table(Item = it_src, Name_biomass = nb_src)
  j <- it_dt[g_dt, on = "Item", allow.cartesian = TRUE]
  nb_v <- j[["Name_biomass"]]
  pt_v <- rep("Product", nrow(j))
  pt_v[.npd_in(nb_v, c("Grass", "Fallow"))] <- "Grass"
  pt_v[!is.na(nb_v) & nb_v == "Average wood"] <- "Residue"
  j[["prod_type"]] <- pt_v
  bc_dt <- data.table::data.table(
    Name_biomass = bc_nb,
    Product_kgDM_kgFM = biomass_coefs[["Product_kgDM_kgFM"]],
    Product_kgN_kgDM = biomass_coefs[["Product_kgN_kgDM"]],
    Residue_kgDM_kgFM = biomass_coefs[["Residue_kgDM_kgFM"]],
    Residue_kgN_kgDM = biomass_coefs[["Residue_kgN_kgDM"]],
    N_kgN_kgFM = biomass_coefs[["N_kgN_kgFM"]]
  )
  j <- bc_dt[j, on = "Name_biomass", allow.cartesian = TRUE]
  r_n <- j[["Residue_kgN_kgDM"]]
  if (wood_n_method == "tissue") {
    wt <- .wood_tissue_n()
    w_val <- wt[["wood_tissue_kgN_kgDM"]][.npd_chmatch(
      j[["Item"]],
      wt[["Item"]]
    )]
    r_n <- ifelse(!is.na(w_val), w_val, r_n)
  }
  is_rg <- .npd_in(j[["prod_type"]], c("Residue", "Grass"))
  rg_fac <- j[["Residue_kgDM_kgFM"]] * r_n
  prod_fac <- j[["Product_kgDM_kgFM"]] * j[["Product_kgN_kgDM"]]
  fac_food <- ifelse(
    is_rg,
    rg_fac,
    .grafs_product_n_density(
      j[["Name_biomass"]],
      j[["N_kgN_kgFM"]],
      prod_fac,
      food = TRUE
    )
  )
  fac_raw <- ifelse(
    is_rg,
    rg_fac,
    .grafs_product_n_density(
      j[["Name_biomass"]],
      j[["N_kgN_kgFM"]],
      prod_fac,
      food = FALSE
    )
  )
  out <- tibble::new_tibble(
    list(
      Year = j[["Year"]],
      Province_name = j[["Province_name"]],
      Item = j[["Item"]],
      Name_biomass = j[["Name_biomass"]],
      prod_type = j[["prod_type"]],
      Box = j[["Box"]],
      Irrig_cat = j[["Irrig_cat"]],
      production_n = j[["production_n"]],
      food = j[["food"]] * fac_food,
      other_uses = j[["other_uses"]] * fac_raw,
      feed = j[["feed"]] * fac_raw
    ),
    nrow = nrow(j)
  )
  whep_carry_access(
    out,
    grafs_prod_item_combined,
    codes_coefs_items_full,
    biomass_coefs
  )
}

#' @title Consumption and Trade
#' @description Calculation of consumption by destiny and trade
#' (export, import).
#'
#' @param grafs_prod_item_n A dataframe with N values (MgN) by destiny.
#'
#' @return A dataframe with consumption, exports, and imports in MgN.
#' @keywords internal
#' @noRd
.calculate_trade <- function(grafs_prod_item_n) {
  fd <- grafs_prod_item_n[["food"]]
  fd[is.na(fd)] <- 0
  oth <- grafs_prod_item_n[["other_uses"]]
  oth[is.na(oth)] <- 0
  fe <- grafs_prod_item_n[["feed"]]
  fe[is.na(fe)] <- 0
  pn <- grafs_prod_item_n[["production_n"]]
  dem <- fd + oth + fe
  out <- tibble::new_tibble(
    list(
      Year = grafs_prod_item_n[["Year"]],
      Province_name = grafs_prod_item_n[["Province_name"]],
      Item = grafs_prod_item_n[["Item"]],
      Box = grafs_prod_item_n[["Box"]],
      Irrig_cat = grafs_prod_item_n[["Irrig_cat"]],
      production_n = pn,
      food = fd,
      other_uses = oth,
      feed = fe,
      export = pmax(pn - dem, 0),
      import = pmax(dem - pn, 0)
    ),
    nrow = nrow(grafs_prod_item_n)
  )
  whep_carry_access(out, grafs_prod_item_n)
}


#' @title Prepare final dataset
#' @description Assigns Box to item groups and Irrig_cat to Cropland.
#' @param grafs_prod_item_trade A dataset containing consumptiom and trade data.
#' @param codes_coefs_items_full A dataset linking items to groups for Box
#' assignment.
#' @return A dataframe with Box and Irrig_cat columns assigned.
#' @keywords internal
#' @noRd
.prep_final_ds <- function(grafs_prod_item_trade, codes_coefs_items_full) {
  it_src <- codes_coefs_items_full[["item"]]
  grp_src <- codes_coefs_items_full[["group"]]
  grp_src[!is.na(grp_src) & grp_src == "Additives"] <- "Agro-industry"

  if (anyDuplicated(it_src) == 0L) {
    src <- if (data.table::is.data.table(grafs_prod_item_trade)) {
      data.table::copy(grafs_prod_item_trade)
    } else {
      grafs_prod_item_trade
    }
    it_v <- src[["Item"]]
    bx_v <- as.character(src[["Box"]])
    ir_v <- as.character(src[["Irrig_cat"]])
    g_v <- grp_src[.npd_chmatch(it_v, it_src)]
  } else {
    g_dt <- data.table::data.table(Item = it_src, group = grp_src)
    j <- g_dt[
      .npd_as_dt(grafs_prod_item_trade),
      on = "Item",
      allow.cartesian = TRUE
    ]
    src <- j[, names(grafs_prod_item_trade), with = FALSE]
    it_v <- j[["Item"]]
    bx_v <- as.character(j[["Box"]])
    ir_v <- as.character(j[["Irrig_cat"]])
    g_v <- j[["group"]]
  }

  na_bx <- is.na(bx_v)
  bx_v[!is.na(it_v) & it_v == "Acorns"] <- "semi_natural_agroecosystems"
  bx_v[na_bx & !is.na(it_v) & it_v == "Fallow"] <- "Cropland"
  crop_grps <- c("Crop products", "Primary crops", "crop residue")
  lv_grps <- c("Livestock products", "Livestock")
  af_grps <- c("Agro-industry", "Fish")
  na_bx <- is.na(bx_v)
  bx_v[na_bx & .npd_in(g_v, crop_grps)] <- "Cropland"
  bx_v[na_bx & .npd_in(g_v, lv_grps)] <- "Livestock"
  is_af <- na_bx & .npd_in(g_v, af_grps)
  bx_v[is_af] <- g_v[is_af]
  ir_v[is.na(bx_v) | bx_v != "Cropland"] <- NA_character_

  cols <- as.list(src)
  cols[["Box"]] <- bx_v
  cols[["Irrig_cat"]] <- ir_v
  out <- tibble::new_tibble(cols, nrow = nrow(src))
  whep_carry_access(out, grafs_prod_item_trade, codes_coefs_items_full)
}


#' @title Calculate consumption shares
#' @description Calculates food, feed, and other uses shares for each item.
#' @param grafs_prod_destiny_final A dataset containing consumption and trade
#' per item, province, origin, and destiny.
#' @return A dataset with total consumption and consumption shares for food,
#' other uses, and feed.
#' @keywords internal
#' @noRd
.calculate_consumption_shares <- function(df) {
  fd <- df[["food"]]
  oth <- df[["other_uses"]]
  fe <- df[["feed"]]
  pn <- df[["production_n"]]
  dem <- fd + oth + fe
  loc <- pmin(pn, dem)
  pos_d <- !is.na(dem) & dem > 0
  f_loc <- ifelse(pos_d, loc * (fd / dem), 0)
  o_loc <- ifelse(pos_d, loc * (oth / dem), 0)
  fe_loc <- ifelse(pos_d, loc * (fe / dem), 0)
  pos_l <- !is.na(loc) & loc > 0
  out <- tibble::new_tibble(
    list(
      Year = df[["Year"]],
      Province_name = df[["Province_name"]],
      Item = df[["Item"]],
      Box = df[["Box"]],
      Irrig_cat = df[["Irrig_cat"]],
      local_total = loc,
      food_share = ifelse(pos_l, f_loc / loc, 0),
      other_uses_share = ifelse(pos_l, o_loc / loc, 0),
      feed_share = ifelse(pos_l, fe_loc / loc, 0)
    ),
    nrow = nrow(df)
  )
  whep_carry_access(out, df)
}

#' @title Split local consumption
#' @description Splits local consumption into population food, other uses,
#' and livestock. Livestock feed is split into livestock_rum (ruminants),
#' livestock_mono (monogastric) and aquaculture.
#' @param local_vs_import A dataset containing local and imported consumption.
#' @param feed_share_rum_mono A dataset with feed shares between ruminants,
#' monogastric animals and aquaculture.
#' @return A dataset with consumption split into population_food,
#' livestock_rum, livestock_mono, aquaculture, and population_other_uses.
#' @keywords internal
#' @noRd
.split_local_consumption <- function(
  local_vs_import,
  feed_share_rum_mono,
  drop_nonpositive = FALSE,
  keep_all_cols = TRUE
) {
  dest_cols <- c(
    "population_food",
    "population_other_uses",
    "livestock_rum",
    "livestock_mono",
    "aquaculture"
  )
  l_dt <- .npd_as_dt(local_vs_import)
  if (drop_nonpositive) {
    lc_pre <- l_dt[["local_consumption"]]
    l_dt <- l_dt[!is.na(lc_pre) & lc_pre > 0]
  }
  fs_dt <- .npd_as_dt(feed_share_rum_mono)
  j <- fs_dt[
    l_dt,
    on = c("Year", "Province_name", "Item"),
    allow.cartesian = TRUE
  ]

  s_rum <- j[["share_rum"]]
  s_rum[is.na(s_rum)] <- 0
  s_mono <- j[["share_mono"]]
  s_mono[is.na(s_mono)] <- 0
  s_aqua <- j[["share_aqua"]]
  s_aqua[is.na(s_aqua)] <- 0

  lc <- j[["local_consumption"]]
  f_raw <- lc * j[["food_share"]]
  o_raw <- lc * j[["other_uses_share"]]
  fe_raw <- lc * j[["feed_share"]]
  tot_alloc <- f_raw + o_raw + fe_raw
  sc <- data.table::fifelse(
    !is.na(tot_alloc) & tot_alloc > lc & tot_alloc > 0,
    lc / tot_alloc,
    1
  )
  fe_loc <- fe_raw * sc

  j[["share_rum"]] <- s_rum
  j[["share_mono"]] <- s_mono
  j[["share_aqua"]] <- s_aqua
  j[["population_food"]] <- f_raw * sc
  j[["population_other_uses"]] <- o_raw * sc
  j[["livestock_rum"]] <- fe_loc * s_rum
  j[["livestock_mono"]] <- fe_loc * s_mono
  j[["aquaculture"]] <- fe_loc * s_aqua
  j[["Origin"]] <- j[["Box"]]

  id_cols <- if (keep_all_cols) {
    unique(c(
      names(local_vs_import),
      setdiff(names(feed_share_rum_mono), names(local_vs_import)),
      "Origin"
    ))
  } else {
    c("Year", "Province_name", "Item", "Box", "Irrig_cat", "Origin")
  }
  stacked <- .npd_stack_destinies(
    j,
    id_cols = id_cols,
    dest_cols = dest_cols,
    drop_nonpositive = drop_nonpositive
  )
  .npd_to_tbl(stacked, local_vs_import, feed_share_rum_mono)
}


#' @title Split imported consumption
#' @description Splits imports by consumption and assigns origins.
#' Livestock feed is split into livestock_rum (ruminants), livestock_mono
#' (monogastric) and aquaculture.
#' COMMENT: pmin prevents imported N for food and other uses from becoming
#' unrealistically high.
#' For human consumption, imports usually replace local supply instead of
#' adding to it. So I limited imported food and other uses to the smaller
#' value of imports or local use with pmin. Feed is treated differently because
#' imports can exceed local production. Fish and Agro-industry are excluded in
#' pmin because all of these values are considered as imports.
#' @param local_vs_import A dataset containing local and import consumption.
#' @param feed_share_rum_mono A dataset with feed shares split into ruminants,
#' monogastric animals and aquaculture.
#' @return A dataset with imported consumption, split into population_food,
#' livestock_rum, livestock_mono, aquaculture, and population_other_uses.
#' @keywords internal
#' @noRd
.split_import_consumption <- function(
  local_vs_import,
  feed_share_rum_mono,
  drop_nonpositive = FALSE
) {
  dest_cols <- c(
    "population_food",
    "population_other_uses",
    "livestock_rum",
    "livestock_mono",
    "aquaculture"
  )
  grp6 <- c("Year", "Province_name", "Item", "Box", "Origin", "Irrig_cat")
  l_dt <- .npd_as_dt(local_vs_import)
  if (drop_nonpositive) {
    ic_v <- l_dt[["import_consumption"]]
    l_dt <- l_dt[!is.na(ic_v) & ic_v > 0]
  }
  if (nrow(l_dt) == 0L) {
    empty <- tibble::tibble(
      Year = local_vs_import[["Year"]][0L],
      Province_name = character(),
      Item = character(),
      Box = character(),
      Origin = character(),
      Irrig_cat = character(),
      Destiny = character(),
      MgN = double()
    )
    return(whep_carry_access(empty, local_vs_import, feed_share_rum_mono))
  }
  fs_dt <- .npd_as_dt(feed_share_rum_mono)
  j <- fs_dt[
    l_dt,
    on = c("Year", "Province_name", "Item"),
    allow.cartesian = TRUE
  ]

  s_rum <- j[["share_rum"]]
  s_rum[is.na(s_rum)] <- 0
  s_mono <- j[["share_mono"]]
  s_mono[is.na(s_mono)] <- 0
  s_aqua <- j[["share_aqua"]]
  s_aqua[is.na(s_aqua)] <- 0

  lc <- j[["local_consumption"]]
  ic <- j[["import_consumption"]]
  f_gap <- pmax(j[["food"]] - lc * j[["food_share"]], 0)
  o_gap <- pmax(j[["other_uses"]] - lc * j[["other_uses_share"]], 0)
  fe_gap <- pmax(j[["feed"]] - lc * j[["feed_share"]], 0)
  t_gap <- f_gap + o_gap + fe_gap
  pos_g <- !is.na(t_gap) & t_gap > 0
  imp_fe <- ic * data.table::fifelse(pos_g, fe_gap / t_gap, 0)

  dt <- data.table::data.table(
    Year = j[["Year"]],
    Province_name = j[["Province_name"]],
    Item = j[["Item"]],
    Box = j[["Box"]],
    Origin = rep("Outside", nrow(j)),
    Irrig_cat = rep(NA_character_, nrow(j)),
    population_food = ic * data.table::fifelse(pos_g, f_gap / t_gap, 0),
    population_other_uses = ic * data.table::fifelse(pos_g, o_gap / t_gap, 0),
    livestock_rum = imp_fe * s_rum,
    livestock_mono = imp_fe * s_mono,
    aquaculture = imp_fe * s_aqua
  )
  agg <- dt[, lapply(.SD, sum, na.rm = TRUE), by = grp6, .SDcols = dest_cols]
  stacked <- .npd_stack_destinies(
    agg,
    id_cols = grp6,
    dest_cols = dest_cols,
    drop_nonpositive = drop_nonpositive
  )
  .npd_to_tbl(stacked, local_vs_import, feed_share_rum_mono)
}


#' @title Adding exports
#' @description Adds exports to the final dataset.
#' @param grafs_prod_destiny_final A dataset containing consumption and trade.
#' @return A dataset with added exports for each item and province.
#' @keywords internal
#' @noRd
.add_exports <- function(grafs_prod_destiny_final) {
  if (nrow(grafs_prod_destiny_final) == 0L) {
    empty <- tibble::tibble(
      Year = grafs_prod_destiny_final[["Year"]][0L],
      Province_name = character(),
      Item = character(),
      Irrig_cat = character(),
      Box = character(),
      Origin = character(),
      Destiny = character(),
      MgN = double()
    )
    return(whep_carry_access(empty, grafs_prod_destiny_final))
  }
  grp4 <- c("Year", "Province_name", "Item", "Irrig_cat", "Box")
  dt <- data.table::data.table(
    Year = grafs_prod_destiny_final[["Year"]],
    Province_name = grafs_prod_destiny_final[["Province_name"]],
    Item = grafs_prod_destiny_final[["Item"]],
    Irrig_cat = grafs_prod_destiny_final[["Irrig_cat"]],
    Box = grafs_prod_destiny_final[["Box"]],
    MgN = as.numeric(grafs_prod_destiny_final[["export"]])
  )
  agg <- dt[, lapply(.SD, sum, na.rm = TRUE), by = grp4, .SDcols = "MgN"]
  data.table::setorderv(agg, grp4, na.last = TRUE)
  n_a <- nrow(agg)
  out <- tibble::new_tibble(
    list(
      Year = agg[["Year"]],
      Province_name = agg[["Province_name"]],
      Item = agg[["Item"]],
      Irrig_cat = agg[["Irrig_cat"]],
      Box = agg[["Box"]],
      Origin = agg[["Box"]],
      Destiny = rep("export", n_a),
      MgN = agg[["MgN"]]
    ),
    nrow = n_a
  )
  whep_carry_access(out, grafs_prod_destiny_final)
}


#' @title Finalize N flow output
#' @description Combines consumption, import, and export N flows.
#' @param grafs_prod_item_trade A dataset containing trade data.
#' @param codes_coefs_items_full An excel linking items to groups for
#' classification.
#' @param n_soil_inputs A dataset containing N soil inputs.
#' @param feed_share_rum_mono A dataset containing feed shares between ruminant
#' and monogastric animals.
#' @return A dataset containing the final nitrogen flows (MgN)  by
#' year, province, item, irrigation category, Box, origin, and destiny.
#' Includes local consumption, imports, and exports.
#' @keywords internal
#' @noRd
.finalize_prod_destiny <- function(
  grafs_prod_item_trade,
  codes_coefs_items_full,
  n_soil_inputs,
  feed_share_rum_mono
) {
  prepped <- .prep_final_ds(grafs_prod_item_trade, codes_coefs_items_full)
  grp5 <- c("Year", "Province_name", "Item", "Box", "Irrig_cat")
  sum_cols <- c(
    "production_n",
    "food",
    "other_uses",
    "feed",
    "export",
    "import"
  )

  if (nrow(prepped) == 0L) {
    empty <- tibble::tibble(
      Year = prepped[["Year"]][0L],
      Province_name = character(),
      Item = character(),
      Box = character(),
      Irrig_cat = character(),
      production_n = double(),
      food = double(),
      other_uses = double(),
      feed = double(),
      export = double(),
      import = double(),
      local_total = double(),
      food_share = double(),
      other_uses_share = double(),
      feed_share = double(),
      local_consumption = double(),
      import_consumption = double(),
      share_rum = double(),
      share_mono = double(),
      share_aqua = double(),
      Origin = character(),
      Destiny = character(),
      MgN = double()
    )
    return(whep_carry_access(
      empty,
      grafs_prod_item_trade,
      codes_coefs_items_full,
      feed_share_rum_mono
    ))
  }

  p_dt <- data.table::data.table(
    Year = prepped[["Year"]],
    Province_name = prepped[["Province_name"]],
    Item = prepped[["Item"]],
    Box = prepped[["Box"]],
    Irrig_cat = prepped[["Irrig_cat"]],
    production_n = as.numeric(prepped[["production_n"]]),
    food = as.numeric(prepped[["food"]]),
    other_uses = as.numeric(prepped[["other_uses"]]),
    feed = as.numeric(prepped[["feed"]]),
    export = as.numeric(prepped[["export"]]),
    import = as.numeric(prepped[["import"]])
  )
  fin_dt <- p_dt[,
    lapply(.SD, sum, na.rm = TRUE),
    by = grp5,
    .SDcols = sum_cols
  ]
  data.table::setorderv(fin_dt, grp5, na.last = TRUE)

  # Compute consumption shares directly on the already-unique grp5 table,
  # avoiding a redundant 5-column self-join.
  fd <- fin_dt[["food"]]
  oth <- fin_dt[["other_uses"]]
  fe <- fin_dt[["feed"]]
  pn <- fin_dt[["production_n"]]
  dem <- fd + oth + fe
  loc <- pmin(pn, dem)
  pos_d <- !is.na(dem) & dem > 0
  f_loc <- data.table::fifelse(pos_d, loc * (fd / dem), 0)
  o_loc <- data.table::fifelse(pos_d, loc * (oth / dem), 0)
  fe_loc <- data.table::fifelse(pos_d, loc * (fe / dem), 0)
  pos_l <- !is.na(loc) & loc > 0

  lvi <- tibble::new_tibble(
    list(
      Year = fin_dt[["Year"]],
      Province_name = fin_dt[["Province_name"]],
      Item = fin_dt[["Item"]],
      Box = fin_dt[["Box"]],
      Irrig_cat = fin_dt[["Irrig_cat"]],
      production_n = pn,
      food = fd,
      other_uses = oth,
      feed = fe,
      export = fin_dt[["export"]],
      import = fin_dt[["import"]],
      local_total = loc,
      food_share = data.table::fifelse(pos_l, f_loc / loc, 0),
      other_uses_share = data.table::fifelse(pos_l, o_loc / loc, 0),
      feed_share = data.table::fifelse(pos_l, fe_loc / loc, 0),
      local_consumption = loc,
      import_consumption = pmax(dem - pn, 0)
    ),
    nrow = nrow(fin_dt)
  )

  loc_out <- .split_local_consumption(
    lvi,
    feed_share_rum_mono,
    drop_nonpositive = TRUE,
    keep_all_cols = FALSE
  )
  imp_out <- .split_import_consumption(
    lvi,
    feed_share_rum_mono,
    drop_nonpositive = TRUE
  )
  exp_pos <- fin_dt[!is.na(fin_dt[["export"]]) & fin_dt[["export"]] > 0]
  exp_out <- if (nrow(exp_pos) > 0L) {
    n_e <- nrow(exp_pos)
    tibble::new_tibble(
      list(
        Year = exp_pos[["Year"]],
        Province_name = exp_pos[["Province_name"]],
        Item = exp_pos[["Item"]],
        Irrig_cat = exp_pos[["Irrig_cat"]],
        Box = exp_pos[["Box"]],
        Origin = exp_pos[["Box"]],
        Destiny = rep("export", n_e),
        MgN = exp_pos[["export"]]
      ),
      nrow = n_e
    )
  } else {
    tibble::tibble(
      Year = fin_dt[["Year"]][0L],
      Province_name = character(),
      Item = character(),
      Irrig_cat = character(),
      Box = character(),
      Origin = character(),
      Destiny = character(),
      MgN = double()
    )
  }

  combined <- data.table::rbindlist(
    list(loc_out, imp_out, exp_out),
    use.names = TRUE,
    fill = TRUE
  )
  .npd_to_tbl(
    combined,
    grafs_prod_item_trade,
    codes_coefs_items_full,
    feed_share_rum_mono
  )
}

#' @title Add soil N inputs
#' @description Transforms soil N inputs (deposition, fixation, synthetic,
#' manure, urban) into long format and adds them to the production-destiny
#' dataframe.
#'
#' @param grafs_prod_destiny_final A tibble from `.finalize_prod_destiny()`
#'   containing destinies.
#' @param n_soil_inputs A dataframe with soil inputs.
#'
#' @return The input dataframe extended with soil N input flows.
#' @keywords internal
#' @noRd
.add_n_soil_inputs <- function(grafs_prod_destiny_final, soil_inputs) {
  origin_map <- c(
    deposition = "Deposition",
    fixation = "Fixation",
    synthetic = "Synthetic",
    manure = "Livestock",
    urban = "People"
  )
  soil_parts <- vector("list", length(origin_map))
  for (k in seq_along(origin_map)) {
    col_nm <- names(origin_map)[[k]]
    v <- soil_inputs[[col_nm]]
    keep <- which(!is.na(v) & v != 0)
    if (length(keep) > 0L) {
      soil_parts[[k]] <- data.table::data.table(
        Year = soil_inputs[["Year"]][keep],
        Province_name = soil_inputs[["Province_name"]][keep],
        Item = soil_inputs[["Item"]][keep],
        Irrig_cat = soil_inputs[["Irrig_cat"]][keep],
        Origin = rep(unname(origin_map[[k]]), length(keep)),
        Destiny = soil_inputs[["Box"]][keep],
        MgN = as.numeric(v[keep])
      )
    }
  }
  mg_f <- grafs_prod_destiny_final[["MgN"]]
  fin_part <- if (is.null(mg_f)) {
    grafs_prod_destiny_final[0L, , drop = FALSE]
  } else {
    keep_f <- !is.na(mg_f) & mg_f != 0
    if (all(keep_f)) {
      if (data.table::is.data.table(grafs_prod_destiny_final)) {
        data.table::copy(grafs_prod_destiny_final)
      } else {
        grafs_prod_destiny_final
      }
    } else {
      grafs_prod_destiny_final[keep_f, , drop = FALSE]
    }
  }

  parts <- c(list(fin_part), Filter(Negate(is.null), soil_parts))
  combined <- data.table::rbindlist(parts, use.names = TRUE, fill = TRUE)
  if (nrow(combined) > 0L) {
    data.table::setorderv(
      combined,
      c("Year", "Province_name", "Item", "Irrig_cat", "Origin", "Destiny"),
      na.last = TRUE
    )
  }
  .npd_to_tbl(combined, grafs_prod_destiny_final, soil_inputs)
}

.ensure_livestock_cols <- function(df) {
  required <- c("ruminant", "monogastric", "pets", "aquaculture")
  missing <- setdiff(required, names(df))
  dplyr::mutate(df, !!!purrr::map(rlang::set_names(missing), ~0))
}

#' @title Nitrogen concentration of the two wood items by tissue
#' @description Pooled medians of Thurner et al. (2025), *Biogeosciences*
#' 22(5), 1475-1493, doi:10.5194/bg-22-1475-2025, Sect. 3, p. 1480: stem
#' sapwood 0.0010 kg N per kg dry matter (n = 1048) and branch 0.0035
#' (n = 599). Harvested `Wood` (FAO roundwood) is stemwood; `Firewood` is what
#' `.add_grass_wood()` relabels from forest and shrubland residue, i.e.
#' branches and bark. The compilation is boreal and temperate and does not
#' include *Quercus ilex*, so for Spain's holm-oak forest these are the
#' nearest sourced values, not a species measurement (whep#932).
#'
#' @return A tibble with `Item`, `wood_tissue` and `wood_tissue_kgN_kgDM`.
#' @keywords internal
#' @noRd
.wood_tissue_n <- function() {
  tibble::tribble(
    ~Item,      ~wood_tissue, ~wood_tissue_kgN_kgDM,
    "Wood",     "stem",       0.0010,
    "Firewood", "branch",     0.0035
  )
}

#' @title Replace the shared wood residue nitrogen cell by tissue
#' @description For `wood_n_method = "tissue"`, overwrite `Residue_kgN_kgDM`
#' on `Wood` and `Firewood` rows with `.wood_tissue_n()`; `"single"` leaves
#' the shared `Average wood` cell of [biomass_coefs] in place.
#'
#' @param df A tibble with `Item` and `Residue_kgN_kgDM` columns.
#' @param wood_n_method `"tissue"` or `"single"`.
#'
#' @return `df` with `Residue_kgN_kgDM` replaced on the two wood items.
#' @keywords internal
#' @noRd
.apply_wood_tissue_n <- function(df, wood_n_method) {
  wood_n_method <- rlang::arg_match(wood_n_method, c("tissue", "single"))
  if (wood_n_method == "single") {
    return(df)
  }
  df |>
    dplyr::left_join(
      .wood_tissue_n() |> dplyr::select(Item, wood_tissue_kgN_kgDM),
      by = "Item"
    ) |>
    dplyr::mutate(
      Residue_kgN_kgDM = dplyr::coalesce(
        wood_tissue_kgN_kgDM,
        Residue_kgN_kgDM
      )
    ) |>
    dplyr::select(-wood_tissue_kgN_kgDM)
}

# The direct values for these four cereals represent primary-equivalent FOOD
# baskets, not the harvested grain entering animal feed or a mill. Preserve
# main's product basis for those raw-grain flows; retain the selected food
# values for human food. This does not newly validate the product coefficients.
# Scope and sources: https://github.com/eduaguilera/whep/pull/1594 (maize/oats),
# /pull/1090 (wheat), /pull/1204 (rye), and FAO Food balance sheets: a handbook,
# Chapter II.2.12, https://www.fao.org/4/x9892e/X9892e02.htm .
# Product provenance: original Biomass_coefs.xlsx, Coefs!G3/G7/G9/G10 and
# AI3/AI7/AI9/AI10 (HARVESTED PRODUCT); Sources!D2/D6/D8/D9 attribute DM to
# Guzman et al. 2014 and O2/O6/O8/O9 attribute N/DM to FEDNA 2016. Exact
# historical derivations remain unverified: these are retained baseline values.
# Archived workbook: research-sources/data/biomass-coefs-original-spain.xlsx.
# FEDNA's feed-table convention is fresh matter, protein = N * 6.25:
# https://www.fundacionfedna.org/ingredientes_para_piensos/unidades_utilizadas
# Other products retain the direct-N priority accepted for N-only GRAFS in
# https://github.com/eduaguilera/whep/pull/984#issuecomment-5451025773 .
# For Figs, Ciqual 2020 measures the edible raw fruit, not whole harvest.
# Applying it to harvested fresh mass assumes the table's Edible_portion = 1
# and equal N concentration in discarded material; this is unverified. The
# legacy product-N factor has no source in the original workbook, so it is
# not a validated alternative. Keep this scope in consumer provenance.
.grafs_product_n_density <- function(biomass, direct, product, food = FALSE) {
  dplyr::if_else(
    biomass %in% c("Wheat", "Rye", "Maize", "Oats") & !food,
    product,
    dplyr::coalesce(direct, product)
  )
}


# Modelled crop-origin support, not observed industrial plant locations.
# Retain the exact province, year, parent and regime of the processed input;
# price each output with the same N density and conservation scaling as flows.
.processing_crop_support <- function(candidate, outputs, scaling, coefs) {
  key <- c("Year", "Province_name", "Name_biomass", "Item")
  pfm <- candidate[["processed_fm"]]
  keep_c <- !is.na(pfm) & pfm > 0
  if (!any(keep_c) || nrow(outputs) == 0L) {
    empty <- tibble::tibble(
      Year = candidate[["Year"]][0L],
      Province_name = character(),
      Item = character(),
      Name_biomass = character(),
      Irrig_cat = character(),
      support_n = double()
    )
    return(whep_carry_access(empty, candidate, outputs, scaling))
  }

  reg_dt <- data.table::data.table(
    Year = candidate[["Year"]][keep_c],
    Province_name = candidate[["Province_name"]][keep_c],
    Name_biomass = candidate[["Name_biomass"]][keep_c],
    from_item = candidate[["Item"]][keep_c],
    Irrig_cat = candidate[["Irrig_cat"]][keep_c],
    processed_fm = as.numeric(pfm[keep_c])
  )[,
    lapply(.SD, sum),
    by = c("Year", "Province_name", "Name_biomass", "from_item", "Irrig_cat"),
    .SDcols = "processed_fm"
  ]
  fkey <- c("Year", "Province_name", "Name_biomass", "from_item")
  reg_tot <- reg_dt[, lapply(.SD, sum), by = fkey, .SDcols = "processed_fm"]
  denom <- reg_tot[reg_dt[, fkey, with = FALSE], on = fkey][["processed_fm"]]
  reg_dt[["regime_share"]] <- reg_dt[["processed_fm"]] / denom
  reg_dt <- reg_dt[, c(fkey, "Irrig_cat", "regime_share"), with = FALSE]

  s_dt <- data.table::data.table(
    Year = scaling[["Year"]],
    Province_name = scaling[["Province_name"]],
    Name_biomass = scaling[["Name_biomass"]],
    from_item = scaling[["Item"]],
    output_scale = scaling[["output_scale"]]
  )
  # Preserve dplyr many-to-one error class if scaling carries duplicate keys.
  if (anyDuplicated(s_dt, by = fkey) > 0L) {
    cli::cli_abort(
      "Each row in {.arg outputs} must match at most one row in {.arg scaling}.",
      class = c(
        "whep_duplicate_processing_scaling",
        "dplyr_error_join_relationship_many_to_one"
      )
    )
  }

  op <- .add_product_n_per_fm(outputs, coefs)
  op_dt <- data.table::data.table(
    Year = op[["Year"]],
    Province_name = op[["Province_name"]],
    Name_biomass = op[["Name_biomass"]],
    Item = op[["Item"]],
    from_item = op[["from_item"]],
    production_fm = as.numeric(op[["production_fm"]]),
    n_per_fm = as.numeric(op[["n_per_fm"]])
  )
  j1 <- s_dt[op_dt, on = fkey]
  j2 <- reg_dt[j1, on = fkey, allow.cartesian = TRUE]
  sup <- j2[["production_fm"]] *
    j2[["output_scale"]] *
    j2[["n_per_fm"]] *
    j2[["regime_share"]]
  ok <- which(is.finite(sup) & sup > 0)
  if (length(ok) == 0L) {
    empty <- tibble::tibble(
      Year = candidate[["Year"]][0L],
      Province_name = character(),
      Item = character(),
      Name_biomass = character(),
      Irrig_cat = character(),
      support_n = double()
    )
    return(whep_carry_access(empty, candidate, outputs, scaling))
  }
  agg <- data.table::data.table(
    Year = j2[["Year"]][ok],
    Province_name = j2[["Province_name"]][ok],
    Item = j2[["Item"]][ok],
    Name_biomass = j2[["Name_biomass"]][ok],
    Irrig_cat = j2[["Irrig_cat"]][ok],
    support_n = sup[ok]
  )[,
    lapply(.SD, sum),
    by = c("Year", "Province_name", "Item", "Name_biomass", "Irrig_cat"),
    .SDcols = "support_n"
  ]
  .npd_to_tbl(agg, candidate, outputs, scaling)
}


# Preserve residue parents before .add_grass_wood() replaces the crop name
# of Firewood and before production aggregates across source crop parents.
# The coefficients and quantities are exactly the same as the normal builder.
.crop_residue_support <- function(non_processed, coefs, wood_n_method) {
  bx <- non_processed[["Box"]]
  pt <- non_processed[["prod_type"]]
  keep <- !is.na(bx) & bx == "Cropland" & !is.na(pt) & pt == "Residue"
  if (!any(keep)) {
    empty <- tibble::tibble(
      Year = non_processed[["Year"]][0L],
      Province_name = character(),
      Item = character(),
      Name_biomass = character(),
      Irrig_cat = character(),
      support_n = double()
    )
    return(whep_carry_access(empty, non_processed))
  }
  sub <- non_processed[keep, , drop = FALSE]
  priced <- sub |>
    .prepare_prod_data(tibble::tibble(), coefs$items) |>
    .convert_fm_dm_n(coefs$biomass, wood_n_method, return_origin = TRUE)
  pn <- priced[["production_n"]]
  ok <- which(is.finite(pn) & pn > 0)
  if (length(ok) == 0L) {
    empty <- tibble::tibble(
      Year = non_processed[["Year"]][0L],
      Province_name = character(),
      Item = character(),
      Name_biomass = character(),
      Irrig_cat = character(),
      support_n = double()
    )
    return(whep_carry_access(empty, non_processed))
  }
  agg <- data.table::data.table(
    Year = priced[["Year"]][ok],
    Province_name = priced[["Province_name"]][ok],
    Item = priced[["Item"]][ok],
    Name_biomass = priced[["Name_biomass_primary"]][ok],
    Irrig_cat = priced[["Irrig_cat"]][ok],
    support_n = pn[ok]
  )[,
    lapply(.SD, sum),
    by = c("Year", "Province_name", "Item", "Name_biomass", "Irrig_cat"),
    .SDcols = "support_n"
  ]
  .npd_to_tbl(agg, non_processed)
}
