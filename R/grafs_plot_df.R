#' Create GRAFS plot dataset.
#'
#' @description
#' Combines land input data and N flows from crops, livestock, imports, and
#' exports to generate a dataset of nitrogen (MgN) by province and year, ready
#' to feed the GRAFS plot package offered by Alfredo Rodriguez.
#'
#' @param method_crop_allocation Allocation of processed crop flows.
#'   `processing_origin` uses the same province-year parent crop and irrigation
#'   support as the flow builder, preserving field-residue crop origins and
#'   any known irrigation regime. Positive flows without support abort.
#'   `pooled_equal` explicitly selects legacy pooled national parent shares and
#'   assumed equal irrigation shares where local support is missing. Neither
#'   method estimates observed industrial plant locations.
#' @param example If `TRUE`, return a small example output without downloading
#'   remote data. Default is `FALSE`.
#'
#' @return
#' A tibble with columns `province`, `year`, `label`, `data`, `align`, and
#' `arrowColor`, and `method_crop_allocation`. Each `label` is a GRAFS template token (e.g. `{ARAiN}`) and
#' `data` holds its value as a character string.
#'
#' @export
#'
#' @examples
#' create_grafs_plot_df(example = TRUE)
create_grafs_plot_df <- function(
  example = FALSE,
  method_crop_allocation = c("processing_origin", "pooled_equal")
) {
  method_crop_allocation <- rlang::arg_match(method_crop_allocation)
  if (example) {
    return(
      .example_create_grafs_plot_df() |>
        dplyr::mutate(method_crop_allocation = method_crop_allocation)
    )
  }

  bundle <- .combine_prov_nat_destiny(return_support = TRUE)
  prov_destiny_df <- bundle$flows
  n_balance <- whep_read_file("n_balance_ygpit_all")

  df_land <- .create_land_df(
    prov_destiny_df,
    bundle$processing_support,
    method_crop_allocation
  )
  df_flow <- .create_n_flow_df(prov_destiny_df)
  df_import <- .create_n_import_df(prov_destiny_df)
  df_lu <- .create_livestock_lu_df()
  df_population <- .create_population_df()
  df_n_input <- .create_n_input_df(n_balance, prov_destiny_df)
  df_land_surplus <- .create_land_surplus_df(prov_destiny_df)
  df_livestock <- .create_livestock_df(prov_destiny_df)
  df_lv_r_m <- .create_feed_df(prov_destiny_df)
  df_crop_losses <- .create_crop_losses_df(prov_destiny_df)
  df_processing_losses <- .create_processing_losses_df(prov_destiny_df)
  df_animal_losses <- .create_animal_losses_df(prov_destiny_df)
  df_livestock_export <- .create_livestock_export_df(prov_destiny_df)
  df_milk <- .create_milk_df(prov_destiny_df)
  df_livestock_total <- .create_livestock_total_df(prov_destiny_df)
  df_livestock_inedible <- .create_livestock_inedible_df(prov_destiny_df)

  df_crplndtot <- .create_cropland_total_df(
    df_flow,
    df_processing_losses
  )

  df_all_flows <- dplyr::bind_rows(
    df_flow,
    df_import,
    df_livestock,
    df_milk,
    df_livestock_export,
    df_lv_r_m,
    df_crop_losses,
    df_processing_losses,
    df_animal_losses,
    df_livestock_inedible
  )
  df_livestock_surplus <- .create_livestock_surplus_df(df_all_flows)
  df_wastewater_surplus <- .create_wastewater_surplus_df(
    df_all_flows,
    prov_destiny_df
  )

  df_combined <- .combine_and_finalize_df(
    crop_livestock_flows = df_flow,
    df_livestock = dplyr::bind_rows(df_livestock, df_milk, df_livestock_export),
    df_lv_r_m = df_lv_r_m,
    df_crop_losses = df_crop_losses,
    df_processing_losses = df_processing_losses,
    df_animal_losses = df_animal_losses,
    df_livestock_total = df_livestock_total,
    df_livestock_surplus = df_livestock_surplus,
    df_land_surplus = df_land_surplus,
    df_livestock_inedible = df_livestock_inedible
  )

  .assemble_grafs_df(list(
    df_land = df_land,
    df_combined = df_combined,
    df_import = df_import,
    df_lu = df_lu,
    df_n_input = df_n_input,
    df_population = df_population,
    df_crplndtot = df_crplndtot,
    df_wastewater_surplus = df_wastewater_surplus
  )) |>
    dplyr::mutate(method_crop_allocation = method_crop_allocation)
}

# Private helpers --------------------------------------------------------------

.select_flow_cols <- function(flow_df) {
  dplyr::select(flow_df, province, year, label, data, align)
}


# The provincial/national N flow builders on main return snake_case output
# columns, while the GRAFS helpers and the raw pins they read (n_balance,
# livestock_prod_ygps, ...) work in the pins' native PascalCase. Rename the
# flow output back to PascalCase so every helper sees one consistent schema.
.rename_destiny_pascal <- function(destiny_df) {
  destiny_df |>
    dplyr::rename(
      Province_name = province_name,
      Year = year,
      Item = item,
      Irrig_cat = irrig_cat,
      Box = box,
      Origin = origin,
      Destiny = destiny,
      MgN = mg_n
    )
}

.combine_prov_nat_destiny <- function(return_support = FALSE) {
  if (return_support) {
    return(.grafs_destiny_bundle())
  }
  prov_destiny_df <- create_n_prov_destiny() |>
    .rename_destiny_pascal()

  nat_destiny_df <- create_n_nat_destiny() |>
    .rename_destiny_pascal() |>
    dplyr::mutate(Province_name = "Spain")

  prov_destiny_df |>
    dplyr::filter(Province_name != "Spain") |>
    dplyr::bind_rows(nat_destiny_df)
}

.grafs_in_set <- function(x, set) {
  data.table::chmatch(x, set, nomatch = 0L) > 0L
}

.grafs_sum_by <- function(df, by_cols, val_col, keep = NULL) {
  if (!is.null(keep)) {
    if (!any(keep)) {
      cols <- lapply(by_cols, \(nm) .subset2(df, nm)[0L])
      cols[[length(cols) + 1L]] <- numeric(0L)
      names(cols) <- c(by_cols, val_col)
      return(data.table::setDT(cols))
    }
    idx <- which(keep)
    cols <- lapply(by_cols, \(nm) .subset2(df, nm)[idx])
    cols[[length(cols) + 1L]] <- as.numeric(.subset2(df, val_col)[idx])
  } else {
    if (nrow(df) == 0L) {
      cols <- lapply(by_cols, \(nm) .subset2(df, nm)[0L])
      cols[[length(cols) + 1L]] <- numeric(0L)
      names(cols) <- c(by_cols, val_col)
      return(data.table::setDT(cols))
    }
    cols <- lapply(by_cols, \(nm) .subset2(df, nm))
    cols[[length(cols) + 1L]] <- as.numeric(.subset2(df, val_col))
  }
  names(cols) <- c(by_cols, val_col)
  dt <- data.table::setDT(cols)
  agg <- dt[,
    lapply(.SD, sum, na.rm = TRUE),
    by = by_cols,
    .SDcols = val_col
  ]
  data.table::setorderv(agg, by_cols, na.last = TRUE)
  agg
}

.create_cropland_total_df <- function(
  df_flow,
  df_processing_losses
) {
  cropland_labels <- c(
    "{CROP_EXPORT}",
    "{CROPS_TO_POP}",
    "{CROPS_TO_LIVESTOCK}",
    "{CRP_PROCLOSS}"
  )

  # Processing losses leave the cropland system just like exports, food and
  # feed do, so the cropland throughput total must count them too -- df_flow
  # alone does not carry {CRP_PROCLOSS}. {CRP_PROCLOSS} itself already
  # includes the population_food_inedible remainder
  # (.create_processing_losses_df()), so {CROPS_TO_POP}'s edible-only basis
  # does not understate this total.
  prov <- c(
    .subset2(df_flow, "province"),
    .subset2(df_processing_losses, "province")
  )
  yr <- c(.subset2(df_flow, "year"), .subset2(df_processing_losses, "year"))
  lbl <- c(.subset2(df_flow, "label"), .subset2(df_processing_losses, "label"))
  dat <- c(
    suppressWarnings(as.numeric(.subset2(df_flow, "data"))),
    suppressWarnings(as.numeric(.subset2(df_processing_losses, "data")))
  )

  in_lbl <- data.table::chmatch(lbl, cropland_labels, nomatch = 0L) > 0L
  is_prov <- in_lbl & !is.na(prov) & prov != "Spain"
  is_spain <- in_lbl & !is.na(prov) & prov == "Spain"

  parts <- list()
  if (any(is_prov)) {
    p_idx <- which(is_prov)
    dt_p <- data.table::setDT(list(
      province = prov[p_idx],
      year = yr[p_idx],
      data = dat[p_idx]
    ))
    agg_p <- dt_p[,
      lapply(.SD, sum, na.rm = TRUE),
      by = c("province", "year"),
      .SDcols = "data"
    ]
    data.table::setorderv(agg_p, c("province", "year"), na.last = TRUE)
    parts[[length(parts) + 1L]] <- agg_p
  }
  if (any(is_spain)) {
    s_idx <- which(is_spain)
    dt_s <- data.table::setDT(list(year = yr[s_idx], data = dat[s_idx]))
    agg_s <- dt_s[,
      lapply(.SD, sum, na.rm = TRUE),
      by = "year",
      .SDcols = "data"
    ]
    data.table::setorderv(agg_s, "year", na.last = TRUE)
    data.table::set(
      agg_s,
      j = "province",
      value = rep.int("Spain", nrow(agg_s))
    )
    parts[[length(parts) + 1L]] <- agg_s
  }

  if (length(parts) == 0L) {
    out <- tibble::new_tibble(
      list(
        province = prov[0L],
        year = yr[0L],
        data = numeric(0L),
        label = character(0L),
        align = character(0L)
      ),
      nrow = 0L
    )
    return(whep_carry_access(out, df_flow, df_processing_losses))
  }

  res <- data.table::rbindlist(parts, use.names = TRUE)
  n_r <- nrow(res)
  out <- tibble::new_tibble(
    list(
      province = res[["province"]],
      year = res[["year"]],
      data = res[["data"]],
      label = rep.int("{CRPLNDTOTN}", n_r),
      align = rep.int("R", n_r)
    ),
    nrow = n_r
  )
  whep_carry_access(out, df_flow, df_processing_losses)
}

.assemble_grafs_df <- function(components) {
  pieces <- lapply(components, \(df) {
    list(
      province = .subset2(df, "province"),
      year = .subset2(df, "year"),
      label = .subset2(df, "label"),
      data = as.character(.subset2(df, "data")),
      align = .subset2(df, "align")
    )
  })
  bound <- data.table::rbindlist(pieces)
  keep <- !is.na(bound[["province"]]) & !is.na(bound[["year"]])
  if (!all(keep)) {
    bound <- bound[keep]
  }
  data.table::setorderv(bound, c("province", "year", "label"), na.last = TRUE)
  data.table::set(bound, j = "arrowColor", value = rep.int("", nrow(bound)))
  df_final <- tibble::new_tibble(as.list(bound), nrow = nrow(bound))
  df_final <- do.call(whep_carry_access, c(list(df_final), components))

  df_final |>
    .rescale_grafs_labels() |>
    .add_spain_totals() |>
    .collapse_grafs_labels()
}

.rescale_grafs_labels <- function(df_final) {
  n_labels <- c(
    "{IMANOT}",
    "{IMANOTR}",
    "{IMANOTM}",
    "{IMPHUMANMEAT}",
    "{IMPHUMANEGGS}",
    "{IMPHUMFISH}",
    "{IMPHUMMILK}",
    "{IMPORT_ANIMALCR}",
    "{IMPORT_ANIMALCR_RUM}",
    "{IMPORT_ANIMALCR_MONOG}",
    "{CROP_POPIMPORT}",
    "{IMPHMANA}",
    "{CROP_EXPORT}",
    "{CROPS_TO_POP}",
    "{CROPS_TO_LIVESTOCK}",
    "{CROPS_TO_AQUACULTURE}",
    "{LIVESTOCK_TO_HUMAN}",
    "{GRASS_TO_LIVESTOCK}",
    "{GRASS_TO_AQUACULTURE}",
    "{RCRTOLVSTCK_R}",
    "{MCRTOLVSTCK_M}",
    "{CRP_OTHUSES}",
    "{AN_LS}",
    "{AN_OTH}",
    "{AN_LS_OTH}",
    "{LV_EDBL}",
    "{LVSTCK_NOEDIBLE}",
    "{LVSTCK_INEDIBLE}",
    "{LVST_MILK}",
    "{LIVESTOCK_EXPORTED}",
    "{LVSTCKTOTN}",
    "{OXDEPCROPS}",
    "{FIXCR}",
    "{LIVESTOCK_TO_CROPS}",
    "{LIVESTOCK_TO_GRASS}",
    "{OXDEPGRASS}",
    "{SYF_GRASS}",
    "{SYNTHF_TOTAL}",
    "{SYNTHF}",
    "{FIXGR}",
    "{FIX_DEP_GRASS}",
    "{FIX_DEP_CR}",
    "{CROP_SURPLUS}",
    "{GRASS_SURPLUS}",
    "{LIVGASLOSS}",
    "{WASTEWATER}",
    "{ORGOT}",
    "{CRP_PROCLOSS}",
    "{CRPLNDTOTN}",
    "{GREHN}",
    "{FORN}",
    "{PERiN}",
    "{PERrN}",
    "{HORiN}",
    "{HORrN}",
    "{NPEiN}",
    "{NPErN}",
    "{ARAiN}",
    "{ARArN}"
  )

  # Coerce only the N-value labels; text tokens such as {PROVINCE_NAME} must
  # keep their original string (as.numeric() would turn them into NA).
  lbl <- .subset2(df_final, "label")
  dat <- as.character(.subset2(df_final, "data"))
  hit <- data.table::chmatch(lbl, n_labels, nomatch = 0L) > 0L
  if (any(hit)) {
    dat[hit] <- as.character(suppressWarnings(as.numeric(dat[hit])) / 1000)
  }
  out <- if (data.table::is.data.table(df_final)) {
    data.table::copy(df_final)
  } else {
    df_final
  }
  out[["data"]] <- dat
  whep_carry_access(out, df_final)
}

.add_spain_totals <- function(df_final) {
  missing_labels <- c(
    "{FORha}",
    "{FORMha}",
    "{FORN}",
    "{HAGRASS}",
    "{HACULT}",
    "{GREHMha}",
    "{POPULATIONM}",
    "{PERiMha}",
    "{PERrMha}",
    "{NPEiMha}",
    "{NPErMha}",
    "{RUMIANTSMLU}",
    "{MONOGMLU}",
    "{GRASSMha}",
    "{HORiN}",
    "{HORrN}",
    "{ARAiN}",
    "{ARArN}",
    "{KM2_PROVINCE}",
    "{AN_LS}",
    "{AN_OTH}",
    "{AN_LS_OTH}"
  )

  prov <- .subset2(df_final, "province")
  lbl <- .subset2(df_final, "label")
  keep <- !is.na(prov) &
    prov != "Spain" &
    data.table::chmatch(lbl, missing_labels, nomatch = 0L) > 0L
  if (!any(keep)) {
    return(df_final)
  }
  idx <- which(keep)
  dt <- data.table::setDT(list(
    year = .subset2(df_final, "year")[idx],
    label = lbl[idx],
    data = as.numeric(.subset2(df_final, "data")[idx])
  ))
  agg <- dt[,
    lapply(.SD, sum, na.rm = TRUE),
    by = c("year", "label"),
    .SDcols = "data"
  ]
  data.table::setorderv(agg, c("year", "label"), na.last = TRUE)
  n_s <- nrow(agg)
  df_missing_spain <- tibble::new_tibble(
    list(
      year = agg[["year"]],
      label = agg[["label"]],
      data = as.character(agg[["data"]]),
      province = rep.int("Spain", n_s),
      align = rep.int("R", n_s)
    ),
    nrow = n_s
  )
  out <- dplyr::bind_rows(df_final, df_missing_spain)
  whep_carry_access(out, df_final)
}

.collapse_grafs_labels <- function(df_final) {
  non_additive_labels <- c(
    "{YEAR}",
    "{PROVINCE_NAME}",
    "{WIDTH_MAX}",
    "{FORha}",
    "{FORMha}",
    "{HAGRASS}",
    "{HACULT}",
    "{GREHha}",
    "{GREHMha}",
    "{PERiha}",
    "{PERrha}",
    "{HORiha}",
    "{HORrha}",
    "{NPEiha}",
    "{NPErha}",
    "{ARAiha}",
    "{ARArha}",
    "{PERiMha}",
    "{PERrMha}",
    "{HORiMha}",
    "{HORrMha}",
    "{NPEiMha}",
    "{NPErMha}",
    "{ARAiMha}",
    "{ARArMha}",
    "{RUMIANTSLU}",
    "{RUMIANTSMLU}",
    "{MONOGLU}",
    "{MONOGMLU}",
    "{POPULATIONM}",
    "{KM2_PROVINCE}"
  )

  prov <- .subset2(df_final, "province")
  yr <- .subset2(df_final, "year")
  lbl <- .subset2(df_final, "label")
  aln <- .subset2(df_final, "align")
  if (length(prov) == 0L) {
    out <- tibble::new_tibble(
      list(
        province = prov[0L],
        year = yr[0L],
        label = lbl[0L],
        data = character(0L),
        align = aln[0L],
        arrowColor = character(0L)
      ),
      nrow = 0L
    )
    return(whep_carry_access(out, df_final))
  }

  dat <- as.character(.subset2(df_final, "data"))
  data_num <- suppressWarnings(as.numeric(dat))
  is_num <- !is.na(data_num)
  is_non_add <- data.table::chmatch(lbl, non_additive_labels, nomatch = 0L) > 0L

  parts <- list()
  add_idx <- which(!is_non_add)
  if (length(add_idx) > 0L) {
    add_dt <- data.table::setDT(list(
      province = prov[add_idx],
      year = yr[add_idx],
      label = lbl[add_idx],
      data_num = data_num[add_idx],
      has_num = as.integer(is_num[add_idx])
    ))
    add_sum <- add_dt[,
      lapply(.SD, sum, na.rm = TRUE),
      by = c("province", "year", "label"),
      .SDcols = c("data_num", "has_num")
    ]
    add_meta <- unique(
      data.table::setDT(list(
        province = prov[add_idx],
        year = yr[add_idx],
        label = lbl[add_idx],
        data = dat[add_idx],
        align = aln[add_idx]
      )),
      by = c("province", "year", "label")
    )
    out_dat <- add_meta[["data"]]
    has_n <- add_sum[["has_num"]] > 0L
    if (any(has_n)) {
      out_dat[has_n] <- as.character(add_sum[["data_num"]][has_n])
    }
    parts[[length(parts) + 1L]] <- data.table::setDT(list(
      province = add_sum[["province"]],
      year = add_sum[["year"]],
      label = add_sum[["label"]],
      data = out_dat,
      align = add_meta[["align"]]
    ))
  }

  na_idx <- which(is_non_add)
  if (length(na_idx) > 0L) {
    na_first <- unique(
      data.table::setDT(list(
        province = prov[na_idx],
        year = yr[na_idx],
        label = lbl[na_idx],
        data = dat[na_idx],
        align = aln[na_idx]
      )),
      by = c("province", "year", "label")
    )
    out_dat <- na_first[["data"]]
    num_sub <- na_idx[is_num[na_idx]]
    if (length(num_sub) > 0L) {
      na_num <- unique(
        data.table::setDT(list(
          province = prov[num_sub],
          year = yr[num_sub],
          label = lbl[num_sub],
          data_num = data_num[num_sub]
        )),
        by = c("province", "year", "label")
      )
      hit <- na_first[na_num, on = c("province", "year", "label"), which = TRUE]
      out_dat[hit] <- as.character(na_num[["data_num"]])
    }
    parts[[length(parts) + 1L]] <- data.table::setDT(list(
      province = na_first[["province"]],
      year = na_first[["year"]],
      label = na_first[["label"]],
      data = out_dat,
      align = na_first[["align"]]
    ))
  }

  res <- data.table::rbindlist(parts)
  data.table::setorderv(res, c("province", "year", "label"), na.last = TRUE)
  n_r <- nrow(res)
  out <- tibble::new_tibble(
    list(
      province = res[["province"]],
      year = res[["year"]],
      label = res[["label"]],
      data = res[["data"]],
      align = res[["align"]],
      arrowColor = rep.int("", n_r)
    ),
    nrow = n_r
  )
  whep_carry_access(out, df_final)
}

#' Create nitrogen import dataset by province.
#'
#' @description
#' Generates a dataset of nitrogen flows (MgN) by province and year, including
#' N soil inputs, production data, and imports.
#'
#' @param prov_destiny_df A tibble of production and destiny N flows.
#'
#' @return
#' A tibble with columns `province`, `year`, `label`, `data`, and `align`.
#'
#' @noRd
.grafs_complete_grid <- function(
  df,
  provs,
  yrs,
  lbls,
  fill_data,
  fill_align = "L"
) {
  if (length(provs) == 0L || length(yrs) == 0L || length(lbls) == 0L) {
    return(tibble::new_tibble(
      list(
        province = provs[0L],
        year = yrs[0L],
        label = lbls[0L],
        data = fill_data[0L],
        align = fill_align[0L]
      ),
      nrow = 0L
    ))
  }
  grid <- data.table::CJ(
    province = vctrs::vec_sort(unique(provs)),
    year = vctrs::vec_sort(unique(yrs)),
    label = vctrs::vec_sort(unique(lbls)),
    sorted = FALSE,
    unique = FALSE
  )
  src <- data.table::setDT(list(
    province = .subset2(df, "province"),
    year = .subset2(df, "year"),
    label = .subset2(df, "label"),
    data = .subset2(df, "data"),
    align = .subset2(df, "align")
  ))
  res <- src[grid, on = c("province", "year", "label")]
  d_col <- res[["data"]]
  a_col <- res[["align"]]
  if (anyNA(d_col)) {
    d_col[is.na(d_col)] <- fill_data
  }
  if (anyNA(a_col)) {
    a_col[is.na(a_col)] <- fill_align
  }
  tibble::new_tibble(
    list(
      province = res[["province"]],
      year = res[["year"]],
      label = res[["label"]],
      data = d_col,
      align = a_col
    ),
    nrow = nrow(res)
  )
}

.create_n_import_df <- function(prov_destiny_df = NULL) {
  if (is.null(prov_destiny_df)) {
    prov_destiny_df <- .combine_prov_nat_destiny()
  }

  raw_items <- whep_read_file("codes_coefs_items_full")
  it_col <- .subset2(raw_items, "item")
  gp_col <- .subset2(raw_items, "group")
  ok_it <- !is.na(it_col) & !is.na(gp_col)
  item_box_lookup <- unique(
    data.table::setDT(list(item = it_col[ok_it], group = gp_col[ok_it])),
    by = "item"
  )

  df_n_flows <- prov_destiny_df |>
    .classify_import_flows(item_box_lookup) |>
    .append_import_aggregates()
  n_fl <- nrow(df_n_flows)
  df_n_flows <- tibble::new_tibble(
    list(
      province = .subset2(df_n_flows, "Province_name"),
      year = .subset2(df_n_flows, "Year"),
      label = .subset2(df_n_flows, "label"),
      data = .subset2(df_n_flows, "data"),
      align = rep.int("L", n_fl)
    ),
    nrow = n_fl
  )

  right_labels <- c(
    "{CROP_POPIMPORT}",
    "{IMPORT_ANIMALCR_RUM}",
    "{IMPORT_ANIMALCR_MONOG}",
    "{IMPORT_ANIMALCR}",
    "{IMANOTR}",
    "{IMANOTM}",
    "{IMANOT}",
    "{ORGOT}"
  )

  bound <- dplyr::bind_rows(
    df_n_flows,
    .import_animal_products(prov_destiny_df),
    .import_crop_popimport(prov_destiny_df)
  )
  out <- .grafs_complete_grid(
    bound,
    provs = unique(.subset2(bound, "province")),
    yrs = unique(.subset2(bound, "year")),
    lbls = unique(.subset2(bound, "label")),
    fill_data = 0,
    fill_align = "L"
  )
  is_r <- data.table::chmatch(
    .subset2(out, "label"),
    right_labels,
    nomatch = 0L
  ) >
    0L
  out[["align"]] <- ifelse(is_r, "R", "L")
  whep_carry_access(out, prov_destiny_df)
}

# Classify each raw import/soil-input flow into its GRAFS label, then aggregate
# to one N value per province, year and label.
.classify_import_flows <- function(prov_destiny_df, item_box_lookup) {
  item <- as.character(.subset2(prov_destiny_df, "Item"))
  box <- as.character(.subset2(prov_destiny_df, "Box"))
  orig <- as.character(.subset2(prov_destiny_df, "Origin"))
  dest <- as.character(.subset2(prov_destiny_df, "Destiny"))
  lk_it <- as.character(.subset2(item_box_lookup, "item"))
  lk_gp <- as.character(.subset2(item_box_lookup, "group"))
  grp <- lk_gp[data.table::chmatch(item, lk_it)]

  box_filled <- data.table::fcase(
    .grafs_in_set(item, c("Holm oak", "Average wood"))                      ,
    "semi_natural_agroecosystems"                                           ,
    item == "Fallow"                                                        ,
    "Cropland"                                                              ,
    .grafs_in_set(grp, c("Crop products", "Primary crops", "crop residue")) ,
    "Cropland"                                                              ,
    .grafs_in_set(grp, c("Livestock products", "Livestock"))                ,
    "Livestock"                                                             ,
    .grafs_in_set(grp, c("Agro-industry", "Fish"))                          ,
    grp                                                                     ,
    !is.na(box)                                                             ,
    box                                                                     ,
    default = NA_character_
  )

  is_out <- !is.na(orig) & orig == "Outside"
  is_pop <- !is.na(dest) &
    (dest == "population_food" | dest == "population_other_uses")
  is_agro <- !is.na(box_filled) & box_filled == "Agro-industry"
  not_agro <- !is.na(box_filled) & box_filled != "Agro-industry"

  milk_items <- c(
    "Milk - Excluding Butter",
    "Milk, lactation",
    "Whey",
    "Butter, Ghee"
  )
  meat_items <- c(
    "Bovine Meat",
    "Mutton & Goat Meat",
    "Pigmeat",
    "Poultry Meat",
    "Meat, Other",
    "Offals, Edible"
  )

  lbl <- data.table::fcase(
    is_agro & is_out & dest == "livestock_rum"                   ,
    "{IMANOTR}"                                                  ,
    is_agro & is_out & dest == "livestock_mono"                  ,
    "{IMANOTM}"                                                  ,
    .grafs_in_set(item, milk_items) & is_out & is_pop            ,
    "{IMPHUMMILK}"                                               ,
    .grafs_in_set(item, meat_items) & is_out & is_pop            ,
    "{IMPHUMANMEAT}"                                             ,
    item == "Eggs" & is_out & is_pop                             ,
    "{IMPHUMANEGGS}"                                             ,
    box_filled == "Fish" & is_out & is_pop                       ,
    "{IMPHUMFISH}"                                               ,
    not_agro & is_out & dest == "livestock_rum"                  ,
    "{IMPORT_ANIMALCR_RUM}"                                      ,
    not_agro & is_out & dest == "livestock_mono"                 ,
    "{IMPORT_ANIMALCR_MONOG}"                                    ,
    orig == "Livestock" & dest == "Cropland"                     ,
    "{LIVESTOCK_TO_CROPS}"                                       ,
    orig == "Livestock" & dest == "semi_natural_agroecosystems"  ,
    "{LIVESTOCK_TO_GRASS}"                                       ,
    orig == "Deposition" & dest == "Cropland"                    ,
    "{OXDEPCROPS}"                                               ,
    orig == "Fixation" & dest == "Cropland"                      ,
    "{FIXCR}"                                                    ,
    orig == "Synthetic" & dest == "Cropland"                     ,
    "{SYNTHF}"                                                   ,
    orig == "Deposition" & dest == "semi_natural_agroecosystems" ,
    "{OXDEPGRASS}"                                               ,
    orig == "Fixation" & dest == "semi_natural_agroecosystems"   ,
    "{FIXGR}"                                                    ,
    orig == "Synthetic" & dest == "semi_natural_agroecosystems"  ,
    "{SYF_GRASS}"                                                ,
    orig == "People" & dest == "Cropland"                        ,
    "{ORGOT}"                                                    ,
    default = NA_character_
  )

  keep <- !is.na(lbl)
  if (!any(keep)) {
    out <- tibble::new_tibble(
      list(
        Province_name = .subset2(prov_destiny_df, "Province_name")[0L],
        Year = .subset2(prov_destiny_df, "Year")[0L],
        label = character(0L),
        data = numeric(0L)
      ),
      nrow = 0L
    )
    return(whep_carry_access(out, prov_destiny_df))
  }
  idx <- which(keep)
  dt <- data.table::setDT(list(
    Province_name = .subset2(prov_destiny_df, "Province_name")[idx],
    Year = .subset2(prov_destiny_df, "Year")[idx],
    label = lbl[idx],
    data = as.numeric(.subset2(prov_destiny_df, "MgN")[idx])
  ))
  agg <- dt[,
    lapply(.SD, sum, na.rm = TRUE),
    by = c("Province_name", "Year", "label"),
    .SDcols = "data"
  ]
  data.table::setorderv(
    agg,
    c("Province_name", "Year", "label"),
    na.last = TRUE
  )
  out <- tibble::new_tibble(as.list(agg), nrow = nrow(agg))
  whep_carry_access(out, prov_destiny_df)
}

# Bind the classified flows with the derived roll-up labels (combined
# fixation+deposition, total animal-crop imports, total synthetic, total
# non-food agro-industry imports).
.append_import_aggregates <- function(df_n_flows) {
  lbl <- .subset2(df_n_flows, "label")
  syn_idx <- which(!is.na(lbl) & lbl == "{SYNTHF}")
  df_synth_total <- tibble::new_tibble(
    list(
      Province_name = .subset2(df_n_flows, "Province_name")[syn_idx],
      Year = .subset2(df_n_flows, "Year")[syn_idx],
      label = rep.int("{SYNTHF_TOTAL}", length(syn_idx)),
      data = .subset2(df_n_flows, "data")[syn_idx]
    ),
    nrow = length(syn_idx)
  )

  out <- dplyr::bind_rows(
    df_n_flows,
    .sum_import_labels(
      df_n_flows,
      c("{OXDEPCROPS}", "{FIXCR}"),
      "{FIX_DEP_CR}"
    ),
    .sum_import_labels(
      df_n_flows,
      c("{OXDEPGRASS}", "{FIXGR}"),
      "{FIX_DEP_GRASS}"
    ),
    .sum_import_labels(
      df_n_flows,
      c("{IMPORT_ANIMALCR_RUM}", "{IMPORT_ANIMALCR_MONOG}"),
      "{IMPORT_ANIMALCR}"
    ),
    df_synth_total,
    .sum_import_labels(df_n_flows, c("{IMANOTR}", "{IMANOTM}"), "{IMANOT}")
  )
  whep_carry_access(out, df_n_flows)
}

.sum_import_labels <- function(df_n_flows, from, to) {
  keep <- data.table::chmatch(
    .subset2(df_n_flows, "label"),
    from,
    nomatch = 0L
  ) >
    0L
  if (!any(keep)) {
    return(tibble::new_tibble(
      list(
        Province_name = .subset2(df_n_flows, "Province_name")[0L],
        Year = .subset2(df_n_flows, "Year")[0L],
        data = numeric(0L),
        label = character(0L)
      ),
      nrow = 0L
    ))
  }
  idx <- which(keep)
  dt <- data.table::setDT(list(
    Province_name = .subset2(df_n_flows, "Province_name")[idx],
    Year = .subset2(df_n_flows, "Year")[idx],
    data = .subset2(df_n_flows, "data")[idx]
  ))
  agg <- dt[,
    lapply(.SD, sum),
    by = c("Province_name", "Year"),
    .SDcols = "data"
  ]
  data.table::setorderv(agg, c("Province_name", "Year"), na.last = TRUE)
  n_r <- nrow(agg)
  tibble::new_tibble(
    list(
      Province_name = agg[["Province_name"]],
      Year = agg[["Year"]],
      data = agg[["data"]],
      label = rep.int(to, n_r)
    ),
    nrow = n_r
  )
}

# Imported animal and fish products consumed by the population ({IMPHMANA}).
.import_animal_products <- function(prov_destiny_df) {
  orig <- .subset2(prov_destiny_df, "Origin")
  dest <- .subset2(prov_destiny_df, "Destiny")
  box <- .subset2(prov_destiny_df, "Box")
  keep <- !is.na(orig) &
    orig == "Outside" &
    !is.na(dest) &
    (dest == "population_food" | dest == "population_other_uses") &
    !is.na(box) &
    (box == "Livestock" | box == "Fish")
  agg <- .grafs_sum_by(prov_destiny_df, c("Province_name", "Year"), "MgN", keep)
  n_r <- nrow(agg)
  out <- tibble::new_tibble(
    list(
      province = agg[["Province_name"]],
      year = agg[["Year"]],
      label = rep.int("{IMPHMANA}", n_r),
      data = agg[["MgN"]],
      align = rep.int("L", n_r)
    ),
    nrow = n_r
  )
  whep_carry_access(out, prov_destiny_df)
}

# Imported cropland products consumed by the population ({CROP_POPIMPORT}).
.import_crop_popimport <- function(prov_destiny_df) {
  orig <- .subset2(prov_destiny_df, "Origin")
  dest <- .subset2(prov_destiny_df, "Destiny")
  box <- .subset2(prov_destiny_df, "Box")
  keep <- !is.na(box) &
    box == "Cropland" &
    !is.na(orig) &
    orig == "Outside" &
    !is.na(dest) &
    (dest == "population_food" | dest == "population_other_uses")
  agg <- .grafs_sum_by(prov_destiny_df, c("Province_name", "Year"), "MgN", keep)
  n_r <- nrow(agg)
  out <- tibble::new_tibble(
    list(
      province = agg[["Province_name"]],
      year = agg[["Year"]],
      label = rep.int("{CROP_POPIMPORT}", n_r),
      data = agg[["MgN"]],
      align = rep.int("R", n_r)
    ),
    nrow = n_r
  )
  whep_carry_access(out, prov_destiny_df)
}

#' Create livestock units (LU) dataset.
#'
#' @description
#' Calculates livestock units (LU) by province and year for ruminants and
#' monogastric animals, converting stock numbers into standardised LU values.
#'
#' @return
#' A tibble with columns `province`, `year`, `label`, `data`, and `align`.
#'
#' @noRd
.create_livestock_lu_df <- function() {
  livestock_lu <- whep_read_file("livestock_prod_ygps")
  lu_lookup <- whep_read_file("livestock_units")

  livestock_lu |>
    dplyr::select(
      Province_name,
      Year,
      Livestock_cat,
      Stock_Number
    ) |>
    dplyr::distinct() |>
    dplyr::left_join(
      lu_lookup,
      by = "Livestock_cat"
    ) |>
    dplyr::filter(!is.na(LU_head), system %in% c("ruminant", "monogastric")) |>
    dplyr::mutate(
      LU = Stock_Number * LU_head
    ) |>
    dplyr::group_by(Province_name, Year, system) |>
    dplyr::summarise(LU = sum(LU, na.rm = TRUE), .groups = "drop") |>
    dplyr::mutate(
      system = factor(system, levels = c("ruminant", "monogastric"))
    ) |>
    tidyr::pivot_wider(
      names_from = system,
      values_from = LU,
      values_fill = 0,
      names_expand = TRUE
    ) |>
    dplyr::mutate(
      `{RUMIANTSLU}` = ruminant,
      `{RUMIANTSMLU}` = ruminant / 1e6,
      `{MONOGLU}` = monogastric,
      `{MONOGMLU}` = monogastric / 1e6
    ) |>
    dplyr::select(
      province = Province_name,
      year = Year,
      `{RUMIANTSLU}`,
      `{RUMIANTSMLU}`,
      `{MONOGLU}`,
      `{MONOGMLU}`
    ) |>
    tidyr::pivot_longer(
      cols = -c(province, year),
      names_to = "label",
      values_to = "data"
    ) |>
    dplyr::mutate(align = "R")
}

#' Create land dataset by province.
#'
#' @description
#' Generates a dataset of land use by province and year for cropland (permanent
#' and non-permanent), horticulture, and forest area, both as N and area (ha),
#' separated into irrigated and rainfed.
#'
#' @param prov_destiny_df A tibble of N flows with columns `Origin`, `Item`,
#'   `Irrig_cat`, `Province_name`, `Year`, and `MgN`.
#'
#' @return
#' A tibble with columns `province`, `year`, `label`, `data`, and `align`.
#'
#' @noRd
.create_land_df <- function(
  prov_destiny_df,
  processing_support = NULL,
  method_crop_allocation = "pooled_equal"
) {
  n_balance <- whep_read_file("n_balance_ygpit_all")
  crop_lookup <- whep_read_file("grafs_crop_categories") |>
    .complete_grafs_crop_types()

  permanent_biomass <- .biomass_of_type(crop_lookup, "permanent")
  horticulture_biomass <- .biomass_of_type(crop_lookup, "horticulture")
  non_permanent_biomass <- .biomass_of_type(crop_lookup, "non_permanent")

  forest_land <- c("Forest_low", "Forest_high", "Dehesa")
  df_area <- .create_land_area_df(
    n_balance,
    forest_land,
    permanent_biomass,
    horticulture_biomass,
    non_permanent_biomass
  )

  df_crop_type_n <- .create_crop_type_n_df(
    prov_destiny_df,
    crop_lookup,
    n_balance,
    processing_support,
    method_crop_allocation
  )

  dplyr::bind_rows(df_area, df_crop_type_n)
}

.grafs_wide_to_long <- function(
  prov,
  yr,
  val_cols,
  labels,
  align_val
) {
  n_g <- length(prov)
  n_v <- length(labels)
  if (n_g == 0L || n_v == 0L) {
    return(tibble::new_tibble(
      list(
        province = prov[0L],
        year = yr[0L],
        label = character(0L),
        data = numeric(0L),
        align = character(0L)
      ),
      nrow = 0L
    ))
  }
  mat <- do.call(rbind, val_cols)
  total_n <- n_g * n_v
  tibble::new_tibble(
    list(
      province = rep(prov, each = n_v),
      year = rep(yr, each = n_v),
      label = rep.int(labels, n_g),
      data = as.numeric(mat),
      align = rep.int(align_val, total_n)
    ),
    nrow = total_n
  )
}

.create_land_area_df <- function(
  n_balance,
  forest_land,
  permanent_biomass,
  horticulture_biomass,
  non_permanent_biomass
) {
  lu <- as.character(.subset2(n_balance, "LandUse"))
  keep <- data.table::chmatch(lu, c("Cropland", forest_land), nomatch = 0L) > 0L
  if (!any(keep)) {
    out <- tibble::new_tibble(
      list(
        province = .subset2(n_balance, "Province_name")[0L],
        year = .subset2(n_balance, "Year")[0L],
        label = character(0L),
        data = numeric(0L),
        align = character(0L)
      ),
      nrow = 0L
    )
    return(whep_carry_access(out, n_balance))
  }
  idx <- which(keep)
  lu_k <- lu[idx]
  nb_k <- as.character(.subset2(n_balance, "Name_biomass")[idx])
  ir_k <- as.character(.subset2(n_balance, "Irrig_cat")[idx])
  area_k <- as.numeric(.subset2(n_balance, "Area_ygpit_ha")[idx])
  tot_n <- as.numeric(.subset2(n_balance, "Prod_MgN")[idx]) +
    as.numeric(.subset2(n_balance, "UsedResidue_MgN")[idx]) +
    as.numeric(.subset2(n_balance, "GrazedWeeds_MgN")[idx])

  is_for <- data.table::chmatch(lu_k, forest_land, nomatch = 0L) > 0L
  is_crp <- !is.na(lu_k) & lu_k == "Cropland"
  is_irr <- is_crp & !is.na(ir_k) & ir_k == "Irrigated"
  is_rnf <- is_crp & !is.na(ir_k) & ir_k == "Rainfed"
  is_per <- data.table::chmatch(nb_k, permanent_biomass, nomatch = 0L) > 0L
  is_hor <- data.table::chmatch(nb_k, horticulture_biomass, nomatch = 0L) > 0L
  is_npe <- data.table::chmatch(nb_k, non_permanent_biomass, nomatch = 0L) > 0L

  val_names <- c(
    "FORha",
    "FORN",
    "PERiha",
    "PERrha",
    "HORiha",
    "HORrha",
    "HORiN",
    "HORrN",
    "NPEiha",
    "NPErha"
  )
  dt <- data.table::setDT(list(
    Province_name = .subset2(n_balance, "Province_name")[idx],
    Year = .subset2(n_balance, "Year")[idx],
    FORha = data.table::fifelse(is_for, area_k, NA_real_),
    FORN = data.table::fifelse(is_for, tot_n, NA_real_),
    PERiha = data.table::fifelse(is_per & is_irr, area_k, NA_real_),
    PERrha = data.table::fifelse(is_per & is_rnf, area_k, NA_real_),
    HORiha = data.table::fifelse(is_hor & is_irr, area_k, NA_real_),
    HORrha = data.table::fifelse(is_hor & is_rnf, area_k, NA_real_),
    HORiN = data.table::fifelse(is_hor & is_irr, tot_n, NA_real_),
    HORrN = data.table::fifelse(is_hor & is_rnf, tot_n, NA_real_),
    NPEiha = data.table::fifelse(is_npe & is_irr, area_k, NA_real_),
    NPErha = data.table::fifelse(is_npe & is_rnf, area_k, NA_real_)
  ))
  agg <- dt[,
    lapply(.SD, sum, na.rm = TRUE),
    by = c("Province_name", "Year"),
    .SDcols = val_names
  ]
  data.table::setorderv(agg, c("Province_name", "Year"), na.last = TRUE)

  val_cols <- list(
    agg[["FORha"]],
    agg[["FORha"]] / 1e6,
    agg[["FORN"]],
    agg[["PERiha"]],
    agg[["PERrha"]],
    agg[["PERiha"]] / 1e6,
    agg[["PERrha"]] / 1e6,
    agg[["HORiha"]],
    agg[["HORrha"]],
    agg[["HORiha"]] / 1e6,
    agg[["HORrha"]] / 1e6,
    agg[["HORiN"]],
    agg[["HORrN"]],
    agg[["NPEiha"]],
    agg[["NPErha"]],
    agg[["NPEiha"]] / 1e6,
    agg[["NPErha"]] / 1e6
  )
  labels <- c(
    "{FORha}",
    "{FORMha}",
    "{FORN}",
    "{PERiha}",
    "{PERrha}",
    "{PERiMha}",
    "{PERrMha}",
    "{HORiha}",
    "{HORrha}",
    "{HORiMha}",
    "{HORrMha}",
    "{HORiN}",
    "{HORrN}",
    "{NPEiha}",
    "{NPErha}",
    "{NPEiMha}",
    "{NPErMha}"
  )
  out <- .grafs_wide_to_long(
    agg[["Province_name"]],
    agg[["Year"]],
    val_cols,
    labels,
    "R"
  )
  whep_carry_access(out, n_balance)
}

.biomass_of_type <- function(crop_lookup, type) {
  crop_lookup |>
    dplyr::filter(crop_type == type) |>
    dplyr::pull(Name_biomass)
}

#' Create permanent/non-permanent crop N production dataset, from destiny data.
#'
#' @description
#' Computes `{PERiN}`, `{PERrN}`, `{NPEiN}`, and `{NPErN}` directly from
#' `prov_destiny_df` (the same destiny-tracking dataset used for
#' `{CRPLNDTOTN}` and the surplus calculations), rather than from the
#' separate `n_balance_ygpit_all` production dataset, for consistency between
#' the crop-type breakdown and the rest of the cropland figures.
#'
#' @param prov_destiny_df A tibble of N flows with columns `Origin`, `Item`,
#'   `Irrig_cat`, `Province_name`, `Year`, and `MgN`.
#' @param crop_lookup A tibble mapping `Name_biomass` to `crop_type`
#'   (`grafs_crop_categories`).
#'
#' @return
#' A tibble with columns `province`, `year`, `label`, `data`, and `align`.
#'
#' @noRd
.create_crop_type_n_df <- function(
  prov_destiny_df,
  crop_lookup,
  n_balance,
  processing_support = NULL,
  method_crop_allocation = c("pooled_equal", "processing_origin")
) {
  method_crop_allocation <- rlang::arg_match(method_crop_allocation)
  crop_lookup <- .complete_grafs_crop_types(crop_lookup)
  item_lookup <- whep_read_file("codes_coefs_items_full") |>
    dplyr::select(Item = item, Name_biomass)

  permanent_biomass <- .biomass_of_type(crop_lookup, "permanent")
  # Horticulture has no line of its own in the diagram (only 5 crop-type
  # categories are shown); its N is folded into non-permanent here since
  # horticulture crops are themselves annual/seasonal, so {CRPLNDTOTN} (which
  # is destiny-based and doesn't distinguish horticulture at all) still
  # reconciles exactly with the sum of the 5 displayed categories.
  non_permanent_biomass <- c(
    .biomass_of_type(crop_lookup, "non_permanent"),
    .biomass_of_type(crop_lookup, "horticulture")
  )

  # The explicit legacy method pools these residue items and allocates them
  # below via .compute_residue_shares() (borrowing n_balance's per-crop
  # residue shape). The default retains their individual source origins;
  # bran uses its processing parents, not field-residue shares.
  residue_items <- if (method_crop_allocation == "pooled_equal") {
    c("Straw", "Other crop residues", "Brans", "Firewood")
  } else {
    character()
  }

  # Legacy explicitly requested pooled parent-crop breakdown, from
  # get_processing_coefs()'s actual processed volumes -- this is the
  # historical alternative to a hand-maintained processed-item -> parent-
  # crop table. An item with one contributing crop gets share = 1, the same
  # result a static 1:1 mapping would give; a genuine multi-source item
  # (Beverages, Fermented: sugar beet 75%, grapes 18%, sugar cane, apples and
  # eight more) is split proportionally instead of guessed at or dropped. An
  # item get_processing_coefs() has no rows for at all (e.g. "Oilcrops,
  # Other") stays unclassified below -- there is no data to resolve it with
  # either way.
  processing_shares <- if (method_crop_allocation == "pooled_equal") {
    .processing_item_shares(item_lookup, residue_items)
  }

  cropland_raw <- prov_destiny_df |>
    # Destiny == "aquaculture" is excluded the same way {CRPLNDTOTN}
    # (.create_cropland_total_df()) excludes it: it has no arrow of its own
    # in the GRAFS diagram (#379), so it is left out of every GRAFS number
    # rather than only some -- it still exists as its own row in
    # .create_n_flow_df()'s output for anyone reading the underlying data.
    dplyr::filter(Origin == "Cropland", Destiny != "aquaculture") |>
    dplyr::left_join(item_lookup, by = "Item") |>
    dplyr::mutate(
      is_primary_crop = Name_biomass %in%
        c(permanent_biomass, non_permanent_biomass)
    )

  # A primary crop's own Name_biomass already resolves to a tracked crop
  # type, so it passes through unchanged.
  primary_rows <- cropland_raw |>
    dplyr::filter(is_primary_crop) |>
    dplyr::mutate(is_byproduct = FALSE) |>
    dplyr::select(-is_primary_crop)

  # Processed items fan out: one row per contributing parent crop, N
  # pre-multiplied by that crop's processing share, then routed through the
  # same byproduct/irrigation-split path below as a single-parent byproduct
  # would take. An item processing_shares has no data for (not a
  # ProcessedItem in get_processing_coefs(), or none of its parents resolve
  # to a Name_biomass) is dropped by the inner_join here exactly as it would
  # have been by never matching a crop-type category later -- same numeric
  # result either way, just earlier.
  targets <- cropland_raw |>
    dplyr::filter(
      !is_primary_crop,
      !Item %in% residue_items,
      !Irrig_cat %in% "Greenhouse"
    ) |>
    dplyr::select(-Name_biomass, -is_primary_crop)
  if (method_crop_allocation == "processing_origin") {
    processed_rows <- .allocate_processing_origin(
      targets,
      processing_support
    ) |>
      dplyr::mutate(is_byproduct = FALSE)
  } else {
    processed_rows <- targets |>
      dplyr::inner_join(processing_shares, by = "Item") |>
      dplyr::mutate(MgN = MgN * share, is_byproduct = TRUE) |>
      dplyr::select(-share)
  }

  if (method_crop_allocation == "processing_origin") {
    unclassified <- processed_rows |>
      dplyr::filter(
        MgN > 0,
        !Name_biomass %in% c(permanent_biomass, non_permanent_biomass) |
          !Irrig_cat %in% c("Rainfed", "Irrigated", "Greenhouse")
      )
    if (nrow(unclassified) > 0) {
      cli::cli_abort(
        "Processed crop origins lack a diagram category.",
        class = "whep_grafs_missing_support",
        unresolved = unclassified
      )
    }
  }
  cropland_flows_raw <- dplyr::bind_rows(primary_rows, processed_rows)

  # Straw, other crop residues, and brans have no single parent crop (their
  # `proc`/`comm_code` are NA in codes_coefs_items_full), so their N can't be
  # remapped directly (residue_items, defined above, is also excluded from
  # the processing-share remap for the same reason). n_balance_ygpit_all
  # already attributes residue N to its parent crop's own row (via
  # UsedResidue_MgN), so borrow its per province/year *shares* across crop
  # types to split this otherwise unresolvable total, while keeping the
  # total magnitude anchored to prov_destiny_df for consistency with
  # {CRPLNDTOTN}.

  # Exclude greenhouse-tagged residue rows: those are already captured by
  # .create_n_input_df()'s broader {GREHN} sum (any Item with
  # Irrig_cat == "Greenhouse"), so including them here would double-count
  # them once reallocated across PERiN/PERrN/NPEiN/NPErN below.
  residue_total <- if (length(residue_items) > 0L) {
    orig_pd <- .subset2(prov_destiny_df, "Origin")
    dest_pd <- .subset2(prov_destiny_df, "Destiny")
    item_pd <- as.character(.subset2(prov_destiny_df, "Item"))
    ir_pd <- as.character(.subset2(prov_destiny_df, "Irrig_cat"))
    res_keep <- !is.na(orig_pd) &
      orig_pd == "Cropland" &
      !is.na(dest_pd) &
      dest_pd != "aquaculture" &
      .grafs_in_set(item_pd, residue_items) &
      (is.na(ir_pd) | ir_pd != "Greenhouse")
    res_agg <- .grafs_sum_by(
      prov_destiny_df,
      c("Province_name", "Year"),
      "MgN",
      res_keep
    )
    tibble::new_tibble(
      list(
        Province_name = res_agg[["Province_name"]],
        Year = res_agg[["Year"]],
        residue_mgn = res_agg[["MgN"]]
      ),
      nrow = nrow(res_agg)
    )
  } else {
    tibble::new_tibble(
      list(
        Province_name = .subset2(prov_destiny_df, "Province_name")[0L],
        Year = .subset2(prov_destiny_df, "Year")[0L],
        residue_mgn = numeric(0L)
      ),
      nrow = 0L
    )
  }

  # Only build n_balance_full and share tables when byproducts or pooled
  # residues actually need them (processing_origin uses neither).
  has_byproducts <- any(cropland_flows_raw[["is_byproduct"]])
  has_residues <- nrow(residue_total) > 0L
  n_balance_full <- if (has_byproducts || has_residues) {
    # n_balance_ygpit_all only has provincial rows (confirmed: no "Spain" row
    # at all), so any share computed straight from it silently produces
    # nothing for the national totals. Synthesize a national row by summing
    # the provinces, so shares are available at both levels.
    .add_national_n_balance(n_balance)
  } else {
    NULL
  }

  # Byproduct rows carry Irrig_cat = NA (confirmed empirically -- they don't
  # inherit the parent crop's irrigation status), so they'd never match
  # Irrig_cat == "Irrigated"/"Rainfed" below even after the Name_biomass
  # remap above. Split each byproduct's N between Irrigated/Rainfed using
  # that specific parent crop's own production split from n_balance,
  # falling back to a 50/50 split where no matching n_balance data exists.
  if (has_byproducts) {
    irrigation_shares <- .compute_irrigation_shares(n_balance_full)
    byproduct_rows <- cropland_flows_raw |>
      dplyr::filter(is_byproduct) |>
      dplyr::select(-Irrig_cat) |>
      dplyr::cross_join(tibble::tibble(
        Irrig_cat = c("Irrigated", "Rainfed")
      )) |>
      .grafs_join_support(
        irrigation_shares,
        extra = c("Name_biomass", "Irrig_cat")
      ) |>
      dplyr::mutate(
        share = dplyr::coalesce(share, 0.5),
        MgN = MgN * share
      ) |>
      dplyr::select(-share)

    cropland_flows <- dplyr::bind_rows(
      cropland_flows_raw |> dplyr::filter(!is_byproduct),
      byproduct_rows
    )
  } else {
    cropland_flows <- cropland_flows_raw
  }

  # {GREHN} itself is computed separately in .create_n_input_df(); the
  # shares from .compute_residue_shares() already exclude greenhouse
  # entirely (not just from the output), so no further filtering is needed
  # here to avoid double-counting it.
  residue_alloc <- if (has_residues) {
    residue_shares <- .compute_residue_shares(n_balance_full, crop_lookup)
    .check_grafs_residue_support(residue_total, residue_shares)
    residue_total |>
      .grafs_join_support(residue_shares, relationship = "one-to-many") |>
      dplyr::mutate(data = dplyr::coalesce(residue_mgn, 0) * share) |>
      dplyr::select(Province_name, Year, var = crop_group, data)
  } else {
    tibble::new_tibble(
      list(
        Province_name = .subset2(prov_destiny_df, "Province_name")[0L],
        Year = .subset2(prov_destiny_df, "Year")[0L],
        var = character(0L),
        data = numeric(0L)
      ),
      nrow = 0L
    )
  }

  cf_nb <- as.character(.subset2(cropland_flows, "Name_biomass"))
  cf_ir <- as.character(.subset2(cropland_flows, "Irrig_cat"))
  is_per <- .grafs_in_set(cf_nb, permanent_biomass)
  is_npe <- .grafs_in_set(cf_nb, non_permanent_biomass)
  cf_var <- data.table::fcase(
    is_per & cf_ir == "Irrigated" ,
    "PERiN"                       ,
    is_per & cf_ir == "Rainfed"   ,
    "PERrN"                       ,
    is_npe & cf_ir == "Irrigated" ,
    "NPEiN"                       ,
    is_npe & cf_ir == "Rainfed"   ,
    "NPErN"                       ,
    default = NA_character_
  )
  cf_ok <- !is.na(cf_var)
  cf_sum <- if (any(cf_ok)) {
    cf_idx <- which(cf_ok)
    cf_dt <- data.table::setDT(list(
      Province_name = .subset2(cropland_flows, "Province_name")[cf_idx],
      Year = .subset2(cropland_flows, "Year")[cf_idx],
      var = cf_var[cf_idx],
      data = as.numeric(.subset2(cropland_flows, "MgN")[cf_idx])
    ))
    cf_dt[,
      lapply(.SD, sum, na.rm = TRUE),
      by = c("Province_name", "Year", "var"),
      .SDcols = "data"
    ]
  } else {
    data.table::setDT(list(
      Province_name = .subset2(cropland_flows, "Province_name")[0L],
      Year = .subset2(cropland_flows, "Year")[0L],
      var = character(0L),
      data = numeric(0L)
    ))
  }

  # Only processed greenhouse outputs are added here; primary greenhouse
  # flows already enter GREHN in .create_n_input_df().
  pr_ir <- as.character(.subset2(processed_rows, "Irrig_cat"))
  gh_ok <- !is.na(pr_ir) & pr_ir == "Greenhouse"
  gh_sum <- if (any(gh_ok)) {
    gh_idx <- which(gh_ok)
    gh_dt <- data.table::setDT(list(
      Province_name = .subset2(processed_rows, "Province_name")[gh_idx],
      Year = .subset2(processed_rows, "Year")[gh_idx],
      data = as.numeric(.subset2(processed_rows, "MgN")[gh_idx])
    ))
    gh_agg <- gh_dt[,
      lapply(.SD, sum),
      by = c("Province_name", "Year"),
      .SDcols = "data"
    ]
    data.table::set(gh_agg, j = "var", value = rep.int("GREHN", nrow(gh_agg)))
    gh_agg
  } else {
    data.table::setDT(list(
      Province_name = .subset2(processed_rows, "Province_name")[0L],
      Year = .subset2(processed_rows, "Year")[0L],
      var = character(0L),
      data = numeric(0L)
    ))
  }

  all_dt <- data.table::rbindlist(
    list(cf_sum, gh_sum, residue_alloc),
    use.names = TRUE
  )
  if (nrow(all_dt) > 0L) {
    res_dt <- all_dt[,
      lapply(.SD, sum, na.rm = TRUE),
      by = c("Province_name", "Year", "var"),
      .SDcols = "data"
    ]
    data.table::setorderv(
      res_dt,
      c("Province_name", "Year", "var"),
      na.last = TRUE
    )
    result <- tibble::new_tibble(as.list(res_dt), nrow = nrow(res_dt))
  } else {
    result <- tibble::new_tibble(
      list(
        Province_name = .subset2(prov_destiny_df, "Province_name")[0L],
        Year = .subset2(prov_destiny_df, "Year")[0L],
        var = character(0L),
        data = numeric(0L)
      ),
      nrow = 0L
    )
  }

  if (method_crop_allocation == "processing_origin") {
    .check_crop_type_coverage(
      cropland_raw |> dplyr::filter(!Irrig_cat %in% "Greenhouse"),
      result
    )
  }
  n_r <- nrow(result)
  out <- tibble::new_tibble(
    list(
      province = .subset2(result, "Province_name"),
      year = .subset2(result, "Year"),
      label = paste0("{", .subset2(result, "var"), "}"),
      data = .subset2(result, "data"),
      align = rep.int("R", n_r)
    ),
    nrow = n_r
  )
  whep_carry_access(out, prov_destiny_df, n_balance)
}

#' Add a synthesized national ("Spain") row to n_balance_ygpit_all.
#'
#' @description
#' n_balance_ygpit_all only has provincial rows (no national aggregate), so
#' any per-province/year share computed directly from it silently produces
#' nothing at the "Spain" level. This sums the provinces per
#' (Year, LandUse, Name_biomass, Irrig_cat) to synthesize a matching
#' national row.
#'
#' @param n_balance A tibble of the provincial N balance.
#'
#' @return
#' `n_balance` with an added set of `Province_name == "Spain"` rows.
#'
#' @noRd
.add_national_n_balance <- function(n_balance) {
  if (nrow(n_balance) == 0L) {
    return(n_balance)
  }
  dt <- data.table::setDT(list(
    Year = .subset2(n_balance, "Year"),
    LandUse = .subset2(n_balance, "LandUse"),
    Name_biomass = .subset2(n_balance, "Name_biomass"),
    Irrig_cat = .subset2(n_balance, "Irrig_cat"),
    Prod_MgN = as.numeric(.subset2(n_balance, "Prod_MgN")),
    UsedResidue_MgN = as.numeric(.subset2(n_balance, "UsedResidue_MgN")),
    GrazedWeeds_MgN = as.numeric(.subset2(n_balance, "GrazedWeeds_MgN"))
  ))
  by_cols <- c("Year", "LandUse", "Name_biomass", "Irrig_cat")
  val_cols <- c("Prod_MgN", "UsedResidue_MgN", "GrazedWeeds_MgN")
  nat <- dt[, lapply(.SD, sum, na.rm = TRUE), by = by_cols, .SDcols = val_cols]
  data.table::setorderv(nat, by_cols, na.last = TRUE)
  data.table::set(nat, j = "Province_name", value = rep.int("Spain", nrow(nat)))
  nat_tbl <- tibble::new_tibble(as.list(nat), nrow = nrow(nat))
  out <- dplyr::bind_rows(n_balance, nat_tbl)
  whep_carry_access(out, n_balance)
}

#' Compute each processed item's real parent-crop shares, from processing
#' coefficients.
#'
#' @description
#' Data-driven replacement for a hand-maintained processed-item -> parent-
#' crop table: `get_processing_coefs()` already records, per year, how much
#' of each primary item Spain actually processed into each output item
#' (`value_to_process`). Summed across the full span and normalized per
#' output item, this gives every processed item's real long-run mix of
#' contributing crops -- an item with one contributing crop gets `share = 1`
#' (the same result a static 1:1 mapping would give); a genuine multi-source
#' item (`"Beverages, Fermented"`: sugar beet, grapes, sugar cane, apples and
#' eight more) is split proportionally across all of them instead of being
#' guessed at or dropped.
#'
#' @param item_lookup A tibble with columns `Item` and `Name_biomass`
#'   (`codes_coefs_items_full`).
#' @param exclude_items Character vector of output item names to drop before
#'   computing shares (the residue items `.create_crop_type_n_df()` allocates
#'   separately via `.compute_residue_shares()` instead, to avoid
#'   double-counting them).
#'
#' @return
#' A tibble with columns `Item` (the processed/output item), `Name_biomass`
#' (the contributing parent crop's biomass name) and `share` (that parent's
#' fraction of the item's total processed volume, summing to 1 per `Item`).
#'
#' @noRd
.processing_item_shares <- function(item_lookup, exclude_items) {
  get_processing_coefs(years = 1961:2023) |>
    .ensure_polity_key() |>
    dplyr::filter(.data$polity_code == .spain_polity_code) |>
    add_item_cbs_name(
      code_column = "item_cbs_code_to_process",
      name_column = "Item"
    ) |>
    add_item_cbs_name(
      code_column = "item_cbs_code_processed",
      name_column = "ProcessedItem"
    ) |>
    dplyr::filter(!(ProcessedItem %in% exclude_items)) |>
    dplyr::summarise(
      total_value = sum(value_to_process, na.rm = TRUE),
      .by = c(ProcessedItem, Item)
    ) |>
    dplyr::left_join(item_lookup, by = "Item") |>
    # A parent item with no Name_biomass of its own can't contribute to any
    # crop-type category; drop it before renormalizing so the remaining
    # parents' shares still sum to 1 rather than falling short.
    dplyr::filter(!is.na(Name_biomass)) |>
    dplyr::mutate(
      share = total_value / sum(total_value),
      .by = ProcessedItem
    ) |>
    dplyr::select(Item = ProcessedItem, Name_biomass, share)
}

#' Compute per province/year/crop production shares between irrigation
#' statuses, from n_balance.
#'
#' @description
#' Used to split a byproduct's N (which carries `Irrig_cat = NA` -- it
#' doesn't inherit the parent crop's irrigation status) between Irrigated
#' and Rainfed, using that specific parent crop's own production split.
#'
#' @param n_balance_full A tibble of the provincial N balance, including the
#'   synthesized national row from `.add_national_n_balance()`.
#'
#' @return
#' A tibble with columns `Province_name`, `Year`, `Name_biomass`,
#' `Irrig_cat`, and `share`.
#'
#' @noRd
.compute_irrigation_shares <- function(n_balance_full) {
  lu <- as.character(.subset2(n_balance_full, "LandUse"))
  ir <- as.character(.subset2(n_balance_full, "Irrig_cat"))
  keep <- !is.na(lu) &
    lu == "Cropland" &
    !is.na(ir) &
    (ir == "Irrigated" | ir == "Rainfed")
  if (!any(keep)) {
    out <- tibble::new_tibble(
      list(
        Province_name = .subset2(n_balance_full, "Province_name")[0L],
        Year = .subset2(n_balance_full, "Year")[0L],
        Name_biomass = .subset2(n_balance_full, "Name_biomass")[0L],
        Irrig_cat = character(0L),
        share = numeric(0L)
      ),
      nrow = 0L
    )
    return(whep_carry_access(out, n_balance_full))
  }
  idx <- which(keep)
  is_irr <- ir[idx] == "Irrigated"
  prod <- as.numeric(.subset2(n_balance_full, "Prod_MgN")[idx])
  dt <- data.table::setDT(list(
    Province_name = .subset2(n_balance_full, "Province_name")[idx],
    Year = .subset2(n_balance_full, "Year")[idx],
    Name_biomass = .subset2(n_balance_full, "Name_biomass")[idx],
    prod_irr = data.table::fifelse(is_irr, prod, NA_real_),
    prod_rnf = data.table::fifelse(is_irr, NA_real_, prod)
  ))
  by_cols <- c("Province_name", "Year", "Name_biomass")
  agg <- dt[,
    lapply(.SD, sum, na.rm = TRUE),
    by = by_cols,
    .SDcols = c("prod_irr", "prod_rnf")
  ]
  data.table::setorderv(agg, by_cols, na.last = TRUE)
  n_g <- nrow(agg)
  p_i <- agg[["prod_irr"]]
  p_r <- agg[["prod_rnf"]]
  tot <- p_i + p_r
  sh_i <- ifelse(tot > 0, p_i / tot, 0.5)
  sh_r <- ifelse(tot > 0, p_r / tot, 0.5)
  sh <- numeric(2L * n_g)
  sh[seq.int(1L, 2L * n_g, by = 2L)] <- sh_i
  sh[seq.int(2L, 2L * n_g, by = 2L)] <- sh_r
  out <- tibble::new_tibble(
    list(
      Province_name = rep(agg[["Province_name"]], each = 2L),
      Year = rep(agg[["Year"]], each = 2L),
      Name_biomass = rep(agg[["Name_biomass"]], each = 2L),
      Irrig_cat = rep.int(c("Irrigated", "Rainfed"), n_g),
      share = sh
    ),
    nrow = 2L * n_g
  )
  whep_carry_access(out, n_balance_full)
}

#' Compute per province/year crop-type shares of residue N from n_balance.
#'
#' @description
#' Used to split destiny-dataset residue items with no single parent crop
#' (Straw, Other crop residues, Brans, Firewood) proportionally across the
#' four tracked crop-type/irrigation categories (permanent/non_permanent x
#' irrigated/rainfed), borrowing n_balance's per-crop `UsedResidue_MgN`
#' shape without importing its absolute values. Greenhouse rows are
#' excluded entirely (not just from the output, but from the denominator
#' used to normalize shares) since the destiny-side total this gets applied
#' to is itself already greenhouse-free (see `.create_crop_type_n_df()`) --
#' including greenhouse in the denominator here would make these four
#' shares sum to less than 1, silently discarding whatever fraction would
#' have gone to greenhouse.
#'
#' @param n_balance A tibble of the provincial N balance.
#' @param crop_lookup A tibble mapping `Name_biomass` to `crop_type`
#'   (`grafs_crop_categories`).
#'
#' @return
#' A tibble with columns `Province_name`, `Year`, `crop_group`, and `share`.
#'
#' @noRd
.compute_residue_shares <- function(n_balance, crop_lookup) {
  permanent_biomass <- .biomass_of_type(crop_lookup, "permanent")
  # Horticulture folded into non-permanent -- see .create_crop_type_n_df().
  non_permanent_biomass <- c(
    .biomass_of_type(crop_lookup, "non_permanent"),
    .biomass_of_type(crop_lookup, "horticulture")
  )

  lu <- as.character(.subset2(n_balance, "LandUse"))
  ir <- as.character(.subset2(n_balance, "Irrig_cat"))
  nb <- as.character(.subset2(n_balance, "Name_biomass"))
  is_crp <- !is.na(lu) & lu == "Cropland"
  is_per <- is_crp & .grafs_in_set(nb, permanent_biomass)
  is_npe <- is_crp & .grafs_in_set(nb, non_permanent_biomass)
  cg <- data.table::fcase(
    is_per & ir == "Irrigated" ,
    "PERiN"                    ,
    is_per & ir == "Rainfed"   ,
    "PERrN"                    ,
    is_npe & ir == "Irrigated" ,
    "NPEiN"                    ,
    is_npe & ir == "Rainfed"   ,
    "NPErN"                    ,
    default = NA_character_
  )
  keep <- !is.na(cg)
  if (!any(keep)) {
    out <- tibble::new_tibble(
      list(
        Province_name = .subset2(n_balance, "Province_name")[0L],
        Year = .subset2(n_balance, "Year")[0L],
        crop_group = character(0L),
        share = numeric(0L)
      ),
      nrow = 0L
    )
    return(whep_carry_access(out, n_balance, crop_lookup))
  }
  idx <- which(keep)
  dt <- data.table::setDT(list(
    Province_name = .subset2(n_balance, "Province_name")[idx],
    Year = .subset2(n_balance, "Year")[idx],
    crop_group = cg[idx],
    residue = as.numeric(.subset2(n_balance, "UsedResidue_MgN")[idx])
  ))
  agg <- dt[,
    lapply(.SD, sum, na.rm = TRUE),
    by = c("Province_name", "Year", "crop_group"),
    .SDcols = "residue"
  ]
  data.table::setorderv(
    agg,
    c("Province_name", "Year", "crop_group"),
    na.last = TRUE
  )
  tot_dt <- agg[,
    lapply(.SD, sum),
    by = c("Province_name", "Year"),
    .SDcols = "residue"
  ]
  t_idx <- vctrs::vec_match(
    tibble::new_tibble(
      list(Province_name = agg[["Province_name"]], Year = agg[["Year"]]),
      nrow = nrow(agg)
    ),
    tibble::new_tibble(
      list(Province_name = tot_dt[["Province_name"]], Year = tot_dt[["Year"]]),
      nrow = nrow(tot_dt)
    )
  )
  tot <- tot_dt[["residue"]][t_idx]
  res_v <- agg[["residue"]]
  out <- tibble::new_tibble(
    list(
      Province_name = agg[["Province_name"]],
      Year = agg[["Year"]],
      crop_group = agg[["crop_group"]],
      share = ifelse(tot > 0, res_v / tot, 0)
    ),
    nrow = nrow(agg)
  )
  whep_carry_access(out, n_balance, crop_lookup)
}

.is_crop <- function(land_use, biomass, biomass_set, irrig_cat, irrig) {
  land_use == "Cropland" & biomass %in% biomass_set & irrig_cat == irrig
}

.sum_land_area <- function(area, mask) {
  sum(area[mask], na.rm = TRUE)
}

.sum_land_n <- function(prod_n, residue_n, grazed_n, mask) {
  sum((prod_n + residue_n + grazed_n)[mask], na.rm = TRUE)
}

#' Create greenhouse, grassland, and N soil input dataset.
#'
#' @description
#' Generates a dataset for greenhouse, grassland, total km2, and cultivated
#' area, combined with the crops/forest dataset.
#'
#' @param n_balance A tibble of the provincial N balance.
#' @param prov_destiny_df A tibble of N flows with columns `Origin`,
#'   `Irrig_cat`, `Province_name`, `Year`, and `MgN`.
#'
#' @return
#' A tibble with columns `province`, `year`, `label`, `data`, and `align`.
#'
#' @noRd
.create_n_input_df <- function(n_balance, prov_destiny_df) {
  grass_land <- c(
    "Dehesa",
    "Forest_high",
    "Forest_low",
    "Other",
    "Pasture_Shrubland"
  )

  if (nrow(n_balance) > 0L) {
    ir <- as.character(.subset2(n_balance, "Irrig_cat"))
    lu <- as.character(.subset2(n_balance, "LandUse"))
    ar <- as.numeric(.subset2(n_balance, "Area_ygpit_ha"))
    val_cols <- c("greh", "grass", "cult", "tot")
    dt_a <- data.table::setDT(list(
      Province_name = .subset2(n_balance, "Province_name"),
      Year = .subset2(n_balance, "Year"),
      greh = data.table::fifelse(!is.na(ir) & ir == "Greenhouse", ar, NA_real_),
      grass = data.table::fifelse(.grafs_in_set(lu, grass_land), ar, NA_real_),
      cult = data.table::fifelse(!is.na(lu) & lu == "Cropland", ar, NA_real_),
      tot = ar
    ))
    agg_a <- dt_a[,
      lapply(.SD, sum, na.rm = TRUE),
      by = c("Province_name", "Year"),
      .SDcols = val_cols
    ]
    data.table::setorderv(agg_a, c("Province_name", "Year"), na.last = TRUE)
    df_area <- .grafs_wide_to_long(
      agg_a[["Province_name"]],
      agg_a[["Year"]],
      list(
        agg_a[["greh"]],
        agg_a[["greh"]] / 1e6,
        agg_a[["grass"]],
        agg_a[["grass"]] / 1e6,
        agg_a[["cult"]],
        agg_a[["tot"]] / 100
      ),
      c(
        "{GREHha}",
        "{GREHMha}",
        "{HAGRASS}",
        "{GRASSMha}",
        "{HACULT}",
        "{KM2_PROVINCE}"
      ),
      "L"
    )
  } else {
    df_area <- tibble::new_tibble(
      list(
        province = .subset2(n_balance, "Province_name")[0L],
        year = .subset2(n_balance, "Year")[0L],
        label = character(0L),
        data = numeric(0L),
        align = character(0L)
      ),
      nrow = 0L
    )
  }

  orig <- .subset2(prov_destiny_df, "Origin")
  ir_pd <- .subset2(prov_destiny_df, "Irrig_cat")
  dest <- .subset2(prov_destiny_df, "Destiny")
  gh_keep <- !is.na(orig) &
    orig == "Cropland" &
    !is.na(ir_pd) &
    ir_pd == "Greenhouse" &
    !is.na(dest) &
    dest != "aquaculture"
  agg_g <- .grafs_sum_by(
    prov_destiny_df,
    c("Province_name", "Year"),
    "MgN",
    gh_keep
  )
  n_g <- nrow(agg_g)
  df_grehn <- tibble::new_tibble(
    list(
      province = agg_g[["Province_name"]],
      year = agg_g[["Year"]],
      label = rep.int("{GREHN}", n_g),
      data = agg_g[["MgN"]],
      align = rep.int("L", n_g)
    ),
    nrow = n_g
  )

  out <- dplyr::bind_rows(df_area, df_grehn)
  whep_carry_access(out, n_balance, prov_destiny_df)
}

#' Create land nitrogen surplus dataset (cropland and semi-natural systems).
#'
#' @description
#' Calculates the nitrogen surplus for cropland and semi-natural agroecosystems
#' (grassland) by province and year, as the difference between total N inputs
#' (synthetic fertilizers, biological fixation, atmospheric deposition, and
#' livestock manure) and outputs (flows to population, livestock, exports, and
#' other uses).
#'
#' @param prov_destiny_df A tibble of N flows with columns `Origin`, `Destiny`,
#'   `Province_name`, `Year`, and `MgN`.
#'
#' @return
#' A tibble with columns `province`, `year`, `label` (`{CROP_SURPLUS}` or
#' `{GRASS_SURPLUS}`), `data` (surplus in MgN), and `align`.
#'
#' @noRd
.create_land_surplus_df <- function(prov_destiny_df) {
  orig <- as.character(.subset2(prov_destiny_df, "Origin"))
  dest <- as.character(.subset2(prov_destiny_df, "Destiny"))
  prov <- .subset2(prov_destiny_df, "Province_name")
  yr <- .subset2(prov_destiny_df, "Year")
  mgn <- as.numeric(.subset2(prov_destiny_df, "MgN"))

  in_orig <- c("Synthetic", "Fixation", "Deposition", "Livestock")
  land_sys <- c("Cropland", "semi_natural_agroecosystems")
  in_keep <- .grafs_in_set(orig, in_orig) & .grafs_in_set(dest, land_sys)

  # population_food_inedible is the remainder .split_food_inedible_loss()
  # (n_prov_destiny.R) split out of population_food -- it left the field
  # exactly like the edible fraction did, so it belongs in the same output
  # total or the surplus would overstate what is still in the system.
  #
  # aquaculture is a known, tracked destiny too (#379) -- unlike
  # processing_losses below, we know exactly where this N went, so it
  # belongs here even though it has no arrow of its own in the GRAFS
  # diagram (it is deliberately excluded from {CRPLNDTOTN} instead,
  # .create_cropland_total_df(), since that total is meant to reconcile
  # with the diagram's drawn arrows).
  #
  # processing_losses is deliberately NOT in this list: per
  # .compute_processing_losses() (n_prov_destiny.R), that destiny is meant
  # to fall into surplus rather than count as a tracked output, pending
  # explicit by-product items -- it gets a display arrow ({CRP_PROCLOSS})
  # for visibility, but this residual still counts it as unaccounted-for.
  output_destinies <- c(
    "population_food",
    "population_food_inedible",
    "population_other_uses",
    "livestock_rum",
    "livestock_mono",
    "aquaculture",
    "export"
  )
  out_keep <- .grafs_in_set(orig, land_sys) &
    .grafs_in_set(dest, output_destinies)

  by_cols <- c("Province_name", "Year", "system")
  in_dt <- if (any(in_keep)) {
    ii <- which(in_keep)
    dt <- data.table::setDT(list(
      Province_name = prov[ii],
      Year = yr[ii],
      system = ifelse(dest[ii] == "Cropland", "crop", "grass"),
      input = mgn[ii]
    ))
    dt[, lapply(.SD, sum, na.rm = TRUE), by = by_cols, .SDcols = "input"]
  } else {
    data.table::setDT(list(
      Province_name = prov[0L],
      Year = yr[0L],
      system = character(0L),
      input = numeric(0L)
    ))
  }

  out_dt <- if (any(out_keep)) {
    oi <- which(out_keep)
    dt <- data.table::setDT(list(
      Province_name = prov[oi],
      Year = yr[oi],
      system = ifelse(orig[oi] == "Cropland", "crop", "grass"),
      output = mgn[oi]
    ))
    dt[, lapply(.SD, sum, na.rm = TRUE), by = by_cols, .SDcols = "output"]
  } else {
    data.table::setDT(list(
      Province_name = prov[0L],
      Year = yr[0L],
      system = character(0L),
      output = numeric(0L)
    ))
  }

  data.table::setorderv(in_dt, by_cols, na.last = TRUE)
  data.table::setorderv(out_dt, by_cols, na.last = TRUE)
  merged <- merge(in_dt, out_dt, by = by_cols, all = TRUE, sort = FALSE)
  inp_v <- merged[["input"]]
  out_v <- merged[["output"]]
  if (anyNA(inp_v)) {
    inp_v[is.na(inp_v)] <- 0
  }
  if (anyNA(out_v)) {
    out_v[is.na(out_v)] <- 0
  }
  n_r <- nrow(merged)
  res <- tibble::new_tibble(
    list(
      province = merged[["Province_name"]],
      year = merged[["Year"]],
      label = ifelse(
        merged[["system"]] == "crop",
        "{CROP_SURPLUS}",
        "{GRASS_SURPLUS}"
      ),
      data = inp_v - out_v,
      align = rep.int("R", n_r)
    ),
    nrow = n_r
  )
  whep_carry_access(res, prov_destiny_df)
}

#' Create nitrogen flow dataset by province.
#'
#' @description
#' Generates nitrogen flow data (MgN) by province and year, representing
#' exchanges between cropland, livestock, grassland, population, and exports.
#'
#' @param prov_destiny_df A tibble of production and destiny N flows.
#'
#' @return
#' A tibble with columns `province`, `year`, `label`, `data`, and `align`.
#'
#' @noRd
.create_n_flow_df <- function(prov_destiny_df = NULL) {
  if (is.null(prov_destiny_df)) {
    prov_destiny_df <- .combine_prov_nat_destiny()
  }

  flow_labels <- c(
    "{CROP_EXPORT}",
    "{CROPS_TO_POP}",
    "{CROPS_TO_LIVESTOCK}",
    "{CROPS_TO_AQUACULTURE}",
    "{LIVESTOCK_TO_HUMAN}",
    "{GRASS_TO_LIVESTOCK}",
    "{GRASS_TO_AQUACULTURE}"
  )

  orig <- as.character(.subset2(prov_destiny_df, "Origin"))
  dest <- as.character(.subset2(prov_destiny_df, "Destiny"))
  is_pop <- !is.na(dest) &
    (dest == "population_food" | dest == "population_other_uses")
  is_lv <- !is.na(dest) &
    (dest == "livestock_rum" | dest == "livestock_mono")
  is_crp <- !is.na(orig) & orig == "Cropland"
  is_sna <- !is.na(orig) & orig == "semi_natural_agroecosystems"

  lbl <- data.table::fcase(
    is_crp & dest == "export"      ,
    "{CROP_EXPORT}"                ,
    is_crp & is_pop                ,
    "{CROPS_TO_POP}"               ,
    is_crp & is_lv                 ,
    "{CROPS_TO_LIVESTOCK}"         ,
    # Not drawn as its own box in the GRAFS diagram (#379: aquaculture is
    # sea-based, not land, and the flow is small) -- but it still needs
    # its own label so {CRPLNDTOTN} (.create_cropland_total_df()) counts
    # it in cropland's throughput total instead of silently dropping it.
    is_crp & dest == "aquaculture" ,
    "{CROPS_TO_AQUACULTURE}"       ,
    orig == "Livestock" & is_pop   ,
    "{LIVESTOCK_TO_HUMAN}"         ,
    is_sna & is_lv                 ,
    "{GRASS_TO_LIVESTOCK}"         ,
    is_sna & dest == "aquaculture" ,
    "{GRASS_TO_AQUACULTURE}"       ,
    default = NA_character_
  )

  keep <- !is.na(lbl)
  if (any(keep)) {
    idx <- which(keep)
    dt <- data.table::setDT(list(
      province = .subset2(prov_destiny_df, "Province_name")[idx],
      year = .subset2(prov_destiny_df, "Year")[idx],
      label = lbl[idx],
      data = as.numeric(.subset2(prov_destiny_df, "MgN")[idx])
    ))
    agg <- dt[,
      lapply(.SD, sum, na.rm = TRUE),
      by = c("province", "year", "label"),
      .SDcols = "data"
    ]
    data.table::set(agg, j = "align", value = rep.int("L", nrow(agg)))
  } else {
    agg <- data.table::setDT(list(
      province = .subset2(prov_destiny_df, "Province_name")[0L],
      year = .subset2(prov_destiny_df, "Year")[0L],
      label = character(0L),
      data = numeric(0L),
      align = character(0L)
    ))
  }

  out <- .grafs_complete_grid(
    agg,
    provs = unique(.subset2(prov_destiny_df, "Province_name")),
    yrs = unique(.subset2(prov_destiny_df, "Year")),
    lbls = flow_labels,
    fill_data = 0,
    fill_align = "L"
  )
  whep_carry_access(out, prov_destiny_df)
}

#' Create livestock production dataset.
#'
#' @description
#' Generates nitrogen production from livestock destined for population (food or
#' other uses) by province and year, distinguishing edible and non-edible
#' products.
#'
#' @param prov_destiny_df A tibble of production and destiny N flows.
#'
#' @return
#' A tibble with columns `province`, `year`, `label`, `data`, and `align`.
#'
#' @noRd
.create_livestock_df <- function(prov_destiny_df) {
  orig <- .subset2(prov_destiny_df, "Origin")
  dest <- .subset2(prov_destiny_df, "Destiny")
  keep <- !is.na(orig) &
    orig == "Livestock" &
    !is.na(dest) &
    (dest == "population_food" | dest == "population_other_uses")
  if (!any(keep)) {
    out <- tibble::new_tibble(
      list(
        province = .subset2(prov_destiny_df, "Province_name")[0L],
        year = .subset2(prov_destiny_df, "Year")[0L],
        label = character(0L),
        data = numeric(0L),
        align = character(0L)
      ),
      nrow = 0L
    )
    return(whep_carry_access(out, prov_destiny_df))
  }
  idx <- which(keep)
  non_ed <- c("Hides and skins", "Wool (Clean Eq.)", "Silk")
  grp_it <- ifelse(
    .grafs_in_set(as.character(.subset2(prov_destiny_df, "Item")[idx]), non_ed),
    "non_edible",
    "edible"
  )
  dt <- data.table::setDT(list(
    Province_name = .subset2(prov_destiny_df, "Province_name")[idx],
    Year = .subset2(prov_destiny_df, "Year")[idx],
    group_item = grp_it,
    MgN = as.numeric(.subset2(prov_destiny_df, "MgN")[idx])
  ))
  agg <- dt[,
    lapply(.SD, sum, na.rm = TRUE),
    by = c("Province_name", "Year", "group_item"),
    .SDcols = "MgN"
  ]
  data.table::setorderv(
    agg,
    c("Province_name", "Year", "group_item"),
    na.last = TRUE
  )
  n_r <- nrow(agg)
  out <- tibble::new_tibble(
    list(
      province = agg[["Province_name"]],
      year = agg[["Year"]],
      label = ifelse(
        agg[["group_item"]] == "non_edible",
        "{LVSTCK_NOEDIBLE}",
        "{LV_EDBL}"
      ),
      data = agg[["MgN"]],
      align = rep.int("L", n_r)
    ),
    nrow = n_r
  )
  whep_carry_access(out, prov_destiny_df)
}

#' Create milk production dataset.
#'
#' @description
#' Generates nitrogen data for milk and dairy products consumed by population.
#'
#' @param prov_destiny_df A tibble of production and destiny N flows.
#'
#' @return
#' A tibble with columns `province`, `year`, `label`, `data`, and `align`.
#'
#' @noRd
.create_milk_df <- function(prov_destiny_df) {
  orig <- .subset2(prov_destiny_df, "Origin")
  dest <- .subset2(prov_destiny_df, "Destiny")
  item <- as.character(.subset2(prov_destiny_df, "Item"))
  dairy <- c(
    "Milk - Excluding Butter",
    "Milk, lactation",
    "Whey",
    "Butter, Ghee"
  )
  keep <- !is.na(orig) &
    orig == "Livestock" &
    !is.na(dest) &
    dest == "population_food" &
    .grafs_in_set(item, dairy)
  agg <- .grafs_sum_by(prov_destiny_df, c("Province_name", "Year"), "MgN", keep)
  n_r <- nrow(agg)
  out <- tibble::new_tibble(
    list(
      province = agg[["Province_name"]],
      year = agg[["Year"]],
      label = rep.int("{LVST_MILK}", n_r),
      data = agg[["MgN"]],
      align = rep.int("L", n_r)
    ),
    nrow = n_r
  )
  whep_carry_access(out, prov_destiny_df)
}

#' Create livestock export dataset.
#'
#' @description
#' Generates nitrogen flows associated with exported livestock products.
#'
#' @param prov_destiny_df A tibble of production and destiny N flows.
#'
#' @return
#' A tibble with columns `province`, `year`, `label`, `data`, and `align`.
#'
#' @noRd
.create_livestock_export_df <- function(prov_destiny_df) {
  orig <- .subset2(prov_destiny_df, "Origin")
  dest <- .subset2(prov_destiny_df, "Destiny")
  keep <- !is.na(dest) & dest == "export" & !is.na(orig) & orig == "Livestock"
  agg <- .grafs_sum_by(prov_destiny_df, c("Province_name", "Year"), "MgN", keep)
  n_r <- nrow(agg)
  out <- tibble::new_tibble(
    list(
      province = agg[["Province_name"]],
      year = agg[["Year"]],
      label = rep.int("{LIVESTOCK_EXPORTED}", n_r),
      data = agg[["MgN"]],
      align = rep.int("L", n_r)
    ),
    nrow = n_r
  )
  whep_carry_access(out, prov_destiny_df)
}

#' Create livestock non-edible fraction dataset.
#'
#' @description
#' Nitrogen in the inedible remainder `.split_food_inedible_loss()`
#' (n_prov_destiny.R) split out of `population_food` for livestock-origin
#' items (bones, offal and similar -- not `.create_livestock_df()`'s
#' `{LVSTCK_NOEDIBLE}`, which is non-edible animal *products* like hides and
#' wool). Drawn as its own arrow leaving Livestock directly, mirroring
#' Alfredo Rodriguez et al.'s "Non-edible" arrow, rather than routed through
#' `{LIVESTOCK_TO_HUMAN}` or hidden in a residual: the whole point of the
#' edible/inedible split is that this fraction never reaches the population,
#' so it should not appear to arrive there before leaving again.
#'
#' @param prov_destiny_df A tibble of production and destiny N flows.
#'
#' @return
#' A tibble with columns `province`, `year`, `label`, `data`, and `align`.
#'
#' @noRd
.create_livestock_inedible_df <- function(prov_destiny_df) {
  orig <- .subset2(prov_destiny_df, "Origin")
  dest <- .subset2(prov_destiny_df, "Destiny")
  keep <- !is.na(orig) &
    orig == "Livestock" &
    !is.na(dest) &
    dest == "population_food_inedible"
  agg <- .grafs_sum_by(prov_destiny_df, c("Province_name", "Year"), "MgN", keep)
  n_r <- nrow(agg)
  out <- tibble::new_tibble(
    list(
      province = agg[["Province_name"]],
      year = agg[["Year"]],
      label = rep.int("{LVSTCK_INEDIBLE}", n_r),
      data = agg[["MgN"]],
      align = rep.int("L", n_r)
    ),
    nrow = n_r
  )
  whep_carry_access(out, prov_destiny_df)
}

#' Create feed-from-cropland dataset.
#'
#' @description
#' Creates nitrogen data representing feed transfers from cropland to ruminant
#' and monogastric livestock.
#'
#' @param prov_destiny_df A tibble of production and destiny N flows.
#'
#' @return
#' A tibble with columns `province`, `year`, `label`, `data`, and `align`.
#'
#' @noRd
.create_feed_df <- function(prov_destiny_df) {
  orig <- .subset2(prov_destiny_df, "Origin")
  dest <- .subset2(prov_destiny_df, "Destiny")
  keep <- !is.na(orig) &
    orig == "Cropland" &
    !is.na(dest) &
    (dest == "livestock_rum" | dest == "livestock_mono")
  agg <- .grafs_sum_by(
    prov_destiny_df,
    c("Province_name", "Year", "Destiny"),
    "MgN",
    keep
  )
  n_r <- nrow(agg)
  out <- tibble::new_tibble(
    list(
      province = agg[["Province_name"]],
      year = agg[["Year"]],
      label = ifelse(
        agg[["Destiny"]] == "livestock_rum",
        "{RCRTOLVSTCK_R}",
        "{MCRTOLVSTCK_M}"
      ),
      data = agg[["MgN"]],
      align = rep.int("L", n_r)
    ),
    nrow = n_r
  )
  whep_carry_access(out, prov_destiny_df)
}

#' Create crop losses dataset.
#'
#' @description
#' Generates N data from other uses in cropland.
#'
#' @param prov_destiny_df A tibble of production and destiny N flows.
#'
#' @return
#' A tibble with columns `province`, `year`, `label`, `data`, and `align`.
#'
#' @noRd
.create_crop_losses_df <- function(prov_destiny_df) {
  orig <- .subset2(prov_destiny_df, "Origin")
  dest <- .subset2(prov_destiny_df, "Destiny")
  keep <- !is.na(orig) &
    orig == "Cropland" &
    !is.na(dest) &
    dest == "population_other_uses"
  agg <- .grafs_sum_by(prov_destiny_df, c("Province_name", "Year"), "MgN", keep)
  n_r <- nrow(agg)
  out <- tibble::new_tibble(
    list(
      province = agg[["Province_name"]],
      year = agg[["Year"]],
      data = agg[["MgN"]],
      label = rep.int("{CRP_OTHUSES}", n_r),
      align = rep.int("L", n_r)
    ),
    nrow = n_r
  )
  whep_carry_access(out, prov_destiny_df)
}

#' Create crop processing losses dataset.
#'
#' @description
#' Nitrogen from cropland production that never reaches the population as
#' food: processing substitution that could not credit a named processed
#' output ([create_n_prov_destiny()]'s `"processing_losses"` destiny -- grape
#' pomace, olive cake, beet pulp and similar agro-industry residues), plus the
#' inedible remainder `.split_food_inedible_loss()` (n_prov_destiny.R) split
#' out of `population_food` (peel, core, rind and similar trimmings). Alfredo
#' Rodriguez et al.'s diagram has no separate arrow for the latter on the
#' crop side (unlike livestock's `{LVSTCK_INEDIBLE}`), so it is folded into
#' this existing one rather than left to inflate `{LIVESTOCK_TO_HUMAN}`'s
#' crop-side counterpart or hide in `{WASTEWATER}`.
#'
#' @param prov_destiny_df A tibble of production and destiny N flows.
#'
#' @return
#' A tibble with columns `province`, `year`, `label`, `data`, and `align`.
#'
#' @noRd
.create_processing_losses_df <- function(prov_destiny_df) {
  orig <- .subset2(prov_destiny_df, "Origin")
  dest <- .subset2(prov_destiny_df, "Destiny")
  keep <- !is.na(orig) &
    orig == "Cropland" &
    !is.na(dest) &
    (dest == "processing_losses" | dest == "population_food_inedible")
  agg <- .grafs_sum_by(prov_destiny_df, c("Province_name", "Year"), "MgN", keep)
  n_r <- nrow(agg)
  out <- tibble::new_tibble(
    list(
      province = agg[["Province_name"]],
      year = agg[["Year"]],
      data = agg[["MgN"]],
      label = rep.int("{CRP_PROCLOSS}", n_r),
      align = rep.int("L", n_r)
    ),
    nrow = n_r
  )
  whep_carry_access(out, prov_destiny_df)
}

#' Create animal losses dataset.
#'
#' @description
#' Generates nitrogen loss data from livestock, including metabolic losses and
#' livestock products used for other uses.
#'
#' @param prov_destiny_df A tibble of production and destiny N flows.
#'
#' @return
#' A tibble with columns `province`, `year`, `label`, `data`, and `align`.
#'
#' @noRd
.create_animal_losses_df <- function(prov_destiny_df) {
  # The n_excretion_ygs pin reports excreted N directly as N_excr_MgN;
  # it no longer carries the Gross_Prod_GgN / Net_Prod_GgN pair whose
  # difference this used to take (that also needed a GgN -> MgN factor,
  # which N_excr_MgN already is).
  n_excretion <- whep_read_file("n_excretion_ygs") |>
    dplyr::select(
      Year,
      Province_name,
      Livestock_cat,
      N_excr_MgN
    ) |>
    dplyr::distinct() |>
    dplyr::mutate(
      `{AN_LS}` = N_excr_MgN
    ) |>
    dplyr::group_by(Province_name, Year) |>
    dplyr::summarise(
      `{AN_LS}` = sum(`{AN_LS}`, na.rm = TRUE),
      .groups = "drop"
    )

  an_oth <- prov_destiny_df |>
    dplyr::filter(
      Origin == "Livestock",
      Destiny == "population_other_uses"
    ) |>
    dplyr::group_by(Province_name, Year) |>
    dplyr::summarise(
      `{AN_OTH}` = sum(MgN, na.rm = TRUE),
      .groups = "drop"
    )

  n_excretion |>
    dplyr::left_join(an_oth, by = c("Province_name", "Year")) |>
    dplyr::mutate(
      `{AN_OTH}` = ifelse(is.na(`{AN_OTH}`), 0, `{AN_OTH}`),
      `{AN_LS_OTH}` = `{AN_LS}` + `{AN_OTH}`
    ) |>
    tidyr::pivot_longer(
      cols = c(`{AN_LS}`, `{AN_OTH}`, `{AN_LS_OTH}`),
      names_to = "label",
      values_to = "data"
    ) |>
    dplyr::mutate(
      align = "R"
    ) |>
    dplyr::rename(
      province = Province_name,
      year = Year
    )
}

#' Create combined total livestock nitrogen dataset.
#'
#' @description
#' Combines nitrogen data from livestock destined for humans, exports, and
#' other uses to generate the total nitrogen output from livestock.
#'
#' @param prov_destiny_df A tibble of production and destiny N flows.
#'
#' @return
#' A tibble with columns `province`, `year`, `label`, `data`, and `align`.
#'
#' @noRd
.create_livestock_total_df <- function(prov_destiny_df) {
  orig <- .subset2(prov_destiny_df, "Origin")
  dest <- as.character(.subset2(prov_destiny_df, "Destiny"))
  keep <- !is.na(orig) &
    orig == "Livestock" &
    .grafs_in_set(
      dest,
      c(
        "population_food",
        # The inedible remainder .split_food_inedible_loss() split out of
        # population_food (n_prov_destiny.R) left the livestock system too,
        # so it counts toward total livestock output the same way.
        "population_food_inedible",
        "population_other_uses",
        "export"
      )
    )
  agg <- .grafs_sum_by(prov_destiny_df, c("Province_name", "Year"), "MgN", keep)
  n_r <- nrow(agg)
  out <- tibble::new_tibble(
    list(
      province = agg[["Province_name"]],
      year = agg[["Year"]],
      label = rep.int("{LVSTCKTOTN}", n_r),
      data = agg[["MgN"]],
      align = rep.int("L", n_r)
    ),
    nrow = n_r
  )
  whep_carry_access(out, prov_destiny_df)
}

#' Create livestock gaseous loss dataset.
#'
#' @description
#' Calculates nitrogen gaseous losses from livestock as the difference between
#' livestock N inputs and outputs across all flow datasets.
#'
#' @param df_all_flows A tibble binding all crop and livestock N flow datasets.
#'
#' @return
#' A tibble with columns `province`, `year`, `label`, `data`, and `align`.
#'
#' @noRd
.create_livestock_surplus_df <- function(df_all_flows) {
  input_labels <- c(
    "{CROPS_TO_LIVESTOCK}",
    "{GRASS_TO_LIVESTOCK}",
    "{IMANOTR}",
    "{IMANOTM}",
    "{IMPORT_ANIMALCR_RUM}",
    "{IMPORT_ANIMALCR_MONOG}"
  )

  # {LIVESTOCK_TO_HUMAN} is built from the edible-basis population_food
  # destiny, split in n_prov_destiny.R; its population_food_inedible
  # remainder now has its own arrow, {LVSTCK_INEDIBLE}
  # (.create_livestock_inedible_df()), which must count toward output here
  # too or it would inflate this gaseous-loss residual instead of being
  # recognised as the non-edible fraction.
  output_labels <- c(
    "{LIVESTOCK_TO_HUMAN}",
    "{LIVESTOCK_EXPORTED}",
    "{LIVESTOCK_TO_CROPS}",
    "{LIVESTOCK_TO_GRASS}",
    "{AN_OTH}",
    "{LVSTCK_INEDIBLE}"
  )

  lbl <- as.character(.subset2(df_all_flows, "label"))
  prov <- .subset2(df_all_flows, "province")
  yr <- .subset2(df_all_flows, "year")
  dat <- .subset2(df_all_flows, "data")
  in_keep <- .grafs_in_set(lbl, input_labels)
  out_keep <- .grafs_in_set(lbl, output_labels)
  by_cols <- c("province", "year")

  df_inputs <- if (any(in_keep)) {
    ii <- which(in_keep)
    dt <- data.table::setDT(list(
      province = prov[ii],
      year = yr[ii],
      input = as.numeric(dat[ii])
    ))
    agg <- dt[, lapply(.SD, sum, na.rm = TRUE), by = by_cols, .SDcols = "input"]
    data.table::setorderv(agg, by_cols, na.last = TRUE)
    agg
  } else {
    data.table::setDT(list(
      province = prov[0L],
      year = yr[0L],
      input = numeric(0L)
    ))
  }

  df_outputs <- if (any(out_keep)) {
    oi <- which(out_keep)
    dt <- data.table::setDT(list(
      province = prov[oi],
      year = yr[oi],
      output = as.numeric(dat[oi])
    ))
    agg <- dt[,
      lapply(.SD, sum, na.rm = TRUE),
      by = by_cols,
      .SDcols = "output"
    ]
    data.table::setorderv(agg, by_cols, na.last = TRUE)
    agg
  } else {
    data.table::setDT(list(
      province = prov[0L],
      year = yr[0L],
      output = numeric(0L)
    ))
  }

  merged <- merge(df_inputs, df_outputs, by = by_cols, all = TRUE, sort = FALSE)
  inp_v <- merged[["input"]]
  out_v <- merged[["output"]]
  if (anyNA(inp_v)) {
    inp_v[is.na(inp_v)] <- 0
  }
  if (anyNA(out_v)) {
    out_v[is.na(out_v)] <- 0
  }
  n_r <- nrow(merged)
  out <- tibble::new_tibble(
    list(
      province = merged[["province"]],
      year = merged[["year"]],
      label = rep.int("{LIVGASLOSS}", n_r),
      data = inp_v - out_v,
      align = rep.int("R", n_r)
    ),
    nrow = n_r
  )
  whep_carry_access(out, df_all_flows)
}

# {WASTEWATER} is a residual, not a destiny lookup: what the population
# consumes ({CROPS_TO_POP} + {CROP_POPIMPORT} + {LIVESTOCK_TO_HUMAN} +
# {IMPHMANA}) minus the People-origin N that actually returns to land as soil
# input ({ORGOT}'s Cropland flow, plus the semi_natural_agroecosystems one,
# which carries no label of its own). Almost all People-origin N in the real
# data targets Cropland, so `returned` is ~{ORGOT}; the grass share is
# included for the (currently negligible) rows that target grassland instead.
#
# The four input labels are built from the edible-basis population_food
# destiny that n_prov_destiny.R's food-inedible split emits. Its
# population_food_inedible remainder is not part of what the population
# consumes, so it is deliberately excluded here too -- it now has its own
# arrows ({CRP_PROCLOSS}, {LVSTCK_INEDIBLE}) leaving Cropland/Livestock
# directly, rather than appearing to arrive at the population before leaving
# as wastewater.
.create_wastewater_surplus_df <- function(df_all_flows, prov_destiny_df) {
  input_labels <- c(
    "{CROPS_TO_POP}",
    "{CROP_POPIMPORT}",
    "{LIVESTOCK_TO_HUMAN}",
    "{IMPHMANA}"
  )

  lbl <- as.character(.subset2(df_all_flows, "label"))
  in_keep <- .grafs_in_set(lbl, input_labels)
  by_cols <- c("province", "year")

  df_inputs <- if (any(in_keep)) {
    ii <- which(in_keep)
    dt <- data.table::setDT(list(
      province = .subset2(df_all_flows, "province")[ii],
      year = .subset2(df_all_flows, "year")[ii],
      input = as.numeric(.subset2(df_all_flows, "data")[ii])
    ))
    agg <- dt[, lapply(.SD, sum, na.rm = TRUE), by = by_cols, .SDcols = "input"]
    data.table::setorderv(agg, by_cols, na.last = TRUE)
    agg
  } else {
    data.table::setDT(list(
      province = .subset2(df_all_flows, "province")[0L],
      year = .subset2(df_all_flows, "year")[0L],
      input = numeric(0L)
    ))
  }

  orig <- .subset2(prov_destiny_df, "Origin")
  dest <- .subset2(prov_destiny_df, "Destiny")
  ret_keep <- !is.na(orig) &
    orig == "People" &
    !is.na(dest) &
    (dest == "Cropland" | dest == "semi_natural_agroecosystems")
  agg_r <- .grafs_sum_by(
    prov_destiny_df,
    c("Province_name", "Year"),
    "MgN",
    ret_keep
  )
  df_returned <- data.table::setDT(list(
    province = agg_r[["Province_name"]],
    year = agg_r[["Year"]],
    returned = agg_r[["MgN"]]
  ))

  merged <- merge(
    df_inputs,
    df_returned,
    by = by_cols,
    all = TRUE,
    sort = FALSE
  )
  inp_v <- merged[["input"]]
  ret_v <- merged[["returned"]]
  if (anyNA(inp_v)) {
    inp_v[is.na(inp_v)] <- 0
  }
  if (anyNA(ret_v)) {
    ret_v[is.na(ret_v)] <- 0
  }
  n_r <- nrow(merged)
  out <- tibble::new_tibble(
    list(
      province = merged[["province"]],
      year = merged[["year"]],
      label = rep.int("{WASTEWATER}", n_r),
      data = inp_v - ret_v,
      align = rep.int("R", n_r)
    ),
    nrow = n_r
  )
  whep_carry_access(out, df_all_flows, prov_destiny_df)
}

#' Create population dataset.
#'
#' @description
#' Loads population data (in million inhabitants) and converts it into the
#' GRAFS plot structure.
#'
#' @return
#' A tibble with columns `province`, `year`, `label`, `data`, and `align`.
#'
#' @noRd
.create_population_df <- function() {
  whep_read_file("population_yg") |>
    dplyr::select(
      province = Province_name,
      year = Year,
      Pop_Mpeop_yg
    ) |>
    dplyr::mutate(
      label = "{POPULATIONM}",
      data = Pop_Mpeop_yg,
      align = "L"
    ) |>
    dplyr::select(province, year, label, data, align)
}

#' Combine and finalize the nitrogen flow dataset.
#'
#' @description
#' Merges all created nitrogen datasets into a unified structure, adds the
#' missing labels required for plotting, and sets `{WIDTH_MAX}` to 1500. The
#' labels `{CRPNOLV}` and `{NCONTCROP}` are set to 0 as they are not yet
#' derived.
#'
#' @param crop_livestock_flows A tibble of crop-livestock N flows.
#' @param df_livestock A tibble of livestock N data.
#' @param df_lv_r_m A tibble of livestock feed data.
#' @param df_crop_losses A tibble of crop N losses.
#' @param df_processing_losses A tibble of crop processing N losses.
#' @param df_animal_losses A tibble of animal N losses.
#' @param df_livestock_total A tibble of total livestock N.
#' @param df_livestock_surplus A tibble of livestock surplus N.
#' @param df_land_surplus A tibble of land surplus N.
#' @param df_livestock_inedible A tibble of the livestock non-edible
#'   fraction N.
#'
#' @return
#' A tibble with columns `province`, `year`, `label`, `data`, and `align`.
#'
#' @noRd
.combine_and_finalize_df <- function(
  crop_livestock_flows,
  df_livestock,
  df_lv_r_m,
  df_crop_losses,
  df_processing_losses,
  df_animal_losses,
  df_livestock_total,
  df_livestock_surplus,
  df_land_surplus,
  df_livestock_inedible
) {
  inputs <- list(
    crop_livestock_flows,
    df_livestock,
    df_lv_r_m,
    df_crop_losses,
    df_processing_losses,
    df_animal_losses,
    df_livestock_total,
    df_livestock_surplus,
    df_land_surplus,
    df_livestock_inedible
  )
  pieces <- lapply(inputs, \(df) {
    list(
      province = .subset2(df, "province"),
      year = .subset2(df, "year"),
      label = .subset2(df, "label"),
      data = as.character(.subset2(df, "data")),
      align = as.character(.subset2(df, "align"))
    )
  })
  bound <- data.table::rbindlist(pieces)
  data.table::setorderv(bound, c("province", "year", "label"), na.last = TRUE)
  df_combi <- tibble::new_tibble(as.list(bound), nrow = nrow(bound))
  df_combi <- do.call(whep_carry_access, c(list(df_combi), inputs))

  .fill_finalize_labels(df_combi)
}

.fill_finalize_labels <- function(df_combi) {
  missing_labels <- c(
    "{IMPHUMHONEY}",
    "{CRP_LS_OTHUSES}",
    "{CRP_LS}",
    "{CRPNOLV}",
    "{NCONTCROP}",
    "{WIDTH_MAX}"
  )

  prov <- .subset2(df_combi, "province")
  yr <- .subset2(df_combi, "year")
  lbl <- .subset2(df_combi, "label")
  py_dt <- unique(data.table::setDT(list(province = prov, year = yr)))
  n_py <- nrow(py_dt)

  completed <- .grafs_complete_grid(
    df_combi,
    provs = unique(prov),
    yrs = unique(yr),
    lbls = unique(c(lbl, missing_labels)),
    fill_data = "0",
    fill_align = "L"
  )

  if (n_py > 0L) {
    py_p <- py_dt[["province"]]
    py_y <- py_dt[["year"]]
    meta_dt <- data.table::setDT(list(
      province = c(py_p, py_p),
      year = c(py_y, py_y),
      label = c(rep.int("{YEAR}", n_py), rep.int("{PROVINCE_NAME}", n_py)),
      data = c(as.character(py_y), as.character(py_p)),
      align = rep.int("L", 2L * n_py)
    ))
    combined <- data.table::rbindlist(list(completed, meta_dt))
  } else {
    combined <- data.table::as.data.table(completed)
  }

  c_lbl <- combined[["label"]]
  c_dat <- combined[["data"]]
  c_aln <- combined[["align"]]
  is_wm <- !is.na(c_lbl) & c_lbl == "{WIDTH_MAX}"
  if (any(is_wm)) {
    c_dat[is_wm] <- "1500"
    c_aln[is_wm] <- "L"
  }
  is_r <- !is.na(c_lbl) & (c_lbl == "{NCONTCROP}" | c_lbl == "{ORGOT}")
  if (any(is_r)) {
    c_aln[is_r] <- "R"
  }
  data.table::set(combined, j = "data", value = c_dat)
  data.table::set(combined, j = "align", value = c_aln)
  data.table::setorderv(
    combined,
    c("province", "year", "label"),
    na.last = TRUE
  )
  out <- tibble::new_tibble(as.list(combined), nrow = nrow(combined))
  whep_carry_access(out, df_combi)
}

# Source labels remain a scoped compatibility adapter until the nitrogen-Spain
# pin's historical territories are mapped upstream (whep#458). Check support
# coverage before the name/year join: a balanced sum of supplied shares cannot
# reveal a target omitted because its province-year was absent.
.check_grafs_residue_support <- function(targets, shares) {
  support <- shares |>
    dplyr::summarise(total_share = sum(share), .by = c(Province_name, Year))
  unresolved <- targets |>
    dplyr::filter(residue_mgn > 0) |>
    .grafs_join_support(support) |>
    dplyr::filter(is.na(total_share) | total_share <= 0)
  if (nrow(unresolved) > 0L) {
    cli::cli_abort(
      "Positive residue N has no crop-type support for {nrow(unresolved)}
       province-year{?s}.",
      class = "whep_grafs_missing_support",
      unresolved = unresolved
    )
  }
  invisible(targets)
}

# Nitrogen-Spain labels are provincial names, not the similarly named cities
# or Canary islands. These spelling expansions name existing upstream records;
# resolve_polity_label applies their validity years and source-scoped back_cast
# aliases (Tenerife resolves to ESP-38-1927-2025 from 1860 via whep-polities
# #757, while earlier years remain unresolved).
# Canonical records: whep-polities d45990a3, wiki/polities/esp-{01,03,12,26,
# 38,46}-*.md. The shorter Araba/Rioja/Castello spellings also have explicit
# mappings in this package's existing typology-map adapters.
.grafs_validate_prov_year <- function(rows) {
  prov <- .subset2(rows, "Province_name")
  yr <- .subset2(rows, "Year")
  if (
    anyNA(prov) ||
      any(!nzchar(prov)) ||
      !is.numeric(yr) ||
      any(!is.finite(yr)) ||
      any(yr != floor(yr))
  ) {
    cli::cli_abort(
      "GRAFS province labels and integer years must be supplied.",
      class = "whep_grafs_geography"
    )
  }
  invisible(rows)
}

.grafs_resolve_pairs <- function(u_p, u_y) {
  alias_from <- c(
    "Alicante",
    "Araba",
    "Castello",
    "Rioja",
    "Tenerife",
    "Valencia"
  )
  alias_to <- c(
    "Alicante/Alacant (province of Spain)",
    "Araba/\u00c1lava (province of Spain)",
    "Castell\u00f3n/Castell\u00f3 (province of Spain)",
    "La Rioja (province of Spain)",
    "Santa Cruz de Tenerife (province of Spain)",
    "Valencia/Val\u00e8ncia (province of Spain)"
  )
  labels <- as.character(u_p)
  al_hit <- data.table::chmatch(labels, alias_from)
  has_al <- !is.na(al_hit)
  if (any(has_al)) {
    labels[has_al] <- alias_to[al_hit[has_al]]
  }
  u_rpc <- resolve_polity_label(
    labels,
    source = "whep-nitrogen-spain",
    year = u_y,
    country = "ESP"
  )
  u_gk <- u_rpc
  na_rpc <- is.na(u_rpc)
  if (any(na_rpc)) {
    u_gk[na_rpc] <- paste0("unresolved:nitrogen-spain:", u_p[na_rpc])
  }
  list(rpc = u_rpc, gk = u_gk)
}

.grafs_province_keys <- function(rows) {
  .grafs_validate_prov_year(rows)
  out <- if (data.table::is.data.table(rows)) data.table::copy(rows) else rows
  prov <- .subset2(rows, "Province_name")
  yr <- .subset2(rows, "Year")
  n_r <- length(prov)
  if (n_r == 0L) {
    out$reporting_polity_code <- character(0L)
    out$grafs_geography_key <- character(0L)
    return(out)
  }

  pair_df <- tibble::new_tibble(list(p = prov, y = yr), nrow = n_r)
  u_df <- vctrs::vec_unique(pair_df)
  res <- .grafs_resolve_pairs(.subset2(u_df, "p"), .subset2(u_df, "y"))
  idx <- vctrs::vec_match(pair_df, u_df)
  out$reporting_polity_code <- res$rpc[idx]
  out$grafs_geography_key <- res$gk[idx]
  out
}

# Resolve at the boundary, join on territorial codes plus year, and retain the
# caller's original label for display. Explicit unresolved source keys preserve
# legacy historical observations pending source-specific upstream aliases; they
# never masquerade as polity codes. See whep#458/#1000.
.grafs_join_support <- function(
  x,
  y,
  extra = character(),
  relationship = "many-to-one"
) {
  .grafs_validate_prov_year(x)
  .grafs_validate_prov_year(y)
  x_out <- if (data.table::is.data.table(x)) data.table::copy(x) else x
  y_out <- if (data.table::is.data.table(y)) data.table::copy(y) else y

  nx <- nrow(x_out)
  ny <- nrow(y_out)
  if (nx == 0L && ny == 0L) {
    x_out$grafs_geography_key <- character(0L)
    y_out$grafs_geography_key <- character(0L)
  } else {
    all_p <- c(
      as.character(.subset2(x_out, "Province_name")),
      as.character(.subset2(y_out, "Province_name"))
    )
    all_y <- c(.subset2(x_out, "Year"), .subset2(y_out, "Year"))
    pair_all <- tibble::new_tibble(
      list(p = all_p, y = all_y),
      nrow = nx + ny
    )
    u_df <- vctrs::vec_unique(pair_all)
    res <- .grafs_resolve_pairs(.subset2(u_df, "p"), .subset2(u_df, "y"))
    idx <- vctrs::vec_match(pair_all, u_df)
    all_gk <- res$gk[idx]
    x_out$grafs_geography_key <- all_gk[seq_len(nx)]
    y_out$grafs_geography_key <- all_gk[seq.int(nx + 1L, length.out = ny)]
  }

  y_keep <- setdiff(names(y_out), c("Province_name", "reporting_polity_code"))
  y_sub <- if (data.table::is.data.table(y_out)) {
    y_out[, y_keep, with = FALSE]
  } else {
    y_out[, y_keep, drop = FALSE]
  }
  x_out |>
    dplyr::left_join(
      y_sub,
      by = c("grafs_geography_key", "Year", extra),
      relationship = relationship
    ) |>
    dplyr::select(-grafs_geography_key)
}


.grafs_destiny_bundle <- function() {
  raw <- .build_n_prov_destiny_raw(return_support = TRUE)
  provincial <- raw$flows |>
    dplyr::filter(province_name != "National") |>
    .split_food_inedible_loss() |>
    .rename_destiny_pascal()
  national <- raw$flows |>
    .assemble_n_nat_destiny() |>
    .split_food_inedible_loss() |>
    .rename_destiny_pascal() |>
    dplyr::mutate(Province_name = "Spain")
  support <- raw$processing_support
  national_support <- support |>
    dplyr::summarise(
      support_n = sum(support_n),
      .by = c(Year, Item, Name_biomass, Irrig_cat)
    ) |>
    dplyr::mutate(Province_name = "Spain")
  list(
    flows = dplyr::bind_rows(provincial, national),
    processing_support = dplyr::bind_rows(support, national_support)
  )
}

.allocate_processing_origin <- function(targets, support) {
  if (is.null(support)) {
    cli::cli_abort(
      "Crop-origin support was not supplied.",
      class = "whep_grafs_missing_support",
      unresolved = targets
    )
  }
  # Existing target regimes are observed/modelled input detail, not missing
  # values to redistribute. Missing-regime processed outputs use all regimes.
  unknown <- targets |>
    dplyr::filter(is.na(Irrig_cat)) |>
    dplyr::select(-Irrig_cat)
  known <- targets |> dplyr::filter(!is.na(Irrig_cat))
  parts <- list()
  if (nrow(unknown) > 0L) {
    parts[[length(parts) + 1L]] <- .grafs_join_support(
      unknown,
      .crop_origin_shares(support, FALSE),
      extra = "Item",
      relationship = "many-to-many"
    )
  }
  if (nrow(known) > 0L) {
    parts[[length(parts) + 1L]] <- .grafs_join_support(
      known,
      .crop_origin_shares(support, TRUE),
      extra = c("Item", "Irrig_cat"),
      relationship = "many-to-many"
    )
  }
  if (length(parts) == 0L) {
    return(
      targets |>
        dplyr::mutate(Name_biomass = character(0L))
    )
  }
  allocated <- dplyr::bind_rows(parts)
  missing <- allocated |>
    dplyr::filter(
      MgN > 0,
      is.na(share) | !is.finite(share) | is.na(Name_biomass) | is.na(Irrig_cat)
    )
  if (nrow(missing) > 0) {
    cli::cli_abort(
      "Positive crop flows lack local crop-origin support.",
      class = "whep_grafs_missing_support",
      unresolved = missing
    )
  }
  allocated |>
    dplyr::mutate(MgN = MgN * dplyr::coalesce(share, 0)) |>
    dplyr::select(-share)
}

.crop_origin_shares <- function(support, by_regime) {
  key <- c("grafs_geography_key", "Year", "Item", if (by_regime) "Irrig_cat")
  keyed <- .grafs_province_keys(support)
  if (nrow(keyed) == 0L) {
    return(
      keyed |>
        dplyr::mutate(share = numeric(0L)) |>
        dplyr::select(-support_n, -reporting_polity_code, -grafs_geography_key)
    )
  }
  dt <- data.table::setDT(c(
    stats::setNames(lapply(key, \(nm) .subset2(keyed, nm)), key),
    list(support_n = as.numeric(.subset2(keyed, "support_n")))
  ))
  tot_dt <- dt[, lapply(.SD, sum), by = key, .SDcols = "support_n"]
  idx <- vctrs::vec_match(
    tibble::new_tibble(
      stats::setNames(lapply(key, \(nm) .subset2(keyed, nm)), key),
      nrow = nrow(keyed)
    ),
    tibble::new_tibble(
      stats::setNames(lapply(key, \(nm) tot_dt[[nm]]), key),
      nrow = nrow(tot_dt)
    )
  )
  share <- as.numeric(.subset2(keyed, "support_n")) / tot_dt[["support_n"]][idx]
  keep_names <- setdiff(
    names(keyed),
    c("support_n", "reporting_polity_code", "grafs_geography_key")
  )
  cols <- stats::setNames(
    lapply(keep_names, \(nm) .subset2(keyed, nm)),
    keep_names
  )
  cols[["share"]] <- share
  out <- tibble::new_tibble(cols, nrow = nrow(keyed))
  whep_carry_access(out, support)
}


.check_crop_type_coverage <- function(targets, booked) {
  target <- targets |>
    dplyr::summarise(target_n = sum(MgN), .by = c(Province_name, Year))
  total <- booked |>
    dplyr::summarise(booked_n = sum(data), .by = c(Province_name, Year))
  unresolved <- target |>
    dplyr::full_join(total, by = c("Province_name", "Year")) |>
    dplyr::mutate(
      booked_n = dplyr::coalesce(booked_n, 0),
      target_n = dplyr::coalesce(target_n, 0)
    ) |>
    dplyr::filter(
      !is.finite(target_n) |
        !is.finite(booked_n) |
        !dplyr::near(target_n, booked_n)
    )
  if (nrow(unresolved) > 0) {
    cli::cli_abort(
      "Crop categories do not cover the supplied flow targets.",
      class = "whep_grafs_missing_support",
      unresolved = unresolved
    )
  }
  invisible(booked)
}


.sum_crop_type_n <- function(cropland_flows, biomass_set, irrig) {
  cropland_flows |>
    dplyr::filter(Name_biomass %in% biomass_set, Irrig_cat == irrig) |>
    dplyr::summarise(
      data = sum(MgN, na.rm = TRUE),
      .by = c(Province_name, Year)
    )
}


# The curated crop-category pin omits industrial chicory roots, although the
# historical crop input contains them (1961-2001). FADN RI/CC 1680 v1.3,
# March 2015, Table I p.53 lists chicory under industrial crops (10690);
# p.57 excludes industrial plants from permanent crops even if botanically
# perennial. This is a reporting category, not a botanical life-cycle claim.
# https://fadn.pl/wp-content/uploads/2012/12/
# RICC-1680-v1.3-accounting-year-2014.pdf
# Keep a supplied pin entry authoritative; this fills only its documented gap.
.complete_grafs_crop_types <- function(crop_lookup) {
  if ("Chicory roots" %in% crop_lookup$Name_biomass) {
    return(crop_lookup)
  }
  dplyr::bind_rows(
    crop_lookup,
    tibble::tibble(Name_biomass = "Chicory roots", crop_type = "non_permanent")
  )
}
