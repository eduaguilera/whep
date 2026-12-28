#' Build processing coefficients
#'
#' @description
#' Extract the final calibrated processing coefficients from the CBS
#' building pipeline. These can be used independently for footprint
#' calculations.
#'
#' @param cbs A tibble of final CBS in long format (one row per
#'   `element`), as returned by [build_commodity_balances()]. The legacy
#'   wide format, one column per element as returned by
#'   [get_wide_cbs()], is still accepted.
#' @param start_year Integer. First year to include. Default `1850`.
#' @param end_year Integer. Last year to include. Default `2023`.
#' @param example Logical. If `TRUE`, return a small hardcoded dataset
#'   for illustration without downloading data. Default `FALSE`.
#'
#' @returns A tibble with columns: `year`, `polity_code`,
#'   `item_cbs_code_to_process`, `value_to_process`,
#'   `item_cbs_code_processed`, `initial_conversion_factor`,
#'   `initial_value_processed`, `conversion_factor_scaling`,
#'   `final_conversion_factor`, `final_value_processed`, plus
#'   `reporting_polity_*` columns.
#'
#' @export
#'
#' @examples
#' build_processing_coefs(example = TRUE)
build_processing_coefs <- function(
  cbs,
  start_year = 1850,
  end_year = 2023,
  example = FALSE
) {
  if (example) {
    return(.example_build_proc_coefs())
  }
  cb_proc <- .prepare_cb_processing_for_cbs(whep::cb_processing)
  years <- start_year:end_year

  # build_commodity_balances() is already long: this only adds item names
  # (and still converts a legacy wide CBS if one is passed in).
  cbs_orig <- cbs
  cbs_in <- .ensure_polity_key(cbs) |>
    .wide_cbs_to_long() |>
    .filter_years(years)
  dt_cbs <- data.table::setDT(as.list(cbs_in))

  cbs_glob <- dt_cbs[,
    .(value = base::sum(value, na.rm = TRUE)),
    by = c("year", "item_cbs", "element")
  ] |>
    .cbs_dt_to_tibble()

  processd_raw_glo <- .processed_raw(cbs_glob, cb_proc)

  processed_agg_glo <- .calibrate_global_scaling(
    processd_raw_glo,
    cbs_glob
  )

  cb_processing_glo <- .build_global_proc_coefs(
    cb_proc,
    processed_agg_glo
  )

  proc_idx <- which(dt_cbs[["element"]] == "processing")
  proc_in <- dt_cbs[proc_idx]
  proc_raw <- .processed_raw(proc_in, cb_processing_glo)
  if (!data.table::is.data.table(proc_raw)) {
    proc_raw <- data.table::as.data.table(proc_raw)
  }
  if (nrow(proc_raw) == 0L) {
    data.table::setnames(proc_raw, "value_proc", "value_proc_raw")
    data.table::set(proc_raw, j = "scaling", value = numeric(0L))
    data.table::set(proc_raw, j = "cf", value = numeric(0L))
    data.table::set(proc_raw, j = "value_proc", value = numeric(0L))
    return(whep_carry_access(
      .format_proc_output(proc_raw, orig = cbs_orig),
      cbs_orig
    ))
  }

  proc_sum <- .cbs_sum_exact_dt(
    proc_raw,
    c("polity_code", "year", "item_cbs", "element"),
    val_col = "value_proc"
  )
  prod_elems <- unique(proc_sum[["element"]])
  cbs_prod <- dt_cbs[
    which(.chr_in(dt_cbs[["element"]], prod_elems)),
    c("polity_code", "year", "item_cbs", "element", "value"),
    with = FALSE
  ]
  k4 <- c("polity_code", "year", "item_cbs", "element")
  if (anyDuplicated(cbs_prod, by = k4) == 0L) {
    p_hit <- .cbs_match_key_rows(cbs_prod, proc_sum, k4)
    proc_scaling <- proc_sum
    data.table::set(
      proc_scaling,
      j = "value",
      value = cbs_prod[["value"]][p_hit]
    )
  } else {
    proc_scaling <- merge(
      proc_sum,
      cbs_prod,
      by = k4,
      all.x = TRUE,
      sort = FALSE,
      allow.cartesian = TRUE
    )
  }
  data.table::set(
    proc_scaling,
    j = "scaling",
    value = .cbs_safe_ratio(
      proc_scaling[["value"]],
      proc_scaling[["value_proc"]]
    )
  )

  data.table::setnames(proc_raw, "value_proc", "value_proc_raw")
  k3 <- c("year", "polity_code", "item_cbs")
  if (anyDuplicated(proc_scaling, by = k3) == 0L) {
    s_hit <- .cbs_match_key_rows(proc_scaling, proc_raw, k3)
    out_dt <- proc_raw
    data.table::set(
      out_dt,
      j = "scaling",
      value = proc_scaling[["scaling"]][s_hit]
    )
  } else {
    out_dt <- merge(
      proc_raw,
      proc_scaling[, c(k3, "scaling"), with = FALSE],
      by = k3,
      all.x = TRUE,
      sort = FALSE,
      allow.cartesian = TRUE
    )
  }
  val_v <- out_dt[["value"]]
  cf_v <- out_dt[["Product_fraction"]] * out_dt[["scaling"]]
  vp_v <- val_v * cf_v
  keep_r <- !is.na(val_v) & !is.na(vp_v) & val_v != 0
  data.table::set(out_dt, j = "cf", value = cf_v)
  data.table::set(out_dt, j = "value_proc", value = vp_v)
  if (!all(keep_r)) {
    out_dt <- out_dt[which(keep_r)]
  }

  whep_carry_access(
    .format_proc_output(out_dt, orig = cbs_orig),
    cbs_orig
  )
}

# build_commodity_balances() has been long-format (one `element` column)
# for a while now, so this only ever adds the item_cbs name. It used to also
# convert a legacy wide CBS (one column per element) back to long, but that
# branch referenced a `stock_retrieval` column that no longer exists in the
# wide CBS shape (`.pivot_wider_cbs()` in commodity_balance_sheet.R splits
# `stock_variation` into `stock_addition`/`stock_withdrawal` instead), was
# unreachable from every call site, and had no test — so it was dead and
# broken at the same time. Removed rather than fixed (whep#172); reintroduce
# it against the current wide schema if a caller needs it again.
.wide_cbs_to_long <- function(df) {
  items <- whep::items_full
  if (
    anyDuplicated(items[["item_cbs_code"]]) == 0L &&
      !("item_cbs" %in% names(df))
  ) {
    out <- if (data.table::is.data.table(df)) {
      data.table::copy(df)
    } else {
      df
    }
    idx <- match(out[["item_cbs_code"]], items[["item_cbs_code"]])
    out[["item_cbs"]] <- items[["item_cbs"]][idx]
    return(whep_carry_access(out, df))
  }

  df |>
    dplyr::left_join(
      items |> dplyr::select(item_cbs_code, item_cbs),
      by = "item_cbs_code"
    )
}

.format_proc_output <- function(df, orig = df) {
  items <- whep::items_full
  geo_col <- if (
    !rlang::has_name(orig, "polity_code") && rlang::has_name(orig, "area_code")
  ) {
    "area_code"
  } else {
    "polity_code"
  }

  if (anyDuplicated(items[["item_cbs"]]) == 0L) {
    idx <- match(df[["item_cbs"]], items[["item_cbs"]])
    out_list <- list(year = df[["year"]])
    if (geo_col %in% names(df)) {
      out_list[[geo_col]] <- df[[geo_col]]
    }
    out_list[["item_cbs_code_to_process"]] <- df[["item_cbs_code"]]
    out_list[["value_to_process"]] <- df[["value"]]
    out_list[["item_cbs_code_processed"]] <- items[["item_cbs_code"]][idx]
    out_list[["initial_conversion_factor"]] <- df[["Product_fraction"]]
    out_list[["initial_value_processed"]] <- df[["value_proc_raw"]]
    out_list[["conversion_factor_scaling"]] <- df[["scaling"]]
    out_list[["final_conversion_factor"]] <- df[["cf"]]
    out_list[["final_value_processed"]] <- df[["value_proc"]]
    out <- tibble::new_tibble(out_list, nrow = nrow(df))
    return(whep_carry_access(.add_reporting_polity_columns(out), df))
  }

  tibble::as_tibble(as.data.frame(df)) |>
    dplyr::left_join(
      items |>
        dplyr::select(
          item_cbs,
          item_cbs_code_processed = item_cbs_code
        ),
      by = "item_cbs"
    ) |>
    dplyr::select(
      year,
      dplyr::any_of(geo_col),
      item_cbs_code_to_process = item_cbs_code,
      value_to_process = value,
      item_cbs_code_processed,
      initial_conversion_factor = Product_fraction,
      initial_value_processed = value_proc_raw,
      conversion_factor_scaling = scaling,
      final_conversion_factor = cf,
      final_value_processed = value_proc
    ) |>
    .add_reporting_polity_columns()
}

.prepare_cb_processing_for_cbs <- function(cb_processing) {
  # FABIO allocates substitutable beverage feedstocks with a separate
  # optimisation step. In this CBS-only pathway, using every candidate grain as
  # an unconditional beer process over-allocates beer to high-volume processing
  # items such as maize.
  cb_processing |>
    dplyr::filter(
      .data$item_cbs != "Beer" |
        .data$ProcessedItem %in% c("Barley and products", "Hops")
    )
}

# -- Processing calibration ----------------------------------------------------

.cbs_calibrate_processing <- function(cbs_raw) {
  cb_proc <- .prepare_cb_processing_for_cbs(whep::cb_processing)
  cbs_raw <- .proc_ensure_polity_key(cbs_raw)

  dt_raw <- data.table::setDT(as.list(cbs_raw))
  cbs_glob <- dt_raw[,
    .(value = base::sum(value, na.rm = TRUE)),
    by = c("year", "item_cbs", "element")
  ] |>
    .cbs_dt_to_tibble()

  processd_raw_glo <- .processed_raw(cbs_glob, cb_proc)

  processed_agg_glo <- .calibrate_global_scaling(
    processd_raw_glo,
    cbs_glob
  )

  cb_processing_glo <- .build_global_proc_coefs(
    cb_proc,
    processed_agg_glo
  )

  no_data_products <- processed_agg_glo |>
    dplyr::summarise(
      scaling_raw = sum(scaling_raw, na.rm = TRUE),
      .by = item_cbs
    ) |>
    dplyr::filter(scaling_raw == 0) |>
    dplyr::pull(item_cbs)

  processd_raw <- .processed_raw(cbs_raw, cb_processing_glo)

  corr_res <- .proc_correct_processed(
    processd_raw,
    cbs_raw,
    no_data_products = no_data_products
  )
  keep_agg <- c(
    "year",
    intersect(c("area", "area_code"), names(corr_res)),
    "polity_code",
    "element",
    "item_cbs"
  )
  vf <- as.double(corr_res[["value_final"]])
  vf[is.na(vf) | is.infinite(vf)] <- 0
  if (data.table::is.data.table(corr_res)) {
    processed_agg <- corr_res[, keep_agg, with = FALSE]
    data.table::set(processed_agg, j = "value", value = vf)
  } else {
    agg_list <- as.list(corr_res)[keep_agg]
    agg_list[["value"]] <- vf
    processed_agg <- tibble::new_tibble(agg_list, nrow = nrow(corr_res))
  }

  list(
    cb_processing_glo = cb_processing_glo,
    cbs_glob = cbs_glob,
    processd_raw = processd_raw,
    processed_agg = processed_agg,
    no_data_products = no_data_products
  )
}

.calibrate_global_scaling <- function(
  processd_raw_glo,
  cbs_glob
) {
  items <- whep::items_full

  processd_raw_glo |>
    dplyr::summarise(
      value_proc = sum(value_proc, na.rm = TRUE),
      .by = c(year, item_cbs, element)
    ) |>
    dplyr::left_join(
      cbs_glob,
      by = c("year", "item_cbs", "element")
    ) |>
    dplyr::mutate(scaling_raw = value / value_proc) |>
    dplyr::left_join(
      items |>
        dplyr::select(item_cbs, item_cbs_code, comm_group),
      by = "item_cbs"
    ) |>
    dplyr::filter(item_cbs != "Flour") |>
    dplyr::mutate(
      scaling = dplyr::if_else(
        comm_group == "Other processing residues" |
          is.na(scaling_raw),
        1,
        scaling_raw
      ),
      scaling = dplyr::if_else(
        year < 1961,
        NA_real_,
        scaling
      )
    ) |>
    fill_linear(
      scaling,
      time_col = year,
      .by = c("item_cbs")
    )
}

.build_global_proc_coefs <- function(
  cb_processing,
  processed_agg_glo
) {
  cb_processing |>
    dplyr::left_join(
      processed_agg_glo |>
        dplyr::select(year, item_cbs, scaling),
      by = "item_cbs",
      relationship = "many-to-many"
    ) |>
    dplyr::mutate(
      Product_fraction = Product_fraction * scaling
    ) |>
    dplyr::select(
      year,
      ProcessedItem,
      item_cbs,
      Product_fraction,
      Value_fraction
    ) |>
    dplyr::filter(!is.na(year))
}

# -- Add processed products ----------------------------------------------------

.cbs_add_processed <- function(
  cbs_raw,
  proc_result,
  years
) {
  items <- whep::items_full
  cbs_in <- .proc_ensure_polity_key(cbs_raw)
  proc_dt <- data.table::setDT(as.list(.proc_ensure_polity_key(
    proc_result$processed_agg
  )))

  if (anyDuplicated(items[["item_cbs"]]) == 0L) {
    p_idx <- match(proc_dt[["item_cbs"]], items[["item_cbs"]])
    data.table::set(
      proc_dt,
      j = "item_cbs_code",
      value = items[["item_cbs_code"]][p_idx]
    )
  } else {
    proc_dt <- tibble::as_tibble(proc_dt) |>
      dplyr::left_join(
        items |> dplyr::select(item_cbs, item_cbs_code),
        by = "item_cbs"
      ) |>
      as.list() |>
      data.table::setDT()
  }
  data.table::set(
    proc_dt,
    j = "source",
    value = rep("Processed", nrow(proc_dt))
  )

  obs_dt <- data.table::setDT(as.list(cbs_in))
  if (anyDuplicated(items[["item_cbs_code"]]) == 0L) {
    o_idx <- match(obs_dt[["item_cbs_code"]], items[["item_cbs_code"]])
    o_ok <- !is.na(o_idx) & items[["item_cbs"]][o_idx] == obs_dt[["item_cbs"]]
    grp_vec <- rep(NA_character_, nrow(obs_dt))
    grp_vec[o_ok] <- items[["group"]][o_idx[o_ok]]
    cond <- !(grp_vec == "Crop products" & obs_dt[["element"]] == "production")
    keep_obs <- !is.na(cond) & cond
    observed <- if (all(keep_obs)) obs_dt else obs_dt[which(keep_obs)]
  } else {
    observed <- cbs_in |>
      dplyr::left_join(
        items |> dplyr::select(item_cbs, item_cbs_code, group),
        by = c("item_cbs", "item_cbs_code")
      ) |>
      dplyr::filter(!(group == "Crop products" & element == "production"))
  }

  reconciled <- .resolve_processed_production(observed, proc_dt, items)
  rm(observed, proc_dt)

  out_dt <- data.table::rbindlist(
    list(
      data.table::setDT(as.list(reconciled$observed)),
      data.table::setDT(as.list(reconciled$processed))
    ),
    use.names = TRUE,
    fill = TRUE
  )
  rm(reconciled)
  keep_out <- out_dt[["year"]] %in%
    years &
    !is.na(out_dt[["polity_code"]]) &
    !is.na(out_dt[["element"]])
  if (rlang::has_name(cbs_raw, "area") && "area" %in% names(out_dt)) {
    keep_out <- keep_out & !is.na(out_dt[["area"]])
  }
  if (!all(keep_out)) {
    out_dt <- out_dt[which(keep_out)]
  }
  rm(keep_out)
  out_cols <- c(
    "year",
    intersect(c("area", "polity_code", "area_code"), names(out_dt)),
    "item_cbs",
    "item_cbs_code",
    "element",
    "source",
    "value",
    intersect("fao_flag", names(out_dt))
  )
  drop_cols <- setdiff(names(out_dt), out_cols)
  if (length(drop_cols) > 0L) {
    data.table::set(out_dt, j = drop_cols, value = NULL)
  }
  data.table::setcolorder(out_dt, out_cols)
  out_dt <- .proc_restore_polity_col(out_dt, cbs_raw)
  data.table::setDF(out_dt)
  attr(out_dt, ".internal.selfref") <- NULL
  whep_carry_access(tibble::as_tibble(out_dt), cbs_raw)
}

# Reconcile the read production of an item against the production the
# processing pathway supplies for it, so exactly one of the two survives per
# polity-year.
#
# Crop products need no reconciling: every one of them is a processing output,
# so `.cbs_add_processed()` drops their read production wholesale and the
# pathway is the only source. Butter is not (#757). FAOSTAT reports butter
# production from 1961, but milk's `processing` destiny — the milk churned
# into it — is reported only by the new FBS, from 2010. The pathway is
# therefore silent over most of the series, and a wholesale drop erases
# 1961-2009 butter (measured: world 2000 production 7.378 to 3.527 Mt).
#
# So a *positive* pathway estimate supersedes the read value, and a zero or
# absent one leaves the read value standing and is itself discarded. Keying on
# emptiness rather than existence matters because the old FBS records a trace
# of milk processing in some areas, which is enough to emit a butter row worth
# nothing and cancel the observed one.
.resolve_processed_production <- function(observed, processed, items) {
  obs_in <- .proc_ensure_polity_key(observed)
  proc_in <- .proc_ensure_polity_key(processed)
  obs_dt <- data.table::setDT(as.list(obs_in))
  proc_dt <- data.table::setDT(as.list(proc_in))

  derived <- unique(items[["item_cbs_code"]][
    !is.na(items[["group"]]) & items[["group"]] != "Crop products"
  ])

  sup_pos <- which(
    proc_dt[["element"]] == "production" &
      !is.na(proc_dt[["value"]]) &
      proc_dt[["value"]] > 0
  )
  obs_out <- obs_dt
  if (length(sup_pos) > 0L && nrow(obs_dt) > 0L) {
    sup_keys <- unique(
      proc_dt[sup_pos, c("year", "polity_code", "item_cbs_code"), with = FALSE]
    )
    sup_items <- unique(sup_keys[["item_cbs_code"]])
    cand <- which(
      obs_dt[["element"]] == "production" &
        obs_dt[["item_cbs_code"]] %in% sup_items
    )
    if (length(cand) > 0L) {
      hit <- .cbs_match_key_rows(
        sup_keys,
        obs_dt[cand, c("year", "polity_code", "item_cbs_code"), with = FALSE],
        c("year", "polity_code", "item_cbs_code")
      )
      drop_rows <- cand[!is.na(hit)]
      if (length(drop_rows) > 0L) {
        obs_out <- obs_dt[-drop_rows]
      }
    }
  }

  p_cond <- !(proc_dt[["item_cbs_code"]] %in%
    derived &
    proc_dt[["element"]] == "production" &
    proc_dt[["value"]] <= 0)
  keep_p <- !is.na(p_cond) & p_cond
  proc_out <- if (all(keep_p)) proc_dt else proc_dt[which(keep_p)]

  list(observed = obs_out, processed = proc_out)
}

# -- Redistribute non-processed ------------------------------------------------

# The treatments of a `processing` destiny whose item has no pathway in
# `cb_processing` -- no processed product for the mass to become (whep#781).
# Measured on a real 2010 build, 15.92 Mt over 25 items: raw sugar 10.10 Mt,
# coconut oil 0.99 Mt, poultry meat 0.61 Mt, onions 0.58 Mt, cottonseed oil
# 0.57 Mt, and twenty smaller ones.
#
# * `"other_uses"` (default) books it on `other_uses`, the destiny
#   `.cbs_reclassify_processing()` already gives the processing an item with a
#   pathway cannot turn into product, and one the IO core carries as final
#   demand. Food, feed and export stay as FAOSTAT reported them.
# * `"processing"` keeps FAOSTAT's row as a terminal destiny. Supply-use
#   still balances, but `.apply_leftovers()` (io_model.R) folds processing no
#   product consumes into IO `food`, so the IO sees it as food.
# * `"redistribute"` is the pre-whep#781 behaviour: the mass is split pro
#   rata over food, feed, other_uses and export. It inflates FAOSTAT's food
#   tonnage (coconut oil +58%, ricebran oil +45% at 2010), moves the export
#   share out of domestic supply. An item that books none of those four
#   destinies (or only zeros) has no share to split on, so its mass goes to
#   `other_uses` instead of vanishing (whep#179).
.cbs_unmatched_proc_choices <- function() {
  c("other_uses", "processing", "redistribute")
}

.cbs_redistribute_notprocessed <- function(
  cbs_raw2,
  processd_raw,
  src_lookup = NULL,
  unmatched_processing = .cbs_unmatched_proc_choices()
) {
  unmatched_processing <- rlang::arg_match(unmatched_processing)
  cbs_in <- .proc_ensure_polity_key(cbs_raw2)
  proc_in <- .proc_ensure_polity_key(processd_raw)

  dt_all <- data.table::setDT(as.list(cbs_in))
  carry_cols <- intersect(c("area", "area_code"), names(dt_all))
  core_cols <- c(
    "year",
    "polity_code",
    "item_cbs",
    "item_cbs_code",
    "element",
    "value"
  )
  geo_consistent <- TRUE
  if (length(carry_cols) > 0L && nrow(dt_all) > 0L) {
    geo_sub <- data.table::setDT(
      as.list(dt_all)[c("year", "polity_code", carry_cols)]
    )
    ok_p <- !is.na(geo_sub[["polity_code"]])
    u_geo <- unique(if (all(ok_p)) geo_sub else geo_sub[which(ok_p)])
    geo_consistent <- anyDuplicated(u_geo, by = c("year", "polity_code")) == 0L
  }

  # Items with processing but no matching processed products
  proc_keys <- unique(data.table::setDT(
    as.list(proc_in)[c("year", "polity_code", "processed_item")]
  ))
  data.table::setnames(proc_keys, "processed_item", "item_cbs")

  np_pos <- which(
    dt_all[["element"]] == "processing" &
      !is.na(dt_all[["value"]]) &
      dt_all[["value"]] > 0
  )
  np <- dt_all[
    np_pos,
    c("year", "polity_code", "item_cbs", "item_cbs_code", "value"),
    with = FALSE
  ]
  if (nrow(np) > 0L && nrow(proc_keys) > 0L) {
    np <- np[!proc_keys, on = c("year", "polity_code", "item_cbs")]
  }
  np <- .cbs_route_unmatched(np, dt_all, unmatched_processing)

  if (nrow(np) == 0L) {
    keep_cols <- if (geo_consistent) {
      c(
        "year",
        "polity_code",
        carry_cols,
        "item_cbs",
        "item_cbs_code",
        "element",
        "value"
      )
    } else {
      core_cols
    }
    out <- dt_all[, keep_cols, with = FALSE]
    if (!geo_consistent) {
      out <- .proc_carry_geo(out, cbs_in)
    }
    out <- .reclass_attach_source(out, cbs_in, src_lookup)
    return(whep_carry_access(
      .proc_restore_polity_col(out, cbs_raw2),
      cbs_raw2
    ))
  }

  np_keys <- unique(np[, c("year", "polity_code", "item_cbs"), with = FALSE])
  np_items <- unique(np_keys[["item_cbs"]])
  cand <- which(.chr_in(dt_all[["item_cbs"]], np_items))
  aff_idx <- integer(0L)
  if (length(cand) > 0L) {
    hit <- np_keys[
      dt_all[cand, c("year", "polity_code", "item_cbs"), with = FALSE],
      on = c("year", "polity_code", "item_cbs"),
      which = TRUE
    ]
    aff_idx <- cand[!is.na(hit)]
  }
  ok_mask <- rep.int(TRUE, nrow(dt_all))
  ok_mask[aff_idx] <- FALSE

  ok_cols <- if (geo_consistent) {
    c(
      "year",
      "polity_code",
      carry_cols,
      "item_cbs",
      "item_cbs_code",
      "element",
      "value"
    )
  } else {
    core_cols
  }
  ok <- dt_all[which(ok_mask), ok_cols, with = FALSE]
  affected <- dt_all[aff_idx, core_cols, with = FALSE]

  # Combine affected + redistributed, keeping only target balance elements.
  elem_cols <- c(
    "production",
    "export",
    "import",
    "stock_variation",
    "food",
    "feed",
    "seed",
    "other_uses"
  )
  grp5 <- c("year", "polity_code", "item_cbs", "item_cbs_code", "element")
  aff_el <- affected[["element"]]
  aff_keep <- !is.na(aff_el) & .chr_in(aff_el, elem_cols)
  aff_sub <- if (all(aff_keep)) affected else affected[which(aff_keep)]
  rm(affected)
  np_el <- np[["element"]]
  np_keep <- !is.na(np_el) & .chr_in(np_el, elem_cols)
  np_sub <- if (all(np_keep)) np else np[which(np_keep)]
  rm(np)

  if (
    anyDuplicated(aff_sub, by = grp5) == 0L &&
      anyDuplicated(np_sub, by = grp5) == 0L
  ) {
    a_val <- as.double(aff_sub[["value"]])
    if (anyNA(a_val)) {
      a_val[is.na(a_val)] <- 0
    }
    data.table::set(aff_sub, j = "value", value = a_val)
    if (nrow(np_sub) > 0L) {
      n_val <- as.double(np_sub[["value"]])
      if (anyNA(n_val)) {
        n_val[is.na(n_val)] <- 0
      }
      data.table::set(np_sub, j = "value", value = n_val)
      hit <- .cbs_match_key_rows(aff_sub, np_sub, grp5)
      is_hit <- !is.na(hit)
      if (any(is_hit)) {
        h_idx <- hit[is_hit]
        a_val[h_idx] <- a_val[h_idx] + n_val[is_hit]
        data.table::set(aff_sub, j = "value", value = a_val)
      }
      if (any(!is_hit)) {
        fixed <- data.table::rbindlist(
          list(aff_sub, np_sub[which(!is_hit), names(aff_sub), with = FALSE]),
          use.names = TRUE
        )
      } else {
        fixed <- aff_sub
      }
    } else {
      fixed <- aff_sub
    }
    rm(aff_sub, np_sub)
  } else {
    combined <- data.table::rbindlist(
      list(aff_sub, np_sub),
      use.names = TRUE,
      fill = TRUE
    )
    rm(aff_sub, np_sub)
    fixed <- .cbs_sum_exact_dt(combined, grp5)
    rm(combined)
  }

  # Recompute domestic_supply in long format (avoids dcast+melt overhead);
  # `fixed` already carries unique keys on `elem_cols` (excluding
  # `domestic_supply`), so binding `ds_new` needs no second aggregation pass.
  ds_rows <- which(
    .chr_in(fixed[["element"]], c("feed", "food", "seed", "other_uses"))
  )
  ds_new <- .cbs_sum_exact_dt(
    fixed[ds_rows],
    c("year", "polity_code", "item_cbs", "item_cbs_code")
  )
  data.table::set(
    ds_new,
    j = "element",
    value = rep("domestic_supply", nrow(ds_new))
  )
  fixed <- data.table::rbindlist(
    list(fixed, ds_new),
    use.names = TRUE
  )
  rm(ds_new)

  if (geo_consistent) {
    fixed <- .proc_carry_geo(fixed, cbs_in)
    out <- data.table::rbindlist(list(ok, fixed), use.names = TRUE)
    rm(ok, fixed)
  } else {
    out <- data.table::rbindlist(list(ok, fixed), use.names = TRUE)
    rm(ok, fixed)
    out <- .proc_carry_geo(out, cbs_in)
  }
  out <- .reclass_attach_source(out, cbs_in, src_lookup)
  whep_carry_access(.proc_restore_polity_col(out, cbs_raw2), cbs_raw2)
}

# Turn the unmatched `processing` rows `np` (no `element` column) into the
# destiny rows that replace them, per `.cbs_unmatched_proc_choices()`.
# An empty result leaves every key untouched, processing row included.
.cbs_route_unmatched <- function(np, dt, unmatched_processing) {
  if (unmatched_processing == "processing") {
    return(np[0L])
  }
  if (unmatched_processing == "other_uses") {
    data.table::set(np, j = "element", value = rep("other_uses", nrow(np)))
    return(np)
  }
  if (nrow(np) == 0L) {
    data.table::set(np, j = "element", value = character(0L))
    return(np)
  }
  # A destiny row with an NA value carries no share; keeping it would give it
  # an NA share that the fallback below turns into a second full copy of the
  # mass, on top of the shares of its siblings.
  np_items <- unique(np[["item_cbs"]])
  sh_pos <- which(
    dt[["item_cbs"]] %in%
      np_items &
      dt[["element"]] %in% c("food", "feed", "other_uses", "export") &
      !is.na(dt[["value"]])
  )
  shares <- dt[
    sh_pos,
    c("year", "polity_code", "item_cbs", "item_cbs_code", "element", "value"),
    with = FALSE
  ]
  shares[,
    total := sum(value),
    by = c("year", "polity_code", "item_cbs")
  ]
  shares <- shares[is.finite(shares[["total"]]) & shares[["total"]] > 0]
  data.table::set(
    shares,
    j = "share",
    value = shares[["value"]] / shares[["total"]]
  )
  shares <- shares[,
    c("year", "polity_code", "item_cbs", "item_cbs_code", "element", "share"),
    with = FALSE
  ]

  np <- merge(
    np,
    shares,
    by = c("year", "polity_code", "item_cbs", "item_cbs_code"),
    all.x = TRUE,
    sort = FALSE
  )
  # Declared assumption (#179): an item whose four destinies are absent or
  # sum to zero has no share to split on. Its mass goes to `other_uses`, the
  # default treatment's destiny, rather than vanishing through an NA share.
  miss_sh <- is.na(np[["share"]]) | is.na(np[["element"]])
  if (any(miss_sh)) {
    sh_v <- np[["share"]]
    el_v <- np[["element"]]
    sh_v[miss_sh] <- 1
    el_v[miss_sh] <- "other_uses"
    data.table::set(np, j = "share", value = sh_v)
    data.table::set(np, j = "element", value = el_v)
  }
  data.table::set(np, j = "value", value = np[["value"]] * np[["share"]])
  data.table::set(np, j = "share", value = NULL)
  np
}

# -- Second round of processed products ---------------------------------------

.cbs_second_processed_round <- function(
  cbs_raw5,
  proc_result,
  export_share_overflow = .cbs_export_overflow_choices(),
  export_share_basis = .cbs_export_basis_choices()
) {
  export_share_basis <- rlang::arg_match(
    export_share_basis,
    .cbs_export_basis_choices()
  )
  cbs_in <- .ensure_polity_key(cbs_raw5)
  proc_agg_in <- .ensure_polity_key(proc_result$processed_agg)

  cb_proc_glo <- proc_result$cb_processing_glo
  cbs_glob <- proc_result$cbs_glob
  export_glob <- .export_share_world(
    cbs_in,
    proc_result,
    export_share_basis
  )

  dt_cbs_in <- if (data.table::is.data.table(cbs_in)) {
    cbs_in
  } else {
    data.table::setDT(as.list(cbs_in))
  }
  proc_in <- dt_cbs_in[which(dt_cbs_in[["element"]] == "processing")]
  processd_raw2 <- .processed_raw(proc_in, cb_proc_glo)
  rm(proc_in)

  corr2 <- .proc_correct_processed(
    processd_raw2,
    cbs_in,
    no_data_products = proc_result$no_data_products
  )
  corr2_dt <- if (data.table::is.data.table(corr2)) {
    data.table::copy(corr2)
  } else {
    data.table::setDT(as.list(corr2))
  }
  pa_dt <- data.table::setDT(
    as.list(proc_agg_in)[c("year", "polity_code", "item_cbs", "value")]
  )
  pa_keys <- c("year", "polity_code", "item_cbs")
  if (anyDuplicated(pa_dt, by = pa_keys) == 0L) {
    pa_hit <- .cbs_match_key_rows(pa_dt, corr2_dt, pa_keys)
    v_old <- pa_dt[["value"]][pa_hit]
    keep_r2 <- is.na(v_old) &
      !is.na(corr2_dt[["value_proc"]]) &
      corr2_dt[["value_proc"]] != 0
    processed_agg_raw2 <- corr2_dt[which(keep_r2)]
    data.table::set(
      processed_agg_raw2,
      j = "value_final_old",
      value = rep(NA_real_, nrow(processed_agg_raw2))
    )
  } else {
    data.table::setnames(pa_dt, "value", "value_final_old")
    m2 <- merge(
      corr2_dt,
      pa_dt,
      by = pa_keys,
      all.x = TRUE,
      sort = FALSE,
      allow.cartesian = TRUE
    )
    keep_r2 <- is.na(m2[["value_final_old"]]) &
      !is.na(m2[["value_proc"]]) &
      m2[["value_proc"]] != 0
    processed_agg_raw2 <- m2[which(keep_r2)]
  }
  sr <- processed_agg_raw2[["scaling_raw"]]
  ssr <- processed_agg_raw2[["source_scaling_raw"]]
  sc <- data.table::fifelse(
    is.na(sr),
    1,
    data.table::fifelse(
      !is.na(ssr) & ssr == "Original",
      sr,
      data.table::fifelse(
        sr > 5,
        5,
        data.table::fifelse(sr < 0.2, 0.2, sr)
      )
    )
  )
  data.table::set(processed_agg_raw2, j = "scaling", value = sc)
  data.table::set(
    processed_agg_raw2,
    j = "value_final",
    value = processed_agg_raw2[["value_proc"]] * sc
  )

  processed_new_bal <- .build_new_processed_balance(
    processed_agg_raw2,
    cbs_glob,
    export_share_overflow = export_share_overflow,
    export_glob = export_glob
  )

  join_keys <- c(
    "year",
    "polity_code",
    "item_cbs",
    "item_cbs_code",
    "element"
  )

  # Add processed values to existing rows (keeps original source),
  # then append genuinely new groups — avoids grouped summarise + first().
  pnb_dt <- data.table::setDT(as.list(processed_new_bal))
  if (nrow(pnb_dt) == 0L) {
    out_empty <- if (data.table::is.data.table(cbs_in)) {
      tibble::as_tibble(data.table::copy(cbs_in))
    } else {
      tibble::as_tibble(cbs_in)
    }
    return(whep_carry_access(
      .proc_restore_polity_col(out_empty, cbs_raw5),
      cbs_raw5
    ))
  }
  if (anyDuplicated(pnb_dt, by = join_keys) == 0L) {
    cbs_dt <- if (data.table::is.data.table(cbs_in)) {
      data.table::copy(cbs_in)
    } else {
      data.table::setDT(as.list(cbs_in))
    }
    pnb_items <- unique(pnb_dt[["item_cbs_code"]])
    cand <- which(cbs_dt[["item_cbs_code"]] %in% pnb_items)
    matched_p <- integer(0L)
    if (length(cand) > 0L) {
      hit_c <- .cbs_match_key_rows(
        pnb_dt[, join_keys, with = FALSE],
        cbs_dt[cand, join_keys, with = FALSE],
        join_keys
      )
      ok <- which(!is.na(hit_c))
      if (length(ok) > 0L) {
        c_rows <- cand[ok]
        p_rows <- hit_c[ok]
        vals <- as.double(cbs_dt[["value"]])
        vals[c_rows] <- vals[c_rows] +
          data.table::fcoalesce(as.double(pnb_dt[["value"]][p_rows]), 0)
        data.table::set(cbs_dt, j = "value", value = vals)
        matched_p <- unique(p_rows)
      }
    }
    new_p <- if (length(matched_p) > 0L) pnb_dt[-matched_p] else pnb_dt
    if (nrow(new_p) > 0L) {
      data.table::set(
        new_p,
        j = "source",
        value = rep("Processed_round2", nrow(new_p))
      )
      out_dt <- data.table::rbindlist(
        list(cbs_dt, new_p),
        use.names = TRUE,
        fill = TRUE
      )
    } else {
      out_dt <- cbs_dt
    }
    out_dt <- .proc_restore_polity_col(out_dt, cbs_raw5)
    data.table::setDF(out_dt)
    attr(out_dt, ".internal.selfref") <- NULL
    return(whep_carry_access(tibble::as_tibble(out_dt), cbs_raw5))
  }

  dplyr::bind_rows(
    cbs_in |>
      dplyr::left_join(
        processed_new_bal |>
          dplyr::select(dplyr::all_of(join_keys), value_new = value),
        by = join_keys
      ) |>
      dplyr::mutate(
        value = value + dplyr::coalesce(value_new, 0)
      ) |>
      dplyr::select(-value_new),
    processed_new_bal |>
      dplyr::anti_join(cbs_in, by = join_keys) |>
      dplyr::mutate(source = "Processed_round2")
  ) |>
    .proc_restore_polity_col(cbs_raw5)
}

# -- Export share above one ---------------------------------------------------

# What to do with a newly processed product whose GLOBAL export share exceeds
# 1 (whep#1086), most conservative first.
#
# `export_share` is world `export / (production + import)` for the
# `(year, item_cbs)` key, taken from the world sheet `export_share_basis`
# names (whep#1143; before it, always `cbs_glob` -- the world aggregate of
# `cbs_raw` as it stood BEFORE `.cbs_add_processed()` ran). It is then
# multiplied by a country's newly created processed production, so a share
# above 1 books more export than that country produced and `domestic_supply`
# comes out negative.
#
# Measured on a real 1950-1965 build of `main` (2,012 keys): 77 shares exceed
# 1, reaching 443 for Soyabean Cake 1956. Two mechanisms, and a cap repairs
# neither:
#
# * 50 of the 77 have NO world production in the denominator at all. The oils
#   and cakes (Cottonseed Oil, Soyabean Oil and Cake, Oilseed Cakes Other,
#   Oilcrops Oil Other, Groundnut Cake and Oil, Sunflowerseed Oil, Rape and
#   Mustard Oil, Wine, Sugar (Raw Equivalent)) carry pre-1961 trade but no
#   production row, because the production of a processed product is exactly
#   what this round is about to create. Soyabean Cake 1956 is 886 kt of
#   world export over 2 kt of world import. The denominator excludes what
#   the numerator is being compared with, so 1 is not a meaningful bound
#   for these.
# * The other 27 do have one, and are the `historical-trade-exports` defect
#   of whep#1085: Tobacco (11 keys, 117 Mt of world export at 1951 against
#   2.5 Mt of world production), Cotton lint (7), Hops (6), Soyabeans (2) and
#   Fats, Animals, Raw (1). Those exports are not a tonnage and no conversion
#   factor recovers the true value.
#
# On 1950-1965 no share above 1 is applied. Every one of the 77 is pre-1961,
# and this function emits nothing before 1961: of the 44,675 rows
# `.correct_processed()` returns at 1950-1965, all 29,427 pre-1961 ones
# already carry a first-round value, so the `is.na(value_final_old)` filter
# leaves 2,637 rows at 1961-1965 only. The largest share actually applied is
# 0.319, and the round's output holds no negative value anywhere
# (production 19.79 Mt, export 2.52 Mt, domestic_supply 17.27 Mt).
#
# After 2013 they ARE applied (whep#1177, measured on a real 2011-2023 build
# of main at 18d6a20e, the first one the repaired faostat-cbs-new pin
# allowed). 65 keys exceed 1 there; the 5 the round has no row for
# (Miscellaneous 2020-2023, Abaca 2021) are not applied, and the other 60 --
# oilseed cakes and molasses, every year 2014-2023, largest Sesameseed Cake
# 2016 at 15.7 -- are. The round then books 51.06 Mt of export against
# 32.73 Mt of production on those keys: 2,297 rows of negative
# domestic_supply, -18.33 Mt. No negative domestic_supply survives into the
# finished balance, but the export does: "report" against "drop" moves 6,880
# final keys, 2.4-4.4 Mt of export a year and 33.6 Mt over 2014-2023, which
# "drop" books mostly as feed. The 2005-2015 build gives the same 12 keys for
# 2014-2015 with 7.01 Mt of export between the two policies. Why the share
# exceeds 1 for these keys is whep#1143: the step-4 world sheet carries no
# production for them from 2014 (the new FBS reports none), so the
# denominator is world import alone. Those figures are for
# `export_share_basis = "snapshot"`; see `.cbs_export_basis_choices()`.
#
# The -123.22 Mt of negative `production` whep#1086 cites is therefore not
# from here: that figure is whep#1065's, and `.resolve_historical_supply()`
# above attributes it to `.fill_historical_destinies()`.
#
# `method` is a policy, not an estimate. `"report"` is the default and is the
# behaviour every published build has had: the share is kept exactly as
# measured and is now named out loud. `"drop"` sets a violating share to
# `NA`, which `tidyr::replace_na()` then books as 0, so the key gets no
# export at all. `"abort"` refuses to build.
#
# There is deliberately no `"clamp"`, which is where this diverges from
# whep#980's `share_overflow`. There a destiny genuinely cannot exceed the
# supply it is apportioned from, so 1 is the true bound. Here 1 bounds a
# ratio whose denominator is incomplete for 50 of the 77 keys, and capping it
# would book a country's whole processed output as export -- an invented
# number rather than a corrected one, which is the same reasoning
# `.hist_trade_scale_choices()` gives for offering no clamp either.
.cbs_export_overflow_choices <- function() {
  c("report", "drop", "abort")
}

# Every `(year, item_cbs)` key whose world export exceeds the world
# `production + import` it is divided by, flagged with whether this round has
# a row for it -- an unapplied share cannot move a published number.
.export_shares_above_one <- function(shares, processed_agg_raw2) {
  applied <- processed_agg_raw2 |>
    dplyr::distinct(year, item_cbs) |>
    dplyr::mutate(applied = TRUE)

  shares |>
    dplyr::filter(!is.na(export_share), export_share > 1) |>
    dplyr::left_join(applied, by = c("year", "item_cbs")) |>
    dplyr::mutate(applied = tidyr::replace_na(applied, FALSE))
}

.report_export_overflow <- function(over, method) {
  if (nrow(over) == 0L) {
    return(invisible(over))
  }
  worst <- over |> dplyr::slice_max(export_share, n = 3L, with_ties = FALSE)
  # Interpolated outside the cli strings, as `.report_negative_supply()` does.
  worst_txt <- paste0(
    worst$item_cbs,
    " ",
    worst$year,
    " = ",
    round(worst$export_share, 2),
    "x world supply"
  )
  applied_txt <- paste0(sum(over$applied), " of ", nrow(over))
  bullets <- c(
    "!" = paste0(
      "{nrow(over)} global export share{?s} exceed{?s/} 1, so the world ",
      "exports more of that item than its world ",
      "{.field production + import}."
    ),
    "*" = "Largest: {.val {worst_txt}}.",
    "*" = paste0(
      "Applied to a newly processed product, whose ",
      "{.field domestic_supply} then comes out negative: ",
      "{.val {applied_txt}}."
    ),
    "i" = paste0(
      "{.arg export_share_overflow} is {.val {method}}; ",
      "{.val {setdiff(.cbs_export_overflow_choices(), method)}} also ",
      "selectable (whep#1086)."
    )
  )
  if (method == "abort") {
    cli::cli_abort(bullets, class = "whep_export_share_overflow")
  }
  cli::cli_warn(bullets, class = "whep_export_share_overflow")
  invisible(over)
}

.apply_export_overflow <- function(shares, over, method) {
  if (nrow(over) == 0L || method == "report") {
    return(shares)
  }
  shares |>
    dplyr::mutate(
      export_share = dplyr::if_else(
        !is.na(export_share) & export_share > 1,
        NA_real_,
        export_share
      )
    )
}

# -- Export share denominator (whep#1143) -------------------------------------

# Which world balance the second round's export share is read off.
#
# The round splits a country's newly created processed production `P` into
# `export = s * P` and `domestic_supply = P - s * P`, with `s` a world
# `export / (production + import)` ratio. The three bases differ only in
# which world sheet that ratio is taken from:
#
# * `"current"` (default) -- `cbs_raw5`, the balance the round runs on and
#   adds its rows to. It carries the processed production `.cbs_add_processed()`
#   created at step 5 and the trade `.cbs_impute_trade()` filled at step 7. It
#   is the self-consistent choice: the share that leaves the world export
#   share unchanged when the round adds `P` and books `s * P` of it as export
#   solves `s = (E + s * P) / (S + P)`, i.e. `s = E / S` with `E` and `S` the
#   world export and `production + import` the round starts from.
# * `"processed"` -- `cbs_raw2`, the step-5 balance: processed production
#   included, trade as read. It isolates the production fix from whatever
#   step 7 imputes, which matters for items the CBS carries no trade for
#   (DDGS, Sugarbeet pulp: share 0 here, 0.08-0.55 under `"current"`).
# * `"snapshot"` -- `proc_result$cbs_glob`, the step-4 balance, which is what
#   every build before whep#1143 used. It predates the processed production,
#   so for a processed product whose FAOSTAT production is absent (every one
#   before 1961, the oilseed cakes and molasses from 2014) the denominator is
#   world import alone and the share is not bounded by 1.
#
# The measured before/after is in `build_commodity_balances()`
# `export_share_basis`.
.cbs_export_basis_choices <- function() {
  c("current", "processed", "snapshot")
}

.export_share_world <- function(cbs_raw5, proc_result, basis) {
  switch(
    basis,
    current = .cbs_world_trade_supply(cbs_raw5),
    processed = proc_result$cbs_glob_processed %||%
      cli::cli_abort(
        "{.arg proc_result} carries no step-5 world sheet \\
        ({.field cbs_glob_processed}), which {.val processed} reads."
      ),
    snapshot = proc_result$cbs_glob
  )
}

# The world `production`, `import` and `export` of a balance, per
# `(year, item_cbs)`: everything an export share reads.
.cbs_world_trade_supply <- function(cbs) {
  dt <- if (data.table::is.data.table(cbs)) {
    cbs
  } else {
    data.table::setDT(as.list(cbs))
  }
  keep <- which(.chr_in(dt[["element"]], c("production", "import", "export")))
  sub <- dt[keep, c("year", "item_cbs", "element", "value"), with = FALSE]
  res <- .cbs_sum_exact_dt(sub, c("year", "item_cbs", "element"))
  whep_carry_access(.cbs_dt_to_tibble(res), cbs)
}

.build_new_processed_balance <- function(
  processed_agg_raw2,
  cbs_glob,
  export_share_overflow = .cbs_export_overflow_choices(),
  export_glob = cbs_glob
) {
  export_share_overflow <- rlang::arg_match(
    export_share_overflow,
    .cbs_export_overflow_choices()
  )
  items <- whep::items_full

  eg_dt <- if (data.table::is.data.table(export_glob)) {
    export_glob
  } else {
    data.table::setDT(as.list(export_glob))
  }
  eg_el <- eg_dt[["element"]]
  ga_dt <- .cbs_sum_exact_dt(
    eg_dt[which(.chr_in(eg_el, c("production", "import")))],
    c("year", "item_cbs"),
    val_col = "value"
  )
  data.table::setnames(ga_dt, "value", "gross_avail")
  exp_dt <- eg_dt[
    which(!is.na(eg_el) & eg_el == "export"),
    c("year", "item_cbs", "value"),
    with = FALSE
  ]
  if (anyDuplicated(exp_dt, by = c("year", "item_cbs")) == 0L) {
    e_hit <- .cbs_match_key_rows(exp_dt, ga_dt, c("year", "item_cbs"))
    export_share <- ga_dt
    data.table::set(
      export_share,
      j = "export_share",
      value = .cbs_safe_ratio(
        exp_dt[["value"]][e_hit],
        export_share[["gross_avail"]]
      )
    )
    data.table::set(export_share, j = "gross_avail", value = NULL)
  } else {
    data.table::setnames(exp_dt, "value", "export_val")
    export_share <- merge(
      ga_dt,
      exp_dt,
      by = c("year", "item_cbs"),
      all.x = TRUE,
      sort = FALSE,
      allow.cartesian = TRUE
    )
    data.table::set(
      export_share,
      j = "export_share",
      value = .cbs_safe_ratio(
        export_share[["export_val"]],
        export_share[["gross_avail"]]
      )
    )
    data.table::set(
      export_share,
      j = c("gross_avail", "export_val"),
      value = NULL
    )
  }
  export_share <- .cbs_dt_to_tibble(export_share)

  over <- .export_shares_above_one(export_share, processed_agg_raw2)
  .report_export_overflow(over, export_share_overflow)
  export_share <- .apply_export_overflow(
    export_share,
    over,
    export_share_overflow
  )

  cg_dt <- if (data.table::is.data.table(cbs_glob)) {
    cbs_glob
  } else {
    data.table::setDT(as.list(cbs_glob))
  }
  dest_sub <- cg_dt[
    which(.chr_in(cg_dt[["element"]], c("other_uses", "food", "feed"))),
    c("year", "item_cbs", "element", "value"),
    with = FALSE
  ]
  dest_tot <- .cbs_sum_exact_dt(dest_sub, c("year", "item_cbs"))
  d_hit <- .cbs_match_key_rows(dest_tot, dest_sub, c("year", "item_cbs"))
  dest_share_v <- .cbs_safe_ratio(
    dest_sub[["value"]],
    dest_tot[["value"]][d_hit]
  )
  keep_ds <- which(is.finite(dest_share_v))
  dest_shares <- data.table::setDT(list(
    year = dest_sub[["year"]][keep_ds],
    item_cbs = dest_sub[["item_cbs"]][keep_ds],
    element = dest_sub[["element"]][keep_ds],
    dest_share = dest_share_v[keep_ds]
  ))

  proc_in <- .ensure_polity_key(processed_agg_raw2)
  carry_cols <- intersect(c("area", "area_code"), names(proc_in))
  n_proc <- nrow(proc_in)
  base_id_cols <- c("year", carry_cols, "polity_code", "item_cbs")

  if (n_proc == 0L) {
    empty_l <- lapply(as.list(proc_in)[base_id_cols], function(x) x[0L])
    empty_l[["element"]] <- character(0L)
    empty_l[["value"]] <- numeric(0L)
    empty_l[["item_cbs_code"]] <- items[["item_cbs_code"]][0L]
    out_empty <- tibble::new_tibble(empty_l, nrow = 0L)
    return(whep_carry_access(
      .proc_restore_polity_col(out_empty, processed_agg_raw2),
      processed_agg_raw2
    ))
  }

  es_dt <- data.table::setDT(as.list(export_share))
  if (anyDuplicated(es_dt, by = c("year", "item_cbs")) == 0L) {
    es_hit <- .cbs_match_key_rows(es_dt, proc_in, c("year", "item_cbs"))
    es_v <- es_dt[["export_share"]][es_hit]
    es_v[is.na(es_v)] <- 0
    prod_v <- as.double(proc_in[["value_final"]])
    exp_v <- prod_v * es_v
    ds_v <- prod_v - exp_v
    base_src <- proc_in
  } else {
    b_dt <- data.table::setDT(c(
      as.list(proc_in)[base_id_cols],
      list(production = as.double(proc_in[["value_final"]]))
    ))
    base_src <- merge(
      b_dt,
      es_dt,
      by = c("year", "item_cbs"),
      all.x = TRUE,
      sort = FALSE,
      allow.cartesian = TRUE
    )
    es_v <- base_src[["export_share"]]
    es_v[is.na(es_v)] <- 0
    prod_v <- base_src[["production"]]
    exp_v <- prod_v * es_v
    ds_v <- prod_v - exp_v
  }

  nb <- nrow(base_src)
  idx3 <- rep(seq_len(nb), each = 3L)
  val3 <- double(3L * nb)
  val3[seq.int(1L, 3L * nb, by = 3L)] <- ds_v
  val3[seq.int(2L, 3L * nb, by = 3L)] <- prod_v
  val3[seq.int(3L, 3L * nb, by = 3L)] <- exp_v
  base_list <- lapply(as.list(base_src)[base_id_cols], function(x) x[idx3])
  base_list[["element"]] <- rep(
    c("domestic_supply", "production", "export"),
    times = nb
  )
  base_list[["value"]] <- val3
  base_dt <- data.table::setDT(base_list)

  ds_dt <- data.table::setDT(c(
    as.list(base_src)[base_id_cols],
    list(value = ds_v)
  ))
  # An `inner_join`, not a `left_join` (whep#1144).
  if (nrow(dest_shares) > 0L) {
    destiny_dt <- merge(
      ds_dt,
      dest_shares,
      by = c("year", "item_cbs"),
      all = FALSE,
      sort = FALSE,
      allow.cartesian = TRUE
    )
    data.table::set(
      destiny_dt,
      j = "value",
      value = destiny_dt[["value"]] * destiny_dt[["dest_share"]]
    )
    data.table::set(destiny_dt, j = "dest_share", value = NULL)
    data.table::setcolorder(destiny_dt, names(base_dt))
    out_dt <- data.table::rbindlist(list(base_dt, destiny_dt), use.names = TRUE)
  } else {
    out_dt <- base_dt
  }

  if (anyDuplicated(items[["item_cbs"]]) == 0L) {
    i_hit <- match(out_dt[["item_cbs"]], items[["item_cbs"]])
    data.table::set(
      out_dt,
      j = "item_cbs_code",
      value = items[["item_cbs_code"]][i_hit]
    )
  } else {
    it_dt <- data.table::setDT(as.list(items)[c("item_cbs", "item_cbs_code")])
    out_dt <- merge(
      out_dt,
      it_dt,
      by = "item_cbs",
      all.x = TRUE,
      sort = FALSE,
      allow.cartesian = TRUE
    )
  }

  out_tbl <- .cbs_dt_to_tibble(out_dt)
  whep_carry_access(
    .proc_restore_polity_col(out_tbl, processed_agg_raw2),
    processed_agg_raw2
  )
}

# -- Reclassify processing ----------------------------------------------------

.cbs_reclassify_processing <- function(
  cbs_raw6,
  cb_processing_glo,
  src_lookup = NULL
) {
  cbs_in <- .proc_ensure_polity_key(cbs_raw6)
  dt_cbs <- if (data.table::is.data.table(cbs_in)) {
    cbs_in
  } else {
    data.table::setDT(as.list(cbs_in))
  }
  carry_cols <- c("area", "area_code")

  proc_in <- dt_cbs[which(dt_cbs[["element"]] == "processing")]
  proc_base <- .processed_raw(proc_in, cb_processing_glo)
  reclass_nz <- .reclass_compute_deltas(proc_base, dt_cbs)
  out <- .reclass_apply_deltas(
    dt_cbs,
    reclass_nz,
    carry_cols,
    copy_on_full = data.table::is.data.table(cbs_raw6)
  )
  out <- .reclass_attach_source(out, cbs_in, src_lookup)

  drop_temp <- !rlang::has_name(cbs_raw6, "polity_code") &&
    rlang::has_name(cbs_raw6, "area_code") &&
    rlang::has_name(out, "polity_code")
  if (drop_temp) {
    data.table::set(out, j = "polity_code", value = NULL)
  }

  out_cols <- c(
    "year",
    intersect(c("area", "polity_code", "area_code"), names(out)),
    "item_cbs",
    "item_cbs_code",
    "element",
    "source",
    intersect("fao_flag", names(out)),
    "value"
  )
  data.table::setcolorder(out, out_cols)
  whep_carry_access(.cbs_dt_to_tibble(out), cbs_raw6)
}

.proc_ensure_polity_key <- function(df) {
  if (
    is.data.frame(df) &&
      rlang::has_name(df, "polity_code") &&
      (nrow(df) == 0L || !all(is.na(df[["polity_code"]])))
  ) {
    pc <- df[["polity_code"]]
    if (is.character(pc)) {
      .validate_polity_key_vec(unique(pc), "polity_code")
      return(df)
    }
  }
  .ensure_polity_key(df)
}

.reclass_compute_deltas <- function(proc_base, dt_cbs) {
  empty_res <- data.table::data.table(
    year = dt_cbs[["year"]][0L],
    polity_code = character(0L),
    item_cbs_code = dt_cbs[["item_cbs_code"]][0L],
    reclassified_value = numeric(0L)
  )
  if (nrow(proc_base) == 0L) {
    return(empty_res)
  }

  if (!data.table::is.data.table(proc_base)) {
    proc_base <- data.table::as.data.table(proc_base)
  }
  # Bit-exact 80-bit LDOUBLE accumulation preserves dplyr::summarise /
  # base::sum parity (no 1-ULP balance straddle) while vectorising size-1/2.
  proc_sum <- .cbs_sum_exact_dt(
    proc_base,
    c("polity_code", "year", "item_cbs", "element"),
    val_col = "value_proc"
  )
  prod_elems <- unique(proc_sum[["element"]])
  cbs_prod <- dt_cbs[
    which(.chr_in(dt_cbs[["element"]], prod_elems)),
    c("polity_code", "year", "item_cbs", "element", "value"),
    with = FALSE
  ]
  if (
    anyDuplicated(
      cbs_prod,
      by = c("polity_code", "year", "item_cbs", "element")
    ) ==
      0L
  ) {
    p_hit <- cbs_prod[
      proc_sum,
      on = c("polity_code", "year", "item_cbs", "element"),
      which = TRUE
    ]
    proc_scaling <- proc_sum
    data.table::set(
      proc_scaling,
      j = "value",
      value = cbs_prod[["value"]][p_hit]
    )
  } else {
    proc_scaling <- merge(
      proc_sum,
      cbs_prod,
      by = c("polity_code", "year", "item_cbs", "element"),
      all.x = TRUE,
      sort = FALSE,
      allow.cartesian = TRUE
    )
  }
  data.table::set(
    proc_scaling,
    j = "scaling",
    value = .cbs_safe_ratio(
      proc_scaling[["value"]],
      proc_scaling[["value_proc"]]
    )
  )

  data.table::setnames(proc_base, "value_proc", "value_proc_raw")
  if (
    anyDuplicated(proc_scaling, by = c("year", "polity_code", "item_cbs")) == 0L
  ) {
    s_hit <- proc_scaling[
      proc_base,
      on = c("year", "polity_code", "item_cbs"),
      which = TRUE
    ]
    proc_coefs_raw <- proc_base
    data.table::set(
      proc_coefs_raw,
      j = "scaling",
      value = proc_scaling[["scaling"]][s_hit]
    )
  } else {
    proc_coefs_raw <- merge(
      proc_base,
      proc_scaling[,
        c("year", "polity_code", "item_cbs", "scaling"),
        with = FALSE
      ],
      by = c("year", "polity_code", "item_cbs"),
      all.x = TRUE,
      sort = FALSE,
      allow.cartesian = TRUE
    )
  }
  val_v <- as.double(proc_coefs_raw[["value"]])
  cf_v <- proc_coefs_raw[["Product_fraction"]] * proc_coefs_raw[["scaling"]]
  vp_v <- val_v * cf_v
  keep_c <- !is.na(val_v) & !is.na(vp_v) & val_v != 0
  if (!any(keep_c)) {
    return(empty_res)
  }

  data.table::set(proc_coefs_raw, j = "value", value = val_v)
  data.table::set(proc_coefs_raw, j = "value_proc", value = vp_v)
  proc_coefs_raw <- proc_coefs_raw[keep_c]

  reclassify_proc <- .reclass_agg_proc_coefs(proc_coefs_raw)
  val_sc <- (reclassify_proc[["value_proc"]] /
    reclassify_proc[["value_proc_raw"]]) /
    0.3
  rv <- data.table::fifelse(
    val_sc < 1,
    reclassify_proc[["value"]] * (1 - val_sc),
    0
  )
  data.table::set(reclassify_proc, j = "reclassified_value", value = rv)

  reclass_agg <- .cbs_sum_exact_dt(
    reclassify_proc,
    c("year", "polity_code", "item_cbs_code"),
    val_col = "reclassified_value"
  )
  rv_agg <- reclass_agg[["reclassified_value"]]
  reclass_agg[which(!is.na(rv_agg) & rv_agg != 0)]
}

.reclass_match_keys <- function(cbs_work, reclass_nz) {
  if (
    !anyNA(reclass_nz[["year"]]) &&
      !anyNA(reclass_nz[["polity_code"]]) &&
      !anyNA(reclass_nz[["item_cbs_code"]])
  ) {
    ie <- .cbs_encode_key_pair(
      cbs_work[["item_cbs_code"]],
      reclass_nz[["item_cbs_code"]]
    )
    cand <- which(!is.na(ie$x))
    if (length(cand) == 0L) {
      return(integer(nrow(cbs_work)))
    }
    ye <- .cbs_encode_key_pair(cbs_work[["year"]][cand], reclass_nz[["year"]])
    pe <- .cbs_encode_key_pair(
      cbs_work[["polity_code"]][cand],
      reclass_nz[["polity_code"]]
    )
    dom <- as.double(ye$k) * as.double(pe$k) * as.double(ie$k)
    if (dom > 0 && dom <= 15000000) {
      r_slot <- (ye$y * pe$k + pe$y) * ie$k + ie$y + 1L
      c_slot <- (ye$x * pe$k + pe$x) * ie$k + ie$x[cand] + 1L
      lut <- integer(as.integer(dom))
      lut[r_slot] <- seq_len(nrow(reclass_nz))
      m_all <- integer(nrow(cbs_work))
      ok <- !is.na(c_slot)
      if (any(ok)) {
        m_all[cand[ok]] <- lut[c_slot[ok]]
      }
      return(m_all)
    }
  }
  hit <- reclass_nz[
    cbs_work[, c("year", "polity_code", "item_cbs_code"), with = FALSE],
    on = c("year", "polity_code", "item_cbs_code"),
    which = TRUE
  ]
  hit[is.na(hit)] <- 0L
  hit
}

.reclass_apply_deltas <- function(
  dt_cbs,
  reclass_nz,
  legacy_cols,
  copy_on_full = FALSE
) {
  keep_base <- c(
    "year",
    "polity_code",
    intersect(legacy_cols, names(dt_cbs)),
    "item_cbs",
    "item_cbs_code",
    "element",
    "value"
  )
  valid_el <- !is.na(dt_cbs[["element"]])
  cbs_work <- if (all(valid_el)) {
    data.table::setDT(as.list(dt_cbs)[keep_base])
  } else {
    dt_cbs[valid_el, keep_base, with = FALSE]
  }

  new_val <- as.double(cbs_work[["value"]])
  miss_parts <- list()

  if (nrow(reclass_nz) > 0L && nrow(cbs_work) > 0L) {
    m_all <- .reclass_match_keys(cbs_work, reclass_nz)
    hit_all <- which(m_all > 0L)
    if (length(hit_all) > 0L) {
      hit_j <- m_all[hit_all]
      hit_el <- cbs_work[["element"]][hit_all]
      rv <- reclass_nz[["reclassified_value"]]

      p_mask <- hit_el == "processing"
      o_mask <- hit_el == "other_uses"
      if (any(p_mask)) {
        p_rows <- hit_all[p_mask]
        new_val[p_rows] <- new_val[p_rows] - rv[hit_j[p_mask]]
      }
      if (any(o_mask)) {
        o_rows <- hit_all[o_mask]
        new_val[o_rows] <- new_val[o_rows] + rv[hit_j[o_mask]]
      }

      nr <- nrow(reclass_nz)
      has_proc <- logical(nr)
      has_oth <- logical(nr)
      if (any(p_mask)) {
        has_proc[hit_j[p_mask]] <- TRUE
      }
      if (any(o_mask)) {
        has_oth[hit_j[o_mask]] <- TRUE
      }
      need_any <- !has_proc | !has_oth
      if (any(need_any)) {
        sub_mask <- need_any[hit_j]
        sub_rows <- hit_all[sub_mask]
        sub_j <- hit_j[sub_mask]
        meta_cols <- setdiff(keep_base, c("element", "value"))
        cand <- cbs_work[sub_rows, meta_cols, with = FALSE]
        dedup_keep <- !duplicated(
          cand,
          by = c("year", "polity_code", "item_cbs", "item_cbs_code")
        )
        needed <- cand[dedup_keep]
        nk_j <- sub_j[dedup_keep]

        miss_map <- list(
          processing = list(mask = !has_proc[nk_j], sign = -1),
          other_uses = list(mask = !has_oth[nk_j], sign = 1)
        )
        for (el in names(miss_map)) {
          miss_i <- which(miss_map[[el]]$mask)
          if (length(miss_i) == 0L) {
            next
          }
          m_dt <- needed[miss_i]
          m_val <- miss_map[[el]]$sign * rv[nk_j[miss_i]]
          data.table::set(m_dt, j = "element", value = el)
          data.table::set(m_dt, j = "value", value = m_val)
          keep_m <- !is.na(m_val) & m_val != 0
          if ("area" %in% names(m_dt)) {
            keep_m <- keep_m & !is.na(m_dt[["area"]]) & m_dt[["area"]] != ""
          }
          if (any(keep_m)) {
            miss_parts[[el]] <- if (all(keep_m)) m_dt else m_dt[keep_m]
          }
        }
      }
    }
  }

  keep_out <- !is.na(new_val) & new_val != 0
  if ("area" %in% names(cbs_work)) {
    keep_out <- keep_out &
      !is.na(cbs_work[["area"]]) &
      cbs_work[["area"]] != ""
  }
  all_kept <- all(keep_out)
  if (all_kept) {
    out <- if (isTRUE(copy_on_full)) {
      data.table::copy(cbs_work)
    } else {
      data.table::setDT(as.list(cbs_work))
    }
    data.table::set(out, j = "value", value = new_val)
  } else {
    keep_i <- which(keep_out)
    out <- cbs_work[keep_i]
    data.table::set(out, j = "value", value = new_val[keep_i])
  }
  if (length(miss_parts) > 0L) {
    out <- data.table::rbindlist(c(list(out), miss_parts), use.names = TRUE)
  }
  out
}

.reclass_dense_src_idx <- function(out, src_in) {
  if (
    anyNA(src_in[["year"]]) ||
      anyNA(src_in[["polity_code"]]) ||
      anyNA(src_in[["item_cbs_code"]]) ||
      anyNA(src_in[["element"]])
  ) {
    return(NULL)
  }

  ye <- .cbs_encode_key_pair(out[["year"]], src_in[["year"]])
  pe <- .cbs_encode_key_pair(out[["polity_code"]], src_in[["polity_code"]])
  ie <- .cbs_encode_key_pair(out[["item_cbs_code"]], src_in[["item_cbs_code"]])
  dom <- as.double(ye$k) * as.double(pe$k) * as.double(ie$k)
  if (dom <= 0 || dom > 15000000) {
    return(NULL)
  }

  out_slot <- (ye$x * pe$k + pe$x) * ie$k + ie$x + 1L
  rhs_slot <- (ye$y * pe$k + pe$y) * ie$k + ie$y + 1L

  re_raw <- src_in[["element"]]
  re_chr <- if (is.factor(re_raw)) as.character(re_raw) else re_raw
  u_el <- unique(re_chr)
  n_el <- length(u_el)
  if (n_el == 0L) {
    return(rep(NA_integer_, nrow(out)))
  }

  re_id <- data.table::chmatch(re_chr, u_el)
  oe_raw <- out[["element"]]
  oe_chr <- if (is.factor(oe_raw)) as.character(oe_raw) else oe_raw
  oe_id <- data.table::chmatch(oe_chr, u_el, nomatch = 0L)

  lvls <- as.character(seq_len(n_el))
  r_by_el <- split.default(
    seq_len(nrow(src_in)),
    structure(re_id, levels = lvls, class = "factor")
  )
  keep_o <- which(oe_id > 0L)
  o_by_el <- split.default(
    keep_o,
    structure(oe_id[keep_o], levels = lvls, class = "factor")
  )

  lut <- integer(as.integer(dom))
  idx <- rep(NA_integer_, nrow(out))
  for (k in seq_len(n_el)) {
    o_rows <- o_by_el[[k]]
    r_rows <- r_by_el[[k]]
    if (length(o_rows) == 0L || length(r_rows) == 0L) {
      next
    }
    rs <- rhs_slot[r_rows]
    # Write in reverse so first occurrence wins, matching unique(by = by_cols).
    lut[rev(rs)] <- rev(r_rows)
    os <- out_slot[o_rows]
    ok <- !is.na(os)
    if (any(ok)) {
      h <- lut[os[ok]]
      h[h == 0L] <- NA_integer_
      idx[o_rows[ok]] <- h
    }
    lut[rs] <- 0L
  }
  idx
}

.reclass_attach_source <- function(out, cbs_in, src_lookup) {
  src_in <- if (is.null(src_lookup)) {
    cbs_in
  } else {
    .proc_ensure_polity_key(src_lookup)
  }
  has_flag <- "fao_flag" %in% names(src_in)

  if (nrow(out) == 0L) {
    data.table::set(out, j = "source", value = src_in[["source"]][0L])
    if (has_flag) {
      data.table::set(out, j = "fao_flag", value = src_in[["fao_flag"]][0L])
    }
    return(out)
  }
  if (nrow(src_in) == 0L) {
    na_idx <- rep(NA_integer_, nrow(out))
    data.table::set(out, j = "source", value = src_in[["source"]][na_idx])
    if (has_flag) {
      data.table::set(out, j = "fao_flag", value = src_in[["fao_flag"]][na_idx])
    }
    return(out)
  }

  idx <- .reclass_dense_src_idx(out, src_in)
  if (!is.null(idx)) {
    data.table::set(out, j = "source", value = src_in[["source"]][idx])
    if (has_flag) {
      data.table::set(out, j = "fao_flag", value = src_in[["fao_flag"]][idx])
    }
    return(out)
  }

  src_lut <- .proc_source_lookup(cbs_in, src_lookup)
  merge(
    out,
    src_lut,
    by = c("year", "polity_code", "item_cbs_code", "element"),
    all.x = TRUE,
    sort = FALSE
  )
}

# -- Polity boundary helpers for CBS processing -------------------------------

.proc_carry_geo <- function(out, src, cols = c("area", "area_code")) {
  carry <- setdiff(intersect(cols, names(src)), names(out))
  if (length(carry) == 0L) {
    return(out)
  }
  lut_all <- data.table::setDT(
    as.list(src)[c("year", "polity_code", carry)]
  )
  ok_p <- !is.na(lut_all[["polity_code"]])
  lut <- unique(
    if (all(ok_p)) lut_all else lut_all[which(ok_p)],
    by = c("year", "polity_code")
  )
  if (is.integer(out[["year"]])) {
    data.table::set(lut, j = "year", value = as.integer(lut[["year"]]))
  } else if (is.double(out[["year"]])) {
    data.table::set(lut, j = "year", value = as.double(lut[["year"]]))
  }
  if (data.table::is.data.table(out)) {
    hit <- .cbs_match_key_rows(lut, out, c("year", "polity_code"))
    out_dt <- data.table::copy(out)
    for (col in carry) {
      data.table::set(out_dt, j = col, value = lut[[col]][hit])
    }
    return(out_dt)
  }
  hit <- .cbs_match_key_rows(lut, out, c("year", "polity_code"))
  out_tbl <- out
  for (col in carry) {
    out_tbl[[col]] <- lut[[col]][hit]
  }
  out_tbl
}

.proc_restore_polity_col <- function(df, orig) {
  drop_temp <- !rlang::has_name(orig, "polity_code") &&
    rlang::has_name(orig, "area_code") &&
    rlang::has_name(df, "polity_code")
  if (!drop_temp) {
    return(df)
  }
  if (data.table::is.data.table(df)) {
    out <- data.table::copy(df)
    out[, polity_code := NULL]
    return(out)
  }
  dplyr::select(df, -"polity_code")
}

.proc_source_lookup <- function(df, src_lookup = NULL) {
  src_dt <- if (is.null(src_lookup)) {
    data.table::as.data.table(df)
  } else {
    data.table::as.data.table(.ensure_polity_key(src_lookup))
  }
  by_cols <- c("year", "polity_code", "item_cbs_code", "element")
  cols <- c(by_cols, "source", intersect("fao_flag", names(src_dt)))
  unique(src_dt[, cols, with = FALSE], by = by_cols)
}

# Run `.correct_processed()` keyed on `polity_code` while remaining compatible
# with legacy callers and unit-test mocks of `.correct_processed()`.
.proc_correct_processed <- function(
  processed_df,
  cbs,
  no_data_products = character()
) {
  proc_in <- .proc_swap_polity_slot(processed_df)
  cbs_in <- .proc_swap_polity_slot(cbs)
  res <- .correct_processed(
    proc_in,
    cbs_in,
    no_data_products = no_data_products
  )
  if (
    !rlang::has_name(res, "polity_code") &&
      rlang::has_name(res, "area_code") &&
      is.character(res[["area_code"]])
  ) {
    res <- dplyr::rename(res, polity_code = "area_code")
  } else {
    res <- .ensure_polity_key(res)
  }
  if (!rlang::has_name(cbs, "area") && rlang::has_name(res, "area")) {
    res <- dplyr::select(res, -"area")
  }
  .proc_carry_geo(res, cbs)
}

.proc_swap_polity_slot <- function(df) {
  out_list <- as.list(df)
  n <- nrow(df)
  if (n > 0L) {
    if (!"area" %in% names(out_list)) {
      out_list[["area"]] <- rep(NA_character_, n)
    }
    out_list[["area_code"]] <- as.character(out_list[["polity_code"]])
  } else {
    if (!"area" %in% names(out_list)) {
      out_list[["area"]] <- character(0L)
    }
    out_list[["area_code"]] <- character(0L)
  }
  data.table::setDT(out_list)
}

# Bit-exact grouped sum matching dplyr::summarise / base::sum (80-bit LDOUBLE)
# while vectorising size-1 and size-2 groups in C-speed R and grouping via
# vctrs::vec_group_id() in exact first-appearance order.
.cbs_sum_exact_dt <- function(
  dt,
  by_cols,
  val_col = "value",
  all_na_as_na = FALSE
) {
  n <- nrow(dt)
  if (n == 0L) {
    out <- if (data.table::is.data.table(dt)) {
      dt[0L, by_cols, with = FALSE]
    } else {
      data.table::setDT(lapply(as.list(dt)[by_cols], function(x) x[0L]))
    }
    data.table::set(out, j = val_col, value = numeric(0L))
    return(out)
  }
  key_df <- structure(
    as.list(dt)[by_cols],
    class = "data.frame",
    row.names = c(NA_integer_, -n)
  )
  gid <- vctrs::vec_group_id(key_df)
  ng <- attr(gid, "n")
  attributes(gid) <- NULL

  v <- as.double(dt[[val_col]])
  if (ng == n) {
    out <- if (data.table::is.data.table(dt)) {
      dt[, by_cols, with = FALSE]
    } else {
      data.table::setDT(as.list(dt)[by_cols])
    }
    if (!isTRUE(all_na_as_na) && anyNA(v)) {
      v[is.na(v)] <- 0
    }
    data.table::set(out, j = val_col, value = v)
    return(out)
  }

  u_loc <- integer(ng)
  u_loc[rev(gid)] <- seq.int(n, 1L, by = -1L)
  out_cols <- lapply(as.list(dt)[by_cols], function(x) x[u_loc])
  out <- data.table::setDT(out_cols)

  ok_idx <- which(!is.na(v))
  if (length(ok_idx) == 0L) {
    fill_v <- if (isTRUE(all_na_as_na)) NA_real_ else 0
    data.table::set(out, j = val_col, value = rep(fill_v, ng))
    return(out)
  }

  g_ok <- gid[ok_idx]
  v_ok <- v[ok_idx]
  cnt <- tabulate(g_ok, nbins = ng)
  s <- if (isTRUE(all_na_as_na)) rep(NA_real_, ng) else numeric(ng)
  c_of <- cnt[g_ok]

  m1 <- c_of == 1L
  if (any(m1)) {
    s[g_ok[m1]] <- v_ok[m1]
  }
  u2 <- which(cnt == 2L)
  if (length(u2) > 0L) {
    m2 <- c_of == 2L
    g2 <- g_ok[m2]
    v2 <- v_ok[m2]
    n2 <- length(g2)
    p1 <- integer(ng)
    p2 <- integer(ng)
    p2[g2] <- seq_len(n2)
    p1[rev(g2)] <- seq.int(n2, 1L, by = -1L)
    s[u2] <- v2[p1[u2]] + v2[p2[u2]]
  }
  u3 <- which(cnt >= 3L)
  if (length(u3) > 0L) {
    m3 <- c_of >= 3L
    g3 <- g_ok[m3]
    v3 <- v_ok[m3]
    lut <- integer(ng)
    lut[u3] <- seq_along(u3)
    f3 <- structure(
      lut[g3],
      levels = as.character(seq_along(u3)),
      class = "factor"
    )
    s[u3] <- vapply(
      split.default(v3, f3),
      base::sum,
      numeric(1L),
      USE.NAMES = FALSE
    )
  }
  data.table::set(out, j = val_col, value = s)
  out
}

.cbs_dt_to_tibble <- function(dt) {
  data.table::setDF(dt)
  attr(dt, ".internal.selfref") <- NULL
  tibble::new_tibble(dt, nrow = nrow(dt))
}

.reclass_agg_proc_coefs <- function(proc_coefs_raw) {
  by_cols <- c(
    "year",
    "polity_code",
    "processed_item",
    "item_cbs_code",
    "element"
  )
  n <- nrow(proc_coefs_raw)
  if (n == 0L) {
    out <- proc_coefs_raw[0L, by_cols, with = FALSE]
    data.table::set(out, j = "value", value = numeric(0L))
    data.table::set(out, j = "value_proc_raw", value = numeric(0L))
    data.table::set(out, j = "value_proc", value = numeric(0L))
    return(out)
  }
  key_df <- structure(
    as.list(proc_coefs_raw)[by_cols],
    class = "data.frame",
    row.names = c(NA_integer_, -n)
  )
  gid <- vctrs::vec_group_id(key_df)
  ng <- attr(gid, "n")
  attributes(gid) <- NULL

  v_in <- as.double(proc_coefs_raw[["value"]])
  v_raw <- as.double(proc_coefs_raw[["value_proc_raw"]])
  v_pr <- as.double(proc_coefs_raw[["value_proc"]])
  if (ng == n) {
    out <- proc_coefs_raw[, by_cols, with = FALSE]
    data.table::set(out, j = "value", value = v_in)
    data.table::set(out, j = "value_proc_raw", value = v_raw)
    data.table::set(out, j = "value_proc", value = v_pr)
    return(out)
  }

  u_loc <- integer(ng)
  u_loc[rev(gid)] <- seq.int(n, 1L, by = -1L)
  out <- data.table::setDT(
    lapply(as.list(proc_coefs_raw)[by_cols], function(x) x[u_loc])
  )

  cnt <- tabulate(gid, nbins = ng)
  c_of <- cnt[gid]
  m_val <- rep(NA_real_, ng)
  s_raw <- rep(NA_real_, ng)
  s_pr <- rep(NA_real_, ng)

  m1 <- c_of == 1L
  if (any(m1)) {
    g1 <- gid[m1]
    m_val[g1] <- v_in[m1]
    s_raw[g1] <- v_raw[m1]
    s_pr[g1] <- v_pr[m1]
  }
  u2 <- which(cnt == 2L)
  if (length(u2) > 0L) {
    m2 <- c_of == 2L
    g2 <- gid[m2]
    idx2 <- which(m2)
    n2 <- length(g2)
    p1 <- integer(ng)
    p2 <- integer(ng)
    p2[g2] <- idx2
    p1[rev(g2)] <- rev(idx2)
    i1 <- p1[u2]
    i2 <- p2[u2]
    m_val[u2] <- (v_in[i1] + v_in[i2]) / 2
    s_raw[u2] <- v_raw[i1] + v_raw[i2]
    s_pr[u2] <- v_pr[i1] + v_pr[i2]
  }
  u3 <- which(cnt >= 3L)
  if (length(u3) > 0L) {
    m3 <- c_of >= 3L
    g3 <- gid[m3]
    lut <- integer(ng)
    lut[u3] <- seq_along(u3)
    f3 <- structure(
      lut[g3],
      levels = as.character(seq_along(u3)),
      class = "factor"
    )
    m_val[u3] <- vapply(
      split.default(v_in[m3], f3),
      base::mean,
      numeric(1L),
      USE.NAMES = FALSE
    )
    s_raw[u3] <- vapply(
      split.default(v_raw[m3], f3),
      base::sum,
      numeric(1L),
      USE.NAMES = FALSE
    )
    s_pr[u3] <- vapply(
      split.default(v_pr[m3], f3),
      base::sum,
      numeric(1L),
      USE.NAMES = FALSE
    )
  }
  data.table::set(out, j = "value", value = m_val)
  data.table::set(out, j = "value_proc_raw", value = s_raw)
  data.table::set(out, j = "value_proc", value = s_pr)
  out
}
