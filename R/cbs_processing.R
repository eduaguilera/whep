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
  cbs <- .ensure_polity_key(cbs) |>
    .wide_cbs_to_long() |>
    .filter_years(years)

  cbs_glob <- cbs |>
    dplyr::summarise(
      value = sum(value, na.rm = TRUE),
      .by = c(year, item_cbs, element)
    )

  processd_raw_glo <- .processed_raw(cbs_glob, cb_proc)

  processed_agg_glo <- .calibrate_global_scaling(
    processd_raw_glo,
    cbs_glob
  )

  cb_processing_glo <- .build_global_proc_coefs(
    cb_proc,
    processed_agg_glo
  )

  proc_scaling <- cbs |>
    .processed_raw(cb_processing_glo) |>
    dplyr::summarise(
      value_proc = sum(value_proc, na.rm = TRUE),
      .by = c(polity_code, year, item_cbs, element)
    ) |>
    dplyr::left_join(
      cbs,
      by = c("polity_code", "year", "item_cbs", "element")
    ) |>
    dplyr::mutate(scaling = .cbs_safe_ratio(value, value_proc))

  cbs |>
    .processed_raw(cb_processing_glo) |>
    dplyr::rename(value_proc_raw = value_proc) |>
    dplyr::left_join(
      proc_scaling |>
        dplyr::select(
          year,
          polity_code,
          item_cbs,
          scaling
        ),
      by = c("year", "polity_code", "item_cbs")
    ) |>
    dplyr::mutate(
      cf = Product_fraction * scaling,
      value_proc = value * cf
    ) |>
    dplyr::filter(
      !is.na(value),
      !is.na(value_proc),
      value != 0
    ) |>
    .format_proc_output(orig = cbs_orig)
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
    tibble::as_tibble()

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

  processed_agg <- .proc_correct_processed(
    processd_raw,
    cbs_raw,
    no_data_products = no_data_products
  ) |>
    dplyr::select(
      year,
      dplyr::any_of(c("area", "area_code")),
      polity_code,
      element,
      item_cbs,
      value_final
    ) |>
    dplyr::rename(value = value_final) |>
    dplyr::mutate(
      value = dplyr::if_else(
        is.na(value) | is.infinite(value),
        0,
        value
      )
    )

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
  tibble::as_tibble(out_dt)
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
    u_geo <- unique(dt_all[
      !is.na(dt_all[["polity_code"]]),
      c("year", "polity_code", carry_cols),
      with = FALSE
    ])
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
    return(.proc_restore_polity_col(out, cbs_raw2))
  }

  np_keys <- unique(np[, c("year", "polity_code", "item_cbs"), with = FALSE])
  np_items <- unique(np_keys[["item_cbs"]])
  cand <- which(dt_all[["item_cbs"]] %in% np_items)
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

  # Combine affected + redistributed, aggregate
  combined <- data.table::rbindlist(
    list(affected, np),
    use.names = TRUE,
    fill = TRUE
  )
  rm(affected, np)
  fixed <- combined[
    !is.na(combined[["element"]]) & combined[["element"]] != "processing",
    .(value = base::sum(value, na.rm = TRUE)),
    by = c("year", "polity_code", "item_cbs", "item_cbs_code", "element")
  ]
  rm(combined)

  # Recompute domestic_supply in long format (avoids dcast+melt overhead)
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
  fixed <- fixed[fixed[["element"]] %in% elem_cols]
  ds_new <- fixed[
    fixed[["element"]] %in% c("feed", "food", "seed", "other_uses"),
    .(element = "domestic_supply", value = base::sum(value, na.rm = TRUE)),
    by = c("year", "polity_code", "item_cbs", "item_cbs_code")
  ]
  fixed <- data.table::rbindlist(
    list(fixed, ds_new),
    use.names = TRUE
  )
  rm(ds_new)
  fixed <- fixed[,
    .(value = base::sum(value, na.rm = TRUE)),
    by = c("year", "polity_code", "item_cbs", "item_cbs_code", "element")
  ]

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
  .proc_restore_polity_col(out, cbs_raw2)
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

  processd_raw2 <- .processed_raw(
    data.table::as.data.table(as.list(cbs_in)),
    cb_proc_glo
  )

  processed_agg_raw2 <- .proc_correct_processed(
    processd_raw2,
    cbs_in,
    no_data_products = proc_result$no_data_products
  ) |>
    dplyr::left_join(
      proc_agg_in |>
        dplyr::select(
          year,
          polity_code,
          item_cbs,
          value
        ) |>
        dplyr::rename(value_final_old = value),
      by = c("year", "polity_code", "item_cbs")
    ) |>
    dplyr::filter(
      is.na(value_final_old),
      value_proc != 0
    ) |>
    dplyr::mutate(
      scaling = dplyr::if_else(
        is.na(scaling_raw),
        1,
        dplyr::if_else(
          source_scaling_raw == "Original",
          scaling_raw,
          dplyr::if_else(
            scaling_raw > 5,
            5,
            dplyr::if_else(scaling_raw < 0.2, 0.2, scaling_raw)
          )
        )
      ),
      value_final = value_proc * scaling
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
    return(.proc_restore_polity_col(tibble::as_tibble(cbs_in), cbs_raw5))
  }
  if (anyDuplicated(pnb_dt, by = join_keys) == 0L) {
    cbs_dt <- data.table::setDT(as.list(cbs_in))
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
        vals[c_rows] <- vals[c_rows] + as.double(pnb_dt[["value"]][p_rows])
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
    return(tibble::as_tibble(out_dt))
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
  dt <- data.table::setDT(as.list(cbs))
  keep <- which(dt[["element"]] %in% c("production", "import", "export"))
  sub <- dt[keep, c("year", "item_cbs", "element", "value"), with = FALSE]
  res <- sub[,
    .(value = base::sum(value, na.rm = TRUE)),
    by = c("year", "item_cbs", "element")
  ]
  data.table::setDF(res)
  attr(res, ".internal.selfref") <- NULL
  tibble::as_tibble(res)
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

  export_share <- export_glob |>
    dplyr::filter(
      element %in% c("production", "import")
    ) |>
    dplyr::summarise(
      gross_avail = sum(value, na.rm = TRUE),
      .by = c(year, item_cbs)
    ) |>
    dplyr::left_join(
      export_glob |>
        dplyr::filter(element == "export") |>
        dplyr::rename(export_val = value) |>
        dplyr::select(-element),
      by = c("year", "item_cbs")
    ) |>
    dplyr::mutate(
      export_share = .cbs_safe_ratio(export_val, gross_avail)
    ) |>
    dplyr::select(year, item_cbs, export_share)

  over <- .export_shares_above_one(export_share, processed_agg_raw2)
  .report_export_overflow(over, export_share_overflow)
  export_share <- .apply_export_overflow(
    export_share,
    over,
    export_share_overflow
  )

  dest_shares <- cbs_glob |>
    dplyr::filter(
      element %in% c("other_uses", "food", "feed")
    ) |>
    dplyr::mutate(
      dest_share = value / sum(value, na.rm = TRUE),
      .by = c(year, item_cbs)
    ) |>
    dplyr::select(year, item_cbs, element, dest_share)

  proc_in <- .ensure_polity_key(processed_agg_raw2)
  carry_cols <- c("area", "area_code")

  base <- proc_in |>
    dplyr::rename(production = value_final) |>
    dplyr::select(
      year,
      dplyr::any_of(carry_cols),
      polity_code,
      item_cbs,
      production
    ) |>
    dplyr::left_join(
      export_share,
      by = c("year", "item_cbs")
    ) |>
    dplyr::mutate(
      export_share = tidyr::replace_na(
        export_share,
        0
      ),
      export = production * export_share,
      # The second place a domestic supply is computed without a floor
      # (whep#1065). `export_share` is a GLOBAL export / (production +
      # import) ratio and nothing bounds it at 1, so this supply can come out
      # negative, and from 2014 on it does (whep#1177): see
      # `.cbs_export_overflow_choices()` for the measurement and for what
      # each policy would do instead.
      domestic_supply = production - export
    ) |>
    dplyr::select(
      year,
      dplyr::any_of(carry_cols),
      polity_code,
      item_cbs,
      domestic_supply,
      production,
      export
    ) |>
    tidyr::pivot_longer(
      domestic_supply:export,
      names_to = "element",
      values_to = "value"
    )

  ds_vals <- base |>
    dplyr::filter(element == "domestic_supply") |>
    dplyr::select(-element)

  # An `inner_join`, not a `left_join` (whep#1144). `dest_shares` covers only
  # the `(year, item_cbs)` keys the world sheet books a `food`, `feed` or
  # `other_uses` on, and a by-product this round is about to create has none.
  # Measured on a real 1950-1965 build, a `left_join` emitted 294 of the 5,783
  # destiny rows with `element = NA` and `value = NA` -- DDGS (161), Soy hulls
  # (38), DDGS Barley (36), Brans (30) and Sugarbeet pulp (29), over 49 areas,
  # all at 1961-1965. A row with no element is not a balance row.
  #
  # The supply side of those keys is unaffected: `base` keeps their
  # `domestic_supply`, and `.fill_default_destiny()` books it on the item's
  # `default_destiny` (`Feed` for all five) at the final balance. That is
  # already where the published `feed` of these items comes from -- it equals
  # their `domestic_supply` to the tonne over the whole build.
  destiny_rows <- ds_vals |>
    dplyr::inner_join(
      dest_shares,
      by = c("year", "item_cbs")
    ) |>
    dplyr::mutate(value = value * dest_share) |>
    dplyr::select(-dest_share)

  dplyr::bind_rows(base, destiny_rows) |>
    dplyr::left_join(
      items |> dplyr::select(item_cbs, item_cbs_code),
      by = "item_cbs"
    ) |>
    .proc_restore_polity_col(processed_agg_raw2)
}

# -- Reclassify processing ----------------------------------------------------

.cbs_reclassify_processing <- function(
  cbs_raw6,
  cb_processing_glo,
  src_lookup = NULL
) {
  cbs_in <- .proc_ensure_polity_key(cbs_raw6)
  dt_cbs <- data.table::setDT(as.list(cbs_in))
  carry_cols <- c("area", "area_code")

  proc_in <- dt_cbs[element == "processing"]
  proc_base <- .processed_raw(proc_in, cb_processing_glo)
  reclass_nz <- .reclass_compute_deltas(proc_base, dt_cbs)
  out <- .reclass_apply_deltas(dt_cbs, reclass_nz, carry_cols)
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
  tibble::as_tibble(out)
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
  # base::sum / base::mean preserve R's 80-bit LDOUBLE accumulation order so
  # results stay bit-identical to dplyr::summarise (no 1-ULP balance straddle).
  proc_sum <- proc_base[,
    .(value_proc = base::sum(value_proc, na.rm = TRUE)),
    by = c("polity_code", "year", "item_cbs", "element")
  ]
  prod_elems <- unique(proc_sum[["element"]])
  cbs_prod <- dt_cbs[
    element %in% prod_elems,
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

  reclassify_proc <- proc_coefs_raw[,
    .(
      value = base::mean(value),
      value_proc_raw = base::sum(value_proc_raw),
      value_proc = base::sum(value_proc)
    ),
    by = c("year", "polity_code", "processed_item", "item_cbs_code", "element")
  ]
  val_sc <- (reclassify_proc[["value_proc"]] /
    reclassify_proc[["value_proc_raw"]]) /
    0.3
  rv <- data.table::fifelse(
    val_sc < 1,
    reclassify_proc[["value"]] * (1 - val_sc),
    0
  )
  data.table::set(reclassify_proc, j = "reclassified_value", value = rv)

  reclass_agg <- reclassify_proc[,
    .(reclassified_value = base::sum(reclassified_value, na.rm = TRUE)),
    by = c("year", "polity_code", "item_cbs_code")
  ]
  reclass_agg[!is.na(reclassified_value) & reclassified_value != 0]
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

.reclass_apply_deltas <- function(dt_cbs, reclass_nz, legacy_cols) {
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
    out <- data.table::setDT(as.list(cbs_work))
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
  lut <- data.table::as.data.table(
    as.list(src)[c("year", "polity_code", carry)]
  )
  lut <- unique(
    lut[!is.na(polity_code)],
    by = c("year", "polity_code")
  )
  if (is.integer(out[["year"]])) {
    data.table::set(lut, j = "year", value = as.integer(lut[["year"]]))
  } else if (is.double(out[["year"]])) {
    data.table::set(lut, j = "year", value = as.double(lut[["year"]]))
  }
  if (data.table::is.data.table(out)) {
    return(merge(
      out,
      lut,
      by = c("year", "polity_code"),
      all.x = TRUE,
      sort = FALSE
    ))
  }
  dplyr::left_join(
    out,
    tibble::as_tibble(lut),
    by = c("year", "polity_code")
  )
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
  dt <- data.table::as.data.table(as.list(df))
  if (nrow(dt) > 0L) {
    if (!"area" %in% names(dt)) {
      data.table::set(dt, j = "area", value = rep(NA_character_, nrow(dt)))
    }
    data.table::set(
      dt,
      j = "area_code",
      value = as.character(dt[["polity_code"]])
    )
  } else {
    if (!"area" %in% names(dt)) {
      data.table::set(dt, j = "area", value = character(0L))
    }
    data.table::set(dt, j = "area_code", value = character(0L))
  }
  dt
}
