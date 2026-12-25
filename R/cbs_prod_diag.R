# Offline diagnostic for CBS production booked without primary production
# (whep#1623). Reports every `(year, territory, item_cbs_code)` row where the
# commodity balance sheet books positive `production` while primary production
# reports zero or absent tonnes, separating primary crops from legitimate
# CBS-only items (processed products, fish, residues, miscellaneous) and
# classifying the provenance mechanism behind each row without altering any
# published CBS value.

.cbs_diag_item_classes <- function() {
  c(
    "primary_crop",
    "primary_livestock",
    "processed_cbs",
    "fish_aquatic",
    "residue_fodder_wood",
    "live_or_additive",
    "other_cbs"
  )
}

# Classify each CBS item code into a mutually exclusive production-source class
# using the package item crosswalks.
.classify_cbs_prod_items <- function(
  items_full = whep::items_full,
  items_prod_full = whep::items_prod_full,
  cb_processing = whep::cb_processing
) {
  .check_columns(
    items_full,
    c("item_cbs_code", "item_cbs", "comm_group"),
    "items_full"
  )
  .check_columns(
    items_prod_full,
    c("item_cbs_code", "group"),
    "items_prod_full"
  )
  .check_columns(cb_processing, "ProcessedItem", "cb_processing")

  items_tbl <- .cbs_diag_as_tibble(items_full)
  prod_tbl <- .cbs_diag_as_tibble(items_prod_full)

  prod_flags <- prod_tbl |>
    dplyr::filter(!is.na(.data$item_cbs_code)) |>
    dplyr::mutate(item_cbs_code = as.integer(.data$item_cbs_code)) |>
    dplyr::summarise(
      has_primary_crop = any(.data$group == "Primary crops", na.rm = TRUE),
      has_livestock_primary = any(
        .data$group == "Livestock primary",
        na.rm = TRUE
      ),
      .by = "item_cbs_code"
    )

  proc_outputs <- unique(as.character(cb_processing$ProcessedItem))
  processed_groups <- c(
    "Vegetable oils",
    "Oil cakes",
    "Sugar, sweeteners",
    "Alcohol",
    "Ethanol",
    "Animal fats",
    "Other processing residues"
  )
  livestock_groups <- c(
    "Meat",
    "Milk",
    "Eggs",
    "Honey",
    "Hides, skins, wool"
  )
  residue_groups <- c(
    "Herbaceous crop residues",
    "Woody crop residues",
    "Fodder crops",
    "Grassland",
    "Temporary grassland",
    "Wood"
  )

  out <- items_tbl |>
    dplyr::filter(!is.na(.data$item_cbs_code)) |>
    dplyr::transmute(
      item_cbs_code = as.integer(.data$item_cbs_code),
      item_cbs = as.character(.data$item_cbs),
      comm_group = as.character(.data$comm_group)
    ) |>
    dplyr::distinct(.data$item_cbs_code, .keep_all = TRUE) |>
    dplyr::left_join(prod_flags, by = "item_cbs_code")

  has_crop <- dplyr::coalesce(out$has_primary_crop, FALSE)
  has_lvk <- dplyr::coalesce(out$has_livestock_primary, FALSE)
  is_proc <- out$item_cbs %in% proc_outputs
  cg <- out$comm_group
  is_proc_grp <- cg %in% processed_groups

  out$is_cb_proc_output <- is_proc
  out$item_class <- data.table::fcase(
    cg == "Fish"                           ,
    "fish_aquatic"                         ,
    cg %in% residue_groups                 ,
    "residue_fodder_wood"                  ,
    cg %in% c("Live animals", "Additives") ,
    "live_or_additive"                     ,
    cg %in% livestock_groups | has_lvk     ,
    "primary_livestock"                    ,
    has_crop & !is_proc_grp                ,
    "primary_crop"                         ,
    is_proc_grp | is_proc                  ,
    "processed_cbs"                        ,
    default = "other_cbs"
  )
  out <- dplyr::select(
    out,
    "item_cbs_code",
    "item_cbs",
    "comm_group",
    "item_class",
    "is_cb_proc_output"
  )
  whep_carry_access(
    .cbs_diag_as_tibble(out),
    items_full,
    items_prod_full,
    cb_processing
  )
}

# Diagnose CBS keys where positive production is booked despite zero or absent
# tonnes in primary production (whep#1623). Read-only diagnostic; alters no CBS
# value.
.diagnose_cbs_phantom_prod <- function(
  cbs,
  primary,
  items_full = whep::items_full,
  items_prod_full = whep::items_prod_full,
  cb_processing = whep::cb_processing,
  item_classes = "primary_crop",
  tol = 1e-9
) {
  .check_columns(
    cbs,
    c("year", "item_cbs_code", "element", "value"),
    "cbs"
  )
  .check_columns(
    primary,
    c("year", "item_cbs_code", "value"),
    "primary"
  )
  .cbs_diag_check_tol(tol)
  classes <- .cbs_diag_check_classes(item_classes)
  geo_col <- .cbs_diag_resolve_geo(cbs, primary)
  item_cls <- .classify_cbs_prod_items(
    items_full = items_full,
    items_prod_full = items_prod_full,
    cb_processing = cb_processing
  )

  cbs_norm <- .cbs_diag_norm_cbs(cbs, geo_col)
  prod_rows <- cbs_norm |>
    dplyr::filter(
      .data$element == "production",
      is.finite(.data$value)
    ) |>
    dplyr::summarise(
      cbs_prod_t = sum(.data$value),
      prod_source = .cbs_diag_first_chr(.data$source),
      prod_flag = .cbs_diag_first_chr(.data$fao_flag),
      .by = dplyr::all_of(c("year", geo_col, "item_cbs_code"))
    ) |>
    dplyr::filter(.data$cbs_prod_t > .env$tol)

  if (nrow(prod_rows) == 0L) {
    return(whep_carry_access(.cbs_diag_empty_result(geo_col), cbs, primary))
  }

  prim_agg <- .cbs_diag_agg_primary(primary, geo_col)
  join_keys <- c("year", geo_col, "item_cbs_code")

  flagged <- prod_rows |>
    dplyr::left_join(prim_agg, by = join_keys) |>
    dplyr::filter(
      is.na(.data$primary_prod_t) | .data$primary_prod_t <= .env$tol
    )

  if (nrow(flagged) == 0L) {
    return(whep_carry_access(.cbs_diag_empty_result(geo_col), cbs, primary))
  }

  flagged <- flagged |>
    dplyr::left_join(item_cls, by = "item_cbs_code") |>
    dplyr::mutate(
      item_class = dplyr::coalesce(.data$item_class, "other_cbs"),
      is_cb_proc_output = dplyr::coalesce(.data$is_cb_proc_output, FALSE)
    )
  flagged <- flagged[flagged$item_class %in% classes, , drop = FALSE]

  if (nrow(flagged) == 0L) {
    return(whep_carry_access(.cbs_diag_empty_result(geo_col), cbs, primary))
  }

  ctx <- .cbs_diag_sibling_context(cbs_norm, flagged, join_keys)

  out <- flagged |>
    dplyr::left_join(ctx, by = join_keys) |>
    dplyr::mutate(
      mechanism = .cbs_diag_classify_mech(
        prod_source = .data$prod_source,
        has_old_scaled = dplyr::coalesce(.data$has_old_scaled, FALSE),
        has_fbs_new = dplyr::coalesce(.data$has_fbs_new, FALSE),
        has_fbs_old = dplyr::coalesce(.data$has_fbs_old, FALSE),
        has_mean = dplyr::coalesce(.data$has_mean, FALSE),
        residuals = .data$residuals,
        year = .data$year,
        tol = .env$tol
      )
    ) |>
    dplyr::select(
      "year",
      dplyr::all_of(geo_col),
      "item_cbs_code",
      "item_cbs",
      "comm_group",
      "item_class",
      "is_cb_proc_output",
      "cbs_prod_t",
      "primary_prod_t",
      "prod_source",
      "prod_flag",
      "mechanism",
      "domestic_supply",
      "import",
      "export",
      "food",
      "stock_variation",
      "residuals",
      "balance_discrepancy"
    ) |>
    dplyr::arrange(
      dplyr::desc(.data$cbs_prod_t),
      .data$year,
      .data$item_cbs_code,
      .data[[geo_col]]
    )
  whep_carry_access(.cbs_diag_as_tibble(out), cbs, primary)
}

# Aggregate row-level phantom-production diagnostics by mechanism and by item.
.summarise_cbs_phantom_prod <- function(diag) {
  .check_columns(
    diag,
    c(
      "year",
      "item_cbs_code",
      "item_cbs",
      "item_class",
      "cbs_prod_t",
      "mechanism"
    ),
    "diag"
  )
  diag_tbl <- .cbs_diag_as_tibble(diag)
  if (!is.numeric(diag_tbl$year) || any(!is.finite(diag_tbl$year))) {
    cli::cli_abort(
      "{.field year} in {.arg diag} must contain finite values without
       {.code NA}.",
      class = "whep_invalid_cbs_diag_summary"
    )
  }
  if (!is.character(diag_tbl$mechanism) || anyNA(diag_tbl$mechanism)) {
    cli::cli_abort(
      "{.field mechanism} in {.arg diag} must be character without {.code NA}.",
      class = "whep_invalid_cbs_diag_summary"
    )
  }
  diag_era <- diag_tbl |>
    dplyr::mutate(
      era = dplyr::if_else(.data$year <= 2009L, "1961_2009", "2010_2023")
    )

  by_mechanism <- diag_era |>
    dplyr::summarise(
      n_rows = dplyr::n(),
      n_items = dplyr::n_distinct(.data$item_cbs_code),
      total_mt = sum(.data$cbs_prod_t, na.rm = TRUE) / 1e6,
      mt_1961_2009 = sum(
        .data$cbs_prod_t[.data$era == "1961_2009"],
        na.rm = TRUE
      ) /
        1e6,
      mt_2010_2023 = sum(
        .data$cbs_prod_t[.data$era == "2010_2023"],
        na.rm = TRUE
      ) /
        1e6,
      .by = c("item_class", "mechanism")
    ) |>
    dplyr::arrange(.data$item_class, dplyr::desc(.data$total_mt))

  by_item <- diag_era |>
    dplyr::summarise(
      n_rows = dplyr::n(),
      total_mt = sum(.data$cbs_prod_t, na.rm = TRUE) / 1e6,
      mt_1961_2009 = sum(
        .data$cbs_prod_t[.data$era == "1961_2009"],
        na.rm = TRUE
      ) /
        1e6,
      mt_2010_2023 = sum(
        .data$cbs_prod_t[.data$era == "2010_2023"],
        na.rm = TRUE
      ) /
        1e6,
      mt_prod_calc = sum(
        .data$cbs_prod_t[startsWith(.data$mechanism, "prod_calc")],
        na.rm = TRUE
      ) /
        1e6,
      mt_published_fbs = sum(
        .data$cbs_prod_t[!startsWith(.data$mechanism, "prod_calc")],
        na.rm = TRUE
      ) /
        1e6,
      .by = c("item_class", "item_cbs_code", "item_cbs")
    ) |>
    dplyr::arrange(.data$item_class, dplyr::desc(.data$total_mt))

  list(
    by_mechanism = whep_carry_access(.cbs_diag_as_tibble(by_mechanism), diag),
    by_item = whep_carry_access(.cbs_diag_as_tibble(by_item), diag)
  )
}

.cbs_diag_check_tol <- function(tol) {
  if (!is.numeric(tol) || length(tol) != 1L || !is.finite(tol) || tol < 0) {
    cli::cli_abort(
      "{.arg tol} must be a single finite non-negative number.",
      class = "whep_invalid_tolerance"
    )
  }
  invisible(tol)
}

.cbs_diag_check_classes <- function(item_classes) {
  valid <- .cbs_diag_item_classes()
  if (
    !is.character(item_classes) ||
      length(item_classes) == 0L ||
      anyNA(item_classes)
  ) {
    cli::cli_abort(
      "{.arg item_classes} must be a non-empty character vector.",
      class = "whep_invalid_item_classes"
    )
  }
  bad <- setdiff(item_classes, c("all", valid))
  if (length(bad) > 0L) {
    cli::cli_abort(
      c(
        "Unknown {.arg item_classes}: {.val {bad}}.",
        "i" = "Valid values are {.val {c('all', valid)}}."
      ),
      class = "whep_invalid_item_classes"
    )
  }
  if ("all" %in% item_classes) {
    return(valid)
  }
  unique(item_classes)
}

.cbs_diag_resolve_geo <- function(cbs, primary) {
  candidates <- c("reporting_polity_code", "polity_code", "area_code")
  shared <- intersect(candidates, intersect(names(cbs), names(primary)))
  if (length(shared) == 0L) {
    cli::cli_abort(
      c(
        "{.arg cbs} and {.arg primary} share no territorial key column.",
        "i" = "Expected a common column from {.val {candidates}}."
      ),
      class = "whep_cbs_diag_geo_mismatch"
    )
  }
  shared[[1L]]
}

.cbs_diag_coerce_geo <- function(x, geo_col) {
  if (identical(geo_col, "area_code")) as.integer(x) else as.character(x)
}

.cbs_diag_as_tibble <- function(x) {
  tibble::new_tibble(.subset(x, seq_along(x)), nrow = nrow(x))
}

.cbs_diag_norm_cbs <- function(cbs, geo_col) {
  out <- .cbs_diag_as_tibble(cbs)
  if (rlang::has_name(out, "unit")) {
    out <- dplyr::filter(out, .data$unit == "tonnes")
  }
  if (!rlang::has_name(out, "source")) {
    out$source <- NA_character_
  }
  if (!rlang::has_name(out, "fao_flag")) {
    out$fao_flag <- NA_character_
  }
  out[[geo_col]] <- .cbs_diag_coerce_geo(out[[geo_col]], geo_col)
  out |>
    dplyr::mutate(
      year = as.integer(.data$year),
      item_cbs_code = as.integer(.data$item_cbs_code),
      element = as.character(.data$element),
      value = as.double(.data$value),
      source = as.character(.data$source),
      fao_flag = as.character(.data$fao_flag)
    )
}

.cbs_diag_agg_primary <- function(primary, geo_col) {
  out <- .cbs_diag_as_tibble(primary)
  if (rlang::has_name(out, "unit")) {
    out <- dplyr::filter(out, .data$unit == "tonnes")
  }
  out[[geo_col]] <- .cbs_diag_coerce_geo(out[[geo_col]], geo_col)
  out |>
    dplyr::filter(!is.na(.data$item_cbs_code), !is.na(.data[[geo_col]])) |>
    dplyr::mutate(
      year = as.integer(.data$year),
      item_cbs_code = as.integer(.data$item_cbs_code),
      value = as.double(.data$value)
    ) |>
    dplyr::summarise(
      primary_prod_t = {
        fin <- .data$value[is.finite(.data$value)]
        if (length(fin) == 0L) NA_real_ else sum(fin)
      },
      .by = dplyr::all_of(c("year", geo_col, "item_cbs_code"))
    )
}

.cbs_diag_sibling_context <- function(cbs_norm, flagged, join_keys) {
  ctx_elems <- c(
    "domestic_supply",
    "import",
    "export",
    "food",
    "stock_variation",
    "residuals",
    "balance_discrepancy"
  )
  keys_tbl <- dplyr::distinct(flagged, dplyr::across(dplyr::all_of(join_keys)))
  sibs <- cbs_norm |>
    dplyr::semi_join(keys_tbl, by = join_keys) |>
    dplyr::filter(.data$element != "production")

  src_flags <- sibs |>
    dplyr::summarise(
      has_old_scaled = any(
        .data$source %in%
          c("FAOSTAT_FBS_Old_scaled", "FAOSTAT_FBS_Old_rebased"),
        na.rm = TRUE
      ),
      has_fbs_new = any(
        .data$source %in% c("FAOSTAT_FBS_New", "FAOSTAT_FBS_New_rebased"),
        na.rm = TRUE
      ),
      has_fbs_old = any(.data$source == "FAOSTAT_FBS_Old", na.rm = TRUE),
      has_mean = any(.data$source == "mean", na.rm = TRUE),
      .by = dplyr::all_of(join_keys)
    )

  vals_wide <- sibs |>
    dplyr::filter(.data$element %in% .env$ctx_elems) |>
    dplyr::summarise(
      value = {
        fin <- .data$value[is.finite(.data$value)]
        if (length(fin) == 0L) NA_real_ else sum(fin)
      },
      .by = dplyr::all_of(c(join_keys, "element"))
    ) |>
    tidyr::pivot_wider(
      id_cols = dplyr::all_of(join_keys),
      names_from = "element",
      values_from = "value"
    )

  proto <- stats::setNames(
    as.list(rep(NA_real_, length(ctx_elems))),
    ctx_elems
  )
  vals_wide <- ensure_columns(
    vals_wide,
    tibble::as_tibble(lapply(proto, function(x) x[0L]))
  )

  keys_tbl |>
    dplyr::left_join(src_flags, by = join_keys) |>
    dplyr::left_join(vals_wide, by = join_keys)
}

.cbs_diag_classify_mech <- function(
  prod_source,
  has_old_scaled,
  has_fbs_new,
  has_fbs_old,
  has_mean,
  residuals,
  year,
  tol
) {
  neg_res <- !is.na(residuals) & residuals < -tol
  na_src <- is.na(prod_source)
  data.table::fcase(
    prod_source %in% c("Processed", "Processed_round2")                     ,
    "processed_pipeline"                                                    ,
    prod_source %in% c("FAOSTAT_FBS_New", "FAOSTAT_FBS_New_rebased")        ,
    "fbs_new_published"                                                     ,
    prod_source %in% c("FAOSTAT_FBS_Old_scaled", "FAOSTAT_FBS_Old_rebased") ,
    "fbs_old_scaled_published"                                              ,
    prod_source == "FAOSTAT_FBS_Old"                                        ,
    "fbs_old_published"                                                     ,
    prod_source == "mean"                                                   ,
    "cbs_old_or_mean_published"                                             ,
    na_src & has_old_scaled                                                 ,
    "prod_calc_fbs_old_scaled"                                              ,
    na_src & neg_res & (has_fbs_new | year >= 2010L)                        ,
    "prod_calc_fbs_new_neg_residual"                                        ,
    na_src & has_fbs_new                                                    ,
    "prod_calc_fbs_new_other"                                               ,
    na_src & has_fbs_old                                                    ,
    "prod_calc_fbs_old_unscaled"                                            ,
    na_src & has_mean                                                       ,
    "prod_calc_cbs_nonfood"                                                 ,
    na_src                                                                  ,
    "prod_calc_other"                                                       ,
    default = paste0("other:", prod_source)
  )
}

.cbs_diag_first_chr <- function(x) {
  ok <- x[!is.na(x)]
  if (length(ok) == 0L) NA_character_ else ok[[1L]]
}

.cbs_diag_empty_result <- function(geo_col) {
  geo_vec <- if (identical(geo_col, "area_code")) integer() else character()
  out <- tibble::tibble(
    year = integer(),
    item_cbs_code = integer(),
    item_cbs = character(),
    comm_group = character(),
    item_class = character(),
    is_cb_proc_output = logical(),
    cbs_prod_t = double(),
    primary_prod_t = double(),
    prod_source = character(),
    prod_flag = character(),
    mechanism = character(),
    domestic_supply = double(),
    import = double(),
    export = double(),
    food = double(),
    stock_variation = double(),
    residuals = double(),
    balance_discrepancy = double()
  )
  out[[geo_col]] <- geo_vec
  dplyr::select(
    out,
    "year",
    dplyr::all_of(geo_col),
    dplyr::everything()
  )
}
