# Diagnostic crop-composition audit for CBS item 2106 "Other crop residues"
# (whep#1501).
#
# Live default feed eligibility bars the whole of 2106 from granivores
# (Pigs and Poultry) because globally most of 2106 is fibrous stalks and cane
# trash (whep#1218, PR #1502). Roughly a fifth of 2106 feed dry matter
# globally -- and 39% to 98% in China, Viet Nam, Nigeria, the USA and EU-27 --
# comes from succulent root, tuber, sugar-beet and vegetable tops/vines.
#
# Reopening non-fibrous 2106 residues to pigs or poultry is a science decision
# that requires expert sign-off on species eligibility, digestibility and N
# content. This file is purely diagnostic and is never called by
# `get_feed_intake()` or `build_commodity_balances()`, so zero live published
# values change.

.residue_2106_subgroups <- function() {
  c(
    "oilseed_stalks",
    "sugar_cane_trash",
    "fibre_stalks",
    "spice_tobacco_stems",
    "root_tuber_tops",
    "sugar_beet_tops",
    "vegetable_residues",
    "herbaceous_fruit",
    "fodder_zero_recovery"
  )
}

# Classification of every herbaceous primary-crop `item_cbs_code` that
# `build_crop_residues()` (`.live_finalise_residues()`) routes to CBS item
# 2106 ("Other crop residues").
#
# - "fibrous": dry stalks, haulms, canes, bast-fibre stems and spice/tobacco
#   stems (typically 0.48-1.00 kg DM/kg FM, ~0.008-0.016 kg N/kg DM).
# - "non_fibrous": succulent root/tuber leaves and vines, sugar beet tops,
#   vegetable haulms and herbaceous fruit foliage (0.13-0.30 kg DM/kg FM,
#   ~0.015-0.029 kg N/kg DM).
# - `enters_cbs_feed`: FALSE for the four fodder-crop CBS codes (2000-2003)
#   whose Krausmann/Wirsenius recovery rate is 0 in every region, so their
#   residue stays 100% on soil and contributes 0 t to CBS 2106 `feed`.
.residue_2106_crop_classes <- function() {
  tibble::tribble(
    ~item_cbs_code_crop, ~residue_class, ~residue_subgroup,      ~enters_cbs_feed,
    # Oilseed stalks and haulms
    2552L,               "fibrous",      "oilseed_stalks",       TRUE,
    2555L,               "fibrous",      "oilseed_stalks",       TRUE,
    2557L,               "fibrous",      "oilseed_stalks",       TRUE,
    2558L,               "fibrous",      "oilseed_stalks",       TRUE,
    2561L,               "fibrous",      "oilseed_stalks",       TRUE,
    2570L,               "fibrous",      "oilseed_stalks",       TRUE,
    # Sugar cane tops and dry/green field trash
    2536L,               "fibrous",      "sugar_cane_trash",     TRUE,
    # Bast, leaf and seed-fibre crop stalks
    328L,                "fibrous",      "fibre_stalks",         TRUE,
    772L,                "fibrous",      "fibre_stalks",         TRUE,
    776L,                "fibrous",      "fibre_stalks",         TRUE,
    2661L,               "fibrous",      "fibre_stalks",         TRUE,
    2662L,               "fibrous",      "fibre_stalks",         TRUE,
    2663L,               "fibrous",      "fibre_stalks",         TRUE,
    2664L,               "fibrous",      "fibre_stalks",         TRUE,
    2665L,               "fibrous",      "fibre_stalks",         TRUE,
    2666L,               "fibrous",      "fibre_stalks",         TRUE,
    2667L,               "fibrous",      "fibre_stalks",         TRUE,
    # Spice, hop and tobacco stems
    677L,                "fibrous",      "spice_tobacco_stems",  TRUE,
    2640L,               "fibrous",      "spice_tobacco_stems",  TRUE,
    2641L,               "fibrous",      "spice_tobacco_stems",  TRUE,
    2642L,               "fibrous",      "spice_tobacco_stems",  TRUE,
    2645L,               "fibrous",      "spice_tobacco_stems",  TRUE,
    2671L,               "fibrous",      "spice_tobacco_stems",  TRUE,
    # Root and tuber leaves, tops and vines
    2531L,               "non_fibrous",  "root_tuber_tops",      TRUE,
    2532L,               "non_fibrous",  "root_tuber_tops",      TRUE,
    2533L,               "non_fibrous",  "root_tuber_tops",      TRUE,
    2534L,               "non_fibrous",  "root_tuber_tops",      TRUE,
    2535L,               "non_fibrous",  "root_tuber_tops",      TRUE,
    # Sugar beet tops and crowns
    2537L,               "non_fibrous",  "sugar_beet_tops",      TRUE,
    # Vegetable haulms, leaves and tops
    2601L,               "non_fibrous",  "vegetable_residues",   TRUE,
    2602L,               "non_fibrous",  "vegetable_residues",   TRUE,
    2605L,               "non_fibrous",  "vegetable_residues",   TRUE,
    # Herbaceous fruit foliage (Strawberries, item_prod_code 544)
    2625L,               "non_fibrous",  "herbaceous_fruit",     TRUE,
    # Fodder crops (0% recovery in residue_recovery.csv; 0 t enters CBS feed)
    2000L,               "fibrous",      "fodder_zero_recovery", FALSE,
    2001L,               "fibrous",      "fodder_zero_recovery", FALSE,
    2002L,               "non_fibrous",  "fodder_zero_recovery", FALSE,
    2003L,               "fibrous",      "fodder_zero_recovery", FALSE
  )
}

# Every herbaceous primary-crop CBS code that `.live_finalise_residues()` can
# route to item 2106 (excluding grass/fallow codes dropped by
# `.live_crop_prod_wide()`).
.residue_2106_source_crops <- function(items_prod = whep::items_prod_full) {
  ipf <- tibble::as_tibble(items_prod)
  grass <- c(3000L, 3002L, 3003L)
  keep <- ipf$group %in%
    "Primary crops" &
    !(ipf$Cat_1 %in% c("Cereals", "Pulses")) &
    !is.na(ipf$Herb_Woody) &
    ipf$Herb_Woody == "Herbaceous" &
    !is.na(ipf$item_cbs_code)
  codes <- unique(as.integer(ipf$item_cbs_code[keep]))
  sort(setdiff(codes, grass))
}

# Validate schema, vocabulary and 100% coverage of `.residue_2106_crop_classes()`
# against the herbaceous primary crops that route to 2106 in `items_prod_full`.
.check_residue_2106_classes <- function(
  classes = .residue_2106_crop_classes(),
  items_prod = whep::items_prod_full
) {
  req <- c(
    "item_cbs_code_crop",
    "residue_class",
    "residue_subgroup",
    "enters_cbs_feed"
  )
  if (!is.data.frame(classes) || !all(rlang::has_name(classes, req))) {
    missing_cols <- setdiff(req, names(classes))
    cli::cli_abort(
      "2106 crop classification table is missing required column{?s}:
       {.field {missing_cols}}.",
      class = "whep_residue_2106_invalid_class"
    )
  }
  codes <- as.integer(classes$item_cbs_code_crop)
  if (anyNA(codes) || anyDuplicated(codes) > 0L) {
    cli::cli_abort(
      "2106 crop classification table has missing or duplicate
       {.field item_cbs_code_crop} entries.",
      class = "whep_residue_2106_invalid_class"
    )
  }
  bad_cls <- is.na(classes$residue_class) |
    !(classes$residue_class %in% c("fibrous", "non_fibrous"))
  if (any(bad_cls)) {
    cli::cli_abort(
      "Invalid {.field residue_class} values in 2106 classification table:
       {.val {unique(classes$residue_class[bad_cls])}}.",
      class = "whep_residue_2106_invalid_class"
    )
  }
  valid_sub <- .residue_2106_subgroups()
  bad_sub <- is.na(classes$residue_subgroup) |
    !(classes$residue_subgroup %in% valid_sub)
  if (any(bad_sub)) {
    cli::cli_abort(
      "Invalid {.field residue_subgroup} values in 2106 classification table:
       {.val {unique(classes$residue_subgroup[bad_sub])}}.",
      class = "whep_residue_2106_invalid_class"
    )
  }
  if (!is.logical(classes$enters_cbs_feed) || anyNA(classes$enters_cbs_feed)) {
    cli::cli_abort(
      "{.field enters_cbs_feed} must be logical with no {.val NA} values.",
      class = "whep_residue_2106_invalid_class"
    )
  }
  expected <- .residue_2106_source_crops(items_prod)
  missing_crops <- setdiff(expected, codes)
  if (length(missing_crops) > 0L) {
    cli::cli_abort(
      c(
        "{length(missing_crops)} herbaceous crop{?s} routing to 2106 lack a
         fibrous/non-fibrous classification.",
        i = "Missing {.field item_cbs_code_crop}: {.val {missing_crops}}."
      ),
      class = "whep_residue_2106_unclassified"
    )
  }
  invisible(whep_carry_access(tibble::as_tibble(classes), classes, items_prod))
}

# Per `(year, polity_code)` dry-matter composition and non-fibrous share of
# item 2106 ("Other crop residues"). Mirrors `.residue_feed_kgdm()` (whep#1215)
# by running `.residue_recovered_split()` on `get_primary_residues()` output so
# every destiny (soil, CBS feed, available feed net of loss, other uses) uses
# the exact split that builds the CBS `feed` element.
.residue_2106_feed_shares <- function(
  residues,
  classes = .residue_2106_crop_classes(),
  unclassified = c("report", "abort"),
  feed_loss = "wirsenius"
) {
  unclassified <- rlang::arg_match(unclassified)
  feed_loss <- rlang::arg_match(feed_loss, .feed_loss_methods())
  split_tbl <- .prep_residue_2106_split(
    residues = residues,
    classes = classes,
    unclassified = unclassified,
    feed_loss = feed_loss
  )
  if (nrow(split_tbl) == 0L) {
    return(whep_carry_access(.empty_residue_2106_shares(), residues, classes))
  }
  out <- split_tbl |>
    dplyr::summarise(
      gross_dm_t = sum(.data$row_gross_dm_t, na.rm = TRUE),
      gross_fibrous_dm_t = sum(
        dplyr::if_else(
          .data$residue_class == "fibrous",
          .data$row_gross_dm_t,
          0
        ),
        na.rm = TRUE
      ),
      gross_non_fibrous_dm_t = sum(
        dplyr::if_else(
          .data$residue_class == "non_fibrous",
          .data$row_gross_dm_t,
          0
        ),
        na.rm = TRUE
      ),
      gross_unclassified_dm_t = sum(
        dplyr::if_else(
          .data$residue_class == "unclassified",
          .data$row_gross_dm_t,
          0
        ),
        na.rm = TRUE
      ),
      recovered_dm_t = sum(.data$row_rec_dm_t, na.rm = TRUE),
      soil_dm_t = sum(.data$row_soil_dm_t, na.rm = TRUE),
      other_uses_dm_t = sum(.data$row_other_dm_t, na.rm = TRUE),
      feed_dm_t = sum(.data$row_feed_dm_t, na.rm = TRUE),
      feed_fibrous_dm_t = sum(
        dplyr::if_else(
          .data$residue_class == "fibrous",
          .data$row_feed_dm_t,
          0
        ),
        na.rm = TRUE
      ),
      feed_non_fibrous_dm_t = sum(
        dplyr::if_else(
          .data$residue_class == "non_fibrous",
          .data$row_feed_dm_t,
          0
        ),
        na.rm = TRUE
      ),
      feed_unclassified_dm_t = sum(
        dplyr::if_else(
          .data$residue_class == "unclassified",
          .data$row_feed_dm_t,
          0
        ),
        na.rm = TRUE
      ),
      avail_feed_dm_t = sum(.data$row_avail_dm_t, na.rm = TRUE),
      avail_non_fibrous_dm_t = sum(
        dplyr::if_else(
          .data$residue_class == "non_fibrous",
          .data$row_avail_dm_t,
          0
        ),
        na.rm = TRUE
      ),
      .by = c("year", "polity_code")
    ) |>
    dplyr::mutate(
      non_fibrous_gross_share = dplyr::if_else(
        .data$gross_dm_t > 0,
        .data$gross_non_fibrous_dm_t / .data$gross_dm_t,
        NA_real_
      ),
      non_fibrous_feed_share = dplyr::if_else(
        .data$feed_dm_t > 0,
        .data$feed_non_fibrous_dm_t / .data$feed_dm_t,
        NA_real_
      )
    ) |>
    dplyr::arrange(.data$year, .data$polity_code)
  whep_carry_access(out, residues, classes)
}

# Annual crop-by-crop diagnostic breakdown of item 2106 ("Other crop residues")
# across all destinies and fibrous/non-fibrous classes.
.diagnose_residue_2106 <- function(
  residues,
  classes = .residue_2106_crop_classes(),
  unclassified = c("report", "abort"),
  feed_loss = "wirsenius"
) {
  unclassified <- rlang::arg_match(unclassified)
  feed_loss <- rlang::arg_match(feed_loss, .feed_loss_methods())
  split_tbl <- .prep_residue_2106_split(
    residues = residues,
    classes = classes,
    unclassified = unclassified,
    feed_loss = feed_loss
  )
  if (nrow(split_tbl) == 0L) {
    return(whep_carry_access(.empty_residue_2106_diag(), residues, classes))
  }
  out <- split_tbl |>
    dplyr::summarise(
      gross_fm_t = sum(.data$row_gross_fm_t, na.rm = TRUE),
      gross_dm_t = sum(.data$row_gross_dm_t, na.rm = TRUE),
      recovered_dm_t = sum(.data$row_rec_dm_t, na.rm = TRUE),
      soil_dm_t = sum(.data$row_soil_dm_t, na.rm = TRUE),
      feed_dm_t = sum(.data$row_feed_dm_t, na.rm = TRUE),
      avail_feed_dm_t = sum(.data$row_avail_dm_t, na.rm = TRUE),
      other_uses_dm_t = sum(.data$row_other_dm_t, na.rm = TRUE),
      .by = c(
        "year",
        "item_cbs_code_crop",
        "residue_class",
        "residue_subgroup"
      )
    ) |>
    dplyr::mutate(
      tot_gross = sum(.data$gross_dm_t, na.rm = TRUE),
      tot_feed = sum(.data$feed_dm_t, na.rm = TRUE),
      gross_share = dplyr::if_else(
        .data$tot_gross > 0,
        .data$gross_dm_t / .data$tot_gross,
        NA_real_
      ),
      feed_share = dplyr::if_else(
        .data$tot_feed > 0,
        .data$feed_dm_t / .data$tot_feed,
        NA_real_
      ),
      .by = "year"
    ) |>
    dplyr::select(-"tot_gross", -"tot_feed") |>
    dplyr::arrange(.data$year, dplyr::desc(.data$gross_dm_t))
  whep_carry_access(out, residues, classes)
}

.prep_residue_2106_split <- function(
  residues,
  classes,
  unclassified,
  feed_loss
) {
  if (!rlang::has_name(residues, "value_dm")) {
    cli::cli_abort(
      c(
        "The crop residues carry no {.field value_dm} column.",
        i = "Pass the output of {.fn get_primary_residues}."
      ),
      class = "whep_residue_no_dry_matter"
    )
  }
  req_cls <- c("item_cbs_code_crop", "residue_class", "residue_subgroup")
  if (!is.data.frame(classes) || !all(rlang::has_name(classes, req_cls))) {
    missing_cols <- setdiff(req_cls, names(classes))
    cli::cli_abort(
      "2106 crop classification table is missing required column{?s}:
       {.field {missing_cols}}.",
      class = "whep_residue_2106_invalid_class"
    )
  }
  cls <- tibble::as_tibble(classes) |>
    dplyr::mutate(item_cbs_code_crop = as.integer(.data$item_cbs_code_crop))
  if (
    anyNA(cls$item_cbs_code_crop) ||
      anyDuplicated(cls$item_cbs_code_crop) > 0L
  ) {
    cli::cli_abort(
      "2106 crop classification table has missing or duplicate
       {.field item_cbs_code_crop} entries.",
      class = "whep_residue_2106_invalid_class"
    )
  }
  bad_cls <- is.na(cls$residue_class) |
    !(cls$residue_class %in% c("fibrous", "non_fibrous"))
  if (any(bad_cls)) {
    cli::cli_abort(
      "Invalid {.field residue_class} values in 2106 classification table:
       {.val {unique(cls$residue_class[bad_cls])}}.",
      class = "whep_residue_2106_invalid_class"
    )
  }
  residues_norm <- .ensure_residue_dm_polity(residues)
  sub <- residues_norm |>
    dplyr::select(
      "year",
      "polity_code",
      "item_cbs_code_crop",
      "item_cbs_code_residue",
      "value",
      "value_dm"
    ) |>
    dplyr::filter(
      as.integer(.data$item_cbs_code_residue) == 2106L,
      !is.na(.data$polity_code),
      is.finite(.data$value),
      .data$value > 0,
      is.finite(.data$value_dm)
    )
  if (nrow(sub) == 0L) {
    return(whep_carry_access(tibble::tibble(), residues, classes))
  }
  loss_share <- .feed_loss_shares(2106L, method = feed_loss)[[1L]]
  split_tbl <- sub |>
    .residue_recovered_split(warn = FALSE) |>
    dplyr::mutate(
      year = as.integer(.data$year),
      polity_code = as.character(.data$polity_code),
      item_cbs_code_crop = as.integer(.data$item_cbs_code_crop),
      kgdm = .data$value_dm / .data$value,
      row_gross_fm_t = as.numeric(.data$value),
      row_gross_dm_t = as.numeric(.data$value_dm),
      feed_fm_t = as.numeric(.data$feed_dm_t),
      row_rec_dm_t = .data$recovered * .data$kgdm,
      row_soil_dm_t = (.data$value - .data$recovered) * .data$kgdm,
      row_feed_dm_t = .data$feed_fm_t * .data$kgdm,
      row_other_dm_t = (.data$recovered - .data$feed_fm_t) * .data$kgdm,
      row_avail_dm_t = .data$row_feed_dm_t * (1 - loss_share)
    ) |>
    dplyr::left_join(
      dplyr::select(
        cls,
        "item_cbs_code_crop",
        "residue_class",
        "residue_subgroup"
      ),
      by = "item_cbs_code_crop",
      relationship = "many-to-one"
    )
  whep_carry_access(
    .handle_unclassified_2106(split_tbl, unclassified = unclassified),
    residues,
    classes
  )
}

.handle_unclassified_2106 <- function(split_tbl, unclassified) {
  miss <- is.na(split_tbl$residue_class)
  if (!any(miss)) {
    return(split_tbl)
  }
  bad_codes <- sort(unique(split_tbl$item_cbs_code_crop[miss]))
  mass_mt <- round(sum(split_tbl$row_gross_dm_t[miss], na.rm = TRUE) / 1e6, 3)
  msg <- c(
    "!" = "{length(bad_codes)} crop code{?s} routing to 2106
       ({mass_mt} Mt DM) lack a fibrous/non-fibrous classification.",
    i = "Unclassified {.field item_cbs_code_crop}: {.val {bad_codes}}."
  )
  if (identical(unclassified, "abort")) {
    cli::cli_abort(msg, class = "whep_residue_2106_unclassified")
  }
  cli::cli_warn(msg, class = "whep_residue_2106_unclassified")
  split_tbl |>
    dplyr::mutate(
      residue_class = dplyr::coalesce(.data$residue_class, "unclassified"),
      residue_subgroup = dplyr::coalesce(.data$residue_subgroup, "unclassified")
    )
}

.empty_residue_2106_shares <- function() {
  tibble::tibble(
    year = integer(),
    polity_code = character(),
    gross_dm_t = double(),
    gross_fibrous_dm_t = double(),
    gross_non_fibrous_dm_t = double(),
    gross_unclassified_dm_t = double(),
    recovered_dm_t = double(),
    soil_dm_t = double(),
    other_uses_dm_t = double(),
    feed_dm_t = double(),
    feed_fibrous_dm_t = double(),
    feed_non_fibrous_dm_t = double(),
    feed_unclassified_dm_t = double(),
    avail_feed_dm_t = double(),
    avail_non_fibrous_dm_t = double(),
    non_fibrous_gross_share = double(),
    non_fibrous_feed_share = double()
  )
}

.empty_residue_2106_diag <- function() {
  tibble::tibble(
    year = integer(),
    item_cbs_code_crop = integer(),
    residue_class = character(),
    residue_subgroup = character(),
    gross_fm_t = double(),
    gross_dm_t = double(),
    recovered_dm_t = double(),
    soil_dm_t = double(),
    feed_dm_t = double(),
    avail_feed_dm_t = double(),
    other_uses_dm_t = double(),
    gross_share = double(),
    feed_share = double()
  )
}
