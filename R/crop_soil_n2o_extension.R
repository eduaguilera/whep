#' Build the crop/soil N2O extension.
#'
#' @description
#' Estimate IPCC 2019 Tier 1 nitrous-oxide emissions from nitrogen applied to
#' managed soils, as a footprint extension keyed by `(year, polity_code,
#' item_cbs_code)` in kilograms of carbon-dioxide equivalent (CO2e). This is the
#' soil-N2O analogue of [build_livestock_ghg_extension()] and feeds
#' [build_footprint()] / [compute_footprint()] the same way.
#'
#' Three nitrogen inputs to soil are included:
#' - **Synthetic fertiliser** (F_SN): FAOSTAT reports it only as a country total
#'   (tonnes N per polity per year), so it is allocated to crops by the
#'   Coello 2025 rate-weighted, FAOSTAT-conserving crop share (default; the
#'   national total is preserved), or by harvested-area share when
#'   `synthetic_method = "area_share"`.
#' - **Applied manure** (F_ON): FAOSTAT "Manure applied to soils (N content)"
#'   country total, allocated to crops by harvested area (Coello is a
#'   synthetic-N rate basis only).
#' - **Crop residues** (F_CR): the dry matter of above-ground residues returned
#'   to soil (`value_dm` from [get_primary_residues()], net of the removed
#'   fraction) times the crop's residue nitrogen content (IPCC 2019 Table
#'   11.1a).
#'
#' Both country totals are read under raw FAOSTAT `Area Code` values and
#' resolved through [polity_area_crosswalk] before they are split to crops,
#' keeping every reporting area unfolded at native `polity_code` resolution
#' (Policies 2 & 3).
#' FAOSTAT rows that are not territories carry no polity and are
#' dropped: 5000 "World", the continent, region, EU-27, OECD and income-group
#' rollups, and the "China" aggregate 351, which overlaps 41/96/128/214. This
#' is a documented exception rather than a coverage gap, since a rollup has no
#' crop shares of its own and would double count its members.
#'
#' N2O is then estimated with IPCC 2019 Refinement (Vol 4, Ch 11) Tier 1
#' factors (climate-aggregated): direct `EF1 = 0.010`; indirect via
#' volatilisation `EF4 = 0.010` applied to the volatilised fraction
#' (`FracGASF = 0.11` for synthetic, `FracGASM = 0.21` for manure; crop residues
#' do not volatilise, Eq 11.9); indirect via leaching `FracLEACH = 0.24` times
#' `EF5 = 0.011`. N2O-N is converted to N2O by 44/28 and to CO2e with the chosen
#' GWP100.
#'
#' Manure deposited by grazing animals (F_PRP) is left out on purpose, not
#' pending: [build_livestock_ghg_extension()] already prices it, direct at
#' EF3PRP and indirect at FracGASM and FracLEACH-(H), and the two extensions
#' are summed in the GHG footprint, so adding it here would count it twice
#' (whep#1524). The livestock chain reports that part apart as
#' `manure_n2o_direct_pasture` and `manure_n2o_indirect_pasture` (see
#' [calculate_manure_emissions()]). Below-ground residue N is a further Tier 1
#' input not yet included.
#'
#' @param gwp 100-year global warming potential standard for N2O, `"ar6"`
#'   (default, 273), `"ar5"` (265) or `"ar4"` (298).
#' @param residue_removed_frac Fraction of above-ground crop residue removed
#'   from the field (for feed, fuel or construction) and therefore not returned
#'   to soil. Defaults to `0.45`, a global mid-range value; country-specific
#'   removal (`gleam_fracremove`) is a future refinement.
#' @param synthetic_method Synthetic-N crop allocation method, `"coello"` or
#'   `"area_share"`. When `NULL` (default), uses
#'   `data$synthetic_method %||% "coello"` for backwards compatibility.
#' @param data Optional named list of pre-loaded inputs to avoid remote reads:
#'   `primary_prod` ([get_primary_production()], for harvested area),
#'   `fertilizer` (the `faostat-fertilizer-nutrients` pin), `manure` (the
#'   `faostat-emissions-livestock` pin) and `primary_residues`
#'   ([get_primary_residues()]). Each falls back to its reader when absent.
#'   `synthetic_method` selects the synthetic-N crop split, `"coello"`
#'   (default; Coello 2025 rate-weighted, FAOSTAT-conserving) or
#'   `"area_share"`; `coello_rates` overrides the rate table (shaped like
#'   [coello_synthetic_n]), defaulting to `whep::coello_synthetic_n`.
#' @param example If `TRUE`, return a small fixture instead of reading remote
#'   data. Defaults to `FALSE`.
#'
#' @return A tibble with columns `year`, `polity_code`, `item_cbs_code`,
#'   `impact_u` (soil N2O in kilograms CO2e) and `method_soil_n2o`, plus
#'   `method_synthetic`, `method_residue_n` (which residue-N source fed the
#'   row: `ipcc_2019_table_11_1a`, or `generic_default_0.008` for crops the
#'   table does not list) and the polity columns below.
#'
#' @inheritSection whep_polity_columns Polity columns
#'
#' @export
#'
#' @examples
#' build_crop_soil_n2o_extension(example = TRUE)
build_crop_soil_n2o_extension <- function(
  gwp = c("ar6", "ar5", "ar4"),
  residue_removed_frac = 0.45,
  synthetic_method = NULL,
  data = list(),
  example = FALSE
) {
  gwp <- match.arg(gwp)
  .check_removed_frac(residue_removed_frac)
  if (isTRUE(example)) {
    return(.example_soil_n2o_extension())
  }
  method_synth <- synthetic_method %||% data$synthetic_method %||% "coello"
  method_synth <- rlang::arg_match(
    method_synth,
    c("coello", "area_share"),
    error_arg = "synthetic_method"
  )

  primary_prod <- if (is.null(data$primary_prod)) {
    get_primary_production()
  } else {
    data$primary_prod
  }
  fertilizer <- if (is.null(data$fertilizer)) {
    whep_read_file("faostat-fertilizer-nutrients")
  } else {
    data$fertilizer
  }
  manure <- if (is.null(data$manure)) {
    whep_read_file("faostat-emissions-livestock")
  } else {
    data$manure
  }
  primary_residues <- if (is.null(data$primary_residues)) {
    get_primary_residues()
  } else {
    data$primary_residues
  }

  primary_prod_in <- primary_prod
  primary_residues_in <- primary_residues
  primary_prod <- .ensure_polity_key(primary_prod)
  primary_residues <- .ensure_polity_key(primary_residues)

  area_ha <- .crop_area_ha_polity(primary_prod)
  area_shares <- .cnwp_area_shares_from_ha(area_ha)
  synth_shares <- .cnwp_synth_shares_from_ha(
    area_ha,
    method_synth,
    data$coello_rates,
    area_shares = area_shares
  )
  synthetic <- .synthetic_n_inputs(fertilizer, synth_shares)
  manure_n <- .manure_n_inputs(manure, area_shares)
  residue <- .residue_n_inputs(primary_residues, residue_removed_frac)
  out <- .soil_n2o_co2e(synthetic, manure_n, residue, gwp)

  whep_carry_access(
    .attach_polity_label_meta(out),
    primary_prod_in,
    fertilizer,
    manure,
    primary_residues_in,
    data$coello_rates
  )
}

# Synthetic fertiliser N (tonnes N) per crop: polity total split by share.
.synthetic_n_inputs <- function(fertilizer, shares) {
  country_n <- .synthetic_n_polity(fertilizer)
  if (nrow(shares) == 0L || nrow(country_n) == 0L) {
    return(tibble::tibble(
      year = shares$year[0L],
      polity_code = character(),
      item_cbs_code = shares$item_cbs_code[0L],
      n_t = numeric(),
      method_synthetic = character()
    ))
  }
  s_dt <- data.table::data.table(
    year = as.integer(shares$year),
    polity_code = as.character(shares$polity_code),
    item_cbs_code = shares$item_cbs_code,
    area_share = shares$area_share,
    method_synthetic = shares$method_synthetic
  )
  c_dt <- data.table::data.table(
    year = as.integer(country_n$year),
    polity_code = as.character(country_n$polity_code),
    synthetic_n_t = country_n$synthetic_n_t
  )
  joined <- c_dt[
    s_dt,
    on = c("year", "polity_code"),
    nomatch = NULL,
    allow.cartesian = TRUE
  ]
  tibble::tibble(
    year = joined[["year"]],
    polity_code = joined[["polity_code"]],
    item_cbs_code = joined[["item_cbs_code"]],
    n_t = joined[["synthetic_n_t"]] * joined[["area_share"]],
    method_synthetic = joined[["method_synthetic"]]
  )
}

# Applied-manure N (tonnes N) per crop: FAOSTAT polity total split by share.
.manure_n_inputs <- function(manure, shares) {
  country_n <- .manure_applied_n_polity(manure)
  if (nrow(shares) == 0L || nrow(country_n) == 0L) {
    return(tibble::tibble(
      year = shares$year[0L],
      polity_code = character(),
      item_cbs_code = shares$item_cbs_code[0L],
      n_t = numeric()
    ))
  }
  s_dt <- data.table::data.table(
    year = as.integer(shares$year),
    polity_code = as.character(shares$polity_code),
    item_cbs_code = shares$item_cbs_code,
    area_share = shares$area_share
  )
  c_dt <- data.table::data.table(
    year = as.integer(country_n$year),
    polity_code = as.character(country_n$polity_code),
    manure_applied_n_t = country_n$manure_applied_n_t
  )
  joined <- c_dt[
    s_dt,
    on = c("year", "polity_code"),
    nomatch = NULL,
    allow.cartesian = TRUE
  ]
  tibble::tibble(
    year = joined[["year"]],
    polity_code = joined[["polity_code"]],
    item_cbs_code = joined[["item_cbs_code"]],
    n_t = joined[["manure_applied_n_t"]] * joined[["area_share"]]
  )
}

.cnwp_sum_polity_n <- function(yr, pol, val, out_col) {
  val_num <- as.numeric(val)
  keep <- !is.na(pol) & is.finite(val_num) & val_num >= 0
  if (!any(keep)) {
    out <- tibble::tibble(
      year = integer(),
      polity_code = character()
    )
    out[[out_col]] <- numeric()
    return(out)
  }
  dt <- data.table::data.table(
    year = as.integer(yr[keep]),
    polity_code = as.character(pol[keep]),
    ..cnwp_val = val_num[keep]
  )
  res <- dt[,
    lapply(.SD, sum),
    by = c("year", "polity_code"),
    .SDcols = "..cnwp_val"
  ]
  data.table::setnames(res, "..cnwp_val", out_col)
  data.table::setDF(res)
  attr(res, ".internal.selfref") <- NULL
  tibble::as_tibble(res)
}

.synthetic_n_polity <- function(fertilizer) {
  if (
    rlang::has_name(fertilizer, "polity_code") &&
      !rlang::has_name(fertilizer, "Area Code")
  ) {
    fertilizer <- .ensure_polity_key(fertilizer)
    val_col <- if (rlang::has_name(fertilizer, "synthetic_n_t")) {
      "synthetic_n_t"
    } else if (rlang::has_name(fertilizer, "Value")) {
      "Value"
    } else {
      cli::cli_abort(
        "Polity-keyed {.arg fertilizer} must carry {.field synthetic_n_t} or
         {.field Value}.",
        class = "whep_missing_column"
      )
    }
    yr_col <- if (rlang::has_name(fertilizer, "year")) {
      "year"
    } else if (rlang::has_name(fertilizer, "Year")) {
      "Year"
    } else {
      cli::cli_abort(
        "Polity-keyed {.arg fertilizer} must carry {.field year} or
         {.field Year}.",
        class = "whep_missing_column"
      )
    }
    keep <- rep(TRUE, nrow(fertilizer))
    if (rlang::has_name(fertilizer, "Element")) {
      check_labels_supplied(
        fertilizer,
        "Element",
        "Agricultural Use",
        details = c(i = "Source: the {.val faostat-fertilizer-nutrients} pin.")
      )
      el <- fertilizer[["Element"]]
      keep <- keep & !is.na(el) & el == "Agricultural Use"
    }
    if (rlang::has_name(fertilizer, "Item")) {
      check_labels_supplied(
        fertilizer,
        "Item",
        "Nutrient nitrogen N (total)",
        details = c(i = "Source: the {.val faostat-fertilizer-nutrients} pin.")
      )
      it <- fertilizer[["Item"]]
      keep <- keep & !is.na(it) & it == "Nutrient nitrogen N (total)"
    }
    return(.cnwp_sum_polity_n(
      fertilizer[[yr_col]][keep],
      fertilizer[["polity_code"]][keep],
      fertilizer[[val_col]][keep],
      "synthetic_n_t"
    ))
  }
  check_labels_supplied(
    fertilizer,
    "Element",
    "Agricultural Use",
    details = c(i = "Source: the {.val faostat-fertilizer-nutrients} pin.")
  )
  check_labels_supplied(
    fertilizer,
    "Item",
    "Nutrient nitrogen N (total)",
    details = c(i = "Source: the {.val faostat-fertilizer-nutrients} pin.")
  )
  el <- fertilizer[["Element"]]
  it <- fertilizer[["Item"]]
  val <- as.numeric(fertilizer[["Value"]])
  keep <- !is.na(el) &
    el == "Agricultural Use" &
    !is.na(it) &
    it == "Nutrient nitrogen N (total)" &
    is.finite(val) &
    val >= 0
  if (!any(keep)) {
    return(tibble::tibble(
      year = integer(),
      polity_code = character(),
      synthetic_n_t = numeric()
    ))
  }
  sub <- tibble::tibble(
    year = as.integer(fertilizer[["Year"]][keep]),
    area_code = as.integer(fertilizer[["Area Code"]][keep]),
    synthetic_n_t = val[keep]
  ) |>
    add_polity_code(code_column = "area_code", year_column = "year")
  .cnwp_sum_polity_n(
    sub[["year"]],
    sub[["polity_code"]],
    sub[["synthetic_n_t"]],
    "synthetic_n_t"
  )
}

.manure_applied_n_polity <- function(manure) {
  if (
    rlang::has_name(manure, "polity_code") &&
      !rlang::has_name(manure, "Area Code")
  ) {
    manure <- .ensure_polity_key(manure)
    yr_col <- if (rlang::has_name(manure, "year")) {
      "year"
    } else if (rlang::has_name(manure, "Year")) {
      "Year"
    } else {
      cli::cli_abort(
        "Polity-keyed {.arg manure} must carry {.field year} or {.field Year}.",
        class = "whep_missing_column"
      )
    }
    if (rlang::has_name(manure, "manure_applied_n_t")) {
      pol <- manure[["polity_code"]]
      valid_key <- !is.na(pol)
      .cnwp_check_unique_manure(
        manure[[yr_col]][valid_key],
        pol[valid_key],
        "polity_code",
        "polity"
      )
      return(.cnwp_sum_polity_n(
        manure[[yr_col]],
        pol,
        manure[["manure_applied_n_t"]],
        "manure_applied_n_t"
      ))
    }
    if (!rlang::has_name(manure, "Value")) {
      cli::cli_abort(
        "Polity-keyed {.arg manure} must carry {.field manure_applied_n_t} or
         {.field Value}.",
        class = "whep_missing_column"
      )
    }
    keep <- rep(TRUE, nrow(manure))
    if (rlang::has_name(manure, "Source")) {
      src <- manure[["Source"]]
      keep <- keep & !is.na(src) & src == "FAO TIER 1"
    }
    if (rlang::has_name(manure, "Element")) {
      check_labels_supplied(
        manure[keep, , drop = FALSE],
        "Element",
        "Manure applied to soils (N content)",
        details = c(i = "Source: the {.val faostat-emissions-livestock} pin.")
      )
      el <- manure[["Element"]]
      keep <- keep &
        !is.na(el) &
        el == "Manure applied to soils (N content)"
    }
    if (rlang::has_name(manure, "Item")) {
      check_labels_supplied(
        manure[keep, , drop = FALSE],
        "Item",
        "All Animals",
        details = c(i = "Source: the {.val faostat-emissions-livestock} pin.")
      )
      it <- manure[["Item"]]
      keep <- keep & !is.na(it) & it == "All Animals"
    }
    valid_dup <- keep & !is.na(manure[["polity_code"]])
    if (any(valid_dup)) {
      .cnwp_check_unique_manure(
        manure[[yr_col]][valid_dup],
        manure[["polity_code"]][valid_dup],
        "polity_code",
        "polity"
      )
    }
    return(.cnwp_sum_polity_n(
      manure[[yr_col]][keep],
      manure[["polity_code"]][keep],
      as.numeric(manure[["Value"]][keep]) / 1000,
      "manure_applied_n_t"
    ))
  }
  check_labels_supplied(
    manure,
    "Element",
    "Manure applied to soils (N content)",
    details = c(i = "Source: the {.val faostat-emissions-livestock} pin.")
  )
  check_labels_supplied(
    manure,
    "Item",
    "All Animals",
    details = c(i = "Source: the {.val faostat-emissions-livestock} pin.")
  )
  manure <- .faostat_tier1_only(manure)
  it <- manure[["Item"]]
  el <- manure[["Element"]]
  val <- as.numeric(manure[["Value"]]) / 1000
  keep <- !is.na(it) &
    it == "All Animals" &
    !is.na(el) &
    el == "Manure applied to soils (N content)" &
    is.finite(val) &
    val >= 0
  if (!any(keep)) {
    return(tibble::tibble(
      year = integer(),
      polity_code = character(),
      manure_applied_n_t = numeric()
    ))
  }
  sub <- tibble::tibble(
    year = as.integer(manure[["Year"]][keep]),
    area_code = as.integer(manure[["Area Code"]][keep]),
    manure_applied_n_t = val[keep]
  ) |>
    add_polity_code(code_column = "area_code", year_column = "year")
  .cnwp_sum_polity_n(
    sub[["year"]],
    sub[["polity_code"]],
    sub[["manure_applied_n_t"]],
    "manure_applied_n_t"
  )
}

.crop_area_ha_polity <- function(primary_prod) {
  grass_items <- .grass_item_cbs()
  check_labels_supplied(
    primary_prod,
    "unit",
    "ha",
    details = c(
      i = "Crop area shares are read from the {.val ha} rows of
           {.fn get_primary_production}."
    )
  )
  u <- primary_prod[["unit"]]
  it <- primary_prod[["item_cbs_code"]]
  val <- as.numeric(primary_prod[["value"]])
  keep <- !is.na(u) &
    u == "ha" &
    !is.na(it) &
    !(it %in% grass_items) &
    is.finite(val) &
    val > 0
  if (!any(keep)) {
    return(tibble::tibble(
      year = primary_prod[["year"]][0L],
      polity_code = primary_prod[["polity_code"]][0L],
      item_cbs_code = it[0L],
      area_ha = numeric()
    ))
  }
  dt <- data.table::data.table(
    year = primary_prod[["year"]][keep],
    polity_code = primary_prod[["polity_code"]][keep],
    item_cbs_code = it[keep],
    area_ha = val[keep]
  )
  res <- dt[,
    lapply(.SD, sum, na.rm = TRUE),
    by = c("year", "polity_code", "item_cbs_code"),
    .SDcols = "area_ha"
  ]
  data.table::setDF(res)
  attr(res, ".internal.selfref") <- NULL
  tibble::as_tibble(res)
}

.cnwp_area_shares_from_ha <- function(area_ha) {
  if (nrow(area_ha) == 0L) {
    return(tibble::tibble(
      year = area_ha[["year"]][0L],
      polity_code = area_ha[["polity_code"]][0L],
      item_cbs_code = area_ha[["item_cbs_code"]][0L],
      area_share = numeric()
    ))
  }
  dt <- data.table::data.table(
    year = area_ha[["year"]],
    polity_code = area_ha[["polity_code"]],
    area_ha = area_ha[["area_ha"]]
  )
  tot <- dt[,
    lapply(.SD, sum),
    by = c("year", "polity_code"),
    .SDcols = "area_ha"
  ]
  denom <- tot[dt, on = c("year", "polity_code")][["area_ha"]]
  tibble::tibble(
    year = area_ha[["year"]],
    polity_code = area_ha[["polity_code"]],
    item_cbs_code = area_ha[["item_cbs_code"]],
    area_share = area_ha[["area_ha"]] / denom
  )
}

.crop_area_shares_polity <- function(primary_prod) {
  .cnwp_area_shares_from_ha(.crop_area_ha_polity(primary_prod))
}

.cnwp_resolve_coello_polity <- function(coello_rates, area_ha) {
  years <- unique(area_ha[["year"]])
  items <- unique(area_ha[["item_cbs_code"]])
  keep <- rep(TRUE, nrow(coello_rates))
  if (length(years) > 0L && rlang::has_name(coello_rates, "year")) {
    keep <- keep & (coello_rates[["year"]] %in% years)
  }
  if (length(items) > 0L && rlang::has_name(coello_rates, "item_cbs_code")) {
    keep <- keep & (coello_rates[["item_cbs_code"]] %in% items)
  }
  coello_sub <- coello_rates[keep, , drop = FALSE]
  if (rlang::has_name(coello_sub, "polity_code")) {
    pol_vec <- coello_sub[["polity_code"]]
  } else if (
    nrow(coello_sub) > 0L &&
      rlang::has_name(coello_sub, "area_code") &&
      rlang::has_name(coello_sub, "year") &&
      !rlang::has_name(coello_sub, "reporting_polity_code")
  ) {
    pair_dt <- unique(data.table::data.table(
      area_code = coello_sub[["area_code"]],
      year = coello_sub[["year"]]
    ))
    resolved_pairs <- .ensure_polity_key(tibble::as_tibble(pair_dt))
    rp_dt <- data.table::data.table(
      area_code = resolved_pairs[["area_code"]],
      year = resolved_pairs[["year"]],
      polity_code = resolved_pairs[["polity_code"]]
    )
    sub_keys <- data.table::data.table(
      area_code = coello_sub[["area_code"]],
      year = coello_sub[["year"]]
    )
    pol_vec <- rp_dt[sub_keys, on = c("area_code", "year")][["polity_code"]]
  } else {
    pol_vec <- .ensure_polity_key(coello_sub)[["polity_code"]]
  }
  pols <- unique(area_ha[["polity_code"]])
  keep_pol <- !is.na(pol_vec) & (pol_vec %in% pols)
  if (!any(keep_pol)) {
    return(tibble::tibble(
      year = area_ha[["year"]][0L],
      polity_code = character(),
      item_cbs_code = area_ha[["item_cbs_code"]][0L],
      kg_n_ha = numeric()
    ))
  }
  c_dt <- data.table::data.table(
    year = coello_sub[["year"]][keep_pol],
    polity_code = as.character(pol_vec[keep_pol]),
    item_cbs_code = coello_sub[["item_cbs_code"]][keep_pol],
    ..cnwp_kg = as.numeric(coello_sub[["kg_n_ha"]][keep_pol])
  )
  agg <- c_dt[,
    lapply(.SD, mean, na.rm = TRUE),
    by = c("year", "polity_code", "item_cbs_code"),
    .SDcols = "..cnwp_kg"
  ]
  data.table::setnames(agg, "..cnwp_kg", "kg_n_ha")
  data.table::setDF(agg)
  attr(agg, ".internal.selfref") <- NULL
  tibble::as_tibble(agg)
}

.cnwp_coerce_like <- function(vec, template) {
  if (is.integer(template)) {
    as.integer(vec)
  } else if (is.double(template)) {
    as.double(vec)
  } else if (is.character(template)) {
    as.character(vec)
  } else {
    vec
  }
}

.cnwp_synth_shares_from_ha <- function(
  area_ha,
  method,
  coello_rates = NULL,
  area_shares = NULL
) {
  method <- rlang::arg_match(method, c("coello", "area_share"))
  if (identical(method, "area_share")) {
    shares <- area_shares %||% .cnwp_area_shares_from_ha(area_ha)
    shares$method_synthetic <- rep("area_share", nrow(shares))
    return(shares)
  }
  if (nrow(area_ha) == 0L) {
    return(tibble::tibble(
      year = area_ha[["year"]][0L],
      polity_code = area_ha[["polity_code"]][0L],
      item_cbs_code = area_ha[["item_cbs_code"]][0L],
      area_share = numeric(),
      method_synthetic = character()
    ))
  }
  coello_rates <- .cnwp_resolve_coello_polity(
    coello_rates %||% whep::coello_synthetic_n,
    area_ha
  )
  a_dt <- data.table::data.table(
    year = area_ha[["year"]],
    polity_code = as.character(area_ha[["polity_code"]]),
    item_cbs_code = area_ha[["item_cbs_code"]],
    area_ha = area_ha[["area_ha"]]
  )
  if (nrow(coello_rates) == 0L) {
    joined <- a_dt
    data.table::set(joined, j = "kg_n_ha", value = rep(NA_real_, nrow(a_dt)))
  } else {
    c_dt <- data.table::data.table(
      year = .cnwp_coerce_like(coello_rates[["year"]], area_ha[["year"]]),
      polity_code = as.character(coello_rates[["polity_code"]]),
      item_cbs_code = .cnwp_coerce_like(
        coello_rates[["item_cbs_code"]],
        area_ha[["item_cbs_code"]]
      ),
      kg_n_ha = as.numeric(coello_rates[["kg_n_ha"]])
    )
    joined <- c_dt[
      a_dt,
      on = c("year", "polity_code", "item_cbs_code")
    ]
  }
  kg <- joined[["kg_n_ha"]]
  obs <- is.finite(kg) & kg >= 0
  pos_obs <- as.integer(obs & kg > 0)
  obs_rate <- data.table::fifelse(obs, kg, NA_real_)
  grp_dt <- data.table::data.table(
    year = joined[["year"]],
    polity_code = joined[["polity_code"]],
    ..cnwp_pos = pos_obs,
    ..cnwp_rate = obs_rate
  )
  pos_agg <- grp_dt[,
    lapply(.SD, sum),
    by = c("year", "polity_code"),
    .SDcols = "..cnwp_pos"
  ]
  mean_agg <- grp_dt[,
    lapply(.SD, mean, na.rm = TRUE),
    by = c("year", "polity_code"),
    .SDcols = "..cnwp_rate"
  ]
  k_dt <- data.table::data.table(
    year = joined[["year"]],
    polity_code = joined[["polity_code"]]
  )
  covered <- pos_agg[k_dt, on = c("year", "polity_code")][["..cnwp_pos"]] > 0L
  mean_rate <- mean_agg[k_dt, on = c("year", "polity_code")][["..cnwp_rate"]]
  rate <- data.table::fifelse(obs, kg, mean_rate)
  area_vec <- joined[["area_ha"]]
  w <- data.table::fifelse(covered, rate * area_vec, area_vec)
  w_dt <- data.table::data.table(
    year = joined[["year"]],
    polity_code = joined[["polity_code"]],
    ..cnwp_w = w
  )
  w_agg <- w_dt[,
    lapply(.SD, sum),
    by = c("year", "polity_code"),
    .SDcols = "..cnwp_w"
  ]
  denom <- w_agg[k_dt, on = c("year", "polity_code")][["..cnwp_w"]]
  tibble::tibble(
    year = joined[["year"]],
    polity_code = joined[["polity_code"]],
    item_cbs_code = joined[["item_cbs_code"]],
    area_share = w / denom,
    method_synthetic = data.table::fifelse(covered, "coello", "area_share")
  )
}

# Keep one FAOSTAT reporting system, then prove the key is unique.
#
# FAOSTAT publishes the livestock emissions domain under two sources, `FAO
# TIER 1` and `UNFCCC`, and reports the same country-year under both wherever a
# country submits an inventory. The pin registered before whep#1098 carried no
# `Source` column at all -- one row per (area, year), so nothing here had to
# choose -- and the bulk archive that restores the missing emission Elements
# brings the column, and the second row, back with it. Summing them is not a
# larger estimate, it is the same manure counted twice: measured on the 2026-09
# release it inflates global manure N by +6.2% (1990), +6.7% (2010) and +6.7%
# (2020), over 1,227 duplicated area-years.
#
# `FAO TIER 1` is the leg kept, matching what
# `inst/scripts/prepare_faostat_bulk.R` builds the pin from and what the
# livestock emission readers select. It is a no-op against the pre-#1098 pin:
# filtering the current bulk to it reproduces that pin's totals to -0.00% in
# all three years above, with a maximum relative difference of 8.6e-09.
#
# The uniqueness assertion is the part that does not depend on today's
# vocabulary: a third source, or a renamed one, would otherwise re-open the
# same double count silently.
.cnwp_check_unique_manure <- function(yr, key, key_field, unit_label) {
  if (length(yr) == 0L) {
    return(invisible(NULL))
  }
  key_dt <- data.table::data.table(year = yr, unit = key)
  if (anyDuplicated(key_dt) > 0L) {
    n_dup <- nrow(unique(key_dt[duplicated(key_dt)]))
    cli::cli_abort(c(
      "FAOSTAT manure N is reported more than once for
       {n_dup} {unit_label}-year{?s}.",
      x = "Summing them would count the same manure twice.",
      i = "Expected one row per {.field {key_field}} and year after
           keeping {.val FAO TIER 1}; check whether the pin gained a
           reporting source."
    ))
  }
  invisible(NULL)
}

.faostat_tier1_only <- function(manure) {
  if (rlang::has_name(manure, "Source")) {
    src <- manure[["Source"]]
    manure <- manure[!is.na(src) & src == "FAO TIER 1", , drop = FALSE]
  }
  it <- manure[["Item"]]
  el <- manure[["Element"]]
  mask <- !is.na(it) &
    it == "All Animals" &
    !is.na(el) &
    el == "Manure applied to soils (N content)"
  if (any(mask)) {
    .cnwp_check_unique_manure(
      manure[["Year"]][mask],
      manure[["Area Code"]][mask],
      "Area Code",
      "area"
    )
  }
  manure
}

# Temporary Boundary-1 FAOSTAT synthetic-N reader kept for un-migrated callers
# outside Cluster B2 (R/n_balance_inputs.R, R/n_balance_spatialize.R,
# R/regime_yield_ratio.R); remove once those callers migrate to
# `.synthetic_n_polity()`.
.synthetic_n_country <- function(fertilizer) {
  check_labels_supplied(
    fertilizer,
    "Element",
    "Agricultural Use",
    details = c(i = "Source: the {.val faostat-fertilizer-nutrients} pin.")
  )
  check_labels_supplied(
    fertilizer,
    "Item",
    "Nutrient nitrogen N (total)",
    details = c(i = "Source: the {.val faostat-fertilizer-nutrients} pin.")
  )
  cw <- .polity_crosswalk()
  valid_areas <- unique(as.integer(cw$area_code[
    !is.na(cw$area_code) & !is.na(cw$polity_code)
  ]))
  fertilizer |>
    dplyr::filter(
      .data$Element == "Agricultural Use",
      .data$Item == "Nutrient nitrogen N (total)"
    ) |>
    dplyr::transmute(
      year = as.integer(.data$Year),
      area_code = as.integer(.data[["Area Code"]]),
      synthetic_n_t = .data$Value
    ) |>
    dplyr::filter(
      is.finite(.data$synthetic_n_t),
      .data$synthetic_n_t >= 0,
      .data$area_code %in% valid_areas
    ) |>
    dplyr::summarise(
      synthetic_n_t = sum(.data$synthetic_n_t),
      .by = c("year", "area_code")
    )
}

# Above-ground crop-residue N returned to soil (tonnes N) per crop: residue dry
# matter (net of the removed fraction) times residue N content.
#
# The dry matter is `value_dm`, not `value`. `get_primary_residues()` reports
# `value` in fresh matter, and N_AG is per kg of dry matter, so reading `value`
# here overstated residue N by the inverse of each crop's residue dry-matter
# content -- about 1.15x for cereal straw, 7.6x for tomato haulm (whep#1215).
.residue_n_inputs <- function(primary_residues, removed_frac) {
  if (!rlang::has_name(primary_residues, "value_dm")) {
    cli::cli_abort(
      c(
        "The crop residues carry no {.field value_dm} column.",
        i = "Residue N is dry matter times N content; {.field value} is fresh
          matter. Pass the output of {.fn get_primary_residues}."
      ),
      class = "whep_residue_no_dry_matter"
    )
  }
  dm <- as.numeric(primary_residues[["value_dm"]])
  keep <- is.finite(dm) & dm >= 0
  if (!any(keep)) {
    return(tibble::tibble(
      year = primary_residues[["year"]][0L],
      polity_code = primary_residues[["polity_code"]][0L],
      item_cbs_code = primary_residues[["item_cbs_code_crop"]][0L],
      n_t = numeric(),
      method_residue_n = character()
    ))
  }
  dt <- data.table::data.table(
    year = primary_residues[["year"]][keep],
    polity_code = primary_residues[["polity_code"]][keep],
    item_cbs_code = primary_residues[["item_cbs_code_crop"]][keep],
    ..cnwp_dm = dm[keep]
  )
  agg <- dt[,
    lapply(.SD, sum, na.rm = TRUE),
    by = c("year", "polity_code", "item_cbs_code"),
    .SDcols = "..cnwp_dm"
  ]
  n_content <- .crop_residue_n_content()
  items <- agg[["item_cbs_code"]]
  idx <- match(items, n_content[["item_cbs_code"]])
  n_ag <- n_content[["n_ag"]][idx]
  is_def <- is.na(n_ag)
  n_ag_used <- n_ag
  n_ag_used[is_def] <- 0.008
  tibble::tibble(
    year = agg[["year"]],
    polity_code = agg[["polity_code"]],
    item_cbs_code = items,
    n_t = agg[["..cnwp_dm"]] * n_ag_used * (1 - removed_frac),
    method_residue_n = data.table::fifelse(
      is_def,
      "generic_default_0.008",
      "ipcc_2019_table_11_1a"
    )
  )
}

# Apply the IPCC 2019 Tier 1 soil-N2O factors to each N-input stream and sum to
# (year, polity_code, item_cbs_code). Synthetic fertiliser N volatilises and
# leaches; residue N only leaches (Eq 11.9), so the two get different factors.
.soil_n2o_co2e <- function(synthetic, manure, residue, gwp) {
  ef <- .soil_n2o_factors()
  gwp_n2o <- .ghg_gwp_factors(gwp)[["n2o"]]
  to_co2e <- ef$n_to_n2o * 1000 * gwp_n2o
  # Synthetic fertiliser volatilises via FracGASF, organic manure via FracGASM;
  # crop residues do not volatilise (Eq 11.9). All three leach.
  factor_synthetic <- (ef$ef1 +
    ef$frac_gasf * ef$ef4 +
    ef$frac_leach * ef$ef5) *
    to_co2e
  factor_manure <- (ef$ef1 + ef$frac_gasm * ef$ef4 + ef$frac_leach * ef$ef5) *
    to_co2e
  factor_residue <- (ef$ef1 + ef$frac_leach * ef$ef5) * to_co2e

  parts <- list(
    .cnwp_n2o_stream_dt(synthetic, factor_synthetic),
    .cnwp_n2o_stream_dt(manure, factor_manure),
    .cnwp_n2o_stream_dt(residue, factor_residue)
  )
  parts <- parts[vapply(parts, nrow, integer(1L)) > 0L]
  if (length(parts) == 0L) {
    return(tibble::tibble(
      year = integer(),
      polity_code = character(),
      item_cbs_code = integer(),
      impact_u = numeric(),
      method_soil_n2o = character(),
      method_synthetic = character(),
      method_residue_n = character()
    ))
  }
  all_dt <- data.table::rbindlist(parts, use.names = TRUE)
  agg <- all_dt[,
    lapply(.SD, sum, na.rm = TRUE),
    by = c("year", "polity_code", "item_cbs_code"),
    .SDcols = "impact_u"
  ]
  imp <- agg[["impact_u"]]
  keep <- is.finite(imp) & imp > 0
  agg <- agg[keep]
  n_out <- nrow(agg)
  if (n_out == 0L) {
    return(tibble::tibble(
      year = agg[["year"]],
      polity_code = agg[["polity_code"]],
      item_cbs_code = agg[["item_cbs_code"]],
      impact_u = numeric(),
      method_soil_n2o = character(),
      method_synthetic = character(),
      method_residue_n = character()
    ))
  }
  tibble::tibble(
    year = agg[["year"]],
    polity_code = agg[["polity_code"]],
    item_cbs_code = agg[["item_cbs_code"]],
    impact_u = agg[["impact_u"]],
    method_soil_n2o = rep(paste0("IPCC_2019_Tier1_", toupper(gwp)), n_out),
    method_synthetic = .cnwp_collapse_n2o_label(
      synthetic,
      "method_synthetic",
      agg
    ),
    method_residue_n = .cnwp_collapse_n2o_label(
      residue,
      "method_residue_n",
      agg
    )
  )
}

.cnwp_n2o_stream_dt <- function(df, factor) {
  if (nrow(df) == 0L) {
    return(data.table::data.table(
      year = integer(),
      polity_code = character(),
      item_cbs_code = integer(),
      impact_u = numeric()
    ))
  }
  data.table::data.table(
    year = as.integer(df[["year"]]),
    polity_code = as.character(df[["polity_code"]]),
    item_cbs_code = as.integer(df[["item_cbs_code"]]),
    impact_u = as.numeric(df[["n_t"]]) * factor
  )
}

.cnwp_collapse_n2o_label <- function(src, col, out_dt) {
  n_out <- nrow(out_dt)
  if (n_out == 0L || nrow(src) == 0L || !rlang::has_name(src, col)) {
    return(rep(NA_character_, n_out))
  }
  lbl <- as.character(src[[col]])
  keep <- !is.na(lbl)
  if (!any(keep)) {
    return(rep(NA_character_, n_out))
  }
  ldt <- unique(data.table::data.table(
    year = as.integer(src[["year"]][keep]),
    polity_code = as.character(src[["polity_code"]][keep]),
    item_cbs_code = as.integer(src[["item_cbs_code"]][keep]),
    ..cnwp_lbl = lbl[keep]
  ))
  key_cols <- c("year", "polity_code", "item_cbs_code")
  if (anyDuplicated(ldt, by = key_cols) > 0L) {
    ldt <- ldt[,
      list(..cnwp_lbl = .collapse_method_labels(.SD[[1L]])),
      by = c("year", "polity_code", "item_cbs_code"),
      .SDcols = "..cnwp_lbl"
    ]
  }
  ldt[
    out_dt,
    on = c("year", "polity_code", "item_cbs_code")
  ][["..cnwp_lbl"]]
}

# Distinct non-missing labels joined by "|", or NA when a group has none.
.collapse_method_labels <- function(labels) {
  methods <- sort(unique(labels[!is.na(labels)]))
  if (length(methods) == 0L) {
    return(NA_character_)
  }
  paste(methods, collapse = "|")
}

# IPCC 2019 Refinement (Vol 4, Ch 11) Tier 1 managed-soil N2O factors,
# climate-aggregated. Verified against Tables 11.1 and 11.3.
.soil_n2o_factors <- function() {
  list(
    ef1 = 0.010,
    frac_gasf = 0.11,
    frac_gasm = 0.21,
    frac_leach = 0.24,
    ef4 = 0.010,
    ef5 = 0.011,
    n_to_n2o = 44 / 28
  )
}

# Above-ground residue N content (kg N per kg dry matter) by crop item, from
# IPCC 2019 Table 11.1a. Crops not listed fall back to the generic 0.008.
.crop_residue_n_content <- function() {
  tibble::tribble(
    ~item_cbs_code, ~n_ag,
    2511L, 0.006, # wheat
    2513L, 0.007, # barley
    2514L, 0.006, # maize
    2515L, 0.005, # rye
    2516L, 0.007, # oats
    2517L, 0.007, # millet
    2518L, 0.007, # sorghum
    2520L, 0.006, # other cereals
    2807L, 0.007, # rice
    2546L, 0.008, # beans
    2547L, 0.008, # peas
    2549L, 0.008, # other pulses
    2555L, 0.008, # soyabeans
    2552L, 0.016, # groundnuts
    2531L, 0.019, # potatoes
    2532L, 0.019, # cassava
    2533L, 0.019 # sweet potatoes
  )
}

.check_removed_frac <- function(removed_frac) {
  if (
    !is.numeric(removed_frac) ||
      length(removed_frac) != 1L ||
      is.na(removed_frac) ||
      removed_frac < 0 ||
      removed_frac >= 1
  ) {
    cli::cli_abort("{.arg residue_removed_frac} must be in [0, 1).")
  }
}
