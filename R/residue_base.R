#' Build gross crop residues from primary production
#'
#' @description
#' Computes gross above-ground crop residue production directly from primary
#' crop production and harvested area ([get_primary_production()]) with zero
#' name-keyed joins, replacing the frozen 2025 `crop_residues` pin
#' (whep#1676).
#'
#' Crops are stratified to match the commodity-balance and soil-carbon residue
#' model:
#' - Cereals: rice (`item_prod_code == "27"`) is rescaled from milled to paddy
#'   basis via `.rice_milled_extraction_rate()`, then estimated with
#'   [calculate_crop_residues()] (default `"ipcc"`, IPCC 2006/2019 Table 11.2
#'   with modern-variety harvest-index correction) or directly with Wirsenius
#'   (2000) Table 3.16 regional ratios (`"wirsenius"`).
#' - Non-cereal crops with their own IPCC Table 11.2 line (soybean, groundnut,
#'   dry beans, peas, chickpeas, lentils, other pulses, potato, cassava, sweet
#'   potato, yams and other roots): estimated with [calculate_crop_residues()]
#'   (default `"ipcc"`).
#' - Oil palm (`item_prod_code == "254"`): anchored on Malaysia's 2010 field
#'   fronds and trunks (Agensi Inovasi Malaysia 2013, National Biomass Strategy
#'   2020), either `"per_product"` (default, 60 Mt DM / 83.09 Mt fruit) or
#'   `"per_hectare"` (60 Mt DM / 4.85 Mha).
#' - Sugar cane (`item_prod_code == "156"`): anchored on Hassuani, da Silva &
#'   Neves (2005), 0.14 t DM per tonne of fresh stalk (`"per_product"`, default)
#'   or caller-supplied gross field trash (`"supplied"` via `sugar_cane_data`).
#' - Every other primary crop: estimated with [calculate_crop_residues()] using
#'   `other_residue` (`"ensemble"` default, matching the soil carbon and
#'   nitrogen chain, or `"ratio"`).
#'
#' Dry matter is converted to fresh residue mass using each crop's
#' `Residue_kgDM_kgFM` from [biomass_coefs], so `value_dm == value *
#' residue_kgdm_kgfm` holds on every row.
#'
#' @param production Optional primary production tibble in the schema of
#'   [get_primary_production()] (keyed by `polity_code`, with `year`,
#'   `item_prod_code`, `unit`, and `value`; legacy `area_code` inputs are
#'   resolved at Boundary 1). When `NULL` (default), reads
#'   [get_primary_production()] for `years`.
#' @param years Optional integer vector of calendar years to include. When
#'   `NULL` (default), keeps all years in `production`.
#' @param cereal_residue Method for cereal crops: `"ipcc"` (default),
#'   `"ensemble"`, `"ratio"`, or `"wirsenius"`.
#' @param oil_palm_residue Method for oil palm fronds and trunks:
#'   `"per_product"` (default) or `"per_hectare"`.
#' @param non_cereal_residue Method for non-cereal crops with an IPCC
#'   Table 11.2 line: `"ipcc"` (default), `"ensemble"`, or `"ratio"`.
#' @param sugar_cane_residue Method for sugar cane field trash:
#'   `"per_product"` (default) or `"supplied"`.
#' @param other_residue Method for all other primary crops: `"ensemble"`
#'   (default) or `"ratio"`.
#' @param sugar_cane_data For `sugar_cane_residue = "supplied"`, a tibble with
#'   `reporting_polity_code`, `year`, `residue_dm_t`, and `source`.
#' @param example If `TRUE`, return a small example tibble without reading
#'   remote data. Default is `FALSE`.
#'
#' @return A tibble with `year`, `polity_code`, reporting polity metadata
#'   columns, `item_cbs_code_crop`, `item_cbs_code_residue` (`2105` Straw,
#'   `2106` Other crop residues, `2107` Firewood), `value` (fresh matter,
#'   tonnes), `value_dm` (dry matter, tonnes), `residue_kgdm_kgfm` (effective
#'   dry-matter fraction), and `method_residue`.
#'
#' @inheritSection whep_polity_columns Polity columns
#'
#' @export
#'
#' @examples
#' build_crop_residues(example = TRUE)
build_crop_residues <- function(
  production = NULL,
  years = NULL,
  cereal_residue = c("ipcc", "ensemble", "ratio", "wirsenius"),
  oil_palm_residue = c("per_product", "per_hectare"),
  non_cereal_residue = c("ipcc", "ensemble", "ratio"),
  sugar_cane_residue = c("per_product", "supplied"),
  other_residue = c("ensemble", "ratio"),
  sugar_cane_data = NULL,
  example = FALSE
) {
  cereal_residue <- rlang::arg_match(cereal_residue)
  oil_palm_residue <- rlang::arg_match(oil_palm_residue)
  non_cereal_residue <- rlang::arg_match(non_cereal_residue)
  sugar_cane_residue <- rlang::arg_match(sugar_cane_residue)
  other_residue <- rlang::arg_match(other_residue)
  .check_cane_data_method(sugar_cane_residue, sugar_cane_data)
  if (isTRUE(example)) {
    return(.example_get_primary_residues())
  }
  if (is.null(production)) {
    production <- get_primary_production(years = years)
  }
  production <- .live_check_production(production)
  wide <- .live_crop_prod_wide(
    production = production,
    years = years,
    oil_palm_residue = oil_palm_residue,
    sugar_cane_residue = sugar_cane_residue
  )
  if (nrow(wide) == 0L) {
    return(whep_carry_access(
      .empty_crop_residues(),
      production,
      sugar_cane_data
    ))
  }
  wide |>
    .live_attach_regions() |>
    .live_price_residues(
      cereal_residue = cereal_residue,
      oil_palm_residue = oil_palm_residue,
      non_cereal_residue = non_cereal_residue,
      sugar_cane_residue = sugar_cane_residue,
      other_residue = other_residue,
      sugar_cane_data = sugar_cane_data
    ) |>
    .live_finalise_residues() |>
    whep_carry_access(production, sugar_cane_data)
}

# Live production-based crop-residue helpers (whep#1676) ----------------------

.live_check_production <- function(production) {
  if (!inherits(production, "data.frame")) {
    cli::cli_abort(
      "{.arg production} must be a data frame or tibble.",
      class = "whep_residue_missing_columns"
    )
  }
  required <- c("year", "item_prod_code", "unit", "value")
  missing <- required[!rlang::has_name(production, required)]
  if (length(missing) > 0L) {
    cli::cli_abort(
      "{.fn build_crop_residues}: missing required column{?s} {.field {missing}}.",
      class = "whep_residue_missing_columns"
    )
  }
  tryCatch(
    .ensure_residue_dm_polity(production),
    whep_missing_polity_key = function(e) {
      cli::cli_abort(
        "{.fn build_crop_residues}: missing required column {.field polity_code}.",
        class = "whep_residue_missing_columns"
      )
    }
  )
}

.live_crop_prod_wide <- function(
  production,
  years = NULL,
  oil_palm_residue = "per_product",
  sugar_cane_residue = "per_product"
) {
  ipf <- whep::items_prod_full
  primary_codes <- as.character(
    ipf$item_prod_code[ipf$group %in% "Primary crops"]
  )
  grass <- c(3000L, 3002L, 3003L)

  keep_cols <- intersect(
    c(
      "year",
      "polity_code",
      "item_prod_code",
      "item_cbs_code",
      "live_anim_code",
      "unit",
      "value"
    ),
    names(production)
  )
  dt <- data.table::as.data.table(as.list(production)[keep_cols])
  if (!is.null(years)) {
    dt <- dt[as.integer(year) %in% as.integer(years)]
  }
  dt[, `:=`(
    year = as.integer(year),
    polity_code = as.character(polity_code),
    item_prod_code = as.character(item_prod_code)
  )]
  dt <- dt[
    unit %in%
      c("tonnes", "ha") &
      !is.na(item_prod_code) &
      item_prod_code %in% primary_codes
  ]
  if ("live_anim_code" %in% names(dt)) {
    dt <- dt[is.na(live_anim_code)]
  }
  ipf_idx <- data.table::chmatch(
    dt$item_prod_code,
    as.character(ipf$item_prod_code)
  )
  cbs_from_ipf <- as.integer(ipf$item_cbs_code[ipf_idx])
  if ("item_cbs_code" %in% names(dt)) {
    dt[,
      item_cbs_code_crop := data.table::fcoalesce(
        as.integer(item_cbs_code),
        cbs_from_ipf
      )
    ]
  } else {
    dt[, item_cbs_code_crop := cbs_from_ipf]
  }
  dt <- dt[!is.na(item_cbs_code_crop) & !item_cbs_code_crop %in% grass]
  if (nrow(dt) == 0L) {
    return(whep_carry_access(tibble::tibble(), production))
  }
  val <- as.numeric(dt$value)
  bad_val <- is.nan(val) | (!is.na(val) & !is.finite(val))
  if (any(bad_val)) {
    cli::cli_abort(
      "{.fn build_crop_residues}: {.field value} contains {sum(bad_val)} non-finite value{?s}.",
      class = "whep_residue_bad_value"
    )
  }
  dt[, `:=`(
    .rb_prod = data.table::fifelse(unit == "tonnes", val, 0),
    .rb_area = data.table::fifelse(unit == "ha", val, 0)
  )]
  by_cols <- c("year", "polity_code", "item_prod_code", "item_cbs_code_crop")
  agg <- dt[,
    .(
      production_t = sum(.rb_prod, na.rm = TRUE),
      area_ha = sum(.rb_area, na.rm = TRUE)
    ),
    by = by_cols
  ]
  wide <- tibble::new_tibble(
    list(
      year = agg[["year"]],
      polity_code = agg[["polity_code"]],
      item_prod_code = agg[["item_prod_code"]],
      item_cbs_code_crop = agg[["item_cbs_code_crop"]],
      production_t = agg[["production_t"]],
      area_ha = agg[["area_ha"]]
    ),
    nrow = nrow(agg)
  )
  if (any(!is.finite(wide$production_t) | !is.finite(wide$area_ha))) {
    cli::cli_abort(
      "{.fn build_crop_residues}: aggregated production or harvested area is non-finite.",
      class = "whep_residue_bad_value"
    )
  }

  # Check oil palm per-hectare rows before dropping zero-area co-products:
  # oil palm fruit (254) with production but zero area must abort loudly rather
  # than silently disappearing.
  if (identical(oil_palm_residue, "per_hectare")) {
    palm_no_ha <- wide$item_prod_code == "254" &
      wide$production_t > 0 &
      (is.na(wide$area_ha) | wide$area_ha <= 0)
    if (isTRUE(any(palm_no_ha))) {
      cli::cli_abort(
        c(
          "{sum(palm_no_ha)} oil palm row(s) have no harvested area for
           {.code oil_palm_residue = \"per_hectare\"}.",
          "i" = "Supply harvested area (`unit == \"ha\"`) or use
           {.code oil_palm_residue = \"per_product\"}."
        ),
        class = c("whep_oil_palm_no_product", "whep_residue_anchor_no_product")
      )
    }
  }

  # Primary crops with area_ha == 0 (palm kernels 256, palm oil 257, cotton
  # seed 329, cotton lint 767, coir 813, indoor mushrooms 449) are processed
  # co-products or indoor crops whose field residue is already counted under the
  # harvested crop. Requiring area_ha > 0 avoids double counting and matches
  # `.sci_crop_prod_wide()`. Oil palm (254) and sugar cane (156) under
  # per-product/supplied anchors depend only on fresh product mass, so they
  # remain eligible when production_t > 0.
  product_only_ok <- (wide$item_prod_code == "254" &
    oil_palm_residue == "per_product") |
    (wide$item_prod_code == "156" &
      sugar_cane_residue %in% c("per_product", "supplied"))
  keep_w <- !is.na(wide$production_t) &
    wide$production_t > 0 &
    ((!is.na(wide$area_ha) & wide$area_ha > 0) | product_only_ok)
  wide[keep_w, , drop = FALSE] |>
    whep_carry_access(production)
}

# Attach HANPP and UN M49 sub-regions via direct `chmatch()` into
# `whep::polity_regions` natively on `polity_code` (zero territorial joins).
.live_attach_regions <- function(df) {
  pr <- whep::polity_regions
  idx <- data.table::chmatch(as.character(df$polity_code), pr$polity_code)
  df$region_hanpp <- pr$region_hanpp[idx]
  df$region_un_sub <- pr$region_un_sub[idx]
  df
}

.live_price_residues <- function(
  wide,
  cereal_residue,
  oil_palm_residue,
  non_cereal_residue,
  sugar_cane_residue,
  other_residue,
  sugar_cane_data
) {
  codes <- wide$item_prod_code
  is_cereal <- codes %in% .residue_cereal_codes()
  is_lined <- !is_cereal & codes %in% .residue_ipcc_line_codes()
  is_palm <- codes == "254"
  is_cane <- codes == "156"
  is_other <- !is_cereal & !is_lined & !is_palm & !is_cane

  parts <- list()
  if (any(is_cereal)) {
    # get_primary_production() stores rice (27) milled; rescale to paddy before
    # pricing straw, matching `.sci_crop_npp()` (whep#1519).
    cereals <- wide[is_cereal, , drop = FALSE] |>
      .sci_paddy_basis(1 / .rice_milled_extraction_rate())
    parts[[length(parts) + 1L]] <- if (identical(cereal_residue, "wirsenius")) {
      .live_cereal_wirsenius(cereals)
    } else {
      cereals |>
        calculate_crop_residues(method = cereal_residue) |>
        dplyr::mutate(method_residue = cereal_residue)
    }
  }
  if (any(is_lined)) {
    parts[[length(parts) + 1L]] <- wide[is_lined, , drop = FALSE] |>
      calculate_crop_residues(method = non_cereal_residue) |>
      dplyr::mutate(method_residue = non_cereal_residue)
  }
  if (any(is_palm)) {
    parts[[length(parts) + 1L]] <- .live_oil_palm_residues(
      wide[is_palm, , drop = FALSE],
      oil_palm_residue
    )
  }
  if (any(is_cane)) {
    parts[[length(parts) + 1L]] <- .live_sugar_cane_residues(
      wide[is_cane, , drop = FALSE],
      sugar_cane_residue,
      sugar_cane_data
    )
  }
  if (any(is_other)) {
    parts[[length(parts) + 1L]] <- wide[is_other, , drop = FALSE] |>
      calculate_crop_residues(method = other_residue) |>
      dplyr::mutate(method_residue = other_residue)
  }
  dplyr::bind_rows(parts)
}

# Wirsenius (2000) Table 3.16 regional ratios applied directly to live cereal
# production dry matter on Wirsenius's own region membership.
.live_cereal_wirsenius <- function(cereals) {
  bc <- whep::whep_coef_table("bio_coefs")
  ipf <- whep::items_prod_full
  rr <- whep::whep_coef_table("residue_recovery")

  item_chr <- as.character(cereals$item_prod_code)
  prod_dm_kgfm <- bc$product_dm_kgfm[data.table::chmatch(
    item_chr,
    as.character(bc$item_prod_code)
  )]
  cat_k <- as.character(ipf$Cat_Krausmann[data.table::chmatch(
    item_chr,
    as.character(ipf$item_prod_code)
  )])
  reg_w <- .residue_wirsenius_region(
    cereals$region_hanpp,
    cereals$region_un_sub
  )
  ratio_w <- .residue_ratio_lookup_vec(rr, cat_k, reg_w)
  if (any(is.na(ratio_w) & cereals$production_t > 0)) {
    bad <- sort(unique(cereals$item_prod_code[
      is.na(ratio_w) & cereals$production_t > 0
    ]))
    cli::cli_abort(
      c(
        "No Wirsenius residue:product ratio for some live cereal rows.",
        "i" = "Production item codes: {.val {bad}}."
      ),
      class = "whep_residue_pin_ratio"
    )
  }
  out <- cereals
  out$residue_dm_t <- out$production_t * prod_dm_kgfm * ratio_w
  out$method_residue <- rep.int("wirsenius", nrow(out))
  out
}

.residue_ratio_lookup_vec <- function(rr, cat_k, reg) {
  rr_cat <- as.character(rr$cat_krausmann)
  rr_reg <- as.character(rr$region_krausmann)
  u_cat <- unique(rr_cat[!is.na(rr_cat)])
  u_reg <- unique(rr_reg[!is.na(rr_reg)])
  n_cat <- length(u_cat)
  mat <- rep.int(NA_real_, n_cat * length(u_reg))
  ok_rr <- !is.na(rr_cat) & !is.na(rr_reg)
  idx <- data.table::chmatch(rr_cat[ok_rr], u_cat) +
    (data.table::chmatch(rr_reg[ok_rr], u_reg) - 1L) * n_cat
  mat[idx] <- as.numeric(rr$residue_dm_product_dm[ok_rr])
  c_id <- data.table::chmatch(as.character(cat_k), u_cat)
  r_id <- data.table::chmatch(as.character(reg), u_reg)
  mat[c_id + (r_id - 1L) * n_cat]
}

.live_oil_palm_residues <- function(palm, method) {
  # Malaysia, 2010: fronds 46 + trunks 14 Mt DM (Agensi Inovasi Malaysia 2013,
  # National Biomass Strategy 2020, Exhibit 1) on 4.85 Mha planted (p. 10), or
  # over FAOSTAT's 83,090,935 t of fresh fruit bunches (whep#1424).
  if (identical(method, "per_hectare")) {
    return(dplyr::mutate(
      palm,
      residue_dm_t = .data$area_ha * (60e6 / 4.85e6),
      method_residue = "malaysia_nbs_per_hectare"
    ))
  }
  dplyr::mutate(
    palm,
    residue_dm_t = .data$production_t * (60e6 / 83090935),
    method_residue = "malaysia_nbs_per_product"
  )
}

.live_sugar_cane_residues <- function(cane, method, supplied = NULL) {
  if (identical(method, "supplied")) {
    return(.live_sugar_cane_supplied(cane, supplied))
  }
  # Hassuani, da Silva & Neves (2005), Proc. ISSCT 25, p. 394: 140 kg DM/t
  # fresh stalk provisional transfer model (whep#1551).
  dplyr::mutate(
    cane,
    residue_dm_t = .data$production_t * 0.14,
    method_residue = "hassuani_2005_provisional"
  )
}

.live_sugar_cane_supplied <- function(cane, supplied) {
  .check_cane_supplied_data(supplied)
  cane_key <- tibble::new_tibble(
    .subset(cane, c("year", "polity_code")),
    nrow = nrow(cane)
  )
  if (anyDuplicated(cane_key) > 0L) {
    cli::cli_abort(
      "Multiple rows identify the same sugar cane polity-year; totals are ambiguous.",
      class = "whep_residue_anchor_duplicate",
      duplicate_rows = cane
    )
  }
  sup_cols <- c("reporting_polity_code", "year", "residue_dm_t", "source")
  sup_tbl <- tibble::new_tibble(
    .subset(supplied, sup_cols),
    nrow = nrow(supplied)
  )
  missing <- dplyr::anti_join(
    cane,
    sup_tbl,
    by = c("polity_code" = "reporting_polity_code", "year"),
    na_matches = "never"
  )
  if (nrow(missing) > 0L) {
    cli::cli_abort(
      "Supplied gross cane trash is missing for {nrow(missing)} polity-year rows.",
      class = "whep_cane_missing_data",
      missing_rows = missing
    )
  }
  cane |>
    dplyr::left_join(
      sup_tbl,
      by = c("polity_code" = "reporting_polity_code", "year"),
      relationship = "many-to-one",
      na_matches = "never"
    ) |>
    dplyr::mutate(
      method_residue = paste0("supplied_gross_dm:", .data$source)
    ) |>
    dplyr::select(-"source")
}

.live_finalise_residues <- function(priced) {
  ipf <- whep::items_prod_full
  ipf_idx <- data.table::chmatch(
    as.character(priced$item_prod_code),
    as.character(ipf$item_prod_code)
  )
  cat_1 <- ipf$Cat_1[ipf_idx]
  herb_woody <- ipf$Herb_Woody[ipf_idx]
  name_bio <- as.character(ipf$Name_biomass[ipf_idx])

  # Convert dry matter to fresh residue using each crop's `Residue_kgDM_kgFM`
  # from `biomass_coefs` (so Oil palm uses 0.396 from whep#1516 and Sugar cane
  # uses 0.48 from whep#1551).
  bm <- whep::biomass_coefs
  bm_kgdm <- bm$Residue_kgDM_kgFM
  bm_name <- as.character(bm$Name_biomass)
  bm_ok <- !is.na(bm_kgdm) & !duplicated(bm_name)
  kgdm <- bm_kgdm[bm_ok][data.table::chmatch(name_bio, bm_name[bm_ok])]

  res_code <- data.table::fifelse(
    cat_1 %in% c("Cereals", "Pulses"),
    2105L,
    data.table::fifelse(
      !is.na(herb_woody) & herb_woody == "Woody",
      2107L,
      2106L
    )
  )
  val_dm <- as.numeric(priced$residue_dm_t)
  val <- data.table::fifelse(
    !is.na(kgdm) & kgdm > 0,
    val_dm / kgdm,
    NA_real_
  )
  keep <- !is.na(val) & val > 0
  if (!any(keep)) {
    return(whep_carry_access(.empty_crop_residues(), priced))
  }
  dt <- data.table::setDT(list(
    year = priced$year[keep],
    polity_code = as.character(priced$polity_code[keep]),
    item_cbs_code_crop = priced$item_cbs_code_crop[keep],
    item_cbs_code_residue = res_code[keep],
    method_residue = priced$method_residue[keep],
    value = val[keep],
    value_dm = val_dm[keep]
  ))
  by_cols <- c(
    "year",
    "polity_code",
    "item_cbs_code_crop",
    "item_cbs_code_residue",
    "method_residue"
  )
  agg <- dt[,
    lapply(.SD, sum, na.rm = TRUE),
    by = by_cols,
    .SDcols = c("value", "value_dm")
  ]
  pos <- agg[["value"]] > 0
  if (!any(pos)) {
    return(whep_carry_access(.empty_crop_residues(), priced))
  }
  v_pos <- agg[["value"]][pos]
  vdm_pos <- agg[["value_dm"]][pos]
  out <- tibble::new_tibble(
    list(
      year = agg[["year"]][pos],
      polity_code = agg[["polity_code"]][pos],
      item_cbs_code_crop = agg[["item_cbs_code_crop"]][pos],
      item_cbs_code_residue = agg[["item_cbs_code_residue"]][pos],
      value = v_pos,
      value_dm = vdm_pos,
      residue_kgdm_kgfm = vdm_pos / v_pos,
      method_residue = agg[["method_residue"]][pos]
    ),
    nrow = length(v_pos)
  ) |>
    whep_carry_access(priced)
  .attach_polity_code_metadata(out, role = "reporting") |>
    whep_carry_access(priced)
}

.empty_crop_residues <- function() {
  base <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    item_cbs_code_crop = integer(),
    item_cbs_code_residue = integer(),
    value = double(),
    value_dm = double(),
    residue_kgdm_kgfm = double(),
    method_residue = character()
  )
  .attach_polity_code_metadata(base, role = "reporting")
}

# The gross crop-residue base behind `get_primary_residues()` (whep#1448).
#
# The `crop_residues` pin's residue is the predecessor's harvest-index model:
# product times the `kg_residue_kg_product_FM` ratio of `biomass_coefs`, times
# the region's Wirsenius (2000) Table 3.16 residue:product ratio over West
# Europe's, times a harvest-index change factor per region and year (see
# `.residue_gross_from_recovered()`). Read as gross residue, world cereal
# residue in dry matter was 16% above the only published global series,
# Smerald, Rahimi & Scheer (2023), doi:10.1038/s41597-023-02587-0, and 25%
# above their constant-ratio method in every year. Three things made it so:
#
# 1. The regional ratio was looked up by `regions_full$region_HANPP`, which
#    carries Wirsenius's eight region NAMES but not his membership: Southeast
#    Asia, Russia, Belarus and the Caucasus took South & Central Asia's ratio
#    (whep#1430). That is a lookup error and is corrected for every crop here.
# 2. The regional factor was Wirsenius's ratio over West Europe's, which is
#    only coherent if `biomass_coefs` holds the West Europe ratio. For cereals
#    it does not (wheat 1.34, barley 1.18, sorghum 1.70 and maize 0.96 kg DM
#    per kg DM, against Wirsenius's West Europe 1.0, 1.0, 1.2 and 1.2).
# 3. Wirsenius's ratios are early-1990s harvest indices, applied unchanged to
#    every year after 2000.
#
# Cereals are therefore recomputed from the pin's own production and harvested
# area with `calculate_crop_residues()`, the estimator that already gives the
# soil carbon and nitrogen chain its residue (`.sci_npp_from_primary_prod()`),
# so both sides of WHEP read the same straw (whep#1003). `"wirsenius"` keeps the
# predecessor's model with 1. and 2. corrected.
#
# The anchor error of 2. is not a cereal one. For the non-cereal crops that
# IPCC Table 11.2 gives a line of their own, the pin sat 1.4 times above that
# line for soybean and potato and 1.9 times for cassava, but at a third to a
# half of it for the pulses (2010, dry matter, whep#1518), and applying Table
# 3.16 directly does not cure it (soybean would fall to 0.86 of IPCC). Those
# crops are therefore estimated from yield in the same way as cereals,
# selected by `non_cereal`. Every other crop keeps the pin's ratio with 1.
# corrected: IPCC gives it no line, and no published global series exists to
# check a replacement against (whep#1399).

# Correct the pin's gross residue and stamp each row with how it was priced.
# Cereal rows with an area are recomputed by `method`, and the rows of a
# non-cereal crop with its own IPCC line by `non_cereal` unless that is
# `"pin"`; every other row keeps the pin's ratio, re-keyed on Wirsenius's own
# region membership.
.residue_ratio_corrected <- function(
  residues,
  products,
  method,
  non_cereal = "pin"
) {
  has_area <- !is.na(residues$polity_code)
  cereal <- .residue_is_cereal(residues$item_prod) & has_area
  lined <- !cereal &
    has_area &
    non_cereal != "pin" &
    .residue_has_ipcc_line(residues$item_prod)
  others <- residues[!cereal & !lined, ] |>
    .residue_ratio_membership() |>
    dplyr::mutate(method_residue = "pin")
  cereals <- residues[cereal, ]
  if (nrow(cereals) > 0L) {
    cereals <- if (method == "wirsenius") {
      .residue_cereal_wirsenius(cereals)
    } else {
      .residue_from_yield(cereals, products, method)
    }
  }
  non_cereals <- residues[lined, ]
  if (nrow(non_cereals) > 0L) {
    non_cereals <- .residue_from_yield(non_cereals, products, non_cereal)
  }
  dplyr::bind_rows(others, cereals, non_cereals) |>
    whep_carry_access(residues, products)
}

# The non-cereal crops IPCC (2006) Table 11.2 (pp. 11.17-11.18) gives a
# yield-dependent above-ground residue line of their own, keyed by the
# `ipcc_crop` of `ipcc_crop_mapping.csv`, with the Table 11.2 row each one
# reads. The 2019 Refinement's Table 11.2 (updated, p. 11.19) repeats the
# same slopes and intercepts. "Tubers" is IPCC's own crop class, "modelled
# after potatoes" (2006, note c); cassava, sweet potato, yams and the other
# roots read it through the mapping the soil chain already uses. The other
# non-cereal rows of `ipcc_residue_coefs.csv` (rapeseed, sunflower, sugar
# beet, sugar cane, cotton, fibres, tree crops, vegetables, forages) are not
# Table 11.2 lines, or are not a harvested-product residue, so those crops
# keep the pin's ratio. `test_residue_base.R` checks that the shipped
# coefficients still equal the printed ones.
.residue_ipcc_lines <- function() {
  tibble::tribble(
    ~ipcc_crop       , ~table_11_2_row  , ~slope_ag , ~intercept_ag_dm_t_ha ,
    "Soybeans"       , "Soyabean"       ,      0.93 ,                  1.35 ,
    "Groundnuts"     , "Peanut (w/pod)" ,      1.07 ,                  1.54 ,
    "Dry_beans"      , "Dry bean"       ,      0.36 ,                  0.68 ,
    "Peas"           , "Beans & pulses" ,      1.13 ,                  0.85 ,
    "Chickpeas"      , "Beans & pulses" ,      1.13 ,                  0.85 ,
    "Lentils"        , "Beans & pulses" ,      1.13 ,                  0.85 ,
    "Pulses_other"   , "Beans & pulses" ,      1.13 ,                  0.85 ,
    "Potatoes"       , "Potato"         ,      0.10 ,                  1.06 ,
    "Cassava"        , "Tubers"         ,      0.10 ,                  1.06 ,
    "Sweet_potatoes" , "Tubers"         ,      0.10 ,                  1.06 ,
    "Other_roots"    , "Tubers"         ,      0.10 ,                  1.06
  )
}

.residue_item_prod_code_vec <- function(item_prod) {
  ip <- whep::items_prod
  keep <- !duplicated(ip$item_prod_code)
  idx <- data.table::chmatch(
    as.character(item_prod),
    as.character(ip$item_prod_name[keep])
  )
  as.character(ip$item_prod_code[keep][idx])
}

# Whether each pin crop name maps, through its production item code, to a
# non-cereal crop with its own IPCC Table 11.2 line.
.residue_has_ipcc_line <- function(item_prod) {
  codes <- .residue_item_prod_code_vec(item_prod)
  codes %in% .residue_ipcc_line_codes()
}

# The production item codes of those non-cereal crops, the key the soil
# carbon and nitrogen chain selects the same rows by (`.sci_crop_npp()`,
# whep#1609). Cereals are excluded: they take the cereal method first.
.residue_ipcc_line_codes <- function() {
  whep::whep_coef_table("ipcc_crop_mapping") |>
    dplyr::filter(.data$ipcc_crop %in% .residue_ipcc_lines()$ipcc_crop) |>
    dplyr::pull("item_prod_code") |>
    as.character() |>
    setdiff(.residue_cereal_codes())
}

# Whether each pin crop name is a cereal: its CBS item belongs to the
# `Cereals` commodity group of `items_full`, the scope of the Smerald et al.
# (2023) series these rows are checked against (`validation/residue_base_dm.R`).
.residue_is_cereal <- function(item_prod) {
  cereal_names <- whep::items_prod_full |>
    dplyr::filter(.data$item_prod_code %in% .residue_cereal_codes()) |>
    dplyr::pull("item_prod")
  as.character(item_prod) %in% cereal_names
}

# The production item codes of those cereals, the key the soil carbon and
# nitrogen chain selects the same rows by (`.sci_crop_npp()`).
.residue_cereal_codes <- function() {
  cereal_cbs <- whep::items_full |>
    dplyr::filter(.data$comm_group == "Cereals") |>
    dplyr::pull("item_cbs_code")
  whep::items_prod_full |>
    dplyr::filter(.data$item_cbs_code %in% cereal_cbs) |>
    dplyr::pull("item_prod_code") |>
    as.character()
}

# Re-key the pin's regional residue:product ratio on Wirsenius's membership.
# The predecessor multiplied by `residue_dm_product_dm` of the area's HANPP
# region; dividing that out and multiplying by the ratio of its Wirsenius
# region changes nothing else in the row. Rows with no area reach no region
# and keep the pin's figure, as in `.residue_gross_from_recovered()`.
.residue_ratio_membership <- function(dt) {
  ratios <- .residue_polity_ratios(dt)
  has_pol <- !is.na(dt$polity_code)
  if (!any(has_pol)) {
    return(dt)
  }
  out <- dt
  out$prod_ygpit_mg[has_pol] <- out$prod_ygpit_mg[has_pol] *
    ratios$ratio_wirsenius[has_pol] /
    ratios$ratio_hanpp[has_pol]
  out
}

# Wirsenius (2000) Table 3.16 applied directly: residue dry matter is product
# dry matter times the ratio of the area's Wirsenius region, times the pin's
# own harvest-index change factor for the row's HANPP region and year. That
# factor is not shipped, but it is what is left of a pin row once the
# `biomass_coefs` ratio and the HANPP regional factor are divided out, so the
# row is rescaled by the Wirsenius ratio over the predecessor's
# `biomass_coefs` ratio times its regional factor. The result stays fresh
# matter, through the same `Residue_kgDM_kgFM` that converts it back.
.residue_cereal_wirsenius <- function(rows) {
  coefs <- .residue_biomass_ratio(rows$name_biomass)
  ratios <- .residue_polity_ratios(rows)
  bm_ratio <- coefs$biomass_ratio_dm[data.table::chmatch(
    as.character(rows$name_biomass),
    as.character(coefs$name_biomass)
  )]
  out <- rows
  out$prod_ygpit_mg <- out$prod_ygpit_mg *
    ratios$ratio_wirsenius /
    (bm_ratio * ratios$ratio_hanpp / ratios$ratio_west_europe)
  out$method_residue <- rep.int("wirsenius", nrow(out))
  out
}

# The `biomass_coefs` residue:product ratio in dry matter per dry matter,
# keyed on the pin's `name_biomass`, as the predecessor applied it.
.residue_biomass_ratio <- function(names_biomass) {
  coefs <- whep::biomass_coefs |>
    tibble::as_tibble() |>
    dplyr::filter(.data$Name_biomass %in% names_biomass) |>
    dplyr::distinct(
      name_biomass = .data$Name_biomass,
      biomass_ratio_dm = .data$kg_residue_kg_product_FM *
        .data$Residue_kgDM_kgFM /
        .data$Product_kgDM_kgFM
    )
  missing <- setdiff(
    unique(names_biomass),
    coefs$name_biomass[
      !is.na(coefs$biomass_ratio_dm)
    ]
  )
  if (length(missing) > 0L) {
    cli::cli_abort(
      c(
        "No {.field biomass_coefs} residue:product ratio for the cereal
         residue of {.val {missing}}.",
        "i" = "The {.val wirsenius} method needs it to divide the
          predecessor's ratio out of the pin."
      ),
      class = "whep_residue_cereal_unpriced"
    )
  }
  coefs
}

# Crop category of each pin crop name, as `.residue_pin_recovery_rates()`
# resolves it: production item code first, then `Cat_Krausmann`.
.residue_item_category_vec <- function(item_prod) {
  ipf <- whep::items_prod_full
  ipf_codes <- as.character(ipf$item_prod_code)
  keep <- !duplicated(ipf_codes)
  codes <- .residue_item_prod_code_vec(item_prod)
  as.character(ipf$Cat_Krausmann[keep][data.table::chmatch(
    codes,
    ipf_codes[keep]
  )])
}

# Row-aligned Wirsenius Table 3.16 ratios for a `polity_code`-keyed residue
# table via direct `chmatch()` into `whep::polity_regions` (zero `area_code`
# needed and no year-free territorial join).
.residue_polity_ratios <- function(dt) {
  ratios <- whep::whep_coef_table("residue_recovery")
  pr <- whep::polity_regions
  pidx <- data.table::chmatch(as.character(dt$polity_code), pr$polity_code)
  region_hanpp <- pr$region_hanpp[pidx]
  region_un_sub <- pr$region_un_sub[pidx]
  region_wirsenius <- .residue_wirsenius_region(region_hanpp, region_un_sub)
  cat_k <- .residue_item_category_vec(dt$item_prod)

  rr_cat <- as.character(ratios$cat_krausmann)
  rr_reg <- as.character(ratios$region_krausmann)
  u_cat <- unique(rr_cat[!is.na(rr_cat)])
  u_reg <- unique(rr_reg[!is.na(rr_reg)])
  n_cat <- length(u_cat)
  r_mat <- rep.int(NA_real_, n_cat * length(u_reg))
  ok_rr <- !is.na(rr_cat) & !is.na(rr_reg)
  r_idx <- data.table::chmatch(rr_cat[ok_rr], u_cat) +
    (data.table::chmatch(rr_reg[ok_rr], u_reg) - 1L) * n_cat
  r_mat[r_idx] <- as.numeric(ratios$residue_dm_product_dm[ok_rr])

  c_id <- data.table::chmatch(cat_k, u_cat)
  h_id <- data.table::chmatch(as.character(region_hanpp), u_reg)
  w_id <- data.table::chmatch(as.character(region_wirsenius), u_reg)
  we_id <- data.table::chmatch("West Europe", u_reg)

  out <- tibble::new_tibble(
    list(
      item_prod = dt$item_prod,
      ratio_hanpp = r_mat[c_id + (h_id - 1L) * n_cat],
      ratio_wirsenius = r_mat[c_id + (w_id - 1L) * n_cat],
      ratio_west_europe = r_mat[c_id + (we_id - 1L) * n_cat]
    ),
    nrow = nrow(dt)
  )
  has_pol <- !is.na(dt$polity_code)
  .check_residue_ratios(out[has_pol, , drop = FALSE])
  out
}

# A pin row with an area whose ratio cannot be found was not written by the
# rule being corrected. `.residue_gross_from_recovered()` has already refused a
# row whose recovery rate is missing, and both live in one table, so this
# only fires if the table loses a row.
.check_residue_ratios <- function(out) {
  bad <- is.na(out$ratio_hanpp) |
    is.na(out$ratio_wirsenius) |
    is.na(out$ratio_west_europe)
  if (!any(bad)) {
    return(invisible(NULL))
  }
  crops <- sort(unique(as.character(out$item_prod[bad])))
  cli::cli_abort(
    c(
      "No Wirsenius residue:product ratio for some crop residue rows.",
      "i" = "Crops: {.val {crops}}."
    ),
    class = "whep_residue_pin_ratio"
  )
}

# Wirsenius's own region for a row, from its HANPP region and UN M49
# sub-region (whep#1398, whep#1430). The HANPP labels carry Wirsenius's eight
# region NAMES but not his membership (Table 3.1, p. 58): HANPP files Southeast
# Asia, Russia and Belarus, and the Caucasus under South and Central Asia,
# where Wirsenius has them in East Asia, East Europe and North Africa & West
# Asia. `residue_feed_regions.csv` lists the (HANPP, sub-region) pairs that
# differ; every other pair keeps its HANPP label. The table and this helper
# are the ones PR #1431 (Wirsenius Table 3.20 feed shares) introduces, so the
# feed shares, the recovery rates and the residue ratio share one membership.
#
# Not separable on these two labels, and so left on the HANPP label: Greece,
# Serbia and Montenegro, which Wirsenius has in East Europe (Yugoslavia) and
# HANPP in West Europe, and which share their pair with Italy, Spain and
# Portugal.
.residue_wirsenius_region <- function(region_hanpp, region_un_sub) {
  rh <- as.character(region_hanpp)
  rs <- as.character(region_un_sub)
  n_h <- length(rh)
  n_s <- length(rs)
  if (n_h == 0L && n_s == 0L) {
    return(character(0L))
  }
  if (n_h != n_s && n_h != 1L && n_s != 1L) {
    cli::cli_abort(
      c(
        "{.arg region_hanpp} and {.arg region_un_sub} must have compatible lengths.",
        "i" = "Got lengths {n_h} and {n_s}."
      ),
      class = "whep_residue_region_length"
    )
  }
  if (n_h == 0L || n_s == 0L) {
    return(character(0L))
  }
  if (n_h == 1L && n_s > 1L) {
    rh <- rep.int(rh, n_s)
  } else if (n_s == 1L && n_h > 1L) {
    rs <- rep.int(rs, n_h)
  }
  overrides <- whep::whep_coef_table("residue_feed_regions")
  ov_h <- as.character(overrides$region_hanpp)
  ov_s <- as.character(overrides$region_un_sub)
  ov_w <- as.character(overrides$region_wirsenius)
  if (length(ov_h) == 0L) {
    return(rh)
  }
  # A NA sub-region is a key here (the USSR row), and chmatch matches NA to NA.
  u_h <- unique(ov_h)
  u_s <- unique(ov_s)
  n_uh <- length(u_h)
  ov_mat <- rep.int(NA_character_, n_uh * length(u_s))
  ov_idx <- data.table::chmatch(ov_h, u_h) +
    (data.table::chmatch(ov_s, u_s) - 1L) * n_uh
  ov_mat[ov_idx] <- ov_w

  h_idx <- data.table::chmatch(rh, u_h)
  hit <- which(!is.na(h_idx))
  if (length(hit) == 0L) {
    return(rh)
  }
  s_idx <- data.table::chmatch(rs[hit], u_s)
  ok <- !is.na(s_idx)
  if (!any(ok)) {
    return(rh)
  }
  hit_ok <- hit[ok]
  ov_val <- ov_mat[h_idx[hit_ok] + (s_idx[ok] - 1L) * n_uh]
  rep_mask <- !is.na(ov_val)
  if (any(rep_mask)) {
    rh[hit_ok[rep_mask]] <- ov_val[rep_mask]
  }
  rh
}

# Residue from the pin's own production and harvested area, through
# `calculate_crop_residues()` with its modern-variety harvest-index correction
# (keyed on the HANPP region, the membership that table is written in). The
# pin's `Product` rows equal the `primary_prod` pin's tonnes, so the crop base
# is the one the residue rows were built on. The result is stored as fresh
# matter through the crop's own `Residue_kgDM_kgFM`, the coefficient
# `get_primary_residues()` converts it back with, so `value_dm` is the
# estimator's dry matter. Used for cereals and for the non-cereal crops with
# their own IPCC line.
#
# Each crop books its residue to one CBS residue item in the pin (Straw, or
# Other crop residues for fonio, soybean or potato), which the residue rows
# give; the production rows drive the estimate. A production row whose pin
# residue is 0 because the predecessor's recovery rate was 0 (potato or dry
# beans in West Europe) gets its residue here: the residue exists, and the
# recovery rate downstream decides how much of it leaves the field.
.residue_from_yield <- function(rows, products, method) {
  items <- .residue_yield_items(rows)
  crops <- .residue_yield_production(products, items$item_prod)
  .check_yield_products(rows, crops)
  pr <- whep::polity_regions
  pidx <- data.table::chmatch(as.character(crops$polity_code), pr$polity_code)
  has_area <- rlang::has_name(crops, "area")
  in_cols <- list(
    year = crops$year,
    polity_code = crops$polity_code,
    item_prod = crops$item_prod,
    item_prod_code = .residue_item_prod_code_vec(crops$item_prod),
    production_t = crops$production_t,
    area_ha = crops$area_ha,
    region_hanpp = pr$region_hanpp[pidx]
  )
  if (has_area) {
    in_cols <- c(in_cols[1L], list(area = crops$area), in_cols[-1L])
  }
  priced <- tibble::new_tibble(in_cols, nrow = nrow(crops)) |>
    calculate_crop_residues(method = method) |>
    .check_yield_priced()

  it_idx <- data.table::chmatch(
    as.character(priced$item_prod),
    as.character(items$item_prod)
  )
  out_cols <- list(
    year = priced$year,
    polity_code = priced$polity_code,
    item_prod = priced$item_prod,
    item_cbs = items$item_cbs[it_idx],
    item_cbs_crop = items$item_cbs_crop[it_idx],
    name_biomass = items$name_biomass[it_idx],
    product_residue = rep.int("Residue", nrow(priced)),
    prod_ygpit_mg = priced$residue_dm_t / items$residue_kgdm_kgfm[it_idx],
    method_residue = rep.int(method, nrow(priced))
  )
  if (has_area) {
    out_cols <- c(out_cols[1L], list(area = priced$area), out_cols[-1L])
  }
  tibble::new_tibble(out_cols, nrow = nrow(priced)) |>
    whep_carry_access(rows, products)
}

# The residue item, CBS crop and biomass name each crop books its residue
# under, and that biomass name's residue dry-matter content. One per crop: a
# crop whose residue the pin split over two items could not be recomputed
# from one production row without choosing a split.
.residue_yield_items <- function(rows) {
  items <- unique(data.table::setDT(list(
    item_prod = rows$item_prod,
    item_cbs = rows$item_cbs,
    item_cbs_crop = rows$item_cbs_crop,
    name_biomass = rows$name_biomass
  )))
  split <- unique(items$item_prod[duplicated(items$item_prod)])
  if (length(split) > 0L) {
    cli::cli_abort(
      c(
        "The crop-residue pin books one crop's residue under more than one
         item: {.val {split}}.",
        "i" = "Its residue is recomputed from production, one residue row per
          crop, so the split cannot be kept."
      ),
      class = "whep_residue_split_items"
    )
  }
  bm <- whep::biomass_coefs
  bm_ok <- !duplicated(bm$Name_biomass)
  kgdm_idx <- data.table::chmatch(
    as.character(items$name_biomass),
    as.character(bm$Name_biomass[bm_ok])
  )
  tibble::new_tibble(
    list(
      item_prod = items$item_prod,
      item_cbs = items$item_cbs,
      item_cbs_crop = items$item_cbs_crop,
      name_biomass = items$name_biomass,
      residue_kgdm_kgfm = bm$Residue_kgDM_kgFM[bm_ok][kgdm_idx]
    ),
    nrow = nrow(items)
  )
}

# Production (t fresh) and harvested area (ha) per area, crop and year, from
# the pin's `Product` rows.
.residue_yield_production <- function(products, crops) {
  if (!all(c("prod_ygpit_mg", "area_ygpit_ha") %in% names(products))) {
    cli::cli_abort(
      "The crop-residue pin has no {.field area_ygpit_ha} column, so crop
       residue cannot be estimated from yield.",
      class = "whep_residue_no_product"
    )
  }
  keep <- !is.na(products$polity_code) &
    data.table::chmatch(
      as.character(products$item_prod),
      as.character(crops),
      nomatch = 0L
    ) >
      0L
  has_area <- rlang::has_name(products, "area")
  if (!any(keep)) {
    empty_cols <- list(
      year = products$year[0L],
      polity_code = products$polity_code[0L],
      item_prod = products$item_prod[0L],
      production_t = numeric(),
      area_ha = numeric()
    )
    if (has_area) {
      empty_cols <- c(
        empty_cols[1:3],
        list(area = products$area[0L]),
        empty_cols[4:5]
      )
    }
    return(
      tibble::new_tibble(empty_cols, nrow = 0L) |>
        whep_carry_access(products)
    )
  }
  by_cols <- c("year", "polity_code", "item_prod")
  dt <- data.table::setDT(list(
    year = products$year[keep],
    polity_code = products$polity_code[keep],
    item_prod = products$item_prod[keep],
    production_t = as.numeric(products$prod_ygpit_mg[keep]),
    area_ha = as.numeric(products$area_ygpit_ha[keep])
  ))
  agg <- dt[,
    lapply(.SD, sum, na.rm = TRUE),
    by = by_cols,
    .SDcols = c("production_t", "area_ha")
  ]
  if (has_area) {
    first_i <- which(!duplicated(dt, by = by_cols))
    area_first <- products$area[keep][first_i]
  }
  pos <- agg[["production_t"]] > 0
  out_cols <- list(
    year = agg[["year"]][pos],
    polity_code = agg[["polity_code"]][pos],
    item_prod = agg[["item_prod"]][pos],
    production_t = agg[["production_t"]][pos],
    area_ha = agg[["area_ha"]][pos]
  )
  if (has_area) {
    out_cols <- c(
      out_cols[1:3],
      list(area = area_first[pos]),
      out_cols[4:5]
    )
  }
  tibble::new_tibble(out_cols, nrow = sum(pos)) |>
    whep_carry_access(products)
}

# Every residue row must have the production it is recomputed from,
# and every production row the harvested area the yield-dependent estimate
# needs. Without either, the residue would come out as zero and be dropped: an
# absent input read as no residue. Neither happens on the real pin.
.check_yield_products <- function(rows, crops) {
  keys <- c("year", "polity_code", "item_prod")
  has_mass <- !is.na(rows$prod_ygpit_mg) & rows$prod_ygpit_mg > 0
  if (any(has_mass)) {
    r_dt <- unique(data.table::setDT(list(
      year = rows$year[has_mass],
      polity_code = rows$polity_code[has_mass],
      item_prod = rows$item_prod[has_mass]
    )))
    c_dt <- data.table::setDT(list(
      year = crops$year,
      polity_code = crops$polity_code,
      item_prod = crops$item_prod
    ))
    orphan_dt <- r_dt[!c_dt, on = keys]
    n_orphan <- nrow(orphan_dt)
    orphan_items <- orphan_dt[["item_prod"]]
  } else {
    n_orphan <- 0L
    orphan_items <- character()
  }
  no_area_mask <- is.na(crops$area_ha) | crops$area_ha <= 0
  n_no_area <- sum(no_area_mask)
  if (n_orphan == 0L && n_no_area == 0L) {
    return(invisible(NULL))
  }
  bad <- sort(unique(c(orphan_items, crops$item_prod[no_area_mask])))
  cli::cli_abort(
    c(
      "Crop residue cannot be recomputed from the pin's production.",
      "i" = "{n_orphan} residue rows have no production row and {n_no_area}
        production rows have no harvested area.",
      "i" = "Crops: {.val {bad}}."
    ),
    class = "whep_residue_no_product"
  )
}

# `calculate_crop_residues()` fills a crop it has no coefficient for with zero.
# For a crop with production that would be residue silently lost.
.check_yield_priced <- function(x) {
  bad <- x$production_t > 0 &
    (is.na(x$residue_dm_t) | x$residue_dm_t <= 0)
  if (!any(bad)) {
    return(x)
  }
  crops <- sort(unique(as.character(x$item_prod[bad])))
  cli::cli_abort(
    c(
      "No residue estimate for crops with production: {.val {crops}}.",
      "i" = "{.fn calculate_crop_residues} has no coefficient for them."
    ),
    class = "whep_residue_unpriced"
  )
}

# Residue anchored on a field measurement (whep#1424, whep#1551) ---------------
#
# For oil palm and sugar cane the pin's ratio is not corrected but REPLACED:
# the anchor is a gross field residue in its own right, so it runs after
# `.residue_gross_from_recovered()` and `.residue_ratio_corrected()` and owes
# nothing to the pin's residue figure. Running it before them would divide an
# anchored gross residue by the pin's recovery rate a second time. The pin's
# residue rows are still read, and still checked by both steps, because they
# say which (area, year) pairs carry the crop's residue.
#
# The anchored dry matter is stored as fresh mass through the same
# `Residue_kgDM_kgFM` that `.add_residue_dm_content()` applies afterwards, so
# `value_dm` comes out equal to the anchor.

# Oil palm (whep#1424). The pin's oil palm residue is not a plausible field
# residue: read as gross residue it is more than an oil palm plantation's whole
# above-ground net primary production, fruit included (see
# `get_primary_residues()`).
.residue_oil_palm_anchored <- function(residues, products, method) {
  if (method == "pin") {
    return(residues)
  }
  # Malaysia, 2010: fronds 46 + trunks 14 Mt DM (Agensi Inovasi Malaysia 2013,
  # National Biomass Strategy 2020, Exhibit 1) on 4.85 Mha planted (p. 10), or
  # over FAOSTAT's 83,090,935 t of fresh fruit bunches.
  anchor <- list(
    name_biomass = "Oil palm",
    label = "oil palm",
    product = "fruit",
    rate = switch(
      method,
      per_product = 60e6 / 83090935,
      per_hectare = 60e6 / 4.85e6
    ),
    basis = if (method == "per_hectare") "area_ygpit_ha" else "prod_ygpit_mg",
    method_residue = paste0("malaysia_nbs_", method),
    arg = "oil_palm_residue",
    class = "whep_oil_palm_no_product"
  )
  .residue_anchored(residues, products, anchor)
}

# Gross field tops and leaves, before recovery/burning/use; excludes bagasse.
# Hassuani, da Silva & Neves (2005), Proc. ISSCT 25, p. 394, reports a
# Brazilian field-experiment average of 140 kg DM/t fresh stalk across cane
# variety, age and soil conditions. This is a PROVISIONAL transfer model,
# not a universal crop constant. Its boundary matches the gross field pool
# needed here; cleaning/recovery efficiencies are separate in the source.
# Thompson (1966), p. 333, explicitly rejects one ratio for all conditions;
# Donaldson et al. (2008), pp. 533-534, excludes tops and its N14 equation
# cannot be applied without cultivar information. Neither validates 0.14
# globally. The source-derived proxy replaces an undocumented fixed biomass
# partition, not a demonstrated impossible pin value. Local gross DM can be
# supplied explicitly; missing local coverage never falls back to the proxy.
# Decision: whep-sugar-cane-trash-per-tonne; whep#1551.
.residue_sugar_cane_anchored <- function(
  residues,
  products,
  method,
  supplied = NULL
) {
  if (method == "supplied") {
    return(.residue_cane_supplied(residues, supplied))
  }
  if (method == "pin") {
    return(residues)
  }
  anchor <- list(
    name_biomass = "Sugarcane",
    label = "sugar cane",
    product = "cane",
    rate = 0.14,
    basis = "prod_ygpit_mg",
    method_residue = "hassuani_2005_provisional",
    arg = "sugar_cane_residue",
    class = "whep_sugar_cane_no_product"
  )
  .residue_anchored(residues, products, anchor)
}

# Replace one crop's residue rows by `anchor$rate` tonnes of dry matter per
# unit of the crop's `anchor$basis` (tonnes of product or hectares).
.residue_anchored <- function(residues, products, anchor) {
  if (!rlang::has_name(residues, "name_biomass")) {
    return(whep_carry_access(residues, products))
  }
  is_crop <- residues$name_biomass %in% anchor$name_biomass
  if (!any(is_crop)) {
    return(whep_carry_access(residues, products))
  }
  rest <- tibble::new_tibble(
    .subset(residues[!is_crop, , drop = FALSE], names(residues)),
    nrow = sum(!is_crop)
  )
  crop <- .residue_anchored_rows(
    residues[is_crop, , drop = FALSE],
    dplyr::filter(products, .data$name_biomass %in% anchor$name_biomass),
    anchor
  )
  out <- dplyr::bind_rows(rest, crop)
  tibble::new_tibble(.subset(out, names(out)), nrow = nrow(out)) |>
    whep_carry_access(residues, products)
}

.residue_anchored_rows <- function(residue, products, anchor) {
  kgdm <- .residue_anchor_kgdm(anchor$name_biomass)
  keyed <- .residue_anchor_keys(residue, products)
  residue <- keyed$residue
  products <- keyed$products
  .check_anchor_unique(residue)
  .check_anchor_unique(products)
  basis <- .residue_anchor_basis(products, anchor)
  .check_residue_anchor_basis(residue, basis, anchor)
  residue |>
    dplyr::left_join(
      basis,
      by = c("year", "anchor_polity_code", "anchor_source_code"),
      relationship = "many-to-one"
    ) |>
    dplyr::mutate(
      prod_ygpit_mg = .data$anchor_basis * anchor$rate / kgdm,
      method_residue = anchor$method_residue
    ) |>
    dplyr::select(
      -dplyr::all_of(c(
        "anchor_basis",
        "anchor_polity_code",
        "anchor_source_code"
      ))
    )
}

.residue_anchor_basis <- function(products, anchor) {
  if (!rlang::has_name(products, anchor$basis)) {
    cli::cli_abort(
      c(
        "The crop-residue pin has no {.field {anchor$basis}} column, which the
         {anchor$label} residue anchor needs.",
        "i" = "Use {.code {anchor$arg} = \"pin\"} to keep the pin's own
          {anchor$label} residue."
      ),
      class = c(anchor$class, "whep_residue_anchor_no_product")
    )
  }
  values <- products[[anchor$basis]]
  if (!is.numeric(values) || any(!is.finite(values)) || any(values < 0)) {
    cli::cli_abort(
      "Residue anchor product inputs must be supplied, finite and nonnegative.",
      class = "whep_residue_anchor_bad_product",
      product_rows = products
    )
  }
  dplyr::summarise(
    products,
    anchor_basis = sum(.data[[anchor$basis]]),
    .by = c("year", "anchor_polity_code", "anchor_source_code")
  )
}

# A residue row with no product row would come out `NA`, then sum to zero and
# be dropped by `get_primary_residues()`: an absent input turned into no
# residue. Refuse instead. No cli pluralisation markers, for the reason
# `.warn_residues_no_area()` gives.
.check_residue_anchor_basis <- function(residue, basis, anchor) {
  orphan <- dplyr::anti_join(
    residue,
    basis,
    by = c("year", "anchor_polity_code", "anchor_source_code")
  )
  if (nrow(orphan) == 0L) {
    return(invisible(NULL))
  }
  n_orphan <- nrow(orphan)
  labels <- unique(paste(orphan$area, orphan$year))
  cli::cli_abort(
    c(
      "{n_orphan} {anchor$label} residue rows have no {anchor$product} row to
       anchor on.",
      "i" = "Area and year: {.val {labels}}.",
      "i" = "Use {.code {anchor$arg} = \"pin\"} to keep the pin's own
        {anchor$label} residue."
    ),
    class = c(anchor$class, "whep_residue_anchor_no_product")
  )
}

.residue_anchor_kgdm <- function(
  name_biomass,
  biomass_coefs = whep::biomass_coefs
) {
  kgdm <- biomass_coefs$Residue_kgDM_kgFM[
    biomass_coefs$Name_biomass %in% name_biomass
  ]
  if (length(kgdm) != 1L || !is.finite(kgdm) || kgdm <= 0 || kgdm > 1) {
    cli::cli_abort(
      "{.field biomass_coefs} has no single finite fraction in (0, 1] for {.val {name_biomass}}
       {.field Residue_kgDM_kgFM}, which its residue anchor needs."
    )
  }
  kgdm
}

# Source labels are read once to make local pin-source codes. Resolved rows
# match only on canonical reporting polity and year. The bounded legacy
# adapter retains any still-unresolved source rows (not pseudo-polities), with
# a warning listing the exact label/year/code. Tanzania 1961-1963 now resolves
# to `F215-1961-1964` at Boundary 1 in `.resolve_pin_polity()` (whep#1613), so
# zero rows in the frozen 2025 pin trigger this fallback.
.residue_anchor_keys <- function(residue, products) {
  labels <- unique(c(residue[["area"]], products[["area"]]))
  residue <- .residue_anchor_identity(residue, labels)
  products <- .residue_anchor_identity(products, labels)
  unresolved <- dplyr::bind_rows(residue, products) |>
    dplyr::filter(is.na(.data$anchor_polity_code)) |>
    dplyr::distinct(.data$area, .data$year, .data$anchor_source_code)
  if (nrow(unresolved) > 0L) {
    unresolved_labels <- paste(unresolved$area, unresolved$year)
    cli::cli_warn(
      c(
        "Residue anchor retains {nrow(unresolved)} unresolved source keys.",
        "i" = "Local source codes match only within this pin; polity remains NA.",
        "i" = "Unresolved labels/years: {.val {unresolved_labels}}."
      ),
      class = "whep_residue_anchor_source_identity",
      unresolved_keys = unresolved
    )
  }
  list(residue = residue, products = products)
}

.residue_anchor_identity <- function(x, labels) {
  .check_anchor_year(x)
  x <- tibble::new_tibble(.subset(x, names(x)), nrow = nrow(x))
  if (!rlang::has_name(x, "area")) {
    x <- ensure_columns(x, tibble::tibble(area = character()))
  }
  anchor_pol <- as.character(x$polity_code)
  missing <- is.na(anchor_pol) &
    (is.na(x$area) | !nzchar(stringr::str_trim(x$area)))
  if (any(missing)) {
    cli::cli_abort(
      "An unresolved residue anchor needs a nonempty pin-source label.",
      class = "whep_residue_anchor_missing_identity",
      missing_rows = x[missing, ]
    )
  }
  dplyr::mutate(
    x,
    anchor_polity_code = anchor_pol,
    anchor_source_code = dplyr::if_else(
      is.na(.data$anchor_polity_code),
      match(.data$area, labels),
      0L
    )
  )
}

.check_anchor_year <- function(x) {
  if (
    !rlang::has_name(x, "year") ||
      !is.numeric(x$year) ||
      any(!is.finite(x$year)) ||
      any(x$year != floor(x$year))
  ) {
    cli::cli_abort(
      "Residue anchor years must be supplied finite annual identifiers.",
      class = "whep_residue_anchor_bad_year",
      invalid_rows = x
    )
  }
  invisible(x)
}

.check_anchor_unique <- function(residue) {
  keys <- c("year", "anchor_polity_code", "anchor_source_code")
  key_tbl <- tibble::new_tibble(.subset(residue, keys), nrow = nrow(residue))
  if (anyDuplicated(key_tbl) > 0L) {
    cli::cli_abort(
      "Multiple rows identify the same crop anchor; their totals are ambiguous.",
      class = "whep_residue_anchor_duplicate",
      duplicate_rows = residue
    )
  }
  invisible(residue)
}

.check_cane_data_method <- function(method, supplied) {
  if (method != "supplied" && !is.null(supplied)) {
    cli::cli_abort(
      "Use {.code sugar_cane_residue = \"supplied\"} to use local cane data.",
      class = "whep_cane_unused_data"
    )
  }
  if (method == "supplied") {
    .check_cane_supplied_data(supplied)
  }
  invisible(NULL)
}

.check_cane_supplied_data <- function(x) {
  required <- c("reporting_polity_code", "year", "residue_dm_t", "source")
  if (!inherits(x, "data.frame") || !all(rlang::has_name(x, required))) {
    cli::cli_abort(
      "Supplied cane data needs {.field {required}}.",
      class = "whep_cane_invalid_data"
    )
  }
  req_tbl <- tibble::new_tibble(.subset(x, required), nrow = nrow(x))
  key_tbl <- tibble::new_tibble(
    .subset(x, c("reporting_polity_code", "year")),
    nrow = nrow(x)
  )
  invalid <- !is.numeric(x$residue_dm_t) ||
    !is.numeric(x$year) ||
    anyNA(req_tbl) ||
    any(!is.finite(x$residue_dm_t)) ||
    any(!is.finite(x$year)) ||
    any(x$year != floor(x$year)) ||
    !is.character(x$source) ||
    !is.character(x$reporting_polity_code) ||
    any(x$residue_dm_t < 0) ||
    any(!nzchar(stringr::str_trim(x$source))) ||
    any(!nzchar(stringr::str_trim(x$reporting_polity_code))) ||
    anyDuplicated(key_tbl) > 0L
  if (invalid) {
    cli::cli_abort(
      "Supplied cane data needs unique polity-years, nonnegative finite DM and sources.",
      class = "whep_cane_invalid_data"
    )
  }
  invisible(x)
}

.residue_cane_supplied <- function(residues, supplied) {
  .check_cane_supplied_data(supplied)
  cane <- residues$name_biomass %in% "Sugarcane"
  if (!any(cane)) {
    return(whep_carry_access(residues, supplied))
  }
  rows <- .residue_anchor_identity(residues[cane, ], unique(residues[["area"]]))
  .check_anchor_unique(rows)
  sup_cols <- c("reporting_polity_code", "year", "residue_dm_t", "source")
  sup_tbl <- tibble::new_tibble(
    .subset(supplied, sup_cols),
    nrow = nrow(supplied)
  )
  missing <- dplyr::anti_join(
    rows,
    sup_tbl,
    by = c("anchor_polity_code" = "reporting_polity_code", "year"),
    na_matches = "never"
  )
  if (nrow(missing) > 0L) {
    cli::cli_abort(
      "Supplied gross cane trash is missing for {nrow(missing)} polity-year rows.",
      class = "whep_cane_missing_data",
      missing_rows = missing
    )
  }
  out <- .residue_cane_join(rows, sup_tbl)
  rest <- tibble::new_tibble(
    .subset(residues[!cane, , drop = FALSE], names(residues)),
    nrow = sum(!cane)
  )
  bound <- dplyr::bind_rows(rest, out)
  tibble::new_tibble(.subset(bound, names(bound)), nrow = nrow(bound)) |>
    whep_carry_access(residues, supplied)
}

.residue_cane_join <- function(rows, supplied) {
  kgdm <- .residue_anchor_kgdm("Sugarcane")
  rows |>
    dplyr::left_join(
      dplyr::select(
        supplied,
        "reporting_polity_code",
        "year",
        "residue_dm_t",
        "source"
      ),
      by = c("anchor_polity_code" = "reporting_polity_code", "year"),
      relationship = "many-to-one",
      na_matches = "never"
    ) |>
    dplyr::mutate(
      prod_ygpit_mg = .data$residue_dm_t / kgdm,
      method_residue = paste0("supplied_gross_dm:", .data$source)
    ) |>
    dplyr::select(
      -dplyr::all_of(
        c("anchor_polity_code", "anchor_source_code", "residue_dm_t", "source")
      )
    )
}
