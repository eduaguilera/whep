#' IPCC Tier 1 enteric CH4.
#'
#' `options$enteric_ef_source` selects the emission factors: `"ipcc_2019"`
#' (default) reads [ipcc_enteric_ef_tier1] through
#' `.join_enteric_ef_ipcc_2019()`, `"as_shipped"` the `ipcc_2019_enteric_ef_*`
#' tables WHEP read before whep#601, which hold 2006 and unpublished values.
#' `method_enteric` records which (`enteric_ef_ipcc_2019` or
#' `enteric_ef_as_shipped`).
#' @noRd
.calc_enteric_ch4_tier1 <- function(data, options = list()) {
  opt <- .manure_options(options)
  source <- opt$enteric_ef_source
  data$species_gen <- .get_general_species(data$species, opt$camelid_mapping)
  data$method_enteric <- rep("IPCC_2019_Tier1", nrow(data))
  data <- .stamp_camelid_borrow(data, "method_enteric", opt$camelid_mapping)

  data <- if (source %in% c("ipcc_2019", "ipcc_2019_refinement")) {
    .join_enteric_ef_ipcc_2019(data, source = source)
  } else {
    .join_enteric_ef_as_shipped(data)
  }

  data$enteric_ch4_tier1 <- .animal_count(data) * data$enteric_ef_kgch4
  drop_cols <- intersect(c("ef_cattle", "ef_other"), names(data))
  if (length(drop_cols) > 0L) {
    data <- dplyr::select(data, -dplyr::all_of(drop_cols))
  }
  data
}

#' IPCC 2019 Tier 2 enteric CH4.
#' @noRd
.calc_enteric_ch4_tier2 <- function(data) {
  if (!rlang::has_name(data, "gross_energy")) {
    cli::cli_abort(
      "{.fun .calc_enteric_ch4_tier2} requires {.var gross_energy}. \\
       Run {.fun estimate_energy_demand} first."
    )
  }

  # The method label is set before the Ym join, not after it: `.join_ym()`
  # stamps the diet assumption onto it, and a later assignment would erase it.
  if (!rlang::has_name(data, "species_gen")) {
    data$species_gen <- .get_general_species(data$species)
  } else if (anyNA(data$species_gen)) {
    na_sg <- is.na(data$species_gen)
    data$species_gen[na_sg] <- .get_general_species(data$species[na_sg])
  }
  data$method_enteric <- rep("IPCC_2019_Tier2", nrow(data))

  data <- .join_ym(data)

  energy_conversion <- livestock_constants$energy_content_ch4_mj_kg
  per_head <- data$gross_energy *
    (data$ym_factor / 100) *
    365 /
    energy_conversion
  data$enteric_ch4_per_head <- per_head
  data$enteric_ch4_tier2 <- .animal_count(data) * per_head
  data
}

# Private helpers ----

#' Tier 1 enteric EF from the shipped `ipcc_2019_enteric_ef_*` tables.
#'
#' These hold the 2006 Guidelines' Tables 10.10 and 10.11 with four cells
#' matching neither edition (see their `@source`); they are kept selectable so
#' figures WHEP published before whep#601 stay reproducible.
#' @noRd
.join_enteric_ef_as_shipped <- function(data) {
  cattle_ef <- ipcc_2019_enteric_ef_cattle |>
    dplyr::rename(ef_cattle = ef_kg_head_yr)
  other_ef <- ipcc_2019_enteric_ef_other |>
    dplyr::rename(ef_other = ef_kg_head_yr)
  data |>
    .join_enteric_ef_tier1(cattle_ef, other_ef) |>
    .stamp_assumption("method_enteric", "enteric_ef_as_shipped", TRUE)
}

#' Tier 1 enteric EF from the 2019 Refinement, Tables 10.10 and 10.11.
#'
#' Cattle and buffalo take their IPCC region's Table 10.11 (Updated) factor.
#' The other species take Table 10.10 (Updated), and for sheep, goats and
#' swine at the productivity system its footnote 1 assigns the region: "for
#' all regions other than North America, Europe and Oceania the Tier 1
#' default values are the low productivity EFs", so high productivity in
#' those four IPCC regions and low elsewhere (`.enteric_productivity()`).
#'
#' The edition publishes no factor for three kinds of row, and those keep the
#' as-shipped factor, stamped `enteric_ef_as_shipped_fallback` in
#' `method_enteric` so they can be counted: a regional or productivity-split
#' species on a row whose IPCC region does not resolve (the as-shipped
#' `"Global"` row then applies), buffalo in North America and Oceania, where
#' Table 10.11 records "no buffalo herds", and poultry, for which both
#' editions say "insufficient data for calculation" and the shipped table
#' holds 0.
#' @noRd
.join_enteric_ef_ipcc_2019 <- function(data, source = "ipcc_2019") {
  n <- nrow(data)
  has_region <- rlang::has_name(data, "region")
  region_added <- !has_region && .has_gleam_region_key(data)
  region <- if (has_region) {
    as.character(data$region)
  } else if (region_added) {
    .lve_ipcc_region_of(data)
  } else {
    rep(NA_character_, n)
  }

  key_tbl <- tibble::new_tibble(
    list(
      species = data$species,
      species_gen = data$species_gen,
      .ef_region = region
    ),
    nrow = n
  )
  km <- .lve_key_index(key_tbl, c("species", "species_gen", ".ef_region"))
  u_keys <- km$keys
  u_keys$.ef_category <- .enteric_ef_category(
    u_keys$species,
    u_keys$species_gen
  )
  u_keys$.ef_productivity <- .enteric_productivity(u_keys$.ef_region)

  looked <- .lookup_enteric_ef_ipcc_2019(u_keys, source = source)
  ef_2019_u <- looked$ef_2019
  ef_final_u <- ef_2019_u
  miss_u <- is.na(ef_2019_u)
  if (any(miss_u)) {
    miss_tbl <- tibble::tibble(
      .ef_row = which(miss_u),
      species = u_keys$species[miss_u],
      species_gen = u_keys$species_gen[miss_u]
    )
    if (has_region || region_added) {
      miss_tbl$region <- u_keys$.ef_region[miss_u]
    }
    shipped_miss <- miss_tbl |>
      .join_enteric_ef_as_shipped() |>
      dplyr::arrange(.data$.ef_row)
    ef_final_u[shipped_miss$.ef_row] <- shipped_miss$enteric_ef_kgch4
  }

  has_2019 <- !is.na(ef_2019_u)[km$idx]
  data$enteric_ef_kgch4 <- ef_final_u[km$idx]
  data |>
    .stamp_assumption(
      "method_enteric",
      paste0("enteric_ef_", source),
      has_2019
    ) |>
    .stamp_assumption(
      "method_enteric",
      "enteric_ef_as_shipped_fallback",
      !has_2019
    )
}

#' The 2019 Tier 1 factor per keyed row, `NA` where the edition has none.
#'
#' A category is in exactly one of three shapes in [ipcc_enteric_ef_tier1]
#' (or `get_ipcc_2019_refinement_coefs("enteric_ef")`): regional (cattle and
#' buffalo), split by productivity (sheep, goats, swine), or one value for
#' every region (the rest), so at most one of the three joins matches a row.
#' @noRd
.lookup_enteric_ef_ipcc_2019 <- function(keyed, source = "ipcc_2019") {
  ef <- if (identical(source, "ipcc_2019_refinement")) {
    get_ipcc_2019_refinement_coefs("enteric_ef") |>
      dplyr::filter(
        .data$tier_level == "Tier 1",
        !is.na(.data$ef_kg_ch4_head_yr)
      ) |>
      dplyr::transmute(
        region = .data$region,
        category = .data$category,
        productivity = dplyr::if_else(
          .data$productivity_system == "Mean",
          "All",
          .data$productivity_system
        ),
        ef_kg_head_yr = .data$ef_kg_ch4_head_yr
      )
  } else {
    dplyr::filter(ipcc_enteric_ef_tier1, edition == "ipcc_2019")
  }
  regional <- ef |>
    dplyr::filter(region != "All") |>
    dplyr::select(
      .ef_region = "region",
      .ef_category = "category",
      .ef_regional = "ef_kg_head_yr"
    )
  by_productivity <- ef |>
    dplyr::filter(region == "All", productivity != "All") |>
    dplyr::select(
      .ef_category = "category",
      .ef_productivity = "productivity",
      .ef_split = "ef_kg_head_yr"
    )
  flat <- ef |>
    dplyr::filter(region == "All", productivity == "All") |>
    dplyr::select(.ef_category = "category", .ef_flat = "ef_kg_head_yr")
  keyed |>
    dplyr::left_join(
      regional,
      by = c(".ef_region", ".ef_category"),
      na_matches = "never"
    ) |>
    dplyr::left_join(
      by_productivity,
      by = c(".ef_category", ".ef_productivity"),
      na_matches = "never"
    ) |>
    dplyr::left_join(flat, by = ".ef_category", na_matches = "never") |>
    dplyr::mutate(
      ef_2019 = dplyr::coalesce(.ef_regional, .ef_split, .ef_flat)
    )
}

#' The [ipcc_enteric_ef_tier1] category of each row.
#' @noRd
.enteric_ef_category <- function(species, species_gen) {
  dplyr::case_when(
    species_gen == "Cattle" & .is_dairy(species) ~ "Dairy Cattle",
    species_gen == "Cattle" ~ "Other Cattle",
    TRUE ~ species_gen
  )
}

#' The productivity system Table 10.10 (Updated) footnote 1 assigns a region.
#'
#' High in North America, Europe (both of WHEP's IPCC European regions) and
#' Oceania; low in every other region; `NA` where no region resolved, which
#' includes an explicit `"Global"`.
#' @noRd
.enteric_productivity <- function(region) {
  high <- c("North America", "Western Europe", "Eastern Europe", "Oceania")
  dplyr::case_when(
    is.na(region) | region == "Global" ~ NA_character_,
    region %in% high ~ "High",
    TRUE ~ "Low"
  )
}

#' Join Tier 1 enteric EF (cattle tables have regional detail).
#' @noRd
.join_enteric_ef_tier1 <- function(data, cattle_ef, other_ef) {
  region_added <- !rlang::has_name(data, "region") &&
    .has_gleam_region_key(data)
  if (region_added) {
    data <- .add_ipcc_region(data)
  }

  n <- nrow(data)
  if (n == 0L) {
    out <- data
    if (!rlang::has_name(out, "enteric_ef_kgch4")) {
      out$enteric_ef_kgch4 <- numeric(0L)
    }
    if (region_added) {
      out <- out |> dplyr::select(-dplyr::any_of("region"))
    }
    return(whep_carry_access(out, data))
  }

  # Buffalo uses Table 10.11 (other), not Table 10.10 (cattle); keep NA
  # species rows in `other_rows` so they stay aligned with NA_real_ EF.
  is_cattle <- !is.na(data$species_gen) & data$species_gen == "Cattle"
  cattle_idx <- which(is_cattle)
  other_idx <- which(!is_cattle)
  cattle_rows <- vctrs::vec_slice(data, cattle_idx)
  other_rows <- vctrs::vec_slice(data, other_idx)

  if (nrow(cattle_rows) > 0L) {
    cattle_rows <- .join_cattle_ef(cattle_rows, cattle_ef)
  }

  if (nrow(other_rows) > 0L) {
    other_rows <- .join_other_ef(other_rows, other_ef)
  }

  out <- dplyr::bind_rows(cattle_rows, other_rows)
  out <- vctrs::vec_slice(out, order(c(cattle_idx, other_idx))) |>
    dplyr::rename(
      enteric_ef_kgch4 = dplyr::any_of(
        c("ef_cattle", "ef_other", "enteric_ef_kgch4")
      )
    )
  if (region_added) {
    out <- out |> dplyr::select(-dplyr::any_of("region"))
  }
  whep_carry_access(out, data)
}

#' Derive the IPCC Tier-1 EF region from the row's territory.
#'
#' The IPCC 2019 Refinement EF tables (10.10, 10.14) use their own region
#' taxonomy, distinct from the GLEAM regions in gleam_geographic_hierarchy.
#' The gleam_region keys below match the values actually shipped in
#' gleam_geographic_hierarchy. Most GLEAM regions map directly; two are
#' judgement calls: GLEAM "Russian Federation" to IPCC "Eastern Europe" and
#' "West Asia & Northern Africa" to "Middle East". "Antarctica" has no IPCC
#' EF region and is intentionally left unmapped (no livestock countries).
#' @noRd
.add_ipcc_region <- function(data) {
  data$region <- .lve_ipcc_region_of(data)
  data
}

#' Map GLEAM regions onto the IPCC Tier-1 EF region vocabulary.
#' @noRd
.lve_gleam_to_ipcc_region <- function(gleam) {
  crosswalk <- tibble::tribble(
    ~gleam_region,
    ~region,
    "North America",
    "North America",
    "Russian Federation",
    "Eastern Europe",
    "Western Europe",
    "Western Europe",
    "Eastern Europe",
    "Eastern Europe",
    "West Asia & Northern Africa",
    "Middle East",
    "East Asia",
    "Asia",
    "Oceania",
    "Oceania",
    "South Asia",
    "Indian Subcontinent",
    "Central & South America",
    "Latin America",
    "Sub-Saharan Africa",
    "Africa"
  )
  crosswalk$region[match(gleam, crosswalk$gleam_region)]
}

#' Resolve IPCC Tier-1 EF region vector for `data` without mutating it.
#' @noRd
.lve_ipcc_region_of <- function(data) {
  .lve_gleam_to_ipcc_region(.gleam_region_of(data))
}

#' TRUE when the frame carries any key the GLEAM-region lookup can use.
#'
#' Accepts native `polity_code` / `reporting_polity_code`, explicit `iso3`, or
#' legacy `area_code` (resolved once at Boundary 1 via
#' `.resolve_livestock_polity()`).
#' @noRd
.has_gleam_region_key <- function(data) {
  any(rlang::has_name(
    data,
    c(
      "polity_code",
      "reporting_polity_code",
      "iso3",
      "area_code"
    )
  ))
}

#' GLEAM region per row, resolved natively from `polity_code` via
#' `whep::polity_regions$gleam_region`.
#'
#' Resolves the row's `polity_code` once at Boundary 1
#' (`.resolve_livestock_polity()`), looks it up in `whep::polity_regions` with
#' `.gleam_region_overrides()` on `polity_prefix` for dissolved federations and
#' small territories absent from GLEAM's 204-country table (whep#465), and falls
#' back to an explicit `iso3` column when supplied without a polity key.
#' @noRd
.gleam_region_of <- function(data) {
  pr <- whep::polity_regions
  pol <- .resolve_livestock_polity(data)
  by_pol <- .gleam_region_for_polity(pol, pr)
  if (!rlang::has_name(data, "iso3") || !anyNA(by_pol)) {
    return(by_pol)
  }
  miss <- is.na(by_pol)
  pr_iso <- pr[!is.na(pr$iso3c) & !is.na(pr$gleam_region), , drop = FALSE]
  iso_u <- unique(as.character(data$iso3[miss]))
  iso_reg <- pr_iso$gleam_region[match(iso_u, pr_iso$iso3c)]
  by_pol[miss] <- iso_reg[match(as.character(data$iso3[miss]), iso_u)]
  by_pol
}

#' Boundary-1 polity-key resolver for livestock emission tables.
#'
#' Trusts populated `polity_code` / `reporting_polity_code` directly (validated
#' via `.ensure_polity_key()`), resolves legacy `(area_code, year)` via
#' `.ensure_polity_key()`, and maps year-less legacy `area_code` frames via
#' `.current_area_lookup(include_unmapped = TRUE)`. Never attaches or carries
#' `area_code` downstream.
#' @noRd
.resolve_livestock_polity <- function(data) {
  n <- nrow(data)
  if (n == 0L) {
    return(character(0L))
  }
  has_pol <- .has_populated_polity_key(data, "polity_code") ||
    .has_populated_polity_key(data, "reporting_polity_code")
  if (has_pol) {
    key_cols <- intersect(
      c("polity_code", "reporting_polity_code", "area_code", "year"),
      names(data)
    )
    km <- .lve_key_index(data, key_cols)
    pol_u <- as.character(.ensure_polity_key(km$keys)$polity_code)
    return(pol_u[km$idx])
  }
  if (rlang::has_name(data, "area_code")) {
    if (rlang::has_name(data, "year")) {
      km <- .lve_key_index(data, c("area_code", "year"))
      pol_u <- as.character(.ensure_polity_key(km$keys)$polity_code)
      return(pol_u[km$idx])
    }
    lookup <- .current_area_lookup(include_unmapped = TRUE)
    return(as.character(lookup$polity_code)[
      match(as.integer(data$area_code), lookup$area_code)
    ])
  }
  rep(NA_character_, n)
}

#' Direct `polity_code` lookup into `whep::polity_regions$gleam_region`, with
#' polity-prefix overrides for dissolved federations and omitted micro-states.
#' @noRd
.gleam_region_for_polity <- function(
  polity_code,
  pr = whep::polity_regions
) {
  if (length(polity_code) == 0L) {
    return(character())
  }
  u <- unique(polity_code)
  by_pr <- pr$gleam_region[match(u, pr$polity_code)]
  miss <- is.na(by_pr) & !is.na(u)
  if (any(miss)) {
    overrides <- .gleam_region_overrides()
    prefix <- stringr::str_extract(u[miss], "^[^-]+")
    by_pr[miss] <- overrides$gleam_region[
      match(prefix, overrides$polity_prefix)
    ]
  }
  by_pr[match(polity_code, u)]
}

#' GLEAM regions for polities that `gleam_geographic_hierarchy` does not list.
#'
#' `gleam_geographic_hierarchy` covers the 204 modern sovereign states, so every
#' dissolved state and every ISO3 outside that list fell through to the Global
#' emission factor. MEASURED on the FAOSTAT production input: the reporting
#' areas that actually carry livestock heads and resolved to no GLEAM region
#' were USSR (10.2e9 head-years), RoW (1.45e9), Yugoslav SFR (6.7e8),
#' Czechoslovakia (4.1e8), Belgium-Luxembourg (3.0e8) and Serbia and Montenegro
#' (1.1e8).
#'
#' Keyed on `polity_prefix` (the entity token before the first `"-"`, e.g.
#' `"F228"` for all USSR / Russian Empire periods, `"F51"` for Czechoslovakia,
#' `"SCG"` for both `SCG-1992-2006` and `SCG-XK-1999-2006`), so every period of
#' these dissolved entities resolves natively on `polity_code` without walking
#' back through numeric area codes. The `polity_area_code` column is retained
#' solely for `R/energy_co2_extension.R` until that module migrates off numeric
#' area keys (#1674).
#'
#' Each region below is the one GLEAM itself assigns to ALL of the entity's
#' successor or member territories, so no weighting is involved:
#' BEL/LUX are both Western Europe; CZE/SVK are both Eastern Europe; the six
#' Yugoslav successors (HRV, SVN, SRB, BIH, MKD, MNE) are all Western Europe,
#' as are SRB/MNE for Serbia and Montenegro; GLEAM places the whole Caribbean
#' in Central & South America; and Nauru and Tuvalu are single Oceanian
#' territories GLEAM simply omits.
#'
#' The USSR is the one entity whose successors span four GLEAM regions
#' (Russian Federation, Eastern Europe, Western Europe for the Baltics, West
#' Asia & Northern Africa for Central Asia and the Caucasus). It takes the
#' region of its largest successor. MEASURED: the choice between
#' "Russian Federation" and "Eastern Europe" cannot change any published
#' number, because the IPCC crosswalk above sends both to IPCC
#' "Eastern Europe", and `gleam_animal_weights` ships rows for neither, so both
#' fall back to the same Global weights.
#'
#' Worldwide residual aggregates (`ROW-1850-2025`) are deliberately absent and
#' keep the Global default.
#' @noRd
.gleam_region_overrides <- function() {
  tibble::tribble(
    ~polity_prefix, ~polity_area_code, ~gleam_region,
    "BLX",          15L,               "Western Europe",
    "F51",          51L,               "Eastern Europe",
    "NRU",          148L,              "Oceania",
    "ANT",          151L,              "Central & South America",
    "SCG",          186L,              "Western Europe",
    "TUV",          227L,              "Oceania",
    "F228",         228L,              "Russian Federation",
    "F248",         248L,              "Western Europe"
  )
}

#' Join cattle-specific enteric EFs with regional fallback.
#' @noRd
.join_cattle_ef <- function(cattle_rows, cattle_ef) {
  cattle_category <- dplyr::case_when(
    .is_dairy(cattle_rows$species) ~ "Dairy Cattle",
    TRUE ~ "Other Cattle"
  )
  cattle_rows <- cattle_rows |>
    dplyr::mutate(cattle_category = cattle_category)

  if (rlang::has_name(cattle_rows, "region")) {
    cattle_rows <- cattle_rows |>
      dplyr::left_join(
        cattle_ef,
        by = c(
          "region" = "region",
          "cattle_category" = "category"
        )
      )
    # Global fallback for missing regions
    missing <- is.na(cattle_rows$ef_cattle)
    if (any(missing)) {
      global_ef <- cattle_ef |>
        dplyr::filter(region == "Global") |>
        dplyr::select(category, ef_global = ef_cattle)
      cattle_rows <- cattle_rows |>
        dplyr::left_join(
          global_ef,
          by = c("cattle_category" = "category")
        ) |>
        dplyr::mutate(
          ef_cattle = dplyr::coalesce(ef_cattle, ef_global)
        ) |>
        dplyr::select(-ef_global)
    }
  } else {
    global_ef <- cattle_ef |>
      dplyr::filter(region == "Global") |>
      dplyr::select(category, ef_cattle)
    cattle_rows <- cattle_rows |>
      dplyr::left_join(
        global_ef,
        by = c("cattle_category" = "category")
      )
  }

  cattle_rows |>
    dplyr::rename(enteric_ef_kgch4 = ef_cattle) |>
    dplyr::select(-cattle_category)
}

#' Join non-cattle enteric EFs.
#' Handles subcategories (e.g. "Swine - Market") by
#' matching on prefix when exact match fails.
#' @noRd
.join_other_ef <- function(other_rows, other_ef) {
  ef_tbl <- other_ef |>
    dplyr::select(category, ef_other)

  # Create aggregated EF for species with subcategories
  ef_agg <- ef_tbl |>
    dplyr::mutate(
      species_base = stringr::str_extract(
        category,
        "^[^-]+"
      ) |>
        stringr::str_trim()
    ) |>
    dplyr::summarise(
      ef_agg = mean(ef_other, na.rm = TRUE),
      .by = species_base
    )

  other_rows |>
    dplyr::left_join(
      ef_tbl,
      by = c("species_gen" = "category"),
      na_matches = "never"
    ) |>
    dplyr::left_join(
      ef_agg,
      by = c("species_gen" = "species_base"),
      na_matches = "never"
    ) |>
    dplyr::mutate(
      enteric_ef_kgch4 = dplyr::coalesce(ef_other, ef_agg)
    ) |>
    dplyr::select(-ef_other, -ef_agg)
}

#' Join Ym values from IPCC 2019 Table 10.13 with feed situation mapping.
#'
#' The Ym itself is never defaulted: a species with no Tier 2 Ym row keeps `NA`.
#' The former `coalesce(ym_percent, 6.5)` handed every unmatched species the
#' cattle/buffalo Ym of IPCC Table 10.13 as a bare number, which is wrong for
#' horses, mules, asses, swine and poultry -- IPCC defines no Tier 2 Ym for them
#' at all.
#'
#' A row with no diet does keep its methane, under a declared assumption: see
#' `.assume_missing_diet()`. Callers that want the diet chosen deliberately have
#' the `method_diet` ladder on [build_gridded_livestock_emissions()] and
#' [build_livestock_ghg_extension()], which resolves it before this point.
#' @noRd
.join_ym <- function(data) {
  ym_tbl <- ipcc_tier2_ym_values
  data <- .assume_missing_diet(data)

  if (!rlang::has_name(data, "system")) {
    data$system <- rep(NA_character_, nrow(data))
  }

  feed_sit <- data$diet_quality
  sys <- data$system
  feedlot_cats <- ym_tbl$category[ym_tbl$feed_situation == "Feedlot"]
  is_feedlot <- !is.na(sys) &
    sys == "Feedlot" &
    data$species_gen %in% feedlot_cats
  if (any(is_feedlot)) {
    feed_sit[is_feedlot] <- "Feedlot"
  }

  data$ym_factor <- .lve_map_pair(
    data$species_gen,
    feed_sit,
    function(sg, fs) {
      ym_tbl$ym_percent[match(
        paste(sg, fs, sep = "\r"),
        paste(ym_tbl$category, ym_tbl$feed_situation, sep = "\r")
      )]
    }
  )
  .warn_species_without_ym(data)
}

#' Declare the diet assumed for a row that carries none.
#'
#' A missing diet is not the `"Medium"` diet, but refusing the row excludes an
#' animal whose methane exists, so the row keeps its emissions and says which
#' diet it was given. `estimate_energy_demand()` already makes exactly this
#' assumption one step upstream -- an absent diet leaves `de_percent` at
#' `livestock_constants$default_de_percent`, which is the Medium diet's DE% --
#' so aborting here refused a gross energy that had already been computed under
#' the same assumption.
#'
#' MEASURED: the assumption moves no Ym. `ipcc_tier2_ym_values` gives one Ym per
#' species irrespective of diet (cattle and buffalo 6.5, sheep 6.7, goats 5.5,
#' camels 5.0); only the `"Feedlot"` situation differs, and that comes from
#' `system`, not from `diet_quality`. Where the diet does bite is DE% upstream,
#' which is why the stamp matters more than the number.
#'
#' Callers that want the choice made deliberately have the `method_diet` ladder,
#' which resolves the diet before this point and never reaches here.
#' @noRd
.assume_missing_diet <- function(data) {
  if (!rlang::has_name(data, "diet_quality")) {
    data <- dplyr::mutate(data, diet_quality = NA_character_)
  }
  gap <- is.na(data$diet_quality)
  if (!any(gap)) {
    return(data)
  }
  assumed <- .assumed_diet_quality()
  cli::cli_warn(c(
    "!" = "{sum(gap)} row{?s} {?has/have} no {.field diet_quality}.",
    i = "Assumed the IPCC {.val {assumed}} diet and stamped it in
         {.field method_enteric}.",
    i = "Resolve it with the {.arg method_diet} ladder, e.g.
         {.val national_feed}, to choose it deliberately."
  ))
  data$diet_quality[gap] <- assumed
  .stamp_assumption(data, "method_enteric", "diet_assumed_medium", gap)
}

#' The diet assumed when a row carries none.
#' @noRd
.assumed_diet_quality <- function() {
  "Medium"
}

#' Warn where a resolvable animal has no Tier 2 Ym.
#'
#' Only rows whose gross energy did resolve are worth reporting: a row with no
#' gross energy is already unresolved for other reasons and is reported by the
#' caller. A row with gross energy but no Ym is the case the old bare 6.5
#' default hid.
#' @noRd
.warn_species_without_ym <- function(data) {
  if (!rlang::has_name(data, "gross_energy")) {
    return(data)
  }
  miss <- !is.na(data$gross_energy) & is.na(data$ym_factor)
  if (!any(miss)) {
    return(data)
  }
  affected <- unique(data$species_gen[miss])
  cli::cli_warn(c(
    "!" = "No Tier 2 methane conversion factor (Ym) for
      {.val {affected}}: their enteric CH4 is {.val NA}, not zero.",
    i = "IPCC 2019 Vol.4 Ch.10 Table 10.13 defines Ym for ruminants and
         camels only; use Tier 1 for the others."
  ))
  data
}
