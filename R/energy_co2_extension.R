#' Build the livestock energy-use CO2 footprint extension (meat only).
#'
#' @description
#' Aggregate GLEAM 3.0 on-farm (direct) and feed-production (embedded) energy
#' use into a footprint extension keyed by `(year, area_code, item_cbs_code)`,
#' expressed in kilograms of carbon-dioxide equivalent (CO2e). This is the
#' energy slice of the livestock greenhouse-gas basket and is designed to be
#' summed with [build_livestock_ghg_extension()] (enteric and manure CH4/N2O),
#' which keys on the same live-animal sectors.
#'
#' The GLEAM energy emission factors are expressed per kilogram of **live
#' weight** (see [gleam_energy_use_ef]), which is well defined for meat but not
#' for milk or eggs, so the extension covers **meat only**: bovine
#' (`item_cbs_code` 961 non-dairy cattle and 946 buffalo), sheep (976) and goat
#' (1016), pig (1049 and 1051) and broiler-chicken (1053) meat. Milk and eggs
#' keep their CH4/N2O but get no energy CO2.
#'
#' For each meat group the live weight produced is recovered from FAOSTAT
#' carcass production divided by a GLEAM dressing fraction
#' ([gleam_dressing_percentages]), multiplied by a per-country energy intensity
#' (embedded + direct), and then attributed to the contributing live-animal
#' sectors in proportion to their slaughtered head counts. Because GLEAM reports
#' its factors by production system and climate zone but the package has no
#' country-level system or climate shares, the intensities are collapsed to one
#' value per country by an unweighted mean across systems and climate zones;
#' this choice is recorded in `method_energy`. A meat group with carcass output
#' but no slaughtered-head counts keeps its energy CO2e, split equally across
#' the group's live-animal sectors, and triggers a warning.
#'
#' `gleam_geographic_hierarchy` is the country universe of the whole extension,
#' so a reporting area absent from it gets no energy intensity and its meat
#' production leaves the extension. That affects both the aggregate reporting
#' buckets (`polity_area_code` 999 "Rest of World" and the continental residuals
#' 901-906) and the dissolved entities GLEAM's present-day country table cannot
#' carry (USSR, Czechoslovakia, Yugoslavia, Belgium-Luxembourg, Serbia and
#' Montenegro). The size of that loss is now **reported** on every build rather
#' than left to be inferred, and three opt-in treatments recover it instead of
#' losing it: `unclassified = "polity_region"` groups the **live** reporting
#' areas GLEAM omits (today Nauru and Tuvalu) from the polity crosswalk,
#' `unclassified = "historical_region"` additionally groups the **dissolved**
#' entities from the membership they themselves held while they existed, and
#' `unclassified = "global_mean"` prices **every** unclassifiable area at the
#' world-mean GLEAM intensity. The default keeps the historical behaviour; see
#' whep#415, whep#492 and whep#553.
#'
#' @param method Estimation method. Only `"gleam"` (default), the GLEAM 3.0
#'   per-live-weight factors, is currently available.
#' @param data Optional named list of pre-loaded inputs to avoid remote reads:
#'   `primary_prod` (the [get_primary_production()] output). It falls back to
#'   its reader when absent.
#' @param unclassified How to treat reporting areas `gleam_geographic_hierarchy`
#'   has no row for, and which therefore get no country energy intensity.
#'   `"drop"` (default) keeps the historical behaviour: their meat production
#'   leaves the extension, and a warning says how much. `"polity_region"` gives
#'   the **live, self-reporting** ones among them a grouping derived from their
#'   polity in `polity_area_crosswalk`, running GLEAM's own scheme rules on that
#'   continent, and marks those rows `"GLEAM_3.0_energy_meat_polity_region"`;
#'   the aggregate buckets and dissolved entities still drop.
#'   `"historical_region"` does everything `"polity_region"` does and also
#'   groups the **dissolved** entities (USSR, Czechoslovakia, the Yugoslav SFR,
#'   Belgium-Luxembourg, Serbia and Montenegro, the Netherlands Antilles) from
#'   the OECD and EU membership they held while they existed, marking those rows
#'   `"GLEAM_3.0_energy_meat_historical_region"`.
#'   `"global_mean"` instead prices every unclassifiable area at the unweighted
#'   world mean of the published GLEAM factors, marking those rows
#'   `"GLEAM_3.0_energy_meat_global_mean"`.
#' @param example If `TRUE`, return a small fixture instead of reading remote
#'   data. Defaults to `FALSE`.
#'
#' @return A tibble with columns `year`, `area_code`, `item_cbs_code`,
#'   `impact_u` (energy-use emissions in kilograms CO2e) and `method_energy`
#'   (`"GLEAM_3.0_energy_meat"`, `"GLEAM_3.0_energy_meat_polity_region"` for
#'   rows grouped from the polity crosswalk,
#'   `"GLEAM_3.0_energy_meat_historical_region"` for dissolved entities grouped
#'   from their own era's memberships, or
#'   `"GLEAM_3.0_energy_meat_global_mean"` for rows priced at the world mean),
#'   plus the polity columns below.
#'
#' @inheritSection whep_polity_columns Polity columns
#'
#' @export
#'
#' @examples
#' build_energy_co2_extension(example = TRUE)
build_energy_co2_extension <- function(
  method = c("gleam"),
  data = list(),
  unclassified = c("drop", "polity_region", "historical_region", "global_mean"),
  example = FALSE
) {
  method <- match.arg(method)
  unclassified <- rlang::arg_match(unclassified)
  if (isTRUE(example)) {
    return(.example_energy_co2_extension())
  }

  primary_prod <- if (is.null(data$primary_prod)) {
    get_primary_production()
  } else {
    data$primary_prod
  }
  primary_prod <- .ensure_polity_key(primary_prod)

  hierarchy <- .energy_hierarchy(unclassified)
  intensity <- .energy_intensity_by_country(hierarchy)
  by_group <- .energy_co2e_by_group(
    primary_prod,
    intensity,
    unclassified,
    hierarchy
  )
  by_group |>
    .energy_allocate_to_sectors(primary_prod) |>
    .energy_finalise_extension(method) |>
    .attach_polity_label_meta() |>
    whep_carry_access(primary_prod, hierarchy, intensity)
}

# ---- meat-group definitions ----------------------------------------------

# One row per meat group: the carcass `item_cbs_code`, the GLEAM species to
# read embedded and direct energy factors from, the herd (shared by both
# stages) and the embedded grouping scheme (direct is always the detailed-15
# scheme).
.energy_meat_groups <- function() {
  tibble::tribble(
    ~grp, ~meat_code, ~emb_species, ~dir_species, ~herd, ~emb_scheme,
    "bovine", 2731L, "cattle", "large_ruminants", "non_dairy", "development3",
    "mutton_goat", 2732L, "small_ruminants", "small_ruminants", "non_dairy",
    "development3",
    "pig", 2733L, "pigs", "pigs", NA_character_, "region5",
    "poultry", 2734L, "chickens", "chickens", "broilers", "region5"
  )
}

# The live-animal sectors that share each meat group's CO2e, in proportion to
# slaughtered head counts (same energy intensity, so this only sets the key).
.energy_sector_map <- function() {
  tibble::tribble(
    ~grp, ~item_cbs_code,
    "bovine", 961L,
    "bovine", 946L,
    "mutton_goat", 976L,
    "mutton_goat", 1016L,
    "pig", 1049L,
    "pig", 1051L,
    "poultry", 1053L
  )
}

# ---- country -> grouping crosswalk ----------------------------------------

# UN list of Least Developed Countries (2021), used by the GLEAM
# "development3" grouping (OECD / least developed / others).
.energy_ldc_iso3 <- function() {
  c(
    "AFG",
    "AGO",
    "BGD",
    "BEN",
    "BTN",
    "BFA",
    "BDI",
    "KHM",
    "CAF",
    "TCD",
    "COM",
    "COD",
    "DJI",
    "ERI",
    "ETH",
    "GMB",
    "GIN",
    "GNB",
    "HTI",
    "KIR",
    "LAO",
    "LSO",
    "LBR",
    "MDG",
    "MWI",
    "MLI",
    "MRT",
    "MOZ",
    "MMR",
    "NPL",
    "NER",
    "RWA",
    "STP",
    "SEN",
    "SLE",
    "SLB",
    "SOM",
    "SSD",
    "SDN",
    "TLS",
    "TGO",
    "TUV",
    "UGA",
    "TZA",
    "YEM",
    "ZMB"
  )
}

# Live non-aggregate polities absent from `gleam_geographic_hierarchy`.
# `gleam_geographic_hierarchy` is parsed verbatim from the GLEAM workbook, so
# omitted live polities warn under `unclassified = "drop"` and are grouped from
# `whep::polity_regions` under `unclassified = "polity_region"` (whep#415).
.areas_gleam_cannot_group <- function() {
  gaps <- .energy_self_reporting_gaps() |>
    dplyr::filter(
      .data$polity_type != "aggregate",
      !is.na(.data$end_year),
      .data$end_year >= 2020L
    ) |>
    dplyr::arrange(dplyr::desc(.data$end_year), .data$polity_code)
  gaps[
    !duplicated(gaps$iso3),
    c("polity_code", "polity_name", "iso3", "continent", "gleam_region"),
    drop = FALSE
  ]
}

# Polities in `whep::polities` / `whep::polity_regions` carrying an ISO3 absent
# from `gleam_geographic_hierarchy`. Both live omissions and dissolved entities
# are filters on this single polity-native set.
.energy_self_reporting_gaps <- function() {
  pol <- whep::polities
  pr <- whep::polity_regions
  pol_codes <- .subset2(pol, "polity_code")
  idx <- match(pol_codes, .subset2(pr, "polity_code"))
  iso3 <- .subset2(pr, "iso3c")[idx]
  keep <- !is.na(iso3) & !iso3 %in% gleam_geographic_hierarchy$iso3
  tibble::tibble(
    polity_code = as.character(pol_codes[keep]),
    polity_name = as.character(.subset2(pr, "polity_name")[idx[keep]]),
    polity_type = as.character(.subset2(pol, "polity_type")[keep]),
    iso3 = as.character(iso3[keep]),
    continent = as.character(.subset2(pr, "continent")[idx[keep]]),
    gleam_region = as.character(.subset2(pr, "gleam_region")[idx[keep]]),
    end_year = as.integer(.subset2(pol, "end_year")[keep])
  )
}

# Map `.gleam_region_overrides()` onto `iso3` regardless of whether the shared
# override table is keyed by `iso3`, `polity_code`, or legacy `polity_area_code`.
.energy_gleam_overrides <- function() {
  overrides <- .gleam_region_overrides()
  if (rlang::has_name(overrides, "iso3")) {
    return(tibble::tibble(
      iso3 = as.character(overrides$iso3),
      gleam_region = as.character(overrides$gleam_region)
    ))
  }
  if (rlang::has_name(overrides, "polity_code")) {
    pr <- whep::polity_regions
    iso3 <- pr$iso3c[match(as.character(overrides$polity_code), pr$polity_code)]
    keep <- !is.na(iso3)
    return(tibble::tibble(
      iso3 = as.character(iso3[keep]),
      gleam_region = as.character(overrides$gleam_region[keep])
    ))
  }
  cw <- whep::polity_area_crosswalk
  iso3 <- as.character(cw$area_iso3c)[
    match(overrides$polity_area_code, cw$polity_area_code)
  ]
  keep <- !is.na(iso3)
  tibble::tibble(
    iso3 = iso3[keep],
    gleam_region = as.character(overrides$gleam_region[keep])
  )
}

.warn_areas_gleam_cannot_group <- function(
  unclassified = "drop",
  gaps = .areas_gleam_cannot_group()
) {
  if (nrow(gaps) == 0L) {
    return(invisible(NULL))
  }
  n_gaps <- nrow(gaps)
  areas <- sort(gaps$polity_name)
  if (unclassified %in% .energy_derived_treatments()) {
    cli::cli_inform(c(
      "i" = "{n_gaps} live reporting area{?s} {?has/have} no row in
         {.field gleam_geographic_hierarchy} and {?is/are} grouped from
         {.field polity_regions} instead: {.val {areas}}.",
      "i" = "Those rows are labelled
         {.val GLEAM_3.0_energy_meat_polity_region}; see whep#415."
    ))
    return(invisible(NULL))
  }
  cli::cli_warn(c(
    "!" = "GLEAM cannot classify {n_gaps} live reporting area{?s}: no row in
       {.field gleam_geographic_hierarchy}, so the energy extension drops their
       production.",
    "i" = "Areas: {.val {areas}}.",
    "i" = "Set {.arg unclassified} to {.val polity_region} to group them from
       {.field polity_regions} instead. Which treatment is right is a modelling
       decision; see whep#415."
  ))
  invisible(NULL)
}

# The two treatments that DERIVE a grouping for an area GLEAM omits, rather than
# dropping it or averaging the world. `"historical_region"` is a superset of
# `"polity_region"`: it adds the dissolved entities to the live areas.
.energy_derived_treatments <- function() {
  c("polity_region", "historical_region")
}

.inform_dissolved_grouped <- function(rows = .energy_dissolved_rows()) {
  if (nrow(rows) == 0L) {
    return(invisible(NULL))
  }
  n <- nrow(rows)
  cli::cli_inform(c(
    "i" = "{n} dissolved reporting entit{?y/ies} {?is/are} grouped from the
       OECD and EU membership {?it/they} held while {?it/they} existed:
       {.val {sort(rows$iso3)}}.",
    "i" = "Those rows are labelled
       {.val GLEAM_3.0_energy_meat_historical_region}; see whep#553."
  ))
  invisible(NULL)
}

# The country universe the whole extension is derived from: GLEAM's own table,
# plus -- only when the caller asks for it -- one row per live reporting area
# GLEAM omits, built from the polity crosswalk, and under
# `"historical_region"` one row per dissolved entity as well.
#
# `ef_scope` rides with each country so `method_energy` can say afterwards which
# rows were grouped from the crosswalk rather than read off GLEAM's table.
.energy_hierarchy <- function(unclassified = "drop") {
  gaps <- .areas_gleam_cannot_group()
  .warn_areas_gleam_cannot_group(unclassified, gaps = gaps)
  hierarchy <- gleam_geographic_hierarchy |>
    tibble::as_tibble() |>
    dplyr::mutate(ef_scope = "country")
  if (!unclassified %in% .energy_derived_treatments()) {
    return(hierarchy)
  }
  derived <- .energy_polity_hierarchy_rows(gaps = gaps)
  if (identical(unclassified, "historical_region")) {
    dissolved <- .energy_dissolved_rows()
    .inform_dissolved_grouped(rows = dissolved)
    derived <- dplyr::bind_rows(derived, dissolved)
  }
  dplyr::bind_rows(hierarchy, derived)
}

# Rows shaped like `gleam_geographic_hierarchy` for the live reporting areas it
# has no row for, so `.energy_country_grouping()` can run GLEAM's OWN scheme
# rules on them instead of a grouping typed in here. No group label is invented:
# each of the three schemes below is evaluated by the same `case_when()` the 204
# published countries go through.
#
# The three inputs those rules need:
#
# * `continent` comes from the polity crosswalk. Only the continents for which
#   `continent` alone settles all three schemes are eligible -- see
#   `.energy_scheme_continents()`.
# * `oecd` and `eu27` are 0 by construction: all 38 OECD members and all 27 EU27
#   members have a row in `gleam_geographic_hierarchy`, pinned by a test, so an
#   iso3 absent from that table belongs to neither.
# * `gleam_region`, which only feeds the dressing fraction, is taken from
#   `.gleam_region_overrides()` -- the same merged whep#465 decision the Tier-1
#   livestock EFs already use for these territories, rather than a second copy of
#   it. An area with no override keeps `NA` and falls back to the world-mean
#   dressing, exactly as an unknown region already did.
#
# `development3` therefore resolves per country from `.energy_ldc_iso3()`, which
# is what makes Tuvalu land on "Least developed countries" -- the classification
# this file already asserted for TUV while joining against a table that had no
# row for it.
.energy_polity_hierarchy_rows <- function(gaps = .areas_gleam_cannot_group()) {
  overrides <- .energy_gleam_overrides()
  gaps |>
    dplyr::mutate(continent = .energy_gleam_continent(.data$continent)) |>
    dplyr::filter(.data$continent %in% .energy_scheme_continents()) |>
    dplyr::transmute(
      iso3 = .data$iso3,
      continent = .data$continent,
      faostat_region = NA_character_,
      gleam_region = dplyr::coalesce(
        .data$gleam_region,
        overrides$gleam_region[match(.data$iso3, overrides$iso3)]
      ),
      eu27 = 0L,
      oecd = 0L,
      ef_scope = "polity_region"
    )
}

# The continents for which `continent` on its own settles all three GLEAM
# schemes once `oecd` and `eu27` are 0. Asia is deliberately absent:
# `detailed15` splits it into "Middle East" and "Asia" on `faostat_region`,
# which `polity_area_crosswalk` does not carry, and guessing which side an area
# falls on is exactly the kind of invented value this package forbids. No live
# unclassifiable area is in Asia today, so the exclusion costs nothing now; if
# one appears it stays unpriced and keeps being reported rather than being
# quietly mis-grouped.
.energy_scheme_continents <- function() {
  c("Africa", "Americas", "Europe", "Oceania")
}

# `polity_area_crosswalk` splits the Americas into "North America" and
# "South America"; `gleam_geographic_hierarchy`, whose vocabulary the scheme
# rules above are written against, has one "Americas". Without this, a crosswalk
# row for an American area would match no branch of `region5` and fall through
# its `.default` to "Non-OECD Asia". MEASURED: no area reaching either derived
# treatment today is in the Americas with production (the live pair is Nauru and
# Tuvalu, both Oceania; the Netherlands Antilles is dissolved and produces no
# meat), so this maps a latent mis-grouping, not a live one.
.energy_gleam_continent <- function(continent) {
  dplyr::case_when(
    continent %in% c("North America", "South America") ~ "Americas",
    .default = continent
  )
}

# ---- dissolved entities ----------------------------------------------------

# The self-reporting areas GLEAM omits that no longer exist: every polity period
# the crosswalk gives them ended before the crosswalk's open end. That is what
# separates them from the live omissions (Nauru, Tuvalu) and from the aggregate
# buckets 901-906 and 999, whose periods all run to the open end. Derived rather
# than listed so a crosswalk revision cannot leave a hardcoded list behind.
#
# `open_end` is read off the same unfolded crosswalk the gate uses, so the two
# cannot come from tables in different fold states (whep#646).
.energy_dissolved_areas <- function() {
  open_end <- max(.subset2(whep::polities, "end_year"), na.rm = TRUE)
  gaps <- .energy_self_reporting_gaps() |>
    dplyr::filter(!is.na(.data$end_year)) |>
    dplyr::arrange(dplyr::desc(.data$end_year), .data$polity_code)
  if (nrow(gaps) == 0L) {
    return(tibble::tibble(
      iso3 = character(),
      polity_name = character(),
      continent = character(),
      gleam_region = character(),
      last_year = integer()
    ))
  }
  latest <- gaps[!duplicated(gaps$iso3), , drop = FALSE]
  latest <- latest[latest$end_year < open_end, , drop = FALSE]
  tibble::tibble(
    iso3 = latest$iso3,
    polity_name = latest$polity_name,
    continent = latest$continent,
    gleam_region = latest$gleam_region,
    last_year = latest$end_year
  )
}

# The OECD and EU membership each dissolved entity held WHILE IT EXISTED. This
# is the whep#553 decision, and it is deliberately contemporaneous rather than
# inherited from the successor states as they stand today.
#
# Every value is a membership date, not an estimate:
#
# * Belgium and Luxembourg both signed the OECD Convention on 14 December 1960
#   and are founding members (in force 30 September 1961), and both are founding
#   members of the EEC (Treaty of Rome 1957, in force 1 January 1958). So
#   Belgium-Luxembourg was OECD and EU for the whole 1961-1999 span it reports.
# * No successor of Czechoslovakia, the USSR, the Yugoslav SFR or Serbia and
#   Montenegro was in either body during the entity's own lifetime: Czechia
#   joined the OECD on 21 December 1995 and Slovakia on 14 December 2000, both
#   after the 1992 dissolution, and both joined the EU on 1 May 2004; Slovenia
#   joined the OECD in 2010; no Soviet successor is an OECD member. So those
#   four are non-OECD and non-EU throughout, with no weighting between
#   successors needed -- the successors agree, they were all outside.
# * The Netherlands Antilles never held either membership in its own right: the
#   OECD member is the Kingdom of the Netherlands, and its Caribbean territories
#   are EU Overseas Countries and Territories, associated with the Union but
#   outside its territory.
#
# Taking the successors' PRESENT-DAY flags instead would make Czechoslovakia
# OECD and EU 27 in 1990, which is anachronistic; that alternative is quantified
# in whep#553 and is the open question there. An entity with no row here stays
# unpriced and keeps being reported, rather than defaulting to zeros.
.energy_dissolved_membership <- function() {
  tibble::tribble(
    ~iso3, ~oecd, ~eu27,
    "BLX", 1L,    1L, # Belgium-Luxembourg
    "CSK", 0L,    0L, # Czechoslovakia
    "ANT", 0L,    0L, # Netherlands Antilles
    "SCG", 0L,    0L, # Serbia and Montenegro
    "SUN", 0L,    0L, # USSR
    "YUG", 0L,    0L # Yugoslav SFR
  )
}

# Rows shaped like `gleam_geographic_hierarchy` for the dissolved entities, so
# `.energy_country_grouping()` runs GLEAM's OWN scheme rules on them. As with
# the live areas, no grouping label is typed in here: only the three inputs
# those rules read are supplied -- the continent from `polity_regions`, the
# memberships above, and the GLEAM region from `polity_regions` / the merged
# whep#465 override table (which only feeds the dressing fraction). An entity
# the membership table does not cover is dropped and stays reported.
.energy_dissolved_rows <- function() {
  overrides <- .energy_gleam_overrides()
  mem <- .energy_dissolved_membership()
  diss <- .energy_dissolved_areas()
  idx <- match(diss$iso3, mem$iso3)
  keep <- !is.na(idx)
  diss <- diss[keep, , drop = FALSE]
  idx <- idx[keep]
  diss |>
    dplyr::mutate(
      continent = .energy_gleam_continent(.data$continent),
      oecd = mem$oecd[idx],
      eu27 = mem$eu27[idx]
    ) |>
    dplyr::filter(.data$continent %in% .energy_scheme_continents()) |>
    dplyr::transmute(
      iso3 = .data$iso3,
      continent = .data$continent,
      faostat_region = NA_character_,
      gleam_region = dplyr::coalesce(
        .data$gleam_region,
        overrides$gleam_region[match(.data$iso3, overrides$iso3)]
      ),
      eu27 = .data$eu27,
      oecd = .data$oecd,
      ef_scope = "historical_region"
    )
}

# Map each country to its grouping under each of the three GLEAM schemes.
.energy_country_grouping <- function(hierarchy = .energy_hierarchy()) {
  ldc <- .energy_ldc_iso3()
  hierarchy |>
    dplyr::transmute(
      iso3 = .data$iso3,
      ef_scope = .data$ef_scope,
      development3 = dplyr::case_when(
        .data$oecd == 1 ~ "OECD",
        .data$iso3 %in% ldc ~ "Least developed countries",
        .default = "Others"
      ),
      region5 = dplyr::case_when(
        .data$oecd == 1 ~ "OECD",
        .data$continent == "Africa" ~ "Africa",
        .data$continent == "Americas" ~
          "Non-OECD Latin America and the Caribbean",
        .data$continent == "Europe" ~ "Non-OECD Europe",
        .default = "Non-OECD Asia"
      ),
      detailed15 = dplyr::case_when(
        .data$iso3 == "USA" ~ "United States",
        .data$iso3 == "CAN" ~ "Canada",
        .data$iso3 == "AUS" ~ "Australia",
        .data$iso3 == "JPN" ~ "Japan",
        .data$iso3 == "KOR" ~ "South Korea",
        .data$iso3 == "NZL" ~ "New Zealand",
        .data$iso3 == "RUS" ~ "Russian Federation",
        .data$eu27 == 1 ~ "EU 27",
        .data$iso3 %in% c("TUR", "ISR") ~ "OECD Europe",
        .data$oecd == 1 & .data$continent == "Europe" ~ "OECD Europe",
        .data$continent == "Europe" ~ "Non-OECD Europe",
        .data$continent == "Americas" ~ "Latin America and the Caribbean",
        .data$continent == "Africa" ~ "Africa",
        .data$faostat_region == "Western Asia" ~ "Middle East",
        .data$continent == "Asia" ~ "Asia",
        .data$continent == "Oceania" ~ "Non-OECD Pacific",
        .default = "Asia"
      )
    )
}

# ---- energy intensity per (iso3, group) -----------------------------------

# Total live-weight energy intensity (kg CO2e / kg LW) for every meat group and
# country: embedded + direct, each collapsed across system and climate.
.energy_intensity_by_country <- function(
  hierarchy = .energy_hierarchy(),
  factors = gleam_energy_use_ef
) {
  xwalk <- .energy_country_grouping(hierarchy)
  groups <- .energy_meat_groups()
  stages <- lapply(seq_len(nrow(groups)), function(i) {
    row <- groups[i, ]
    emb <- .energy_mean_factor(
      row$emb_species,
      row$herd,
      "embedded",
      factors
    ) |>
      .energy_join_scheme(xwalk, row$emb_scheme, "ef_embedded")
    dir <- .energy_mean_factor(
      row$dir_species,
      row$herd,
      "direct",
      factors
    ) |>
      .energy_join_scheme(xwalk, "detailed15", "ef_direct")
    emb |>
      dplyr::full_join(dir, by = "iso3") |>
      .energy_check_stage_factors(row$grp) |>
      dplyr::mutate(
        grp = row$grp,
        ef_total = dplyr::coalesce(.data$ef_embedded, 0) +
          dplyr::coalesce(.data$ef_direct, 0)
      )
  })
  purrr::list_rbind(stages) |>
    dplyr::left_join(
      dplyr::distinct(xwalk, .data$iso3, .data$ef_scope),
      by = "iso3"
    ) |>
    dplyr::select("iso3", "grp", "ef_total", "ef_scope")
}

# Both embedded and direct GLEAM stages must supply positive factors for each
# meat group before coalescing partial NAs (e.g. Non-OECD Pacific broilers) to
# zero. Otherwise a vocabulary drift in `gleam_energy_use_ef` silently drops
# an entire stage while the surviving stage still emits positive CO2e
# (whep#1034).
.energy_check_stage_factors <- function(joined, grp) {
  check_inputs_supplied(
    joined,
    c("ef_embedded", "ef_direct"),
    details = c(
      i = paste0(
        "Both embedded and direct GLEAM energy factors are required for meat ",
        "group '",
        grp,
        "'; a missing stage would coalesce to zero while the other stage ",
        "still emits positive CO2e."
      ),
      i = "Check {.field gleam_energy_use_ef} vocabulary ({.field species},
           {.field herd}, {.field energy_type}, {.field denominator},
           {.field grouping})."
    )
  )
}

# World-mean live-weight energy intensity per meat group (kg CO2e / kg LW): the
# unweighted mean of the published GLEAM factors over that species' groupings,
# embedded plus direct.
#
# This is the same unweighted collapse the country factors already apply over
# production systems and climate zones (see the function documentation), taken
# one dimension further because the package has no production shares to weight
# groupings by either. It is the direct analogue of the global-mean dressing
# fraction `.energy_join_dressing()` already falls back to, and introduces no
# value that is not in `gleam_energy_use_ef`.
#
# Used only for `unclassified = "global_mean"`; nothing reaches it by default.
.energy_global_intensity <- function() {
  .energy_meat_groups() |>
    purrr::pmap(function(grp, emb_species, dir_species, herd, ...) {
      emb <- .energy_mean_factor(emb_species, herd, "embedded")
      dir <- .energy_mean_factor(dir_species, herd, "direct")
      # No `na.rm`: `.energy_mean_factor()` aborts on a non-finite grouping
      # mean, so both vectors are finite here by construction (whep#972).
      tibble::tibble(grp = grp, ef_global = mean(emb$ef) + mean(dir$ef))
    }) |>
    purrr::list_rbind()
}

# Mean live-weight emission factor per GLEAM grouping for one species/herd and
# energy stage (collapsing the system and climate dimensions).
#
# `factors` is an argument only so a test can inject a table with a missing
# emission factor; nothing else passes it.
.energy_mean_factor <- function(
  species_f,
  herd_f,
  etype,
  factors = gleam_energy_use_ef
) {
  out <- factors |>
    dplyr::filter(
      .data$species == species_f,
      .data$energy_type == etype,
      .data$denominator == "lw"
    )
  if (!is.na(herd_f)) {
    out <- dplyr::filter(out, .data$herd == herd_f)
  }
  out |>
    dplyr::summarise(ef = mean(.data$emission_factor), .by = "grouping") |>
    .energy_check_coef_mean("ef", "grouping", "energy-intensity")
}

# A mean taken over a published coefficient table must resolve for every group
# it is taken over, and neither way of not resolving is an honest answer.
#
# `mean()` with no `na.rm` returns `NA` from a single missing coefficient;
# `mean(na.rm = TRUE)` returns `NaN` when a whole group is missing. Either one
# then travels on as a dressing fraction or an energy intensity, and the damage
# is silent: `.energy_join_dressing()` takes a per-`grp` `mean()` over these
# regional fractions as the fallback for every country GLEAM cannot place, so
# one unresolvable region blanks that fallback for all of them, and dividing
# carcass tonnage by it turns real production into a missing emission rather
# than a visible failure. Adding `na.rm` there instead would be worse: the
# fallback would then be a partial mean over whichever regions happened to
# resolve, with nothing saying so (whep#1034).
#
# So abort, naming the group. This is not hypothetical arithmetic:
# `gleam_dressing_percentages` already ships two missing `dressing_percent`
# (2 of 193 rows, Pigs/Industrial/WE and Monaco's 0 placeholder, whep#1572),
# absorbed today only because sibling rows cover the same (grp, reg). See
# whep#972.
.energy_check_coef_mean <- function(
  x,
  value_col,
  key_cols,
  what,
  strictly_positive = FALSE
) {
  vals <- .subset2(x, value_col)
  is_bad <- !is.finite(vals) | if (strictly_positive) vals <= 0 else vals < 0
  bad <- x[is_bad, , drop = FALSE]
  if (nrow(bad) == 0L) {
    return(x)
  }
  keys <- purrr::pmap_chr(bad[key_cols], \(...) paste(..., sep = " / "))
  cli::cli_abort(
    c(
      "{nrow(bad)} GLEAM {what} group{?s} resolve{?s/} to no usable value.",
      "x" = "Group{?s}: {.val {keys}}.",
      "i" = "Every group must carry at least one published coefficient. An
             absent one must not become a partial mean of its neighbours, nor
             a missing value nothing downstream reports."
    ),
    class = "whep_energy_missing_coef"
  )
}

# Join a per-grouping factor onto the country crosswalk via one scheme column,
# renaming the factor to `value_col`.
.energy_join_scheme <- function(factors, xwalk, scheme, value_col) {
  xwalk |>
    dplyr::select("iso3", grouping = dplyr::all_of(scheme)) |>
    dplyr::left_join(factors, by = "grouping") |>
    dplyr::transmute(.data$iso3, !!value_col := .data$ef)
}

# ---- carcass -> live weight -> CO2e ---------------------------------------

# Carcass production (tonnes) per meat group converted to live weight and to
# CO2e, keyed by (year, polity_code, grp).
.energy_co2e_by_group <- function(
  primary_prod,
  intensity,
  unclassified = "drop",
  hierarchy = .energy_hierarchy(unclassified)
) {
  .check_columns(
    primary_prod,
    c("year", "polity_code", "item_cbs_code", "value"),
    "primary_prod"
  )
  groups <- .energy_meat_groups()
  dressing <- .energy_dressing_by_group()
  .energy_check_carcass_unit(primary_prod)

  units <- primary_prod[["unit"]]
  m_idx <- match(primary_prod[["item_cbs_code"]], groups[["meat_code"]])
  keep <- !is.na(m_idx) & !is.na(units) & units == "tonnes"
  if (!any(keep)) {
    return(tibble::tibble(
      year = primary_prod[["year"]][0L],
      polity_code = primary_prod[["polity_code"]][0L],
      grp = character(),
      co2e_kg = numeric(),
      ef_scope = character()
    ))
  }
  vals <- as.numeric(primary_prod[["value"]][keep])
  bad_v <- is.infinite(vals)
  if (any(bad_v)) {
    cli::cli_abort(
      c(
        "{.arg primary_prod} contains {sum(bad_v)} non-finite carcass
         {.val tonnes} value{?s}.",
        "x" = "Carcass production values must be finite."
      ),
      class = "whep_energy_invalid_values"
    )
  }
  dt <- data.table::data.table(
    year = primary_prod[["year"]][keep],
    polity_code = primary_prod[["polity_code"]][keep],
    grp = groups[["grp"]][m_idx[keep]],
    value = vals
  )
  agg <- dt[,
    .(value = sum(value, na.rm = TRUE)),
    by = c("year", "polity_code", "grp")
  ]
  data.table::setnames(agg, "value", "carcass_t")
  if (any(is.infinite(agg[["carcass_t"]]))) {
    cli::cli_abort(
      c(
        "Aggregated carcass production contains non-finite values.",
        "x" = "Carcass production values must remain finite after aggregation."
      ),
      class = "whep_energy_invalid_values"
    )
  }
  iso3 <- .polity_iso3_vec(agg[["polity_code"]])
  carcass <- tibble::new_tibble(
    list(
      year = agg[["year"]],
      polity_code = agg[["polity_code"]],
      grp = agg[["grp"]],
      carcass_t = agg[["carcass_t"]],
      iso3 = iso3
    ),
    nrow = nrow(agg)
  )

  priced <- carcass |>
    .energy_join_dressing(dressing, hierarchy) |>
    dplyr::left_join(intensity, by = c("iso3", "grp"), na_matches = "never") |>
    .energy_price_unclassified(unclassified)

  tibble::new_tibble(
    list(
      year = priced[["year"]],
      polity_code = priced[["polity_code"]],
      grp = priced[["grp"]],
      co2e_kg = priced[["carcass_t"]] *
        1000 /
        priced[["dressing"]] *
        priced[["ef_total"]],
      ef_scope = priced[["ef_scope"]]
    ),
    nrow = nrow(priced)
  )
}

# Carcass production is selected by `unit == "tonnes"`. A production table in
# another unit vocabulary (build_production.R's own intermediates say `"t"`)
# matches no row, the extension comes back with no rows at all, and a footprint
# built on it has no energy CO2 while every conservation check passes -- an
# empty extension distributes to nothing (whep#1034). The unmatched-area
# warning below cannot fire either: there is no production to report on.
.energy_check_carcass_unit <- function(primary_prod) {
  check_labels_supplied(
    primary_prod,
    "unit",
    "tonnes",
    details = c(
      i = "Carcass production is read from the {.val tonnes} rows of
           {.fn get_primary_production} (or {.arg data$primary_prod})."
    )
  )
}

# Report the meat production no GLEAM grouping can price -- and, when the caller
# asks for it, price it at the world mean instead of losing it (whep#492).
#
# `ef_scope` records which factor each row used, so the coarser treatment is
# never a silent fallback: it rides through `.energy_allocate_to_sectors()` -- a
# property of the (year, area, group) intensity row, and each `item_cbs_code`
# belongs to exactly one group, so grouping on it there cannot split a key --
# and ends up in `method_energy`.
.energy_price_unclassified <- function(priced, unclassified) {
  .report_unpriced_meat(priced, unclassified)
  global <- identical(unclassified, "global_mean")
  # `ef_scope` is NA exactly where the intensity join found no country row, so
  # it names the treatment those rows get: dropped, or priced at the world mean.
  priced <- dplyr::mutate(
    priced,
    ef_scope = dplyr::coalesce(
      .data$ef_scope,
      if (global) "global" else "country"
    )
  )
  if (!global) {
    return(priced)
  }
  priced |>
    dplyr::left_join(.energy_global_intensity(), by = "grp") |>
    dplyr::mutate(ef_total = dplyr::coalesce(.data$ef_total, .data$ef_global))
}

# Say how much meat production the intensity join cannot price, and how much of
# the input that is. Without this the loss is invisible: the rows keep an NA
# `ef_total`, `.energy_allocate_to_sectors()` turns that into a zero, and
# `.energy_finalise_extension()`'s `impact_u > 0` filter then removes them.
.report_unpriced_meat <- function(priced, unclassified) {
  unpriced <- dplyr::filter(priced, is.na(.data$ef_total))
  if (nrow(unpriced) == 0L) {
    return(invisible(NULL))
  }
  .warn_unpriced_meat(
    .energy_unpriced_summary(unpriced),
    sum(priced$carcass_t, na.rm = TRUE),
    unclassified
  )
}

# One row per unpriceable reporting polity, largest producer first.
.energy_unpriced_summary <- function(unpriced) {
  pr <- whep::polity_regions
  pol_names <- stats::setNames(pr$polity_name, pr$polity_code)
  keys <- as.character(unpriced$polity_code)
  agg <- tapply(unpriced$carcass_t, keys, sum, na.rm = TRUE)
  pols <- names(agg)
  tibble::tibble(
    polity_code = pols,
    carcass_t = as.numeric(agg),
    area_name = dplyr::coalesce(unname(pol_names[pols]), pols)
  ) |>
    dplyr::arrange(dplyr::desc(.data$carcass_t))
}

.warn_unpriced_meat <- function(unpriced, total_t, unclassified) {
  n_areas <- nrow(unpriced)
  share <- .energy_share_label(sum(unpriced$carcass_t), total_t)
  largest <- .energy_unpriced_labels(unpriced)
  if (!identical(unclassified, "global_mean")) {
    cli::cli_warn(c(
      "!" = "{.field gleam_geographic_hierarchy} has no row for {n_areas}
         reporting area{?s}, so {share} of the meat carcass production in this
         input gets no energy intensity and leaves the extension.",
      "i" = "Largest: {largest}.",
      "i" = "Set {.arg unclassified} to {.val global_mean} to price them at the
         world-mean GLEAM intensity instead. Which treatment is right is a
         modelling decision; see whep#492."
    ))
    return(invisible(NULL))
  }
  cli::cli_inform(c(
    "i" = "{.field gleam_geographic_hierarchy} has no row for {n_areas}
       reporting area{?s}: {share} of the meat carcass production in this input
       is priced at the world-mean GLEAM intensity, not a country factor.",
    "i" = "Largest: {largest}."
  ))
  invisible(NULL)
}

# "USSR (436.8 Mt); Belgium-Luxembourg (43.9 Mt); ...", largest first and capped
# so the message stays readable. Pre-collapsed rather than handed to cli as a
# vector, so the trailing count does not read as one more area name.
.energy_unpriced_labels <- function(unpriced, max_areas = 6L) {
  shown <- dplyr::slice_head(unpriced, n = max_areas)
  labels <- paste0(
    shown$area_name,
    " (",
    .energy_megatonnes(shown$carcass_t),
    ")"
  )
  omitted <- nrow(unpriced) - nrow(shown)
  if (omitted == 0L) {
    return(paste(labels, collapse = "; "))
  }
  paste0(paste(labels, collapse = "; "), "; and ", omitted, " smaller")
}

.energy_megatonnes <- function(tonnes) {
  paste(format(round(tonnes / 1e6, 1), trim = TRUE), "Mt")
}

.energy_share_label <- function(part_t, total_t) {
  pct <- if (total_t > 0) 100 * part_t / total_t else NA_real_
  paste0(
    .energy_megatonnes(part_t),
    " (",
    format(round(pct, 2), trim = TRUE),
    "%)"
  )
}

# Attach a dressing fraction per (grp, country) with a global-mean fallback.
# `hierarchy` rather than `gleam_geographic_hierarchy` so that an area grouped
# from the polity crosswalk also takes its region's dressing fraction; without a
# region it keeps the global-mean fallback it already had.
.energy_join_dressing <- function(
  data,
  dressing,
  hierarchy = .energy_hierarchy()
) {
  # No `na.rm`: `.energy_dressing_by_group()` aborts on a non-finite regional
  # fraction, so this global fallback cannot be blanked -- nor quietly
  # narrowed to the regions that happened to resolve (whep#972).
  global <- dressing |>
    dplyr::summarise(dressing_g = mean(.data$dressing), .by = "grp")
  iso2reg <- hierarchy |>
    dplyr::select("iso3", reg = "gleam_region")
  data |>
    dplyr::left_join(iso2reg, by = "iso3", na_matches = "never") |>
    dplyr::left_join(dressing, by = c("grp", "reg"), na_matches = "never") |>
    dplyr::left_join(global, by = "grp") |>
    dplyr::mutate(dressing = dplyr::coalesce(.data$dressing, .data$dressing_g))
}

# Mean dressing fraction (carcass / live weight) per meat group and GLEAM
# region, from the species/system breakdown in `gleam_dressing_percentages`.
#
# `percentages` is an argument only so a test can inject a table with a fully
# missing region; nothing else passes it.
.energy_dressing_by_group <- function(
  percentages = gleam_dressing_percentages
) {
  abbrev <- .energy_region_abbrev()
  percentages |>
    dplyr::mutate(
      grp = dplyr::case_when(
        .data$species == "Cattle" & .data$production_system == "Beef" ~
          "bovine",
        .data$species %in% c("Sheep", "Goats") ~ "mutton_goat",
        .data$species == "Pigs" ~ "pig",
        .data$species == "Chicken" &
          .data$production_system == "Broilers" ~
          "poultry",
        .default = NA_character_
      )
    ) |>
    dplyr::filter(!is.na(.data$grp)) |>
    dplyr::mutate(
      reg = dplyr::coalesce(abbrev[.data$gleam_region], .data$gleam_region)
    ) |>
    dplyr::summarise(
      dressing = mean(.data$dressing_percent, na.rm = TRUE) / 100,
      .by = c("grp", "reg")
    ) |>
    .energy_check_coef_mean(
      "dressing",
      c("grp", "reg"),
      "dressing-fraction",
      strictly_positive = TRUE
    )
}

# GLEAM region abbreviation -> full name used in `gleam_geographic_hierarchy`.
.energy_region_abbrev <- function() {
  c(
    "NA" = "North America",
    "RUS" = "Russian Federation",
    "WE" = "Western Europe",
    "EE" = "Eastern Europe",
    "NENA" = "West Asia & Northern Africa",
    "ESEA" = "East Asia",
    "OCE" = "Oceania",
    "SA" = "South Asia",
    "LAC" = "Central & South America",
    "SSA" = "Sub-Saharan Africa"
  )
}

# ---- attribution to live-animal sectors -----------------------------------

# Spread each (year, polity_code, grp) CO2e across its live-animal sectors in
# proportion to slaughtered head counts. Every group is expanded to its full
# sector set from the sector map (via a left join to head counts) so a
# country-year is never silently dropped for lacking `slaughtered_heads` rows;
# when a group has no head counts its CO2e is split equally across its sectors.
.energy_allocate_to_sectors <- function(co2e, primary_prod) {
  if (nrow(co2e) == 0L) {
    return(tibble::tibble(
      year = co2e[["year"]][0L],
      polity_code = co2e[["polity_code"]][0L],
      item_cbs_code = integer(),
      ef_scope = character(),
      impact_u = numeric()
    ))
  }
  heads <- .energy_slaughter_heads(primary_prod)
  sector_map <- .energy_sector_map()
  sec_by_grp <- split(sector_map[["item_cbs_code"]], sector_map[["grp"]])
  grp_list <- sec_by_grp[co2e[["grp"]]]
  reps <- lengths(grp_list)
  idx_exp <- rep.int(seq_len(nrow(co2e)), reps)
  n_exp <- length(idx_exp)
  if (n_exp == 0L) {
    return(tibble::tibble(
      year = co2e[["year"]][0L],
      polity_code = co2e[["polity_code"]][0L],
      item_cbs_code = integer(),
      ef_scope = character(),
      impact_u = numeric()
    ))
  }

  yr_exp <- co2e[["year"]][idx_exp]
  pol_exp <- co2e[["polity_code"]][idx_exp]
  grp_exp <- co2e[["grp"]][idx_exp]
  item_exp <- unlist(grp_list, use.names = FALSE)
  co2e_exp <- co2e[["co2e_kg"]][idx_exp]
  scope_exp <- co2e[["ef_scope"]][idx_exp]

  if (nrow(heads) > 0L) {
    h_idx <- vctrs::vec_match(
      tibble::new_tibble(
        list(
          year = yr_exp,
          polity_code = pol_exp,
          grp = grp_exp,
          item_cbs_code = item_exp
        ),
        nrow = n_exp
      ),
      heads[c("year", "polity_code", "grp", "item_cbs_code")]
    )
    heads_exp <- heads[["heads"]][h_idx]
  } else {
    heads_exp <- rep.int(NA_real_, n_exp)
  }

  h0 <- data.table::fcoalesce(as.numeric(heads_exp), 0)
  gid <- vctrs::vec_group_id(tibble::new_tibble(
    list(year = yr_exp, polity_code = pol_exp, grp = grp_exp),
    nrow = n_exp
  ))
  n_g <- attr(gid, "n")
  tot_by_g <- as.numeric(rowsum.default(h0, gid, reorder = FALSE))
  if (any(!is.finite(tot_by_g))) {
    cli::cli_abort(
      c(
        "Group {.val slaughtered_heads} totals overflowed to non-finite
         values.",
        "x" = "{.val slaughtered_heads} totals must remain finite."
      ),
      class = "whep_energy_invalid_values"
    )
  }
  n_by_g <- tabulate(gid, nbins = n_g)
  priced_g <- as.numeric(rowsum.default(
    as.numeric(!is.na(co2e_exp) & co2e_exp > 0),
    gid,
    reorder = FALSE
  )) >
    0
  n_miss <- sum(tot_by_g == 0 & priced_g)
  if (n_miss > 0L) {
    cli::cli_warn(c(
      "!" = "{n_miss} country-year meat group{?s} lack{?s/} slaughtered-head
             counts.",
      "i" = "Their energy CO2e was split equally across the group's sectors."
    ))
  }

  tot_exp <- tot_by_g[gid]
  share_exp <- dplyr::if_else(tot_exp > 0, h0 / tot_exp, 1 / n_by_g[gid])
  dt <- data.table::data.table(
    year = yr_exp,
    polity_code = pol_exp,
    item_cbs_code = item_exp,
    ef_scope = scope_exp,
    impact_u = co2e_exp * share_exp
  )
  out <- dt[,
    .(impact_u = sum(impact_u, na.rm = TRUE)),
    by = c("year", "polity_code", "item_cbs_code", "ef_scope")
  ]
  tibble::new_tibble(as.list(out), nrow = nrow(out))
}

# Slaughtered head counts per (year, polity_code, grp, item_cbs_code);
# may be absent for a group when `primary_prod` has no matching rows.
.energy_slaughter_heads <- function(primary_prod) {
  sector_map <- .energy_sector_map()
  units <- primary_prod[["unit"]]
  m_idx <- match(primary_prod[["item_cbs_code"]], sector_map[["item_cbs_code"]])
  keep <- !is.na(m_idx) & !is.na(units) & units == "slaughtered_heads"
  if (!any(keep)) {
    return(tibble::tibble(
      year = primary_prod[["year"]][0L],
      polity_code = primary_prod[["polity_code"]][0L],
      grp = character(),
      item_cbs_code = integer(),
      heads = numeric()
    ))
  }
  vals <- as.numeric(primary_prod[["value"]][keep])
  bad_h <- is.nan(vals) | (!is.na(vals) & (!is.finite(vals) | vals < 0))
  if (any(bad_h)) {
    cli::cli_abort(
      c(
        "{.arg primary_prod} contains {sum(bad_h)} invalid
         {.val slaughtered_heads} value{?s}.",
        "x" = "{.val slaughtered_heads} values must be finite and
               non-negative.",
        "i" = "Negative or infinite head counts break sector share
               conservation."
      ),
      class = "whep_energy_invalid_values"
    )
  }
  dt <- data.table::data.table(
    year = primary_prod[["year"]][keep],
    polity_code = primary_prod[["polity_code"]][keep],
    grp = sector_map[["grp"]][m_idx[keep]],
    item_cbs_code = primary_prod[["item_cbs_code"]][keep],
    value = vals
  )
  out <- dt[,
    .(heads = sum(value, na.rm = TRUE)),
    by = c("year", "polity_code", "grp", "item_cbs_code")
  ]
  if (any(!is.finite(out[["heads"]]))) {
    cli::cli_abort(
      c(
        "Aggregated {.val slaughtered_heads} contains non-finite values.",
        "x" = "{.val slaughtered_heads} values must remain finite."
      ),
      class = "whep_energy_invalid_values"
    )
  }
  tibble::new_tibble(as.list(out), nrow = nrow(out))
}

# ---- finalise --------------------------------------------------------------

.energy_finalise_extension <- function(extension, method) {
  imp <- extension[["impact_u"]]
  if (any(is.infinite(imp))) {
    cli::cli_abort(
      c(
        "Energy CO2 extension contains {sum(is.infinite(imp))} non-finite
         {.field impact_u} value{?s}.",
        "x" = "Check input carcass production and dressing fractions."
      ),
      class = "whep_energy_invalid_values"
    )
  }
  keep <- !is.na(imp) & imp > 0
  n_out <- sum(keep)
  tibble::new_tibble(
    list(
      year = as.integer(extension[["year"]][keep]),
      polity_code = as.character(extension[["polity_code"]][keep]),
      item_cbs_code = as.integer(extension[["item_cbs_code"]][keep]),
      impact_u = imp[keep],
      method_energy = .energy_method_label(
        method,
        extension[["ef_scope"]][keep]
      )
    ),
    nrow = n_out
  )
}

# Per row, because the non-default treatments touch only the areas GLEAM cannot
# classify and leave every other row on its country factor: a single label for
# the whole build would hide which is which.
.energy_method_label <- function(method, ef_scope = "country") {
  label <- switch(method, gleam = "GLEAM_3.0_energy_meat")
  scopes <- c("global", "polity_region", "historical_region")
  labels <- c(
    paste0(label, "_global_mean"),
    paste0(label, "_polity_region"),
    paste0(label, "_historical_region")
  )
  idx <- data.table::chmatch(ef_scope, scopes)
  out <- rep.int(label, length(ef_scope))
  hit <- !is.na(idx)
  if (any(hit)) {
    out[hit] <- labels[idx[hit]]
  }
  out
}
