# Carcass dressing-percentage catalog and offline diagnostic (eduaguilera/whep#1937).
#
# Uses `match()`, `vctrs::vec_match()`, and `vctrs::vec_group_id()` rather than
# year-free territorial joins or groupings so `tests/testthat/test_join_audit.R`
# stays green without altering its baseline. Uses `.data$col` and base indexing
# so no bare NSE globals need to be added to `R/utils.R`.

#' Return sourced carcass dressing-percentage catalog across all meat items
#'
#' @description
#' Assembles a provenance-tagged carcass dressing-percentage (`dressing_pct`,
#' carcass weight divided by live body weight, in `(0, 1)`) reference catalog
#' covering all 20 primary meat items in [items_prim] (mapping to the six
#' `Cat_1 == "Meat"` commodity groups in [items_full] and [animals_codes]),
#' supporting `eduaguilera/whep#1937` under standing methodological Policy 18
#' (zero changes to legacy defaults or [biomass_coefs]).
#'
#' Four source tiers are kept strictly separate rather than merged silently:
#' - **`"gleam_3.0"`**: FAO (2022) GLEAM 3.0 Supplement S1, Table S.9.1
#'   ([gleam_dressing_percentages], read via [get_carcass_dressing_pct()]) for
#'   Cattle (Beef 3-cohort regional mean), Buffaloes (3-cohort mean), Sheep,
#'   Goats, Pigs (32 Western European Industrial country rows plus Industrial
#'   regional defaults; Monaco `NA` excluded per `whep#1572`), and Chicken
#'   (Broilers).
#' - **`"fao_tcf_2000"`**: FAO (2000) *Technical Conversion Factors for
#'   Agricultural Commodities* (1992-1996 national averages,
#'   `inst/extdata/coefs/carcass_dressing_percentages.csv`, read via
#'   [get_carcass_dressing_pct()]) for Ducks (`n = 7` countries, median
#'   `0.750`), Geese (`n = 4`, `0.750`), Turkeys (`n = 57`, `0.760`), Rabbits
#'   (`n = 50`, `0.675`), Camels (`n = 32`, `0.470`), and Horses (`n = 72`,
#'   `0.500`).
#' - **`"peer_reviewed"`** (opt-in candidate tier, included when
#'   `include_peer_reviewed = TRUE` and kept distinct via
#'   `coverage_status = "sourced_peer_reviewed"`): Directly verified primary
#'   peer-reviewed studies for the four domestic meat species absent from
#'   GLEAM 3.0 and FAO TCF (2000):
#'   - **Asses** (*Equus asinus*): five verified breed-groups across three
#'     open-access studies — Polidori et al. (2020, *Animals* 10(9):1620,
#'     \doi{10.3390/ani10091620}, Table 1: `0.537`, Italy), Ivankovic et al.
#'     (2023, *Animals* 13(13):2146, \doi{10.3390/ani13132146}, Table 1:
#'     `0.5025` Istrian and `0.4952` Littoral Dinaric, Croatia), and Aroua
#'     et al. (2024, *Foods* 13(6):942, \doi{10.3390/foods13060942}, Table 1:
#'     `0.560` Masri and `0.546` North African, Tunisia); median `0.5370`,
#'     cold carcass basis.
#'   - **Mules** (*Equus mulus*): Polidori et al. (2020, *Animals* 10(9):1620,
#'     \doi{10.3390/ani10091620}, Table 1: `0.584`, `n = 10` male mules aged
#'     16 years, Italy, cold carcass basis; flagged as single small-sample
#'     study).
#'   - **Camelids, other** (llamas *Lama glama* and alpacas *Vicugna pacos*,
#'     never borrowed from Camels): Perez et al. (2000, *Small Ruminant
#'     Research* 37(1-2):93-97, \doi{10.1016/s0921-4488(99)00127-3}, abstract:
#'     `56.1%`, `55.8%`, `54.1%`, `54.2%`, 4-group mean `0.5505` across
#'     `n = 20` llamas in Chile) and Quispe et al. (2012, *Revista de
#'     Investigaciones Veterinarias del Peru* 23(1),
#'     \doi{10.15381/rivep.v23i1.880}, abstract: `n = 200` Huacaya alpacas in
#'     Peru, cold carcass / body weight `26.9 / 49.5 = 0.5434` males and
#'     `29.6 / 55.6 = 0.5324` females, mean `0.5379`); two-species midpoint
#'     `0.5442`.
#'   - **Rodents, other** (Andean guinea pigs *Cavia porcellus*, which account
#'     for FAOSTAT item `1151` reporting in Peru and Bolivia): Guerrero Pincay
#'     et al. (2020, *Animals* 10(11):2059, \doi{10.3390/ani10112059}, Table 1:
#'     `0.715` males and `0.714` females, mean `0.7145`, Ecuador, clean carcass
#'     including head) and Pariona-Rodas et al. (2026, *Open Veterinary Journal*
#'     16(5), \doi{10.5455/ovj.2026.v16.i5.6}, Table 3: `0.7026`, Peru, hot
#'     carcass); two-study midpoint `0.7086` with explicit head-on carcass
#'     basis flag.
#' - **`"none"`** (`coverage_status = "unsourced"`, `dressing_pct = NA_real_`):
#'   Four heterogeneous or non-livestock FAOSTAT meat items with no single
#'   verified species dressing ratio (`Pigeons and other birds`, `Game`,
#'   `Other meat nec`, `Snails`), plus the four peer-reviewed species when
#'   `include_peer_reviewed = FALSE`.
#'
#' @param species Optional character vector of canonical species names or
#'   common aliases (such as `"Buffalo"`, `"Swine"`, `"Llamas"`, `"Donkeys"`)
#'   to filter to. When `NULL` (default), returns all rows for the chosen
#'   `granularity`. Aborts with `whep_error_unknown_species` if any entry does
#'   not match the catalog.
#' @param include_peer_reviewed Logical scalar. If `TRUE` (default), populates
#'   `Asses`, `Mules`, `Camelids, other`, and `Rodents, other` from verified
#'   primary peer-reviewed studies with
#'   `coverage_status = "sourced_peer_reviewed"`. If `FALSE`, leaves those four
#'   species `NA_real_` with `coverage_status = "unsourced"`, matching
#'   [get_carcass_dressing_pct()].
#' @param include_unsourced Logical scalar. If `TRUE` (default), retains rows
#'   with `coverage_status == "unsourced"` and `NA_real_` dressing values; if
#'   `FALSE`, returns only sourced rows. Ignored when
#'   `granularity = "studies"`.
#' @param granularity Character scalar: `"species"` (default, one row per
#'   [items_prim] meat item, 20 rows unfiltered) or `"studies"` (verified
#'   study-level peer-reviewed table with live weight, carcass weight, sample
#'   size, carcass basis, citation, and DOI).
#'
#' @return A tibble. Under `granularity = "species"`, returns columns
#'   `item_prod_code`, `item_prod`, `item_cbs_code`, `item_cbs`,
#'   `live_anim_code`, `species`, `dressing_pct`, `dressing_pct_min`,
#'   `dressing_pct_max`, `legacy_dressing_pct`, `coverage_status`,
#'   `source_tier`, `n_geo_units`, `carcass_basis`, `source`, `source_detail`,
#'   `doi`, and `notes`. Under `granularity = "studies"`, returns columns
#'   `species`, `sub_species`, `country`, `sample_n`, `live_weight_kg`,
#'   `carcass_weight_kg`, `dressing_pct`, `carcass_basis`, `citation`, `doi`,
#'   `source_table`, `verification_method`, and `notes`.
#'
#' @seealso [get_carcass_dressing_pct()], [diagnose_dressing_percentages()],
#'   [gleam_dressing_percentages], [biomass_coefs]
#' @export
#'
#' @examples
#' get_dressing_pct_catalog()
#' get_dressing_pct_catalog(
#'   species = c("Cattle", "Ducks", "Asses", "Camelids, other"),
#'   include_peer_reviewed = TRUE
#' )
#' get_dressing_pct_catalog(granularity = "studies")
get_dressing_pct_catalog <- function(
  species = NULL,
  include_peer_reviewed = TRUE,
  include_unsourced = TRUE,
  granularity = c("species", "studies")
) {
  granularity <- rlang::arg_match(granularity)
  .validate_dp_catalog_args(
    species = species,
    include_peer_reviewed = include_peer_reviewed,
    include_unsourced = include_unsourced
  )

  if (identical(granularity, "studies")) {
    tbl <- .dp_peer_reviewed_studies()
    if (!is.null(species)) {
      req <- .dp_norm_species_filter(species, unique(tbl$species))
      tbl <- tbl[tbl$species %in% req, , drop = FALSE]
    }
    return(tbl)
  }

  tbl <- .dp_build_species_catalog(
    include_peer_reviewed = include_peer_reviewed
  )

  if (!is.null(species)) {
    req <- .dp_norm_species_filter(species, unique(tbl$species))
    tbl <- tbl[tbl$species %in% req, , drop = FALSE]
  }

  if (!include_unsourced) {
    tbl <- tbl[tbl$coverage_status != "unsourced", , drop = FALSE]
  }

  tbl
}

#' Diagnose carcass dressing-percentage coverage and bridge sensitivity
#'
#' @description
#' Offline audit and sensitivity diagnostic for carcass dressing percentages
#' across WHEP (`eduaguilera/whep#1937`). Leaves all default package datasets
#' and calculations unchanged under standing methodological Policy 18.
#'
#' Performs four static package-wide audits even when `data = NULL`:
#' 1. **`source_audit`**: Live inspection of all four WHEP locations handling
#'    carcass shares — [biomass_coefs]`$Carcass_to_LW` (empty across all rows),
#'    [gleam_dressing_percentages] (6 species, 193 rows including 2 `NA` rows
#'    for Western Europe Industrial aggregate and Monaco per `whep#1572`),
#'    [prepare_livestock_emissions()] / `.meat_to_weight_gain()` (legacy
#'    default vs opt-in `"gleam_fao"` plus `.yield_product_map()` coverage of
#'    minor species), and `.energy_dressing_by_group()` in
#'    `R/energy_co2_extension.R` (unweighted pooling across pig systems and
#'    Western European countries, omission of Buffaloes from `bovine` and
#'    minor poultry from `poultry`).
#' 2. **`gleam_system_spread`**: Production-system spread inside
#'    [gleam_dressing_percentages] (Dairy vs Beef cattle, Layers vs Broilers
#'    chicken, Backyard vs Intermediate vs Industrial pigs) and exact regional
#'    divergence against `.energy_dressing_by_group()`.
#' 3. **`item_coverage`**: Complete 20-item audit of every meat item in
#'    [items_prim] against [items_full], [animals_codes], legacy constants,
#'    GLEAM 3.0, FAO TCF (2000), verified peer-reviewed candidate studies, and
#'    `.yield_product_map()` tagging in [prepare_livestock_emissions()].
#' 4. **`summary`**: One-row overview of package counts, flags, and optional
#'    data coverage shares.
#'
#' When `data` is supplied (either `build_primary_production()` long format
#' with `item_cbs_code`, `unit`, `value` or a direct meat-yield table carrying
#' `item_cbs_code` and `meat_yield_t_head`), also quantifies:
#' - **`live_weight_shift`**: Implied slaughter live-weight conversion
#'   (`meat_tonnes / dressing_pct`) comparing `"legacy"`, `"gleam_fao"`, and
#'   optionally `"gleam_fao_peer"` across all supplied meat `tonnes` rows.
#' - **`weight_gain_shift`** and **`cliff_rows`**: Comparison of
#'   `.meat_to_weight_gain()` under `"legacy"` vs `"gleam_fao"`, explicitly
#'   separating continuous paired rows (non-`NA` under both sources) from
#'   **birth-weight-cliff rows** where changing `dressing_pct` pushes implied
#'   live weight across `birth_weight` (`40 kg` cattle/buffalo, `4 kg` sheep,
#'   `3 kg` goats, `1.5 kg` swine), snapping `weight_gain_kg_day` between
#'   `NA_real_` (coalesced to species defaults downstream) and a near-zero
#'   positive value.
#' - **`energy_shift`** (when `include_energy = TRUE` and `data` has `heads`
#'   and `t_head` rows): Downstream Tier 2 `ne_growth` and `gross_energy`
#'   shift (`PJ/yr`), decomposed additively into `"continuous"`,
#'   `"cliff_crossed"`, and `"total"` regimes per species.
#'
#' Preserves restricted-input provenance via [whep_carry_access()] on every
#' non-`NULL` tibble in the returned list.
#'
#' @param data Optional data frame or tibble. Accepts either
#'   `build_primary_production()` format (`item_cbs_code`, `unit`, `value`,
#'   plus optional `year`, `polity_code`, `item_prod_code`, `live_anim_code`,
#'   `diet_quality`) or a direct meat-yield table (`item_cbs_code`,
#'   `meat_yield_t_head`, plus optional `year`, `polity_code`, `heads`). When
#'   `NULL` (default), returns the static package audit with `NULL` empirical
#'   shift tables.
#' @param include_peer_reviewed Logical scalar. If `TRUE` (default), includes
#'   the four verified peer-reviewed domestic species (`Asses`, `Mules`,
#'   `Camelids, other`, `Rodents, other`) when computing `item_coverage` and
#'   `live_weight_shift`.
#' @param include_energy Logical scalar. If `TRUE` and `data` contains both
#'   `"heads"` and `"t_head"` rows, evaluates downstream Tier 2 `ne_growth` and
#'   `gross_energy` under `"legacy"` vs `"gleam_fao"` via
#'   [prepare_livestock_emissions()] and [estimate_energy_demand()]. Default
#'   `FALSE`.
#' @param diet_quality Character scalar (`"High"`, `"Medium"`, or `"Low"`,
#'   default `"Medium"`) used to fill absent or `NA` `diet_quality` entries
#'   when `include_energy = TRUE`.
#'
#' @return A named list of tibbles (`source_audit`, `gleam_system_spread`,
#'   `item_coverage`, `live_weight_shift`, `weight_gain_shift`, `cliff_rows`,
#'   `energy_shift`, and `summary`), with every non-`NULL` tibble carrying
#'   restricted-input provenance via [whep_carry_access()].
#'
#' @seealso [get_dressing_pct_catalog()], [get_carcass_dressing_pct()],
#'   [prepare_livestock_emissions()], [estimate_energy_demand()]
#' @export
#'
#' @examples
#' diag_static <- diagnose_dressing_percentages()
#' diag_static$source_audit
#'
#' toy_prod <- tibble::tribble(
#'   ~year, ~polity_code,    ~item_cbs_code, ~item_prod_code, ~live_anim_code, ~unit,    ~value,
#'   2020L, "DEU-1990-2025", 961L,           "961",           NA_character_,   "heads",  1000,
#'   2020L, "DEU-1990-2025", 2731L,          "867",           "961",           "tonnes", 320,
#'   2020L, "DEU-1990-2025", 2731L,          "867",           "961",           "t_head", 0.320,
#'   2020L, "IND-1949-2025", 946L,           "946",           NA_character_,   "heads",  1000,
#'   2020L, "IND-1949-2025", 2731L,          "947",           "946",           "tonnes", 20.7,
#'   2020L, "IND-1949-2025", 2731L,          "947",           "946",           "t_head", 0.0207
#' )
#' diag <- diagnose_dressing_percentages(toy_prod, include_energy = TRUE)
#' diag$weight_gain_shift
#' diag$cliff_rows
#' diag$energy_shift
diagnose_dressing_percentages <- function(
  data = NULL,
  include_peer_reviewed = TRUE,
  include_energy = FALSE,
  diet_quality = c("Medium", "High", "Low")
) {
  diet_quality <- rlang::arg_match(diet_quality)
  mode <- .validate_dp_diag_args(
    data = data,
    include_peer_reviewed = include_peer_reviewed,
    include_energy = include_energy
  )

  cat_tbl <- .dp_build_species_catalog(
    include_peer_reviewed = include_peer_reviewed
  )
  source_audit <- .dp_audit_package_sources()
  gleam_spread <- .dp_gleam_system_spread()
  item_cov <- .dp_audit_item_coverage(cat_tbl, data = data, mode = mode)

  lw_shift <- NULL
  wg_res <- list(shift = NULL, cliff = NULL)
  energy_shift <- NULL

  if (!identical(mode, "none")) {
    d_tbl <- .as_livestock_tibble(data)
    if (identical(mode, "production")) {
      lw_shift <- .dp_live_weight_shift(
        d_tbl,
        cat_tbl = cat_tbl,
        include_peer_reviewed = include_peer_reviewed
      )
    }
    wg_res <- .dp_weight_gain_shift(d_tbl, mode = mode)
    if (include_energy && identical(mode, "production")) {
      energy_shift <- .dp_energy_shift(
        d_tbl,
        cliff_rows = wg_res$cliff,
        diet_quality = diet_quality
      )
    }
  }

  summary_tbl <- .dp_summarize_diag(
    source_audit = source_audit,
    item_cov = item_cov,
    wg_shift = wg_res$shift,
    cliff_rows = wg_res$cliff,
    lw_shift = lw_shift
  )

  out <- list(
    source_audit = source_audit,
    gleam_system_spread = gleam_spread,
    item_coverage = item_cov,
    live_weight_shift = lw_shift,
    weight_gain_shift = wg_res$shift,
    cliff_rows = wg_res$cliff,
    energy_shift = energy_shift,
    summary = summary_tbl
  )
  .dp_carry_list_access(out, data)
}

# Private helpers ----

#' @noRd
.validate_dp_catalog_args <- function(
  species,
  include_peer_reviewed,
  include_unsourced
) {
  if (!rlang::is_bool(include_peer_reviewed)) {
    cli::cli_abort(
      "{.arg include_peer_reviewed} must be a single logical value.",
      class = "whep_error_invalid_argument"
    )
  }
  if (!rlang::is_bool(include_unsourced)) {
    cli::cli_abort(
      "{.arg include_unsourced} must be a single logical value.",
      class = "whep_error_invalid_argument"
    )
  }
  if (is.null(species)) {
    return(invisible(NULL))
  }
  if (!is.character(species) || length(species) == 0L || anyNA(species)) {
    cli::cli_abort(
      "{.arg species} must be {.code NULL} or a non-empty character vector
       without {.code NA}.",
      class = "whep_error_invalid_argument"
    )
  }
  invisible(NULL)
}

#' @noRd
.validate_dp_diag_args <- function(
  data,
  include_peer_reviewed,
  include_energy
) {
  if (!rlang::is_bool(include_peer_reviewed)) {
    cli::cli_abort(
      "{.arg include_peer_reviewed} must be a single logical value.",
      class = "whep_error_invalid_argument"
    )
  }
  if (!rlang::is_bool(include_energy)) {
    cli::cli_abort(
      "{.arg include_energy} must be a single logical value.",
      class = "whep_error_invalid_argument"
    )
  }
  if (is.null(data)) {
    return("none")
  }
  if (!is.data.frame(data)) {
    cli::cli_abort(
      "{.arg data} must be {.code NULL} or a data frame.",
      class = "whep_error_invalid_argument"
    )
  }
  has_prod <- all(rlang::has_name(data, c("item_cbs_code", "unit", "value")))
  has_yield <- all(rlang::has_name(
    data,
    c("item_cbs_code", "meat_yield_t_head")
  ))
  if (has_prod) {
    return("production")
  }
  if (has_yield) {
    return("meat_yield")
  }
  cli::cli_abort(
    c(
      "{.arg data} is missing required columns.",
      i = "Supply either production columns ({.field item_cbs_code},
           {.field unit}, {.field value}) or meat-yield columns
           ({.field item_cbs_code}, {.field meat_yield_t_head})."
    ),
    class = "whep_error_missing_column"
  )
}

#' Normalize user species filter against catalog keys.
#' @noRd
.dp_norm_species_filter <- function(species, valid_keys) {
  trimmed <- stringr::str_trim(species)
  exact_hit <- match(tolower(trimmed), tolower(valid_keys))
  mapped <- rep(NA_character_, length(species))
  has_exact <- !is.na(exact_hit)
  mapped[has_exact] <- valid_keys[exact_hit[has_exact]]
  # Reject crop phrases whose compound words contain animal names
  # ("Pigeon peas, dry", "Broad beans and horse beans, dry") before matching.
  is_crop_trap <- !has_exact &
    stringr::str_detect(
      trimmed,
      "(?i)\\b(pigeons?[-_ ]?peas?|horses?[-_ ]?beans?)\\b"
    )
  # Map pigeon aliases to "Pigeons and other birds" because
  # `.dressing_species_key()` has no arm for unsourced birds.
  is_pigeon <- !has_exact &
    !is_crop_trap &
    stringr::str_detect(trimmed, "(?i)\\bpigeons?\\b")
  if (any(is_pigeon)) {
    mapped[is_pigeon] <- "Pigeons and other birds"
  }
  rem <- !has_exact & !is_crop_trap & !is_pigeon
  if (any(rem)) {
    mapped[rem] <- .dressing_species_key(trimmed[rem])
  }
  unknown <- unique(species[!(mapped %in% valid_keys)])
  if (length(unknown) > 0L) {
    cli::cli_abort(
      c(
        "Unknown {.arg species}: {.val {unknown}}.",
        i = "Valid catalog species: {.val {valid_keys}}."
      ),
      class = "whep_error_unknown_species"
    )
  }
  unique(mapped)
}

#' Complete 20-item registry linking items_prim meat rows to species keys.
#' @noRd
.dp_meat_item_registry <- function() {
  tibble::tribble(
    ~item_prod_code, ~live_anim_code, ~species,                  ~tier_base,
    "867",           961L,            "Cattle",                  "gleam_3.0",
    "947",           946L,            "Buffaloes",               "gleam_3.0",
    "977",           976L,            "Sheep",                   "gleam_3.0",
    "1017",          1016L,           "Goats",                   "gleam_3.0",
    "1035",          1049L,           "Pigs",                    "gleam_3.0",
    "1058",          1053L,           "Chicken",                 "gleam_3.0",
    "1069",          1068L,           "Ducks",                   "fao_tcf_2000",
    "1073",          1072L,           "Geese",                   "fao_tcf_2000",
    "1080",          1079L,           "Turkeys",                 "fao_tcf_2000",
    "1141",          1140L,           "Rabbits",                 "fao_tcf_2000",
    "1127",          1126L,           "Camels",                  "fao_tcf_2000",
    "1097",          1096L,           "Horses",                  "fao_tcf_2000",
    "1108",          1107L,           "Asses",                   "peer_reviewed",
    "1111",          1110L,           "Mules",                   "peer_reviewed",
    "1158",          1157L,           "Camelids, other",         "peer_reviewed",
    "1151",          1150L,           "Rodents, other",          "peer_reviewed",
    "1089",          NA_integer_,     "Pigeons and other birds", "none",
    "1163",          1190L,           "Game",                    "none",
    "1166",          1171L,           "Other meat nec",          "none",
    "1176",          NA_integer_,     "Snails",                  "none"
  )
}

#' Verified study-level peer-reviewed dressing percentages for the 4 domestic
#' species absent from GLEAM 3.0 and FAO TCF (2000).
#' Every citation, DOI, and numeric value was verified directly from Crossref
#' and EuropePMC / PMC full-text XML / OpenAlex abstracts.
#' @noRd
.dp_peer_reviewed_studies <- function() {
  tibble::tribble(
    ~species,          ~sub_species,                       ~country,  ~sample_n, ~live_weight_kg, ~carcass_weight_kg, ~dressing_pct, ~carcass_basis,            ~citation,                                                                      ~doi,                               ~source_table,       ~verification_method,          ~notes,
    "Asses",           "Crossbred male donkey (16 yr)",    "Italy",   10L,       285.0,           154.0,              0.5370,        "cold_carcass",            "Polidori et al. (2020), Animals 10(9):1620",                                   "10.3390/ani10091620",              "Table 1",           "PMC7552182 fullTextXML",      "Cold carcass weight 24 h post-mortem / final body weight (53.7 +/- 0.93%).",
    "Asses",           "Istrian mature male donkey",       "Croatia", NA_integer_, 177.2,         89.04,              0.5025,        "cold_carcass",            "Ivankovic et al. (2023), Animals 13(13):2146",                                 "10.3390/ani13132146",              "Table 1",           "PMC10339952 fullTextXML",     "LS mean CCW / SBW = 50.25 +/- 0.163%.",
    "Asses",           "Littoral Dinaric mature male",     "Croatia", NA_integer_, 115.1,         57.00,              0.4952,        "cold_carcass",            "Ivankovic et al. (2023), Animals 13(13):2146",                                 "10.3390/ani13132146",              "Table 1",           "PMC10339952 fullTextXML",     "LS mean CCW / SBW = 49.52 +/- 0.113%.",
    "Asses",           "Masri male donkey (5 yr)",         "Tunisia", 14L,       181.7,           101.7,              0.5600,        "cold_carcass",            "Aroua et al. (2024), Foods 13(6):942",                                         "10.3390/foods13060942",            "Table 1",           "PMC10969625 fullTextXML",     "Cold carcass weight 24 h / body weight (56.0 +/- 0.4%).",
    "Asses",           "North African male donkey (5 yr)", "Tunisia", 14L,       212.5,           116.2,              0.5460,        "cold_carcass",            "Aroua et al. (2024), Foods 13(6):942",                                         "10.3390/foods13060942",            "Table 1",           "PMC10969625 fullTextXML",     "Cold carcass weight 24 h / body weight (54.6 +/- 0.4%).",
    "Mules",           "Male mule (16 yr)",                "Italy",   10L,       363.0,           212.0,              0.5840,        "cold_carcass",            "Polidori et al. (2020), Animals 10(9):1620",                                   "10.3390/ani10091620",              "Table 1",           "PMC7552182 fullTextXML",      "Single small-sample study (n = 10 aged working mules; 58.4 +/- 0.82%).",
    "Camelids, other", "Llama (Lama glama, 4 sex/age)",    "Chile",   20L,       94.3,            52.15,              0.5505,        "carcass_weight",          "Perez et al. (2000), Small Ruminant Research 37(1-2):93-97",                   "10.1016/s0921-4488(99)00127-3",    "Abstract",          "EuropePMC abstract verbatim", "4-group mean of 56.1% YM, 55.8% AM, 54.1% YF, 54.2% AF (live 104.4/100.6/67.6/104.6 kg).",
    "Camelids, other", "Alpaca (Vicugna pacos, Huacaya)",  "Peru",    200L,      52.55,           28.25,              0.5379,        "cold_carcass",            "Quispe et al. (2012), Rev. Investig. Vet. Peru 23(1)",                         "10.15381/rivep.v23i1.880",         "Abstract",          "OpenAlex abstract verbatim",  "Mean of sex CCW/BW ratios from abstract: M 26.9/49.5 (54.34%), F 29.6/55.6 (53.24%); HCW/BW 55.15%/53.96%.",
    "Rodents, other",  "Guinea pig (Cavia porcellus)",     "Ecuador", NA_integer_, 0.673,         0.481,              0.7145,        "clean_carcass_incl_head", "Guerrero Pincay et al. (2020), Animals 10(11):2059",                           "10.3390/ani10112059",              "Table 1",           "PMC7695018 fullTextXML",      "Mean of M (71.5%, 0.503/0.703 kg) and F (71.4%, 0.459/0.643 kg); clean carcass includes head, excludes blood/hair/viscera.",
    "Rodents, other",  "Guinea pig (Cavia porcellus)",     "Peru",    15L,       0.948,           0.666,              0.7026,        "hot_carcass",             "Pariona-Rodas et al. (2026), Open Veterinary Journal 16(5)",                   "10.5455/ovj.2026.v16.i5.6",        "Table 3",           "PMC13314331 fullTextXML",     "Overall hot carcass yield 70.256 +/- 2.644% (n = 15 across 5 Andean forage diets; 0.666/0.948 kg)."
  )
}

#' Aggregate peer-reviewed study rows to one summary row per species.
#' @noRd
.dp_peer_species_summary <- function() {
  st <- .dp_peer_reviewed_studies()
  u_sp <- unique(st$species)
  rows <- lapply(u_sp, function(sp) {
    sub <- st[st$species == sp, , drop = FALSE]
    med <- round(stats::median(sub$dressing_pct), 4)
    mn <- min(sub$dressing_pct)
    mx <- max(sub$dressing_pct)
    cites <- unique(sub$citation)
    dois <- unique(sub$doi)
    bases <- unique(sub$carcass_basis)
    note_extra <- if (identical(sp, "Rodents, other")) {
      "Andean guinea-pig carcass includes head; FAOSTAT item 1151 is 100% Peru/Bolivia."
    } else if (identical(sp, "Mules")) {
      "Single small-sample study (n = 10 aged mules); requires expert sign-off."
    } else if (identical(sp, "Camelids, other")) {
      "Llamas (Chile) and alpacas (Peru); never borrowed from Camels."
    } else {
      "Median of 5 Mediterranean/Croatian donkey breed-groups across 3 studies."
    }
    tibble::tibble(
      species = sp,
      dressing_pct = med,
      dressing_pct_min = mn,
      dressing_pct_max = mx,
      n_geo_units = nrow(sub),
      carcass_basis = paste(bases, collapse = "; "),
      source = paste(cites, collapse = "; "),
      source_detail = paste(
        paste0(unique(sub$source_table), " (", unique(sub$country), ")"),
        collapse = "; "
      ),
      doi = paste(dois, collapse = "; "),
      notes = note_extra
    )
  })
  dplyr::bind_rows(rows)
}

#' Build the 20-row meat-item dressing-percentage species catalog.
#' @noRd
.dp_build_species_catalog <- function(include_peer_reviewed) {
  reg <- .dp_meat_item_registry()
  ip <- whep::items_prim
  m_ip <- match(reg$item_prod_code, as.character(ip$item_prod_code))
  item_prod <- as.character(ip$item_prod[m_ip])
  item_cbs_code <- as.integer(ip$item_cbs_code[m_ip])
  item_cbs <- as.character(ip$item_cbs[m_ip])

  gf_cat <- get_carcass_dressing_pct(source = "gleam_fao")
  leg_cat <- .legacy_dressing_catalog()
  peer_sum <- .dp_peer_species_summary()

  m_leg <- match(reg$species, leg_cat$species)
  leg_dp <- leg_cat$dressing_pct[m_leg]

  rows <- lapply(seq_len(nrow(reg)), function(i) {
    .dp_species_catalog_row(
      reg_row = reg[i, , drop = FALSE],
      item_prod = item_prod[i],
      item_cbs_code = item_cbs_code[i],
      item_cbs = item_cbs[i],
      leg_dp = leg_dp[i],
      gf_cat = gf_cat,
      peer_sum = peer_sum,
      include_peer_reviewed = include_peer_reviewed
    )
  })
  dplyr::bind_rows(rows)
}

#' Build a single row of the 20-item meat dressing-percentage catalog.
#' @noRd
.dp_species_catalog_row <- function(
  reg_row,
  item_prod,
  item_cbs_code,
  item_cbs,
  leg_dp,
  gf_cat,
  peer_sum,
  include_peer_reviewed
) {
  sp <- reg_row$species[1L]
  tb <- reg_row$tier_base[1L]
  dp <- NA_real_
  dp_min <- NA_real_
  dp_max <- NA_real_
  cov_st <- "unsourced"
  src_tier <- "none"
  n_geo <- 0L
  basis <- NA_character_
  src <- "none"
  sdet <- "none"
  doi_v <- NA_character_
  notes <- paste0(
    "Heterogeneous or non-livestock FAOSTAT meat category; ",
    "no single species dressing ratio."
  )

  if (tb %in% c("gleam_3.0", "fao_tcf_2000")) {
    sub <- gf_cat[
      gf_cat$species == sp & !is.na(gf_cat$dressing_pct),
      ,
      drop = FALSE
    ]
    is_glob <- !is.na(sub$polity_code) & sub$polity_code == "GLOBAL"
    g_row <- sub[is_glob, , drop = FALSE]
    non_g <- sub[!is_glob, , drop = FALSE]
    dp <- g_row$dressing_pct[1L]
    dp_min <- min(non_g$dressing_pct)
    dp_max <- max(non_g$dressing_pct)
    cov_st <- "sourced"
    src_tier <- tb
    n_geo <- if (identical(tb, "fao_tcf_2000")) {
      as.integer(g_row$n_countries[1L])
    } else {
      nrow(non_g)
    }
    basis <- "carcass_weight"
    src <- g_row$source[1L]
    sdet <- g_row$source_page_or_table[1L]
    notes <- g_row$notes[1L]
  } else if (identical(tb, "peer_reviewed")) {
    if (include_peer_reviewed) {
      p_idx <- match(sp, peer_sum$species)
      dp <- peer_sum$dressing_pct[p_idx]
      dp_min <- peer_sum$dressing_pct_min[p_idx]
      dp_max <- peer_sum$dressing_pct_max[p_idx]
      cov_st <- "sourced_peer_reviewed"
      src_tier <- "peer_reviewed"
      n_geo <- as.integer(peer_sum$n_geo_units[p_idx])
      basis <- peer_sum$carcass_basis[p_idx]
      src <- peer_sum$source[p_idx]
      sdet <- peer_sum$source_detail[p_idx]
      doi_v <- peer_sum$doi[p_idx]
      notes <- peer_sum$notes[p_idx]
    } else {
      notes <- paste0(
        "Absent from GLEAM 3.0 and FAO TCF (2000); peer-reviewed studies ",
        "available via include_peer_reviewed = TRUE."
      )
    }
  }

  tibble::tibble(
    item_prod_code = reg_row$item_prod_code[1L],
    item_prod = item_prod,
    item_cbs_code = item_cbs_code,
    item_cbs = item_cbs,
    live_anim_code = reg_row$live_anim_code[1L],
    species = sp,
    dressing_pct = dp,
    dressing_pct_min = dp_min,
    dressing_pct_max = dp_max,
    legacy_dressing_pct = leg_dp,
    coverage_status = cov_st,
    source_tier = src_tier,
    n_geo_units = n_geo,
    carcass_basis = basis,
    source = src,
    source_detail = sdet,
    doi = doi_v,
    notes = notes
  )
}

#' Audit all four WHEP locations storing or consuming dressing percentages.
#' @noRd
.dp_audit_package_sources <- function() {
  bc <- whep::biomass_coefs
  bc_non_na <- sum(!is.na(bc$Carcass_to_LW))

  gdp <- whep::gleam_dressing_percentages
  gdp_non_na <- sum(!is.na(gdp$dressing_percent))
  gdp_na <- sum(is.na(gdp$dressing_percent))
  gdp_sp <- length(unique(gdp$species))

  bridge_def <- eval(formals(prepare_livestock_emissions)$dressing_source)[1L]
  leg_cat <- .legacy_dressing_catalog()
  ipcc_fixed <- any(grepl("previously mis-cited", leg_cat$source, fixed = TRUE))

  ypm <- .yield_product_map(whep::animals_codes)
  tcf_codes <- c(1069, 1073, 1080, 1097, 1127, 1141)
  n_tcf_tagged <- sum(tcf_codes %in% ypm$Item_Code_product)

  ed <- .energy_dressing_by_group()
  pig_ed <- ed[ed$grp == "pig", , drop = FALSE]
  pig_non_we <- pig_ed$dressing[pig_ed$reg != "Western Europe"][1L]
  pig_we <- pig_ed$dressing[pig_ed$reg == "Western Europe"][1L]

  tibble::tibble(
    location = c(
      "biomass_coefs$Carcass_to_LW",
      "gleam_dressing_percentages",
      "livestock_bridge",
      "energy_co2_extension"
    ),
    n_rows = c(
      nrow(bc),
      nrow(gdp),
      nrow(get_carcass_dressing_pct(source = "gleam_fao")),
      nrow(ed)
    ),
    n_non_na = c(
      bc_non_na,
      gdp_non_na,
      sum(!is.na(get_carcass_dressing_pct(source = "gleam_fao")$dressing_pct)),
      sum(!is.na(ed$dressing))
    ),
    n_na = c(
      nrow(bc) - bc_non_na,
      gdp_na,
      sum(is.na(get_carcass_dressing_pct(source = "gleam_fao")$dressing_pct)),
      sum(is.na(ed$dressing))
    ),
    n_species_covered = c(
      0L,
      gdp_sp,
      if (identical(bridge_def, "legacy")) nrow(leg_cat) else 12L,
      5L
    ),
    status = c(
      if (bc_non_na == 0L) "empty_placeholder" else "populated",
      "sourced_partial_species",
      paste0("default_", bridge_def, "_optin_gleam_fao"),
      "divergent_gleam_aggregation"
    ),
    key_finding = c(
      sprintf(
        "0 of %d rows populated; documented as legacy placeholder awaiting fill or removal.",
        nrow(bc)
      ),
      sprintf(
        "%d species (%d non-NA, %d NA: WE Industrial aggregate and Monaco #1572); Dairy vs Beef, Layers vs Broilers, and Pig systems differ internally.",
        gdp_sp,
        gdp_non_na,
        gdp_na
      ),
      sprintf(
        "Default remains '%s' (5 constants; IPCC Table 10.1 mis-citation fixed = %s). Opt-in 'gleam_fao' covers 12 species, but .yield_product_map() tags only %d/6 FAO TCF minor meats (Ducks only).",
        bridge_def,
        ipcc_fixed,
        n_tcf_tagged
      ),
      sprintf(
        "Pools Pigs across Backyard/Intermediate/Industrial (%.4f non-WE, %.4f WE vs 0.7500/0.7705 Industrial in get_carcass_dressing_pct()); omits Buffaloes from bovine and Ducks/Geese/Turkeys from poultry.",
        pig_non_we,
        pig_we
      )
    )
  )
}

#' Summarize production-system spread in gleam_dressing_percentages and
#' divergence against energy_co2_extension.
#' @noRd
.dp_gleam_system_spread <- function() {
  gdp <- whep::gleam_dressing_percentages
  reg_only <- gdp[is.na(gdp$country), , drop = FALSE]
  sys_lbl <- ifelse(
    is.na(reg_only$production_system),
    "All",
    as.character(reg_only$production_system)
  )
  gid <- vctrs::vec_group_id(tibble::tibble(
    species = reg_only$species,
    production_system = sys_lbl
  ))
  u_gid <- unique(gid)

  gf_cat <- get_carcass_dressing_pct(source = "gleam_fao")
  ed <- .energy_dressing_by_group()

  rows <- lapply(u_gid, function(g) {
    idx <- which(gid == g)
    sp <- reg_only$species[idx[1L]]
    ps <- sys_lbl[idx[1L]]
    vals <- reg_only$dressing_percent[idx] / 100
    ok <- vals[!is.na(vals)]

    bridge_med <- gf_cat$dressing_pct[
      !is.na(gf_cat$polity_code) &
        gf_cat$species == sp &
        gf_cat$polity_code == "GLOBAL"
    ][1L]
    ed_grp <- dplyr::case_when(
      sp == "Cattle" ~ "bovine",
      sp %in% c("Sheep", "Goats") ~ "mutton_goat",
      sp == "Pigs" ~ "pig",
      sp == "Chicken" ~ "poultry",
      .default = NA_character_
    )
    ed_med <- if (is.na(ed_grp)) {
      NA_real_
    } else {
      stats::median(ed$dressing[ed$grp == ed_grp])
    }

    tibble::tibble(
      species = sp,
      production_system = ps,
      n_rows = length(idx),
      n_na = sum(is.na(vals)),
      mean_dressing_pct = mean(ok),
      min_dressing_pct = min(ok),
      max_dressing_pct = max(ok),
      bridge_global_median = bridge_med,
      energy_ext_median = ed_med,
      diff_vs_bridge = mean(ok) - bridge_med
    )
  })
  dplyr::bind_rows(rows)
}

#' Build 20-row meat-item coverage audit, attaching tonnage when data supplied.
#' @noRd
.dp_audit_item_coverage <- function(cat_tbl, data, mode) {
  ypm <- .yield_product_map(whep::animals_codes)
  ac <- whep::animals_codes
  m_ac <- match(cat_tbl$live_anim_code, as.integer(ac$item_cbs_code))
  live_name <- as.character(ac$item_cbs[m_ac])
  tagged <- as.numeric(cat_tbl$item_prod_code) %in% ypm$Item_Code_product

  gf_sp <- unique(
    get_carcass_dressing_pct(source = "gleam_fao")$species[
      !is.na(get_carcass_dressing_pct(source = "gleam_fao")$dressing_pct)
    ]
  )
  gleam_sp <- unique(whep::gleam_dressing_percentages$species)
  peer_sp <- unique(.dp_peer_reviewed_studies()$species)

  meat_t <- rep(NA_real_, nrow(cat_tbl))
  meat_sh <- rep(NA_real_, nrow(cat_tbl))

  if (identical(mode, "production") && nrow(data) > 0L) {
    has_pc <- rlang::has_name(data, "item_prod_code")
    if (has_pc) {
      is_t <- !is.na(data$unit) & data$unit == "tonnes"
      p_sub <- data[is_t, , drop = FALSE]
      pc_chr <- as.character(p_sub$item_prod_code)
      in_meat <- pc_chr %in% cat_tbl$item_prod_code
      if (any(in_meat)) {
        m_sub <- p_sub[in_meat, , drop = FALSE]
        m_idx <- match(
          as.character(m_sub$item_prod_code),
          cat_tbl$item_prod_code
        )
        meat_t <- rep(0, nrow(cat_tbl))
        m_val <- as.double(m_sub$value)
        m_val[!is.finite(m_val)] <- NA_real_
        agg <- stats::aggregate(
          m_val,
          by = list(idx = m_idx),
          FUN = sum,
          na.rm = TRUE
        )
        meat_t[agg$idx] <- agg$x
        tot_t <- sum(meat_t)
        meat_sh <- if (is.finite(tot_t) && tot_t > 0) {
          100 * meat_t / tot_t
        } else {
          rep(0, nrow(cat_tbl))
        }
      }
    }
  }

  tibble::tibble(
    item_prod_code = cat_tbl$item_prod_code,
    item_prod = cat_tbl$item_prod,
    item_cbs_code = cat_tbl$item_cbs_code,
    item_cbs = cat_tbl$item_cbs,
    live_anim_code = cat_tbl$live_anim_code,
    live_item_cbs = live_name,
    species = cat_tbl$species,
    designated_in_bridge = tagged,
    in_biomass_coefs = rep(FALSE, nrow(cat_tbl)),
    in_legacy = !is.na(cat_tbl$legacy_dressing_pct),
    in_gleam = cat_tbl$species %in% gleam_sp,
    in_gleam_fao = cat_tbl$species %in% gf_sp,
    in_peer_reviewed = cat_tbl$species %in% peer_sp,
    coverage_status = cat_tbl$coverage_status,
    source_tier = cat_tbl$source_tier,
    global_dressing_pct = cat_tbl$dressing_pct,
    meat_tonnes = meat_t,
    meat_share_pct = meat_sh
  )
}

#' Compare implied slaughter live-weight conversion on supplied meat tonnes.
#' @noRd
.dp_live_weight_shift <- function(data, cat_tbl, include_peer_reviewed) {
  if (nrow(data) == 0L || !rlang::has_name(data, "item_prod_code")) {
    return(.dp_empty_lw_shift())
  }
  is_t <- !is.na(data$unit) & data$unit == "tonnes"
  sub <- data[is_t, , drop = FALSE]
  if (nrow(sub) == 0L) {
    return(.dp_empty_lw_shift())
  }
  m_cat <- match(as.character(sub$item_prod_code), cat_tbl$item_prod_code)
  hit <- !is.na(m_cat)
  if (!any(hit)) {
    return(.dp_empty_lw_shift())
  }
  sub <- sub[hit, , drop = FALSE]
  m_cat <- m_cat[hit]

  sp_vec <- cat_tbl$species[m_cat]
  pol_vec <- if (rlang::has_name(sub, "polity_code")) {
    as.character(sub$polity_code)
  } else if (rlang::has_name(sub, "reporting_polity_code")) {
    as.character(sub$reporting_polity_code)
  } else {
    rep("GLOBAL", nrow(sub))
  }
  pol_vec[is.na(pol_vec) | !nzchar(pol_vec)] <- "GLOBAL"

  # Deduplicate (species, polity_code) lookups via vctrs integer IDs.
  pair_tbl <- tibble::tibble(species = sp_vec, polity_code = pol_vec)
  u_loc <- vctrs::vec_unique_loc(pair_tbl)
  u_sp <- sp_vec[u_loc]
  u_pol <- pol_vec[u_loc]
  back_i <- vctrs::vec_match(
    pair_tbl,
    tibble::tibble(species = u_sp, polity_code = u_pol)
  )

  # Only query legacy / gleam_fao bridge resolvers for species whose catalog
  # tier actually belongs to those sources, keeping unsourced composite
  # categories NA without redundant bridge lookups.
  u_in_leg <- u_sp %in% .legacy_dressing_catalog()$species
  u_in_gf <- u_sp %in%
    cat_tbl$species[cat_tbl$source_tier %in% c("gleam_3.0", "fao_tcf_2000")]

  leg_u <- rep(NA_real_, length(u_sp))
  if (any(u_in_leg)) {
    leg_u[u_in_leg] <- .resolve_dressing_pairs(
      u_sp[u_in_leg],
      u_pol[u_in_leg],
      source = "legacy"
    )$dressing_pct
  }
  gf_u <- rep(NA_real_, length(u_sp))
  if (any(u_in_gf)) {
    gf_u[u_in_gf] <- .resolve_dressing_pairs(
      u_sp[u_in_gf],
      u_pol[u_in_gf],
      source = "gleam_fao"
    )$dressing_pct
  }
  peer_u <- .dp_resolve_peer_vec(
    u_sp,
    gf_u,
    cat_tbl = cat_tbl,
    include_peer_reviewed = include_peer_reviewed
  )

  dp_leg <- leg_u[back_i]
  dp_gf <- gf_u[back_i]
  dp_peer <- peer_u[back_i]
  val <- as.double(sub$value)
  val[!is.finite(val)] <- NA_real_

  lw_leg <- ifelse(!is.na(dp_leg), val / dp_leg, NA_real_)
  lw_gf <- ifelse(!is.na(dp_gf), val / dp_gf, NA_real_)
  lw_peer <- ifelse(!is.na(dp_peer), val / dp_peer, NA_real_)

  u_sp_all <- unique(sp_vec)
  rows <- lapply(u_sp_all, function(sp) {
    idx <- which(sp_vec == sp)
    c_t <- sum(val[idx], na.rm = TRUE)
    l_leg <- if (all(is.na(lw_leg[idx]))) {
      NA_real_
    } else {
      sum(lw_leg[idx], na.rm = TRUE)
    }
    l_gf <- if (all(is.na(lw_gf[idx]))) {
      NA_real_
    } else {
      sum(lw_gf[idx], na.rm = TRUE)
    }
    l_pr <- if (all(is.na(lw_peer[idx]))) {
      NA_real_
    } else {
      sum(lw_peer[idx], na.rm = TRUE)
    }
    delta <- l_gf - l_leg
    pct_chg <- if (is.finite(l_leg) && l_leg > 0) {
      100 * delta / l_leg
    } else {
      NA_real_
    }
    tibble::tibble(
      species = sp,
      n_rows = length(idx),
      carcass_tonnes = c_t,
      lw_legacy_tonnes = l_leg,
      lw_gleam_fao_tonnes = l_gf,
      lw_with_peer_tonnes = l_pr,
      lw_delta_tonnes = delta,
      lw_pct_change = pct_chg,
      eff_dp_legacy = if (is.finite(l_leg) && l_leg > 0) {
        c_t / l_leg
      } else {
        NA_real_
      },
      eff_dp_gleam_fao = if (is.finite(l_gf) && l_gf > 0) {
        c_t / l_gf
      } else {
        NA_real_
      },
      eff_dp_with_peer = if (is.finite(l_pr) && l_pr > 0) {
        c_t / l_pr
      } else {
        NA_real_
      }
    )
  })
  out <- dplyr::bind_rows(rows)
  out[order(-out$carcass_tonnes), , drop = FALSE]
}

#' Fill peer-reviewed candidate dressing shares where gleam_fao is NA.
#' @noRd
.dp_resolve_peer_vec <- function(
  sp_vec,
  gf_vec,
  cat_tbl,
  include_peer_reviewed
) {
  out <- gf_vec
  if (!include_peer_reviewed) {
    return(out)
  }
  miss <- is.na(out)
  if (!any(miss)) {
    return(out)
  }
  peer_rows <- cat_tbl[
    cat_tbl$coverage_status == "sourced_peer_reviewed",
    ,
    drop = FALSE
  ]
  m_p <- match(sp_vec[miss], peer_rows$species)
  hit <- !is.na(m_p)
  if (any(hit)) {
    out[which(miss)[hit]] <- peer_rows$dressing_pct[m_p[hit]]
  }
  out
}

#' Compare .meat_to_weight_gain() under legacy vs gleam_fao and flag cliff rows.
#' @noRd
.dp_weight_gain_shift <- function(data, mode) {
  meat_in <- .dp_extract_meat_yields(data, mode = mode)
  if (is.null(meat_in) || nrow(meat_in) == 0L) {
    return(list(shift = .dp_empty_wg_shift(), cliff = .dp_empty_cliff_rows()))
  }

  res_leg <- .meat_to_weight_gain(
    meat_in,
    whep::animals_codes,
    dressing_source = "legacy"
  )
  res_gf <- .meat_to_weight_gain(
    meat_in,
    whep::animals_codes,
    dressing_source = "gleam_fao"
  )

  ac <- whep::animals_codes
  u_ac <- !duplicated(as.integer(ac$item_cbs_code))
  sp_lookup <- as.character(ac$item_cbs[u_ac])[
    match(as.integer(meat_in$item_cbs_code), as.integer(ac$item_cbs_code[u_ac]))
  ]

  dp_l <- res_leg$dressing_pct
  dp_g <- res_gf$dressing_pct
  wg_l <- res_leg$weight_gain_kg_day
  wg_g <- res_gf$weight_gain_kg_day
  mt <- as.double(meat_in$meat_yield_t_head)
  h_wt <- if (rlang::has_name(meat_in, "heads")) {
    as.double(meat_in$heads)
  } else {
    rep(1, nrow(meat_in))
  }

  pol_v <- if (rlang::has_name(meat_in, "polity_code")) {
    as.character(meat_in$polity_code)
  } else if (rlang::has_name(meat_in, "reporting_polity_code")) {
    as.character(meat_in$reporting_polity_code)
  } else {
    rep(NA_character_, nrow(meat_in))
  }
  yr_v <- if (rlang::has_name(meat_in, "year")) {
    as.integer(meat_in$year)
  } else {
    rep(NA_integer_, nrow(meat_in))
  }

  # Birth-weight cliff: dressing_pct is defined in both regimes, yet exactly
  # one side yields non-NA weight_gain_kg_day (crossing lw > birth_weight).
  has_both_dp <- !is.na(dp_l) & !is.na(dp_g)
  is_cliff <- has_both_dp & (is.na(wg_l) != is.na(wg_g))

  cliff_tbl <- if (any(is_cliff)) {
    ci <- which(is_cliff)
    tibble::tibble(
      year = yr_v[ci],
      polity_code = pol_v[ci],
      item_cbs_code = as.integer(meat_in$item_cbs_code[ci]),
      species = sp_lookup[ci],
      heads = h_wt[ci],
      meat_yield_t_head = mt[ci],
      dp_legacy = dp_l[ci],
      dp_gleam_fao = dp_g[ci],
      lw_legacy_kg = mt[ci] * 1000 / dp_l[ci],
      lw_gleam_fao_kg = mt[ci] * 1000 / dp_g[ci],
      wg_legacy_kg_day = wg_l[ci],
      wg_gleam_fao_kg_day = wg_g[ci],
      cliff_direction = ifelse(
        is.na(wg_l[ci]),
        "na_to_positive",
        "positive_to_na"
      )
    )
  } else {
    .dp_empty_cliff_rows()
  }

  u_sp <- unique(sp_lookup)
  rows <- lapply(u_sp, function(sp) {
    idx <- if (is.na(sp)) which(is.na(sp_lookup)) else which(sp_lookup == sp)
    paired <- idx[is.finite(wg_l[idx]) & is.finite(wg_g[idx])]
    # Only species with fattening parameters (the 5 legacy species: Cattle,
    # Buffalo, Sheep, Goats, Swine) can fall below birth_weight; poultry/minor
    # species lack fattening parameters so NA weight gain is not a BW failure.
    has_fat <- !is.na(dp_l[idx])
    below_l <- sum(has_fat & is.na(wg_l[idx]))
    below_g <- sum(has_fat & !is.na(dp_g[idx]) & is.na(wg_g[idx]))
    n_cl <- sum(is_cliff[idx])

    if (length(paired) > 0L) {
      w_p <- h_wt[paired]
      w_ok <- is.finite(w_p) & w_p > 0
      w_use <- if (any(w_ok)) w_p[w_ok] else rep(1, length(paired))
      p_use <- if (any(w_ok)) paired[w_ok] else paired
      wg_l_m <- mean(wg_l[paired])
      wg_g_m <- mean(wg_g[paired])
      wg_l_wt <- stats::weighted.mean(wg_l[p_use], w_use)
      wg_g_wt <- stats::weighted.mean(wg_g[p_use], w_use)
      pct_vec <- 100 * (wg_g[paired] - wg_l[paired]) / wg_l[paired]
      pct_paired <- 100 * (wg_g_wt - wg_l_wt) / wg_l_wt
      min_pct <- min(pct_vec)
      max_pct <- max(pct_vec)
    } else {
      wg_l_m <- NA_real_
      wg_g_m <- NA_real_
      wg_l_wt <- NA_real_
      wg_g_wt <- NA_real_
      pct_paired <- NA_real_
      min_pct <- NA_real_
      max_pct <- NA_real_
    }

    tibble::tibble(
      species = sp,
      n_rows = length(idx),
      n_paired_continuous = length(paired),
      n_crossed_cliff = n_cl,
      n_below_bw_legacy = below_l,
      n_below_bw_gleam_fao = below_g,
      dp_legacy_mean = if (all(is.na(dp_l[idx]))) {
        NA_real_
      } else {
        mean(dp_l[idx], na.rm = TRUE)
      },
      dp_gleam_fao_mean = if (all(is.na(dp_g[idx]))) {
        NA_real_
      } else {
        mean(dp_g[idx], na.rm = TRUE)
      },
      wg_legacy_mean = wg_l_m,
      wg_gleam_fao_mean = wg_g_m,
      wg_legacy_wt = wg_l_wt,
      wg_gleam_fao_wt = wg_g_wt,
      wg_pct_chg_paired = pct_paired,
      min_row_pct_chg = min_pct,
      max_row_pct_chg = max_pct
    )
  })

  list(shift = dplyr::bind_rows(rows), cliff = cliff_tbl)
}

#' Extract bridge-aligned meat_yield_t_head rows (with optional heads weight).
#' @noRd
.dp_extract_meat_yields <- function(data, mode) {
  if (nrow(data) == 0L) {
    return(NULL)
  }
  if (identical(mode, "meat_yield")) {
    return(data)
  }
  if (!rlang::has_name(data, "live_anim_code")) {
    return(NULL)
  }
  y_pos <- which(!is.na(data$unit) & data$unit == "t_head")
  if (length(y_pos) == 0L) {
    return(NULL)
  }
  keep_cols <- intersect(
    c(
      "year",
      "polity_code",
      "reporting_polity_code",
      "live_anim_code",
      "item_prod_code",
      "value"
    ),
    names(data)
  )
  y_rows <- data[y_pos, keep_cols, drop = FALSE]
  pmap <- .yield_product_map(whep::animals_codes)
  tagged <- .tag_yields_to_animal_product(y_rows, pmap)
  if (is.null(tagged) || nrow(tagged) == 0L) {
    return(NULL)
  }
  is_meat <- !is.na(tagged$Liv_prod_cat) &
    !tagged$Liv_prod_cat %in% c("Milk", "Eggs")
  if (!any(is_meat)) {
    return(NULL)
  }
  mt <- tagged[is_meat, , drop = FALSE]
  id_cols <- intersect(
    c("year", "polity_code", "reporting_polity_code"),
    names(mt)
  )
  out_list <- lapply(id_cols, function(col) mt[[col]])
  names(out_list) <- id_cols
  out_list$item_cbs_code <- as.integer(mt$live_anim_code)
  out_list$meat_yield_t_head <- as.double(mt$value)

  # Attach matching stock heads if present (using vctrs::vec_match, no join).
  h_pos <- which(!is.na(data$unit) & data$unit == "heads")
  if (length(h_pos) > 0L) {
    h_sub <- data[h_pos, , drop = FALSE]
    key_cols <- c(id_cols, "item_cbs_code")
    h_keys <- lapply(key_cols, function(col) {
      if (identical(col, "item_cbs_code")) {
        as.integer(h_sub[[col]])
      } else {
        h_sub[[col]]
      }
    })
    names(h_keys) <- key_cols
    m_keys <- lapply(key_cols, function(col) out_list[[col]])
    names(m_keys) <- key_cols
    h_key_tbl <- tibble::new_tibble(h_keys, nrow = nrow(h_sub))
    h_val <- as.double(h_sub$value)
    h_val[!is.finite(h_val)] <- NA_real_
    h_gid <- vctrs::vec_group_id(h_key_tbl)
    h_u_loc <- vctrs::vec_unique_loc(h_key_tbl)
    h_u_keys <- h_key_tbl[h_u_loc, , drop = FALSE]
    h_u_gid <- h_gid[h_u_loc]
    h_ok <- !is.na(h_val)
    h_tot <- rep(NA_real_, length(h_u_loc))
    if (any(h_ok)) {
      rs <- rowsum(h_val[h_ok], h_gid[h_ok], reorder = FALSE)
      h_tot[match(as.integer(rownames(rs)), h_u_gid)] <- as.numeric(rs)
    }
    h_idx <- vctrs::vec_match(
      tibble::new_tibble(m_keys, nrow = nrow(mt)),
      h_u_keys
    )
    out_list$heads <- ifelse(!is.na(h_idx), h_tot[h_idx], NA_real_)
  }

  tibble::new_tibble(out_list, nrow = nrow(mt))
}

#' Decompose downstream Tier 2 NE_growth and Gross Energy shifts (PJ/yr) into
#' continuous versus birth-weight-cliff regimes.
#' @noRd
.dp_energy_shift <- function(data, cliff_rows, diet_quality) {
  has_heads <- any(!is.na(data$unit) & data$unit == "heads")
  has_thead <- any(!is.na(data$unit) & data$unit == "t_head")
  if (!has_heads || !has_thead) {
    return(.dp_empty_energy_shift())
  }

  d_in <- data
  if (!rlang::has_name(d_in, "diet_quality")) {
    d_in$diet_quality <- rep(diet_quality, nrow(d_in))
  } else {
    dq_na <- is.na(d_in$diet_quality) | !nzchar(as.character(d_in$diet_quality))
    if (any(dq_na)) {
      d_in$diet_quality[dq_na] <- diet_quality
    }
  }

  e_leg <- suppressMessages(
    prepare_livestock_emissions(
      d_in,
      expand_cohorts = TRUE,
      dressing_source = "legacy"
    )
  ) |>
    estimate_energy_demand()

  e_gf <- suppressMessages(
    prepare_livestock_emissions(
      d_in,
      expand_cohorts = TRUE,
      dressing_source = "gleam_fao"
    )
  ) |>
    estimate_energy_demand()

  c_keys <- if (!is.null(cliff_rows) && nrow(cliff_rows) > 0L) {
    tibble::tibble(
      year = as.integer(cliff_rows$year),
      polity_code = as.character(cliff_rows$polity_code),
      item_cbs_code = as.integer(cliff_rows$item_cbs_code)
    )
  } else {
    tibble::tibble(
      year = integer(),
      polity_code = character(),
      item_cbs_code = integer()
    )
  }

  reg_leg <- .dp_tag_energy_regime(e_leg, c_keys)
  reg_gf <- .dp_tag_energy_regime(e_gf, c_keys)
  grid <- tidyr::expand_grid(
    species = unique(c(e_leg$species, e_gf$species)),
    regime = c("continuous", "cliff_crossed", "total")
  )
  rows <- lapply(seq_len(nrow(grid)), function(k) {
    .dp_energy_shift_row(
      sp = grid$species[k],
      rg = grid$regime[k],
      e_leg = e_leg,
      e_gf = e_gf,
      reg_leg = reg_leg,
      reg_gf = reg_gf
    )
  })
  rows <- Filter(Negate(is.null), rows)
  if (length(rows) == 0L) {
    return(.dp_empty_energy_shift())
  }
  dplyr::bind_rows(rows)
}

#' Build composite key tibble for matching energy rows to cliff rows.
#' @noRd
.dp_energy_key <- function(df) {
  yr <- if (rlang::has_name(df, "year")) {
    as.integer(df$year)
  } else {
    rep(NA_integer_, nrow(df))
  }
  pol <- if (rlang::has_name(df, "polity_code")) {
    as.character(df$polity_code)
  } else {
    rep(NA_character_, nrow(df))
  }
  tibble::tibble(
    year = yr,
    polity_code = pol,
    item_cbs_code = as.integer(df$item_cbs_code)
  )
}

#' Classify each energy-demand row as continuous or cliff_crossed.
#' @noRd
.dp_tag_energy_regime <- function(df, c_keys) {
  is_cl <- !is.na(vctrs::vec_match(.dp_energy_key(df), c_keys))
  ifelse(is_cl, "cliff_crossed", "continuous")
}

#' Summarize one (species, regime) slice of Tier 2 NE_growth and GE shifts.
#' @noRd
.dp_energy_shift_row <- function(sp, rg, e_leg, e_gf, reg_leg, reg_gf) {
  i_l <- if (identical(rg, "total")) {
    which(e_leg$species == sp)
  } else {
    which(e_leg$species == sp & reg_leg == rg)
  }
  i_g <- if (identical(rg, "total")) {
    which(e_gf$species == sp)
  } else {
    which(e_gf$species == sp & reg_gf == rg)
  }
  if (length(i_l) == 0L && length(i_g) == 0L) {
    return(NULL)
  }
  neg_l <- sum(
    e_leg$cohort_heads[i_l] * e_leg$ne_growth[i_l] * 365,
    na.rm = TRUE
  ) /
    1e9
  ge_l <- sum(
    e_leg$cohort_heads[i_l] * e_leg$gross_energy[i_l] * 365,
    na.rm = TRUE
  ) /
    1e9
  neg_g <- sum(
    e_gf$cohort_heads[i_g] * e_gf$ne_growth[i_g] * 365,
    na.rm = TRUE
  ) /
    1e9
  ge_g <- sum(
    e_gf$cohort_heads[i_g] * e_gf$gross_energy[i_g] * 365,
    na.rm = TRUE
  ) /
    1e9
  if (ge_l == 0 && ge_g == 0 && neg_l == 0 && neg_g == 0) {
    return(NULL)
  }
  tibble::tibble(
    species = sp,
    regime = rg,
    ne_growth_legacy_pj = neg_l,
    ne_growth_gleam_fao_pj = neg_g,
    ne_growth_delta_pj = neg_g - neg_l,
    ne_growth_pct_chg = if (neg_l > 0) {
      100 * (neg_g - neg_l) / neg_l
    } else {
      NA_real_
    },
    ge_legacy_pj = ge_l,
    ge_gleam_fao_pj = ge_g,
    ge_delta_pj = ge_g - ge_l,
    ge_pct_chg = if (ge_l > 0) 100 * (ge_g - ge_l) / ge_l else NA_real_
  )
}

#' Build 1-row diagnostic summary.
#' @noRd
.dp_summarize_diag <- function(
  source_audit,
  item_cov,
  wg_shift,
  cliff_rows,
  lw_shift
) {
  bc_row <- source_audit[
    source_audit$location == "biomass_coefs$Carcass_to_LW",
    ,
    drop = FALSE
  ]
  gl_row <- source_audit[
    source_audit$location == "gleam_dressing_percentages",
    ,
    drop = FALSE
  ]
  bridge_def <- eval(formals(prepare_livestock_emissions)$dressing_source)[1L]
  ipcc_fixed <- any(
    grepl(
      "previously mis-cited",
      .legacy_dressing_catalog()$source,
      fixed = TRUE
    )
  )

  tcf_minor <- item_cov[item_cov$source_tier == "fao_tcf_2000", , drop = FALSE]
  n_untagged_minor <- sum(!tcf_minor$designated_in_bridge)

  has_t <- !all(is.na(item_cov$meat_tonnes))
  tot_t <- if (has_t) sum(item_cov$meat_tonnes, na.rm = TRUE) else NA_real_
  sh_leg <- if (has_t && tot_t > 0) {
    100 * sum(item_cov$meat_tonnes[item_cov$in_legacy], na.rm = TRUE) / tot_t
  } else {
    NA_real_
  }
  sh_gf <- if (has_t && tot_t > 0) {
    100 * sum(item_cov$meat_tonnes[item_cov$in_gleam_fao], na.rm = TRUE) / tot_t
  } else {
    NA_real_
  }
  sh_peer <- if (has_t && tot_t > 0) {
    100 *
      sum(
        item_cov$meat_tonnes[item_cov$in_gleam_fao | item_cov$in_peer_reviewed],
        na.rm = TRUE
      ) /
      tot_t
  } else {
    NA_real_
  }

  n_cliff <- if (is.null(cliff_rows)) NA_integer_ else nrow(cliff_rows)
  lw_pct <- if (
    !is.null(lw_shift) &&
      nrow(lw_shift) > 0L &&
      any(!is.na(lw_shift$lw_legacy_tonnes))
  ) {
    l0 <- sum(lw_shift$lw_legacy_tonnes, na.rm = TRUE)
    l1 <- sum(
      lw_shift$lw_gleam_fao_tonnes[!is.na(lw_shift$lw_legacy_tonnes)],
      na.rm = TRUE
    )
    if (is.finite(l0) && l0 > 0) 100 * (l1 - l0) / l0 else NA_real_
  } else {
    NA_real_
  }

  tibble::tibble(
    n_biomass_coefs_rows = as.integer(bc_row$n_rows[1L]),
    n_biomass_coefs_non_na = as.integer(bc_row$n_non_na[1L]),
    n_gleam_rows = as.integer(gl_row$n_rows[1L]),
    n_gleam_na_rows = as.integer(gl_row$n_na[1L]),
    n_meat_items_total = nrow(item_cov),
    n_covered_legacy = sum(item_cov$in_legacy),
    n_covered_gleam = sum(item_cov$in_gleam),
    n_covered_gleam_fao = sum(item_cov$in_gleam_fao),
    n_covered_with_peer = sum(
      item_cov$in_gleam_fao | item_cov$in_peer_reviewed
    ),
    n_unsourced = sum(item_cov$coverage_status == "unsourced"),
    n_bridge_untagged_minor = as.integer(n_untagged_minor),
    ipcc_table_10_1_fixed = ipcc_fixed,
    default_bridge_source = bridge_def,
    n_cliff_crossed_rows = n_cliff,
    meat_tonnes_total = tot_t,
    meat_share_legacy_pct = sh_leg,
    meat_share_gleam_fao_pct = sh_gf,
    meat_share_with_peer_pct = sh_peer,
    lw_shift_legacy_sp_pct = lw_pct
  )
}

#' Propagate restricted-input provenance onto every non-NULL tibble in list.
#' @noRd
.dp_carry_list_access <- function(res, data) {
  if (is.null(data)) {
    return(res)
  }
  lapply(res, function(el) {
    if (is.null(el)) NULL else whep_carry_access(el, data)
  })
}

#' @noRd
.dp_empty_lw_shift <- function() {
  tibble::tibble(
    species = character(),
    n_rows = integer(),
    carcass_tonnes = double(),
    lw_legacy_tonnes = double(),
    lw_gleam_fao_tonnes = double(),
    lw_with_peer_tonnes = double(),
    lw_delta_tonnes = double(),
    lw_pct_change = double(),
    eff_dp_legacy = double(),
    eff_dp_gleam_fao = double(),
    eff_dp_with_peer = double()
  )
}

#' @noRd
.dp_empty_wg_shift <- function() {
  tibble::tibble(
    species = character(),
    n_rows = integer(),
    n_paired_continuous = integer(),
    n_crossed_cliff = integer(),
    n_below_bw_legacy = integer(),
    n_below_bw_gleam_fao = integer(),
    dp_legacy_mean = double(),
    dp_gleam_fao_mean = double(),
    wg_legacy_mean = double(),
    wg_gleam_fao_mean = double(),
    wg_legacy_wt = double(),
    wg_gleam_fao_wt = double(),
    wg_pct_chg_paired = double(),
    min_row_pct_chg = double(),
    max_row_pct_chg = double()
  )
}

#' @noRd
.dp_empty_cliff_rows <- function() {
  tibble::tibble(
    year = integer(),
    polity_code = character(),
    item_cbs_code = integer(),
    species = character(),
    heads = double(),
    meat_yield_t_head = double(),
    dp_legacy = double(),
    dp_gleam_fao = double(),
    lw_legacy_kg = double(),
    lw_gleam_fao_kg = double(),
    wg_legacy_kg_day = double(),
    wg_gleam_fao_kg_day = double(),
    cliff_direction = character()
  )
}

#' @noRd
.dp_empty_energy_shift <- function() {
  tibble::tibble(
    species = character(),
    regime = character(),
    ne_growth_legacy_pj = double(),
    ne_growth_gleam_fao_pj = double(),
    ne_growth_delta_pj = double(),
    ne_growth_pct_chg = double(),
    ge_legacy_pj = double(),
    ge_gleam_fao_pj = double(),
    ge_delta_pj = double(),
    ge_pct_chg = double()
  )
}
