# Offline invariant, partition, boundary, and failure-mode tests covering
# FishStat production, polity source targets, native crop input preparation,
# and nitrogen loss helpers.

# Shared inline fixtures (.inv_*) --------------------------------------------

.inv_fishstat_species <- function() {
  tibble::tribble(
    ~`3A_Code`, ~Name_En,               ~ISSCAAP_Group_En,
    "VET",      "Anchoveta",            "Herrings, sardines, anchovies",
    "COD",      "Atlantic cod",         "Cods, hakes, haddocks",
    "FRF",      "Freshwater fishes",    "Miscellaneous freshwater fishes",
    "LJN",      "Japanese kelp",        "Brown seaweeds",
    "TTL",      "Marine turtles nei",   "Turtles"
  )
}

.inv_fishstat_countries <- function() {
  tibble::tribble(
    ~UN_Code, ~Identifier, ~ISO3_Code, ~Name_En,
    "392",    "110",       "JPN",      "Japan",
    "604",    "170",       "PER",      "Peru",
    "810",    "228",       "SUN",      "Union of Soviet Socialist Republics [former]",
    "840",    "231",       "USA",      "United States of America",
    "278",    "",          "",         "East Germany",
    "180",    "250",       "COD",      "Democratic Republic of the Congo",
    "458",    "131",       "MYS",      "Malaysia",
    "504",    "143",       "MAR",      "Morocco",
    "804",    "230",       "UKR",      "Ukraine",
    "836",    "276",       "EAZ",      "United Republic of Tanzania, Zanzibar",
    "896",    "252",       "",         "Other NEI",
    "897",    "",          "",         ""
  )
}

.inv_write_fishstat <- function(
  dir,
  qty,
  species = .inv_fishstat_species(),
  countries = .inv_fishstat_countries()
) {
  data.table::fwrite(qty, file.path(dir, "Global_production_quantity.csv"))
  data.table::fwrite(species, file.path(dir, "CL_FI_SPECIES_GROUPS.csv"))
  data.table::fwrite(countries, file.path(dir, "CL_FI_COUNTRY_GROUPS.csv"))
  invisible(dir)
}

.inv_polity_targets_fix <- function() {
  list(
    production = tibble::tribble(
      ~source,   ~source_area_code, ~year, ~item_prod_code, ~harvested_area_ha, ~territorial_basis,
      "archive", "usa_src",         1958L, 15L,             40,                 "source_reported",
      "archive", "usa_src",         1959L, 15L,             60,                 "source_reported",
      "archive", "usa_src",         1959L, 56L,             20,                 "source_reported"
    ),
    mapping = tibble::tribble(
      ~source,   ~source_area_code, ~start_year, ~end_year, ~polity_code,
      "archive", "usa_src",         1867L,       1959L,     "USA-1867-1959",
      "archive", "usa_src",         1959L,       2025L,     "USA-1959-2025"
    ),
    type_mapping = tibble::tribble(
      ~item_prod_code, ~luh2_type,
      15L,             "c3ann",
      56L,             "c3ann"
    )
  )
}

.inv_prep_data <- function() {
  list(
    production = tibble::tribble(
      ~source,   ~source_area_code, ~year, ~item_prod_code, ~harvested_area_ha, ~territorial_basis,
      "archive", "reg_a",           1950L, 15L,             30,                 "source_reported",
      "archive", "reg_a",           1950L, 56L,             70,                 "source_reported"
    ),
    mapping = tibble::tribble(
      ~source,   ~source_area_code, ~start_year, ~end_year, ~polity_code,
      "archive", "reg_a",           1867L,       1959L,     "USA-1867-1959"
    ),
    support = tibble::tribble(
      ~lon, ~lat, ~polity_code,    ~start_year, ~end_year, ~cell_area_ha, ~land_area_ha,
      0.25, 0.25, "USA-1867-1959", 1867L,       1959L,     100,           100
    ),
    luh2 = tibble::tribble(
      ~year, ~lon, ~lat, ~luh2_type, ~crop_ha, ~irrig_ha,
      1950L, 0.25, 0.25, "c3ann",    100,      25
    ),
    type_mapping = tibble::tribble(
      ~item_prod_code, ~luh2_type,
      15L,             "c3ann",
      56L,             "c3ann"
    ),
    crop_patterns = tibble::tribble(
      ~lon, ~lat, ~item_prod_code, ~harvest_fraction,
      0.25, 0.25, 15L,             0.4,
      0.25, 0.25, 56L,             0.6
    ),
    mirca = tibble::tribble(
      ~lon, ~lat, ~item_prod_code, ~irrig_ha, ~rainfed_ha,
      0.25, 0.25, 15L,             40,        60,
      0.25, 0.25, 56L,             10,        90
    ),
    input_revisions = list(
      production = "rev-prod",
      mapping = "rev-map",
      support = "rev-sup",
      luh2 = "rev-luh2",
      crop_patterns = "rev-pat",
      mirca = "rev-mirca"
    )
  )
}

.inv_n_cascade_fixture <- function() {
  tibble::tribble(
    ~n_input_t, ~crop_uptake_t, ~fert_type,  ~item_cbs_code, ~moisture_regime,
    ~water_regime, ~climate, ~irrig_type, ~irrig_cat,  ~land_use,   ~cn_input,
    ~tillage,        ~som_share, ~root_depth_cm, ~soil_porosity,
    ~soil_field_capacity, ~soil_wilting_point, ~soil_texture_class,
    ~soil_drainage_class,      ~soil_organic_carbon_pct, ~temp_c_annual_mean,
    ~area_ha, ~runoff_mm, ~surface_runoff_fraction, ~slope_m_per_km,
    ~excreta_cpp_share,
    120,        50,             "Synthetic", 2511L,          "wet",
    "rainfed",     "ATL",    "Tier_1",    "Rainfed",   "Cropland",  12,
    "Tillage",       0.03,       100,            0.45,
    0.29,                 0.14,                "medium",
    "moderately_well_drained", 2.0,                      14,
    100,      300,        0.10,                     5,
    NA_real_,
    100,        40,             "Solid",     2807L,          "wet",
    "irrigated",   "MED",    "Flooded",   "Irrigated", "Cropland",  20,
    "Not_specified", 0.06,       80,             0.42,
    0.29,                 0.14,                "fine",
    "imperfectly_drained",     3.5,                      18,
    80,       250,        0.15,                     4,
    NA_real_,
    80,         30,             "Liquid",    2807L,          "dry",
    "rainfed",     "MED",    "Flooded",   "Rainfed",   "Cropland",  18,
    "Not_specified", 0.03,       90,             0.40,
    0.29,                 0.14,                "coarse",
    "well_drained",            1.5,                      20,
    60,       120,        0.05,                     8,
    NA_real_,
    70,         25,             "Human",     2511L,          "dry",
    "irrigated",   "MED",    "Drip",      "Irrigated", "Cropland",  16,
    "Not_specified", 0.06,       75,             0.43,
    0.29,                 0.14,                "medium",
    "moderately_well_drained", 2.5,                      17,
    50,       180,        0.08,                     6,
    NA_real_,
    90,         35,             "Excreta",   3000L,          "wet",
    "rainfed",     "ATL",    "Tier_1",    "Rainfed",   "Grassland", 15,
    "Not_specified", 0.06,       60,             0.44,
    0.29,                 0.14,                "medium",
    "well_drained",            4.0,                      12,
    120,      400,        0.20,                     10,
    0.65
  )
}

.inv_leach_base <- function(n = 1L, ...) {
  base <- tibble::tribble(
    ~n_surplus_t, ~fert_type, ~climate, ~irrig_cat, ~land_use, ~cn_input,
    ~tillage,        ~som_share, ~root_depth_cm, ~soil_porosity,
    ~soil_field_capacity,
    100,          "Solid",    "MED",    "Rainfed",  "Cropland", NA_real_,
    "Not_specified", 0.06,       100,            0.45,
    0.30
  )
  dplyr::mutate(base[rep(1L, n), ], ...)
}

.inv_gnm_base <- function(n = 1L, ...) {
  base <- tibble::tribble(
    ~n_surplus_t, ~n_input_std_t, ~nh3_n_t, ~area_ha, ~runoff_mm,
    ~surface_runoff_fraction, ~slope_m_per_km, ~land_use,  ~temp_c_annual_mean,
    ~soil_field_capacity, ~soil_wilting_point, ~soil_texture_class,
    ~soil_drainage_class,      ~soil_organic_carbon_pct,
    100,          150,            10,       100,      120,
    0.1,                      5,               "Cropland", 15,
    0.29,                 0.14,                "medium",
    "moderately_well_drained", 2
  )
  dplyr::mutate(base[rep(1L, n), ], ...)
}

# Section 1: Pre-1961 FishStat polity_code & coverage_status invariants ------

testthat::test_that("pre-1961 FishStat polity_code and coverage_status form an exhaustive partition", {
  td <- withr::local_tempdir()
  qty <- tibble::tribble(
    ~COUNTRY.UN_CODE, ~SPECIES.ALPHA_3_CODE, ~AREA.CODE, ~PRODUCTION_SOURCE_DET.CODE, ~MEASURE, ~PERIOD, ~VALUE, ~STATUS,
    # Adopted via area_crosswalk
    "392",            "VET",                 "61",       "CAPTURE",                   "Q_tlw",  1955L,   1200,   "A",
    "604",            "VET",                 "87",       "CAPTURE",                   "Q_tlw",  1955L,   185,    "A",
    "810",            "COD",                 "27",       "CAPTURE",                   "Q_tlw",  1955L,   2500,   "A",
    # Adopted via polity_label fallback (pre-1961 historical spans & aliases)
    "840",            "COD",                 "21",       "CAPTURE",                   "Q_tlw",  1955L,   2700,   "A",
    "392",            "VET",                 "61",       "CAPTURE",                   "Q_tlw",  1950L,   3067,   "A",
    "278",            "COD",                 "27",       "CAPTURE",                   "Q_tlw",  1955L,   65,     "A",
    "180",            "FRF",                 "01",       "CAPTURE",                   "Q_tlw",  1955L,   80,     "A",
    # polity_not_live (in FAOSTAT crosswalk, not live in year, no label alias)
    "458",            "VET",                 "71",       "CAPTURE",                   "Q_tlw",  1955L,   110,    "A",
    "504",            "VET",                 "34",       "CAPTURE",                   "Q_tlw",  1953L,   125,    "A",
    "804",            "FRF",                 "05",       "CAPTURE",                   "Q_tlw",  1955L,   15,     "A",
    # area_unresolved (Zanzibar nulled id, Other NEI, blank id & name)
    "836",            "VET",                 "51",       "CAPTURE",                   "Q_tlw",  1955L,   12,     "A",
    "896",            "VET",                 "51",       "CAPTURE",                   "Q_tlw",  1955L,   5,      "A",
    "897",            "VET",                 "51",       "CAPTURE",                   "Q_tlw",  1950L,   3,      "A",
    "897",            "VET",                 "51",       "CAPTURE",                   "Q_tlw",  1955L,   7,      "A"
  )
  .inv_write_fishstat(td, qty)

  out <- whep::read_fishstat_production(dir = td)

  # All three coverage_status buckets and all three polity_source states appear.
  testthat::expect_setequal(
    unique(out$coverage_status),
    c("adopted", "polity_not_live", "area_unresolved")
  )
  testthat::expect_setequal(
    unique(out$polity_source),
    c("area_crosswalk", "polity_label", "unresolved")
  )

  # Strict biconditional between coverage_status, polity_code, and polity_source.
  is_ad <- out$coverage_status == "adopted"
  testthat::expect_identical(!is.na(out$polity_code), is_ad)
  testthat::expect_identical(
    out$polity_source %in% c("area_crosswalk", "polity_label"),
    is_ad
  )
  testthat::expect_identical(out$polity_source == "unresolved", !is_ad)

  # Every adopted polity_code exists in whep::polities and is live in its year.
  pol_ref <- as.data.frame(
    whep::polities[, c("polity_code", "start_year", "end_year")]
  )
  ad_check <- out |>
    dplyr::filter(.data$coverage_status == "adopted") |>
    dplyr::left_join(pol_ref, by = "polity_code", relationship = "many-to-one")
  testthat::expect_false(anyNA(ad_check$start_year))
  testthat::expect_true(all(
    ad_check$year >= ad_check$start_year & ad_check$year <= ad_check$end_year
  ))

  # Mass conservation across the three-way partition and provenance attributes.
  part_sums <- out |>
    dplyr::summarise(t = sum(.data$value), .by = "coverage_status")
  testthat::expect_equal(sum(part_sums$t), sum(qty$VALUE))
  prov <- attr(out, "provenance")
  testthat::expect_identical(prov$unresolved_rows, sum(!is_ad))
  testthat::expect_equal(prov$unresolved_tonnes, sum(out$value[!is_ad]))

  # include_unresolved = FALSE warns with multi-year reporter span and keeps
  # exact adopted tonnage with zero unresolved rows.
  testthat::expect_warning(
    ad_only <- whep::read_fishstat_production(
      dir = td,
      include_unresolved = FALSE
    ),
    regexp = "1950-1955",
    class = "whep_fishstat_unadopted"
  )
  testthat::expect_equal(sum(ad_only$value), sum(out$value[is_ad]))
  testthat::expect_identical(attr(ad_only, "provenance")$unresolved_rows, 0L)
  testthat::expect_equal(attr(ad_only, "provenance")$unresolved_tonnes, 0)

  # map_fishstat_to_cbs keeps polity_not_live and area_unresolved distinct
  # even though both have polity_code == NA for the same (year, item_cbs_code).
  mapped <- whep::map_fishstat_to_cbs(out, aggregate = TRUE)
  unres_1955 <- dplyr::filter(
    mapped,
    .data$year == 1955L,
    .data$item_cbs_code == 2763L,
    is.na(.data$polity_code)
  )
  testthat::expect_setequal(
    unres_1955$coverage_status,
    c("polity_not_live", "area_unresolved")
  )
  testthat::expect_equal(
    dplyr::filter(unres_1955, .data$coverage_status == "polity_not_live") |>
      dplyr::pull("value"),
    110
  )
  testthat::expect_equal(
    dplyr::filter(unres_1955, .data$coverage_status == "area_unresolved") |>
      dplyr::pull("value"),
    12 + 5 + 7
  )
  testthat::expect_equal(sum(mapped$value), sum(out$value))

  testthat::skip_if_not_installed("pointblank")
  out |>
    pointblank::expect_col_exists(c(
      "year",
      "polity_code",
      "coverage_status",
      "polity_source",
      "value"
    )) |>
    pointblank::expect_col_vals_not_null(c(
      "year",
      "coverage_status",
      "polity_source",
      "value"
    )) |>
    pointblank::expect_col_vals_in_set(
      "coverage_status",
      c("adopted", "polity_not_live", "area_unresolved")
    ) |>
    pointblank::expect_col_vals_in_set(
      "polity_source",
      c("area_crosswalk", "polity_label", "unresolved")
    ) |>
    pointblank::expect_col_vals_gte("value", 0)

  ad_only |>
    pointblank::expect_col_vals_not_null("polity_code") |>
    pointblank::expect_col_vals_equal("coverage_status", "adopted")
})

testthat::test_that("FishStat label skip, containment scope, bridge schema, and lineage-walk guards", {
  # When every row adopts via area_crosswalk, label fallback is never invoked.
  called <- new.env(parent = emptyenv())
  called$n <- 0L
  testthat::local_mocked_bindings(
    resolve_polity_label = function(...) {
      called$n <- called$n + 1L
      NA_character_
    },
    .package = "whep"
  )
  all_cross <- tibble::tribble(
    ~year, ~reporter_code, ~area_code, ~reporter_name, ~value,
    1955L, "392",          110L,       "Japan",        500,
    1955L, "604",          170L,       "Peru",         200
  )
  res_cross <- whep:::.fsp_resolve_polities(all_cross)
  testthat::expect_identical(called$n, 0L)
  testthat::expect_true(all(res_cross$coverage_status == "adopted"))
  testthat::expect_true(all(res_cross$polity_source == "area_crosswalk"))

  # Containment ignores unadopted rows and years strictly before start_year.
  syn_cnt <- tibble::tribble(
    ~member_code,    ~container_code, ~start_year, ~end_year,
    "AAA-1950-1960", "CCC-1950-1960", 1950L,       1960L
  )
  rows_skip <- tibble::tribble(
    ~reporter_code, ~polity_code,    ~coverage_status,  ~year, ~value,
    "001",          "AAA-1950-1960", "polity_not_live", 1955L, 50,
    "003",          "CCC-1950-1960", "adopted",         1955L, 100,
    "001",          "AAA-1950-1960", "adopted",         1949L, 50,
    "003",          "CCC-1950-1960", "adopted",         1949L, 100
  )
  ov_none <- testthat::expect_no_warning(
    whep:::.fsp_check_containment(rows_skip, containment = syn_cnt)
  )
  testthat::expect_identical(nrow(ov_none), 0L)

  # map_fishstat_to_cbs populates isscaap_group_name when only integer
  # isscaap_group is supplied, and aborts on each missing bridge column.
  int_only <- tibble::tribble(
    ~year, ~polity_code,    ~isscaap_group, ~value,
    1955L, "PER-1942-2025", 35L,            150,
    1955L, "PER-1942-2025", 72L,            10
  )
  kept_int <- whep::map_fishstat_to_cbs(
    int_only,
    aggregate = FALSE,
    keep_unmapped = TRUE
  )
  testthat::expect_true("isscaap_group_name" %in% names(kept_int))
  testthat::expect_false(anyNA(kept_int$isscaap_group_name))
  testthat::expect_identical(
    kept_int$mapping_status,
    c("mapped", "held_scope")
  )

  br_ok <- tibble::tribble(
    ~isscaap_group, ~isscaap_description,            ~item_cbs_code,
    35L,            "Herrings, sardines, anchovies", 2763L
  )
  for (col in c("isscaap_group", "isscaap_description", "item_cbs_code")) {
    testthat::expect_error(
      whep::map_fishstat_to_cbs(
        int_only,
        bridge = dplyr::select(br_ok, -dplyr::all_of(col))
      ),
      class = "whep_fishstat_map_bridge"
    )
  }

  # diagnose_pre1961_fish_production aborts on every missing required column.
  fs_ok <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~value,
    1955L, "PER-1942-2025", 2763L,          200
  )
  cbs_ok <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~value,
    1961L, "PER-1942-2025", 2763L,          0
  )
  for (col in c("year", "polity_code", "item_cbs_code", "value")) {
    testthat::expect_error(
      whep::diagnose_pre1961_fish_production(
        dplyr::select(fs_ok, -dplyr::all_of(col)),
        cbs_ok
      ),
      class = "whep_fishstat_diag_schema"
    )
  }
  for (col in c("year", "polity_code", "item_cbs_code", "value")) {
    testthat::expect_error(
      whep::diagnose_pre1961_fish_production(
        fs_ok,
        dplyr::select(cbs_ok, -dplyr::all_of(col))
      ),
      class = "whep_fishstat_diag_schema"
    )
  }

  # .fsp_walk_to_anchor refuses split successors (";"), ambiguous 2-hit
  # reverse predecessors, and cycles (> 6 steps).
  syn_pol <- data.frame(
    polity_code = c(
      "SPL-1900-1955",
      "REV-1900-1955",
      "R1-1955-2025",
      "R2-1955-2025",
      "CYC-A",
      "CYC-B"
    ),
    start_year = c(1900L, 1900L, 1955L, 1955L, 1900L, 1900L),
    end_year = c(1955L, 1955L, 2025L, 2025L, 1955L, 1955L),
    predecessor = c(
      NA_character_,
      NA_character_,
      "REV-1900-1955",
      "REV-1900-1955",
      NA_character_,
      NA_character_
    ),
    successor = c(
      "R1-1955-2025; R2-1955-2025",
      NA_character_,
      NA_character_,
      NA_character_,
      "CYC-B",
      "CYC-A"
    ),
    stringsAsFactors = FALSE
  )
  anchors <- c("R1-1955-2025", "R2-1955-2025")
  testthat::expect_identical(
    whep:::.fsp_walk_to_anchor("SPL-1900-1955", anchors, 1961L, syn_pol),
    "SPL-1900-1955"
  )
  testthat::expect_identical(
    whep:::.fsp_walk_to_anchor("REV-1900-1955", anchors, 1961L, syn_pol),
    "REV-1900-1955"
  )
  testthat::expect_identical(
    whep:::.fsp_walk_to_anchor("CYC-A", anchors, 1961L, syn_pol),
    "CYC-A"
  )

  # No FishStat rows in anchor_year + zero CBS anchor yield NA ratios cleanly.
  diag_no_anc <- whep::diagnose_pre1961_fish_production(
    fs_ok,
    cbs_ok,
    pre_years = 1955L,
    anchor_year = 1961L
  )
  testthat::expect_true(all(is.na(
    diag_no_anc$by_year$ratio_to_anchor_fishstat
  )))
  testthat::expect_true(all(is.na(
    diag_no_anc$anchor_reconciliation$ratio_fishstat_to_cbs
  )))
  testthat::expect_true(diag_no_anc$summary$mass_conserved)

  testthat::skip_if_not_installed("pointblank")
  diag_no_anc$by_year |>
    pointblank::expect_col_exists(c(
      "year",
      "fishstat_tonnes",
      "unresolved_tonnes",
      "baseline_tonnes"
    )) |>
    pointblank::expect_col_vals_gte(
      c("fishstat_tonnes", "unresolved_tonnes", "baseline_tonnes"),
      0
    )
  diag_no_anc$summary |>
    pointblank::expect_col_vals_equal("mass_conserved", TRUE)
})

# Section 2: Pre-1961 polity source targets & native crop preparation --------

testthat::test_that("polity_source_targets rejects missing columns, forbidden cols, bad strings, and bad values", {
  fix <- .inv_polity_targets_fix()

  # Missing every required column in production or mapping aborts loudly.
  prod_req <- c(
    "source",
    "source_area_code",
    "year",
    "item_prod_code",
    "harvested_area_ha",
    "territorial_basis"
  )
  for (col in prod_req) {
    testthat::expect_error(
      whep:::.polity_source_targets(
        dplyr::select(fix$production, -dplyr::all_of(col)),
        fix$mapping
      ),
      regexp = col
    )
  }
  map_req <- c(
    "source",
    "source_area_code",
    "start_year",
    "end_year",
    "polity_code"
  )
  for (col in map_req) {
    testthat::expect_error(
      whep:::.polity_source_targets(
        fix$production,
        dplyr::select(fix$mapping, -dplyr::all_of(col))
      ),
      regexp = col
    )
  }

  # Relabelled or internal join columns on production are forbidden.
  for (forbid in c("polity_code", ".source_row", "start_year", "end_year")) {
    p_bad <- fix$production
    p_bad[[forbid]] <- if (forbid == "polity_code") "USA-1867-1959" else 1L
    testthat::expect_error(
      whep:::.polity_source_targets(p_bad, fix$mapping),
      class = "whep_source_territory"
    )
  }

  # Non-character, blank, whitespace, or NA strings abort.
  for (bad_str in list("", "   ", NA_character_)) {
    p_str <- fix$production
    p_str$source_area_code[[1L]] <- bad_str
    testthat::expect_error(
      whep:::.polity_source_targets(p_str, fix$mapping),
      class = "whep_source_territory"
    )
    m_str <- fix$mapping
    m_str$polity_code[[1L]] <- bad_str
    testthat::expect_error(
      whep:::.polity_source_targets(fix$production, m_str),
      class = "whep_source_territory"
    )
  }
  p_num <- dplyr::mutate(fix$production, source_area_code = 1L)
  testthat::expect_error(
    whep:::.polity_source_targets(p_num, fix$mapping),
    class = "whep_source_territory"
  )

  # Fractional/Inf years, negative/Inf area, NA crop, degenerate/inverted span.
  bad_prods <- list(
    dplyr::mutate(fix$production, year = c(1958.5, 1959, 1959)),
    dplyr::mutate(fix$production, year = c(Inf, 1959, 1959)),
    dplyr::mutate(fix$production, harvested_area_ha = c(-0.5, 60, 20)),
    dplyr::mutate(fix$production, harvested_area_ha = c(Inf, 60, 20)),
    dplyr::mutate(fix$production, item_prod_code = c(NA_integer_, 15L, 56L))
  )
  for (p_bad in bad_prods) {
    testthat::expect_error(
      whep:::.polity_source_targets(p_bad, fix$mapping),
      class = "whep_source_territory"
    )
  }

  bad_maps <- list(
    dplyr::mutate(fix$mapping, end_year = c(1867L, 2025L)),
    dplyr::mutate(fix$mapping, start_year = c(1960L, 1959L)),
    dplyr::mutate(fix$mapping, start_year = c(1867.5, 1959))
  )
  for (m_bad in bad_maps) {
    testthat::expect_error(
      whep:::.polity_source_targets(fix$production, m_bad),
      class = "whep_source_territory"
    )
  }
})

testthat::test_that("polity_source_targets handles half-open transitions, crop types, irrigation caps, and 0-row inputs", {
  fix <- .inv_polity_targets_fix()

  # Half-open transition [1867, 1959) vs [1959, 2025) resolves deterministically
  # and preserves exact total harvested area.
  res <- whep:::.polity_source_targets(fix$production, fix$mapping)
  testthat::expect_identical(
    res$polity_code,
    c("USA-1867-1959", "USA-1959-2025", "USA-1959-2025")
  )
  testthat::expect_equal(
    sum(res$harvested_area_ha),
    sum(fix$production$harvested_area_ha)
  )
  testthat::expect_false(".source_row" %in% names(res))

  # Inclusive lower bound (1867) resolves; year below lower bound (1866) aborts.
  p_low_ok <- dplyr::mutate(fix$production[1L, ], year = 1867L)
  testthat::expect_identical(
    whep:::.polity_source_targets(p_low_ok, fix$mapping)$polity_code,
    "USA-1867-1959"
  )
  p_low_bad <- dplyr::mutate(fix$production[1L, ], year = 1866L)
  testthat::expect_error(
    whep:::.polity_source_targets(p_low_bad, fix$mapping),
    class = "whep_source_territory"
  )

  # Partially overlapping intervals matching a single year abort.
  m_overlap <- tibble::tribble(
    ~source,   ~source_area_code, ~start_year, ~end_year, ~polity_code,
    "archive", "usa_src",         1867L,       1960L,     "USA-1867-1959",
    "archive", "usa_src",         1955L,       2025L,     "USA-1959-2025"
  )
  testthat::expect_error(
    whep:::.polity_source_targets(fix$production[1L, ], m_overlap),
    class = "whep_source_territory"
  )

  # Two source_area_codes mapping to one polity in one year succeed for
  # distinct crops, and abort only when (year, polity_code, item_prod_code) collides.
  p_split <- tibble::tribble(
    ~source,   ~source_area_code, ~year, ~item_prod_code, ~harvested_area_ha, ~territorial_basis,
    "archive", "north",           1950L, 15L,             30,                 "source_reported",
    "archive", "south",           1950L, 56L,             45,                 "source_reported"
  )
  m_split <- tibble::tribble(
    ~source,   ~source_area_code, ~start_year, ~end_year, ~polity_code,
    "archive", "north",           1867L,       1959L,     "USA-1867-1959",
    "archive", "south",           1867L,       1959L,     "USA-1867-1959"
  )
  res_split <- whep:::.polity_source_targets(p_split, m_split)
  testthat::expect_identical(
    res_split$polity_code,
    c("USA-1867-1959", "USA-1867-1959")
  )

  # .attach_polity_crop_type validation guards
  for (col in c("item_prod_code", "luh2_type")) {
    testthat::expect_error(
      whep:::.attach_polity_crop_type(
        res,
        dplyr::select(fix$type_mapping, -dplyr::all_of(col))
      ),
      regexp = col
    )
  }
  bad_tm <- list(
    tibble::tribble(
      ~item_prod_code, ~luh2_type,
      15L,             "c3ann",
      NA_integer_,     "c4ann"
    ),
    tibble::tribble(
      ~item_prod_code, ~luh2_type,
      15L,             "c3ann",
      15L,             "c4ann",
      56L,             "c3ann"
    ),
    tibble::tribble(~item_prod_code, ~luh2_type, 15L, "c3ann"),
    tibble::tribble(
      ~item_prod_code, ~luh2_type,
      15L,             "   ",
      56L,             "c3ann"
    )
  )
  for (tm in bad_tm) {
    testthat::expect_error(
      whep:::.attach_polity_crop_type(res, tm),
      class = "whep_source_territory"
    )
  }

  typed <- whep:::.attach_polity_crop_type(res, fix$type_mapping)

  # .allocate_polity_irrigation: missing totals abort, zero-total group avoids
  # 0/0 NaN, and over-supplied LUH2 irrigation caps cleanly at harvested_area_ha.
  tot_miss <- tibble::tribble(
    ~year, ~polity_code,    ~luh2_type, ~crop_ha, ~irrig_ha,
    1958L, "USA-1867-1959", "c3ann",    100,      10
  )
  testthat::expect_error(
    whep:::.allocate_polity_irrigation(typed, tot_miss),
    class = "whep_source_territory"
  )

  typed_edge <- dplyr::mutate(typed, harvested_area_ha = c(0, 30, 20))
  tot_over <- tibble::tribble(
    ~year, ~polity_code,    ~luh2_type, ~crop_ha, ~irrig_ha,
    1958L, "USA-1867-1959", "c3ann",    100,      25,
    1959L, "USA-1959-2025", "c3ann",    200,      120
  )
  alloc <- whep:::.allocate_polity_irrigation(typed_edge, tot_over)
  testthat::expect_identical(alloc$irrigated_area_ha, c(0, 30, 20))
  testthat::expect_true(all(is.finite(alloc$irrigated_area_ha)))
  testthat::expect_true(all(
    alloc$irrigated_area_ha <= alloc$harvested_area_ha
  ))
  testthat::expect_false(any(
    c(".crop_total", "crop_ha", "irrig_ha") %in% names(alloc)
  ))

  # Empty 0-row production flows cleanly through the full source-target chain.
  p0 <- fix$production[0L, ]
  alloc0 <- whep:::.polity_source_targets(p0, fix$mapping) |>
    whep:::.attach_polity_crop_type(fix$type_mapping) |>
    whep:::.allocate_polity_irrigation(tot_over)
  testthat::expect_identical(nrow(alloc0), 0L)
  testthat::expect_true(all(
    c("polity_code", "luh2_type", "irrigated_area_ha", "method_irrigation") %in%
      names(alloc0)
  ))

  testthat::skip_if_not_installed("pointblank")
  alloc |>
    pointblank::expect_col_exists(c(
      "polity_code",
      "luh2_type",
      "harvested_area_ha",
      "irrigated_area_ha",
      "method_irrigation"
    )) |>
    pointblank::expect_col_vals_not_null(c(
      "polity_code",
      "luh2_type",
      "irrigated_area_ha"
    )) |>
    pointblank::expect_col_vals_gte(
      c("harvested_area_ha", "irrigated_area_ha"),
      0
    ) |>
    pointblank::expect_col_vals_equal("method_irrigation", "luh2_proportional")
})

testthat::test_that("prepare_polity_crop_inputs checks missing fields, FAOSTAT contracts, empty filters, and pointblank schemas", {
  base <- .inv_prep_data()

  # Missing every required top-level field aborts; omitting mirca is fine for luh2.
  req_luh2 <- c(
    "production",
    "mapping",
    "support",
    "luh2",
    "type_mapping",
    "crop_patterns",
    "input_revisions"
  )
  for (fld in req_luh2) {
    d_miss <- base
    d_miss[[fld]] <- NULL
    testthat::expect_error(
      whep::prepare_polity_crop_inputs(d_miss, method = "luh2"),
      class = "whep_polity_preparation"
    )
  }
  d_no_mirca <- base
  d_no_mirca$mirca <- NULL
  d_no_mirca$input_revisions$mirca <- NULL
  out_luh2 <- whep::prepare_polity_crop_inputs(d_no_mirca, method = "luh2")
  out_mirca <- whep::prepare_polity_crop_inputs(base, method = "mirca")

  d_no_mrev <- base
  d_no_mrev$input_revisions$mirca <- NULL
  testthat::expect_error(
    whep::prepare_polity_crop_inputs(d_no_mrev, method = "mirca"),
    class = "whep_polity_preparation"
  )

  # source_format = "faostat": missing mapping / type_mapping columns, inclusive
  # endpoints, unmapped territory abort, and empty-after-filter abort.
  fao <- base
  fao$production <- tibble::tribble(
    ~`Area Code`, ~Year, ~`Item Code`, ~Element,         ~Unit, ~Value, ~Flag,
    231L,         1950L, 15L,          "Area harvested", "ha",  30,     "A",
    231L,         1950L, 56L,          "Area harvested", "ha",  70,     "A"
  )
  fao$mapping <- tibble::tribble(
    ~area_code, ~year_start, ~year_end, ~polity_code,
    231L,       1950L,       1950L,     "USA-1867-1959"
  )
  out_fao <- whep::prepare_polity_crop_inputs(
    fao,
    method = "luh2",
    source_format = "faostat"
  )
  testthat::expect_equal(
    out_fao$country_areas$irrigated_area_ha,
    out_luh2$country_areas$irrigated_area_ha
  )

  for (col in c("area_code", "year_start", "year_end", "polity_code")) {
    f_bad <- fao
    f_bad$mapping <- dplyr::select(fao$mapping, -dplyr::all_of(col))
    testthat::expect_error(
      whep::prepare_polity_crop_inputs(
        f_bad,
        method = "luh2",
        source_format = "faostat"
      ),
      regexp = col
    )
  }
  for (col in c("item_prod_code", "luh2_type")) {
    f_bad <- fao
    f_bad$type_mapping <- dplyr::select(fao$type_mapping, -dplyr::all_of(col))
    testthat::expect_error(
      whep::prepare_polity_crop_inputs(
        f_bad,
        method = "luh2",
        source_format = "faostat"
      ),
      regexp = col
    )
  }

  # Unmapped Area Code in FAOSTAT aborts loudly (never silently dropped).
  f_unmap <- fao
  f_unmap$production <- dplyr::bind_rows(
    fao$production,
    tibble::tribble(
      ~`Area Code`, ~Year, ~`Item Code`, ~Element,         ~Unit, ~Value, ~Flag,
      999L,         1950L, 15L,          "Area harvested", "ha",  10,     "A"
    )
  )
  testthat::expect_error(
    whep::prepare_polity_crop_inputs(
      f_unmap,
      method = "luh2",
      source_format = "faostat"
    ),
    class = "whep_source_territory"
  )

  # FAOSTAT production with zero Area harvested rows aborts cleanly.
  f_empty <- fao
  f_empty$production <- dplyr::mutate(fao$production, Element = "Production")
  testthat::expect_error(
    whep::prepare_polity_crop_inputs(
      f_empty,
      method = "luh2",
      source_format = "faostat"
    ),
    class = "whep_polity_input_support"
  )

  # .allocate_polity_mirca boundary: all-zero harvested area with positive
  # LUH2 irrigation aborts; with zero LUH2 irrigation returns exact 0s.
  t_zero <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~harvested_area_ha,
    1950L, "USA-1867-1959", 15L,             0,
    1950L, "USA-1867-1959", 56L,             0
  )
  m_ok <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~irrig_frac,
    1950L, "USA-1867-1959", 15L,             0.4,
    1950L, "USA-1867-1959", 56L,             0.2
  )
  testthat::expect_error(
    whep:::.allocate_polity_mirca(
      t_zero,
      tibble::tibble(
        year = 1950L,
        polity_code = "USA-1867-1959",
        total_irrig_ha = 10
      ),
      m_ok
    ),
    class = "whep_polity_preparation"
  )
  alloc_z <- whep:::.allocate_polity_mirca(
    t_zero,
    tibble::tibble(
      year = 1950L,
      polity_code = "USA-1867-1959",
      total_irrig_ha = 0
    ),
    m_ok
  )
  testthat::expect_identical(alloc_z$irrigated_area_ha, c(0, 0))

  # Positive harvested area with NA irrig_frac aborts.
  testthat::expect_error(
    whep:::.allocate_polity_mirca(
      dplyr::mutate(t_zero[1L, ], harvested_area_ha = 20),
      tibble::tibble(
        year = 1950L,
        polity_code = "USA-1867-1959",
        total_irrig_ha = 5
      ),
      dplyr::mutate(m_ok[1L, ], irrig_frac = NA_real_)
    ),
    class = "whep_polity_preparation"
  )

  # Interval pattern coverage: non-overlapping grid & pattern cells abort.
  grid_disjoint <- tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~start_year, ~end_year, ~cell_area_frac,
    5.25, 5.25, "USA-1867-1959", 1867L,       1959L,     1
  )
  testthat::expect_error(
    whep:::.check_polity_pattern_coverage(
      dplyr::mutate(t_zero[1L, ], harvested_area_ha = 10),
      grid_disjoint,
      base$crop_patterns
    ),
    class = "whep_polity_preparation"
  )

  testthat::skip_if_not_installed("pointblank")
  for (out in list(out_luh2, out_mirca, out_fao)) {
    out$country_areas |>
      pointblank::expect_col_exists(c(
        "year",
        "polity_code",
        "item_prod_code",
        "harvested_area_ha",
        "irrigated_area_ha",
        "method_irrigation"
      )) |>
      pointblank::expect_col_vals_not_null(c(
        "year",
        "polity_code",
        "harvested_area_ha",
        "irrigated_area_ha"
      )) |>
      pointblank::expect_col_vals_gte(
        c("harvested_area_ha", "irrigated_area_ha"),
        0
      ) |>
      pointblank::expect_col_vals_in_set(
        "method_irrigation",
        c("luh2_proportional", "mirca_scaled_luh2")
      )
    out$country_grid |>
      pointblank::expect_col_vals_not_null("polity_code") |>
      pointblank::expect_col_vals_gte("cell_area_frac", 0) |>
      pointblank::expect_col_vals_lte("cell_area_frac", 1)
    out$gridded_cropland |>
      pointblank::expect_col_vals_gte(c("cropland_ha", "irrigated_ha"), 0)
    out$type_cropland |>
      pointblank::expect_col_vals_gte(c("type_ha", "type_irrig_ha"), 0)
  }
})

# Section 3: Nitrogen loss conservation, boundary, NA, and arg_match guards --

testthat::test_that("nitrogen loss cascade satisfies pointblank non-negativity and partition <= N-input invariants", {
  base <- .inv_n_cascade_fixture() |>
    whep::calculate_nh3(method = "ipcc")

  # Direct N2O across all 4 methods & regimes: non-negative and nh3 + n2o <= n_input_t.
  n2o_specs <- list(
    list(
      method = "ipcc2019",
      rice_ef_regime = "all_flooded",
      aguilera_excreta = "species_blend"
    ),
    list(
      method = "ipcc2019",
      rice_ef_regime = "irrigated_flooded",
      aguilera_excreta = "species_blend"
    ),
    list(
      method = "ipcc2019_atl_med",
      rice_ef_regime = "all_flooded",
      aguilera_excreta = "species_blend"
    ),
    list(
      method = "aguilera",
      rice_ef_regime = "all_flooded",
      aguilera_excreta = "species_blend"
    ),
    list(
      method = "aguilera",
      rice_ef_regime = "all_flooded",
      aguilera_excreta = "excreta_other"
    ),
    list(
      method = "ipcc2006",
      rice_ef_regime = "all_flooded",
      aguilera_excreta = "species_blend"
    ),
    list(
      method = "ipcc2006",
      rice_ef_regime = "irrigated_flooded",
      aguilera_excreta = "species_blend"
    )
  )
  for (sp in n2o_specs) {
    res <- whep::calculate_soil_n2o(
      base,
      method = sp$method,
      rice_ef_regime = sp$rice_ef_regime,
      aguilera_excreta = sp$aguilera_excreta
    )
    testthat::expect_true(all(is.finite(res$n2o_direct_n_t)))
    testthat::expect_true(all(res$n2o_direct_n_t >= 0))
    testthat::expect_true(all(
      res$nh3_n_t + res$n2o_direct_n_t <= res$n_input_t
    ))
  }

  # Full single-year cascade with zero legacy pool across all leaching methods.
  casc <- base |>
    whep::calculate_soil_n2o(
      method = "ipcc2019",
      rice_ef_regime = "irrigated_flooded"
    ) |>
    whep::calculate_indirect_n2o_nh3(method = "ipcc2019") |>
    dplyr::mutate(
      n_input_for_n2o_t = .data$n_input_t,
      n_input_std_t = .data$n_input_t,
      n_surplus_t = .data$n_input_t -
        .data$nh3_n_t -
        .data$n2o_direct_n_t -
        .data$crop_uptake_t
    )
  testthat::expect_true(all(casc$n_surplus_t > 0))
  testthat::expect_true(all(
    casc$n2o_indirect_nh3_n_t >= 0 & casc$n2o_indirect_nh3_n_t <= casc$nh3_n_t
  ))

  # Also verify indirect N2O under ipcc2019_atl_med stays bounded by nh3_n_t.
  ind_atl <- whep::calculate_indirect_n2o_nh3(base, method = "ipcc2019_atl_med")
  testthat::expect_true(all(
    ind_atl$n2o_indirect_nh3_n_t >= 0 &
      ind_atl$n2o_indirect_nh3_n_t <= ind_atl$nh3_n_t
  ))

  # Meisinger (all 4 transports, initial_pool = "zero") & FracLEACH methods:
  # partition sum == n_surplus_t and total losses + retained <= n_input_t.
  meis_swat <- whep::calculate_n_leaching(
    casc,
    drainage_mm = c(300, 150, 0, 80, 400),
    method = "meisinger_drainage",
    transport = "swat_mixing",
    initial_pool = "zero"
  )
  for (tr in c("swat_mixing", "swat_uniform", "burns", "unlimited")) {
    out_m <- whep::calculate_n_leaching(
      casc,
      drainage_mm = c(300, 150, 0, 80, 400),
      method = "meisinger_drainage",
      transport = tr,
      initial_pool = "zero"
    )
    surplus_part <- out_m$no3_n_t +
      out_m$denitrification_n_t +
      out_m$retained_profile_n_t
    total_loss <- out_m$nh3_n_t + out_m$n2o_direct_n_t + surplus_part
    testthat::expect_equal(surplus_part, out_m$n_surplus_t, tolerance = 1e-12)
    testthat::expect_true(all(total_loss <= out_m$n_input_t + 1e-12))
    testthat::expect_true(all(out_m$n2o_indirect_no3_n_t <= out_m$no3_n_t))
  }

  out_fl <- whep::calculate_n_leaching(casc, method = "ipcc_fracleach")
  out_fs <- whep::calculate_n_leaching(casc, method = "fracleach_surplus")
  out_gnm <- whep::calculate_n_leaching(casc, method = "image_gnm")

  for (tbl in list(out_fl, out_fs)) {
    part <- tbl$no3_n_t + tbl$denitrification_n_t + tbl$retained_profile_n_t
    testthat::expect_equal(part, tbl$n_surplus_t, tolerance = 1e-12)
    testthat::expect_true(all(
      tbl$nh3_n_t + tbl$n2o_direct_n_t + part <= tbl$n_input_t + 1e-12
    ))
    testthat::expect_true(all(tbl$n2o_indirect_no3_n_t <= tbl$no3_n_t))
  }

  # IMAGE-GNM: surface_runoff + no3 + denit + retained == n_surplus_t <= n_input_t.
  gnm_part <- out_gnm$surface_runoff_n_t +
    out_gnm$no3_n_t +
    out_gnm$denitrification_n_t +
    out_gnm$retained_profile_n_t
  testthat::expect_equal(gnm_part, out_gnm$n_surplus_t, tolerance = 1e-12)
  testthat::expect_true(all(
    out_gnm$nh3_n_t + out_gnm$n2o_direct_n_t + gnm_part <=
      out_gnm$n_input_t + 1e-12
  ))
  testthat::expect_true(all(out_gnm$n2o_indirect_no3_n_t <= out_gnm$no3_n_t))

  testthat::skip_if_not_installed("pointblank")
  meis_swat |>
    pointblank::expect_col_vals_not_null(c(
      "nh3_n_t",
      "n2o_direct_n_t",
      "n2o_indirect_nh3_n_t",
      "no3_n_t",
      "denitrification_n_t",
      "retained_profile_n_t",
      "n2o_indirect_no3_n_t"
    )) |>
    pointblank::expect_col_vals_gte(
      c(
        "nh3_n_t",
        "n2o_direct_n_t",
        "n2o_indirect_nh3_n_t",
        "no3_n_t",
        "denitrification_n_t",
        "retained_profile_n_t",
        "n2o_indirect_no3_n_t"
      ),
      0
    ) |>
    pointblank::expect_col_vals_in_set(
      "method_soil_n2o",
      c(
        "ipcc2019_wet_dry",
        "ipcc2019_ef1fr",
        "ipcc2019_ef1_rainfed_rice",
        "ipcc2019_ef3prp_blend"
      )
    )

  out_fl |>
    pointblank::expect_col_vals_gte(
      c(
        "no3_n_t",
        "denitrification_n_t",
        "retained_profile_n_t",
        "n2o_indirect_no3_n_t"
      ),
      0
    ) |>
    pointblank::expect_col_vals_in_set(
      "method_leaching",
      c(
        "ipcc_fracleach_wet",
        "ipcc_fracleach_dry_irrigated",
        "ipcc_fracleach_dry_rainfed_retained",
        "ipcc_fracleach_wet_capped_surplus",
        "ipcc_fracleach_dry_irrigated_capped_surplus"
      )
    )

  out_gnm |>
    pointblank::expect_col_vals_gte(
      c(
        "surface_runoff_n_t",
        "erosion_n_t",
        "no3_n_t",
        "denitrification_n_t",
        "retained_profile_n_t",
        "n2o_indirect_no3_n_t"
      ),
      0
    )
})

testthat::test_that("nitrogen loss boundary inputs: zero N, urban without species, zero-surplus decay, and water floor", {
  # Zero N input across all 9 MANNER fertiliser keys produces exact 0 NH3.
  z_synth <- tibble::tribble(
    ~n_input_t, ~fert_type,  ~manner_fertiliser, ~soil_ph, ~rate_kg_ha,
    ~rainfall_mm, ~irrigated, ~temp_c, ~temp_c_annual_mean,
    0,          "Synthetic", "Urea",             6.5,      50,
    10,           FALSE,      15,      14,
    0,          "Synthetic", "AN",               6.5,      50,
    10,           FALSE,      15,      14,
    0,          "Synthetic", "CAN",              7.5,      50,
    10,           FALSE,      15,      14,
    0,          "Synthetic", "AS",               7.5,      50,
    10,           FALSE,      15,      14
  )
  testthat::expect_identical(
    whep::calculate_nh3(z_synth, method = "manner")$nh3_n_t,
    rep(0, 4L)
  )

  # Urban organic path does not require a species column in manner or manner_default.
  urb <- tibble::tribble(
    ~n_input_t, ~fert_type, ~manner_fertiliser, ~rainfall_mm, ~irrigated,
    ~windspeed_ms, ~technique,  ~system,  ~temp_c, ~incorporation_delay_h,
    0,          "Human",    "urban",            15,           FALSE,
    3,             "Broadcast", "Arable", 15,      Inf,
    25,         "Human",    "urban",            15,           FALSE,
    3,             "Broadcast", "Arable", 15,      Inf
  )
  out_um <- whep::calculate_nh3(urb, method = "manner")
  out_ud <- whep::calculate_nh3(
    dplyr::select(urb, -"technique", -"incorporation_delay_h"),
    method = "manner_default"
  )
  testthat::expect_identical(out_um$nh3_n_t[[1L]], 0)
  testthat::expect_identical(out_ud$nh3_n_t[[1L]], 0)
  testthat::expect_true(out_um$nh3_n_t[[2L]] > 0 && out_um$nh3_n_t[[2L]] < 25)
  testthat::expect_true(out_ud$nh3_n_t[[2L]] > 0 && out_ud$nh3_n_t[[2L]] < 25)

  # Zero excreta N with NA excreta_cpp_share emits exact 0 under aguilera.
  z_ex <- tibble::tribble(
    ~n_input_t, ~fert_type, ~climate, ~irrig_type, ~excreta_cpp_share,
    0,          "Excreta",  "MED",    "Drip",      NA_real_,
    0,          "Excreta",  "ATL",    "Tier_1",    NA_real_
  )
  testthat::expect_identical(
    whep::calculate_soil_n2o(z_ex, method = "aguilera")$n2o_direct_n_t,
    c(0, 0)
  )

  # Zero n_surplus_t across all (moisture_regime, water_regime) combinations
  # yields exact 0 leaching/denitrification/retained even when n_input_for_n2o_t > 0.
  z_fl <- tibble::tribble(
    ~n_surplus_t, ~n_input_for_n2o_t, ~moisture_regime, ~water_regime,
    0,            50,                 "wet",            "rainfed",
    0,            50,                 "wet",            "irrigated",
    0,            50,                 "dry",            "irrigated",
    0,            50,                 "dry",            "rainfed"
  )
  for (m in c("ipcc_fracleach", "fracleach_surplus")) {
    o <- whep::calculate_n_leaching(z_fl, method = m)
    testthat::expect_identical(o$no3_n_t, rep(0, 4L))
    testthat::expect_identical(o$denitrification_n_t, rep(0, 4L))
    testthat::expect_identical(o$retained_profile_n_t, rep(0, 4L))
    testthat::expect_identical(o$n2o_indirect_no3_n_t, rep(0, 4L))
  }

  # Zero-surplus multi-year pool decay conserves initial_retained_pool exactly.
  x_decay <- .inv_leach_base(
    4L,
    cell = "c1",
    year = 1950L:1953L,
    n_surplus_t = 0
  )
  init_p <- tibble::tibble(cell = "c1", retained_profile_n_t = 40)
  for (tr in c("swat_mixing", "swat_uniform", "burns", "unlimited")) {
    dec <- whep::calculate_n_leaching(
      x_decay,
      drainage_mm = 250,
      transport = tr,
      carry_over_by = "cell",
      initial_retained_pool = init_p
    )
    testthat::expect_true(all(diff(dec$retained_profile_n_t) <= 1e-12))
    testthat::expect_true(all(dec$no3_n_t >= 0 & dec$denitrification_n_t >= 0))
    testthat::expect_equal(
      sum(dec$no3_n_t + dec$denitrification_n_t) +
        dec$retained_profile_n_t[[4L]],
      40,
      tolerance = 1e-12
    )
  }

  # Exact water_flux_floor_mm = -0.1 boundary aborts; -0.099 passes.
  x1 <- .inv_leach_base(1L)
  testthat::expect_error(
    whep::calculate_n_leaching(x1, drainage_mm = -0.1),
    class = "whep_leaching_driver_value"
  )
  testthat::expect_identical(
    whep::calculate_n_leaching(x1, drainage_mm = -0.099),
    whep::calculate_n_leaching(x1, drainage_mm = 0)
  )

  g1 <- .inv_gnm_base(1L)
  testthat::expect_error(
    whep::calculate_n_leaching(
      dplyr::mutate(g1, runoff_mm = -0.1),
      method = "image_gnm"
    ),
    class = "whep_leaching_driver_value"
  )
  testthat::expect_no_error(
    whep::calculate_n_leaching(
      dplyr::mutate(g1, runoff_mm = -0.099),
      method = "image_gnm"
    )
  )
})

testthat::test_that("nitrogen loss NA handling, driver checks, and rlang::arg_match() contract aborts", {
  # NA propagation on n_input_t without corrupting finite sibling rows.
  na_nh3 <- tibble::tribble(
    ~n_input_t, ~fert_type,  ~manner_fertiliser, ~soil_ph, ~rate_kg_ha,
    ~rainfall_mm, ~irrigated, ~temp_c, ~temp_c_annual_mean, ~windspeed_ms,
    ~technique,  ~system,  ~incorporation_delay_h, ~species,
    20,         "Synthetic", "Urea",             6.5,      50,
    10,           FALSE,      15,      14,                  NA_real_,
    NA_character_, NA_character_, NA_real_,        NA_character_,
    NA_real_,   "Synthetic", "Urea",             6.5,      50,
    10,           FALSE,      15,      14,                  NA_real_,
    NA_character_, NA_character_, NA_real_,        NA_character_,
    20,         "Liquid",    "cattle_slurry",    NA_real_, NA_real_,
    20,           FALSE,      15,      14,                  3,
    "Broadcast", "Arable", Inf,                    "Cattle",
    NA_real_,   "Liquid",    "cattle_slurry",    NA_real_, NA_real_,
    20,           FALSE,      15,      14,                  3,
    "Broadcast", "Arable", Inf,                    "Cattle"
  )
  o_ipcc <- whep::calculate_nh3(na_nh3, method = "ipcc")
  testthat::expect_identical(is.na(o_ipcc$nh3_n_t), c(FALSE, TRUE, FALSE, TRUE))
  testthat::expect_equal(o_ipcc$nh3_n_t[c(1L, 3L)], c(2.2, 4.2))

  o_man <- whep::calculate_nh3(na_nh3, method = "manner")
  testthat::expect_identical(is.na(o_man$nh3_n_t), c(FALSE, TRUE, FALSE, TRUE))
  o_mdef <- whep::calculate_nh3(na_nh3[3:4, ], method = "manner_default")
  testthat::expect_identical(is.na(o_mdef$nh3_n_t), c(FALSE, TRUE))

  na_n2o <- tibble::tribble(
    ~n_input_t, ~nh3_n_t, ~fert_type,  ~item_cbs_code, ~moisture_regime,
    ~climate, ~irrig_type, ~method_excreta_species,
    20,         4,        "Synthetic", 2511L,          "wet",
    "ATL",    "Tier_1",    NA_character_,
    NA_real_,   NA_real_, "Solid",     2511L,          "dry",
    "MED",    "Drip",      NA_character_
  )
  for (m in c("ipcc2019", "ipcc2019_atl_med", "aguilera", "ipcc2006")) {
    o <- whep::calculate_soil_n2o(na_n2o, method = m)
    testthat::expect_identical(is.na(o$n2o_direct_n_t), c(FALSE, TRUE))
    testthat::expect_gt(o$n2o_direct_n_t[[1L]], 0)
  }
  for (m in c("ipcc2019", "ipcc2019_atl_med")) {
    o <- whep::calculate_indirect_n2o_nh3(na_n2o, method = m)
    testthat::expect_identical(is.na(o$n2o_indirect_nh3_n_t), c(FALSE, TRUE))
    testthat::expect_gt(o$n2o_indirect_nh3_n_t[[1L]], 0)
  }

  # NA n_surplus_t propagates in FracLEACH & Meisinger; aborts in image_gnm.
  na_fl <- tibble::tribble(
    ~n_surplus_t, ~n_input_for_n2o_t, ~moisture_regime,
    50,           100,                "wet",
    NA_real_,     100,                "wet"
  )
  for (m in c("ipcc_fracleach", "fracleach_surplus")) {
    o <- whep::calculate_n_leaching(na_fl, method = m)
    testthat::expect_identical(is.na(o$no3_n_t), c(FALSE, TRUE))
    testthat::expect_identical(is.na(o$denitrification_n_t), c(FALSE, TRUE))
    testthat::expect_identical(is.na(o$n2o_indirect_no3_n_t), c(FALSE, TRUE))
  }
  o_ms_na <- whep::calculate_n_leaching(
    .inv_leach_base(2L, n_surplus_t = c(50, NA_real_)),
    drainage_mm = 600
  )
  testthat::expect_identical(is.na(o_ms_na$no3_n_t), c(FALSE, TRUE))
  testthat::expect_identical(
    is.na(o_ms_na$retained_profile_n_t),
    c(FALSE, TRUE)
  )
  testthat::expect_error(
    whep::calculate_n_leaching(
      .inv_gnm_base(1L, n_surplus_t = NA_real_),
      method = "image_gnm"
    ),
    class = "whep_missing_leaching_driver"
  )

  # .nh3_check_drivers_supplied() entry-time guards
  testthat::expect_null(
    whep:::.nh3_check_drivers_supplied("ipcc", NULL)
  )
  for (m in c("manner", "manner_default")) {
    testthat::expect_error(
      whep:::.nh3_check_drivers_supplied(m, NULL),
      class = "whep_error_nh3_drivers_absent"
    )
  }
  drv_rec <- tibble::tribble(
    ~fert_type,  ~manner_fertiliser, ~rainfall_mm, ~irrigated, ~system,
    ~temp_c, ~species,
    "Recycling", NA_character_,      NA_real_,     NA,         NA_character_,
    NA_real_, NA_character_,
    "SOM",       NA_character_,      NA_real_,     NA,         NA_character_,
    NA_real_, NA_character_,
    "Liquid",    "cattle_slurry",    20,           FALSE,      "Arable",
    15,       "Cattle"
  )
  testthat::expect_no_error(
    whep:::.nh3_check_drivers_supplied(
      "manner_default",
      drv_rec,
      wind_source = "lpjml"
    )
  )

  # MANNER unknown fertiliser, synthetic in manner_default, bad system, bad technique.
  org_row <- na_nh3[3L, ]
  testthat::expect_error(
    whep::calculate_nh3(
      dplyr::mutate(org_row, manner_fertiliser = "Compost"),
      method = "manner"
    ),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::calculate_nh3(
      dplyr::mutate(org_row, manner_fertiliser = "Urea"),
      method = "manner_default"
    ),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::calculate_nh3(
      dplyr::mutate(org_row, system = "Forest"),
      method = "manner"
    ),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::calculate_nh3(
      dplyr::mutate(org_row, technique = "UnknownTech"),
      method = "manner"
    ),
    class = "rlang_error"
  )

  # Additional soil N2O, indirect N2O, and leaching guards
  testthat::expect_error(
    whep::calculate_soil_n2o(
      dplyr::mutate(na_n2o[1L, ], fert_type = "Deposition"),
      method = "ipcc2019"
    ),
    class = "whep_soil_n2o_fert_type"
  )
  testthat::expect_error(
    whep::calculate_soil_n2o(
      dplyr::mutate(na_n2o[1L, ], fert_type = NA_character_),
      method = "ipcc2019"
    ),
    class = "whep_soil_n2o_fert_type"
  )
  bad_neg_sh <- tibble::tribble(
    ~n_input_t, ~fert_type, ~item_cbs_code, ~moisture_regime, ~climate,
    ~irrig_type, ~excreta_cpp_share,
    10,         "Excreta",  3000L,          "wet",            "MED",
    "Drip",      -0.05
  )
  for (m in c("ipcc2019", "aguilera")) {
    testthat::expect_error(
      whep::calculate_soil_n2o(bad_neg_sh, method = m),
      class = "whep_excreta_share_invalid"
    )
  }
  testthat::expect_error(
    whep::calculate_indirect_n2o_nh3(
      tibble::tibble(nh3_n_t = 5, climate = "MED"),
      method = "ipcc2019_atl_med"
    ),
    regexp = "Mediterranean rows require"
  )
  testthat::expect_error(
    whep::calculate_indirect_n2o_nh3(
      tibble::tibble(nh3_n_t = 5, moisture_regime = "humid"),
      method = "ipcc2019"
    ),
    class = "whep_moisture_regime_value"
  )
  testthat::expect_error(
    whep::calculate_n_leaching(
      .inv_leach_base(2L, cell = "a", year = c(1950L, NA_integer_)),
      drainage_mm = 600,
      carry_over_by = "cell"
    ),
    class = "whep_leaching_carry_key"
  )
  testthat::expect_error(
    whep::calculate_n_leaching(
      .inv_leach_base(3L),
      drainage_mm = c(100, 200)
    ),
    class = "vctrs_error_incompatible_size"
  )

  # rlang::arg_match() rejects wrong types, NA, and empty character vectors.
  x_min <- tibble::tibble(n_input_t = 10, fert_type = "Synthetic", nh3_n_t = 1)
  for (bad in list("unknown", NA_character_, character(0L), 1L)) {
    testthat::expect_error(
      whep::calculate_nh3(x_min, method = bad),
      class = "rlang_error"
    )
    testthat::expect_error(
      whep::calculate_nh3(x_min, wind_source = bad),
      class = "rlang_error"
    )
    testthat::expect_error(
      whep::calculate_soil_n2o(x_min, method = bad),
      class = "rlang_error"
    )
    testthat::expect_error(
      whep::calculate_soil_n2o(x_min, rice_ef_regime = bad),
      class = "rlang_error"
    )
    testthat::expect_error(
      whep::calculate_soil_n2o(x_min, aguilera_excreta = bad),
      class = "rlang_error"
    )
    testthat::expect_error(
      whep::calculate_n_leaching(x_min, method = bad),
      class = "rlang_error"
    )
    testthat::expect_error(
      whep::calculate_n_leaching(x_min, transport = bad),
      class = "rlang_error"
    )
    testthat::expect_error(
      whep::calculate_n_leaching(x_min, none_class = bad),
      class = "rlang_error"
    )
    testthat::expect_error(
      whep::calculate_n_leaching(x_min, initial_pool = bad),
      class = "rlang_error"
    )
    testthat::expect_error(
      whep::calculate_indirect_n2o_nh3(x_min, method = bad),
      class = "rlang_error"
    )
  }
})
