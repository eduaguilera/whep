testthat::test_that("additive and multiplicative conservation hold to float64 precision", {
  herd <- tibble::tribble(
    ~polity_code,    ~year, ~species,            ~heads, ~milk_yield_kg_day, ~diet_quality,
    "DEU-1990-2025", 2020L, "Cattle, dairy",     4.0e6,  22.0,               "Medium",
    "DEU-1990-2025", 2020L, "Cattle, non-dairy", 7.0e6,  NA_real_,           "Medium",
    "IND-1949-2025", 2020L, "Buffalo",           1.0e7,  5.0,                "Medium",
    "KEN-1963-2025", 2020L, "Cattle, dairy",     5.0e6,  3.5,                "Medium",
    "KEN-1963-2025", 2020L, "Cattle, non-dairy", 1.2e7,  NA_real_,           "Medium"
  )

  diag <- whep::diagnose_enteric_ch4_tier_gap(
    herd,
    tier1_source = "as_shipped",
    tier2_config = list(
      method_cohorts = "uniform",
      adult_weight_gain = "species_default"
    ),
    unit = "kt"
  )

  for (nm in c("by_polity_species", "by_species", "by_region", "summary")) {
    tbl <- diag[[nm]]
    delta_sum <- tbl$delta_comparator_edition +
      tbl$delta_head_count +
      tbl$delta_cohort_split +
      tbl$delta_adult_weight_gain +
      tbl$delta_ge_ym_residual
    testthat::expect_equal(delta_sum, tbl$total_gap, tolerance = 1e-12)
    testthat::expect_lt(max(abs(tbl$conservation_err)), 1e-11)

    ratio_prod <- tbl$ratio_comparator_edition *
      tbl$ratio_head_count *
      tbl$ratio_cohort_split *
      tbl$ratio_adult_weight_gain *
      tbl$ratio_ge_ym_residual
    testthat::expect_equal(ratio_prod, tbl$total_ratio, tolerance = 1e-12)
    testthat::expect_lt(max(abs(tbl$ratio_product_err)), 1e-12)
  }

  testthat::expect_lt(diag$summary$max_row_conservation_err, 1e-11)
  testthat::expect_equal(diag$summary$n_rows, 5L)
  testthat::expect_equal(diag$summary$n_polities, 3L)
  testthat::expect_equal(diag$summary$n_species, 3L)
  testthat::expect_equal(diag$summary$n_na_rows, 0L)
})

testthat::test_that("dairy and non-dairy cattle show opposing signs under legacy #1127 config", {
  # Reproduces #1127 Sep 2026 gridded behavior: uniform dairy cohorts and zero
  # milk on dairy vs species-default adult weight gain on non-dairy cattle.
  herd_nomilk <- tibble::tribble(
    ~polity_code,    ~year, ~species,            ~heads, ~milk_yield_kg_day, ~diet_quality,
    "USA-1959-2025", 2020L, "Cattle, dairy",     9.4e6,  0,                  "Medium",
    "USA-1959-2025", 2020L, "Cattle, non-dairy", 8.4e7,  NA_real_,           "Medium"
  )

  diag_legacy <- whep::diagnose_enteric_ch4_tier_gap(
    herd_nomilk,
    tier1_source = "as_shipped",
    tier2_config = list(
      method_cohorts = "uniform",
      adult_weight_gain = "species_default",
      include_sensitivity = FALSE
    )
  )

  sp <- diag_legacy$by_species
  dairy <- sp[sp$species == "Cattle, dairy", ]
  nondairy <- sp[sp$species == "Cattle, non-dairy", ]

  # Dairy Tier 2 is below Tier 1 (negative total_gap); non-dairy is above.
  testthat::expect_lt(dairy$total_gap, 0)
  testthat::expect_lt(dairy$total_ratio, 1)
  testthat::expect_gt(nondairy$total_gap, 0)
  testthat::expect_gt(nondairy$total_ratio, 1)
  testthat::expect_gt(nondairy$delta_adult_weight_gain, 0)
  testthat::expect_gt(nondairy$tier2_adult_neg_mj_day, 0)
  testthat::expect_equal(dairy$delta_adult_weight_gain, 0)
  testthat::expect_equal(dairy$tier2_adult_neg_mj_day, 0)
  testthat::expect_null(diag_legacy$sensitivity)

  # With realised milk yield, uniform cohort split pulls dairy down while
  # adult weight gain pushes non-dairy up.
  herd_milk <- herd_nomilk
  herd_milk$milk_yield_kg_day[1L] <- 28
  diag_milk <- whep::diagnose_enteric_ch4_tier_gap(
    herd_milk,
    tier1_source = "as_shipped",
    tier2_config = list(
      method_cohorts = "uniform",
      adult_weight_gain = "species_default"
    )
  )
  sp_m <- diag_milk$by_species
  testthat::expect_lt(
    sp_m$delta_cohort_split[sp_m$species == "Cattle, dairy"],
    0
  )
  testthat::expect_equal(
    sp_m$delta_cohort_split[sp_m$species == "Cattle, non-dairy"],
    0
  )
  testthat::expect_gt(
    sp_m$delta_adult_weight_gain[sp_m$species == "Cattle, non-dairy"],
    0
  )

  # Current main defaults zero out both cohort-split and adult-NEg defects.
  diag_main <- whep::diagnose_enteric_ch4_tier_gap(
    herd_milk,
    tier1_source = "ipcc_2019"
  )
  testthat::expect_equal(diag_main$summary$delta_comparator_edition, 0)
  testthat::expect_equal(diag_main$summary$delta_cohort_split, 0)
  testthat::expect_equal(diag_main$summary$delta_adult_weight_gain, 0)
  testthat::expect_equal(
    diag_main$by_species$tier2_adult_neg_mj_day,
    c(0, 0)
  )
})

testthat::test_that("zero-gap identity holds for Tier 1 fallback and exact external reference", {
  # 1. Uncovered species (Camels, Horses) fall back to IPCC 2019 Tier 1.
  fallback_herd <- tibble::tribble(
    ~polity_code,    ~year, ~species, ~heads,
    "KEN-1963-2025", 2020L, "Camels", 4e6,
    "DEU-1990-2025", 2020L, "Horses", 5e5
  )
  diag_fb <- whep::diagnose_enteric_ch4_tier_gap(
    fallback_herd,
    tier1_source = "ipcc_2019"
  )
  testthat::expect_equal(
    diag_fb$by_polity_species$tier2_method_scope,
    c("tier1_fallback", "tier1_fallback")
  )
  testthat::expect_equal(diag_fb$summary$total_gap, 0)
  testthat::expect_equal(diag_fb$summary$total_ratio, 1)
  testthat::expect_equal(diag_fb$summary$delta_comparator_edition, 0)
  testthat::expect_equal(diag_fb$summary$delta_head_count, 0)
  testthat::expect_equal(diag_fb$summary$delta_cohort_split, 0)
  testthat::expect_equal(diag_fb$summary$delta_adult_weight_gain, 0)
  testthat::expect_equal(diag_fb$summary$delta_ge_ym_residual, 0)
  testthat::expect_equal(diag_fb$summary$conservation_err, 0)

  # 2. External tier1_ref equal to Tier 2 emissions produces exact zero gap.
  cattle <- tibble::tribble(
    ~polity_code,    ~year, ~species,        ~heads, ~milk_yield_kg_day,
    "DEU-1990-2025", 2020L, "Cattle, dairy", 1e6,    20
  )
  base_diag <- whep::diagnose_enteric_ch4_tier_gap(cattle)
  exact_ref <- tibble::tibble(
    polity_code = "DEU-1990-2025",
    year = 2020L,
    species = "Cattle, dairy",
    heads = 1e6,
    enteric_ch4_kt = base_diag$summary$tier2_ch4
  )
  zero_diag <- whep::diagnose_enteric_ch4_tier_gap(
    cattle,
    tier1_ref = exact_ref
  )
  testthat::expect_equal(zero_diag$summary$total_gap, 0, tolerance = 1e-12)
  testthat::expect_equal(zero_diag$summary$total_ratio, 1, tolerance = 1e-12)
  testthat::expect_equal(
    zero_diag$summary$delta_comparator_edition,
    -zero_diag$summary$delta_ge_ym_residual,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    zero_diag$summary$conservation_err,
    0,
    tolerance = 1e-12
  )
})

testthat::test_that("IPCC 2006 vs 2019 Tier 1 comparator shift matches published EF deltas", {
  # Checked against IPCC 2006 Table 10.11 vs IPCC 2019 Table 10.11 (Updated):
  # North America Dairy: 128 -> 138 (+10 kg/head)
  # Africa Dairy: 46 -> 76 (+30 kg/head)
  # Africa Other Cattle: 31 -> 52 (+21 kg/head)
  # Indian Subcontinent Buffalo: 55 -> 85 (+30 kg/head)
  # Note: `as_shipped` holds 2006 factors on all four rows above.
  herd <- tibble::tribble(
    ~polity_code,    ~year, ~species,            ~heads, ~milk_yield_kg_day,
    "USA-1959-2025", 2020L, "Cattle, dairy",     1e6,    25,
    "KEN-1963-2025", 2020L, "Cattle, dairy",     1e6,    3,
    "KEN-1963-2025", 2020L, "Cattle, non-dairy", 1e6,    NA_real_,
    "IND-1949-2025", 2020L, "Buffalo",           1e6,    5
  )

  diag_ship <- whep::diagnose_enteric_ch4_tier_gap(
    herd,
    tier1_source = "as_shipped",
    unit = "kt"
  )
  rows <- diag_ship$by_polity_species
  testthat::expect_equal(
    rows$delta_comparator_edition,
    c(10, 30, 21, 30),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    rows$ef_tier1_ref_kg_head,
    c(128, 46, 31, 55),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    rows$ef_tier1_2019_kg_head,
    c(138, 76, 52, 85),
    tolerance = 1e-12
  )

  # Verified CSV-backed ipcc_2019_refinement matches ipcc_2019 on Tier 1 rows.
  diag_2019 <- whep::diagnose_enteric_ch4_tier_gap(
    herd,
    tier1_source = "ipcc_2019",
    tier2_config = list(include_sensitivity = FALSE)
  )
  diag_ref <- whep::diagnose_enteric_ch4_tier_gap(
    herd,
    tier1_source = "ipcc_2019_refinement",
    tier2_config = list(include_sensitivity = FALSE)
  )
  testthat::expect_equal(
    diag_2019$by_polity_species$tier1_2019_ch4,
    diag_ref$by_polity_species$tier1_2019_ch4,
    tolerance = 1e-12
  )

  # External FAOSTAT IPCC 2006 India cattle (58 / 27) vs IPCC 2019 (73 / 46).
  ind_herd <- tibble::tribble(
    ~polity_code,    ~year, ~species,            ~heads, ~milk_yield_kg_day,
    "IND-1949-2025", 2020L, "Cattle, dairy",     2e6,    4,
    "IND-1949-2025", 2020L, "Cattle, non-dairy", 3e6,    NA_real_
  )
  ind_fao <- tibble::tribble(
    ~polity_code,    ~year, ~species_group,     ~heads, ~enteric_ch4_kt,
    "IND-1949-2025", 2020L, "cattle_dairy",     2e6,    2 * 58,
    "IND-1949-2025", 2020L, "cattle_non_dairy", 3e6,    3 * 27
  )
  diag_ind <- whep::diagnose_enteric_ch4_tier_gap(
    ind_herd,
    tier1_ref = ind_fao
  )
  testthat::expect_equal(
    diag_ind$by_polity_species$delta_comparator_edition,
    c(2 * (73 - 58), 3 * (46 - 27)),
    tolerance = 1e-12
  )
})

testthat::test_that("head-count mismatches and unmatched keys conserve total gap", {
  herd <- tibble::tribble(
    ~polity_code,    ~year, ~species,            ~heads, ~milk_yield_kg_day,
    "DEU-1990-2025", 2020L, "Cattle, dairy",     1.2e6,  22,
    "ITA-1947-2025", 2020L, "Cattle, non-dairy", 2.0e6,  NA_real_
  )
  ref <- tibble::tribble(
    ~polity_code,    ~year, ~species,        ~heads, ~enteric_ch4_kt,
    "DEU-1990-2025", 2020L, "Cattle, dairy", 1.0e6,  117.0,
    "ESP-1800-2025", 2020L, "Cattle, dairy", 0.5e6,  58.5
  )

  diag <- whep::diagnose_enteric_ch4_tier_gap(herd, tier1_ref = ref)
  rows <- diag$by_polity_species

  # DEU: +0.2M heads * 126 kg/head (Western Europe 2019 dairy) = +25.2 kt.
  deu <- rows[rows$polity_code == "DEU-1990-2025", ]
  testthat::expect_equal(deu$delta_comparator_edition, 1.0 * (126 - 117))
  testthat::expect_equal(deu$delta_head_count, 0.2 * 126)

  # ITA only in data: delta_head_count = +2.0M * 52 kg/head = +104 kt.
  ita <- rows[rows$polity_code == "ITA-1947-2025", ]
  testthat::expect_equal(ita$tier1_ref_ch4, 0)
  testthat::expect_equal(ita$delta_head_count, 2.0 * 52)

  # ESP only in tier1_ref: delta_head_count = -0.5M * 126 = -63 kt.
  esp <- rows[rows$polity_code == "ESP-1800-2025", ]
  testthat::expect_equal(esp$tier2_ch4, 0)
  testthat::expect_equal(esp$delta_comparator_edition, 0.5 * (126 - 117))
  testthat::expect_equal(esp$delta_head_count, -0.5 * 126)

  testthat::expect_lt(diag$summary$max_row_conservation_err, 1e-12)
  testthat::expect_equal(
    diag$summary$conservation_err,
    0,
    tolerance = 1e-12
  )
})

testthat::test_that("pre-expanded cohort input detects both cohort split and adult NEg", {
  base <- tibble::tribble(
    ~polity_code,    ~year, ~species,            ~heads, ~milk_yield_kg_day, ~diet_quality,
    "DEU-1990-2025", 2020L, "Cattle, dairy",     2e6,    24,                 "Medium",
    "DEU-1990-2025", 2020L, "Cattle, non-dairy", 3e6,    NA_real_,           "Medium"
  )
  expanded <- whep::calculate_cohorts_systems(base, method_cohorts = "uniform")
  expanded$weight_gain_kg_day <- ifelse(
    expanded$species == "Cattle, non-dairy",
    0.5,
    0
  )

  diag_exp <- whep::diagnose_enteric_ch4_tier_gap(
    expanded,
    tier1_source = "ipcc_2019",
    tier2_config = list(adult_weight_gain = "as_supplied")
  )
  sp <- diag_exp$by_species
  testthat::expect_identical(
    diag_exp$summary$tier2_cohort_method,
    "supplied_cohorts"
  )
  testthat::expect_lt(sp$delta_cohort_split[sp$species == "Cattle, dairy"], 0)
  testthat::expect_gt(
    sp$delta_adult_weight_gain[sp$species == "Cattle, non-dairy"],
    0
  )
  testthat::expect_gt(
    sp$tier2_adult_neg_mj_day[sp$species == "Cattle, non-dairy"],
    0
  )
  testthat::expect_lt(diag_exp$summary$max_row_conservation_err, 1e-12)
})

testthat::test_that("incomplete NA comparator rows stay NA and do not skew paired totals", {
  herd <- tibble::tribble(
    ~polity_code,    ~year, ~species,  ~heads, ~milk_yield_kg_day,
    "IND-1949-2025", 2020L, "Buffalo", 1e7,    5,
    "VEN-1830-2025", 2020L, "Buffalo", 1e6,    2
  )
  ref <- tibble::tribble(
    ~polity_code,    ~year, ~species,  ~heads, ~enteric_ch4_kt,
    "IND-1949-2025", 2020L, "Buffalo", 1e7,    550,
    "VEN-1830-2025", 2020L, "Buffalo", 1e6,    NA_real_
  )

  diag <- whep::diagnose_enteric_ch4_tier_gap(herd, tier1_ref = ref)
  ven <- diag$by_polity_species[
    diag$by_polity_species$polity_code == "VEN-1830-2025",
  ]
  testthat::expect_true(is.na(ven$tier1_ref_ch4))
  testthat::expect_true(is.na(ven$total_gap))
  testthat::expect_equal(diag$by_species$n_na_rows, 1L)
  testthat::expect_equal(diag$summary$n_na_rows, 1L)
  testthat::expect_equal(diag$by_species$heads_tier2, 1e7)

  # Sensitivity canonical_tier2 matches paired by_species exactly.
  can_s <- diag$sensitivity[diag$sensitivity$scenario == "canonical_tier2", ]
  testthat::expect_equal(
    can_s$tier2_ch4,
    diag$by_species$tier2_canonical_ch4,
    tolerance = 1e-12
  )
  testthat::expect_equal(can_s$heads_tier2, diag$by_species$heads_tier2)
})

testthat::test_that("unit scaling, diet provenance, and options passthrough work", {
  herd <- tibble::tribble(
    ~iso3, ~species,        ~heads, ~milk_yield_kg_day,
    "DEU", "Cattle, dairy", 1e5,    20,
    "DEU", "Swine",         2e5,    NA_real_
  )

  diag_kt <- whep::diagnose_enteric_ch4_tier_gap(herd, unit = "kt")
  diag_kg <- whep::diagnose_enteric_ch4_tier_gap(herd, unit = "kg")

  testthat::expect_equal(
    diag_kg$summary$tier2_ch4,
    diag_kt$summary$tier2_ch4 * 1e6,
    tolerance = 1e-6
  )
  testthat::expect_equal(diag_kt$summary$diet_assumed_medium_rows, 2L)

  # options$tier2_uncovered = "abort" propagates loudly.
  testthat::expect_error(
    whep::diagnose_enteric_ch4_tier_gap(
      herd,
      options = list(tier2_uncovered = "abort")
    ),
    class = "whep_tier2_uncovered"
  )

  # options$tier2_uncovered = "leave_na" keeps Swine NA without turning to 0.
  diag_na <- suppressWarnings(whep::diagnose_enteric_ch4_tier_gap(
    herd,
    options = list(tier2_uncovered = "leave_na")
  ))
  sw <- diag_na$by_species[diag_na$by_species$species == "Swine", ]
  testthat::expect_true(is.na(sw$tier2_ch4))
  testthat::expect_equal(sw$n_na_rows, 1L)
})

testthat::test_that("empty input returns typed zero-row tables and zero summary gap", {
  empty_herd <- tibble::tibble(
    polity_code = character(),
    year = integer(),
    species = character(),
    heads = numeric()
  )
  diag <- whep::diagnose_enteric_ch4_tier_gap(empty_herd)

  testthat::expect_equal(nrow(diag$by_polity_species), 0L)
  testthat::expect_equal(nrow(diag$by_species), 0L)
  testthat::expect_equal(nrow(diag$by_region), 0L)
  testthat::expect_equal(nrow(diag$sensitivity), 0L)
  testthat::expect_equal(nrow(diag$summary), 1L)
  testthat::expect_equal(diag$summary$n_rows, 0L)
  testthat::expect_equal(diag$summary$total_gap, 0)
  testthat::expect_equal(diag$summary$conservation_err, 0)
})

testthat::test_that("invalid arguments abort with clear classed errors", {
  good <- tibble::tibble(
    polity_code = "DEU-1990-2025",
    year = 2020L,
    species = "Cattle, dairy",
    heads = 1e5
  )

  testthat::expect_error(
    whep::diagnose_enteric_ch4_tier_gap("not_a_df"),
    class = "whep_error_invalid_arg"
  )
  testthat::expect_error(
    whep::diagnose_enteric_ch4_tier_gap(tibble::tibble(
      species = "Cattle",
      heads = 1
    )),
    class = "whep_error_invalid_arg"
  )
  testthat::expect_error(
    whep::diagnose_enteric_ch4_tier_gap(tibble::tibble(
      polity_code = "DEU-1990-2025",
      heads = 1
    )),
    class = "whep_error_invalid_arg"
  )
  testthat::expect_error(
    whep::diagnose_enteric_ch4_tier_gap(tibble::tibble(
      polity_code = "DEU-1990-2025",
      species = "Cattle"
    )),
    class = "whep_error_invalid_arg"
  )
  testthat::expect_error(
    whep::diagnose_enteric_ch4_tier_gap(
      dplyr::mutate(good, heads = -10)
    ),
    class = "whep_error_invalid_arg"
  )
  testthat::expect_error(
    whep::diagnose_enteric_ch4_tier_gap(good, tier1_source = "bad_edition")
  )
  testthat::expect_error(
    whep::diagnose_enteric_ch4_tier_gap(good, unit = "tonnes")
  )
  testthat::expect_error(
    whep::diagnose_enteric_ch4_tier_gap(good, tier2_config = "bad"),
    class = "whep_error_invalid_arg"
  )
  testthat::expect_error(
    whep::diagnose_enteric_ch4_tier_gap(good, tier2_config = list("uniform")),
    class = "whep_error_invalid_arg"
  )
  testthat::expect_error(
    whep::diagnose_enteric_ch4_tier_gap(
      good,
      tier2_config = list(unknown_opt = 1)
    ),
    class = "whep_error_invalid_arg"
  )
  testthat::expect_error(
    whep::diagnose_enteric_ch4_tier_gap(
      good,
      tier2_config = list(include_sensitivity = "yes")
    ),
    class = "whep_error_invalid_arg"
  )
  testthat::expect_error(
    whep::diagnose_enteric_ch4_tier_gap(good, tier1_ref = "bad"),
    class = "whep_error_invalid_arg"
  )
  testthat::expect_error(
    whep::diagnose_enteric_ch4_tier_gap(
      good,
      tier1_ref = tibble::tibble(
        iso3 = "DEU",
        species = "Cattle, dairy",
        enteric_ch4_kt = 10
      )
    ),
    class = "whep_error_invalid_arg"
  )
  testthat::expect_error(
    whep::diagnose_enteric_ch4_tier_gap(
      good,
      tier1_ref = tibble::tibble(
        polity_code = "DEU-1990-2025",
        species_group = "sheep_goats",
        enteric_ch4_kt = 10
      )
    ),
    class = "whep_error_invalid_arg"
  )
  testthat::expect_error(
    whep::diagnose_enteric_ch4_tier_gap(
      good,
      tier1_ref = tibble::tibble(
        polity_code = "DEU-1990-2025",
        species = "Cattle, dairy",
        ch4 = 10
      )
    ),
    class = "whep_error_invalid_arg"
  )
  testthat::expect_error(
    whep::diagnose_enteric_ch4_tier_gap(
      good,
      tier1_ref = tibble::tibble(
        polity_code = "DEU-1990-2025",
        species = "Cattle, dairy",
        enteric_ch4_kt = -5
      )
    ),
    class = "whep_error_invalid_arg"
  )
  testthat::expect_error(
    whep::diagnose_enteric_ch4_tier_gap(
      good,
      tier1_ref = tibble::tibble(
        polity_code = "ESP-1800-2025",
        year = 2020L,
        species = "Cattle, dairy",
        enteric_ch4_kt = 10
      )
    ),
    class = "whep_error_invalid_arg"
  )
})

testthat::test_that("whep_restricted_tbl provenance propagates from data or tier1_ref", {
  herd <- tibble::tribble(
    ~polity_code,    ~year, ~species,        ~heads, ~milk_yield_kg_day,
    "DEU-1990-2025", 2020L, "Cattle, dairy", 1e6,    20
  )
  ref <- tibble::tribble(
    ~polity_code,    ~year, ~species,        ~heads, ~enteric_ch4_kt,
    "DEU-1990-2025", 2020L, "Cattle, dairy", 1e6,    117
  )

  pub_diag <- whep::diagnose_enteric_ch4_tier_gap(herd, tier1_ref = ref)
  testthat::expect_identical(
    whep::whep_data_access(pub_diag$summary),
    "unknown"
  )

  # Restricted `data` propagates to all returned tibbles with numeric parity.
  rest_herd <- whep:::.mark_restricted_derived(herd)
  rest_diag <- whep::diagnose_enteric_ch4_tier_gap(rest_herd, tier1_ref = ref)
  for (nm in c(
    "by_polity_species",
    "by_species",
    "by_region",
    "summary",
    "sensitivity"
  )) {
    testthat::expect_s3_class(rest_diag[[nm]], "whep_restricted_tbl")
    testthat::expect_identical(
      whep::whep_data_access(rest_diag[[nm]]),
      "restricted"
    )
    testthat::expect_error(
      whep::whep_assert_publishable(rest_diag[[nm]]),
      class = "whep_restricted_publish"
    )
    testthat::expect_equal(
      whep:::.strip_restricted_class(rest_diag[[nm]]),
      pub_diag[[nm]]
    )
  }

  # Restricted `tier1_ref` alone also propagates to all returned tibbles.
  rest_ref <- whep:::.mark_restricted_derived(ref)
  ref_diag <- whep::diagnose_enteric_ch4_tier_gap(herd, tier1_ref = rest_ref)
  for (nm in c(
    "by_polity_species",
    "by_species",
    "by_region",
    "summary",
    "sensitivity"
  )) {
    testthat::expect_s3_class(ref_diag[[nm]], "whep_restricted_tbl")
    testthat::expect_error(
      whep::whep_assert_publishable(ref_diag[[nm]]),
      class = "whep_restricted_publish"
    )
  }

  # Empty restricted input preserves provenance too.
  empty_rest <- whep:::.mark_restricted_derived(herd[0L, ])
  empty_diag <- whep::diagnose_enteric_ch4_tier_gap(empty_rest)
  testthat::expect_s3_class(empty_diag$summary, "whep_restricted_tbl")
})

testthat::test_that("output column schema meets pointblank expectations", {
  testthat::skip_if_not_installed("pointblank")

  herd <- tibble::tribble(
    ~polity_code,    ~year, ~species,            ~heads, ~milk_yield_kg_day,
    "DEU-1990-2025", 2020L, "Cattle, dairy",     2e6,    22,
    "DEU-1990-2025", 2020L, "Cattle, non-dairy", 4e6,    NA_real_
  )
  diag <- whep::diagnose_enteric_ch4_tier_gap(herd, tier1_source = "as_shipped")

  pointblank::expect_col_exists(
    diag$by_polity_species,
    columns = c(
      "polity_code",
      "year",
      "species",
      "ipcc_region",
      "tier1_ref_ch4",
      "tier1_2019_ch4",
      "tier2_ch4",
      "total_gap",
      "delta_comparator_edition",
      "delta_head_count",
      "delta_cohort_split",
      "delta_adult_weight_gain",
      "delta_ge_ym_residual",
      "conservation_err"
    )
  )
  pointblank::expect_col_vals_between(
    diag$by_polity_species,
    columns = "conservation_err",
    left = -1e-11,
    right = 1e-11
  )
  pointblank::expect_col_vals_in_set(
    diag$by_polity_species,
    columns = "tier2_method_scope",
    set = c("tier2_energy_balance", "tier1_fallback")
  )
  pointblank::expect_col_vals_not_null(
    diag$sensitivity,
    columns = c("scenario", "species", "tier2_ch4", "delta_vs_canonical")
  )
})
