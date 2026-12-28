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

testthat::test_that("sensitivity covers all six counterfactuals with expected signs and ratios", {
  herd <- tibble::tribble(
    ~polity_code,    ~year, ~species,            ~heads, ~milk_yield_kg_day, ~diet_quality,
    "DEU-1990-2025", 2020L, "Cattle, dairy",     2e6,    25,                 "Medium",
    "DEU-1990-2025", 2020L, "Cattle, non-dairy", 4e6,    NA_real_,           "Medium",
    "IND-1949-2025", 2020L, "Buffalo",           5e6,    5,                  "Medium"
  )
  diag <- whep::diagnose_enteric_ch4_tier_gap(herd, tier1_source = "as_shipped")
  sens <- diag$sensitivity

  expected_scens <- c(
    "canonical_tier2",
    "uniform_cohorts",
    "adult_weight_gain",
    "zero_milk_yield",
    "diet_low",
    "diet_high"
  )
  testthat::expect_setequal(unique(sens$scenario), expected_scens)
  testthat::expect_equal(nrow(sens), 18L)

  can <- dplyr::filter(sens, .data$scenario == "canonical_tier2")
  testthat::expect_equal(can$delta_vs_canonical, rep(0, 3L), tolerance = 1e-12)
  testthat::expect_equal(can$pct_vs_canonical, rep(0, 3L), tolerance = 1e-12)

  s_val <- function(sc, sp, col) {
    sens[[col]][sens$scenario == sc & sens$species == sp]
  }
  testthat::expect_lt(
    s_val("uniform_cohorts", "Cattle, dairy", "delta_vs_canonical"),
    0
  )
  testthat::expect_equal(
    s_val("uniform_cohorts", "Cattle, non-dairy", "delta_vs_canonical"),
    0,
    tolerance = 1e-12
  )
  testthat::expect_gt(
    s_val("adult_weight_gain", "Cattle, non-dairy", "delta_vs_canonical"),
    0
  )
  testthat::expect_lt(
    s_val("zero_milk_yield", "Cattle, dairy", "delta_vs_canonical"),
    0
  )
  testthat::expect_gt(
    s_val("diet_low", "Cattle, dairy", "tier2_ch4"),
    s_val("diet_high", "Cattle, dairy", "tier2_ch4")
  )

  # Exact algebraic invariants on pct_vs_canonical and Tier 1 ratios.
  c_idx <- match(sens$species, can$species)
  sp_idx <- match(sens$species, diag$by_species$species)
  testthat::expect_equal(
    sens$pct_vs_canonical,
    100 * sens$delta_vs_canonical / can$tier2_ch4[c_idx],
    tolerance = 1e-12
  )
  testthat::expect_equal(
    sens$ratio_vs_tier1_ref,
    sens$tier2_ch4 / diag$by_species$tier1_ref_ch4[sp_idx],
    tolerance = 1e-12
  )
  testthat::expect_equal(
    sens$ratio_vs_tier1_2019,
    sens$tier2_ch4 / diag$by_species$tier1_2019_ch4[sp_idx],
    tolerance = 1e-12
  )
})

testthat::test_that("territorial keys, multi-year, year-free ref, and non-cattle ordering work", {
  # Non-cattle-first ordering guards against .join_enteric_ef_tier1() reordering
  # under tier1_source = "as_shipped".
  herd_ord <- tibble::tribble(
    ~polity_code,    ~year, ~species,            ~heads, ~milk_yield_kg_day,
    "IND-1949-2025", 2020L, "Buffalo",           1e6,    5,
    "DEU-1990-2025", 2020L, "Cattle, dairy",     1e6,    22,
    "KEN-1963-2025", 2020L, "Sheep",             1e6,    NA_real_,
    "USA-1959-2025", 2020L, "Cattle, non-dairy", 1e6,    NA_real_
  )
  d_ord <- whep::diagnose_enteric_ch4_tier_gap(
    herd_ord,
    tier1_source = "as_shipped",
    tier2_config = list(include_sensitivity = FALSE)
  )
  r_ord <- d_ord$by_polity_species
  testthat::expect_equal(
    r_ord$ef_tier1_ref_kg_head,
    c(55, 117, 8, 53),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    r_ord$ef_tier1_2019_kg_head,
    c(85, 126, 5, 64),
    tolerance = 1e-12
  )
  testthat::expect_lt(d_ord$summary$max_row_conservation_err, 1e-12)

  # reporting_polity_code produces numerically identical results to polity_code.
  herd_rep <- dplyr::rename(
    herd_ord[1:2, ],
    reporting_polity_code = "polity_code"
  )
  d_pol <- whep::diagnose_enteric_ch4_tier_gap(
    herd_ord[1:2, ],
    tier2_config = list(include_sensitivity = FALSE)
  )
  d_rep <- whep::diagnose_enteric_ch4_tier_gap(
    herd_rep,
    tier2_config = list(include_sensitivity = FALSE)
  )
  testthat::expect_equal(d_rep$summary$tier2_ch4, d_pol$summary$tier2_ch4)
  testthat::expect_identical(
    d_rep$by_polity_species$ipcc_region,
    d_pol$by_polity_species$ipcc_region
  )

  # region key directly populates ipcc_region; blank maps to Global / Unmapped.
  herd_reg <- tibble::tribble(
    ~region,          ~species,            ~heads, ~milk_yield_kg_day,
    "Western Europe", "Cattle, dairy",     1e6,    22,
    "",               "Cattle, non-dairy", 1e6,    NA_real_
  )
  d_reg <- whep::diagnose_enteric_ch4_tier_gap(
    herd_reg,
    tier2_config = list(include_sensitivity = FALSE)
  )
  testthat::expect_identical(
    d_reg$by_polity_species$ipcc_region,
    c("Western Europe", "Global / Unmapped")
  )
  testthat::expect_lt(d_reg$summary$max_row_conservation_err, 1e-12)

  # Multi-year data keeps separate year keys, whereas year-free tier1_ref
  # collapses keys across years cleanly.
  herd_my <- tibble::tribble(
    ~polity_code,    ~year, ~species,        ~heads, ~milk_yield_kg_day,
    "DEU-1990-2025", 2015L, "Cattle, dairy", 1.0e6,  20,
    "DEU-1990-2025", 2020L, "Cattle, dairy", 1.5e6,  24
  )
  d_my <- whep::diagnose_enteric_ch4_tier_gap(
    herd_my,
    tier2_config = list(include_sensitivity = FALSE)
  )
  testthat::expect_equal(nrow(d_my$by_polity_species), 2L)
  testthat::expect_equal(d_my$by_species$heads_tier2, 2.5e6)

  ref_noyr <- tibble::tribble(
    ~polity_code,    ~species,        ~heads_ref, ~enteric_ch4_kg,
    "DEU-1990-2025", "Cattle, dairy", 2.5e6,      2.5e6 * 126
  )
  d_noyr <- whep::diagnose_enteric_ch4_tier_gap(
    herd_my,
    tier1_ref = ref_noyr,
    tier2_config = list(include_sensitivity = FALSE)
  )
  testthat::expect_false("year" %in% names(d_noyr$by_polity_species))
  testthat::expect_equal(nrow(d_noyr$by_polity_species), 1L)
  testthat::expect_equal(d_noyr$summary$heads_tier1, 2.5e6)
  testthat::expect_equal(d_noyr$summary$delta_head_count, 0, tolerance = 1e-12)
  testthat::expect_equal(
    d_noyr$summary$delta_comparator_edition,
    0,
    tolerance = 1e-12
  )
})

testthat::test_that("tier1_ref column variants, duplicates, and asymmetric empties work", {
  # Duplicate rows per key in both data and tier1_ref aggregate cleanly.
  herd_dup <- tibble::tribble(
    ~polity_code,    ~year, ~species,  ~heads, ~milk_yield_kg_day,
    "IND-1949-2025", 2020L, "Buffalo", 0.4e6,  5,
    "IND-1949-2025", 2020L, "Buffalo", 0.6e6,  5
  )
  ref_kg <- tibble::tribble(
    ~polity_code,    ~year, ~species_group, ~enteric_ch4_tier1,
    "IND-1949-2025", 2020L, "buffalo",      30e6,
    "IND-1949-2025", 2020L, "buffalo",      25e6
  )
  ref_kt <- tibble::tribble(
    ~polity_code,    ~year, ~species,  ~heads, ~enteric_ch4_kt,
    "IND-1949-2025", 2020L, "Buffalo", 1.0e6,  55
  )

  # ref_kg omits heads column -> inherits heads_tier2 when all keys match data.
  d_kg <- whep::diagnose_enteric_ch4_tier_gap(
    herd_dup,
    tier1_ref = ref_kg,
    tier2_config = list(include_sensitivity = FALSE)
  )
  d_kt <- whep::diagnose_enteric_ch4_tier_gap(
    herd_dup,
    tier1_ref = ref_kt,
    tier2_config = list(include_sensitivity = FALSE)
  )
  testthat::expect_equal(d_kg$summary$tier1_ref_ch4, 55, tolerance = 1e-12)
  testthat::expect_equal(d_kg$summary$heads_tier1, 1.0e6)
  testthat::expect_equal(d_kg$summary$delta_head_count, 0, tolerance = 1e-12)
  testthat::expect_equal(
    d_kg$by_polity_species,
    d_kt$by_polity_species,
    tolerance = 1e-12
  )

  # 0-row tier1_ref with non-empty data sets C0 = C1 = 0 and conserves gap.
  empty_ref <- tibble::tibble(
    polity_code = character(),
    year = integer(),
    species = character(),
    heads = numeric(),
    enteric_ch4_kt = numeric()
  )
  d_ref0 <- whep::diagnose_enteric_ch4_tier_gap(
    herd_dup[1L, ],
    tier1_ref = empty_ref,
    tier2_config = list(include_sensitivity = FALSE)
  )
  testthat::expect_equal(d_ref0$summary$tier1_ref_ch4, 0)
  testthat::expect_equal(d_ref0$summary$tier1_2019_ref_heads_ch4, 0)
  testthat::expect_gt(d_ref0$summary$delta_head_count, 0)
  testthat::expect_lt(d_ref0$summary$max_row_conservation_err, 1e-12)

  # 0-row data with non-empty tier1_ref sets Tier 2 checkpoints to 0.
  empty_data <- tibble::tibble(
    polity_code = character(),
    year = integer(),
    species = character(),
    heads = numeric()
  )
  d_dat0 <- whep::diagnose_enteric_ch4_tier_gap(
    empty_data,
    tier1_ref = ref_kt,
    tier2_config = list(include_sensitivity = TRUE)
  )
  testthat::expect_equal(d_dat0$summary$tier1_ref_ch4, 55)
  testthat::expect_equal(d_dat0$summary$tier1_2019_ref_heads_ch4, 85)
  testthat::expect_equal(d_dat0$summary$tier2_ch4, 0)
  testthat::expect_equal(d_dat0$summary$delta_head_count, -85)
  testthat::expect_equal(nrow(d_dat0$sensitivity), 0L)
  testthat::expect_lt(d_dat0$summary$max_row_conservation_err, 1e-12)

  # Both empty with include_sensitivity = FALSE sets sensitivity = NULL.
  d_both0 <- whep::diagnose_enteric_ch4_tier_gap(
    empty_data,
    tier1_ref = empty_ref,
    tier2_config = list(include_sensitivity = FALSE)
  )
  testthat::expect_identical(
    d_both0$summary$comparator_source,
    "supplied_tier1_ref"
  )
  testthat::expect_null(d_both0$sensitivity)
})

testthat::test_that("system_shares, cohort_heads, adult_weight_gain modes, and partial diet work", {
  # Custom system_shares on Sheep shifts Tier 2 output cleanly.
  sheep <- tibble::tribble(
    ~polity_code,    ~year, ~species, ~heads, ~milk_yield_kg_day, ~diet_quality,
    "DEU-1990-2025", 2020L, "Sheep",  2e6,    0.8,                "High",
    "ESP-1800-2025", 2020L, "Sheep",  2e6,    0.8,                NA_character_
  )
  ss_dairy <- tibble::tribble(
    ~species_gen, ~system, ~system_share,
    "Sheep",      "Dairy", 0.9,
    "Sheep",      "Meat",  0.1
  )
  d_def <- whep::diagnose_enteric_ch4_tier_gap(
    sheep,
    tier2_config = list(include_sensitivity = FALSE)
  )
  d_cus <- whep::diagnose_enteric_ch4_tier_gap(
    sheep,
    tier2_config = list(
      system_shares = ss_dairy,
      include_sensitivity = FALSE
    )
  )
  testthat::expect_equal(d_def$summary$diet_assumed_medium_rows, 1L)
  testthat::expect_true(is.finite(d_cus$summary$tier2_ch4))
  testthat::expect_lt(d_cus$summary$max_row_conservation_err, 1e-12)

  # Pre-expanded data with cohort_heads only (no heads column) + covariates +
  # adult_weight_gain = "species_default" vs "zero_mature".
  base_cattle <- tibble::tribble(
    ~polity_code,    ~year, ~species,            ~heads, ~temperature_c, ~fat_percent,
    "DEU-1990-2025", 2020L, "Cattle, non-dairy", 2e6,    12,             4.0
  )
  exp_only_ch <- whep::calculate_cohorts_systems(base_cattle) |>
    dplyr::mutate(weight_gain_kg_day = 0.4) |>
    dplyr::select(-"heads")

  d_sd <- whep::diagnose_enteric_ch4_tier_gap(
    exp_only_ch,
    tier2_config = list(
      adult_weight_gain = "species_default",
      include_sensitivity = FALSE
    )
  )
  d_zm <- whep::diagnose_enteric_ch4_tier_gap(
    exp_only_ch,
    tier2_config = list(
      adult_weight_gain = "zero_mature",
      include_sensitivity = FALSE
    )
  )
  testthat::expect_gt(d_sd$summary$delta_adult_weight_gain, 0)
  testthat::expect_equal(d_zm$summary$delta_adult_weight_gain, 0)
  testthat::expect_gt(d_sd$summary$tier2_ch4, d_zm$summary$tier2_ch4)
  testthat::expect_lt(d_sd$summary$max_row_conservation_err, 1e-12)

  # Pre-expanded rows with ONLY growing cohorts hit !is_mat early return.
  grow_only <- dplyr::filter(
    exp_only_ch,
    !grepl("^Adult", .data$cohort)
  )
  d_grow <- whep::diagnose_enteric_ch4_tier_gap(
    grow_only,
    tier2_config = list(
      adult_weight_gain = "species_default",
      include_sensitivity = FALSE
    )
  )
  testthat::expect_equal(d_grow$summary$delta_adult_weight_gain, 0)
  testthat::expect_lt(d_grow$summary$max_row_conservation_err, 1e-12)

  # Unexpanded as_supplied retains caller weight_gain_kg_day on mature cohorts.
  unexp_wg <- dplyr::mutate(base_cattle, weight_gain_kg_day = 0.5)
  d_as <- whep::diagnose_enteric_ch4_tier_gap(
    unexp_wg,
    tier2_config = list(
      adult_weight_gain = "as_supplied",
      include_sensitivity = FALSE
    )
  )
  testthat::expect_gt(d_as$summary$delta_adult_weight_gain, 0)

  # options$enteric_ef_source = "ipcc_2019_refinement" anchors C1/C2 even when
  # tier1_source = "as_shipped".
  d_opt_ref <- whep::diagnose_enteric_ch4_tier_gap(
    base_cattle,
    tier1_source = "as_shipped",
    tier2_config = list(include_sensitivity = FALSE),
    options = list(enteric_ef_source = "ipcc_2019_refinement")
  )
  testthat::expect_lt(d_opt_ref$summary$max_row_conservation_err, 1e-12)
})

testthat::test_that("zero heads, NA heads, all-incomplete rows, and conservation guard work", {
  # Zero heads produce zero emissions and NA ratios/EFs (no NaN/Inf).
  h_zero <- tibble::tribble(
    ~polity_code,    ~year, ~species,        ~heads, ~milk_yield_kg_day,
    "DEU-1990-2025", 2020L, "Cattle, dairy", 0,      20
  )
  d_z <- whep::diagnose_enteric_ch4_tier_gap(
    h_zero,
    tier2_config = list(include_sensitivity = FALSE)
  )
  testthat::expect_equal(d_z$summary$tier1_ref_ch4, 0)
  testthat::expect_equal(d_z$summary$tier2_ch4, 0)
  testthat::expect_equal(d_z$summary$conservation_err, 0)
  testthat::expect_true(is.na(d_z$summary$total_ratio))
  testthat::expect_true(is.na(d_z$summary$ef_tier1_ref_kg_head))
  testthat::expect_true(is.na(d_z$summary$ef_tier2_kg_head))

  # NA heads stay incomplete without error.
  h_na <- tibble::tribble(
    ~polity_code,    ~year, ~species,        ~heads,
    "DEU-1990-2025", 2020L, "Cattle, dairy", NA_real_
  )
  d_na <- whep::diagnose_enteric_ch4_tier_gap(h_na)
  testthat::expect_equal(d_na$summary$n_na_rows, 1L)
  testthat::expect_true(is.na(d_na$summary$max_row_conservation_err))
  testthat::expect_equal(nrow(d_na$sensitivity), 0L)

  # All-incomplete via tier2_uncovered = "leave_na" yields NA aggregates and
  # zero-row sensitivity.
  h_swine <- tibble::tribble(
    ~polity_code,    ~year, ~species, ~heads,
    "DEU-1990-2025", 2020L, "Swine",  1e5
  )
  d_sw <- suppressWarnings(whep::diagnose_enteric_ch4_tier_gap(
    h_swine,
    options = list(tier2_uncovered = "leave_na")
  ))
  testthat::expect_equal(d_sw$summary$n_na_rows, 1L)
  testthat::expect_true(is.na(d_sw$summary$tier2_ch4))
  testthat::expect_true(is.na(d_sw$by_region$tier2_ch4))
  testthat::expect_equal(nrow(d_sw$sensitivity), 0L)

  # Direct conservation guard check: empty/valid pass, perturbed error aborts.
  testthat::expect_null(
    whep:::.etd_assert_conservation(tibble::tibble(
      tier1_ref_ch4 = numeric(),
      tier2_ch4 = numeric(),
      conservation_err = numeric()
    ))
  )
  testthat::expect_error(
    whep:::.etd_assert_conservation(tibble::tibble(
      tier1_ref_ch4 = 100,
      tier2_ch4 = 110,
      conservation_err = 1e-6
    )),
    class = "whep_error_enteric_conservation"
  )
})

testthat::test_that("remaining invalid argument branches abort cleanly", {
  good <- tibble::tibble(
    polity_code = "DEU-1990-2025",
    year = 2020L,
    species = "Cattle, dairy",
    heads = 1e5
  )

  testthat::expect_error(
    whep::diagnose_enteric_ch4_tier_gap(
      dplyr::mutate(good, heads = "100")
    ),
    class = "whep_error_invalid_arg"
  )
  testthat::expect_error(
    whep::diagnose_enteric_ch4_tier_gap(
      dplyr::mutate(good, heads = Inf)
    ),
    class = "whep_error_invalid_arg"
  )
  testthat::expect_error(
    whep::diagnose_enteric_ch4_tier_gap(
      good,
      tier2_config = list(method_cohorts = "bad")
    )
  )
  testthat::expect_error(
    whep::diagnose_enteric_ch4_tier_gap(
      good,
      tier2_config = list(adult_weight_gain = "bad")
    )
  )
  testthat::expect_error(
    whep::diagnose_enteric_ch4_tier_gap(
      good,
      tier2_config = list(system_shares = "bad")
    ),
    class = "whep_error_invalid_arg"
  )
  testthat::expect_error(
    whep::diagnose_enteric_ch4_tier_gap(
      good,
      tier2_config = list(system_shares = tibble::tibble(species_gen = "Sheep"))
    ),
    class = "whep_error_invalid_arg"
  )
  testthat::expect_error(
    whep::diagnose_enteric_ch4_tier_gap(
      good,
      tier1_ref = tibble::tibble(
        polity_code = "DEU-1990-2025",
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
        enteric_ch4_kt = "10"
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
        enteric_ch4_kt = Inf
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
        heads = "100",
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
        heads_ref = -5,
        enteric_ch4_kt = 10
      )
    ),
    class = "whep_error_invalid_arg"
  )
})

testthat::test_that("camelid_mapping option propagates in .etd_assemble_rows", {
  herd_cam <- tibble::tribble(
    ~polity_code,    ~year, ~species,          ~heads,
    "PER-1821-2025", 2020L, "Camelids, other", 1e6
  )
  ref_cam <- tibble::tribble(
    ~polity_code,    ~year, ~species,          ~heads, ~enteric_ch4_kt,
    "PER-1821-2025", 2020L, "Camelids, other", 1e6,    10
  )

  # Direct data path respects camelid_mapping = "distinct" vs "legacy_camels".
  d_dist <- whep::diagnose_enteric_ch4_tier_gap(
    herd_cam,
    tier2_config = list(include_sensitivity = FALSE),
    options = list(camelid_mapping = "distinct")
  )
  d_leg <- suppressWarnings(whep::diagnose_enteric_ch4_tier_gap(
    herd_cam,
    tier2_config = list(include_sensitivity = FALSE),
    options = list(camelid_mapping = "legacy_camels")
  ))
  testthat::expect_identical(
    d_dist$by_polity_species$species_gen,
    "Camelids, other"
  )
  testthat::expect_identical(
    d_leg$by_polity_species$species_gen,
    "Camels"
  )

  # tier1_ref-only camelid row forwards camelid_mapping to both
  # .get_general_species() and .has_tier2_method().
  testthat::local_mocked_bindings(
    .has_tier2_method = function(species, camelid_mapping = "legacy_camels") {
      whep:::.get_general_species(species, camelid_mapping) %in%
        c("Cattle", "Buffalo", "Sheep", "Goats", "Camels")
    },
    .package = "whep"
  )

  d_ref_dist <- whep::diagnose_enteric_ch4_tier_gap(
    herd_cam[0L, ],
    tier1_ref = ref_cam,
    tier2_config = list(include_sensitivity = FALSE),
    options = list(camelid_mapping = "distinct")
  )
  testthat::expect_identical(
    d_ref_dist$by_polity_species$species_gen,
    "Camelids, other"
  )
  testthat::expect_identical(
    d_ref_dist$by_polity_species$tier2_method_scope,
    "tier1_fallback"
  )

  d_ref_leg <- suppressWarnings(whep::diagnose_enteric_ch4_tier_gap(
    herd_cam[0L, ],
    tier1_ref = ref_cam,
    tier2_config = list(include_sensitivity = FALSE),
    options = list(camelid_mapping = "legacy_camels")
  ))
  testthat::expect_identical(
    d_ref_leg$by_polity_species$species_gen,
    "Camels"
  )
  testthat::expect_identical(
    d_ref_leg$by_polity_species$tier2_method_scope,
    "tier2_energy_balance"
  )
})

testthat::test_that("diagnose_enteric_ch4_tier_gap rejects NaN heads and tier1_ref emissions", {
  # BUG-17: !is.finite(x) & !is.na(x) let NaN bypass whep_error_invalid_arg.
  d_nan_h <- tibble::tibble(
    polity_code = "ESP-1978-2025",
    year = 2010L,
    species = "Cattle",
    heads = NaN,
    enteric_ch4_kg = 1000
  )
  testthat::expect_error(
    whep::diagnose_enteric_ch4_tier_gap(d_nan_h),
    class = "whep_error_invalid_arg"
  )

  d_ok <- tibble::tibble(
    polity_code = "ESP-1978-2025",
    year = 2010L,
    species = "Cattle",
    heads = 100,
    enteric_ch4_kg = 1000
  )
  r_nan <- tibble::tibble(
    polity_code = "ESP-1978-2025",
    year = 2010L,
    species = "Cattle",
    enteric_ch4_kg = NaN
  )
  testthat::expect_error(
    whep::diagnose_enteric_ch4_tier_gap(d_ok, tier1_ref = r_nan),
    class = "whep_error_invalid_arg"
  )
})
