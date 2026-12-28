# test_livestock_emissions.R --------------------------------------------------

# calculate_enteric_ch4 --------------------------------------------------------

testthat::test_that("auto tier selects Tier 2 when GE available", {
  testthat::skip_if_not_installed("pointblank")
  result <- dairy_tier2_fixture() |>
    calculate_enteric_ch4()

  result |>
    pointblank::expect_col_exists("enteric_ch4_tier2")
})

testthat::test_that("auto tier selects Tier 1 when GE missing", {
  testthat::skip_if_not_installed("pointblank")
  result <- single_tier1_fixture("Sheep", 100) |>
    calculate_enteric_ch4()

  result |>
    pointblank::expect_col_exists("enteric_ch4_tier1")
})

testthat::test_that("forced tier 1 uses Tier 1 even with GE", {
  testthat::skip_if_not_installed("pointblank")
  result <- dairy_tier2_fixture() |>
    calculate_enteric_ch4(tier = 1)

  result |>
    pointblank::expect_col_exists("enteric_ch4_tier1")
})

# calculate_manure_emissions ---------------------------------------------------

testthat::test_that("calculate_manure_emissions includes CH4 and N2O", {
  testthat::skip_if_not_installed("pointblank")
  result <- dairy_tier2_fixture() |>
    calculate_manure_emissions()

  result |>
    pointblank::expect_col_exists(
      c("manure_ch4_tier2", "manure_n2o_total")
    )
})

testthat::test_that("Tier 1 manure returns CH4 only", {
  testthat::skip_if_not_installed("pointblank")
  result <- single_tier1_fixture("Sheep", 100) |>
    calculate_manure_emissions(options = list(nex_missing = "as_shipped"))

  result |>
    pointblank::expect_col_exists("manure_ch4_tier1")
})

# calculate_livestock_emissions ------------------------------------------------

testthat::test_that("full pipeline returns enteric + manure", {
  result <- dairy_tier2_fixture() |>
    calculate_livestock_emissions()

  testthat::expect_true(
    "enteric_ch4_tier2" %in%
      names(result) ||
      "enteric_ch4_tier1" %in% names(result)
  )
})

# Tier 2 species coverage (whep#1028) ------------------------------------------

.mixed_tier2_fixture <- function() {
  tibble::tribble(
    ~species,           ~cohort,        ~weight, ~diet_quality, ~heads,
    "Horses",           NA_character_,       NA, "Medium",        200,
    "Dairy Cattle",     "Adult Female",     600, "High",          100,
    "Pigs",             NA_character_,       NA, "Medium",       1000,
    "Chickens, layers", NA_character_,       NA, "Medium",       5000
  ) |>
    dplyr::mutate(milk_yield_kg_day = c(NA, 20, NA, NA))
}

testthat::test_that("Tier 2 gives uncovered species their Tier 1 value", {
  testthat::skip_if_not_installed("pointblank")
  data <- .mixed_tier2_fixture()
  testthat::expect_message(
    tier2 <- whep::calculate_livestock_emissions(
      data,
      tier = 2,
      options = list(nex_missing = "as_shipped")
    ),
    class = "whep_tier2_uncovered"
  )
  # Tier 1 puts cattle rows first, so align it on the species before comparing.
  tier1 <- whep::calculate_livestock_emissions(
    data,
    tier = 1,
    options = list(nex_missing = "as_shipped")
  )
  tier1 <- tier1[match(data$species, tier1$species), ]
  cattle_only <- whep::calculate_livestock_emissions(data[2, ], tier = 2)

  # Row order and count are preserved.
  testthat::expect_equal(tier2$species, data$species)
  tier2 |>
    pointblank::expect_col_vals_not_null("enteric_ch4_tier2") |>
    pointblank::expect_col_vals_not_null("manure_ch4_tier2") |>
    pointblank::expect_col_vals_not_null("manure_n2o_total")
  # Horses take the 2019 Table 10.10 (Updated) factor; pigs with no region
  # cannot be assigned a productivity system and poultry have no published
  # factor, so both keep the as-shipped one and say so (whep#601).
  testthat::expect_equal(
    tier2$method_enteric,
    c(
      "IPCC_2019_Tier1; enteric_ef_ipcc_2019",
      "IPCC_2019_Tier2",
      rep("IPCC_2019_Tier1; enteric_ef_as_shipped_fallback", 2)
    )
  )
  uncovered <- c(1, 3, 4)
  testthat::expect_equal(
    tier2$enteric_ch4_tier2[uncovered],
    tier1$enteric_ch4_tier1[uncovered]
  )
  testthat::expect_equal(
    tier2$manure_ch4_tier2[uncovered],
    tier1$manure_ch4_tier1[uncovered]
  )
  testthat::expect_equal(
    tier2$manure_n2o_total[uncovered],
    tier1$manure_n2o_total[uncovered]
  )
  # Table 10.19 (Updated) prices N excretion by IPCC region for every species,
  # and these rows carry none, so the test explicitly requests the as-shipped
  # Global coefficient and checks its stamp (whep#601).
  testthat::expect_true(all(
    tier2$method_manure_n2o[uncovered] ==
      paste(
        "IPCC_2019_Tier1; nex_as_shipped_fallback; ef3_ipcc_2019;",
        "slurry_crust_half; indirect_ipcc_2019_per_mms"
      )
  ))
  # The covered species is untouched by the split.
  testthat::expect_equal(
    tier2$enteric_ch4_tier2[2],
    cattle_only$enteric_ch4_tier2
  )
  testthat::expect_equal(
    tier2$manure_n2o_total[2],
    cattle_only$manure_n2o_total
  )
})

testthat::test_that("a covered-only herd stays silent at Tier 2", {
  testthat::expect_no_message(
    whep::calculate_livestock_emissions(dairy_tier2_fixture(), tier = 2)
  )
})

testthat::test_that("an all-uncovered herd needs no Tier 2 chain at all", {
  data <- .mixed_tier2_fixture()[c(1, 3), ]
  result <- suppressMessages(
    whep::calculate_livestock_emissions(
      data,
      tier = 2,
      options = list(nex_missing = "as_shipped")
    )
  )
  testthat::expect_true(all(
    startsWith(result$method_enteric, "IPCC_2019_Tier1;")
  ))
  testthat::expect_true(all(result$enteric_ch4_tier2 > 0))
})

testthat::test_that("leave_na keeps the NA, and warns naming species", {
  testthat::expect_warning(
    result <- whep::calculate_livestock_emissions(
      .mixed_tier2_fixture(),
      tier = 2,
      options = list(tier2_uncovered = "leave_na")
    ),
    class = "whep_tier2_uncovered"
  )
  testthat::expect_true(all(is.na(result$enteric_ch4_tier2[c(1, 3, 4)])))
  testthat::expect_false(is.na(result$enteric_ch4_tier2[2]))
})

testthat::test_that("abort names the uncovered species", {
  err <- rlang::catch_cnd(
    whep::calculate_livestock_emissions(
      .mixed_tier2_fixture(),
      tier = 2,
      options = list(tier2_uncovered = "abort")
    ),
    classes = "error"
  )
  testthat::expect_s3_class(err, "whep_tier2_uncovered")
  msg <- conditionMessage(err)
  testthat::expect_match(msg, "Horses", fixed = TRUE)
  testthat::expect_match(msg, "Swine", fixed = TRUE)
  testthat::expect_match(msg, "Poultry", fixed = TRUE)
})

testthat::test_that("the enteric and manure wrappers cover the same way", {
  data <- .mixed_tier2_fixture()
  enteric <- suppressMessages(whep::calculate_enteric_ch4(data, tier = 2))
  manure <- suppressMessages(whep::calculate_manure_emissions(
    data,
    tier = 2,
    options = list(nex_missing = "as_shipped")
  ))
  full <- suppressMessages(whep::calculate_livestock_emissions(
    data,
    tier = 2,
    options = list(nex_missing = "as_shipped")
  ))

  testthat::expect_equal(enteric$enteric_ch4_tier2, full$enteric_ch4_tier2)
  testthat::expect_equal(manure$manure_ch4_tier2, full$manure_ch4_tier2)
  testthat::expect_equal(manure$manure_n2o_total, full$manure_n2o_total)
  testthat::expect_error(
    whep::calculate_enteric_ch4(
      data,
      tier = 2,
      options = list(tier2_uncovered = "abort")
    ),
    class = "whep_tier2_uncovered"
  )
})

# Batch vs per-row parity & edge cases ----------------------------------------

testthat::test_that("batch emissions match per-row runs across tiers", {
  base_herd <- tibble::tribble(
    ~year, ~polity_code,    ~species,            ~heads, ~milk_yield_kg_day,
    ~diet_quality, ~climate_zone, ~temperature_c,
    2015L, "DEU-1990-2025", "Cattle, dairy",       1000,               22.0,
    "High",        "Cool",                   9.0,
    2015L, "BRA-1909-2025", "Cattle, non-dairy",   1500,                0.0,
    "Medium",      "Warm",                  23.0,
    2015L, "IND-1949-2025", "Buffalo",              600,                4.5,
    "Low",         "Warm",                  25.0,
    2015L, "ESP-1800-2025", "Sheep",                900,                0.5,
    "Medium",      "Temperate",             16.0,
    2015L, "KEN-1963-2025", "Goats",                700,                0.3,
    "Low",         "Warm",                  21.0,
    2015L, "CHN-1950-2025", "Pigs",                2000,           NA_real_,
    "High",        "Temperate",             14.0,
    2015L, "USA-1959-2025", "Chickens, layers",    5000,           NA_real_,
    "High",        "Temperate",             13.0,
    2015L, "FRA-1919-2025", "Horses",               250,           NA_real_,
    "Medium",      "Temperate",             12.0
  )
  # Repeat and shuffle rows so deduplicated lookup tables span multiple keys.
  idx <- c(8L, 1L, 5L, 2L, 6L, 3L, 7L, 4L, 1L, 6L, 2L, 8L, 3L, 5L)
  shuffled <- base_herd[idx, ]
  expanded <- whep::calculate_cohorts_systems(shuffled)

  opts <- list(mms_region = "resolve", pasture_n2o = "include")
  batch_t2 <- suppressMessages(
    whep::calculate_livestock_emissions(expanded, tier = 2, options = opts)
  )
  testthat::expect_true(tibble::is_tibble(batch_t2))
  testthat::expect_null(attr(batch_t2, ".internal.selfref"))
  testthat::expect_identical(batch_t2$species, expanded$species)
  testthat::expect_identical(batch_t2$polity_code, expanded$polity_code)

  single_t2 <- purrr::map(
    seq_len(nrow(base_herd)),
    \(i) {
      row_exp <- whep::calculate_cohorts_systems(base_herd[i, ])
      suppressMessages(
        whep::calculate_livestock_emissions(row_exp, tier = 2, options = opts)
      )
    }
  )
  expected_t2 <- dplyr::bind_rows(single_t2[idx])

  for (col in c("enteric_ch4_tier2", "manure_ch4_tier2", "manure_n2o_total")) {
    testthat::expect_equal(
      batch_t2[[col]],
      expected_t2[[col]],
      tolerance = 1e-12
    )
  }
  for (col in c(
    "method_enteric",
    "method_manure_ch4",
    "method_manure_n2o",
    "method_mms"
  )) {
    testthat::expect_identical(batch_t2[[col]], expected_t2[[col]])
  }

  # Same parity check at Tier 1 with pasture N2O excluded and global MMS.
  opts_t1 <- list(mms_region = "global", pasture_n2o = "exclude")
  batch_t1 <- whep::calculate_livestock_emissions(
    shuffled,
    tier = 1,
    options = opts_t1
  )
  batch_t1$row_key <- paste(batch_t1$polity_code, batch_t1$species, sep = "|")
  single_t1 <- purrr::map(
    seq_len(nrow(base_herd)),
    \(i) {
      whep::calculate_livestock_emissions(
        base_herd[i, ],
        tier = 1,
        options = opts_t1
      )
    }
  ) |>
    dplyr::bind_rows()
  single_t1$row_key <- paste(
    single_t1$polity_code,
    single_t1$species,
    sep = "|"
  )
  aligned <- single_t1[match(batch_t1$row_key, single_t1$row_key), ]

  for (col in c("enteric_ch4_tier1", "manure_ch4_tier1", "manure_n2o_total")) {
    testthat::expect_equal(batch_t1[[col]], aligned[[col]], tolerance = 1e-12)
  }
  testthat::expect_true(all(batch_t1$manure_n2o_direct_pasture == 0))
  testthat::expect_true(all(batch_t1$manure_n2o_indirect_pasture == 0))
})

testthat::test_that("empty inputs keep tibble contract across tiers", {
  empty_t2 <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    species = character(),
    cohort = character(),
    heads = numeric(),
    weight = numeric(),
    diet_quality = character(),
    climate_zone = character(),
    temperature_c = numeric(),
    milk_yield_kg_day = numeric()
  )
  out_t2 <- whep::calculate_livestock_emissions(empty_t2, tier = 2)
  testthat::expect_true(tibble::is_tibble(out_t2))
  testthat::expect_null(attr(out_t2, ".internal.selfref"))
  testthat::expect_identical(nrow(out_t2), 0L)
  testthat::expect_true(all(
    c("enteric_ch4_tier2", "manure_ch4_tier2", "manure_n2o_total") %in%
      names(out_t2)
  ))

  out_t1 <- whep::calculate_livestock_emissions(empty_t2, tier = 1)
  testthat::expect_true(tibble::is_tibble(out_t1))
  testthat::expect_null(attr(out_t1, ".internal.selfref"))
  testthat::expect_identical(nrow(out_t1), 0L)
  testthat::expect_true(all(
    c("enteric_ch4_tier1", "manure_ch4_tier1", "manure_n2o_total") %in%
      names(out_t1)
  ))
})

testthat::test_that("calculate_livestock_emissions rejects non-scalar and NA tier cleanly", {
  # BUG-19: .resolve_tier() crashed with base-R 'condition has length > 1'.
  h <- tibble::tibble(
    year = 2010L,
    polity_code = "ESP-1978-2025",
    species = "Cattle",
    heads = 100
  )
  for (bad_tier in list(c(1L, 2L), integer(0), NA_integer_, NaN, "1")) {
    testthat::expect_error(
      whep::calculate_livestock_emissions(h, tier = bad_tier),
      class = "whep_error_invalid_arg"
    )
  }
})
