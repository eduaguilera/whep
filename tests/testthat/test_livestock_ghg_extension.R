.ghg_prod_fixture <- function() {
  tibble::tribble(
    ~year, ~polity_code, ~item_cbs_code, ~unit, ~value,
    2000L, "AUS-1901-2025", 961L, "heads", 1000000,
    2000L, "AUS-1901-2025", 976L, "heads", 5000000,
    2000L, "IND-1949-2025", 960L, "heads", 300000
  )
}

testthat::test_that("build_livestock_ghg_extension example has expected structure", {
  testthat::skip_if_not_installed("pointblank")
  result <- whep::build_livestock_ghg_extension(example = TRUE)

  pointblank::expect_col_exists(
    result,
    c(
      "year",
      "polity_code",
      "item_cbs_code",
      "impact_u",
      "method_ghg",
      "method_mms",
      "method_manure_ch4"
    )
  )
  pointblank::expect_col_vals_gt(result, "impact_u", 0)
  testthat::expect_true(all(result$method_ghg == "IPCC_2019_Tier1_AR6"))
})

testthat::test_that("Tier 1 keys output by live-animal sector and labels the method", {
  testthat::skip_if_not_installed("pointblank")
  result <- whep::build_livestock_ghg_extension(
    tier = 1,
    gwp = "ar6",
    data = list(primary_prod = .ghg_prod_fixture())
  )

  pointblank::expect_col_exists(
    result,
    c("year", "polity_code", "item_cbs_code", "impact_u", "method_ghg")
  )
  testthat::expect_false("area_code" %in% names(result))
  testthat::expect_setequal(result$item_cbs_code, c(960L, 961L, 976L))
  testthat::expect_true(all(result$impact_u > 0))
  testthat::expect_true(all(result$method_ghg == "IPCC_2019_Tier1_AR6"))
})

testthat::test_that("Tier 1 emissions scale linearly with head counts", {
  base <- whep::build_livestock_ghg_extension(
    data = list(primary_prod = .ghg_prod_fixture())
  )
  doubled <- .ghg_prod_fixture() |>
    dplyr::mutate(value = value * 2)
  result <- whep::build_livestock_ghg_extension(
    data = list(primary_prod = doubled)
  )

  joined <- dplyr::inner_join(
    base,
    result,
    by = c("year", "polity_code", "item_cbs_code"),
    suffix = c("_base", "_double")
  )
  testthat::expect_equal(joined$impact_u_double, joined$impact_u_base * 2)
})

testthat::test_that("GWP standard rescales the footprint", {
  ar6 <- whep::build_livestock_ghg_extension(
    gwp = "ar6",
    data = list(primary_prod = .ghg_prod_fixture())
  )
  ar5 <- whep::build_livestock_ghg_extension(
    gwp = "ar5",
    data = list(primary_prod = .ghg_prod_fixture())
  )

  joined <- dplyr::inner_join(
    ar6,
    ar5,
    by = c("year", "polity_code", "item_cbs_code"),
    suffix = c("_ar6", "_ar5")
  )
  ratio <- joined$impact_u_ar5 / joined$impact_u_ar6
  # Each sector's CO2e blends CH4 (AR5 28 vs AR6 27) and N2O (AR5 265 vs
  # AR6 273), so the ratio sits between the two gas ratios and is not 1.
  testthat::expect_true(all(
    ratio >= 265 / 273 - 1e-9 & ratio <= 28 / 27 + 1e-9
  ))
  testthat::expect_true(any(abs(ratio - 1) > 1e-6))
  testthat::expect_true(all(ar5$method_ghg == "IPCC_2019_Tier1_AR5"))
})

testthat::test_that("rows sharing a sector are summed", {
  prod <- tibble::tribble(
    ~year, ~polity_code, ~item_cbs_code, ~unit, ~value,
    2000L, "AUS-1901-2025", 961L, "heads", 400000,
    2000L, "AUS-1901-2025", 961L, "heads", 600000
  )
  combined <- whep::build_livestock_ghg_extension(
    data = list(primary_prod = prod)
  )
  single <- whep::build_livestock_ghg_extension(
    data = list(
      primary_prod = dplyr::tibble(
        year = 2000L,
        polity_code = "AUS-1901-2025",
        item_cbs_code = 961L,
        unit = "heads",
        value = 1000000
      )
    )
  )

  testthat::expect_equal(nrow(combined), 1L)
  testthat::expect_equal(combined$impact_u, single$impact_u)
})

testthat::test_that("Tier 2 drops rows it cannot resolve instead of emitting NA", {
  testthat::skip_if_not_installed("pointblank")
  result <- suppressWarnings(
    whep::build_livestock_ghg_extension(
      tier = 2,
      method_diet = "uniform_medium",
      data = list(primary_prod = .ghg_prod_fixture())
    )
  )

  pointblank::expect_col_exists(
    result,
    c("year", "polity_code", "item_cbs_code", "impact_u", "method_ghg")
  )
  testthat::expect_false(any(is.na(result$impact_u)))
})

testthat::test_that("tier must be 1 or 2", {
  testthat::expect_error(
    whep::build_livestock_ghg_extension(
      tier = 3,
      data = list(primary_prod = .ghg_prod_fixture())
    ),
    "tier"
  )
})

testthat::test_that(".warn_dropped_ghg distinguishes a systematic species gap from partial data gaps", {
  # Regression for #191: Swine/Poultry/Horses/Camels/Mules & Asses have no
  # Tier 2 energy coefficients at all (ipcc_tier2_energy_coefs only covers
  # Cattle, Buffalo, Sheep, Goats), so every row of those species silently
  # got gross_energy = NA and was dropped with a misleading message implying
  # a per-row data gap. The warning must now name the affected species and
  # say explicitly this is a systematic coefficient gap, separate from the
  # existing generic message for genuine per-row missing-data cases.
  emissions <- tibble::tribble(
    ~year, ~polity_code, ~item_cbs_code, ~species_gen, ~enteric_ch4_tier2, ~manure_ch4_tier2, ~manure_n2o_total,
    2000, "ARM-1991-2025", 1, "Cattle", 10, 5, 2,
    2000, "ARM-1991-2025", 2, "Cattle", NA_real_, NA_real_, NA_real_,
    2000, "ARM-1991-2025", 3, "Swine", NA_real_, NA_real_, NA_real_,
    2000, "ARM-1991-2025", 4, "Poultry", NA_real_, NA_real_, NA_real_
  )

  warnings_caught <- character()
  withCallingHandlers(
    whep:::.ghg_co2e_extension(emissions, tier = 2, gwp = "ar6"),
    warning = function(w) {
      warnings_caught <<- c(warnings_caught, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )

  systematic_warning <- warnings_caught[
    grepl("Swine", warnings_caught, fixed = TRUE)
  ]
  partial_warning <- warnings_caught[
    grepl("unresolved emissions", warnings_caught, fixed = TRUE)
  ]

  testthat::expect_length(systematic_warning, 1)
  testthat::expect_match(systematic_warning, "Swine", fixed = TRUE)
  testthat::expect_match(systematic_warning, "Poultry", fixed = TRUE)
  testthat::expect_match(systematic_warning, "no Tier 2 coefficients")
  testthat::expect_match(systematic_warning, "systematic gap")
  testthat::expect_length(partial_warning, 1)
  testthat::expect_false(grepl("Swine", partial_warning, fixed = TRUE))
})

# whep#1028: every live-animal item FAOSTAT reports that has no Tier 2 energy
# coefficients -- swine (both halves), poultry, horses, asses, mules, camels.
.uncovered_prod_fixture <- function() {
  tibble::tibble(
    year = 2000L,
    polity_code = "AUS-1901-2025",
    item_cbs_code = c(1049L, 1051L, 1052L, 1053L, 1096L, 1107L, 1110L, 1126L),
    unit = "heads",
    value = 100000
  )
}

testthat::test_that("Tier 2 covers the species Tier 1 covers", {
  # The invariant the issue asks for: choosing Tier 2 must not choose fewer
  # animals. Before whep#1028 every sector below was dropped at Tier 2.
  prod <- dplyr::bind_rows(.ghg_prod_fixture(), .uncovered_prod_fixture())
  tier1 <- whep::build_livestock_ghg_extension(
    tier = 1,
    data = list(primary_prod = prod)
  )
  tier2 <- suppressMessages(whep::build_livestock_ghg_extension(
    tier = 2,
    method_diet = "uniform_medium",
    data = list(primary_prod = prod)
  ))

  testthat::expect_setequal(tier2$item_cbs_code, tier1$item_cbs_code)
  testthat::expect_false(anyNA(tier2$impact_u))
})

testthat::test_that("species with no Tier 2 method take Tier 1, and say so", {
  prod <- .uncovered_prod_fixture()

  testthat::expect_message(
    tier2 <- whep::build_livestock_ghg_extension(
      tier = 2,
      method_diet = "uniform_medium",
      data = list(primary_prod = prod)
    ),
    class = "whep_tier2_uncovered"
  )
  tier1 <- whep::build_livestock_ghg_extension(
    tier = 1,
    data = list(primary_prod = prod)
  )

  joined <- dplyr::inner_join(
    tier1,
    tier2,
    by = c("year", "polity_code", "item_cbs_code"),
    suffix = c("_t1", "_t2")
  )
  testthat::expect_equal(nrow(joined), nrow(tier1))
  testthat::expect_equal(joined$impact_u_t2, joined$impact_u_t1)
  testthat::expect_true(all(tier2$method_manure_ch4 == "IPCC_2019_Tier1"))
})

testthat::test_that("leave_na drops the uncovered species, warning twice", {
  # The pre-whep#1028 behaviour, kept selectable: the calculator warns that
  # it has no method, and the extension warns that it dropped the rows.
  prod <- tibble::tribble(
    ~year, ~polity_code, ~item_cbs_code, ~unit, ~value,
    2000L, "AUS-1901-2025", 1049L, "heads", 100000
  )

  testthat::expect_warning(
    testthat::expect_warning(
      result <- whep::build_livestock_ghg_extension(
        tier = 2,
        method_diet = "uniform_medium",
        options = list(tier2_uncovered = "leave_na"),
        data = list(primary_prod = prod)
      ),
      "no Tier 2 coefficients"
    ),
    class = "whep_tier2_uncovered"
  )

  testthat::expect_equal(nrow(result), 0L)
})

testthat::test_that("tier2_uncovered = abort names the species", {
  testthat::expect_error(
    whep::build_livestock_ghg_extension(
      tier = 2,
      method_diet = "uniform_medium",
      options = list(tier2_uncovered = "abort"),
      data = list(primary_prod = .uncovered_prod_fixture())
    ),
    class = "whep_tier2_uncovered"
  )
  testthat::expect_error(
    whep::build_livestock_ghg_extension(
      tier = 2,
      method_diet = "uniform_medium",
      options = list(tier2_uncovered = "bogus"),
      data = list(primary_prod = .uncovered_prod_fixture())
    ),
    "tier1"
  )
})

# .sum_emission_cols: an absent gas is not a zero gas --------------------------

testthat::test_that("an absent emission column aborts instead of summing 0", {
  emissions <- tibble::tibble(enteric_ch4_tier1 = 1e6)

  testthat::expect_error(
    whep:::.sum_emission_cols(
      emissions,
      c(
        "enteric_ch4_tier1",
        "manure_ch4_tier1"
      )
    ),
    "missing column"
  )
})

testthat::test_that("present columns still sum row-wise with NA propagating", {
  emissions <- tibble::tibble(
    enteric_ch4_tier1 = c(1, 2, NA),
    manure_ch4_tier1 = c(10, 20, 30)
  )

  testthat::expect_equal(
    whep:::.sum_emission_cols(
      emissions,
      c(
        "enteric_ch4_tier1",
        "manure_ch4_tier1"
      )
    ),
    c(11, 22, NA)
  )
})

# method_diet -----------------------------------------------------------------

testthat::test_that("Tier 2 records which diet method produced the numbers", {
  result <- suppressWarnings(
    whep::build_livestock_ghg_extension(
      tier = 2,
      method_diet = "uniform_medium",
      data = list(primary_prod = .ghg_prod_fixture())
    )
  )

  testthat::expect_true(all(
    result$method_ghg == "IPCC_2019_Tier2_AR6_diet_uniform_medium"
  ))
})

testthat::test_that("Tier 1 carries no diet dimension in its label", {
  result <- whep::build_livestock_ghg_extension(
    tier = 1,
    method_diet = "uniform_medium",
    data = list(primary_prod = .ghg_prod_fixture())
  )

  testthat::expect_true(all(result$method_ghg == "IPCC_2019_Tier1_AR6"))
})

testthat::test_that("an unknown diet method is rejected", {
  # Named rungs only: an unrecognised one must abort on the argument itself,
  # before anything is built. Asserting a bare error on a *valid* rung would
  # pass on the missing-feed-intake abort below and never test this at all.
  testthat::expect_error(
    whep::build_livestock_ghg_extension(
      tier = 2,
      method_diet = "per_cel_feed",
      data = list(primary_prod = .ghg_prod_fixture())
    ),
    "must be one of"
  )
})

testthat::test_that("Tier 2 refuses to rebuild the feed intake behind you", {
  testthat::expect_error(
    whep::build_livestock_ghg_extension(
      tier = 2,
      method_diet = "national_feed",
      data = list(primary_prod = .ghg_prod_fixture())
    ),
    "feed-intake table"
  )
})

# options passthrough (#1029) -------------------------------------------------

testthat::test_that("the #1029 numbers survive under mcf_source as_shipped", {
  # Regression lock for #1029: threading `options` from the extension down to
  # calculate_livestock_emissions() must not move a published value. The
  # expected figures were produced by the pre-passthrough code (origin/main at
  # 6c8bf0d2) on this same fixture, at both tiers.
  #
  # Two defaults have since moved off the behaviour those figures were
  # measured under, so the lock asks for the old rung on both explicitly:
  # whep#1022 moved `mcf_source` onto the 2019 Refinement, and whep#958 moved
  # `mms_shares` off the unsourced placeholder onto the GLEAM 2.0 ingest. With
  # both pinned back the 6c8bf0d2 figures are unchanged, which is what #1029
  # was about -- the passthrough itself moves nothing. whep#1245 moved a third,
  # `indirect_n2o_source`, onto the 2019 Table 11.3 leaching factors, so it is
  # pinned back to `"ipcc_2006"` here too, and whep#1365 a fourth,
  # `indirect_n2o_fractions`, onto the Table 10.22 per-MMS fractions, so it is
  # pinned back to `"single"`. The shipped defaults are locked beside them.
  expected_tier1 <- tibble::tribble(
    ~polity_code, ~item_cbs_code, ~impact_u,
    "AUS-1901-2025", 961L, 1845198000,
    "AUS-1901-2025", 976L, 1472445000,
    "IND-1949-2025", 960L, 916724250
  )
  # Sheep (976) is 2.53% above the figure #1029 locked, and only sheep. The
  # pre-passthrough code reached `.join_ym()` with a `diet_quality` column that
  # `estimate_energy_demand()` had already created and filled with `NA`, so
  # `.join_ym()`'s own "Medium" default -- guarded on the column being absent,
  # not empty -- never fired, the Ym join missed, and
  # `coalesce(ym_percent, 6.5)` handed every unmatched species the cattle Ym.
  # Sheep ship 6.7 in `ipcc_tier2_ym_values`, so their enteric CH4 rises by
  # exactly 6.7/6.5 and nothing else moves: cattle (961, 960) are already 6.5,
  # and manure CH4 and N2O are untouched. See `.assume_missing_diet()`.
  #
  # whep#1440 then gave mature cohorts no growth and only mature females a
  # pregnancy rate (IPCC 2019 Vol 4 Ch 10 pp. 10.18, 10.28), with beef cows
  # at the Table 10A.2 regional rate (area 10 is Australia, Oceania 81%).
  # Against the figures before it (2255369539.55, 1600495292.48,
  # 492717625.44) that moves cattle 961 -13.60 percent, sheep 976 -26.30
  # percent and cattle 960 -5.84 percent.
  #
  # Since whep#1127 a "Cattle, dairy" head is a milking cow (the FAOSTAT Milk
  # Animals count) rather than one sixth each of six dairy cohorts, so dairy
  # cattle 960 rises 16.148 percent; 961 and 976 do not move.
  expected_tier2 <- tibble::tribble(
    ~polity_code, ~item_cbs_code, ~impact_u,
    "AUS-1901-2025", 961L, 1948581965.0761726,
    "AUS-1901-2025", 976L, 1179516553.1179745,
    "IND-1949-2025", 960L, 538856333.32265997
  )
  # The shipped Tier 1 default, re-measured on this same fixture. Tier 1 reads
  # no MCF table, so `mms_shares`, `indirect_n2o_source`,
  # `indirect_n2o_fractions`, `enteric_ef_source`, `ef3_source` and
  # `nex_source` are the flips that reach it; the Tier 2 default is locked in
  # the test below.
  # Against the 2006 indirect N2O edition, whose totals are 1887669000,
  # 1472445000 and 910771875, the 2019 leaching factors raised the sector
  # totals by 0.355, 0.682 and 0.276 percent (whep#1245), to 1894361400,
  # 1482483600 and 913281525. Against that single-fraction form, the Table
  # 10.22 per-MMS fractions moved the sector totals by +0.044, +0.174 and
  # -0.706 percent (whep#1365), to the totals `shipped_tier1` below
  # reproduces with the three whep#601 options pinned back to `"as_shipped"`.
  # whep#601 then moved Tier 1 enteric CH4 and EF3 onto the 2019 Refinement.
  # Area 10 is Australia (Oceania, high productivity): its other cattle go
  # 60 -> 63 and its sheep 8 -> 9 kg CH4/head/yr, and area 100 is India,
  # whose dairy cattle go 68 -> 73. The EF3 flip lowers all three, chiefly
  # through pasture 0.010 -> 0.004 (cattle) and 0.003 (sheep).
  # whep#601 then derived Tier 1 N excretion from the 2019 Table 10.19 rate
  # and Table 10A.5 mass (`nex_source`): Australian other cattle 40 -> 60.28
  # and sheep 12 -> 6.28 kg N/head/yr, Indian dairy cattle 50 -> 67.62. That
  # moves the three sector totals by +3.97, -6.60 and +2.83 percent from
  # 1875040608, 1439877600 and 960042780.
  gleam_tier1 <- tibble::tribble(
    ~polity_code, ~item_cbs_code, ~impact_u,
    "AUS-1901-2025", 961L, 1949575859.7967,
    "AUS-1901-2025", 976L, 1344879239.4,
    "IND-1949-2025", 960L, 987222109.9635
  )
  shipped_tier1 <- tibble::tribble(
    ~polity_code, ~item_cbs_code, ~impact_u,
    "AUS-1901-2025", 961L, 1895198808,
    "AUS-1901-2025", 976L, 1485057600,
    "IND-1949-2025", 960L, 906833655
  )
  as_shipped <- list(
    enteric_ef_source = "as_shipped",
    ef3_source = "as_shipped",
    nex_source = "as_shipped"
  )

  placeholder <- c(
    list(
      mms_shares = "placeholder",
      indirect_n2o_source = "ipcc_2006",
      indirect_n2o_fractions = "single"
    ),
    as_shipped
  )
  tier1 <- whep::build_livestock_ghg_extension(
    options = placeholder,
    data = list(primary_prod = .ghg_prod_fixture())
  )
  # `uniform_medium` is the rung that reproduces the inline IPCC "Medium" diet
  # this lock was measured under; the default moved to `per_cell_feed` when the
  # diet ladder was named, and the fixture carries no cells to resolve one from.
  tier2 <- suppressWarnings(
    whep::build_livestock_ghg_extension(
      tier = 2,
      method_diet = "uniform_medium",
      options = c(placeholder, list(mcf_source = "as_shipped")),
      data = list(primary_prod = .ghg_prod_fixture())
    )
  )
  tier1_default <- whep::build_livestock_ghg_extension(
    data = list(primary_prod = .ghg_prod_fixture())
  )
  tier1_shipped <- whep::build_livestock_ghg_extension(
    options = as_shipped,
    data = list(primary_prod = .ghg_prod_fixture())
  )

  testthat::expect_equal(
    dplyr::arrange(
      dplyr::select(tier1, polity_code, item_cbs_code, impact_u),
      polity_code,
      item_cbs_code
    ),
    dplyr::arrange(expected_tier1, polity_code, item_cbs_code)
  )
  testthat::expect_equal(
    dplyr::arrange(
      dplyr::select(tier2, polity_code, item_cbs_code, impact_u),
      polity_code,
      item_cbs_code
    ),
    dplyr::arrange(expected_tier2, polity_code, item_cbs_code)
  )
  testthat::expect_equal(
    dplyr::arrange(
      dplyr::select(tier1_default, polity_code, item_cbs_code, impact_u),
      polity_code,
      item_cbs_code
    ),
    dplyr::arrange(gleam_tier1, polity_code, item_cbs_code)
  )
  testthat::expect_equal(
    dplyr::arrange(
      dplyr::select(tier1_shipped, polity_code, item_cbs_code, impact_u),
      polity_code,
      item_cbs_code
    ),
    dplyr::arrange(shipped_tier1, polity_code, item_cbs_code)
  )
  # The defaults the manure engine actually took, recorded per sector.
  testthat::expect_true(all(
    tier1_default$method_mms == "gleam_2_0/region_specific"
  ))
  testthat::expect_true(all(tier1$method_mms == "placeholder/region_specific"))
  testthat::expect_true(all(tier1$method_manure_ch4 == "IPCC_2019_Tier1"))
  testthat::expect_true(all(
    tier2$method_manure_ch4 ==
      "IPCC_2019_Tier2; climate_assumed_temperate; mcf_as_shipped"
  ))
})

testthat::test_that("the shipped Tier 2 default is 2019 MCFs on GLEAM 2.0", {
  # Two defaults define what the extension publishes at Tier 2: whep#1022
  # flipped `mcf_source` to `"ipcc_2019"`, and whep#958 flipped `mms_shares`
  # to the GLEAM 2.0 ingest. Both are pinned here, on the same fixture as the
  # #1029 lock above, so the two sit side by side.
  #
  # Against the same run with only `mms_shares = "placeholder"` -- the MCF
  # edition held at the 2019 default, so this is the ingest alone -- the
  # sectors move cattle 961 -1.62 percent, sheep 976 +0.29 percent, cattle
  # 960 -1.94 percent. The two effective Global factors at Temperate say why:
  # cattle fall on both (weighted MCF 7.310 -> 6.489 percent, weighted EF3
  # 0.00730 -> 0.006945), while sheep gain on the MCF (0.470 -> 1.600
  # percent, 32 percent of their manure moving from pasture to solid storage)
  # and lose less on the EF3 (0.0100 -> 0.0084).
  #
  # Since whep#1137 the pasture stream is priced at the Bo 0.19 the 2019
  # Refinement pairs with its pasture MCF. Against `pasture_bo = "species"`
  # that moves cattle 961 +0.018 percent (1927087071.86), cattle 960
  # -0.089 percent (457178064.89) and leaves sheep 976, already at Bo 0.19,
  # unchanged.
  #
  # Since whep#1245 indirect manure N2O reads the 2019 Table 11.3 EF5 (0.011)
  # and FracLEACH-(H) (0.24). Against the 2006 edition, whose totals are
  # 2221967275.00, 1576986611.56 and 483461873.99, the sector totals rose by
  # 0.402, 0.405 and 0.340 percent, to 2230894782.40, 1583378815.26 and
  # 485105249.78.
  #
  # Since whep#1365 indirect manure N2O weights the Table 10.22 FracGasMS and
  # FracLeachMS over each species' manure-management split, with pasture N at
  # the Ch 11 FracGASM 0.21. Against the single-fraction form the sector
  # totals moved by +0.041, -0.996 and -0.548 percent.
  #
  # Since whep#601 direct manure N2O reads the 2019 Table 10.21 (Updated) EF3
  # (pasture from Ch 11 Table 11.1 (Updated); liquid slurry half crusted,
  # 0.0025). Tier 2 enteric CH4 reads no Tier 1 factor for these three
  # species, so `enteric_ef_source` does not reach them; against
  # `ef3_source = "as_shipped"` the sector totals move -0.503, -3.304 and
  # -0.428 percent.
  #
  # whep#1440 (mature cohorts take no growth; only mature females a pregnancy
  # rate) moved these from 2220589160.23, 1515811583.16 and 480383184.58.
  #
  # Since whep#1127 the dairy herd is its milking cows, so cattle 960 rises
  # 16.148 percent against `method_cohorts = "uniform"`.
  expected <- tibble::tribble(
    ~polity_code, ~item_cbs_code, ~impact_u,
    "AUS-1901-2025", 961L, 1918532601.2425814,
    "AUS-1901-2025", 976L, 1117107224.3320262,
    "IND-1949-2025", 960L, 525366879.67101061
  )
  tier2 <- suppressWarnings(
    whep::build_livestock_ghg_extension(
      tier = 2,
      method_diet = "uniform_medium",
      data = list(primary_prod = .ghg_prod_fixture())
    )
  )

  testthat::expect_equal(
    dplyr::arrange(
      dplyr::select(tier2, polity_code, item_cbs_code, impact_u),
      polity_code,
      item_cbs_code
    ),
    dplyr::arrange(expected, polity_code, item_cbs_code)
  )
  testthat::expect_true(all(
    tier2$method_manure_ch4 ==
      paste(
        "IPCC_2019_Tier2; climate_assumed_temperate; mcf_ipcc_2019;",
        "pasture_bo_paired"
      )
  ))
  testthat::expect_true(all(
    tier2$method_mms == "gleam_2_0/regional_default"
  ))
})

testthat::test_that("assumed_climate_zone reaches the manure kernel", {
  # The point of #1029: an option handed to the extension must change what the
  # kernel computes, not just be accepted. The climate zone sets the methane
  # conversion factor, so Cool <= Temperate <= Warm sector by sector -- a
  # passthrough that silently dropped `options` would leave all three equal.
  #
  # The bound is not strict under the default `mcf_source = "ipcc_2019"`:
  # the Refinement gives pasture/range/paddock a single 0.47 percent for every
  # zone, so a species that is 100 percent pasture has a climate-invariant
  # manure MCF and its sector is equal across all three. Which species those
  # are depends on `mms_shares`, so the invariance is asserted below at the
  # half that makes sheep (sector 976) one of them. At least one strict
  # increase is asserted here too, to keep the test able to fail on a dropped
  # passthrough.
  run_zone <- function(zone) {
    suppressWarnings(
      whep::build_livestock_ghg_extension(
        tier = 2,
        method_diet = "uniform_medium",
        options = list(assumed_climate_zone = zone),
        data = list(primary_prod = .ghg_prod_fixture())
      )
    ) |>
      dplyr::arrange(polity_code, item_cbs_code)
  }
  cool <- run_zone("Cool")
  temperate <- run_zone("Temperate")
  warm <- run_zone("Warm")

  testthat::expect_true(all(cool$impact_u <= temperate$impact_u))
  testthat::expect_true(all(temperate$impact_u <= warm$impact_u))
  testthat::expect_true(any(cool$impact_u < temperate$impact_u))
  testthat::expect_true(any(temperate$impact_u < warm$impact_u))
  # The pasture-only sector is the one the Refinement makes zone-invariant.
  # Sheep are 100 percent pasture in the placeholder half only; the GLEAM 2.0
  # ingest gives them 68 percent pasture and 32 percent solid storage, whose
  # MCF is zone-dependent in every edition, so under the default half the
  # sector does vary. Both are asserted, so neither the MCF edition nor the
  # table half can change without this test saying which one moved.
  sheep <- function(x) x$impact_u[x$item_cbs_code == 976L]
  zone_run <- function(zone, ...) {
    suppressWarnings(
      whep::build_livestock_ghg_extension(
        tier = 2,
        method_diet = "uniform_medium",
        options = c(list(assumed_climate_zone = zone), list(...)),
        data = list(primary_prod = .ghg_prod_fixture())
      )
    ) |>
      dplyr::arrange(polity_code, item_cbs_code)
  }
  placeholder_zone <- function(zone) {
    zone_run(zone, mms_shares = "placeholder")
  }
  testthat::expect_equal(
    sheep(placeholder_zone("Cool")),
    sheep(placeholder_zone("Warm"))
  )
  testthat::expect_false(isTRUE(all.equal(sheep(cool), sheep(warm))))
  # Under the shipped MCF table it varied in that half too, so the invariance
  # above is the edition talking, not the split.
  testthat::expect_false(isTRUE(all.equal(
    sheep(zone_run(
      "Cool",
      mms_shares = "placeholder",
      mcf_source = "as_shipped"
    )),
    sheep(zone_run(
      "Warm",
      mms_shares = "placeholder",
      mcf_source = "as_shipped"
    ))
  )))
  testthat::expect_true(all(
    warm$method_manure_ch4 ==
      "IPCC_2019_Tier2; climate_assumed_warm; mcf_ipcc_2019; pasture_bo_paired"
  ))
  testthat::expect_true(all(
    cool$method_manure_ch4 ==
      "IPCC_2019_Tier2; climate_assumed_cool; mcf_ipcc_2019; pasture_bo_paired"
  ))
  # Temperate is the default, so asking for it explicitly changes nothing.
  default <- suppressWarnings(
    whep::build_livestock_ghg_extension(
      tier = 2,
      method_diet = "uniform_medium",
      data = list(primary_prod = .ghg_prod_fixture())
    )
  ) |>
    dplyr::arrange(polity_code, item_cbs_code)
  testthat::expect_equal(temperate, default)
})

testthat::test_that("mms_region reaches the manure kernel", {
  # `method_mms` is stamped inside the kernel's MMS resolver, so the flip can
  # only happen if the option travelled the whole way down. The shipped
  # `regional_mms_distribution` gives these species the same split in every
  # region, so the emission totals are unmoved here; the recorded method is
  # what says which split was taken.
  default <- whep::build_livestock_ghg_extension(
    data = list(primary_prod = .ghg_prod_fixture())
  )
  global <- whep::build_livestock_ghg_extension(
    options = list(mms_region = "global"),
    data = list(primary_prod = .ghg_prod_fixture())
  )

  testthat::expect_true(all(default$method_mms == "gleam_2_0/region_specific"))
  testthat::expect_true(all(global$method_mms == "gleam_2_0/regional_default"))
})

testthat::test_that("an unknown option aborts before the production read", {
  testthat::local_mocked_bindings(
    get_primary_production = function(...) {
      cli::cli_abort("The reader must not be reached.")
    }
  )

  testthat::expect_error(
    whep::build_livestock_ghg_extension(options = list(mms_regoin = "global")),
    class = "whep_manure_options"
  )
})

# whep#1136: the fixture above is a tibble, but a year-scoped
# `get_primary_production()` returns a data.table, so this is the shape the
# real chain supplies. Tier 2 aborted inside `.ensure_production_cols()` and
# Tier 1 inside `ensure_columns()`, both on the class rather than on the data,
# so neither tier could be run from its own entry point.
testthat::test_that("a data.table primary_prod builds the same extension", {
  tier1_dt <- whep::build_livestock_ghg_extension(
    tier = 1,
    data = list(primary_prod = data.table::as.data.table(.ghg_prod_fixture()))
  )
  tier1_tbl <- whep::build_livestock_ghg_extension(
    tier = 1,
    data = list(primary_prod = .ghg_prod_fixture())
  )

  testthat::expect_true(tibble::is_tibble(tier1_dt))
  testthat::expect_equal(tier1_dt, tier1_tbl)

  tier2_dt <- suppressWarnings(
    whep::build_livestock_ghg_extension(
      tier = 2,
      method_diet = "uniform_medium",
      data = list(primary_prod = data.table::as.data.table(.ghg_prod_fixture()))
    )
  )
  tier2_tbl <- suppressWarnings(
    whep::build_livestock_ghg_extension(
      tier = 2,
      method_diet = "uniform_medium",
      data = list(primary_prod = .ghg_prod_fixture())
    )
  )

  testthat::expect_true(tibble::is_tibble(tier2_dt))
  testthat::expect_equal(tier2_dt, tier2_tbl)
  testthat::expect_gt(nrow(tier2_dt), 0L)
})

testthat::test_that("build_livestock_ghg_extension normalises Boundary-1 area_code input to polity_code", {
  # Area 10 = AUS-1901-2025, Area 100 = IND-1949-2025. Boundary-1 area_code
  # input resolves to native polity_code with identical emissions and no
  # area_code column on output.
  area_map <- c("AUS-1901-2025" = 10L, "IND-1949-2025" = 100L)
  pol_prod <- .ghg_prod_fixture()
  area_prod <- pol_prod |>
    dplyr::mutate(area_code = unname(area_map[.data$polity_code])) |>
    dplyr::select(-"polity_code")

  ext_area <- whep::build_livestock_ghg_extension(
    tier = 1,
    data = list(primary_prod = area_prod)
  ) |>
    dplyr::arrange(.data$polity_code, .data$item_cbs_code)

  ext_pol <- whep::build_livestock_ghg_extension(
    tier = 1,
    data = list(primary_prod = pol_prod)
  ) |>
    dplyr::arrange(.data$polity_code, .data$item_cbs_code)

  testthat::expect_false("area_code" %in% names(ext_pol))
  testthat::expect_false("area_code" %in% names(ext_area))
  testthat::expect_true("polity_code" %in% names(ext_pol))
  testthat::expect_equal(ext_pol$polity_code, ext_area$polity_code)
  testthat::expect_equal(ext_pol$item_cbs_code, ext_area$item_cbs_code)
  testthat::expect_equal(ext_pol$impact_u, ext_area$impact_u, tolerance = 1e-6)
})

testthat::test_that("build_livestock_ghg_extension Tier 2 pure polity_code matches Boundary-1 inputs with yields", {
  # Multi-polity heads + milk & meat t_head yields, zero area_code column.
  pol_prod <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~unit,    ~value,  ~live_anim_code, ~item_prod_code,
    2000L, "AUS-1901-2025", 961L,           "heads",  1000000, NA_character_,   "961",
    2000L, "AUS-1901-2025", 961L,           "t_head", 0.25,    "961",           "867",
    2000L, "IND-1949-2025", 960L,           "heads",  300000,  NA_character_,   "960",
    2000L, "IND-1949-2025", 960L,           "t_head", 1.8,     "960",           "882",
    2000L, "IND-1949-2025", 961L,           "heads",  500000,  NA_character_,   "961",
    2000L, "IND-1949-2025", 961L,           "t_head", 0.14,    "961",           "867"
  )
  area_map <- c("AUS-1901-2025" = 10L, "IND-1949-2025" = 100L)
  area_prod <- pol_prod |>
    dplyr::mutate(area_code = unname(area_map[.data$polity_code])) |>
    dplyr::select(-"polity_code")

  t2_area <- suppressWarnings(
    whep::build_livestock_ghg_extension(
      tier = 2,
      method_diet = "uniform_medium",
      data = list(primary_prod = area_prod)
    )
  ) |>
    dplyr::arrange(.data$polity_code, .data$item_cbs_code)

  t2_pol <- suppressWarnings(
    whep::build_livestock_ghg_extension(
      tier = 2,
      method_diet = "uniform_medium",
      data = list(primary_prod = pol_prod)
    )
  ) |>
    dplyr::arrange(.data$polity_code, .data$item_cbs_code)

  testthat::expect_false("area_code" %in% names(t2_pol))
  testthat::expect_false("area_code" %in% names(t2_area))
  testthat::expect_equal(t2_pol$polity_code, t2_area$polity_code)
  testthat::expect_equal(t2_pol$item_cbs_code, t2_area$item_cbs_code)
  testthat::expect_equal(t2_pol$impact_u, t2_area$impact_u, tolerance = 1e-6)

  # Boundary-1 reporting_polity_code-only input resolves cleanly.
  rep_prod <- dplyr::rename(pol_prod, reporting_polity_code = "polity_code")
  t1_rep <- whep::build_livestock_ghg_extension(
    tier = 1,
    data = list(primary_prod = rep_prod)
  ) |>
    dplyr::arrange(.data$polity_code, .data$item_cbs_code)
  t1_pol <- whep::build_livestock_ghg_extension(
    tier = 1,
    data = list(primary_prod = pol_prod)
  ) |>
    dplyr::arrange(.data$polity_code, .data$item_cbs_code)
  testthat::expect_false("area_code" %in% names(t1_rep))
  testthat::expect_equal(t1_rep$impact_u, t1_pol$impact_u, tolerance = 1e-12)
})

testthat::test_that(".ghg_co2e_extension collapses mixed, partial-NA, and all-NA method labels", {
  emissions <- tibble::tribble(
    ~year, ~polity_code, ~item_cbs_code, ~enteric_ch4_tier2,
    ~manure_ch4_tier2, ~manure_n2o_total, ~method_mms, ~method_manure_ch4,
    2000L, "AUS-1901-2025", 961L, 10, 2, 1, "Z_mms", "Tier2",
    2000L, "AUS-1901-2025", 961L, 5, 1, 0.5, "A_mms", "Tier1",
    2000L, "AUS-1901-2025", 961L, 2, 0, 0, NA_character_, "Tier2",
    2000L, "AUS-1901-2025", 976L, 8, 1, 0.2, NA_character_, "Tier1",
    2000L, "AUS-1901-2025", 976L, 4, 1, 0.1, "Only_mms", NA_character_,
    2000L, "AUS-1901-2025", 1016L, 3, 1, 0.1, NA_character_, NA_character_
  )
  out <- whep:::.ghg_co2e_extension(
    emissions,
    tier = 2L,
    gwp = "ar6",
    method_diet = "uniform_medium"
  )
  testthat::expect_equal(out$item_cbs_code, c(961L, 976L, 1016L))
  testthat::expect_equal(
    out$method_mms,
    c("A_mms|Z_mms", "Only_mms", NA_character_)
  )
  testthat::expect_equal(
    out$method_manure_ch4,
    c("Tier1|Tier2", "Tier1", NA_character_)
  )

  all_na <- dplyr::mutate(emissions, enteric_ch4_tier2 = NA_real_)
  empty_out <- suppressWarnings(
    whep:::.ghg_co2e_extension(all_na, tier = 2L, gwp = "ar6")
  )
  testthat::expect_equal(nrow(empty_out), 0L)
  testthat::expect_named(
    empty_out,
    c(
      "year",
      "polity_code",
      "item_cbs_code",
      "impact_u",
      "method_ghg",
      "method_mms",
      "method_manure_ch4"
    )
  )
})
