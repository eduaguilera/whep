# test_livestock_manure.R ------------------------------------------------------

# .calc_manure_ch4_tier1 --------------------------------------------------------

testthat::test_that("Manure Tier 1 returns expected columns", {
  testthat::skip_if_not_installed("pointblank")
  result <- tier1_fixture() |>
    whep:::.calc_manure_ch4_tier1()

  result |>
    pointblank::expect_col_exists(
      c("manure_ef_kgch4", "manure_ch4_tier1")
    )
})

testthat::test_that("Manure Tier 1 EFs match IPCC tables", {
  result <- tibble::tribble(
    ~species,       ~heads,
    "Dairy Cattle",   1,
    "Sheep",          1,
    "Horses",         1
  ) |>
    whep:::.calc_manure_ch4_tier1()

  efs <- result |> dplyr::pull(manure_ef_kgch4)
  # Dairy (Global): 36, Sheep: 0.19, Horses: 1.64
  testthat::expect_equal(efs, c(36, 0.19, 1.64))
})

testthat::test_that("Manure Tier 1 Swine subcategory aggregation", {
  result <- single_tier1_fixture("Swine", 1) |>
    whep:::.calc_manure_ch4_tier1()

  ef <- result |> dplyr::pull(manure_ef_kgch4)
  # Average of Market (6) and Breeding (6)
  testthat::expect_equal(ef, 6)
})

testthat::test_that("Manure Tier 1 Poultry exact subcategory match", {
  result <- single_tier1_fixture(
    "Poultry - Broilers",
    1
  ) |>
    whep:::.calc_manure_ch4_tier1()

  ef <- result |> dplyr::pull(manure_ef_kgch4)
  # Exact match: Poultry - Broilers = 0.02
  testthat::expect_equal(ef, 0.02)
})

testthat::test_that("Manure Tier 1 all species non-NA", {
  testthat::skip_if_not_installed("pointblank")
  all_species <- tibble::tibble(
    species = c(
      "Dairy Cattle",
      "Beef Cattle",
      "Buffalo",
      "Sheep",
      "Goats",
      "Swine",
      "Horses",
      "Camels",
      "Mules and Asses"
    ),
    heads = rep(1, 9)
  )
  result <- all_species |>
    whep:::.calc_manure_ch4_tier1()

  result |>
    pointblank::expect_col_vals_not_null("manure_ef_kgch4")
})

testthat::test_that("Manure Tier 1 uses regional EF when iso3 is supplied", {
  result <- tibble::tribble(
    ~species, ~heads, ~iso3,
    "Dairy Cattle", 1, "DEU"
  ) |>
    whep:::.calc_manure_ch4_tier1()

  ef <- result |> dplyr::pull(manure_ef_kgch4)
  # DEU -> Western Europe dairy cattle, climate-averaged: mean(31, 39) = 35.
  # The Global fallback would instead give 36.
  testthat::expect_equal(ef, 35)
  testthat::expect_false("region" %in% names(result))
})

# .calc_manure_ch4_tier2 --------------------------------------------------------

testthat::test_that("Manure Tier 2 returns expected columns", {
  testthat::skip_if_not_installed("pointblank")
  result <- dairy_tier2_fixture() |>
    estimate_energy_demand() |>
    whep:::.calc_manure_ch4_tier2()

  result |>
    pointblank::expect_col_exists(
      c(
        "volatile_solids",
        "methane_potential",
        "weighted_mcf",
        "manure_ch4_per_head",
        "manure_ch4_tier2"
      )
    )
})

testthat::test_that("Manure Tier 2 CH4 is reasonable for dairy", {
  result <- dairy_tier2_fixture() |>
    estimate_energy_demand() |>
    whep:::.calc_manure_ch4_tier2()

  per_head <- result |> dplyr::pull(manure_ch4_per_head)
  # Typical range: 5-50 kg CH4/head/yr
  testthat::expect_gt(per_head, 1)
  testthat::expect_lt(per_head, 100)
})

testthat::test_that("VS is positive", {
  result <- dairy_tier2_fixture() |>
    estimate_energy_demand() |>
    whep:::.calc_manure_ch4_tier2()

  vs <- result |> dplyr::pull(volatile_solids)
  testthat::expect_gt(vs, 0)
})

# .calc_manure_n2o --------------------------------------------------------------

testthat::test_that("N2O calculation returns expected columns", {
  testthat::skip_if_not_installed("pointblank")
  result <- dairy_tier2_fixture() |>
    estimate_energy_demand() |>
    whep:::.calc_manure_n2o()

  result |>
    pointblank::expect_col_exists(
      c(
        "n_excretion",
        "manure_n2o_direct",
        "manure_n2o_indirect",
        "manure_n2o_total"
      )
    )
})

testthat::test_that("N2O total = direct + indirect", {
  result <- dairy_tier2_fixture() |>
    estimate_energy_demand() |>
    whep:::.calc_manure_n2o()

  direct <- result |> dplyr::pull(manure_n2o_direct)
  indirect <- result |> dplyr::pull(manure_n2o_indirect)
  total <- result |> dplyr::pull(manure_n2o_total)

  testthat::expect_equal(total, direct + indirect)
})

testthat::test_that("Nex is positive for dairy cattle", {
  result <- dairy_tier2_fixture() |>
    estimate_energy_demand() |>
    whep:::.calc_manure_n2o()

  nex <- result |> dplyr::pull(n_excretion)
  testthat::expect_gt(nex, 0)
})

testthat::test_that("Nex is annualized (kgN/head/yr)", {
  result <- dairy_tier2_fixture() |>
    estimate_energy_demand() |>
    whep:::.calc_manure_n2o()

  nex <- result |> dplyr::pull(n_excretion)
  # IPCC Table 10.19: N. America dairy ~100-140 kgN/head/yr.
  testthat::expect_gt(nex, 50)
  testthat::expect_lt(nex, 200)
})

testthat::test_that("Manure Tier 2 scales cohort rows by cohort_heads", {
  # Regression for #106: like enteric CH4, manure CH4 and N2O totals must scale
  # by the cohort's own head count, not the national `heads` each expanded row
  # still carries.
  result <- tibble::tibble(
    species = "Cattle, dairy",
    heads = 1000,
    iso3 = "DEU",
    milk_yield_kg_day = 20,
    diet_quality = "High"
  ) |>
    whep::calculate_cohorts_systems() |>
    whep::estimate_energy_demand() |>
    whep:::.calc_manure_ch4_tier2() |>
    whep:::.calc_manure_n2o()

  testthat::expect_equal(
    result$manure_ch4_tier2,
    result$cohort_heads * result$manure_ch4_per_head
  )
  # Aggregated to the herd, manure N2O stays in a realistic per-head range; it
  # was inflated by the cohort count (~11x) when scaled by national heads.
  per_head_n2o <- sum(result$manure_n2o_total) / 1000
  testthat::expect_gt(per_head_n2o, 0.5)
  testthat::expect_lt(per_head_n2o, 10)
})

testthat::test_that("Manure Tier 1 Buffalo uses Table 10.15 EF", {
  result <- single_tier1_fixture("Buffalo", 1) |>
    whep:::.calc_manure_ch4_tier1()

  ef <- result |> dplyr::pull(manure_ef_kgch4)
  # IPCC Table 10.15: Buffalo = 2
  testthat::expect_equal(ef, 2)
})

# .calc_volatile_solids ---------------------------------------------------------

testthat::test_that("Volatile solids match IPCC 2019 Eq 10.24 (#160)", {
  # Eq 10.24: VS = GE * [(1 - DE/100) + UE] * (1 - ASH/100) / 18.45.
  # UE (urinary energy fraction of GE) is additive, not scaled by DE.
  # GE = 200, DE = 65 %, UE = 0.04, ASH = 8 % (Cattle), factor = 18.45:
  #   200 * (0.35 + 0.04) * 0.92 / 18.45 = 3.889431.
  result <- tibble::tribble(
    ~species,       ~species_gen, ~gross_energy, ~de_percent,
    "Dairy Cattle", "Cattle",     200,           65
  ) |>
    whep:::.calc_volatile_solids()

  expected <- 200 * (1 - 65 / 100 + 0.04) * (1 - 8 / 100) / 18.45
  testthat::expect_equal(result$volatile_solids, expected)
  testthat::expect_equal(result$volatile_solids, 3.889431, tolerance = 1e-6)
  # The pre-fix formula scaled UE by DE, giving ~3.7503; guard against it.
  buggy <- 200 * (1 - 65 / 100 + 0.04 * 65 / 100) * (1 - 8 / 100) / 18.45
  testthat::expect_false(isTRUE(all.equal(result$volatile_solids, buggy)))
})

# .calc_weighted_mcf ------------------------------------------------------------

testthat::test_that("Weighted MCF falls back to Global MMS mix (#201)", {
  # A region with no rows for that species in regional_mms_distribution must
  # use the species Global distribution, not the flat 2% default. Since the
  # GLEAM 2.0 ingest (whep#958) covers all nine region labels for cattle, the
  # gap has to be found in a species the source leaves one for: Tab. 4.5 and
  # 4.6 publish no Oceania column for either buffalo herd.
  # Global buffalo mix x Temperate MCF, at the default mcf_source of
  # ipcc_2019 (2019 Refinement Table 10.17 Updated):
  #   0.2155*0.5 + 0.2137*39.0 + 0.2000*0.47 + 0.3707*4.0 = 10.0203 %.
  result <- tibble::tribble(
    ~species_gen, ~region,   ~climate_zone,
    "Buffalo",    "Oceania", "Temperate"
  ) |>
    whep:::.calc_weighted_mcf()

  testthat::expect_equal(result$weighted_mcf, 0.1002032, tolerance = 1e-6)
  # Must not collapse to the flat 2% (0.02) default.
  testthat::expect_false(isTRUE(all.equal(result$weighted_mcf, 0.02)))
})

# .calc_direct_n2o --------------------------------------------------------------

testthat::test_that("Direct N2O falls back to Global MMS mix (#201)", {
  # A region without region-specific MMS rows must reuse the Global
  # distribution, giving the same weighted EF3 as an explicit "Global" region,
  # not the flat pasture default (EF3 = 0.005). Buffalo in Oceania is the gap
  # the GLEAM 2.0 ingest leaves; cattle now have all nine labels.
  base <- tibble::tribble(
    ~species_gen, ~n_excretion, ~heads,
    "Buffalo",    100,          10
  )

  africa <- base |>
    dplyr::mutate(region = "Oceania") |>
    whep:::.calc_direct_n2o() |>
    dplyr::pull(manure_n2o_direct)
  global <- base |>
    dplyr::mutate(region = "Global") |>
    whep:::.calc_direct_n2o() |>
    dplyr::pull(manure_n2o_direct)

  testthat::expect_equal(africa, global)
  flat_default <- 10 * 100 * 0.005 * (44 / 28)
  testthat::expect_false(isTRUE(all.equal(africa, flat_default)))
})

testthat::test_that(".calc_weighted_mcf reaches the Latin America MMS mix, not the Global default", {
  # Regression for #174: regional_mms_distribution previously used region
  # label "Latin America and Caribbean", which never matched the "Latin
  # America" region produced by .add_ipcc_region(). The four LAC-specific
  # rows were dead data, and every Latin American row silently fell back to
  # region == NA handling (coalesce to a flat MCF of 2.0%).
  data <- tibble::tribble(
    ~species_gen, ~region,          ~method_manure_ch4,
    "Cattle",      "Latin America", "x",
    "Cattle",      "Global",        "x"
  )

  result <- whep:::.calc_weighted_mcf(data)

  lac_mcf <- result |>
    dplyr::filter(region == "Latin America") |>
    dplyr::pull(weighted_mcf)
  global_mcf <- result |>
    dplyr::filter(region == "Global") |>
    dplyr::pull(weighted_mcf)

  # Both must resolve to the real regional_mms_distribution mix (not the
  # coalesce() fallback of mcf = 2.0/fraction = 1.0, which would give 0.02),
  # and Latin America's MMS mix must differ from the Global default mix.
  testthat::expect_false(isTRUE(all.equal(lac_mcf, 0.02)))
  testthat::expect_false(isTRUE(all.equal(lac_mcf, global_mcf)))
})

testthat::test_that("regional_mms_distribution region labels match the IPCC region vocabulary", {
  # Regression for #174: a referential check that every non-Global region in
  # regional_mms_distribution is a region .add_ipcc_region() can actually
  # produce (catches the whole "hardcoded label that never joins" class).
  valid_regions <- c(
    "North America",
    "Eastern Europe",
    "Western Europe",
    "Middle East",
    "Asia",
    "Oceania",
    "Indian Subcontinent",
    "Latin America",
    "Africa"
  )

  present_regions <- regional_mms_distribution |>
    dplyr::filter(region != "Global") |>
    dplyr::pull(region) |>
    unique()

  testthat::expect_true(all(present_regions %in% valid_regions))
})

testthat::test_that(".join_bo gives Camels their own Bo, distinct from Buffalo", {
  # Regression for #251: Camels previously copied Buffalo's Bo (0.10).
  # IPCC 2019 Refinement Table 10.16a: Camels = 0.26, Buffalo = 0.10.
  data <- tibble::tribble(
    ~species,   ~species_gen,
    "Camels",   "Camels",
    "Buffalo",  "Buffalo"
  )

  result <- whep:::.join_bo(data)

  camel_bo <- result |>
    dplyr::filter(species == "Camels") |>
    dplyr::pull(methane_potential)
  buffalo_bo <- result |>
    dplyr::filter(species == "Buffalo") |>
    dplyr::pull(methane_potential)

  testthat::expect_equal(camel_bo, 0.26)
  testthat::expect_equal(buffalo_bo, 0.10)
  testthat::expect_false(isTRUE(all.equal(camel_bo, buffalo_bo)))
})

# EF3 vocabulary and the silent 0.005 default (#950) ---------------------------

testthat::test_that("Global poultry direct N2O uses the litter EF3 (#950)", {
  result <- tibble::tribble(
    ~species_gen, ~n_excretion, ~heads, ~region,
    "Poultry",    1,            1,      "Global"
  ) |>
    whep:::.calc_direct_n2o(list(ef3_source = "as_shipped"))

  # ipcc_2019_n2o_ef_direct carries no "Poultry Manure" row, so the label-only
  # join left the poultry-manure share of the split on the 0.005 "Other"
  # coalesce default and the weighted EF3 came out a flat 0.005. Resolved
  # through .manure_ef3() the deep-litter row applies instead. Under the GLEAM
  # 2.0 Global poultry split (Tab. 4.11, layer / broiler / backyard averaged)
  # that gives a weighted EF3 of 0.004526 on the as-shipped EF3 (the 2019
  # edition is locked in the tests of `ef3_source` below).
  testthat::expect_equal(
    result$manure_n2o_direct,
    0.004526109375 * (44 / 28),
    tolerance = 1e-8
  )
  testthat::expect_false(
    isTRUE(all.equal(result$manure_n2o_direct, 0.005 * (44 / 28)))
  )
})

testthat::test_that("every shipped MMS label resolves an EF3 and an MCF (#950)", {
  # Referential invariant, the check that would have caught #950: every label
  # regional_mms_distribution can hand the manure engine must resolve both a
  # direct-N2O EF3 and a methane conversion factor in all three IPCC zones.
  labels <- unique(whep::regional_mms_distribution$mms_type)

  testthat::expect_equal(
    sort(intersect(labels, whep:::.manure_ef3()$mms_type)),
    sort(labels)
  )

  grid <- tidyr::expand_grid(
    mms_type = labels,
    climate_zone = c("Cool", "Temperate", "Warm")
  )
  matched <- dplyr::semi_join(
    grid,
    whep::climate_mcf,
    by = c("mms_type", "climate_zone")
  )
  testthat::expect_equal(nrow(matched), nrow(grid))
})

testthat::test_that("an MMS label with no EF3 aborts instead of taking 0.005", {
  testthat::local_mocked_bindings(
    .mms_global_shares = function(shares = "gleam_2_0") {
      tibble::tribble(
        ~species, ~mms_type,          ~fraction,
        "Cattle", "Composting - Bin", 1
      )
    },
    .package = "whep"
  )
  data <- tibble::tribble(
    ~species_gen, ~n_excretion, ~heads,
    "Cattle",     1,            1
  )

  testthat::expect_error(
    whep:::.calc_direct_n2o(data),
    class = "whep_missing_ef3"
  )
})

testthat::test_that("an MMS label with no MCF row aborts instead of taking 2%", {
  # "Anaerobic Digester" exists in climate_mcf only with climate_zone "All",
  # so a Temperate lookup misses it and used to coalesce to a flat 2.0 percent.
  testthat::local_mocked_bindings(
    .mms_global_shares = function(shares = "gleam_2_0") {
      tibble::tribble(
        ~species, ~mms_type,            ~fraction,
        "Cattle", "Anaerobic Digester", 1
      )
    },
    .package = "whep"
  )
  data <- tibble::tribble(
    ~species_gen, ~method_manure_ch4,
    "Cattle",     "IPCC_2019_Tier2"
  )

  testthat::expect_error(
    whep:::.calc_weighted_mcf(data),
    class = "whep_missing_mcf"
  )
})

testthat::test_that("a species with no MMS distribution aborts", {
  data <- tibble::tribble(
    ~species_gen, ~n_excretion, ~heads,
    "Rabbits",    1,            1
  )

  testthat::expect_error(
    whep:::.calc_direct_n2o(data),
    class = "whep_missing_mms_species"
  )
})

# Tier 2 region and climate zone (#949) ----------------------------------------

testthat::test_that("Tier 2 manure resolves the IPCC region on request (#949)", {
  data <- tibble::tibble(
    species = "Cattle, dairy",
    heads = 1000,
    iso3 = "USA",
    milk_yield_kg_day = 20,
    diet_quality = "High"
  ) |>
    whep::calculate_cohorts_systems()

  default <- whep::calculate_manure_emissions(data, tier = 2)
  regional <- whep::calculate_manure_emissions(
    data,
    tier = 2,
    options = list(mms_region = "resolve")
  )

  testthat::expect_false("region" %in% names(default))
  testthat::expect_equal(unique(regional$region), "North America")
  # Global cattle mix under the GLEAM 2.0 ingest, weighted by the Temperate
  # MCFs of the default mcf_source of ipcc_2019: shares 0.4435 pasture,
  # 0.4469 solid storage, 0.0845 liquid slurry, 0.0160 lagoon and 0.0090
  # daily spread, against MCFs of 0.47, 4.0, 39.0, 74.5 and 0.5 percent, give
  # 6.4894 percent.
  # North America's shares are 0.275, 0.405, 0.135, 0.135 and 0.05 over the
  # same five systems, giving 17.09675 percent.
  testthat::expect_equal(
    unique(default$weighted_mcf),
    0.064894367234,
    tolerance = 1e-9
  )
  testthat::expect_equal(unique(regional$weighted_mcf), 0.1709675)
  testthat::expect_equal(
    unique(default$method_mms),
    "gleam_2_0/regional_default"
  )
  testthat::expect_equal(
    unique(regional$method_mms),
    "gleam_2_0/region_specific"
  )
})

testthat::test_that("mms_shares selects the table half the engine weights", {
  # whep#958: the manure engines default to the GLEAM 2.0 ingest and keep the
  # unsourced placeholder selectable. Both effective factors must move with
  # the option, and an unknown name must abort.
  data <- tibble::tribble(
    ~species_gen, ~region,  ~climate_zone, ~n_excretion, ~heads,
    "Cattle",     "Global", "Temperate",   100,          10
  )

  gleam <- whep:::.calc_weighted_mcf(data)
  old <- whep:::.calc_weighted_mcf(
    data,
    options = list(mms_shares = "placeholder")
  )
  # Both at the default mcf_source of ipcc_2019, Temperate. The GLEAM 2.0
  # split is the five-system mix above; the placeholder's is
  #   0.50*0.47 + 0.30*4.0 + 0.15*39.0 + 0.05*0.5 = 7.31 percent.
  testthat::expect_equal(
    gleam$weighted_mcf,
    0.064894367234,
    tolerance = 1e-9
  )
  testthat::expect_equal(old$weighted_mcf, 0.0731)

  # EF3 held at the as-shipped edition, so only the MMS split moves.
  shipped_ef3 <- list(ef3_source = "as_shipped")
  gleam_n2o <- whep:::.calc_direct_n2o(data, shipped_ef3)$manure_n2o_direct
  old_n2o <- whep:::.calc_direct_n2o(
    data,
    options = c(shipped_ef3, list(mms_shares = "placeholder"))
  )$manure_n2o_direct
  testthat::expect_equal(
    gleam_n2o,
    1000 * 0.00694502 * (44 / 28),
    tolerance = 1e-6
  )
  testthat::expect_equal(old_n2o, 1000 * 0.0073 * (44 / 28))

  # The half is recorded, not only applied: `method_mms` names it before the
  # keying, the same string `split_manure_management()` stamps, so a frame
  # cannot reach the extension output saying how it was keyed while staying
  # silent about which table it was keyed into.
  testthat::expect_equal(
    unique(whep:::.calc_direct_n2o(data)$method_mms),
    "gleam_2_0/region_specific"
  )
  testthat::expect_equal(
    unique(
      whep:::.calc_direct_n2o(
        data,
        options = list(mms_shares = "placeholder")
      )$method_mms
    ),
    "placeholder/region_specific"
  )

  testthat::expect_error(
    whep::calculate_manure_emissions(
      single_tier1_fixture(),
      tier = 1,
      options = list(mms_shares = "gleam_3_0")
    ),
    "mms_shares"
  )
})

testthat::test_that("a region request with no area key warns and is recorded", {
  data <- dairy_tier2_fixture()

  testthat::expect_warning(
    out <- whep::calculate_manure_emissions(
      data,
      tier = 2,
      options = list(mms_region = "resolve")
    ),
    class = "whep_no_region_key"
  )
  testthat::expect_false("region" %in% names(out))
  testthat::expect_equal(unique(out$method_mms), "gleam_2_0/regional_default")
})

testthat::test_that("mms_region 'global' ignores a region column", {
  base <- tibble::tribble(
    ~species_gen, ~n_excretion, ~heads, ~region,
    "Cattle",     100,          10,     "North America"
  )

  regional <- whep:::.calc_direct_n2o(base)
  forced <- whep:::.calc_direct_n2o(base, options = list(mms_region = "global"))
  global <- base |>
    dplyr::mutate(region = "Global") |>
    whep:::.calc_direct_n2o()

  testthat::expect_equal(forced$manure_n2o_direct, global$manure_n2o_direct)
  testthat::expect_false(
    isTRUE(all.equal(regional$manure_n2o_direct, global$manure_n2o_direct))
  )
  testthat::expect_equal(
    unique(forced$method_mms),
    "gleam_2_0/regional_default"
  )
})

testthat::test_that("the assumed climate zone is selectable and recorded", {
  data <- tibble::tribble(
    ~species_gen, ~method_manure_ch4,
    "Cattle",     "IPCC_2019_Tier2"
  )

  warm <- whep:::.calc_weighted_mcf(
    data,
    options = list(assumed_climate_zone = "Warm")
  )
  cool <- whep:::.calc_weighted_mcf(
    data,
    options = list(assumed_climate_zone = "Cool")
  )

  # Global cattle mix (GLEAM 2.0 ingest) over the same five systems as above,
  # at the default mcf_source of ipcc_2019. Warm MCFs of 0.47, 5.0, 70.5,
  # 79.0 and 1.0 percent give 9.6756 percent; Cool MCFs of 0.47, 2.0, 18.75,
  # 56.5 and 0.1 percent give 3.5922 percent.
  testthat::expect_equal(warm$weighted_mcf, 0.096755978175, tolerance = 1e-9)
  testthat::expect_equal(cool$weighted_mcf, 0.035921982087, tolerance = 1e-9)
  testthat::expect_match(warm$method_manure_ch4, "climate_assumed_warm")
  testthat::expect_match(cool$method_manure_ch4, "climate_assumed_cool")
})

testthat::test_that("climate_source 'from_data' needs a climate_zone column", {
  data <- tibble::tribble(
    ~species_gen, ~method_manure_ch4,
    "Cattle",     "IPCC_2019_Tier2"
  )

  testthat::expect_error(
    whep:::.calc_weighted_mcf(
      data,
      options = list(climate_source = "from_data")
    ),
    class = "whep_missing_climate_zone"
  )

  supplied <- data |>
    dplyr::mutate(climate_zone = "Warm") |>
    whep:::.calc_weighted_mcf(options = list(climate_source = "from_data"))
  testthat::expect_equal(
    supplied$weighted_mcf,
    0.096755978175,
    tolerance = 1e-9
  )
  testthat::expect_match(supplied$method_manure_ch4, "climate_from_data")
})

testthat::test_that("mcf_source selects the MCF table and records it", {
  data <- tibble::tribble(
    ~species_gen, ~method_manure_ch4,
    "Cattle",     "IPCC_2019_Tier2"
  )
  weighted <- function(src) {
    whep:::.calc_weighted_mcf(data, options = list(mcf_source = src))
  }

  shipped <- weighted("as_shipped")
  gl2006 <- weighted("ipcc_2006")
  ref2019 <- weighted("ipcc_2019")

  # Global cattle mix under the default `mms_shares` of gleam_2_0 -- 0.4435
  # pasture, 0.4469 solid storage, 0.0845 liquid slurry, 0.0160 lagoon,
  # 0.0090 daily spread -- read at the Temperate default. Only the pasture,
  # liquid-slurry and lagoon MCFs differ between the three tables:
  #   as shipped: pasture 1.5,  slurry 35, lagoon 73.0 is 6.5841 percent.
  #   2006:       pasture 1.5,  slurry 42, lagoon 78.0 is 7.2559 percent.
  #   2019:       pasture 0.47, slurry 39, lagoon 74.5 is 6.4894 percent.
  testthat::expect_equal(shipped$weighted_mcf, 0.065841425311, tolerance = 1e-9)
  testthat::expect_equal(gl2006$weighted_mcf, 0.072558568169, tolerance = 1e-9)
  testthat::expect_equal(ref2019$weighted_mcf, 0.064894367234, tolerance = 1e-9)

  testthat::expect_match(shipped$method_manure_ch4, "mcf_as_shipped")
  testthat::expect_match(gl2006$method_manure_ch4, "mcf_ipcc_2006")
  testthat::expect_match(ref2019$method_manure_ch4, "mcf_ipcc_2019")

  # The default is the 2019 Refinement (whep#1022), so an unasked-for call
  # must equal the ipcc_2019 one and stamp it.
  default <- whep:::.calc_weighted_mcf(data)
  testthat::expect_equal(default$weighted_mcf, ref2019$weighted_mcf)
  testthat::expect_match(default$method_manure_ch4, "mcf_ipcc_2019")
})

testthat::test_that("each mcf_source reproduces its own table exactly", {
  # The referential form: over every species and zone the engine can reach,
  # the weighted MCF equals the share-weighted sum computed from the selected
  # table outside the engine. Run for all three sources, so the guarantee is
  # not tied to whichever one happens to be the default.
  grid <- tidyr::expand_grid(
    species_gen = unique(whep::regional_mms_distribution$species),
    climate_zone = c("Cool", "Temperate", "Warm")
  )

  for (src in c("ipcc_2019", "ipcc_2006", "as_shipped")) {
    engine <- whep:::.calc_weighted_mcf(grid, options = list(mcf_source = src))

    independent <- whep:::.mms_global_shares() |>
      dplyr::rename(species_gen = "species") |>
      dplyr::inner_join(
        grid,
        by = "species_gen",
        relationship = "many-to-many"
      ) |>
      dplyr::inner_join(
        whep:::.mcf_table(src),
        by = c("mms_type", "climate_zone")
      ) |>
      dplyr::summarise(
        expected_mcf = sum(.data$fraction * .data$mcf_percent / 100),
        .by = c("species_gen", "climate_zone")
      )

    joined <- dplyr::inner_join(
      engine,
      independent,
      by = c("species_gen", "climate_zone")
    )
    testthat::expect_equal(nrow(joined), nrow(grid), label = src)
    testthat::expect_equal(joined$weighted_mcf, joined$expected_mcf)
  }
})

testthat::test_that("the shipped default mcf_source is the 2019 Refinement", {
  # whep#1022: the default moved off `climate_mcf`, whose live rows carry six
  # cells matching no published IPCC value, onto the 2019 Refinement. Pinned
  # over the whole reachable grid so a silent revert cannot pass.
  grid <- tidyr::expand_grid(
    species_gen = unique(whep::regional_mms_distribution$species),
    climate_zone = c("Cool", "Temperate", "Warm")
  )
  default <- whep:::.calc_weighted_mcf(grid)
  ref2019 <- whep:::.calc_weighted_mcf(
    grid,
    options = list(mcf_source = "ipcc_2019")
  )
  shipped <- whep:::.calc_weighted_mcf(
    grid,
    options = list(mcf_source = "as_shipped")
  )

  testthat::expect_equal(default$weighted_mcf, ref2019$weighted_mcf)
  testthat::expect_true(all(grepl("mcf_ipcc_2019", default$method_manure_ch4)))
  # And the flip is not a no-op: the two tables disagree on the live rows.
  testthat::expect_false(
    isTRUE(all.equal(default$weighted_mcf, shipped$weighted_mcf))
  )
})

testthat::test_that("every shipped MMS label resolves an MCF, any source", {
  # Extends the whep#950 referential invariant to the selectable tables: a
  # label the engine can hand the MCF join must resolve a non-NA factor in all
  # three zones whichever table is in force. This is what would catch an MMS
  # vocabulary that starts routing manure to the 2006 anaerobic digester,
  # which has no published default.
  labels <- unique(whep::regional_mms_distribution$mms_type)
  grid <- tidyr::expand_grid(
    mms_type = labels,
    climate_zone = c("Cool", "Temperate", "Warm")
  )
  for (src in c("as_shipped", "ipcc_2006", "ipcc_2019")) {
    matched <- grid |>
      dplyr::inner_join(
        whep:::.mcf_table(src),
        by = c("mms_type", "climate_zone")
      ) |>
      dplyr::filter(!is.na(.data$mcf_percent))
    testthat::expect_equal(
      nrow(matched),
      nrow(grid),
      label = paste("resolved MCF cells under", src)
    )
  }
})

testthat::test_that("the 2006 anaerobic digester has no MCF and aborts", {
  # 2006 Table 10.17 gives the digester as 0 to 100 percent and requires the
  # compiler to evaluate its Formula 1, so `climate_mcf_ipcc` carries NA. A
  # split that routes manure there must abort rather than take a number the
  # edition does not publish.
  testthat::local_mocked_bindings(
    .mms_global_shares = function(shares = "gleam_2_0") {
      tibble::tribble(
        ~species, ~mms_type,            ~fraction,
        "Cattle", "Anaerobic Digester", 1
      )
    },
    .package = "whep"
  )
  data <- tibble::tribble(
    ~species_gen, ~method_manure_ch4,
    "Cattle",     "IPCC_2019_Tier2"
  )

  testthat::expect_error(
    whep:::.calc_weighted_mcf(
      data,
      options = list(mcf_source = "ipcc_2006")
    ),
    class = "whep_missing_mcf"
  )
})

testthat::test_that("an unknown mcf_source value aborts", {
  testthat::expect_error(
    whep:::.manure_options(list(mcf_source = "ipcc_2013")),
    "mcf_source"
  )
})

testthat::test_that("an unknown manure option name aborts", {
  testthat::expect_error(
    whep::calculate_manure_emissions(
      single_tier1_fixture(),
      tier = 1,
      options = list(mms_regoin = "resolve")
    ),
    class = "whep_manure_options"
  )
})
# .calc_weighted_mcf: declare the climate assumption, never hide it -----------

testthat::test_that("a missing climate zone is assumed, stamped, not refused", {
  # The absent-column case has always assumed Temperate and stamped it. A hole
  # inside a supplied column is the same absence, so it takes the same declared
  # assumption -- refusing it would exclude an animal whose manure exists.
  data <- tibble::tibble(
    species = c("Dairy Cattle", "Dairy Cattle"),
    species_gen = "Cattle",
    subcategory = "Dairy",
    heads = 100,
    method_manure_ch4 = "IPCC_2019_Tier2",
    climate_zone = c("Warm", NA_character_)
  )

  testthat::expect_warning(
    result <- whep:::.calc_weighted_mcf(data),
    "climate_zone"
  )

  testthat::expect_false(anyNA(result$weighted_mcf))
  # Only the unresolved row is stamped: the measured row stays measured.
  testthat::expect_equal(
    grepl("climate_assumed_temperate", result$method_manure_ch4),
    c(FALSE, TRUE)
  )
  # And the assumed row really took the Temperate mix, not the Warm one.
  temperate <- data |>
    dplyr::mutate(climate_zone = "Temperate") |>
    whep:::.calc_weighted_mcf()
  testthat::expect_equal(result$weighted_mcf[2], temperate$weighted_mcf[2])
})

testthat::test_that("an absent climate column keeps its declared assumption", {
  data <- tibble::tibble(
    species = "Dairy Cattle",
    species_gen = "Cattle",
    subcategory = "Dairy",
    heads = 100,
    method_manure_ch4 = "IPCC_2019_Tier2"
  )

  result <- whep:::.calc_weighted_mcf(data)

  testthat::expect_true(
    grepl("climate_assumed_temperate", result$method_manure_ch4)
  )
})


testthat::test_that("an unknown climate zone aborts instead of taking 2%", {
  # `climate_mcf` keys Cool, Temperate and Warm. Any other non-NA label found
  # no MCF row and was handed the 2% liquid/slurry default one line below the
  # NA guard -- silently, with no warning and no method stamp. `cell_climate`
  # is a caller-supplied argument, so any label can arrive here.
  data <- tibble::tibble(
    species = "Cattle, dairy",
    species_gen = "Cattle",
    subcategory = "Dairy",
    heads = 100,
    method_manure_ch4 = "IPCC_2019_Tier2",
    climate_zone = "Boreal"
  )

  msg <- tryCatch(
    {
      whep:::.calc_weighted_mcf(data)
      "<no error was raised>"
    },
    error = conditionMessage
  )
  testthat::expect_match(msg, "Boreal", fixed = TRUE)
  testthat::expect_match(msg, "climate_zone", fixed = TRUE)
})


testthat::test_that("the three keyed zones all resolve without a default", {
  # The complement of the test above: every zone `climate_mcf` keys must go
  # through, or the new guard would be rejecting valid input.
  data <- tibble::tibble(
    species = "Cattle, dairy",
    species_gen = "Cattle",
    subcategory = "Dairy",
    heads = 100,
    method_manure_ch4 = "IPCC_2019_Tier2",
    climate_zone = c("Cool", "Temperate", "Warm")
  )

  result <- whep:::.calc_weighted_mcf(data)
  testthat::expect_equal(nrow(result), 3L)
  testthat::expect_false(any(is.na(result$weighted_mcf)))
  # A real weighted MCF, not the 2% default standing in for one.
  testthat::expect_false(all(result$weighted_mcf == 0.02))
})


testthat::test_that("the residual FAOSTAT species takes a declared split", {
  # "Animals live nes" is one of the four species WHEP's livestock vocabulary
  # carries and `regional_mms_distribution` omits. It argues no neighbour --
  # it is a residual category with no single husbandry -- so it takes the
  # minor-livestock fallback and says so in `method_manure_ch4`.
  data <- tibble::tibble(
    species = "Animals live nes",
    species_gen = "Animals live nes",
    subcategory = "All",
    heads = 100,
    method_manure_ch4 = "IPCC_2019_Tier2",
    climate_zone = "Temperate"
  )

  testthat::expect_warning(
    result <- whep:::.calc_weighted_mcf(data),
    "Animals live nes"
  )

  # All of it deposited where it falls, so the weighted MCF is the Temperate
  # pasture row of whatever table `mcf_source` defaults to -- read from that
  # table rather than written down, so flipping the default cannot leave this
  # assertion silently checking a table the engine no longer reads.
  pasture_mcf <- whep:::.mcf_table(whep:::.manure_options(list())$mcf_source) |>
    dplyr::filter(
      mms_type == "Pasture/Range/Paddock",
      climate_zone == "Temperate"
    ) |>
    dplyr::pull(mcf_percent)
  testthat::expect_equal(result$weighted_mcf, pasture_mcf / 100)
  testthat::expect_match(result$method_manure_ch4, "mms_assumed_pasture")
})


testthat::test_that("a species outside the argued list still aborts", {
  # The complement of the test above, and the line between an absent quantity
  # and an absent contract. The four species the fill covers are named; a
  # species nobody has argued a husbandry for is a vocabulary defect a
  # maintainer can fix, so it aborts rather than being given an invented split.
  data <- tibble::tibble(
    species = "Llamas",
    species_gen = "Llamas",
    subcategory = "All",
    heads = 100,
    method_manure_ch4 = "IPCC_2019_Tier2",
    climate_zone = "Temperate"
  )

  testthat::expect_error(
    whep:::.calc_weighted_mcf(data),
    class = "whep_missing_mms_species"
  )
})


testthat::test_that("rabbits take the poultry MMS split, and say so", {
  # `livestock_mapping.csv`'s species_group == "other" (Rabbits and hares,
  # Rodents other, Animals live nes) is what actually reaches this. Rabbits and
  # cavies are caged small stock whose manure is collected dry, so the shipped
  # Poultry split is the argued neighbour -- not a bare 2 %.
  data <- tibble::tibble(
    species = "Rabbits and hares",
    species_gen = "Rabbits and hares",
    subcategory = "All",
    heads = 100,
    method_manure_ch4 = "IPCC_2019_Tier2",
    climate_zone = "Temperate"
  )

  result <- suppressWarnings(whep:::.calc_weighted_mcf(data))

  poultry <- tibble::tibble(
    species = "Chickens",
    species_gen = "Poultry",
    subcategory = "All",
    heads = 100,
    method_manure_ch4 = "IPCC_2019_Tier2",
    climate_zone = "Temperate"
  ) |>
    whep:::.calc_weighted_mcf()

  testthat::expect_equal(result$weighted_mcf, poultry$weighted_mcf)
  testthat::expect_match(result$method_manure_ch4, "mms_assumed_poultry")
  # The poultry row is measured, so it carries no assumption stamp at all.
  testthat::expect_false(grepl("assumed", poultry$method_manure_ch4))

  # The borrowed split must be a distribution, in EITHER half. whep#958 gave
  # `regional_mms_distribution` two `source` halves; a neighbour lookup that
  # filters only on `region == "Global"` then matches both at once and hands
  # the borrowing species fractions summing to 2 -- mass the engine multiplies
  # straight into its emissions, with every group still "summing to one" in the
  # table itself. Asserted on the sum, not on a value, so it cannot be
  # satisfied by a half that happens to be zero.
  for (half in c("placeholder", "gleam_2_0")) {
    assumed <- whep:::.assumed_mms_shares("Rabbits and hares", half)
    testthat::expect_equal(sum(assumed$fraction), 1)
    testthat::expect_gt(nrow(assumed), 0L)
    borrowed <- suppressWarnings(whep:::.calc_weighted_mcf(
      data,
      list(mms_shares = half)
    ))
    lender <- whep:::.calc_weighted_mcf(
      tibble::tibble(
        species = "Chickens",
        species_gen = "Poultry",
        subcategory = "All",
        heads = 100,
        method_manure_ch4 = "IPCC_2019_Tier2",
        climate_zone = "Temperate"
      ),
      list(mms_shares = half)
    )
    testthat::expect_equal(borrowed$weighted_mcf, lender$weighted_mcf)
  }
})


testthat::test_that("Tier 2 manure CH4 resolves for a species IPCC omits", {
  # Regression for the abort this replaces: one unmapped species used to take
  # the whole run down, including every species that WAS resolvable. With the
  # energy balance supplied by the caller, both rows now produce a number.
  data <- tibble::tibble(
    species = c("Dairy Cattle", "Rabbits and hares"),
    species_gen = c("Cattle", "Rabbits and hares"),
    subcategory = "All",
    heads = c(100, 100),
    gross_energy = c(250, 2),
    de_percent = 65,
    climate_zone = "Temperate",
    method_manure_ch4 = "IPCC_2019_Tier2"
  )

  result <- suppressWarnings(whep:::.calc_manure_ch4_tier2(data))

  testthat::expect_equal(nrow(result), 2L)
  testthat::expect_false(anyNA(result$manure_ch4_tier2))
  testthat::expect_true(all(result$manure_ch4_tier2 > 0))
  # Every assumption the unmapped row took is filterable from its method stamp.
  testthat::expect_false(grepl("assumed", result$method_manure_ch4[1]))
  testthat::expect_match(result$method_manure_ch4[2], "mms_assumed_poultry")
  testthat::expect_match(result$method_manure_ch4[2], "bo_assumed_")
  testthat::expect_match(result$method_manure_ch4[2], "ash_assumed_")
})


testthat::test_that("a row with no weighted MCF aborts, never passes NA", {
  msg <- tryCatch(
    {
      whep:::.check_weighted_mcf(tibble::tibble(weighted_mcf = NA_real_))
      "<no error was raised>"
    },
    error = conditionMessage
  )
  testthat::expect_match(msg, "weighted_mcf", fixed = TRUE)
})


# Declared assumptions for species no IPCC table covers -----------------------

testthat::test_that(".join_bo declares an assumed Bo, never invents one", {
  # `ipcc_tier2_bo_values` covers twelve categories. Anything else used to take
  # a bare 0.18 -- Other Cattle's Bo -- with nothing recording that it was not
  # measured.
  data <- tibble::tribble(
    ~species,            ~species_gen,        ~method_manure_ch4,
    "Dairy Cattle",      "Cattle",            "IPCC_2019_Tier2",
    "Rabbits and hares", "Rabbits and hares", "IPCC_2019_Tier2",
    "Llamas",            "Llamas",            "IPCC_2019_Tier2"
  )

  result <- suppressWarnings(whep:::.join_bo(data))

  horses_bo <- ipcc_tier2_bo_values |>
    dplyr::filter(category == "Horses") |>
    dplyr::pull(bo_m3_kg_vs)
  testthat::expect_equal(result$methane_potential[1], 0.24)
  testthat::expect_equal(result$methane_potential[2], horses_bo)
  testthat::expect_equal(
    result$methane_potential[3],
    mean(ipcc_tier2_bo_values$bo_m3_kg_vs)
  )
  # Measured rows stay unstamped; assumed rows are filterable.
  testthat::expect_equal(
    grepl("bo_assumed_", result$method_manure_ch4),
    c(FALSE, TRUE, TRUE)
  )
  # And the old bare 0.18 is not what an unmapped species gets any more.
  testthat::expect_false(any(result$methane_potential[2:3] == 0.18))
})


testthat::test_that("volatile solids declare an assumed ash content", {
  data <- tibble::tribble(
    ~species,            ~species_gen,        ~gross_energy, ~de_percent,
    "Dairy Cattle",      "Cattle",            200,           65,
    "Rabbits and hares", "Rabbits and hares", 2,             65,
    "Llamas",            "Llamas",            5,             65
  )

  result <- suppressWarnings(whep:::.calc_volatile_solids(data))

  horses_ash <- ipcc_tier2_manure_ash |>
    dplyr::filter(category == "Horses") |>
    dplyr::pull(ash_percent)
  testthat::expect_equal(
    result$ash_percent,
    c(8, horses_ash, mean(ipcc_tier2_manure_ash$ash_percent))
  )
  testthat::expect_equal(
    grepl("ash_assumed_", result$method_manure_ch4),
    c(FALSE, TRUE, TRUE)
  )
})


testthat::test_that("an absent diet declares the crude protein it assumed", {
  # 12 % is not a free-standing number: it is the Medium diet's crude protein
  # in `feed_characteristics`. Say so, and stamp the row that took it.
  data <- tibble::tribble(
    ~species,       ~species_gen, ~gross_energy, ~method_manure_n2o,
    "Dairy Cattle", "Cattle",     250,           "IPCC_2019_Tier2"
  )

  result <- suppressWarnings(whep:::.calc_n_excretion(data))

  medium_cp <- feed_characteristics |>
    dplyr::filter(diet_quality == "Medium") |>
    dplyr::pull(cp_percent)
  testthat::expect_equal(result$cp_percent, medium_cp)
  testthat::expect_match(result$method_manure_n2o, "cp_assumed_medium_diet")
})


testthat::test_that("a supplied diet leaves the crude protein unstamped", {
  data <- tibble::tibble(
    species = "Dairy Cattle",
    species_gen = "Cattle",
    gross_energy = 250,
    diet_quality = "High",
    method_manure_n2o = "IPCC_2019_Tier2"
  )

  result <- whep:::.calc_n_excretion(data)

  testthat::expect_equal(result$cp_percent, 16)
  testthat::expect_equal(result$method_manure_n2o, "IPCC_2019_Tier2")
})


testthat::test_that("swine and poultry reach their own N retention, not 0.07", {
  # `.get_bo_category()` keys swine and poultry by subcategory
  # ("Swine - Market", "Poultry - Layers") but `ipcc_tier2_n_retention` keys
  # them by species, so the join never matched and both took the invented 0.07
  # -- inflating their nitrogen excretion by (1-0.07)/(1-0.30) = 33 %.
  data <- tibble::tibble(
    species = c("Swine", "Chickens, layers", "Dairy Cattle"),
    species_gen = c("Swine", "Poultry", "Cattle"),
    gross_energy = c(100, 10, 250),
    diet_quality = "Medium",
    method_manure_n2o = "IPCC_2019_Tier2"
  )

  result <- whep:::.calc_n_excretion(data)

  testthat::expect_equal(result$n_retention_frac, c(0.30, 0.30, 0.20))
  testthat::expect_false(any(grepl("assumed", result$method_manure_n2o)))
})


testthat::test_that("breeding swine take the breeding Bo, not the market one", {
  # whep#1107. The Bo category helper matched only the literal "Breed", but
  # animals_codes carries FAOSTAT 1051 "Swine, breeding" under the item_cbs
  # name "Hogs", which is what the emissions bridge puts in the species
  # column. So the breeding herd would have taken the market-swine methane
  # potential, 0.45 against 0.27 m3 CH4 per kg VS.
  categories <- whep:::.get_bo_category(
    c("Pigs", "Hogs", "Swine - Breeding", "Chickens, layers"),
    c("Swine", "Swine", "Swine", "Poultry")
  )

  testthat::expect_equal(
    categories,
    c(
      "Swine - Market",
      "Swine - Breeding",
      "Swine - Breeding",
      "Poultry - Layers"
    )
  )
})


testthat::test_that("each swine half takes its own published N excretion", {
  # `ipcc_2019_n_excretion` publishes "Swine - Market" 15 and
  # "Swine - Breeding" 18 kg N head-1 yr-1. Before whep#1107 the whole herd
  # arrived as one "Swine" key and took their mean, 16.5 -- a rate no animal
  # has. FAOSTAT reports the halves separately, so key each on its own row.
  data <- tibble::tibble(
    species = c("Pigs", "Hogs"),
    species_gen = c("Swine", "Swine"),
    heads = c(900, 100)
  )

  result <- whep:::.join_n_excretion_tier1(data, "as_shipped")

  testthat::expect_equal(
    result$manure_category,
    c(
      "Swine - Market",
      "Swine - Breeding"
    )
  )
  testthat::expect_equal(result$n_excretion, c(15, 18))
})


# whep#601. The Tier 1 N excretion is Equation 10.30 (Updated) of the 2019
# Refinement: the Table 10.19 (Updated) rate times the Table 10A.5 (New)
# typical animal mass, times 365 / 1000. Germany is Western Europe and
# India the Indian Subcontinent.
testthat::test_that("Tier 1 N excretion is the 2019 rate times its mass", {
  data <- tibble::tribble(
    ~species,             ~iso3,
    "Dairy Cattle",       "DEU",
    "Cattle, non-dairy",  "IND",
    "Sheep",              "IND",
    "Hogs",               "DEU",
    "Chickens, layers",   "DEU",
    "Turkeys",            "IND",
    "Geese",              "IND"
  ) |>
    dplyr::mutate(
      heads = 1,
      species_gen = whep:::.get_general_species(species)
    )

  result <- whep:::.join_n_excretion_tier1(data, nex_missing = "as_shipped")

  testthat::expect_equal(
    result$n_excretion,
    c(
      0.54 * 600,
      0.44 * 226,
      0.32 * 31,
      0.38 * 190,
      0.87 * 1.9,
      0.74 * 6.8,
      0.7 * 1000 / 365
    ) *
      365 /
      1000
  )
  # Geese have no row in either table, so they keep the as-shipped poultry
  # value (the mean of its broiler 0.6 and layer 0.8) and say so.
  testthat::expect_equal(
    result$method_manure_n2o,
    c(rep("nex_ipcc_2019", 6), "nex_as_shipped_fallback")
  )
})

testthat::test_that("legacy Nex for a row with no IPCC region is explicitly selected", {
  data <- tibble::tibble(
    species = c("Dairy Cattle", "Sheep"),
    species_gen = c("Cattle", "Sheep"),
    heads = 1
  )

  result <- whep:::.join_n_excretion_tier1(data, nex_missing = "as_shipped")

  testthat::expect_equal(result$n_excretion, c(70, 12))
  testthat::expect_equal(
    result$method_manure_n2o,
    rep("nex_as_shipped_fallback", 2)
  )
})

testthat::test_that("nex_source as_shipped restores the old Nex", {
  data <- tibble::tibble(
    species = c("Dairy Cattle", "Sheep"),
    iso3 = "USA",
    heads = 1
  )

  shipped <- whep::calculate_manure_emissions(
    data,
    tier = 1,
    options = list(nex_source = "as_shipped")
  )
  default <- whep::calculate_manure_emissions(data, tier = 1)

  testthat::expect_equal(shipped$n_excretion, c(105, 12))
  testthat::expect_equal(
    default$n_excretion,
    c(0.59 * 650, 0.35 * 40) * 365 / 1000
  )
  testthat::expect_true(all(
    stringr::str_detect(shipped$method_manure_n2o, "nex_as_shipped")
  ))
  testthat::expect_true(all(
    stringr::str_detect(default$method_manure_n2o, "nex_ipcc_2019")
  ))
  testthat::expect_error(
    whep::calculate_manure_emissions(
      data,
      tier = 1,
      options = list(nex_source = "bogus")
    ),
    class = "rlang_error"
  )
})


testthat::test_that("an unmapped species declares its assumed N retention", {
  data <- tibble::tribble(
    ~species,            ~species_gen,        ~gross_energy, ~diet_quality,
    "Rabbits and hares", "Rabbits and hares", 2,             "Medium",
    "Llamas",            "Llamas",            5,             "Medium"
  )

  result <- suppressWarnings(whep:::.calc_n_excretion(data))

  poultry_ret <- ipcc_tier2_n_retention |>
    dplyr::filter(category == "Poultry") |>
    dplyr::pull(n_retention_frac)
  testthat::expect_equal(result$n_retention_frac[1], poultry_ret)
  testthat::expect_equal(
    result$n_retention_frac[2],
    mean(ipcc_tier2_n_retention$n_retention_frac)
  )
  testthat::expect_true(all(
    grepl("n_retention_assumed_", result$method_manure_n2o)
  ))
})


# Direct N2O: a sourced EF3, never an invented one ----------------------------

testthat::test_that("a frame with no region still weights over the MMS split", {
  # The pasture-only path this replaces put the whole excreted N of every Tier 2
  # row on the pasture EF3 of 0.010, liquid slurry and poultry litter included
  # (whep#949). No region is not no distribution: with none, the Global split
  # applies and is weighted like any other.
  data <- tibble::tibble(
    species = "Dairy Cattle",
    species_gen = "Cattle",
    n_excretion = 100,
    heads = 10,
    method_manure_n2o = "IPCC_2019_Tier2"
  )

  result <- whep:::.calc_direct_n2o(data, list(ef3_source = "as_shipped"))

  # GLEAM 2.0 Global cattle split x the as-shipped .manure_ef3():
  #   0.016000000*0.001 + 0.009000000*0.010 + 0.084530612*0.002 +
  #   0.443522579*0.010 + 0.446946808*0.005 = 0.00694502106.
  testthat::expect_equal(
    result$manure_n2o_direct,
    10 * 100 * 0.00694502106 * (44 / 28),
    tolerance = 1e-8
  )
  # The placeholder half still reproduces the pre-whep#958 arithmetic:
  #   0.50*0.010 + 0.30*0.005 + 0.15*0.002 + 0.05*0.010 = 0.00730.
  testthat::expect_equal(
    whep:::.calc_direct_n2o(
      data,
      list(mms_shares = "placeholder", ef3_source = "as_shipped")
    )$manure_n2o_direct,
    10 * 100 * 0.0073 * (44 / 28)
  )
  # And emphatically not the flat pasture factor it used to take.
  testthat::expect_false(
    isTRUE(all.equal(result$manure_n2o_direct, 10 * 100 * 0.010 * (44 / 28)))
  )
  testthat::expect_false(grepl("ef3_pasture_only", result$method_manure_n2o))
})


testthat::test_that("a fully keyed MMS mix carries no EF3 assumption stamp", {
  data <- tibble::tibble(
    species = "Dairy Cattle",
    species_gen = "Cattle",
    n_excretion = 100,
    heads = 10,
    region = "Global",
    method_manure_n2o = "IPCC_2019_Tier1"
  )

  result <- whep:::.calc_direct_n2o(data)

  testthat::expect_false(grepl("assumed", result$method_manure_n2o))
  testthat::expect_false(grepl("pasture_only", result$method_manure_n2o))
})


testthat::test_that("an unmapped species reaches direct N2O, and declares it", {
  data <- tibble::tibble(
    species = "Rabbits and hares",
    species_gen = "Rabbits and hares",
    n_excretion = 1,
    heads = 100,
    region = "Global",
    method_manure_n2o = "IPCC_2019_Tier1"
  )

  result <- suppressWarnings(whep:::.calc_direct_n2o(data))

  testthat::expect_false(is.na(result$manure_n2o_direct))
  testthat::expect_gt(result$manure_n2o_direct, 0)
  testthat::expect_match(result$method_manure_n2o, "mms_assumed_poultry")
})


testthat::test_that("a row with no weighted EF3 aborts, never passes NA", {
  msg <- tryCatch(
    {
      whep:::.check_weighted_ef3(tibble::tibble(weighted_ef3 = NA_real_))
      "<no error was raised>"
    },
    error = conditionMessage
  )
  testthat::expect_match(msg, "weighted_ef3", fixed = TRUE)
})

# pasture_bo: the Bo the 2019 pasture MCF is published with (whep#1137) -------

pasture_bo_fixture <- function() {
  tibble::tribble(
    ~species,       ~cohort,        ~weight, ~milk_yield_kg_day, ~heads,
    "Buffalo",      "Adult Female",     500,                  5,    100,
    "Goats",        "Adult Female",      40,                0.5,    100,
    "Dairy Cattle", "Adult Female",     600,                 20,    100
  ) |>
    dplyr::mutate(diet_quality = "Medium") |>
    whep::estimate_energy_demand()
}

manure_ch4_under <- function(options) {
  pasture_bo_fixture() |>
    whep:::.calc_manure_ch4_tier2(options = options)
}

testthat::test_that("the 2019 pasture stream is priced at its paired Bo", {
  paired <- manure_ch4_under(list())
  species <- manure_ch4_under(list(pasture_bo = "species"))

  # Referential: the pasture term of the weighted MCF, read off the tables
  # outside the engine, is the only part of the product the option reprices.
  pasture_mcf <- whep:::.mms_global_shares() |>
    dplyr::filter(mms_type == "Pasture/Range/Paddock") |>
    dplyr::inner_join(
      whep::climate_mcf_ipcc |>
        dplyr::filter(
          edition == "ipcc_2019",
          mms_type == "Pasture/Range/Paddock",
          climate_zone == "Temperate"
        ),
      by = "mms_type"
    ) |>
    dplyr::transmute(
      species_gen = species,
      pasture_mcf = fraction * mcf_percent / 100
    )
  expected <- species |>
    dplyr::left_join(pasture_mcf, by = "species_gen") |>
    dplyr::mutate(
      pasture_mcf = dplyr::coalesce(pasture_mcf, 0),
      expected = manure_ch4_per_head +
        volatile_solids * 365 * 0.67 * pasture_mcf * (0.19 - methane_potential)
    )
  testthat::expect_equal(paired$manure_ch4_per_head, expected$expected)
  testthat::expect_true(all(expected$pasture_mcf > 0))

  # Buffalo (Bo 0.10) and goats (0.18) rise, dairy cattle (0.24) falls, and
  # every row with pasture manure says which Bo it took.
  ratio <- stats::setNames(
    paired$manure_ch4_tier2 / species$manure_ch4_tier2,
    paired$species
  )
  testthat::expect_gt(ratio[["Buffalo"]], 1)
  testthat::expect_gt(ratio[["Goats"]], 1)
  testthat::expect_lt(ratio[["Dairy Cattle"]], 1)
  testthat::expect_true(
    all(grepl("pasture_bo_paired", paired$method_manure_ch4))
  )
  testthat::expect_true(
    all(grepl("pasture_bo_species", species$method_manure_ch4))
  )
  # The per-stream split does not leak into the output schema.
  testthat::expect_setequal(names(paired), names(species))
  testthat::expect_false(
    any(c("unpaired_mcf", "paired_bo_mcf") %in% names(paired))
  )
})

testthat::test_that("pasture_bo = 'species' reproduces the single-Bo kernel", {
  species <- manure_ch4_under(list(pasture_bo = "species"))
  testthat::expect_equal(
    species$manure_ch4_per_head,
    species$volatile_solids *
      365 *
      species$methane_potential *
      0.67 *
      species$weighted_mcf
  )
})

testthat::test_that("pasture_bo is inert where the edition publishes no pair", {
  for (src in c("ipcc_2006", "as_shipped")) {
    paired <- manure_ch4_under(list(mcf_source = src))
    species <- manure_ch4_under(
      list(mcf_source = src, pasture_bo = "species")
    )
    testthat::expect_identical(
      paired$manure_ch4_per_head,
      species$manure_ch4_per_head,
      label = src
    )
    testthat::expect_false(any(grepl("pasture_bo", paired$method_manure_ch4)))
  }
})

testthat::test_that("the default MCF table supplies the published pair", {
  # Guards the input rather than the arithmetic: a table that lost the value
  # would read as NA, i.e. the "species" behaviour, and every identity above
  # would still hold.
  pairs <- whep:::.mcf_table("ipcc_2019") |>
    dplyr::filter(!is.na(paired_bo_m3_kg_vs))
  testthat::expect_equal(unique(pairs$mms_type), "Pasture/Range/Paddock")
  testthat::expect_equal(unique(pairs$paired_bo_m3_kg_vs), 0.19)
  testthat::expect_equal(nrow(pairs), 3L)
  testthat::expect_identical(whep:::.manure_options()$pasture_bo, "paired")
})

testthat::test_that("an unknown pasture_bo value aborts", {
  testthat::expect_error(
    whep:::.manure_options(list(pasture_bo = "0.19")),
    "pasture_bo"
  )
})

testthat::test_that("indirect_n2o_source selects the Table 11.3 edition", {
  # whep#1245. Until then `indirect_n2o_ef` cited IPCC 2019 Table 11.3 while
  # holding the 2006 EF5 (0.0075) and FracLEACH-(H) (0.30). 100 head at
  # 50 kg N each is 5000 kg N; FracGasMS 0.20 and EF4 0.010 are the same under
  # both editions, so only the leaching term moves:
  #   2019: 5000 * (0.20 * 0.010 + 0.24 * 0.011)  * 44 / 28 = 36.4571 kg N2O.
  #   2006: 5000 * (0.20 * 0.010 + 0.30 * 0.0075) * 44 / 28 = 33.3929 kg N2O.
  # The species only resolves the pasture share reported apart (whep#1524); the
  # single form prices every row's N alike.
  data <- tibble::tribble(
    ~species,       ~species_gen, ~heads, ~n_excretion, ~method_manure_n2o,
    "Dairy Cattle", "Cattle",     100,    50,           "IPCC_2019_Tier2"
  )
  # The single-fraction form this lock was measured under is
  # `indirect_n2o_fractions = "single"` since whep#1365.
  indirect <- function(src) {
    whep:::.calc_indirect_n2o(
      data,
      options = list(
        indirect_n2o_source = src,
        indirect_n2o_fractions = "single"
      )
    )
  }
  ref2019 <- indirect("ipcc_2019")
  gl2006 <- indirect("ipcc_2006")

  testthat::expect_equal(
    ref2019$manure_n2o_indirect,
    5000 * (0.20 * 0.010 + 0.24 * 0.011) * 44 / 28,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    gl2006$manure_n2o_indirect,
    5000 * (0.20 * 0.010 + 0.30 * 0.0075) * 44 / 28,
    tolerance = 1e-12
  )
  testthat::expect_match(ref2019$method_manure_n2o, "indirect_ipcc_2019")
  testthat::expect_match(gl2006$method_manure_n2o, "indirect_ipcc_2006")

  # The default edition is the 2019 Refinement, and an unasked-for call says
  # so.
  default <- whep:::.calc_indirect_n2o(
    data,
    options = list(indirect_n2o_fractions = "single")
  )
  testthat::expect_equal(
    default$manure_n2o_indirect,
    ref2019$manure_n2o_indirect
  )
  testthat::expect_match(default$method_manure_n2o, "indirect_ipcc_2019")

  testthat::expect_error(
    whep:::.calc_indirect_n2o(
      data,
      options = list(indirect_n2o_source = "ipcc_1996")
    ),
    "indirect_n2o_source"
  )
})

testthat::test_that("indirect_n2o_ef holds each edition's Table 11.3", {
  # Read off the two PDFs: 2019 Refinement Vol 4 Ch 11 Table 11.3 (Updated),
  # p. 11.26; 2006 Guidelines Vol 4 Ch 11 Table 11.3, p. 11.24.
  published <- tibble::tribble(
    ~edition,    ~parameter,           ~value,
    "ipcc_2019", "ef4_volatilization", 0.010,
    "ipcc_2019", "ef5_leaching",       0.011,
    "ipcc_2019", "frac_leach",         0.24,
    "ipcc_2019", "frac_gasm",          0.21,
    "ipcc_2006", "ef4_volatilization", 0.010,
    "ipcc_2006", "ef5_leaching",       0.0075,
    "ipcc_2006", "frac_leach",         0.30,
    "ipcc_2006", "frac_gasm",          0.20
  )
  shipped <- whep::indirect_n2o_ef |>
    dplyr::select(edition, parameter, value)
  testthat::expect_equal(
    dplyr::semi_join(shipped, published, by = c("edition", "parameter")) |>
      dplyr::arrange(edition, parameter),
    dplyr::arrange(published, edition, parameter)
  )
  # Each edition carries every parameter the engine reads, exactly once.
  counts <- dplyr::count(whep::indirect_n2o_ef, edition, parameter)
  testthat::expect_true(all(counts$n == 1L))
  testthat::expect_setequal(
    counts$parameter[counts$edition == "ipcc_2019"],
    counts$parameter[counts$edition == "ipcc_2006"]
  )
})

# EF3 edition (whep#601) -------------------------------------------------------

testthat::test_that("direct manure N2O reads the 2019 EF3 by default", {
  # The as-shipped EF3 held 2006 and unpublished values (daily spread 0.010,
  # solid storage 0.005, liquid slurry 0.002, lagoon 0.001, pasture 0.010).
  # The 2019 Refinement Table 10.21 (Updated) gives 0, 0.010, 0.0025 (half
  # of the slurry crusted: 0.5*0.005 + 0.5*0) and 0, and Ch 11 Table 11.1
  # (Updated) puts pasture at 0.004 for cattle. Over the GLEAM 2.0 Global
  # cattle split of the test above (liquid slurry 0.084530612, pasture
  # 0.443522579, solid storage 0.446946808) that weights to 0.006454884926.
  data <- tibble::tibble(
    species = "Dairy Cattle",
    species_gen = "Cattle",
    n_excretion = 100,
    heads = 10,
    method_manure_n2o = "IPCC_2019_Tier2"
  )

  result <- whep:::.calc_direct_n2o(data)

  testthat::expect_equal(
    result$manure_n2o_direct,
    10 * 100 * 0.006454884926 * (44 / 28),
    tolerance = 1e-8
  )
  testthat::expect_match(
    result$method_manure_n2o,
    "; ef3_ipcc_2019; slurry_crust_half$"
  )
  shipped <- whep:::.calc_direct_n2o(data, list(ef3_source = "as_shipped"))
  testthat::expect_match(shipped$method_manure_n2o, "; ef3_as_shipped$")
  testthat::expect_error(
    whep:::.calc_direct_n2o(data, list(ef3_source = "ipcc_2006")),
    class = "rlang_error"
  )
})

testthat::test_that("pasture EF3 follows the Table 11.1 animal class", {
  # EF3PRP is 0.004 for cattle, buffalo, poultry and pigs and 0.003 for sheep
  # and "other animals" (goats, horses, mules, camels).
  ef3 <- whep:::.manure_ef3()
  pasture <- ef3[ef3$mms_type == "Pasture/Range/Paddock", ]
  testthat::expect_equal(
    pasture$ef3[match(
      c("cattle_poultry_pigs", "sheep_other"),
      pasture$ef3_class
    )],
    c(0.004, 0.003)
  )
  testthat::expect_equal(
    whep:::.ef3_animal_class(
      c("Cattle", "Buffalo", "Poultry", "Swine", "Sheep", "Goats", "Camels")
    ),
    c(rep("cattle_poultry_pigs", 4), rep("sheep_other", 3))
  )
  # Every other system is published for all animals, so both classes agree.
  other <- ef3[ef3$mms_type != "Pasture/Range/Paddock", ]
  testthat::expect_equal(
    other$ef3[other$ef3_class == "cattle_poultry_pigs"],
    other$ef3[other$ef3_class == "sheep_other"]
  )
})

testthat::test_that("slurry_crust sets the liquid/slurry EF3 crust share", {
  # Table 10.21 (Updated) prices liquid slurry at 0.005 with a natural crust
  # and 0 without. The engine's one "Liquid/Slurry" label takes half of each
  # by default, GLEAM 2.0's crust assumption (Supplement S1, Tab. 4.8-4.11);
  # the two published rows stay selectable. The as-shipped edition holds a
  # single 0.002 (the pit-storage value) and has no crust to mix.
  slurry <- function(...) {
    ef3 <- whep:::.manure_ef3(...)
    unique(ef3$ef3[ef3$mms_type == "Liquid/Slurry"])
  }
  testthat::expect_equal(slurry(), 0.0025)
  testthat::expect_equal(slurry("ipcc_2019", "none"), 0)
  testthat::expect_equal(slurry("ipcc_2019", "all"), 0.005)
  testthat::expect_equal(slurry("as_shipped", "all"), 0.002)

  data <- tibble::tibble(
    species = "Pigs",
    species_gen = "Swine",
    n_excretion = 10,
    heads = 1,
    method_manure_n2o = "IPCC_2019_Tier2"
  )
  none <- whep:::.calc_direct_n2o(data, list(slurry_crust = "none"))
  all <- whep:::.calc_direct_n2o(data, list(slurry_crust = "all"))
  half <- whep:::.calc_direct_n2o(data)
  testthat::expect_equal(
    half$manure_n2o_direct,
    (none$manure_n2o_direct + all$manure_n2o_direct) / 2
  )
  testthat::expect_gt(all$manure_n2o_direct, none$manure_n2o_direct)
  testthat::expect_match(none$method_manure_n2o, "slurry_crust_none$")
  testthat::expect_error(
    whep:::.calc_direct_n2o(data, list(slurry_crust = "most")),
    class = "rlang_error"
  )
})

# Per-MMS indirect manure N2O (whep#1365) ------------------------------------

# Table 10.22 (Updated) of the 2019 Refinement, Vol 4, Ch 10, pp. 10.96-10.97,
# typed here from the PDF rather than read from the shipped CSV, so the test is
# an independent check of it: FracGasMS and FracLeachMS for the base variant of
# each of the five systems the engine carries, per animal category. Pasture is
# not in the table: its N is priced at the Ch 11 Table 11.3 FracGASM and
# FracLEACH-(H) (0.21 and 0.24 in the 2019 Refinement).
.table_10_22 <- function() {
  tibble::tribble(
    ~mms_type,               ~loss_category,  ~gas, ~leach,
    "Pasture/Range/Paddock", "Dairy Cattle",  0.21, 0.24,
    "Pasture/Range/Paddock", "Other Cattle",  0.21, 0.24,
    "Pasture/Range/Paddock", "Other animals", 0.21, 0.24,
    "Daily Spread",          "Dairy Cattle",  0.07, 0,
    "Daily Spread",          "Other Cattle",  0.07, 0,
    "Solid Storage",         "Dairy Cattle",  0.30, 0.02,
    "Solid Storage",         "Other Cattle",  0.45, 0.02,
    "Solid Storage",         "Other animals", 0.12, 0.02,
    "Liquid/Slurry",         "Dairy Cattle",  0.48, 0,
    "Liquid/Slurry",         "Other Cattle",  0.48, 0,
    "Anaerobic Lagoon",      "Dairy Cattle",  0.35, 0,
    "Anaerobic Lagoon",      "Other Cattle",  0.35, 0
  )
}

# Expected indirect N2O (kg N2O) of `heads` at `nex`, weighting the Table 10.22
# fractions over the shipped Global GLEAM 2.0 split of `species_gen`.
.expected_per_mms <- function(species_gen, loss_category, heads, nex) {
  fracs <- whep::regional_mms_distribution |>
    dplyr::filter(
      source == "gleam_2_0",
      region == "Global",
      species == species_gen
    ) |>
    dplyr::mutate(loss_category = loss_category) |>
    dplyr::left_join(.table_10_22(), by = c("mms_type", "loss_category"))
  stopifnot(!anyNA(fracs$gas))
  heads *
    nex *
    (sum(fracs$fraction * fracs$gas) *
      0.010 +
      sum(fracs$fraction * fracs$leach) * 0.011) *
    44 /
    28
}

testthat::test_that("indirect N2O weights Table 10.22 over the MMS split", {
  # Before whep#1365 every row took one FracGasMS 0.20 and one FracLEACH-(H)
  # 0.24 on all its N, so dairy and other cattle, and sheep, priced alike.
  data <- tibble::tribble(
    ~species,         ~species_gen, ~heads, ~n_excretion,
    "Dairy Cattle",   "Cattle",     100,    50,
    "Non-Dairy Cattle", "Cattle",   100,    50,
    "Buffalo",        "Buffalo",    100,    50,
    "Sheep",          "Sheep",      100,    50
  )
  out <- whep:::.calc_indirect_n2o(data)

  testthat::expect_equal(
    out$manure_n2o_indirect,
    c(
      .expected_per_mms("Cattle", "Dairy Cattle", 100, 50),
      .expected_per_mms("Cattle", "Other Cattle", 100, 50),
      .expected_per_mms("Buffalo", "Other Cattle", 100, 50),
      .expected_per_mms("Sheep", "Other animals", 100, 50)
    ),
    tolerance = 1e-12
  )
  # The single-fraction form would give all four the same number.
  testthat::expect_gt(
    length(unique(signif(out$manure_n2o_indirect, 10))),
    1L
  )
  testthat::expect_true(all(
    out$method_manure_n2o == "indirect_ipcc_2019_per_mms"
  ))
})

testthat::test_that("pasture N is priced at the Ch 11 managed-soil fractions", {
  # Camels are 100% pasture in the shipped split, so their indirect N2O is
  # exactly the Ch 11 Eq. 11.9 / 11.10 terms for F_PRP: neither dropped (the
  # direct path prices the same N at EF3_PRP) nor priced as stored manure.
  data <- tibble::tribble(
    ~species, ~species_gen, ~heads, ~n_excretion,
    "Camels", "Camels",     10,     40
  )
  ch11 <- function(src, gasm, leach, ef5) {
    out <- whep:::.calc_indirect_n2o(
      data,
      options = list(indirect_n2o_source = src)
    )
    testthat::expect_equal(
      out$manure_n2o_indirect,
      400 * (gasm * 0.010 + leach * ef5) * 44 / 28,
      tolerance = 1e-12
    )
  }
  ch11("ipcc_2019", 0.21, 0.24, 0.011)
  ch11("ipcc_2006", 0.20, 0.30, 0.0075)
})

testthat::test_that("every species the MMS table carries resolves a fraction", {
  covered <- unique(whep::regional_mms_distribution$species)
  data <- tibble::tibble(
    species = c(covered, "Dairy Cattle", "Rabbits and hares"),
    species_gen = c(covered, "Cattle", "Rabbits and hares"),
    heads = 1,
    n_excretion = 1
  )
  out <- suppressWarnings(whep:::.calc_indirect_n2o(data))
  testthat::expect_true(all(is.finite(out$manure_n2o_indirect)))
  testthat::expect_true(all(out$manure_n2o_indirect > 0))
})

testthat::test_that("a system with no Table 10.22 row for its category aborts", {
  testthat::local_mocked_bindings(
    .manure_loss_fractions = function() {
      system.file(
        "extdata",
        "manure",
        "manure_loss_fractions.csv",
        package = "whep"
      ) |>
        data.table::fread() |>
        tibble::as_tibble() |>
        dplyr::filter(
          !(mms_type == "Solid Storage" & animal_category == "Other animals")
        )
    },
    .package = "whep"
  )
  data <- tibble::tribble(
    ~species, ~species_gen, ~heads, ~n_excretion,
    "Sheep",  "Sheep",      1,      1
  )
  testthat::expect_error(
    whep:::.calc_indirect_n2o(data),
    class = "whep_missing_indirect_fraction"
  )
})

testthat::test_that("an unknown indirect_n2o_fractions value aborts", {
  testthat::expect_error(
    whep:::.manure_options(list(indirect_n2o_fractions = "table_11_3")),
    "indirect_n2o_fractions"
  )
})

# Grazing N2O reported apart (whep#1524) --------------------------------------

# The Pasture/Range/Paddock share of the Global GLEAM 2.0 split of
# `species_gen`, read independently of the engine's resolver.
.global_pasture_share <- function(species_gen) {
  whep::regional_mms_distribution |>
    dplyr::filter(
      source == "gleam_2_0",
      region == "Global",
      species == species_gen,
      mms_type == "Pasture/Range/Paddock"
    ) |>
    dplyr::pull(fraction) |>
    sum()
}

testthat::test_that("grazing N2O is reported apart, inside the manure total", {
  # The IPCC reports pasture, range and paddock N under managed soils (Ch 11),
  # and the nitrogen balance prices the same N on its excreta rows. The
  # livestock chain keeps pricing it (it is the one chain that feeds the GHG
  # footprint), so it has to say how much of its manure N2O that is: otherwise
  # nobody summing it with a managed-soils figure can net the overlap out.
  data <- tibble::tribble(
    ~species,       ~species_gen, ~heads, ~n_excretion,
    "Dairy Cattle", "Cattle",     100,    50,
    "Sheep",        "Sheep",      100,    20,
    "Camels",       "Camels",     10,     40
  )
  out <- data |>
    whep:::.calc_direct_n2o() |>
    whep:::.calc_indirect_n2o()

  share <- c(
    .global_pasture_share("Cattle"),
    .global_pasture_share("Sheep"),
    .global_pasture_share("Camels")
  )
  pasture_n <- data$heads * data$n_excretion * share
  # EF3PRP of the 2019 Refinement, Ch 11 Table 11.1 (Updated): 0.004 for
  # cattle, pigs and poultry, 0.003 for sheep and other animals.
  testthat::expect_equal(
    out$manure_n2o_direct_pasture,
    pasture_n * c(0.004, 0.003, 0.003) * 44 / 28,
    tolerance = 1e-12
  )
  # FracGASM 0.21 and FracLEACH-(H) 0.24 (Ch 11 Table 11.3 (Updated)).
  testthat::expect_equal(
    out$manure_n2o_indirect_pasture,
    pasture_n * (0.21 * 0.010 + 0.24 * 0.011) * 44 / 28,
    tolerance = 1e-12
  )
  # A part of the total, never on top of it.
  testthat::expect_true(all(
    out$manure_n2o_direct_pasture <= out$manure_n2o_direct
  ))
  testthat::expect_true(all(
    out$manure_n2o_indirect_pasture <= out$manure_n2o_indirect
  ))
  # Camels are wholly pasture, so all their manure N2O is grazing N2O.
  testthat::expect_equal(share[3], 1)
  testthat::expect_equal(
    out$manure_n2o_direct_pasture[3],
    out$manure_n2o_direct[3]
  )
  testthat::expect_equal(
    out$manure_n2o_indirect_pasture[3],
    out$manure_n2o_indirect[3]
  )
})

testthat::test_that("the single indirect form also reports grazing N2O", {
  data <- tibble::tribble(
    ~species,       ~species_gen, ~heads, ~n_excretion,
    "Dairy Cattle", "Cattle",     100,    50
  )
  out <- whep:::.calc_indirect_n2o(
    data,
    options = list(indirect_n2o_fractions = "single")
  )
  testthat::expect_equal(
    out$manure_n2o_indirect_pasture,
    out$manure_n2o_indirect * .global_pasture_share("Cattle"),
    tolerance = 1e-12
  )
})

testthat::test_that("both tiers carry the grazing N2O columns", {
  tier1 <- tibble::tribble(
    ~species,      ~heads,
    "Sheep",       1000,
    "Pigs",        1000
  ) |>
    whep::calculate_manure_emissions(
      tier = 1,
      options = list(nex_missing = "as_shipped")
    )
  testthat::expect_true(all(
    c("manure_n2o_direct_pasture", "manure_n2o_indirect_pasture") %in%
      names(tier1)
  ))
  testthat::expect_true(all(
    tier1$manure_n2o_direct_pasture + tier1$manure_n2o_indirect_pasture <=
      tier1$manure_n2o_total
  ))
  testthat::expect_true(all(tier1$manure_n2o_direct_pasture > 0))
})

testthat::test_that("unavailable Tier 1 Nex requires an explicit policy", {
  data <- tibble::tribble(
    ~species, ~species_gen, ~region, ~heads,
    "Buffalo", "Buffalo", "North America", 3,
    "Buffalo", "Buffalo", "Oceania", 4,
    "Geese", "Poultry", "Asia", 5,
    "Sheep", "Sheep", NA_character_, 6
  )
  err <- rlang::catch_cnd(whep:::.join_n_excretion_tier1(data))
  testthat::expect_s3_class(err, "whep_missing_nex")
  if (inherits(err, "whep_missing_nex")) {
    testthat::expect_equal(err$missing_coefficients$species, data$species)
    testthat::expect_equal(err$missing_coefficients$region, data$region)
    testthat::expect_equal(err$missing_coefficients$heads, data$heads)
  }
  explicit <- whep:::.join_n_excretion_tier1(
    data,
    nex_missing = "as_shipped"
  )
  testthat::expect_equal(explicit$n_excretion, c(55, 55, 0.7, 12))
  testthat::expect_true(all(grepl(
    "nex_as_shipped_fallback",
    explicit$method_manure_n2o
  )))
})

testthat::test_that("legacy Nex opt-in still refuses an unknown coefficient", {
  data <- tibble::tibble(
    species = "Unknown animal",
    species_gen = "Unknown animal",
    region = "Asia",
    heads = 1
  )
  testthat::expect_error(
    whep:::.join_n_excretion_tier1(data, nex_missing = "as_shipped"),
    class = "whep_missing_nex"
  )
})

testthat::test_that("the manure engine validates and passes missing Nex policy", {
  data <- tibble::tibble(species = "Geese", iso3 = "IND", heads = 1)
  testthat::expect_error(
    whep::calculate_manure_emissions(data, tier = 1),
    class = "whep_missing_nex"
  )
  result <- whep::calculate_manure_emissions(
    data,
    tier = 1,
    options = list(nex_missing = "as_shipped")
  )
  testthat::expect_equal(result$n_excretion, 0.7)
  testthat::expect_match(result$method_manure_n2o, "nex_as_shipped_fallback")
  testthat::expect_error(
    whep::calculate_manure_emissions(
      data,
      tier = 1,
      options = list(nex_missing = "unknown")
    ),
    class = "rlang_error"
  )
})

testthat::test_that("Nex policies agree on covered rows and preserve empty input", {
  data <- tibble::tibble(
    species = "Sheep",
    species_gen = "Sheep",
    region = "Western Europe",
    heads = 100
  )
  strict <- whep:::.join_n_excretion_tier1(data)
  hybrid <- whep:::.join_n_excretion_tier1(data, nex_missing = "as_shipped")
  testthat::expect_identical(strict, hybrid)
  testthat::expect_equal(strict$n_excretion, 0.36 * 40 / 1000 * 365)
  testthat::expect_equal(strict$method_manure_n2o, "nex_ipcc_2019")
  empty <- whep:::.join_n_excretion_tier1(data[0, ])
  testthat::expect_equal(nrow(empty), 0L)
  testthat::expect_true("n_excretion" %in% names(empty))
})

testthat::test_that("calculate_manure_emissions matches area_code runs natively on polity_code", {
  pol_t1 <- tibble::tribble(
    ~species,       ~polity_code,     ~heads,
    "Dairy Cattle", "DEU-1990-2025",  1000,
    "Beef Cattle",  "IND-1949-2025",  2000,
    "Sheep",        "BRA-1909-2025",  5000,
    "Dairy Cattle", "F228-1945-1991", 1500
  )
  area_t1 <- tibble::tribble(
    ~species,       ~area_code, ~heads,
    "Dairy Cattle", 79L,        1000,
    "Beef Cattle",  100L,       2000,
    "Sheep",        21L,        5000,
    "Dairy Cattle", 228L,       1500
  )

  res_pol_t1 <- whep::calculate_manure_emissions(pol_t1, tier = 1)
  res_area_t1 <- whep::calculate_manure_emissions(area_t1, tier = 1)

  testthat::expect_false("area_code" %in% names(res_pol_t1))
  testthat::expect_equal(
    res_pol_t1$manure_ch4_tier1,
    res_area_t1$manure_ch4_tier1
  )
  testthat::expect_equal(
    res_pol_t1$manure_n2o_total,
    res_area_t1$manure_n2o_total
  )

  pol_t2 <- tibble::tribble(
    ~species,       ~cohort,        ~polity_code,    ~heads, ~diet_quality, ~milk_yield_kg_day,
    "Dairy Cattle", "Adult Female", "DEU-1990-2025", 1000,   "High",        20,
    "Beef Cattle",  "Adult Female", "IND-1949-2025", 2000,   "Medium",      0
  )
  area_t2 <- tibble::tribble(
    ~species,       ~cohort,        ~area_code, ~heads, ~diet_quality, ~milk_yield_kg_day,
    "Dairy Cattle", "Adult Female", 79L,        1000,   "High",        20,
    "Beef Cattle",  "Adult Female", 100L,       2000,   "Medium",      0
  )

  opts <- list(mms_region = "resolve")
  res_pol_t2 <- whep::calculate_manure_emissions(
    pol_t2,
    tier = 2,
    options = opts
  )
  res_area_t2 <- whep::calculate_manure_emissions(
    area_t2,
    tier = 2,
    options = opts
  )

  testthat::expect_false("area_code" %in% names(res_pol_t2))
  testthat::expect_equal(
    res_pol_t2$manure_ch4_tier2,
    res_area_t2$manure_ch4_tier2
  )
  testthat::expect_equal(
    res_pol_t2$manure_n2o_total,
    res_area_t2$manure_n2o_total
  )
})

testthat::test_that("calculate_manure_emissions achieves exact (polity_code, year) parity and invariants", {
  pol_t1 <- tibble::tribble(
    ~year, ~polity_code,     ~species,       ~heads,
    1980L, "BLX-1850-1999",  "Dairy Cattle", 500,
    1980L, "F51-1947-1993",  "Dairy Cattle", 600,
    1980L, "F228-1945-1991", "Dairy Cattle", 1500,
    1980L, "F248-1947-1991", "Beef Cattle",  800,
    2020L, "DEU-1990-2025",  "Dairy Cattle", 1000,
    2020L, "IND-1949-2025",  "Buffalo",      2000,
    2020L, "BRA-1909-2025",  "Sheep",        3000
  )
  area_t1 <- tibble::tribble(
    ~year, ~area_code, ~species,       ~heads,
    1980L, 15L,        "Dairy Cattle", 500,
    1980L, 51L,        "Dairy Cattle", 600,
    1980L, 228L,       "Dairy Cattle", 1500,
    1980L, 248L,       "Beef Cattle",  800,
    2020L, 79L,        "Dairy Cattle", 1000,
    2020L, 100L,       "Buffalo",      2000,
    2020L, 21L,        "Sheep",        3000
  )

  res_pol <- whep::calculate_manure_emissions(pol_t1, tier = 1)
  res_area <- whep::calculate_manure_emissions(area_t1, tier = 1)

  testthat::expect_false("area_code" %in% names(res_pol))
  testthat::expect_equal(res_pol$manure_ch4_tier1, res_area$manure_ch4_tier1)
  testthat::expect_equal(res_pol$n_excretion, res_area$n_excretion)
  testthat::expect_equal(res_pol$manure_n2o_direct, res_area$manure_n2o_direct)
  testthat::expect_equal(
    res_pol$manure_n2o_indirect,
    res_area$manure_n2o_indirect
  )
  testthat::expect_equal(res_pol$manure_n2o_total, res_area$manure_n2o_total)
  testthat::expect_equal(
    res_pol$manure_n2o_total,
    res_pol$manure_n2o_direct + res_pol$manure_n2o_indirect
  )
  testthat::expect_true(all(
    res_pol$manure_n2o_direct_pasture + res_pol$manure_n2o_indirect_pasture <=
      res_pol$manure_n2o_total
  ))

  # Missing Tier 1 Nex reports polity_code (and never area_code) even when a
  # legacy caller supplied (area_code, year).
  err_pol <- rlang::catch_cnd(whep::calculate_manure_emissions(
    tibble::tibble(
      year = 2020L,
      polity_code = "IND-1949-2025",
      species = "Geese",
      heads = 10
    ),
    tier = 1
  ))
  err_area <- rlang::catch_cnd(whep::calculate_manure_emissions(
    tibble::tibble(
      year = 2020L,
      area_code = 100L,
      species = "Geese",
      heads = 10
    ),
    tier = 1
  ))
  testthat::expect_s3_class(err_pol, "whep_missing_nex")
  testthat::expect_s3_class(err_area, "whep_missing_nex")
  testthat::expect_false("area_code" %in% names(err_pol$missing_coefficients))
  testthat::expect_false("area_code" %in% names(err_area$missing_coefficients))
  testthat::expect_identical(
    err_pol$missing_coefficients$polity_code,
    "IND-1949-2025"
  )
  testthat::expect_identical(
    err_area$missing_coefficients$polity_code,
    "IND-1949-2025"
  )

  # mms_region = "resolve" honours pure polity_code natively and warns on a
  # retired polity_area_code-only frame.
  pol_t2 <- tibble::tibble(
    year = 2020L,
    polity_code = "DEU-1990-2025",
    species = "Dairy Cattle",
    cohort = "Adult Female",
    heads = 1000,
    diet_quality = "High",
    milk_yield_kg_day = 20
  )
  out_pol <- whep::calculate_manure_emissions(
    pol_t2,
    tier = 2,
    options = list(mms_region = "resolve")
  )
  testthat::expect_false("area_code" %in% names(out_pol))
  testthat::expect_identical(out_pol$method_mms, "gleam_2_0/region_specific")

  pac_only <- dairy_tier2_fixture() |>
    dplyr::mutate(polity_area_code = 228L)
  testthat::expect_warning(
    whep::calculate_manure_emissions(
      pac_only,
      tier = 2,
      options = list(mms_region = "resolve")
    ),
    class = "whep_no_region_key"
  )
})

# Opt-in grazing N2O exclusion (whep#1524) ------------------------------------

testthat::test_that("pasture_n2o default is identical to explicit include", {
  t1_in <- tibble::tribble(
    ~year, ~polity_code,    ~species,            ~heads,
    2020L, "DEU-1990-2025", "Cattle, dairy",     1000,
    2020L, "DEU-1990-2025", "Sheep",             500,
    2020L, "KEN-1963-2025", "Camels",            200,
    2020L, "DEU-1990-2025", "Pigs",              1000
  )
  t1_def <- whep::calculate_livestock_emissions(t1_in, tier = 1)
  t1_inc <- whep::calculate_livestock_emissions(
    t1_in,
    tier = 1,
    options = list(pasture_n2o = "include")
  )
  testthat::expect_identical(t1_def, t1_inc)
  testthat::expect_false(any(grepl(
    "pasture_n2o_excluded",
    t1_def$method_manure_n2o,
    fixed = TRUE
  )))

  t2_in <- dairy_tier2_fixture()
  t2_def <- whep::calculate_livestock_emissions(t2_in, tier = 2)
  t2_inc <- whep::calculate_livestock_emissions(
    t2_in,
    tier = 2,
    options = list(pasture_n2o = "include")
  )
  testthat::expect_identical(t2_def, t2_inc)
})

testthat::test_that("pasture_n2o = 'exclude' removes exactly the PRP share", {
  t1_in <- tibble::tribble(
    ~year, ~polity_code,    ~species,            ~heads,
    2020L, "DEU-1990-2025", "Cattle, dairy",     1000,
    2020L, "BRA-1909-2025", "Cattle, non-dairy", 1000,
    2020L, "DEU-1990-2025", "Sheep",             500,
    2020L, "KEN-1963-2025", "Camels",            200,
    2020L, "DEU-1990-2025", "Pigs",              1000
  )
  incl <- whep::calculate_livestock_emissions(t1_in, tier = 1)
  excl <- whep::calculate_livestock_emissions(
    t1_in,
    tier = 1,
    options = list(pasture_n2o = "exclude")
  )

  # Pasture columns are zeroed and the exclusion is stamped once per row.
  testthat::expect_identical(
    excl$manure_n2o_direct_pasture,
    rep(0, nrow(t1_in))
  )
  testthat::expect_identical(
    excl$manure_n2o_indirect_pasture,
    rep(0, nrow(t1_in))
  )
  stamp_hits <- stringr::str_count(
    excl$method_manure_n2o,
    stringr::fixed("pasture_n2o_excluded")
  )
  testthat::expect_identical(stamp_hits, rep(1L, nrow(t1_in)))

  # Managed (excluded) + grazing (pasture) partitions sum exactly to total.
  testthat::expect_equal(
    excl$manure_n2o_direct + incl$manure_n2o_direct_pasture,
    incl$manure_n2o_direct,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    excl$manure_n2o_indirect + incl$manure_n2o_indirect_pasture,
    incl$manure_n2o_indirect,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    excl$manure_n2o_total +
      incl$manure_n2o_direct_pasture +
      incl$manure_n2o_indirect_pasture,
    incl$manure_n2o_total,
    tolerance = 1e-12
  )

  # 100%-pasture species (Camels) reach exact zero with no floating residue.
  camel_row <- which(excl$species == "Camels")
  testthat::expect_identical(excl$manure_n2o_direct[camel_row], 0)
  testthat::expect_identical(excl$manure_n2o_indirect[camel_row], 0)
  testthat::expect_identical(excl$manure_n2o_total[camel_row], 0)

  # CH4 is unchanged: IPCC Ch. 10 includes Pasture/Range/Paddock CH4 (3A2).
  testthat::expect_identical(excl$enteric_ch4_tier1, incl$enteric_ch4_tier1)
  testthat::expect_identical(excl$manure_ch4_tier1, incl$manure_ch4_tier1)

  # Same exact partition at Tier 2 and under indirect_n2o_fractions = "single".
  t2_incl <- whep::calculate_livestock_emissions(
    dairy_tier2_fixture(),
    tier = 2
  )
  t2_excl <- whep::calculate_livestock_emissions(
    dairy_tier2_fixture(),
    tier = 2,
    options = list(pasture_n2o = "exclude")
  )
  testthat::expect_equal(
    t2_excl$manure_n2o_total +
      t2_incl$manure_n2o_direct_pasture +
      t2_incl$manure_n2o_indirect_pasture,
    t2_incl$manure_n2o_total,
    tolerance = 1e-12
  )
  testthat::expect_identical(
    t2_excl$manure_ch4_tier2,
    t2_incl$manure_ch4_tier2
  )

  single_incl <- whep::calculate_manure_emissions(
    t1_in,
    tier = 1,
    options = list(indirect_n2o_fractions = "single")
  )
  single_excl <- whep::calculate_manure_emissions(
    t1_in,
    tier = 1,
    options = list(
      indirect_n2o_fractions = "single",
      pasture_n2o = "exclude"
    )
  )
  testthat::expect_equal(
    single_excl$manure_n2o_indirect + single_incl$manure_n2o_indirect_pasture,
    single_incl$manure_n2o_indirect,
    tolerance = 1e-12
  )
  testthat::expect_identical(single_excl$manure_n2o_indirect[camel_row], 0)
})

testthat::test_that("pasture_n2o = 'exclude' propagates to GHG extension", {
  prod <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~unit,   ~value,
    2020L, "DEU-1990-2025", 960L,           "heads", 1000,
    2020L, "BRA-1909-2025", 961L,           "heads", 1000
  )
  ext_incl <- whep::build_livestock_ghg_extension(
    tier = 1,
    gwp = "ar6",
    data = list(primary_prod = prod)
  )
  ext_excl <- whep::build_livestock_ghg_extension(
    tier = 1,
    gwp = "ar6",
    options = list(pasture_n2o = "exclude"),
    data = list(primary_prod = prod)
  )
  emis <- whep::prepare_livestock_emissions(prod, expand_cohorts = FALSE) |>
    whep::calculate_livestock_emissions(tier = 1) |>
    dplyr::arrange(polity_code, item_cbs_code)
  ext_incl <- dplyr::arrange(ext_incl, polity_code, item_cbs_code)
  ext_excl <- dplyr::arrange(ext_excl, polity_code, item_cbs_code)

  pasture_co2e <- (emis$manure_n2o_direct_pasture +
    emis$manure_n2o_indirect_pasture) *
    273
  testthat::expect_equal(
    ext_incl$impact_u - ext_excl$impact_u,
    pasture_co2e,
    tolerance = 1e-9
  )
})

testthat::test_that("an unknown pasture_n2o value aborts", {
  testthat::expect_error(
    whep:::.manure_options(list(pasture_n2o = "zero")),
    "pasture_n2o"
  )
})

# whep#1589: selectable IPCC 2006 Tier 1 N excretion (Table 10.19 x Annex 10A.2)

testthat::test_that("nex_source = 'ipcc_2006' computes exact Eq. 10.30 values", {
  # Direct printed values from IPCC (2006) Vol. 4 Ch. 10:
  # Table 10.19 (p. 10.59) x Annex 10A.2 Tables 10A-4 to 10A-9 (pp. 10.77-10.82).
  # Table 10.19 has 8 region columns; Indian Subcontinent uses the Asia column
  # paired with the Indian Subcontinent (Tables 10A-4..8) or Developing
  # (Table 10A-9) TAM row.
  data <- tibble::tribble(
    ~species,             ~polity_code,    ~expected_rate, ~expected_tam,
    "Dairy Cattle",       "USA-1959-2025", 0.44,           604,
    "Dairy Cattle",       "DEU-1990-2025", 0.48,           600,
    "Dairy Cattle",       "IND-1949-2025", 0.47,           275,
    "Dairy Cattle",       "KEN-1963-2025", 0.60,           275,
    "Cattle, non-dairy",  "USA-1959-2025", 0.31,           389,
    "Cattle, non-dairy",  "AUS-1901-2025", 0.50,           330,
    "Cattle, non-dairy",  "IND-1949-2025", 0.34,           110,
    "Buffalo",            "DEU-1990-2025", 0.32,           380,
    "Buffalo",            "IND-1949-2025", 0.32,           295,
    "Buffalo",            "CHN-1950-2025", 0.32,           380,
    "Pigs",               "USA-1959-2025", 0.42,            46,
    "Pigs",               "BRA-1909-2025", 1.57,            28,
    "Pigs",               "CHN-1950-2025", 0.42,            28,
    "Hogs",               "USA-1959-2025", 0.24,           198,
    "Hogs",               "DEU-1990-2025", 0.42,           198,
    "Hogs",               "CHN-1950-2025", 0.24,            28,
    "Sheep",              "USA-1959-2025", 0.42,            48.5,
    "Sheep",              "DEU-1990-2025", 0.85,            48.5,
    "Sheep",              "AUS-1901-2025", 1.13,            48.5,
    "Sheep",              "IND-1949-2025", 1.17,            28,
    "Goats",              "USA-1959-2025", 0.45,            38.5,
    "Goats",              "DEU-1990-2025", 1.28,            38.5,
    "Goats",              "AUS-1901-2025", 1.42,            38.5,
    "Goats",              "KEN-1963-2025", 1.37,            30,
    "Horses",             "DEU-1990-2025", 0.26,           377,
    "Horses",             "BRA-1909-2025", 0.46,           238,
    "Asses",              "USA-1959-2025", 0.30,           130,
    "Mules",              "BRA-1909-2025", 0.46,           130,
    "Camels",             "AUS-1901-2025", 0.38,           217,
    "Camels",             "KEN-1963-2025", 0.46,           217,
    "Chickens, layers",   "USA-1959-2025", 0.83,             1.8,
    "Chickens, layers",   "DEU-1990-2025", 0.96,             1.8,
    "Chickens, broilers", "USA-1959-2025", 1.10,             0.9,
    "Turkeys",            "DEU-1990-2025", 0.74,             6.8,
    "Ducks",              "AUS-1901-2025", 0.83,             2.7
  ) |>
    dplyr::mutate(heads = 1000)

  res_2006 <- whep::calculate_manure_emissions(
    data,
    tier = 1,
    options = list(nex_source = "ipcc_2006")
  )
  res_2019 <- whep::calculate_manure_emissions(
    data,
    tier = 1,
    options = list(nex_source = "ipcc_2019")
  )
  res_default <- whep::calculate_manure_emissions(data, tier = 1)

  # Policy 18: default remains ipcc_2019 bit-for-bit identical.
  testthat::expect_identical(res_default, res_2019)
  testthat::expect_false("area_code" %in% names(res_2006))

  expected_nex <- data$expected_rate * data$expected_tam / 1000 * 365
  testthat::expect_equal(res_2006$n_excretion, expected_nex, tolerance = 1e-12)
  testthat::expect_true(all(
    stringr::str_detect(res_2006$method_manure_n2o, "nex_ipcc_2006")
  ))
  testthat::expect_false(any(
    stringr::str_detect(res_2006$method_manure_n2o, "nex_ipcc_2019")
  ))

  # Tier 1 manure N2O scales linearly with Nex (same MMS, EF3, indirect EFs).
  testthat::expect_equal(
    res_2006$manure_n2o_total / res_2019$manure_n2o_total,
    res_2006$n_excretion / res_2019$n_excretion,
    tolerance = 1e-12
  )

  # Sheep and goats outside North America sit ~2.6-5.0x higher in 2006 than 2019.
  sg_non_na <- data$species %in%
    c("Sheep", "Goats") &
    data$polity_code != "USA-1959-2025"
  ratios <- res_2006$n_excretion[sg_non_na] / res_2019$n_excretion[sg_non_na]
  testthat::expect_true(all(ratios > 2.5 & ratios < 5.2))
})

testthat::test_that("nex_source = 'ipcc_2006' enforces strict missing-cell policy", {
  # IPCC (2006) omits Geese, prints Buffalo TAM as (not applicable) in North
  # America, Oceania and Africa (Table 10A-6), prints Developing Poultry TAM as
  # NR (Table 10A-9), and publishes no aggregate Chickens mass column.
  unsupported <- tibble::tribble(
    ~species,             ~species_gen, ~region,               ~heads,
    "Geese",              "Poultry",    "Asia",                500,
    "Buffalo",            "Buffalo",    "North America",       10,
    "Buffalo",            "Buffalo",    "Oceania",             163,
    "Buffalo",            "Buffalo",    "Africa",              25,
    "Chickens, layers",   "Poultry",    "Asia",                1000,
    "Chickens, broilers", "Poultry",    "Indian Subcontinent", 1000,
    "Turkeys",            "Poultry",    "Latin America",       200,
    "Ducks",              "Poultry",    "Middle East",         300,
    "Chickens",           "Poultry",    "Western Europe",      400,
    "Sheep",              "Sheep",      NA_character_,         100
  )

  err <- rlang::catch_cnd(
    whep:::.join_n_excretion_tier1(unsupported, nex_source = "ipcc_2006")
  )
  testthat::expect_s3_class(err, "whep_missing_nex")
  testthat::expect_equal(nrow(err$missing_coefficients), nrow(unsupported))
  testthat::expect_equal(err$missing_coefficients$species, unsupported$species)
  testthat::expect_equal(err$missing_coefficients$region, unsupported$region)
  testthat::expect_equal(err$missing_coefficients$heads, unsupported$heads)

  # Explicit fallback to as_shipped stamps every missing row as fallback.
  hybrid <- whep:::.join_n_excretion_tier1(
    unsupported,
    nex_source = "ipcc_2006",
    nex_missing = "as_shipped"
  )
  testthat::expect_false(anyNA(hybrid$n_excretion))
  testthat::expect_true(all(
    grepl("nex_as_shipped_fallback", hybrid$method_manure_n2o)
  ))
  testthat::expect_false(any(
    grepl("nex_ipcc_2006", hybrid$method_manure_n2o)
  ))

  # Unknown species absent from both IPCC 2006 and as_shipped still aborts.
  unknown <- tibble::tibble(
    species = "Unknown animal",
    species_gen = "Unknown animal",
    region = "Asia",
    heads = 1
  )
  testthat::expect_error(
    whep:::.join_n_excretion_tier1(
      unknown,
      nex_source = "ipcc_2006",
      nex_missing = "as_shipped"
    ),
    class = "whep_missing_nex"
  )

  # Invalid nex_source aborts in both public options and direct helper.
  testthat::expect_error(
    whep:::.join_n_excretion_tier1(unsupported[0, ], nex_source = "invalid"),
    class = "rlang_error"
  )

  # Empty input returns 0 rows cleanly under ipcc_2006.
  empty <- whep:::.join_n_excretion_tier1(
    unsupported[0, ],
    nex_source = "ipcc_2006"
  )
  testthat::expect_equal(nrow(empty), 0L)
  testthat::expect_true("n_excretion" %in% names(empty))
})

# whep#1935: opt-in distinct camelid mapping and visible legacy borrowing ------

testthat::test_that(".get_general_species separates Camelids, other under distinct mode", {
  inputs <- c(
    "Camelids, other",
    "Camelids other",
    "Camels",
    "Rabbits and hares",
    "Llamas"
  )

  # Policy 18 default keeps historical behaviour bit-for-bit unchanged.
  testthat::expect_identical(
    whep:::.get_general_species(inputs),
    c("Camels", "Camels", "Camels", "Rabbits and hares", "Llamas")
  )
  testthat::expect_identical(
    whep:::.get_general_species(inputs, camelid_mapping = "legacy_camels"),
    whep:::.get_general_species(inputs)
  )

  # Opt-in distinct mode keeps other camelids separate without touching Camels.
  testthat::expect_identical(
    whep:::.get_general_species(inputs, camelid_mapping = "distinct"),
    c(
      "Camelids, other",
      "Camelids, other",
      "Camels",
      "Rabbits and hares",
      "Llamas"
    )
  )
  testthat::expect_error(
    whep:::.get_general_species(inputs, camelid_mapping = "invalid"),
    class = "rlang_error"
  )
})

testthat::test_that("camelid_mapping = 'distinct' prevents silent camel borrowing", {
  camelid_df <- tibble::tibble(
    year = 2020L,
    polity_code = "PER-1942-2025",
    species = "Camelids, other",
    heads = 1000
  )
  camel_df <- dplyr::mutate(camelid_df, species = "Camels")

  # Default legacy_camels reproduces exact camel numbers but warns once and
  # stamps both manure method columns instead of borrowing silently.
  warn_state <- new.env(parent = emptyenv())
  warn_state$msgs <- character()
  res_legacy <- withCallingHandlers(
    whep::calculate_manure_emissions(camelid_df, tier = 1),
    warning = function(w) {
      if (inherits(w, "whep_camelid_borrowed_camels")) {
        warn_state$msgs <- c(warn_state$msgs, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    }
  )
  res_camels <- whep::calculate_manure_emissions(camel_df, tier = 1)

  testthat::expect_length(warn_state$msgs, 1L)
  testthat::expect_identical(res_legacy$species_gen, "Camels")
  testthat::expect_identical(
    res_legacy$manure_ch4_tier1,
    res_camels$manure_ch4_tier1
  )
  testthat::expect_identical(res_legacy$n_excretion, res_camels$n_excretion)
  testthat::expect_identical(
    res_legacy$manure_n2o_total,
    res_camels$manure_n2o_total
  )
  testthat::expect_match(
    res_legacy$method_manure_ch4,
    "camelid_borrowed_camels",
    fixed = TRUE
  )
  testthat::expect_match(
    res_legacy$method_manure_n2o,
    "camelid_borrowed_camels",
    fixed = TRUE
  )
  testthat::expect_false(grepl(
    "camelid_borrowed_camels",
    res_camels$method_manure_n2o,
    fixed = TRUE
  ))

  # Distinct mode refuses to borrow camel Tier 1 N excretion (whep_missing_nex).
  err <- rlang::catch_cnd(whep::calculate_manure_emissions(
    camelid_df,
    tier = 1,
    options = list(camelid_mapping = "distinct")
  ))
  testthat::expect_s3_class(err, "whep_missing_nex")
  testthat::expect_identical(
    err$missing_coefficients$species,
    "Camelids, other"
  )
  testthat::expect_identical(
    err$missing_coefficients$category,
    "Camelids, other"
  )

  # Even when a frame arrives with pre-computed species_gen = "Camels",
  # distinct mode still un-borrows it.
  pre_keyed <- dplyr::mutate(camelid_df, species_gen = "Camels")
  testthat::expect_error(
    whep:::.calc_manure_n2o_tier1(
      pre_keyed,
      options = list(camelid_mapping = "distinct")
    ),
    class = "whep_missing_nex"
  )

  # Tier 1 manure CH4 and enteric CH4 do not borrow camel EFs under distinct.
  ch4_distinct <- whep:::.calc_manure_ch4_tier1(
    camelid_df,
    options = list(camelid_mapping = "distinct")
  )
  testthat::expect_identical(ch4_distinct$species_gen, "Camelids, other")
  testthat::expect_true(is.na(ch4_distinct$manure_ef_kgch4))

  ent_distinct <- whep::calculate_enteric_ch4(
    camelid_df,
    tier = 1,
    options = list(camelid_mapping = "distinct")
  )
  testthat::expect_identical(ent_distinct$species_gen, "Camelids, other")
  testthat::expect_true(is.na(ent_distinct$enteric_ef_kgch4))

  # Full Tier 1 livestock pipeline warns once across enteric + manure and stamps
  # all three method columns under legacy_camels.
  full_state <- new.env(parent = emptyenv())
  full_state$n <- 0L
  full_legacy <- withCallingHandlers(
    whep::calculate_livestock_emissions(camelid_df, tier = 1),
    warning = function(w) {
      if (inherits(w, "whep_camelid_borrowed_camels")) {
        full_state$n <- full_state$n + 1L
        invokeRestart("muffleWarning")
      }
    }
  )
  testthat::expect_identical(full_state$n, 1L)
  testthat::expect_match(full_legacy$method_enteric, "camelid_borrowed_camels")
  testthat::expect_match(
    full_legacy$method_manure_ch4,
    "camelid_borrowed_camels"
  )
  testthat::expect_match(
    full_legacy$method_manure_n2o,
    "camelid_borrowed_camels"
  )

  # Real Camels and covered species are completely unchanged between modes.
  covered <- tibble::tribble(
    ~year, ~polity_code,    ~species,        ~heads,
    2020L, "KEN-1963-2025", "Camels",        500,
    2020L, "DEU-1990-2025", "Cattle, dairy", 1000,
    2020L, "BRA-1909-2025", "Sheep",         800
  )
  testthat::expect_identical(
    whep::calculate_manure_emissions(covered, tier = 1),
    whep::calculate_manure_emissions(
      covered,
      tier = 1,
      options = list(camelid_mapping = "distinct")
    )
  )

  # Invalid camelid_mapping aborts via manure options validation.
  testthat::expect_error(
    whep:::.manure_options(list(camelid_mapping = "unknown")),
    class = "rlang_error"
  )
})

# Offline invariants and edge cases --------------------------------------------

.inv_t1_herd <- function() {
  tibble::tribble(
    ~id, ~polity_code,    ~species,             ~heads,
    1L,  "DEU-1990-2025", "Cattle, dairy",      1200,
    2L,  "IND-1949-2025", "Cattle, non-dairy",  2500,
    3L,  "IND-1949-2025", "Buffalo",             800,
    4L,  "BRA-1909-2025", "Sheep",              3000,
    5L,  "KEN-1963-2025", "Goats",              1500,
    6L,  "USA-1959-2025", "Pigs",               4000,
    7L,  "DEU-1990-2025", "Hogs",                400,
    8L,  "DEU-1990-2025", "Chickens, layers",   9000,
    9L,  "USA-1959-2025", "Chickens, broilers", 7000,
    10L, "BRA-1909-2025", "Horses",              300,
    11L, "KEN-1963-2025", "Camels",              200
  )
}

.inv_t2_herd <- function() {
  tibble::tribble(
    ~id, ~polity_code,    ~species,            ~cohort,        ~weight, ~milk_yield_kg_day, ~diet_quality, ~heads,
    1L,  "DEU-1990-2025", "Dairy Cattle",      "Adult Female",     600,                 22, "High",           500,
    2L,  "BRA-1909-2025", "Cattle, non-dairy", "Adult Male",       480,                  0, "Medium",         800,
    3L,  "IND-1949-2025", "Buffalo",           "Adult Female",     450,                  5, "Low",            400,
    4L,  "AUS-1901-2025", "Sheep",             "Adult Female",      50,                  0, "Medium",        1500,
    5L,  "KEN-1963-2025", "Goats",             "Adult Female",      35,                0.4, "Low",            900
  )
}

.inv_mark_restricted <- function(df) {
  df$data_access <- "restricted"
  out <- whep::whep_carry_access(df)
  out$data_access <- NULL
  out
}

testthat::test_that("MMS fractions sum to 1 across shipped and assumed groups", {
  shipped_sums <- whep::regional_mms_distribution |>
    dplyr::summarise(
      total_frac = sum(.data$fraction),
      min_frac = min(.data$fraction),
      .by = c("source", "region", "species")
    )
  testthat::expect_true(all(shipped_sums$min_frac >= 0))
  testthat::expect_equal(
    shipped_sums$total_frac,
    rep(1, nrow(shipped_sums)),
    tolerance = 1e-6
  )

  assumed_sp <- whep:::.assumed_species_neighbours()$species_gen
  for (half in c("gleam_2_0", "placeholder")) {
    assumed <- whep:::.assumed_mms_shares(assumed_sp, mms_shares = half)
    sums <- assumed |>
      dplyr::summarise(
        total_frac = sum(.data$fraction),
        min_frac = min(.data$fraction),
        .by = "species_gen"
      )
    testthat::expect_setequal(sums$species_gen, assumed_sp)
    testthat::expect_true(all(sums$min_frac >= 0))
    testthat::expect_equal(
      sums$total_frac,
      rep(1, nrow(sums)),
      tolerance = 1e-12
    )
  }
})

testthat::test_that("Tier 2 N excretion conserves intake minus retention", {
  sp_tbl <- tibble::tribble(
    ~species,            ~species_gen,
    "Dairy Cattle",      "Cattle",
    "Cattle, non-dairy", "Cattle",
    "Buffalo",           "Buffalo",
    "Sheep",             "Sheep",
    "Goats",             "Goats",
    "Pigs",              "Swine",
    "Chickens, layers",  "Poultry",
    "Horses",            "Horses",
    "Camels",            "Camels",
    "Rabbits and hares", "Rabbits and hares",
    "Animals live nes",  "Animals live nes"
  )
  grid <- tidyr::crossing(
    sp_tbl,
    diet_quality = c("Low", "Medium", "High")
  ) |>
    dplyr::mutate(gross_energy = 150)

  out <- suppressWarnings(whep:::.calc_n_excretion(grid))
  days <- whep::livestock_constants$days_in_year

  testthat::expect_true(all(out$n_retention_frac >= 0))
  testthat::expect_true(all(out$n_retention_frac <= 1))
  testthat::expect_true(all(out$n_excretion >= 0))
  testthat::expect_true(all(out$n_excretion <= out$n_intake * days))
  testthat::expect_equal(
    out$n_excretion / days + out$n_intake * out$n_retention_frac,
    out$n_intake,
    tolerance = 1e-12
  )

  # Linearity in gross_energy and cp_percent.
  scaled_ge <- suppressWarnings(
    whep:::.calc_n_excretion(dplyr::mutate(grid, gross_energy = 150 * 2.5))
  )
  testthat::expect_equal(
    scaled_ge$n_intake,
    out$n_intake * 2.5,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    scaled_ge$n_excretion,
    out$n_excretion * 2.5,
    tolerance = 1e-12
  )

  scaled_cp <- suppressWarnings(
    whep:::.calc_n_excretion(
      dplyr::mutate(out, cp_percent = .data$cp_percent * 1.4)
    )
  )
  testthat::expect_equal(
    scaled_cp$n_excretion,
    out$n_excretion * 1.4,
    tolerance = 1e-12
  )
})

testthat::test_that("Tier 2 manure CH4 equals exact per-MMS pathway sum", {
  energy_df <- .inv_t2_herd() |>
    whep::estimate_energy_demand() |>
    dplyr::mutate(climate_zone = c("Cool", "Warm", "Warm", "Temperate", "Warm"))

  for (src in c("ipcc_2019", "ipcc_2006", "as_shipped")) {
    for (pbo in c("paired", "species")) {
      opts <- list(
        mcf_source = src,
        pasture_bo = pbo,
        mms_region = "resolve"
      )
      out <- whep:::.calc_manure_ch4_tier2(energy_df, options = opts)

      shares <- out |>
        dplyr::select("id", "species_gen", "region", "climate_zone") |>
        whep:::.resolve_mms_shares("region", shares = "gleam_2_0") |>
        dplyr::left_join(
          whep:::.mcf_table(src),
          by = c("mms_type", "climate_zone")
        ) |>
        dplyr::left_join(
          dplyr::select(
            out,
            "id",
            "volatile_solids",
            "methane_potential"
          ),
          by = "id"
        ) |>
        dplyr::mutate(
          eff_bo = if (identical(pbo, "paired")) {
            dplyr::coalesce(.data$paired_bo_m3_kg_vs, .data$methane_potential)
          } else {
            .data$methane_potential
          },
          ch4_stream = .data$volatile_solids *
            365 *
            0.67 *
            .data$fraction *
            (.data$mcf_percent / 100) *
            .data$eff_bo
        ) |>
        dplyr::summarise(
          expected_ch4 = sum(.data$ch4_stream),
          .by = "id"
        ) |>
        dplyr::arrange(.data$id)

      out_ord <- dplyr::arrange(out, .data$id)
      testthat::expect_equal(
        out_ord$manure_ch4_per_head,
        shares$expected_ch4,
        tolerance = 1e-12,
        label = paste(src, pbo)
      )
      testthat::expect_equal(
        out_ord$manure_ch4_tier2,
        out_ord$heads * out_ord$manure_ch4_per_head,
        tolerance = 1e-12
      )
    }
  }

  # Sheep Bo is 0.19, matching the IPCC 2019 paired pasture Bo exactly.
  sheep_in <- dplyr::filter(energy_df, .data$species == "Sheep")
  sh_pair <- whep:::.calc_manure_ch4_tier2(
    sheep_in,
    options = list(mcf_source = "ipcc_2019", pasture_bo = "paired")
  )
  sh_spec <- whep:::.calc_manure_ch4_tier2(
    sheep_in,
    options = list(mcf_source = "ipcc_2019", pasture_bo = "species")
  )
  testthat::expect_equal(
    sh_pair$manure_ch4_per_head,
    sh_spec$manure_ch4_per_head,
    tolerance = 1e-12
  )
})

testthat::test_that("Manure N2O obeys conservation, bounds, and partition", {
  sp_tbl <- tibble::tribble(
    ~species,             ~species_gen,
    "Dairy Cattle",       "Cattle",
    "Cattle, non-dairy",  "Cattle",
    "Buffalo",            "Buffalo",
    "Sheep",              "Sheep",
    "Goats",              "Goats",
    "Pigs",               "Swine",
    "Hogs",               "Swine",
    "Chickens, layers",   "Poultry",
    "Chickens, broilers", "Poultry",
    "Horses",             "Horses",
    "Mules",              "Mules and Asses",
    "Camels",             "Camels",
    "Rabbits and hares",  "Rabbits and hares",
    "Animals live nes",   "Animals live nes"
  )
  all_reg <- unique(whep::regional_mms_distribution$region)
  grid <- tidyr::crossing(sp_tbl, region = all_reg) |>
    dplyr::mutate(heads = 100, n_excretion = 40)

  for (ed in c("ipcc_2019", "ipcc_2006")) {
    for (fm in c("per_mms", "single")) {
      opts_inc <- list(
        indirect_n2o_source = ed,
        indirect_n2o_fractions = fm,
        pasture_n2o = "include"
      )
      opts_exc <- list(
        indirect_n2o_source = ed,
        indirect_n2o_fractions = fm,
        pasture_n2o = "exclude"
      )

      fracs <- whep:::.indirect_n2o_fractions(
        grid,
        whep:::.manure_options(opts_inc)
      )
      testthat::expect_true(all(fracs$frac_gas >= 0 & fracs$frac_gas <= 1))
      testthat::expect_true(all(fracs$frac_leach >= 0 & fracs$frac_leach <= 1))
      testthat::expect_true(all(fracs$frac_gas + fracs$frac_leach <= 1))

      inc <- suppressWarnings(
        grid |>
          whep:::.calc_direct_n2o(opts_inc) |>
          whep:::.calc_indirect_n2o(opts_inc) |>
          dplyr::mutate(
            manure_n2o_total = .data$manure_n2o_direct +
              .data$manure_n2o_indirect
          )
      )
      exc <- suppressWarnings(
        grid |>
          whep:::.calc_direct_n2o(opts_exc) |>
          whep:::.calc_indirect_n2o(opts_exc) |>
          dplyr::mutate(
            manure_n2o_total = .data$manure_n2o_direct +
              .data$manure_n2o_indirect
          )
      )

      testthat::expect_true(all(inc$manure_n2o_direct >= 0))
      testthat::expect_true(all(inc$manure_n2o_indirect >= 0))
      testthat::expect_true(all(exc$manure_n2o_direct >= 0))
      testthat::expect_true(all(exc$manure_n2o_indirect >= 0))
      testthat::expect_equal(
        exc$manure_n2o_direct + inc$manure_n2o_direct_pasture,
        inc$manure_n2o_direct,
        tolerance = 1e-12
      )
      testthat::expect_equal(
        exc$manure_n2o_indirect + inc$manure_n2o_indirect_pasture,
        inc$manure_n2o_indirect,
        tolerance = 1e-12
      )
      testthat::expect_equal(
        exc$manure_n2o_total +
          inc$manure_n2o_direct_pasture +
          inc$manure_n2o_indirect_pasture,
        inc$manure_n2o_total,
        tolerance = 1e-12
      )
      # Emitted N2O-N is strictly less than excreted N.
      n2o_n <- inc$manure_n2o_total * (28 / 44)
      excr_n <- inc$heads * inc$n_excretion
      testthat::expect_true(all(n2o_n >= 0 & n2o_n < excr_n))
    }
  }
})

testthat::test_that("Weighted MCF, slurry crust, and VS obey monotonicity", {
  all_sp <- unique(whep::regional_mms_distribution$species)
  for (src in c("ipcc_2019", "ipcc_2006", "as_shipped")) {
    for (sh in c("gleam_2_0", "placeholder")) {
      grid <- tidyr::expand_grid(
        species_gen = all_sp,
        climate_zone = c("Cool", "Temperate", "Warm")
      )
      out <- whep:::.calc_weighted_mcf(
        grid,
        options = list(mcf_source = src, mms_shares = sh)
      )
      wide <- tidyr::pivot_wider(
        dplyr::select(out, "species_gen", "climate_zone", "weighted_mcf"),
        names_from = "climate_zone",
        values_from = "weighted_mcf"
      )
      testthat::expect_true(all(wide$Cool <= wide$Temperate + 1e-12))
      testthat::expect_true(all(wide$Temperate <= wide$Warm + 1e-12))
    }
  }

  # Slurry crust monotonicity and exact midpoint across all covered species.
  base_n2o <- tibble::tibble(
    species_gen = all_sp,
    n_excretion = 50,
    heads = 100
  )
  c_none <- whep:::.calc_direct_n2o(
    base_n2o,
    options = list(slurry_crust = "none")
  )$manure_n2o_direct
  c_half <- whep:::.calc_direct_n2o(
    base_n2o,
    options = list(slurry_crust = "half")
  )$manure_n2o_direct
  c_all <- whep:::.calc_direct_n2o(
    base_n2o,
    options = list(slurry_crust = "all")
  )$manure_n2o_direct
  testthat::expect_true(all(c_none <= c_half + 1e-12))
  testthat::expect_true(all(c_half <= c_all + 1e-12))
  testthat::expect_equal(c_half, (c_none + c_all) / 2, tolerance = 1e-12)

  # Volatile solids decrease strictly as digestibility increases.
  vs_in <- tibble::tibble(
    species = rep("Dairy Cattle", 3),
    species_gen = rep("Cattle", 3),
    gross_energy = rep(200, 3),
    de_percent = c(55, 65, 75)
  )
  vs_out <- whep:::.calc_volatile_solids(vs_in)
  testthat::expect_gt(vs_out$volatile_solids[1], vs_out$volatile_solids[2])
  testthat::expect_gt(vs_out$volatile_solids[2], vs_out$volatile_solids[3])
})

testthat::test_that("Manure emissions scale linearly in heads and cohort_heads", {
  t1_base <- .inv_t1_herd()
  res1 <- whep::calculate_manure_emissions(t1_base, tier = 1)
  for (scale in c(0, 0.25, 3.7)) {
    res_k <- whep::calculate_manure_emissions(
      dplyr::mutate(t1_base, heads = .data$heads * scale),
      tier = 1
    )
    testthat::expect_identical(res_k$manure_ef_kgch4, res1$manure_ef_kgch4)
    testthat::expect_identical(res_k$n_excretion, res1$n_excretion)
    testthat::expect_equal(
      res_k$manure_ch4_tier1,
      res1$manure_ch4_tier1 * scale,
      tolerance = 1e-11
    )
    testthat::expect_equal(
      res_k$manure_n2o_direct,
      res1$manure_n2o_direct * scale,
      tolerance = 1e-11
    )
    testthat::expect_equal(
      res_k$manure_n2o_indirect,
      res1$manure_n2o_indirect * scale,
      tolerance = 1e-11
    )
    testthat::expect_equal(
      res_k$manure_n2o_total,
      res1$manure_n2o_total * scale,
      tolerance = 1e-11
    )
  }

  # cohort_heads overrides heads at both Tier 1 and Tier 2.
  coh_t1 <- dplyr::mutate(
    t1_base,
    cohort_heads = .data$heads * 0.3,
    heads = .data$heads * 99
  )
  res_coh1 <- whep::calculate_manure_emissions(coh_t1, tier = 1)
  testthat::expect_equal(
    res_coh1$manure_ch4_tier1,
    res1$manure_ch4_tier1 * 0.3,
    tolerance = 1e-11
  )
  testthat::expect_equal(
    res_coh1$manure_n2o_total,
    res1$manure_n2o_total * 0.3,
    tolerance = 1e-11
  )

  t2_base <- .inv_t2_herd()
  res2 <- whep::calculate_manure_emissions(t2_base, tier = 2)
  res2_k <- whep::calculate_manure_emissions(
    dplyr::mutate(t2_base, heads = .data$heads * 4.5),
    tier = 2
  )
  testthat::expect_equal(
    res2_k$volatile_solids,
    res2$volatile_solids,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    res2_k$manure_ch4_per_head,
    res2$manure_ch4_per_head,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    res2_k$manure_ch4_tier2,
    res2$manure_ch4_tier2 * 4.5,
    tolerance = 1e-11
  )
  testthat::expect_equal(
    res2_k$manure_n2o_total,
    res2$manure_n2o_total * 4.5,
    tolerance = 1e-11
  )
})

testthat::test_that("Splitting herds into duplicate rows conserves totals", {
  t1 <- .inv_t1_herd()
  t1_split <- dplyr::bind_rows(
    dplyr::mutate(t1, heads = .data$heads * 0.35),
    dplyr::mutate(t1, heads = .data$heads * 0.65)
  )
  out_single <- whep::calculate_manure_emissions(t1, tier = 1) |>
    dplyr::arrange(.data$id)
  out_split <- whep::calculate_manure_emissions(t1_split, tier = 1) |>
    dplyr::summarise(
      manure_ch4_tier1 = sum(.data$manure_ch4_tier1),
      manure_n2o_direct = sum(.data$manure_n2o_direct),
      manure_n2o_indirect = sum(.data$manure_n2o_indirect),
      manure_n2o_direct_pasture = sum(.data$manure_n2o_direct_pasture),
      manure_n2o_indirect_pasture = sum(.data$manure_n2o_indirect_pasture),
      manure_n2o_total = sum(.data$manure_n2o_total),
      .by = "id"
    ) |>
    dplyr::arrange(.data$id)

  for (col in c(
    "manure_ch4_tier1",
    "manure_n2o_direct",
    "manure_n2o_indirect",
    "manure_n2o_direct_pasture",
    "manure_n2o_indirect_pasture",
    "manure_n2o_total"
  )) {
    testthat::expect_equal(
      out_split[[col]],
      out_single[[col]],
      tolerance = 1e-11,
      label = col
    )
  }

  # Same additivity at Tier 2 with mixed covered + uncovered species.
  t2_mix <- dplyr::bind_rows(
    .inv_t2_herd(),
    tibble::tribble(
      ~id, ~polity_code,    ~species,           ~cohort,      ~weight, ~milk_yield_kg_day, ~diet_quality, ~heads,
      6L,  "USA-1959-2025", "Pigs",             NA_character_, NA_real_, NA_real_,         "Medium",       2000,
      7L,  "DEU-1990-2025", "Chickens, layers", NA_character_, NA_real_, NA_real_,         "Medium",       5000
    )
  )
  t2_split <- dplyr::bind_rows(
    dplyr::mutate(t2_mix, heads = .data$heads * 0.2),
    dplyr::mutate(t2_mix, heads = .data$heads * 0.8)
  )
  m_single <- suppressMessages(
    whep::calculate_manure_emissions(t2_mix, tier = 2)
  ) |>
    dplyr::arrange(.data$id)
  m_split <- suppressMessages(
    whep::calculate_manure_emissions(t2_split, tier = 2)
  ) |>
    dplyr::summarise(
      manure_ch4_tier2 = sum(.data$manure_ch4_tier2),
      manure_n2o_total = sum(.data$manure_n2o_total),
      .by = "id"
    ) |>
    dplyr::arrange(.data$id)

  testthat::expect_equal(
    m_split$manure_ch4_tier2,
    m_single$manure_ch4_tier2,
    tolerance = 1e-11
  )
  testthat::expect_equal(
    m_split$manure_n2o_total,
    m_single$manure_n2o_total,
    tolerance = 1e-11
  )
})

testthat::test_that("Manure emissions are permutation-invariant across shuffles", {
  t1 <- .inv_t1_herd()
  perm1 <- c(11L, 4L, 1L, 9L, 2L, 7L, 5L, 10L, 3L, 8L, 6L)

  r1_orig <- whep::calculate_manure_emissions(t1, tier = 1) |>
    dplyr::arrange(.data$id)
  r1_perm <- whep::calculate_manure_emissions(t1[perm1, ], tier = 1) |>
    dplyr::arrange(.data$id)
  testthat::expect_equal(r1_perm, r1_orig, tolerance = 1e-12)

  # Global (no region key) Tier 1 path is also permutation-invariant.
  t1_noreg <- dplyr::select(t1, -"polity_code")
  r1g_orig <- whep::calculate_manure_emissions(
    t1_noreg,
    tier = 1,
    options = list(nex_missing = "as_shipped")
  ) |>
    dplyr::arrange(.data$id)
  r1g_perm <- whep::calculate_manure_emissions(
    t1_noreg[perm1, ],
    tier = 1,
    options = list(nex_missing = "as_shipped")
  ) |>
    dplyr::arrange(.data$id)
  testthat::expect_equal(r1g_perm, r1g_orig, tolerance = 1e-12)

  # Tier 2 mixed covered + uncovered herd preserves exact values under shuffle.
  t2_mix <- dplyr::bind_rows(
    .inv_t2_herd(),
    tibble::tribble(
      ~id, ~polity_code,    ~species, ~cohort,      ~weight, ~milk_yield_kg_day, ~diet_quality, ~heads,
      6L,  "USA-1959-2025", "Pigs",   NA_character_, NA_real_, NA_real_,         "Medium",       2000,
      7L,  "BRA-1909-2025", "Horses", NA_character_, NA_real_, NA_real_,         "Medium",        300
    )
  )
  perm2 <- c(7L, 3L, 6L, 1L, 5L, 2L, 4L)
  r2_orig <- suppressMessages(
    whep::calculate_manure_emissions(
      t2_mix,
      tier = 2,
      options = list(mms_region = "resolve")
    )
  ) |>
    dplyr::arrange(.data$id)
  r2_perm <- suppressMessages(
    whep::calculate_manure_emissions(
      t2_mix[perm2, ],
      tier = 2,
      options = list(mms_region = "resolve")
    )
  ) |>
    dplyr::arrange(.data$id)
  testthat::expect_equal(r2_perm, r2_orig, tolerance = 1e-12)
})

testthat::test_that("0-row inputs return empty tibbles cleanly", {
  empty_t1 <- tibble::tibble(
    polity_code = character(),
    species = character(),
    heads = numeric()
  )
  empty_t1_nr <- tibble::tibble(species = character(), heads = numeric())
  empty_t2 <- tibble::tibble(
    polity_code = character(),
    species = character(),
    cohort = character(),
    weight = numeric(),
    diet_quality = character(),
    milk_yield_kg_day = numeric(),
    heads = numeric()
  )
  empty_ge <- tibble::tibble(
    species = character(),
    species_gen = character(),
    subcategory = character(),
    gross_energy = numeric(),
    de_percent = numeric(),
    diet_quality = character(),
    heads = numeric()
  )
  empty_n2o <- dplyr::mutate(empty_ge, n_excretion = numeric())

  out_t1 <- whep::calculate_manure_emissions(empty_t1, tier = 1)
  out_t1_nr <- whep::calculate_manure_emissions(empty_t1_nr, tier = 1)
  out_t2 <- whep::calculate_manure_emissions(empty_t2, tier = 2)
  out_ch4_1 <- whep:::.calc_manure_ch4_tier1(empty_t1)
  out_n2o_1 <- whep:::.calc_manure_n2o_tier1(empty_t1)
  out_ch4_2 <- whep:::.calc_manure_ch4_tier2(empty_ge)
  out_n2o_2 <- whep:::.calc_manure_n2o(empty_ge)
  out_mcf <- whep:::.calc_weighted_mcf(empty_ge)
  out_dir <- whep:::.calc_direct_n2o(empty_n2o)
  out_ind_m <- whep:::.calc_indirect_n2o(empty_n2o)
  out_ind_s <- whep:::.calc_indirect_n2o(
    empty_n2o,
    options = list(indirect_n2o_fractions = "single")
  )
  out_vs <- whep:::.calc_volatile_solids(empty_ge)
  out_nex <- whep:::.calc_n_excretion(empty_ge)
  out_bo <- whep:::.join_bo(empty_ge)

  for (res in list(
    out_t1,
    out_t1_nr,
    out_t2,
    out_ch4_1,
    out_n2o_1,
    out_ch4_2,
    out_n2o_2,
    out_mcf,
    out_dir,
    out_ind_m,
    out_ind_s,
    out_vs,
    out_nex,
    out_bo
  )) {
    testthat::expect_s3_class(res, "tbl_df")
    testthat::expect_identical(nrow(res), 0L)
  }
  testthat::expect_true(all(
    c("manure_ch4_tier1", "manure_n2o_direct", "manure_n2o_total") %in%
      names(out_t1)
  ))
  testthat::expect_true(all(
    c("manure_ch4_tier2", "manure_n2o_direct", "manure_n2o_total") %in%
      names(out_t2)
  ))
})

testthat::test_that("Zero, NA, NaN, and Inf inputs propagate cleanly", {
  num_t1 <- tibble::tibble(
    polity_code = rep("DEU-1990-2025", 4),
    species = rep("Dairy Cattle", 4),
    heads = c(0, NA_real_, NaN, Inf)
  )
  out1 <- whep::calculate_manure_emissions(num_t1, tier = 1)
  testthat::expect_identical(out1$manure_ch4_tier1[1], 0)
  testthat::expect_identical(out1$manure_n2o_direct[1], 0)
  testthat::expect_identical(out1$manure_n2o_indirect[1], 0)
  testthat::expect_identical(out1$manure_n2o_total[1], 0)
  testthat::expect_true(is.finite(out1$manure_ef_kgch4[1]))
  testthat::expect_true(is.finite(out1$n_excretion[1]))

  testthat::expect_true(is.na(out1$manure_ch4_tier1[2]))
  testthat::expect_true(is.na(out1$manure_n2o_total[2]))
  testthat::expect_true(is.nan(out1$manure_ch4_tier1[3]))
  testthat::expect_true(is.nan(out1$manure_n2o_total[3]))
  testthat::expect_true(is.infinite(out1$manure_ch4_tier1[4]))
  testthat::expect_true(is.infinite(out1$manure_n2o_total[4]))

  num_t2 <- tibble::tibble(
    species = rep("Dairy Cattle", 4),
    species_gen = rep("Cattle", 4),
    subcategory = rep("Dairy", 4),
    gross_energy = c(0, NA_real_, NaN, Inf),
    de_percent = rep(65, 4),
    diet_quality = rep("High", 4),
    heads = rep(100, 4)
  )
  out2 <- num_t2 |>
    whep:::.calc_manure_ch4_tier2() |>
    whep:::.calc_manure_n2o()
  testthat::expect_identical(out2$volatile_solids[1], 0)
  testthat::expect_identical(out2$manure_ch4_tier2[1], 0)
  testthat::expect_identical(out2$n_excretion[1], 0)
  testthat::expect_identical(out2$manure_n2o_total[1], 0)
  testthat::expect_true(is.na(out2$manure_ch4_tier2[2]))
  testthat::expect_true(is.na(out2$manure_n2o_total[2]))
  testthat::expect_true(is.nan(out2$manure_ch4_tier2[3]))
  testthat::expect_true(is.nan(out2$manure_n2o_total[3]))
  testthat::expect_true(is.infinite(out2$manure_ch4_tier2[4]))
  testthat::expect_true(is.infinite(out2$manure_n2o_total[4]))
})

testthat::test_that("Missing columns, invalid args, and ef_edition behave", {
  no_ge <- tibble::tibble(
    species = "Dairy Cattle",
    species_gen = "Cattle",
    subcategory = "Dairy",
    heads = 10
  )
  testthat::expect_error(
    whep:::.calc_manure_ch4_tier2(no_ge),
    "gross_energy"
  )
  testthat::expect_error(
    whep:::.calc_manure_n2o(no_ge),
    "gross_energy"
  )

  # Invalid tier values abort clearly.
  base <- single_tier1_fixture("Sheep", 10)
  for (bad_tier in list(0, 3, NA_real_)) {
    testthat::expect_error(
      whep::calculate_manure_emissions(base, tier = bad_tier),
      "tier"
    )
  }

  # Paired ef_edition switch and conflict detection.
  opt_leg <- whep:::.manure_options(list(ef_edition = "legacy"))
  testthat::expect_identical(opt_leg$enteric_ef_source, "as_shipped")
  testthat::expect_identical(opt_leg$ef3_source, "as_shipped")

  opt_ref <- whep:::.manure_options(list(ef_edition = "ipcc_2019_refinement"))
  testthat::expect_identical(opt_ref$enteric_ef_source, "ipcc_2019_refinement")
  testthat::expect_identical(opt_ref$ef3_source, "ipcc_2019_refinement")

  opt_agree <- whep:::.manure_options(
    list(ef_edition = "legacy", ef3_source = "as_shipped")
  )
  testthat::expect_identical(opt_agree$ef3_source, "as_shipped")

  testthat::expect_error(
    whep:::.manure_options(
      list(ef_edition = "legacy", ef3_source = "ipcc_2019")
    ),
    class = "whep_manure_options"
  )
  testthat::expect_error(
    whep:::.manure_options(
      list(ef_edition = "ipcc_2019_refinement", enteric_ef_source = "ipcc_2019")
    ),
    class = "whep_manure_options"
  )
  testthat::expect_error(
    whep:::.manure_options(list(ef_edition = "ipcc_2006")),
    class = "rlang_error"
  )

  # Verified CSV ipcc_2019_refinement matches ipcc_2019 on covered rows and
  # enforces nex_missing on North America / Oceania buffalo.
  herd <- .inv_t1_herd()
  res_2019 <- whep::calculate_manure_emissions(herd, tier = 1)
  res_ref <- whep::calculate_manure_emissions(
    herd,
    tier = 1,
    options = list(
      nex_source = "ipcc_2019_refinement",
      ef_edition = "ipcc_2019_refinement"
    )
  )
  testthat::expect_equal(
    res_ref$n_excretion,
    res_2019$n_excretion,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    res_ref$manure_n2o_total,
    res_2019$manure_n2o_total,
    tolerance = 1e-12
  )
  testthat::expect_true(all(
    grepl("nex_ipcc_2019_refinement", res_ref$method_manure_n2o, fixed = TRUE)
  ))
  testthat::expect_true(all(
    grepl("ef3_ipcc_2019_refinement", res_ref$method_manure_n2o, fixed = TRUE)
  ))

  buf_usa <- tibble::tibble(
    polity_code = "USA-1959-2025",
    species = "Buffalo",
    heads = 10
  )
  testthat::expect_error(
    whep::calculate_manure_emissions(
      buf_usa,
      tier = 1,
      options = list(nex_source = "ipcc_2019_refinement")
    ),
    class = "whep_missing_nex"
  )
  buf_fb <- whep::calculate_manure_emissions(
    buf_usa,
    tier = 1,
    options = list(
      nex_source = "ipcc_2019_refinement",
      nex_missing = "as_shipped"
    )
  )
  testthat::expect_equal(buf_fb$n_excretion, 55)
  testthat::expect_match(buf_fb$method_manure_n2o, "nex_as_shipped_fallback")

  # .get_indirect_param aborts when parameter or edition is missing.
  testthat::expect_error(
    whep:::.get_indirect_param("nonexistent_param", "ipcc_2019"),
    "expected 1"
  )
  testthat::expect_error(
    whep:::.get_indirect_param("ef4_volatilization", "ipcc_1996"),
    "expected 1"
  )
})

testthat::test_that("Mocked MMS shares conserve weights across CH4 and N2O", {
  testthat::local_mocked_bindings(
    .mms_global_shares = function(shares = "gleam_2_0") {
      tibble::tribble(
        ~species, ~mms_type,               ~fraction,
        "Cattle", "Pasture/Range/Paddock", 0.25,
        "Cattle", "Solid Storage",         0.50,
        "Cattle", "Liquid/Slurry",         0.25
      )
    },
    .package = "whep"
  )

  row_in <- tibble::tibble(
    species = "Dairy Cattle",
    species_gen = "Cattle",
    subcategory = "Dairy",
    gross_energy = 200,
    de_percent = 65,
    diet_quality = "High",
    climate_zone = "Temperate",
    heads = 100
  )
  out <- row_in |>
    whep:::.calc_manure_ch4_tier2() |>
    whep:::.calc_manure_n2o()

  # Expected MCF under ipcc_2019 Temperate:
  # 0.25*0.47 + 0.50*4.0 + 0.25*39.0 = 11.8675%.
  testthat::expect_equal(out$weighted_mcf, 0.118675, tolerance = 1e-12)

  # Expected direct N2O EF3 under ipcc_2019 half-crust:
  # 0.25*0.004 + 0.50*0.010 + 0.25*0.0025 = 0.006625.
  expected_dir <- 100 * out$n_excretion * 0.006625 * (44 / 28)
  expected_dir_p <- 100 * out$n_excretion * (0.25 * 0.004) * (44 / 28)
  testthat::expect_equal(out$manure_n2o_direct, expected_dir, tolerance = 1e-12)
  testthat::expect_equal(
    out$manure_n2o_direct_pasture,
    expected_dir_p,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    out$manure_n2o_total,
    out$manure_n2o_direct + out$manure_n2o_indirect,
    tolerance = 1e-12
  )
})

testthat::test_that("Private indexing, mapping, and stamping helpers hold", {
  # .lve_key_index reconstructs keys via keys[idx, ] and handles NAs / 0 rows.
  df <- tibble::tibble(
    k1 = c("b", "a", NA_character_, "b", "a", NA_character_),
    k2 = c(2L, 1L, 3L, 2L, 1L, 3L),
    val = seq_len(6)
  )
  km <- whep:::.lve_key_index(df, c("k1", "k2"))
  testthat::expect_identical(nrow(km$keys), 3L)
  testthat::expect_identical(km$keys$k1, c("b", "a", NA_character_))
  testthat::expect_identical(km$keys[km$idx, ], df[, c("k1", "k2")])

  km0 <- whep:::.lve_key_index(df[0, ], c("k1", "k2"))
  testthat::expect_identical(nrow(km0$keys), 0L)
  testthat::expect_identical(km0$idx, integer())

  # .lve_map_pair evaluates fn once per unique pair and matches direct call.
  state <- new.env(parent = emptyenv())
  state$calls <- 0L
  state$n_in <- 0L
  mapped <- whep:::.lve_map_pair(df$k1, df$k2, function(x, y) {
    state$calls <- state$calls + 1L
    state$n_in <- length(x)
    paste0(dplyr::coalesce(x, "NA"), ":", y)
  })
  testthat::expect_identical(state$calls, 1L)
  testthat::expect_identical(state$n_in, 3L)
  testthat::expect_identical(
    mapped,
    paste0(dplyr::coalesce(df$k1, "NA"), ":", df$k2)
  )
  testthat::expect_identical(
    whep:::.lve_map_pair(character(), integer(), function(x, y) paste0(x, y)),
    character()
  )

  # .lve_dt_to_tibble removes .internal.selfref and does not mutate input DT.
  dt <- data.table::data.table(a = c(1L, 2L), b = c("x", "y"))
  dt_snap <- data.table::copy(dt)
  tbl <- whep:::.lve_dt_to_tibble(dt)
  testthat::expect_s3_class(tbl, "tbl_df")
  testthat::expect_false(data.table::is.data.table(tbl))
  testthat::expect_null(attr(tbl, ".internal.selfref"))
  testthat::expect_identical(
    tbl,
    tibble::tibble(a = c(1L, 2L), b = c("x", "y"))
  )
  testthat::expect_identical(dt, dt_snap)

  tbl0 <- whep:::.lve_dt_to_tibble(dt[0])
  testthat::expect_identical(nrow(tbl0), 0L)
  testthat::expect_null(attr(tbl0, ".internal.selfref"))

  # .stamp_assumption stamps only TRUE rows, ignores NA, and handles vectors.
  st_in <- tibble::tibble(id = seq_len(4), m = c("base", NA, "base", "other"))
  st1 <- whep:::.stamp_assumption(
    st_in,
    "m",
    "tag1",
    c(TRUE, TRUE, FALSE, NA)
  )
  testthat::expect_identical(st1$m, c("base; tag1", "tag1", "base", "other"))

  st_vec <- whep:::.stamp_assumption(
    st_in,
    "m",
    c("t1", "t2", "t3", "t4"),
    c(TRUE, FALSE, TRUE, FALSE)
  )
  testthat::expect_identical(
    st_vec$m,
    c("base; t1", NA_character_, "base; t3", "other")
  )

  st_new <- whep:::.stamp_assumption(
    tibble::tibble(id = seq_len(2)),
    "new_col",
    "only_first",
    c(TRUE, FALSE)
  )
  testthat::expect_identical(st_new$new_col, c("only_first", NA_character_))

  st_noop <- whep:::.stamp_assumption(
    tibble::tibble(id = seq_len(2)),
    "new_col",
    "never",
    c(FALSE, NA)
  )
  testthat::expect_false("new_col" %in% names(st_noop))

  # Small lookup/vocabulary helpers.
  testthat::expect_identical(
    whep:::.base_category(c("Swine - Market", "Poultry - Layers", "Sheep")),
    c("Swine", "Poultry", "Sheep")
  )
  testthat::expect_identical(whep:::.base_category(character()), character())
  testthat::expect_identical(
    whep:::.climate_mcf_zones(),
    c("Cool", "Temperate", "Warm")
  )
  testthat::expect_null(whep:::.mms_region_col("global"))
  testthat::expect_identical(whep:::.mms_region_col("as_available"), "region")
  testthat::expect_identical(whep:::.mms_region_col("resolve"), "region")
})

testthat::test_that("data.table inputs stay immutable with no selfref leak", {
  t1_tbl <- .inv_t1_herd()
  t1_dt <- data.table::as.data.table(t1_tbl)
  t1_snap <- data.table::copy(t1_dt)

  out_tbl <- whep::calculate_manure_emissions(t1_tbl, tier = 1)
  out_dt <- whep::calculate_manure_emissions(t1_dt, tier = 1)

  testthat::expect_identical(t1_dt, t1_snap)
  testthat::expect_s3_class(out_dt, "tbl_df")
  testthat::expect_false(data.table::is.data.table(out_dt))
  testthat::expect_null(attr(out_dt, ".internal.selfref"))
  testthat::expect_identical(out_dt, out_tbl)

  # Tier 2 (both covered-only and mixed covered + uncovered) on data.table.
  t2_tbl <- dplyr::bind_rows(
    .inv_t2_herd(),
    tibble::tribble(
      ~id, ~polity_code,    ~species, ~cohort,      ~weight, ~milk_yield_kg_day, ~diet_quality, ~heads,
      6L,  "USA-1959-2025", "Pigs",   NA_character_, NA_real_, NA_real_,         "Medium",       2000
    )
  )
  t2_dt <- data.table::as.data.table(t2_tbl)
  t2_snap <- data.table::copy(t2_dt)

  out2_tbl <- suppressMessages(
    whep::calculate_manure_emissions(t2_tbl, tier = 2)
  )
  out2_dt <- suppressMessages(
    whep::calculate_manure_emissions(t2_dt, tier = 2)
  )

  testthat::expect_identical(t2_dt, t2_snap)
  testthat::expect_s3_class(out2_dt, "tbl_df")
  testthat::expect_false(data.table::is.data.table(out2_dt))
  testthat::expect_null(attr(out2_dt, ".internal.selfref"))
  testthat::expect_identical(out2_dt, out2_tbl)
})

testthat::test_that("whep_restricted_tbl provenance propagates through manure", {
  rt_t1 <- .inv_mark_restricted(.inv_t1_herd())
  out_t1 <- whep::calculate_manure_emissions(rt_t1, tier = 1)
  testthat::expect_s3_class(out_t1, "whep_restricted_tbl")
  testthat::expect_identical(whep::whep_data_access(out_t1), "restricted")

  out_ch4_1 <- whep:::.calc_manure_ch4_tier1(rt_t1)
  out_n2o_1 <- whep:::.calc_manure_n2o_tier1(rt_t1)
  testthat::expect_s3_class(out_ch4_1, "whep_restricted_tbl")
  testthat::expect_identical(whep::whep_data_access(out_ch4_1), "restricted")
  testthat::expect_s3_class(out_n2o_1, "whep_restricted_tbl")
  testthat::expect_identical(whep::whep_data_access(out_n2o_1), "restricted")

  rt_t2 <- .inv_mark_restricted(.inv_t2_herd())
  out_t2 <- whep::calculate_manure_emissions(rt_t2, tier = 2)
  testthat::expect_s3_class(out_t2, "whep_restricted_tbl")
  testthat::expect_identical(whep::whep_data_access(out_t2), "restricted")

  # Direct helper calls also preserve restricted provenance.
  rt_ge <- rt_t2 |>
    whep::estimate_energy_demand() |>
    whep:::.calc_manure_ch4_tier2() |>
    whep:::.calc_manure_n2o()
  testthat::expect_s3_class(rt_ge, "whep_restricted_tbl")
  testthat::expect_identical(whep::whep_data_access(rt_ge), "restricted")

  # Mixed Tier 2 with leave_na preserves restricted provenance.
  rt_mix <- .inv_mark_restricted(
    dplyr::bind_rows(
      .inv_t2_herd()[1, ],
      tibble::tibble(
        id = 6L,
        polity_code = "USA-1959-2025",
        species = "Pigs",
        cohort = NA_character_,
        weight = NA_real_,
        milk_yield_kg_day = NA_real_,
        diet_quality = "Medium",
        heads = 500
      )
    )
  )
  out_na <- suppressWarnings(
    whep::calculate_manure_emissions(
      rt_mix,
      tier = 2,
      options = list(tier2_uncovered = "leave_na")
    )
  )
  testthat::expect_s3_class(out_na, "whep_restricted_tbl")
  testthat::expect_identical(whep::whep_data_access(out_na), "restricted")
})

# Regression tests for mechanical bugs cataloged in #2174 ----------------------

testthat::test_that("Missing keys and pair length mismatches abort cleanly", {
  testthat::expect_error(
    whep:::.calc_indirect_n2o(
      tibble::tibble(species_gen = "Cattle", heads = 10, n_excretion = 50)
    ),
    class = "whep_missing_column"
  )
  testthat::expect_error(
    whep:::.calc_direct_n2o(
      tibble::tibble(species = "Dairy Cattle", heads = 10, n_excretion = 50)
    ),
    class = "whep_missing_column"
  )
  testthat::expect_error(
    whep:::.calc_weighted_mcf(tibble::tibble(species = "Dairy Cattle")),
    class = "whep_missing_column"
  )
  testthat::expect_error(
    whep:::.join_manure_ch4_ef_tier1(
      tibble::tibble(species = "Dairy Cattle", heads = 10)
    ),
    class = "whep_missing_column"
  )
  testthat::expect_error(
    whep:::.join_manure_ch4_ef_tier1(
      tibble::tibble(species_gen = "Cattle", heads = 10)
    ),
    class = "whep_missing_column"
  )
  testthat::expect_error(
    whep:::.lve_key_index(tibble::tibble(a = seq_len(3L)), c("a", "missing")),
    class = "whep_missing_column"
  )
  testthat::expect_error(
    whep:::.lve_key_index(tibble::tibble(a = integer()), c("a", "missing")),
    class = "whep_missing_column"
  )
  testthat::expect_error(
    whep:::.lve_key_index(list(a = seq_len(3L)), "a"),
    class = "whep_invalid_data"
  )
  testthat::expect_error(
    whep:::.lve_map_pair(c("a", "b"), character(), function(x, y) {
      paste0(x, y)
    }),
    class = "whep_invalid_pair_length"
  )
  testthat::expect_error(
    whep:::.lve_map_pair(NULL, "a", function(x, y) paste0(x, y)),
    class = "whep_invalid_pair_length"
  )
  testthat::expect_error(
    whep:::.lve_map_pair("a", NULL, function(x, y) paste0(x, y)),
    class = "whep_invalid_pair_length"
  )
})

testthat::test_that("Tier 1 manure CH4 keeps NA species on regional inputs", {
  df_iso <- tibble::tibble(
    id = seq_len(3L),
    species = c("Sheep", NA_character_, "Dairy Cattle"),
    iso3 = "DEU",
    heads = c(10, 20, 30)
  )
  out_iso <- whep:::.calc_manure_ch4_tier1(df_iso)
  testthat::expect_identical(nrow(out_iso), 3L)
  testthat::expect_true(2L %in% out_iso$id)
  na_row <- out_iso[out_iso$id == 2L, ]
  testthat::expect_identical(na_row$heads, 20)
  testthat::expect_true(is.na(na_row$manure_ef_kgch4))
  testthat::expect_true(is.na(na_row$manure_ch4_tier1))

  df_pol <- tibble::tibble(
    id = seq_len(2L),
    species = c(NA_character_, NA_character_),
    polity_code = "DEU-1990-2025",
    heads = c(10, 20)
  )
  out_pol <- whep:::.calc_manure_ch4_tier1(df_pol)
  testthat::expect_identical(nrow(out_pol), 2L)
  testthat::expect_true(all(is.na(out_pol$manure_ch4_tier1)))

  df_reg <- tibble::tibble(
    id = seq_len(3L),
    species = c("Sheep", NA_character_, "Dairy Cattle"),
    region = "Western Europe",
    heads = c(10, 20, 30)
  )
  out_reg <- whep:::.calc_manure_ch4_tier1(df_reg)
  testthat::expect_identical(nrow(out_reg), 3L)
  testthat::expect_true(is.na(out_reg$manure_ch4_tier1[out_reg$id == 2L]))
})

testthat::test_that(".lve_dt_to_tibble preserves restricted provenance", {
  rdt <- data.table::data.table(
    a = c(1L, 2L),
    b = c("x", "y"),
    data_access = "restricted"
  ) |>
    whep::whep_carry_access()
  data.table::set(rdt, j = "data_access", value = NULL)
  testthat::expect_s3_class(rdt, "whep_restricted_dt")
  testthat::expect_identical(whep::whep_data_access(rdt), "restricted")

  tbl <- whep:::.lve_dt_to_tibble(rdt)
  testthat::expect_s3_class(tbl, "tbl_df")
  testthat::expect_s3_class(tbl, "whep_restricted_tbl")
  testthat::expect_false(data.table::is.data.table(tbl))
  testthat::expect_null(attr(tbl, ".internal.selfref"))
  testthat::expect_identical(whep::whep_data_access(tbl), "restricted")

  agg <- dplyr::summarise(tbl, s = sum(.data$a))
  testthat::expect_identical(whep::whep_data_access(agg), "restricted")

  tbl0 <- whep:::.lve_dt_to_tibble(rdt[0])
  testthat::expect_identical(nrow(tbl0), 0L)
  testthat::expect_s3_class(tbl0, "whep_restricted_tbl")
  testthat::expect_identical(whep::whep_data_access(tbl0), "restricted")

  plain <- whep:::.lve_dt_to_tibble(data.table::data.table(a = 1L))
  testthat::expect_identical(whep::whep_data_access(plain), "unknown")
  testthat::expect_false(inherits(plain, "whep_restricted_tbl"))
})

testthat::test_that("Tier 2 manure handles absent subcategory and de_percent", {
  df <- tibble::tibble(
    species = "Dairy Cattle",
    gross_energy = 200,
    de_percent = 65,
    diet_quality = "High",
    heads = 10
  )
  df_with_sub <- dplyr::mutate(df, subcategory = "Dairy")

  out_ch4 <- whep:::.calc_manure_ch4_tier2(df)
  ref_ch4 <- whep:::.calc_manure_ch4_tier2(df_with_sub)
  testthat::expect_identical(out_ch4$subcategory, "Dairy")
  testthat::expect_equal(out_ch4$manure_ch4_tier2, ref_ch4$manure_ch4_tier2)

  out_n2o <- whep:::.calc_manure_n2o(df)
  ref_n2o <- whep:::.calc_manure_n2o(df_with_sub)
  testthat::expect_identical(out_n2o$subcategory, "Dairy")
  testthat::expect_equal(out_n2o$manure_n2o_total, ref_n2o$manure_n2o_total)

  no_de <- tibble::tibble(
    species = "Dairy Cattle",
    species_gen = "Cattle",
    gross_energy = 200,
    heads = 10
  )
  testthat::expect_no_warning(
    testthat::expect_error(
      whep:::.calc_volatile_solids(no_de),
      class = "whep_missing_column"
    )
  )
  testthat::expect_no_warning(
    testthat::expect_error(
      whep:::.calc_manure_ch4_tier2(no_de),
      class = "whep_missing_column"
    )
  )
})

testthat::test_that(".calc_weighted_mcf honours mms_region resolve", {
  usa_iso <- tibble::tibble(species_gen = "Cattle", iso3 = "USA")
  res_iso <- whep:::.calc_weighted_mcf(
    usa_iso,
    options = list(mms_region = "resolve")
  )
  testthat::expect_identical(res_iso$region, "North America")
  testthat::expect_equal(res_iso$weighted_mcf, 0.1709675)
  testthat::expect_identical(res_iso$method_mms, "gleam_2_0/region_specific")

  usa_pol <- tibble::tibble(
    species_gen = "Cattle",
    polity_code = "USA-1959-2025"
  )
  res_pol <- whep:::.calc_weighted_mcf(
    usa_pol,
    options = list(mms_region = "resolve")
  )
  testthat::expect_equal(res_pol$weighted_mcf, 0.1709675)

  no_key <- tibble::tibble(species_gen = "Cattle")
  testthat::expect_warning(
    res_nk <- whep:::.calc_weighted_mcf(
      no_key,
      options = list(mms_region = "resolve")
    ),
    class = "whep_no_region_key"
  )
  testthat::expect_equal(
    res_nk$weighted_mcf,
    0.064894367234,
    tolerance = 1e-9
  )
  testthat::expect_identical(res_nk$method_mms, "gleam_2_0/regional_default")
})

testthat::test_that(".calc_n_excretion fills partial NA cp_percent from diet", {
  df_full <- tibble::tibble(
    species = c("Dairy Cattle", "Dairy Cattle"),
    species_gen = c("Cattle", "Cattle"),
    gross_energy = c(200, 200),
    diet_quality = c("High", "High"),
    cp_percent = c(18, NA_real_),
    method_manure_n2o = c("IPCC_2019_Tier2", "IPCC_2019_Tier2")
  )
  testthat::expect_no_warning(out_full <- whep:::.calc_n_excretion(df_full))
  testthat::expect_equal(out_full$cp_percent, c(18, 16))
  testthat::expect_identical(
    out_full$method_manure_n2o,
    c("IPCC_2019_Tier2", "IPCC_2019_Tier2")
  )

  df_mix <- tibble::tibble(
    species = rep("Dairy Cattle", 3L),
    species_gen = rep("Cattle", 3L),
    gross_energy = rep(200, 3L),
    diet_quality = c("High", "High", NA_character_),
    cp_percent = c(18, NA_real_, NA_real_),
    method_manure_n2o = rep("IPCC_2019_Tier2", 3L)
  )
  testthat::expect_warning(
    out_mix <- whep:::.calc_n_excretion(df_mix),
    "1 row has no diet"
  )
  testthat::expect_equal(out_mix$cp_percent, c(18, 16, 12))
  testthat::expect_identical(
    grepl("cp_assumed_medium_diet", out_mix$method_manure_n2o),
    c(FALSE, FALSE, TRUE)
  )
})

testthat::test_that(".manure_options rejects non-lists and unnamed entries", {
  testthat::expect_error(
    whep:::.manure_options(list("ipcc_2006")),
    class = "whep_manure_options"
  )
  testthat::expect_error(
    whep:::.manure_options(list(mcf_source = "ipcc_2006", "extra")),
    class = "whep_manure_options"
  )
  testthat::expect_error(
    whep:::.manure_options(NULL),
    class = "whep_manure_options"
  )
  testthat::expect_error(
    whep:::.manure_options("ipcc_2006"),
    class = "whep_manure_options"
  )
  testthat::expect_error(
    whep:::.manure_options(tibble::tibble(mcf_source = "ipcc_2006")),
    class = "whep_manure_options"
  )
})

testthat::test_that(".fill_climate_zone coerces factor climate_zone cleanly", {
  df <- tibble::tibble(
    species_gen = c("Cattle", "Cattle"),
    climate_zone = factor(c("Warm", NA), levels = "Warm")
  )
  warns <- testthat::capture_warnings(
    res <- whep:::.calc_weighted_mcf(df)
  )
  testthat::expect_false(any(grepl("invalid factor level", warns)))
  testthat::expect_true(any(grepl("climate_zone", warns)))
  testthat::expect_identical(res$climate_zone, c("Warm", "Temperate"))
  testthat::expect_true(all(is.finite(res$weighted_mcf)))
  testthat::expect_match(res$method_manure_ch4[1L], "climate_from_data")
  testthat::expect_match(
    res$method_manure_ch4[2L],
    "climate_assumed_temperate"
  )
})

testthat::test_that(".check_mms_matched handles missing fraction explicitly", {
  bad <- tibble::tibble(
    species_gen = "Cattle",
    mms_type = "Solid Storage",
    fraction = NA_real_
  )
  err <- NULL
  testthat::expect_no_warning(
    err <- rlang::catch_cnd(
      whep:::.check_mms_matched(bad, "fraction"),
      classes = "error"
    )
  )
  testthat::expect_s3_class(err, "whep_missing_mms_fraction")
  testthat::expect_match(conditionMessage(err), "Solid Storage")
  testthat::expect_match(conditionMessage(err), "fraction")
})

testthat::test_that("nex_source as_shipped aborts on unsupported species", {
  bad <- tibble::tibble(
    species = "Unknown animal",
    species_gen = "Unknown animal",
    region = "Asia",
    heads = 10
  )
  err <- rlang::catch_cnd(
    whep:::.join_n_excretion_tier1(bad, nex_source = "as_shipped"),
    classes = "error"
  )
  testthat::expect_s3_class(err, "whep_missing_nex")
  testthat::expect_identical(nrow(err$missing_coefficients), 1L)
  testthat::expect_identical(
    err$missing_coefficients$species,
    "Unknown animal"
  )

  testthat::expect_error(
    whep::calculate_manure_emissions(
      tibble::tibble(species = "Unknown animal", heads = 10),
      tier = 1,
      options = list(nex_source = "as_shipped")
    ),
    class = "whep_missing_nex"
  )
})

testthat::test_that(".stamp_assumption handles 0-row, factors, and NA tags", {
  empty_n2o <- tibble::tibble(
    species = character(),
    species_gen = character(),
    n_excretion = numeric(),
    heads = numeric()
  )
  testthat::expect_true(
    "method_manure_n2o" %in% names(whep:::.calc_direct_n2o(empty_n2o))
  )
  testthat::expect_true(
    "method_manure_n2o" %in% names(whep:::.calc_indirect_n2o(empty_n2o))
  )
  testthat::expect_true(
    "method_manure_ch4" %in% names(whep:::.calc_weighted_mcf(empty_n2o))
  )
  empty_nex <- tibble::tibble(
    species = character(),
    species_gen = character(),
    region = character(),
    heads = numeric()
  )
  testthat::expect_true(
    "method_manure_n2o" %in% names(whep:::.join_n_excretion_tier1(empty_nex))
  )

  f_in <- tibble::tibble(m = factor(c("base", "other")))
  testthat::expect_no_warning(
    f_out <- whep:::.stamp_assumption(f_in, "m", "tag1", c(TRUE, FALSE))
  )
  testthat::expect_identical(f_out$m, c("base; tag1", "other"))

  na_scalar <- whep:::.stamp_assumption(
    tibble::tibble(m = c("x", NA_character_)),
    "m",
    NA_character_,
    TRUE
  )
  testthat::expect_identical(na_scalar$m, c("x", NA_character_))

  na_vec <- whep:::.stamp_assumption(
    tibble::tibble(m = c("x", "y")),
    "m",
    c("t1", NA_character_),
    c(TRUE, TRUE)
  )
  testthat::expect_identical(na_vec$m, c("x; t1", "y"))
})

testthat::test_that("leave_na leaves NA for uncovered species outside MMS", {
  cam_only <- tibble::tibble(
    polity_code = "PER-1942-2025",
    species = "Camelids, other",
    cohort = NA_character_,
    weight = NA_real_,
    diet_quality = "Medium",
    heads = 100
  )
  opts <- list(tier2_uncovered = "leave_na", camelid_mapping = "distinct")
  testthat::expect_warning(
    out_cam <- whep::calculate_manure_emissions(
      cam_only,
      tier = 2,
      options = opts
    ),
    class = "whep_tier2_uncovered"
  )
  testthat::expect_identical(nrow(out_cam), 1L)
  testthat::expect_true(is.na(out_cam$manure_ch4_tier2))
  testthat::expect_true(is.na(out_cam$manure_n2o_direct))
  testthat::expect_true(is.na(out_cam$manure_n2o_indirect))
  testthat::expect_true(is.na(out_cam$manure_n2o_total))

  mixed <- tibble::tibble(
    polity_code = c("PER-1942-2025", "DEU-1990-2025", "PER-1942-2025"),
    species = c("Camelids, other", "Dairy Cattle", "Llamas"),
    cohort = c(NA_character_, "Adult Female", NA_character_),
    weight = c(NA_real_, 600, NA_real_),
    milk_yield_kg_day = c(NA_real_, 20.0, NA_real_),
    diet_quality = c("Medium", "High", "Medium"),
    heads = c(100, 200, 50)
  )
  rt_mix <- .inv_mark_restricted(mixed)
  out_mix <- suppressWarnings(
    whep::calculate_manure_emissions(rt_mix, tier = 2, options = opts)
  )
  testthat::expect_identical(
    out_mix$species,
    c("Camelids, other", "Dairy Cattle", "Llamas")
  )
  testthat::expect_true(is.na(out_mix$manure_ch4_tier2[1L]))
  testthat::expect_true(is.finite(out_mix$manure_ch4_tier2[2L]))
  testthat::expect_gt(out_mix$manure_ch4_tier2[2L], 0)
  testthat::expect_true(is.na(out_mix$manure_ch4_tier2[3L]))
  testthat::expect_true(is.na(out_mix$manure_n2o_total[1L]))
  testthat::expect_true(is.finite(out_mix$manure_n2o_total[2L]))
  testthat::expect_gt(out_mix$manure_n2o_total[2L], 0)
  testthat::expect_true(is.na(out_mix$manure_n2o_total[3L]))
  testthat::expect_s3_class(out_mix, "whep_restricted_tbl")
  testthat::expect_identical(whep::whep_data_access(out_mix), "restricted")

  out_full <- suppressWarnings(
    whep::calculate_livestock_emissions(mixed, tier = 2, options = opts)
  )
  testthat::expect_identical(nrow(out_full), 3L)
  testthat::expect_true(all(is.na(out_full$manure_ch4_tier2[c(1L, 3L)])))
  testthat::expect_true(all(is.na(out_full$manure_n2o_total[c(1L, 3L)])))
  testthat::expect_true(is.finite(out_full$manure_ch4_tier2[2L]))
})
