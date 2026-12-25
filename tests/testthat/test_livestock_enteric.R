# test_livestock_enteric.R ----------------------------------------------------

# .calc_enteric_ch4_tier1 -------------------------------------------------------

testthat::test_that("Tier 1 returns expected columns", {
  testthat::skip_if_not_installed("pointblank")
  result <- tier1_fixture() |>
    whep:::.calc_enteric_ch4_tier1()

  result |>
    pointblank::expect_col_exists(
      c("enteric_ef_kgch4", "enteric_ch4_tier1")
    )
})

testthat::test_that("Tier 1 EF matches IPCC Table 10.10/10.11", {
  result <- tibble::tribble(
    ~species,       ~heads,
    "Dairy Cattle",   1,
    "Sheep",          1,
    "Horses",         1
  ) |>
    whep:::.calc_enteric_ch4_tier1()

  efs <- result |> dplyr::pull(enteric_ef_kgch4)

  # Dairy (Global): 80, Sheep: 8, Horses: 18
  testthat::expect_equal(efs, c(80, 8, 18))
})

testthat::test_that("Tier 1 handles Swine subcategory aggregation", {
  result <- single_tier1_fixture("Swine", 1) |>
    whep:::.calc_enteric_ch4_tier1()

  ef <- result |> dplyr::pull(enteric_ef_kgch4)
  # Average of Swine-Market (1.5) and Swine-Breeding (1.5)
  testthat::expect_equal(ef, 1.5)
})

testthat::test_that("Tier 1 total equals heads * EF", {
  result <- single_tier1_fixture("Sheep", 5000) |>
    whep:::.calc_enteric_ch4_tier1()

  ef <- result |> dplyr::pull(enteric_ef_kgch4)
  total <- result |> dplyr::pull(enteric_ch4_tier1)
  testthat::expect_equal(total, ef * 5000)
})

testthat::test_that("Tier 1 all 10 species have non-NA EFs", {
  testthat::skip_if_not_installed("pointblank")
  all_species <- tibble::tibble(
    species = c(
      "Dairy Cattle",
      "Beef Cattle",
      "Buffalo",
      "Sheep",
      "Goats",
      "Swine",
      "Poultry",
      "Horses",
      "Camels",
      "Mules and Asses"
    ),
    heads = rep(1, 10)
  )
  result <- all_species |>
    whep:::.calc_enteric_ch4_tier1()

  result |>
    pointblank::expect_col_vals_not_null("enteric_ef_kgch4")
})

testthat::test_that("Tier 1 Buffalo uses Table 10.11 EF", {
  result <- single_tier1_fixture("Buffalo", 1) |>
    whep:::.calc_enteric_ch4_tier1()

  ef <- result |> dplyr::pull(enteric_ef_kgch4)
  # IPCC Table 10.11: Buffalo = 55
  testthat::expect_equal(ef, 55)
})

testthat::test_that("Tier 1 uses regional EF when iso3 is supplied", {
  result <- tibble::tribble(
    ~species, ~heads, ~iso3,
    "Beef Cattle", 1, "DEU",
    "Dairy Cattle", 1, "DEU"
  ) |>
    whep:::.calc_enteric_ch4_tier1()

  efs <- result |> dplyr::pull(enteric_ef_kgch4)
  # DEU -> Western Europe, IPCC 2019 Table 10.11 (Updated): Other Cattle 52,
  # Dairy 126. The Global fallback would instead give 47 and 80.
  testthat::expect_equal(efs, c(52, 126))
  testthat::expect_false("region" %in% names(result))
})

# .add_ipcc_region --------------------------------------------------------------

testthat::test_that("IPCC region crosswalk covers all GLEAM regions", {
  # Regression for #268: four crosswalk keys ("Russia",
  # "Near East and North Africa", "East and Southeast Asia",
  # "Latin America and Caribbean") never matched the real gleam_region
  # values, leaving 90/204 countries with region = NA.
  hierarchy <- whep::gleam_geographic_hierarchy |>
    dplyr::distinct(iso3)

  result <- whep:::.add_ipcc_region(hierarchy)

  # Antarctica (ATF, SGS) has no IPCC EF region and is the only allowed gap.
  unmapped <- result |>
    dplyr::filter(is.na(region)) |>
    dplyr::pull(iso3)
  testthat::expect_setequal(unmapped, c("ATF", "SGS"))
})

testthat::test_that("IPCC region resolves representative countries", {
  result <- tibble::tribble(
    ~iso3,
    "RUS",
    "SAU",
    "CHN",
    "BRA"
  ) |>
    whep:::.add_ipcc_region()

  testthat::expect_equal(
    result$region,
    c("Eastern Europe", "Middle East", "Asia", "Latin America")
  )
})

testthat::test_that("dissolved states get a real region, not the Global EF", {
  # Regression for #465. `gleam_geographic_hierarchy` lists only the 204 modern
  # sovereign states, so every dissolved reporting area resolved to region = NA
  # and silently took the Global emission factor. MEASURED on `origin/main`, all
  # six of these areas returned the Global dairy EF of 80 kg CH4/head/yr; they
  # are the only areas with no GLEAM row that carry livestock heads in the
  # FAOSTAT production input (USSR 10.2e9 head-years, Yugoslav SFR 6.7e8,
  # Czechoslovakia 4.1e8, Belgium-Luxembourg 3.0e8, Serbia and Montenegro
  # 1.1e8, plus the RoW aggregate at 1.45e9 which is asserted separately below).
  polities <- tibble::tribble(
    ~polity_code,     ~species,
    "BLX-1850-1999",  "Dairy Cattle", # Belgium-Luxembourg -> Western Europe
    "F51-1947-1993",  "Dairy Cattle", # Czechoslovakia     -> Eastern Europe
    "ANT-1961-2010",  "Dairy Cattle", # Netherlands Antilles -> Central & South America
    "SCG-1992-2006",  "Dairy Cattle", # Serbia and Montenegro -> Western Europe
    "F228-1945-1991", "Dairy Cattle", # USSR -> Russian Federation, IPCC Eastern Europe
    "F248-1947-1991", "Dairy Cattle"  # Yugoslav SFR -> Western Europe
  ) |>
    dplyr::mutate(heads = 1)

  result <- polities |>
    whep:::.calc_enteric_ch4_tier1()

  # IPCC 2019 Table 10.11 (Updated) dairy: Western Europe 126, Eastern Europe
  # 93, Latin America 87. None of them is the Global 80.
  testthat::expect_equal(
    result$enteric_ef_kgch4,
    c(126, 93, 87, 126, 93, 126)
  )
})

testthat::test_that("worldwide residual aggregates keep the Global EF", {
  # ROW-1850-2025 (Rest of World) spans every continent -- it also absorbs
  # dependent territories such as Bermuda and Guam -- so the Global average is
  # the right factor for it and it is deliberately left out of the #465
  # override table. This pins that as a decision, not an oversight.
  result <- tibble::tibble(
    polity_code = "ROW-1850-2025",
    species = "Dairy Cattle",
    heads = 1
  ) |>
    whep:::.calc_enteric_ch4_tier1()

  testthat::expect_equal(result$enteric_ef_kgch4, 80)
})

testthat::test_that("the region resolves natively from polity_code without iso3 or area_code", {
  # Periodised dissolved-federation polities (including pre-1961 periods absent
  # from polity_area_crosswalk) resolve natively on polity_code via
  # polity_prefix overrides; ROW-1850-2025 intentionally keeps NA (Global EF).
  result <- tibble::tibble(
    polity_code = c(
      "F228-1945-1991",
      "F228-1921-1940",
      "F51-1947-1993",
      "F51-1918-1938",
      "SCG-XK-1999-2006",
      "ROW-1850-2025"
    )
  ) |>
    whep:::.add_ipcc_region()

  testthat::expect_equal(
    result$region,
    c(
      "Eastern Europe",
      "Eastern Europe",
      "Eastern Europe",
      "Eastern Europe",
      "Western Europe",
      NA_character_
    )
  )
  # Legacy numeric polity_area_code bucket is retired as a region key (#1674).
  testthat::expect_false(
    whep:::.has_gleam_region_key(tibble::tibble(polity_area_code = 228L))
  )
})

testthat::test_that("a plain country resolves from polity_code alone", {
  result <- tibble::tribble(
    ~polity_code,    ~species,
    "ESP-1800-2025", "Dairy Cattle", # Spain   -> Western Europe
    "USA-1959-2025", "Dairy Cattle", # USA     -> North America
    "BRA-1909-2025", "Dairy Cattle", # Brazil  -> Latin America
    "DEU-1990-2025", "Dairy Cattle"  # Germany -> Western Europe
  ) |>
    dplyr::mutate(heads = 1) |>
    whep:::.calc_enteric_ch4_tier1()

  # IPCC 2019 Table 10.11 (Updated) dairy: Western Europe 126, North America
  # 138, Latin America 87. None of them is the Global 80.
  testthat::expect_equal(result$enteric_ef_kgch4, c(126, 138, 87, 126))
})

testthat::test_that("polity_code and iso3 keys resolve to the same region", {
  pr <- whep::polity_regions |>
    dplyr::filter(!is.na(.data$iso3c), !is.na(.data$gleam_region))
  by_pol <- tibble::tibble(polity_code = pr$polity_code)
  by_both <- dplyr::mutate(by_pol, iso3 = as.character(pr$iso3c))

  testthat::expect_equal(
    whep:::.gleam_region_of(by_pol),
    whep:::.gleam_region_of(by_both)
  )
  testthat::expect_gt(sum(!is.na(whep:::.gleam_region_of(by_pol))), 200L)
})

testthat::test_that("no polity_regions row disagrees with a polity_prefix override", {
  # Polity-prefix overrides only fill polities that polity_regions leaves NA
  # (or agree identically, as for Russian Empire F228-1800-1856/1856-1905).
  pr <- whep::polity_regions
  overrides <- whep:::.gleam_region_overrides()
  prefix <- stringr::str_extract(pr$polity_code, "^[^-]+")
  ov_reg <- overrides$gleam_region[match(prefix, overrides$polity_prefix)]
  both <- !is.na(pr$gleam_region) & !is.na(ov_reg)

  testthat::expect_true(all(pr$gleam_region[both] == ov_reg[both]))
})

testthat::test_that("every override region is a key the IPCC crosswalk knows", {
  # An override value that does not match a `gleam_region` shipped in
  # `gleam_geographic_hierarchy` would crosswalk to region = NA and put the row
  # straight back on the Global fallback it was added to escape -- exactly the
  # failure mode #268 found in the IPCC crosswalk itself.
  overrides <- whep:::.gleam_region_overrides()
  known <- unique(whep::gleam_geographic_hierarchy$gleam_region)
  testthat::expect_true(all(overrides$gleam_region %in% known))

  resolved <- tibble::tibble(
    polity_code = paste0(overrides$polity_prefix, "-1980-1990")
  ) |>
    whep:::.add_ipcc_region()
  testthat::expect_false(anyNA(resolved$region))
})

testthat::test_that("the USSR region choice cannot move a published number", {
  # The USSR is the one override whose successor states span several GLEAM
  # regions, so its assignment is a judgement call. It is a SAFE one, and this
  # test is why: the IPCC crosswalk sends both candidate regions to the same
  # IPCC region, and `gleam_animal_weights` (the only other consumer of a GLEAM
  # region in the emission pipeline) ships rows for neither, so both fall back
  # to the same Global weights. If a future coefficient refresh adds either
  # region to `gleam_animal_weights`, this test fails and the choice becomes a
  # real decision that needs the project owner.
  candidates <- tibble::tibble(
    gleam_region = c(
      "Russian Federation",
      "Eastern Europe"
    )
  )
  ipcc <- tibble::tibble(iso3 = c("RUS", "UKR")) |>
    whep:::.add_ipcc_region()
  testthat::expect_equal(ipcc$region, c("Eastern Europe", "Eastern Europe"))

  weight_regions <- unique(whep::gleam_animal_weights$region)
  testthat::expect_equal(
    intersect(candidates$gleam_region, weight_regions),
    character()
  )
})

# .calc_enteric_ch4_tier2 -------------------------------------------------------

testthat::test_that("Tier 2 enteric is in IPCC range for dairy", {
  result <- dairy_tier2_fixture() |>
    estimate_energy_demand() |>
    whep:::.calc_enteric_ch4_tier2()

  per_head <- result |> dplyr::pull(enteric_ch4_per_head)
  # IPCC Table 10.10 reference: ~117-128 kg CH4/head/yr
  testthat::expect_gt(per_head, 80)
  testthat::expect_lt(per_head, 180)
})

testthat::test_that("Tier 2 total equals heads * per_head", {
  result <- dairy_tier2_fixture() |>
    estimate_energy_demand() |>
    whep:::.calc_enteric_ch4_tier2()

  per_head <- result |> dplyr::pull(enteric_ch4_per_head)
  total <- result |> dplyr::pull(enteric_ch4_tier2)
  heads <- result |> dplyr::pull(heads)
  testthat::expect_equal(total, per_head * heads)
})

testthat::test_that("Tier 2 scales cohort rows by cohort_heads, not heads", {
  # Regression for #106: each expanded cohort row still carries the national
  # `heads`, so scaling by `heads` and summing over cohorts inflated the herd
  # total by the cohort count (~20x for cattle).
  expanded <- tibble::tibble(
    species = "Cattle, dairy",
    heads = 1000,
    iso3 = "DEU",
    milk_yield_kg_day = 20,
    diet_quality = "High"
  ) |>
    whep::calculate_cohorts_systems()

  result <- expanded |>
    whep::estimate_energy_demand() |>
    whep:::.calc_enteric_ch4_tier2()

  # The per-row total uses cohort_heads, not the national heads it carries.
  testthat::expect_equal(
    result$enteric_ch4_tier2,
    result$cohort_heads * result$enteric_ch4_per_head
  )

  # Aggregated to the herd, the per-head figure stays in the IPCC range
  # (it was ~1,300 before the fix).
  per_head <- sum(result$enteric_ch4_tier2) / 1000
  testthat::expect_gt(per_head, 50)
  testthat::expect_lt(per_head, 200)
})

testthat::test_that("Tier 2 adds Method_Enteric column", {
  testthat::skip_if_not_installed("pointblank")
  result <- dairy_tier2_fixture() |>
    estimate_energy_demand() |>
    whep:::.calc_enteric_ch4_tier2()

  result |>
    pointblank::expect_col_exists("method_enteric") |>
    pointblank::expect_col_vals_in_set(
      "method_enteric",
      c("IPCC_2019_Tier2")
    )
})

testthat::test_that(".join_ym gives sheep a single Ym regardless of weight or diet quality", {
  # Regression for #250: IPCC 2019 Table 10.13 gives a single Ym = 6.7% for
  # all sheep "irrespective of feed quality" -- there is no <75kg/>=75kg
  # split or 4.7% value in the source. Real-world sheep (~45 kg average)
  # were previously routed to the fabricated 4.7% branch.
  data <- tibble::tribble(
    ~species_gen, ~weight, ~diet_quality,
    "Sheep",       45,      "Medium",
    "Sheep",       90,      "Medium",
    "Sheep",       NA,      "Low",
    "Sheep",       45,      "High"
  )

  result <- whep:::.join_ym(data)

  testthat::expect_equal(result$ym_factor, rep(6.7, 4))
})

# .join_ym: no silent diet, no bare Ym ----------------------------------------

testthat::test_that(".join_ym declares the diet it assumed", {
  # Refusing the row excluded an animal whose methane exists. The Medium diet
  # is the declared assumption -- the same one `estimate_energy_demand()`
  # already makes for DE% one step upstream -- and it is stamped so a consumer
  # can filter the assumed rows out.
  data <- tibble::tibble(
    species_gen = "Cattle",
    weight = 600,
    gross_energy = 250,
    method_enteric = "IPCC_2019_Tier2"
  )

  testthat::expect_warning(result <- whep:::.join_ym(data), "diet_quality")

  medium_ym <- ipcc_tier2_ym_values |>
    dplyr::filter(category == "Cattle", feed_situation == "Medium") |>
    dplyr::pull(ym_percent)
  testthat::expect_equal(result$ym_factor, medium_ym)
  testthat::expect_match(result$method_enteric, "diet_assumed_medium")
})

testthat::test_that(".join_ym stamps only the rows whose diet was missing", {
  data <- tibble::tibble(
    species_gen = c("Cattle", "Cattle"),
    diet_quality = c("High", NA_character_),
    gross_energy = c(250, 250),
    method_enteric = "IPCC_2019_Tier2"
  )

  testthat::expect_warning(result <- whep:::.join_ym(data), "diet")

  testthat::expect_false(anyNA(result$ym_factor))
  testthat::expect_equal(
    grepl("diet_assumed_medium", result$method_enteric),
    c(FALSE, TRUE)
  )
})

testthat::test_that("a species with no Tier 2 Ym gets NA, not the cattle 6.5", {
  data <- tibble::tibble(
    species_gen = c("Cattle", "Horses"),
    diet_quality = "Medium",
    gross_energy = c(250, 120)
  )

  testthat::expect_warning(whep:::.join_ym(data), "Ym")
  result <- suppressWarnings(whep:::.join_ym(data))

  testthat::expect_equal(result$ym_factor[result$species_gen == "Cattle"], 6.5)
  testthat::expect_true(is.na(result$ym_factor[result$species_gen == "Horses"]))
})

testthat::test_that("Tier 2 enteric CH4 is NA where Ym is undefined", {
  result <- tibble::tibble(
    species = "Horses",
    cohort = "Adult",
    heads = 100,
    weight = 400,
    diet_quality = "Medium",
    gross_energy = 120,
    species_gen = "Horses"
  ) |>
    (\(x) suppressWarnings(whep:::.calc_enteric_ch4_tier2(x)))()

  testthat::expect_true(is.na(result$enteric_ch4_tier2))
})

# Tier 1 enteric edition (whep#601) --------------------------------------------

testthat::test_that("Tier 1 enteric reads the 2019 Tables 10.10/10.11", {
  # The as-shipped tables held the 2006 Guidelines' factors under a 2019 name.
  # By default Tier 1 now reads the 2019 Refinement: cattle and buffalo by
  # IPCC region (Table 10.11 (Updated)), sheep, goats and swine at the
  # productivity system Table 10.10 (Updated) footnote 1 assigns the region.
  data <- tibble::tribble(
    ~species,           ~iso3,
    "Dairy Cattle",     "DEU",
    "Beef Cattle",      "IND",
    "Buffalo",          "DEU",
    "Buffalo",          "IND",
    "Sheep",            "DEU",
    "Sheep",            "IND",
    "Goats",            "AUS",
    "Goats",            "NGA",
    "Swine - Market",   "USA",
    "Swine - Breeding", "BRA",
    "Horses",           "CHN"
  ) |>
    dplyr::mutate(heads = 10)

  result <- whep::calculate_enteric_ch4(data, tier = 1)

  testthat::expect_equal(
    result$enteric_ef_kgch4,
    c(126, 46, 78, 85, 9, 5, 9, 5, 1.5, 1, 18)
  )
  testthat::expect_equal(result$enteric_ch4_tier1, 10 * result$enteric_ef_kgch4)
  testthat::expect_true(all(
    result$method_enteric == "IPCC_2019_Tier1; enteric_ef_ipcc_2019"
  ))
  testthat::expect_false("region" %in% names(result))
})

testthat::test_that("rows the 2019 edition prices at nothing say so", {
  # Table 10.11 (Updated) records "no buffalo herds" for North America and
  # Oceania, and both editions give poultry no enteric factor. Those rows keep
  # the as-shipped factor, stamped, rather than becoming a silent zero or `NA`.
  # A sheep with no territory cannot be given a productivity system either.
  result <- tibble::tribble(
    ~species,           ~iso3,
    "Buffalo",          "USA",
    "Chickens, layers", "DEU",
    "Sheep",            NA_character_
  ) |>
    dplyr::mutate(heads = 1) |>
    whep::calculate_enteric_ch4(tier = 1)

  testthat::expect_equal(result$enteric_ef_kgch4, c(55, 0, 8))
  testthat::expect_true(all(
    result$method_enteric == "IPCC_2019_Tier1; enteric_ef_as_shipped_fallback"
  ))
})

testthat::test_that("enteric_ef_source as_shipped restores the old factors", {
  data <- tibble::tribble(
    ~species,       ~iso3,
    "Beef Cattle",  "DEU",
    "Dairy Cattle", "DEU",
    "Buffalo",      "IND",
    "Sheep",        "IND"
  ) |>
    dplyr::mutate(heads = 1)

  result <- whep::calculate_enteric_ch4(
    data,
    tier = 1,
    options = list(enteric_ef_source = "as_shipped")
  )

  testthat::expect_equal(result$enteric_ef_kgch4, c(57, 117, 55, 8))
  testthat::expect_true(all(
    result$method_enteric == "IPCC_2019_Tier1; enteric_ef_as_shipped"
  ))
  testthat::expect_error(
    whep::calculate_enteric_ch4(
      data,
      tier = 1,
      options = list(enteric_ef_source = "ipcc_2006")
    ),
    class = "rlang_error"
  )
})

testthat::test_that("the productivity footnote splits on IPCC region", {
  testthat::expect_equal(
    whep:::.enteric_productivity(
      c(
        "North America",
        "Western Europe",
        "Eastern Europe",
        "Oceania",
        "Africa",
        "Global",
        NA
      )
    ),
    c("High", "High", "High", "High", "Low", NA, NA)
  )
})

testthat::test_that(".gleam_region_of resolves polity_code natively and matches gleam_geographic_hierarchy", {
  # Direct polity_code and reporting_polity_code lookup via polity_regions.
  by_pol <- tibble::tibble(
    polity_code = c("ESP-1800-2025", "IND-1949-2025", "BRA-1909-2025")
  )
  testthat::expect_true(whep:::.has_gleam_region_key(by_pol))
  testthat::expect_identical(
    whep:::.gleam_region_of(by_pol),
    c("Western Europe", "South Asia", "Central & South America")
  )

  by_rep <- dplyr::rename(by_pol, reporting_polity_code = "polity_code")
  testthat::expect_true(whep:::.has_gleam_region_key(by_rep))
  testthat::expect_identical(
    whep:::.gleam_region_of(by_rep),
    c("Western Europe", "South Asia", "Central & South America")
  )

  # 100% parity with gleam_geographic_hierarchy across all 204 ISO3 codes.
  ggh <- whep::gleam_geographic_hierarchy
  testthat::expect_identical(
    whep:::.gleam_region_of(tibble::tibble(iso3 = ggh$iso3)),
    ggh$gleam_region
  )
})

testthat::test_that("calculate_enteric_ch4 matches area_code runs natively on polity_code", {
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

  res_pol_t1 <- whep::calculate_enteric_ch4(pol_t1, tier = 1)
  res_area_t1 <- whep::calculate_enteric_ch4(area_t1, tier = 1)

  testthat::expect_false("area_code" %in% names(res_pol_t1))
  testthat::expect_equal(
    res_pol_t1$enteric_ef_kgch4,
    res_area_t1$enteric_ef_kgch4
  )
  testthat::expect_equal(
    res_pol_t1$enteric_ch4_tier1,
    res_area_t1$enteric_ch4_tier1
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

  res_pol_t2 <- whep::calculate_enteric_ch4(pol_t2, tier = 2)
  res_area_t2 <- whep::calculate_enteric_ch4(area_t2, tier = 2)

  testthat::expect_false("area_code" %in% names(res_pol_t2))
  testthat::expect_equal(
    res_pol_t2$enteric_ch4_tier2,
    res_area_t2$enteric_ch4_tier2
  )
})

testthat::test_that("calculate_enteric_ch4 achieves exact (polity_code, year) parity with Boundary-1 area_code", {
  pol_t1 <- tibble::tribble(
    ~year, ~polity_code,     ~species,       ~heads,
    1980L, "BLX-1850-1999",  "Dairy Cattle", 100,
    1980L, "F51-1947-1993",  "Dairy Cattle", 200,
    1980L, "ANT-1961-2010",  "Dairy Cattle", 50,
    1995L, "SCG-1992-2006",  "Dairy Cattle", 75,
    1980L, "F228-1945-1991", "Dairy Cattle", 500,
    1980L, "F248-1947-1991", "Dairy Cattle", 150,
    2020L, "DEU-1990-2025",  "Beef Cattle",  300,
    2020L, "IND-1949-2025",  "Buffalo",      400,
    2020L, "ROW-1850-2025",  "Dairy Cattle", 25
  )
  area_t1 <- tibble::tribble(
    ~year, ~area_code, ~species,       ~heads,
    1980L, 15L,        "Dairy Cattle", 100,
    1980L, 51L,        "Dairy Cattle", 200,
    1980L, 151L,       "Dairy Cattle", 50,
    1995L, 186L,       "Dairy Cattle", 75,
    1980L, 228L,       "Dairy Cattle", 500,
    1980L, 248L,       "Dairy Cattle", 150,
    2020L, 79L,        "Beef Cattle",  300,
    2020L, 100L,       "Buffalo",      400,
    2020L, 999L,       "Dairy Cattle", 25
  )

  res_pol <- whep::calculate_enteric_ch4(pol_t1, tier = 1)
  res_area <- whep::calculate_enteric_ch4(area_t1, tier = 1)
  res_rep <- pol_t1 |>
    dplyr::rename(reporting_polity_code = "polity_code") |>
    whep::calculate_enteric_ch4(tier = 1)

  testthat::expect_false("area_code" %in% names(res_pol))
  testthat::expect_false("area_code" %in% names(res_rep))
  testthat::expect_equal(res_pol$enteric_ef_kgch4, res_area$enteric_ef_kgch4)
  testthat::expect_equal(res_pol$enteric_ch4_tier1, res_area$enteric_ch4_tier1)
  testthat::expect_equal(res_pol$enteric_ch4_tier1, res_rep$enteric_ch4_tier1)
  testthat::expect_equal(
    res_pol$enteric_ch4_tier1,
    res_pol$heads * res_pol$enteric_ef_kgch4
  )

  # Empty 0-row and invalid polity_code edge cases.
  testthat::expect_identical(
    whep:::.gleam_region_of(pol_t1[0, ]),
    character(0L)
  )
  testthat::expect_error(
    whep:::.gleam_region_of(tibble::tibble(polity_code = "")),
    class = "whep_invalid_polity_key"
  )
})

# Offline mathematical invariants, tier consistency, edge cases, and mocks -----

testthat::test_that("enteric CH4 obeys exact linearity in heads and GE, zero closure, bounds, and idempotency", {
  sp_10 <- c(
    "Dairy Cattle",
    "Beef Cattle",
    "Buffalo",
    "Sheep",
    "Goats",
    "Swine",
    "Poultry",
    "Horses",
    "Camels",
    "Mules and Asses"
  )

  # Tier 1: non-negativity, zero-head closure, exact homogeneity in heads,
  # cohort_heads precedence, and idempotency across ipcc_2019 and as_shipped
  for (src in c("ipcc_2019", "as_shipped")) {
    d0 <- tibble::tibble(
      species = sp_10,
      heads = 0,
      polity_code = "DEU-1990-2025"
    )
    d1 <- tibble::tibble(
      species = sp_10,
      heads = 10,
      polity_code = "DEU-1990-2025"
    )
    dk <- tibble::tibble(
      species = sp_10,
      heads = 35,
      polity_code = "DEU-1990-2025"
    )

    r0 <- whep::calculate_enteric_ch4(
      d0,
      tier = 1,
      options = list(enteric_ef_source = src)
    )
    r1 <- whep::calculate_enteric_ch4(
      d1,
      tier = 1,
      options = list(enteric_ef_source = src)
    )
    r1_b <- whep::calculate_enteric_ch4(
      d1,
      tier = 1,
      options = list(enteric_ef_source = src)
    )
    rk <- whep::calculate_enteric_ch4(
      dk,
      tier = 1,
      options = list(enteric_ef_source = src)
    )

    testthat::expect_identical(r1, r1_b)
    testthat::expect_true(all(r1$enteric_ef_kgch4 >= 0))
    testthat::expect_true(all(r1$enteric_ch4_tier1 >= 0))
    testthat::expect_true(all(r0$enteric_ch4_tier1 == 0))
    testthat::expect_equal(rk$enteric_ef_kgch4, r1$enteric_ef_kgch4)
    testthat::expect_equal(
      rk$enteric_ch4_tier1,
      3.5 * r1$enteric_ch4_tier1,
      tolerance = 1e-12
    )

    # cohort_heads takes precedence over heads in Tier 1
    d_coh <- dplyr::mutate(d1, cohort_heads = 2)
    r_coh <- whep::calculate_enteric_ch4(
      d_coh,
      tier = 1,
      options = list(enteric_ef_source = src)
    )
    testthat::expect_equal(r_coh$enteric_ch4_tier1, 2 * r_coh$enteric_ef_kgch4)
  }

  # Tier 2: exact IPCC Eq. 10.21 formula, linearity in gross_energy & heads,
  # zero closure, Feedlot vs Pasture Ym ratio, and idempotency
  e_conv <- whep::livestock_constants$energy_content_ch4_mj_kg
  t2_base <- tibble::tribble(
    ~species,       ~diet_quality, ~system,    ~gross_energy, ~heads,
    "Dairy Cattle", "High",        "Pasture",  300,           10,
    "Beef Cattle",  "Medium",      "Pasture",  150,           20,
    "Beef Cattle",  "High",        "Feedlot",  150,           20,
    "Buffalo",      "Medium",      "Pasture",  160,           15,
    "Sheep",        "Medium",      "Pasture",  25,            50,
    "Sheep",        "High",        "Feedlot",  25,            50,
    "Goats",        "Low",         "Pasture",  20,            40,
    "Camels",       "Low",         "Pasture",  120,           5
  )
  res_t2 <- whep:::.calc_enteric_ch4_tier2(t2_base)
  res_t2_b <- whep:::.calc_enteric_ch4_tier2(t2_base)
  testthat::expect_identical(res_t2, res_t2_b)
  testthat::expect_equal(
    res_t2$enteric_ch4_per_head,
    res_t2$gross_energy * (res_t2$ym_factor / 100) * 365 / e_conv,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    res_t2$enteric_ch4_tier2,
    res_t2$heads * res_t2$enteric_ch4_per_head,
    tolerance = 1e-12
  )
  testthat::expect_true(all(res_t2$enteric_ch4_per_head > 0))
  testthat::expect_true(all(res_t2$enteric_ch4_tier2 > 0))

  # Feedlot Cattle Ym = 3.0 vs Pasture Cattle Ym = 6.5 at equal GE
  testthat::expect_equal(
    res_t2$enteric_ch4_per_head[[3L]] / res_t2$enteric_ch4_per_head[[2L]],
    3.0 / 6.5,
    tolerance = 1e-12
  )
  # Sheep Ym = 6.7 invariant across Pasture and Feedlot
  testthat::expect_equal(
    res_t2$enteric_ch4_per_head[[6L]],
    res_t2$enteric_ch4_per_head[[5L]],
    tolerance = 1e-12
  )

  # Exact scaling in gross_energy and heads + zero closure
  res_ge2 <- whep:::.calc_enteric_ch4_tier2(
    dplyr::mutate(t2_base, gross_energy = .data$gross_energy * 2.5)
  )
  testthat::expect_equal(
    res_ge2$enteric_ch4_per_head,
    2.5 * res_t2$enteric_ch4_per_head,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    res_ge2$enteric_ch4_tier2,
    2.5 * res_t2$enteric_ch4_tier2,
    tolerance = 1e-12
  )

  res_h3 <- whep:::.calc_enteric_ch4_tier2(
    dplyr::mutate(t2_base, heads = .data$heads * 3)
  )
  testthat::expect_equal(
    res_h3$enteric_ch4_per_head,
    res_t2$enteric_ch4_per_head
  )
  testthat::expect_equal(
    res_h3$enteric_ch4_tier2,
    3 * res_t2$enteric_ch4_tier2,
    tolerance = 1e-12
  )

  res_z_h <- whep:::.calc_enteric_ch4_tier2(dplyr::mutate(t2_base, heads = 0))
  res_z_ge <- whep:::.calc_enteric_ch4_tier2(
    dplyr::mutate(t2_base, gross_energy = 0)
  )
  testthat::expect_true(all(res_z_h$enteric_ch4_tier2 == 0))
  testthat::expect_true(all(res_z_ge$enteric_ch4_per_head == 0))
  testthat::expect_true(all(res_z_ge$enteric_ch4_tier2 == 0))
})

testthat::test_that("Tier 1 ipcc_2019 matches ipcc_2019_refinement and agrees in order of magnitude with Tier 2", {
  sp_10 <- c(
    "Dairy Cattle",
    "Beef Cattle",
    "Buffalo",
    "Sheep",
    "Goats",
    "Swine",
    "Horses",
    "Camels",
    "Mules and Asses",
    "Poultry"
  )
  iso_9 <- c("DEU", "USA", "IND", "BRA", "NGA", "CHN", "AUS", "RUS", "SAU")
  grid <- tidyr::expand_grid(species = sp_10, iso3 = iso_9) |>
    dplyr::mutate(heads = 10)

  r_19 <- whep::calculate_enteric_ch4(
    grid,
    tier = 1,
    options = list(enteric_ef_source = "ipcc_2019")
  )
  r_ref <- whep::calculate_enteric_ch4(
    grid,
    tier = 1,
    options = list(enteric_ef_source = "ipcc_2019_refinement")
  )

  testthat::expect_equal(r_19$enteric_ef_kgch4, r_ref$enteric_ef_kgch4)
  testthat::expect_equal(r_19$enteric_ch4_tier1, r_ref$enteric_ch4_tier1)
  testthat::expect_true(any(stringr::str_detect(
    r_ref$method_enteric,
    "enteric_ef_ipcc_2019_refinement"
  )))

  # Tier 1 vs Tier 2 consistency on European Dairy vs Beef cattle:
  # Dairy > Beef in both tiers, and Tier 2 per-head stays within 2x of Tier 1
  cattle <- tibble::tribble(
    ~species,       ~cohort,        ~weight, ~milk_yield_kg_day, ~fat_percent, ~diet_quality, ~heads, ~polity_code,
    "Dairy Cattle", "Adult Female", 600,     20,                 4.0,          "High",        100,    "DEU-1990-2025",
    "Beef Cattle",  "Adult Male",   500,     0,                  NA_real_,     "Medium",      100,    "DEU-1990-2025"
  )
  c_t1 <- whep::calculate_enteric_ch4(cattle, tier = 1)
  c_t2 <- whep::calculate_enteric_ch4(cattle, tier = 2)
  testthat::expect_gt(c_t1$enteric_ef_kgch4[[1L]], c_t1$enteric_ef_kgch4[[2L]])
  testthat::expect_gt(
    c_t2$enteric_ch4_per_head[[1L]],
    c_t2$enteric_ch4_per_head[[2L]]
  )
  ratio_t2_t1 <- c_t2$enteric_ch4_per_head / c_t1$enteric_ef_kgch4
  testthat::expect_true(all(ratio_t2_t1 > 0.5 & ratio_t2_t1 < 2.0))

  # Auto-tier selection (tier = NULL) dispatches Tier 1 vs Tier 2 from schema
  auto_t1 <- whep::calculate_enteric_ch4(
    dplyr::select(cattle, "species", "heads", "polity_code")
  )
  auto_t2 <- whep::calculate_enteric_ch4(cattle)
  testthat::expect_true("enteric_ch4_tier1" %in% names(auto_t1))
  testthat::expect_true("enteric_ch4_tier2" %in% names(auto_t2))
  testthat::expect_identical(auto_t2, c_t2)
})

testthat::test_that("tier2_uncovered, camelid_mapping, explicit region, and unknown species work cleanly", {
  # Mixed covered (Dairy Cattle) + uncovered (Horses, Swine) under tier = 2
  mixed <- tibble::tribble(
    ~row_id, ~species,       ~cohort,        ~weight, ~milk_yield_kg_day, ~fat_percent, ~diet_quality, ~heads, ~polity_code,
    1L,      "Horses",       "Adult",        400,     0,                  NA_real_,     "Medium",      10,     "DEU-1990-2025",
    2L,      "Dairy Cattle", "Adult Female", 600,     20,                 4.0,          "High",        50,     "DEU-1990-2025",
    3L,      "Swine",        "Adult",        100,     0,                  NA_real_,     "High",        200,    "DEU-1990-2025"
  )

  # Default tier2_uncovered = "tier1": preserves row order, falls back uncovered
  # rows to Tier 1 EF, keeps Tier 2 for Dairy Cattle
  testthat::expect_message(
    r_mix_t1 <- whep::calculate_enteric_ch4(
      mixed,
      tier = 2,
      options = list(tier2_uncovered = "tier1")
    ),
    class = "whep_tier2_uncovered"
  )
  testthat::expect_identical(r_mix_t1$row_id, c(1L, 2L, 3L))
  testthat::expect_identical(r_mix_t1$method_enteric[[2L]], "IPCC_2019_Tier2")
  testthat::expect_true(stringr::str_detect(
    r_mix_t1$method_enteric[[1L]],
    "IPCC_2019_Tier1"
  ))
  testthat::expect_equal(r_mix_t1$enteric_ch4_tier2[[1L]], 10 * 18)
  testthat::expect_equal(r_mix_t1$enteric_ch4_tier2[[3L]], 200 * 1.5)

  # tier2_uncovered = "leave_na": warns and leaves uncovered species NA
  testthat::expect_warning(
    r_mix_na <- whep::calculate_enteric_ch4(
      mixed,
      tier = 2,
      options = list(tier2_uncovered = "leave_na")
    ),
    class = "whep_tier2_uncovered"
  )
  testthat::expect_true(is.na(r_mix_na$enteric_ch4_tier2[[1L]]))
  testthat::expect_true(is.finite(r_mix_na$enteric_ch4_tier2[[2L]]))
  testthat::expect_true(is.na(r_mix_na$enteric_ch4_tier2[[3L]]))

  # tier2_uncovered = "abort": aborts cleanly
  testthat::expect_error(
    whep::calculate_enteric_ch4(
      mixed,
      tier = 2,
      options = list(tier2_uncovered = "abort")
    ),
    class = "whep_tier2_uncovered"
  )

  # camelid_mapping: legacy_camels borrows Camels (with warning & stamp);
  # distinct keeps Other camelids separate with NA EF
  cam <- tibble::tibble(
    species = c("Camels", "Other camelids"),
    heads = c(10, 20),
    iso3 = c("PER", "PER")
  )
  testthat::expect_warning(
    cam_leg <- whep::calculate_enteric_ch4(
      cam,
      tier = 1,
      options = list(camelid_mapping = "legacy_camels")
    ),
    "legacy_camels"
  )
  testthat::expect_equal(cam_leg$enteric_ef_kgch4, c(46, 46))
  testthat::expect_true(stringr::str_detect(
    cam_leg$method_enteric[[2L]],
    "camelid_borrowed_camels"
  ))

  cam_dist <- whep::calculate_enteric_ch4(
    cam,
    tier = 1,
    options = list(camelid_mapping = "distinct")
  )
  testthat::expect_equal(cam_dist$enteric_ef_kgch4[[1L]], 46)
  testthat::expect_true(is.na(cam_dist$enteric_ef_kgch4[[2L]]))
  testthat::expect_error(
    whep::calculate_enteric_ch4(
      cam,
      tier = 1,
      options = list(camelid_mapping = "bad")
    ),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::calculate_enteric_ch4(
      cam,
      tier = 1,
      options = list(not_an_option = TRUE)
    ),
    class = "whep_manure_options"
  )

  # Explicit region column is preserved and overrides iso3; Global & unknown
  # region fall back to as-shipped Global EF
  exp_reg <- tibble::tribble(
    ~species,       ~heads, ~iso3, ~region,
    "Dairy Cattle", 10,     "IND", "North America",
    "Dairy Cattle", 10,     "DEU", "Global",
    "Dairy Cattle", 10,     "DEU", "Atlantis"
  )
  r_reg <- whep::calculate_enteric_ch4(exp_reg, tier = 1)
  testthat::expect_true("region" %in% names(r_reg))
  testthat::expect_identical(
    r_reg$region,
    c("North America", "Global", "Atlantis")
  )
  # North America dairy = 138; Global / Atlantis fall back to Global 80
  testthat::expect_equal(r_reg$enteric_ef_kgch4, c(138, 80, 80))

  # Unknown non-NA species stays in output with NA EF and NA CH4 (no drop)
  unk <- tibble::tibble(
    species = c("Dairy Cattle", "Unicorn"),
    heads = c(10, 20),
    iso3 = c("DEU", "DEU")
  )
  r_unk <- whep::calculate_enteric_ch4(unk, tier = 1)
  testthat::expect_identical(nrow(r_unk), 2L)
  testthat::expect_equal(r_unk$enteric_ef_kgch4[[1L]], 126)
  testthat::expect_true(is.na(r_unk$enteric_ef_kgch4[[2L]]))
  testthat::expect_true(is.na(r_unk$enteric_ch4_tier1[[2L]]))
})

testthat::test_that("edge cases: 0-row, NA heads/GE, duplicate keys, missing GE abort, mocks, data.table, and restricted access", {
  # 0-row inputs for Tier 1 (ipcc_2019), Tier 2, and .calc_enteric_ch4_tier2
  empty_t1 <- tibble::tibble(
    species = character(),
    heads = numeric(),
    polity_code = character()
  )
  out_e1 <- whep::calculate_enteric_ch4(empty_t1, tier = 1)
  testthat::expect_identical(nrow(out_e1), 0L)
  testthat::expect_true(all(
    c(
      "species_gen",
      "method_enteric",
      "enteric_ef_kgch4",
      "enteric_ch4_tier1"
    ) %in%
      names(out_e1)
  ))

  empty_t2 <- tibble::tibble(
    species = character(),
    cohort = character(),
    heads = numeric(),
    weight = numeric(),
    diet_quality = character(),
    gross_energy = numeric()
  )
  out_e2_d <- whep:::.calc_enteric_ch4_tier2(empty_t2)
  out_e2 <- whep::calculate_enteric_ch4(empty_t2, tier = 2)
  testthat::expect_identical(nrow(out_e2_d), 0L)
  testthat::expect_identical(nrow(out_e2), 0L)
  testthat::expect_true(all(
    c("ym_factor", "enteric_ch4_per_head", "enteric_ch4_tier2") %in%
      names(out_e2)
  ))

  # Missing gross_energy aborts in .calc_enteric_ch4_tier2
  testthat::expect_error(
    whep:::.calc_enteric_ch4_tier2(
      tibble::tibble(
        species = "Dairy Cattle",
        heads = 10,
        diet_quality = "High"
      )
    ),
    "gross_energy"
  )

  # Partial NA in pre-populated species_gen fills only the NA entries;
  # NA gross_energy on an uncovered species does NOT emit the Ym warning
  part_sg <- tibble::tibble(
    species = c("Dairy Cattle", "Horses"),
    species_gen = c(NA_character_, "Horses"),
    diet_quality = c("High", "Medium"),
    gross_energy = c(250, NA_real_),
    heads = c(10, 5)
  )
  testthat::expect_no_warning(
    r_psg <- whep:::.calc_enteric_ch4_tier2(part_sg)
  )
  testthat::expect_identical(r_psg$species_gen, c("Cattle", "Horses"))
  testthat::expect_true(is.finite(r_psg$enteric_ch4_tier2[[1L]]))
  testthat::expect_true(is.na(r_psg$enteric_ch4_tier2[[2L]]))

  # .join_ym without method_enteric column still stamps diet_assumed_medium
  testthat::expect_warning(
    r_ym_nom <- whep:::.join_ym(
      tibble::tibble(species_gen = "Cattle", gross_energy = 250)
    ),
    "diet_quality"
  )
  testthat::expect_identical(r_ym_nom$method_enteric, "diet_assumed_medium")
  testthat::expect_equal(r_ym_nom$ym_factor, 6.5)

  # NA heads propagate cleanly without tainting sibling rows; duplicate rows
  # preserve exact row count and per-row EFs
  dup_na <- tibble::tribble(
    ~species,       ~heads,   ~polity_code,
    "Dairy Cattle", 10,       "DEU-1990-2025",
    "Dairy Cattle", NA_real_, "DEU-1990-2025",
    "Dairy Cattle", 20,       "DEU-1990-2025"
  )
  r_dup <- whep::calculate_enteric_ch4(dup_na, tier = 1)
  testthat::expect_identical(nrow(r_dup), 3L)
  testthat::expect_equal(r_dup$enteric_ef_kgch4, c(126, 126, 126))
  testthat::expect_equal(r_dup$enteric_ch4_tier1[c(1L, 3L)], c(1260, 2520))
  testthat::expect_true(is.na(r_dup$enteric_ch4_tier1[[2L]]))

  # .gleam_region_of falls back to iso3 when polity_code is all NA
  pol_na_iso <- tibble::tibble(
    polity_code = c(NA_character_, NA_character_),
    iso3 = c("DEU", "BRA")
  )
  testthat::expect_identical(
    whep:::.gleam_region_of(pol_na_iso),
    c("Western Europe", "Central & South America")
  )
  testthat::expect_identical(
    whep:::.gleam_region_of(tibble::tibble(heads = c(1, 2))),
    c(NA_character_, NA_character_)
  )

  # Mocked get_ipcc_2019_refinement_coefs via local_mocked_bindings (no <<-)
  mock_env <- new.env(parent = emptyenv())
  mock_env$calls <- 0L
  mock_ref <- tibble::tribble(
    ~tier_level, ~region,          ~category,      ~productivity_system, ~ef_kg_ch4_head_yr,
    "Tier 1",    "Western Europe", "Dairy Cattle", "Mean",               999.5
  )
  testthat::local_mocked_bindings(
    get_ipcc_2019_refinement_coefs = function(which, ...) {
      mock_env$calls <- mock_env$calls + 1L
      mock_ref
    }
  )
  r_mock <- whep::calculate_enteric_ch4(
    tibble::tibble(
      species = c("Dairy Cattle", "Horses"),
      heads = c(10, 10),
      iso3 = c("DEU", "DEU")
    ),
    tier = 1,
    options = list(enteric_ef_source = "ipcc_2019_refinement")
  )
  testthat::expect_identical(mock_env$calls, 1L)
  # Dairy Cattle takes mocked 999.5; Horses (absent from mock) falls back to 18
  testthat::expect_equal(r_mock$enteric_ef_kgch4, c(999.5, 18))
  testthat::expect_true(stringr::str_detect(
    r_mock$method_enteric[[1L]],
    "enteric_ef_ipcc_2019_refinement"
  ))
  testthat::expect_true(stringr::str_detect(
    r_mock$method_enteric[[2L]],
    "enteric_ef_as_shipped_fallback"
  ))

  # data.table parity, immutability, and no .internal.selfref leak (T1 & T2)
  t1_tbl <- tibble::tibble(
    species = c("Dairy Cattle", "Sheep"),
    heads = c(100, 200),
    polity_code = c("DEU-1990-2025", "DEU-1990-2025")
  )
  t1_dt <- data.table::as.data.table(t1_tbl)
  snap_t1 <- names(t1_dt)
  out_t1_tbl <- whep::calculate_enteric_ch4(t1_tbl, tier = 1)
  out_t1_dt <- whep::calculate_enteric_ch4(t1_dt, tier = 1)
  testthat::expect_identical(out_t1_dt, out_t1_tbl)
  testthat::expect_identical(names(t1_dt), snap_t1)
  testthat::expect_s3_class(out_t1_dt, "tbl_df")
  testthat::expect_false(inherits(out_t1_dt, "data.table"))
  testthat::expect_null(attr(out_t1_dt, ".internal.selfref"))

  t2_tbl <- dairy_tier2_fixture() |>
    dplyr::mutate(polity_code = "DEU-1990-2025")
  t2_dt <- data.table::as.data.table(t2_tbl)
  out_t2_tbl <- whep::calculate_enteric_ch4(t2_tbl, tier = 2)
  out_t2_dt <- whep::calculate_enteric_ch4(t2_dt, tier = 2)
  testthat::expect_identical(out_t2_dt, out_t2_tbl)
  testthat::expect_s3_class(out_t2_dt, "tbl_df")
  testthat::expect_null(attr(out_t2_dt, ".internal.selfref"))

  # Restricted provenance propagates through Tier 1 (ipcc_2019, as_shipped)
  # and pure-covered Tier 2 even without a data_access column
  r_tag <- whep::whep_carry_access(
    tibble::tibble(x = 1, data_access = "restricted")
  )
  t1_r <- whep::whep_carry_access(t1_tbl, r_tag)
  r_t1_19 <- whep::calculate_enteric_ch4(t1_r, tier = 1)
  r_t1_sh <- whep::calculate_enteric_ch4(
    t1_r,
    tier = 1,
    options = list(enteric_ef_source = "as_shipped")
  )
  testthat::expect_identical(whep::whep_data_access(r_t1_19), "restricted")
  testthat::expect_identical(whep::whep_data_access(r_t1_sh), "restricted")

  t2_r <- whep::whep_carry_access(t2_tbl, r_tag)
  r_t2 <- whep::calculate_enteric_ch4(t2_r, tier = 2)
  testthat::expect_identical(whep::whep_data_access(r_t2), "restricted")
})

# Regression tests for mechanical bugs (W679 Bugs 15-19) ---------------------

testthat::test_that("Tier 1 enteric preserves NA species without dropping, crashing, or shifting EFs", {
  # Bug 15 HIGH SEVERITY: mixed fallback with NA species must NOT shift Buffalo
  # EF = 55 onto Chickens, layers or warn on replacement length mismatch.
  mixed_na <- tibble::tribble(
    ~species,           ~heads, ~iso3,
    "Buffalo",          10,     "USA",
    NA_character_,      20,     "DEU",
    "Chickens, layers", 30,     "DEU"
  )
  testthat::expect_no_warning(
    res_19 <- whep::calculate_enteric_ch4(mixed_na, tier = 1)
  )
  testthat::expect_identical(nrow(res_19), 3L)
  testthat::expect_equal(res_19$enteric_ef_kgch4[c(1L, 3L)], c(55, 0))
  testthat::expect_true(is.na(res_19$enteric_ef_kgch4[[2L]]))
  testthat::expect_equal(res_19$enteric_ch4_tier1[c(1L, 3L)], c(550, 0))
  testthat::expect_true(is.na(res_19$enteric_ch4_tier1[[2L]]))

  # Single NA species row under ipcc_2019 and as_shipped must not crash or drop
  one_na <- tibble::tibble(
    species = NA_character_,
    heads = 20,
    iso3 = "DEU"
  )
  testthat::expect_no_warning(
    res_one_19 <- whep::calculate_enteric_ch4(one_na, tier = 1)
  )
  testthat::expect_identical(nrow(res_one_19), 1L)
  testthat::expect_true(is.na(res_one_19$enteric_ef_kgch4))
  testthat::expect_true(is.na(res_one_19$enteric_ch4_tier1))

  testthat::expect_no_warning(
    res_one_sh <- whep::calculate_enteric_ch4(
      one_na,
      tier = 1,
      options = list(enteric_ef_source = "as_shipped")
    )
  )
  testthat::expect_identical(nrow(res_one_sh), 1L)
  testthat::expect_true(is.na(res_one_sh$enteric_ef_kgch4))
  testthat::expect_true(is.na(res_one_sh$enteric_ch4_tier1))

  # as_shipped with cattle + NA + non-cattle keeps all 3 rows in order
  ship_na <- tibble::tribble(
    ~species,       ~heads, ~iso3,
    "Dairy Cattle", 10,     "DEU",
    NA_character_,  20,     "DEU",
    "Sheep",        30,     "DEU"
  )
  testthat::expect_no_warning(
    res_sh_na <- whep::calculate_enteric_ch4(
      ship_na,
      tier = 1,
      options = list(enteric_ef_source = "as_shipped")
    )
  )
  testthat::expect_identical(nrow(res_sh_na), 3L)
  testthat::expect_equal(res_sh_na$enteric_ef_kgch4[c(1L, 3L)], c(117, 8))
  testthat::expect_true(is.na(res_sh_na$enteric_ef_kgch4[[2L]]))
})

testthat::test_that("0-row as_shipped Tier 1 keeps enteric_ef_kgch4 with zero warnings", {
  r_tag <- whep::whep_carry_access(
    tibble::tibble(x = 1, data_access = "restricted")
  )
  empty_t1 <- whep::whep_carry_access(
    tibble::tibble(
      species = character(),
      heads = numeric(),
      polity_code = character()
    ),
    r_tag
  )
  testthat::expect_no_warning(
    out_sh <- whep::calculate_enteric_ch4(
      empty_t1,
      tier = 1,
      options = list(enteric_ef_source = "as_shipped")
    )
  )
  testthat::expect_identical(nrow(out_sh), 0L)
  testthat::expect_true("enteric_ef_kgch4" %in% names(out_sh))
  testthat::expect_identical(out_sh$enteric_ef_kgch4, numeric(0L))
  testthat::expect_identical(out_sh$enteric_ch4_tier1, numeric(0L))
  testthat::expect_identical(whep::whep_data_access(out_sh), "restricted")
})

testthat::test_that("as_shipped Tier 1 preserves interleaved cattle and non-cattle row order", {
  interleaved <- tibble::tribble(
    ~id, ~species,       ~heads, ~iso3,
    1L,  "Sheep",        10,     "DEU",
    2L,  "Dairy Cattle", 20,     "DEU",
    3L,  "Horses",       30,     "DEU",
    4L,  "Beef Cattle",  40,     "DEU"
  )
  res_sh <- whep::calculate_enteric_ch4(
    interleaved,
    tier = 1,
    options = list(enteric_ef_source = "as_shipped")
  )
  testthat::expect_identical(res_sh$id, c(1L, 2L, 3L, 4L))
  testthat::expect_equal(res_sh$enteric_ef_kgch4, c(8, 117, 18, 57))
  testthat::expect_equal(
    res_sh$enteric_ch4_tier1,
    res_sh$heads * res_sh$enteric_ef_kgch4
  )
})

testthat::test_that(".join_ym falls back to diet_quality for Feedlot species lacking a Feedlot row", {
  feedlot_non_cs <- tibble::tibble(
    species = c("Buffalo", "Goats", "Camels", "Beef Cattle", "Sheep"),
    diet_quality = c("Medium", "Medium", "Low", "High", "Medium"),
    system = rep("Feedlot", 5L),
    gross_energy = c(200, 25, 120, 150, 25),
    heads = c(10, 10, 10, 10, 10)
  )
  testthat::expect_no_warning(
    res <- whep:::.calc_enteric_ch4_tier2(feedlot_non_cs)
  )
  testthat::expect_equal(res$ym_factor, c(6.5, 5.5, 5.0, 3.0, 6.7))
  testthat::expect_true(all(
    is.finite(res$enteric_ch4_tier2) & res$enteric_ch4_tier2 > 0
  ))
})

testthat::test_that("mixed covered and uncovered Tier 2 runs preserve restricted provenance", {
  r_tag <- whep::whep_carry_access(
    tibble::tibble(x = 1, data_access = "restricted")
  )
  mixed_r <- whep::whep_carry_access(
    tibble::tibble(
      species = c("Dairy Cattle", "Horses"),
      cohort = c("Adult Female", "Adult"),
      weight = c(600, 400),
      milk_yield_kg_day = c(20, 0),
      fat_percent = c(4, NA_real_),
      diet_quality = c("High", "Medium"),
      heads = c(100, 50),
      polity_code = c("DEU-1990-2025", "DEU-1990-2025")
    ),
    r_tag
  )

  out_ent <- suppressMessages(whep::calculate_enteric_ch4(mixed_r, tier = 2))
  testthat::expect_identical(whep::whep_data_access(out_ent), "restricted")
  testthat::expect_true(inherits(out_ent, "whep_restricted_tbl"))
  testthat::expect_null(attr(out_ent, ".internal.selfref"))

  out_all <- suppressMessages(whep::calculate_livestock_emissions(
    mixed_r,
    tier = 2
  ))
  testthat::expect_identical(whep::whep_data_access(out_all), "restricted")
  testthat::expect_true(inherits(out_all, "whep_restricted_tbl"))
  testthat::expect_null(attr(out_all, ".internal.selfref"))
})
