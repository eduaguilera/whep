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
  areas <- tibble::tribble(
    ~area_code, ~species,
    15L, "Dairy Cattle", # Belgium-Luxembourg -> Western Europe
    51L, "Dairy Cattle", # Czechoslovakia     -> Eastern Europe
    151L, "Dairy Cattle", # Netherlands Antilles -> Central & South America
    186L, "Dairy Cattle", # Serbia and Montenegro -> Western Europe
    228L, "Dairy Cattle", # USSR -> Russian Federation, IPCC Eastern Europe
    248L, "Dairy Cattle" # Yugoslav SFR -> Western Europe
  ) |>
    dplyr::mutate(heads = 1)

  result <- areas |>
    whep:::.calc_enteric_ch4_tier1()

  # IPCC 2019 Table 10.11 (Updated) dairy: Western Europe 126, Eastern Europe
  # 93, Latin America 87. None of them is the Global 80.
  testthat::expect_equal(
    result$enteric_ef_kgch4,
    c(126, 93, 87, 126, 93, 126)
  )
})

testthat::test_that("worldwide residual aggregates keep the Global EF", {
  # `polity_area_code` 999 (Rest of World) spans every continent -- it also
  # absorbs some 40 dependent territories such as Bermuda and Guam -- so the
  # Global average is the right factor for it and it is deliberately left out
  # of the #465 override table. This pins that as a decision, not an oversight.
  result <- tibble::tibble(
    area_code = 999L,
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

testthat::test_that("a plain country resolves from area_code alone", {
  # Regression for #678. `.has_gleam_region_key()` accepts `area_code`, but the
  # resolver had no leg for it: the ISO3 leg needed an `iso3` column and the
  # polity leg only covered dissolved federations. MEASURED on `origin/main`,
  # all four of these returned region = NA and the Global dairy EF of 80.
  result <- tibble::tribble(
    ~area_code, ~species,
    203L, "Dairy Cattle", # Spain  -> Western Europe
    231L, "Dairy Cattle", # USA    -> North America
    21L, "Dairy Cattle", # Brazil -> Latin America
    79L, "Dairy Cattle" # Germany -> Western Europe
  ) |>
    dplyr::mutate(heads = 1) |>
    whep:::.calc_enteric_ch4_tier1()

  # IPCC 2019 Table 10.11 (Updated) dairy: Western Europe 126, North America
  # 138, Latin America 87. None of them is the Global 80.
  testthat::expect_equal(result$enteric_ef_kgch4, c(126, 138, 87, 126))
})

testthat::test_that("area_code and iso3 keys resolve to the same region", {
  # The invariant behind #678: attaching the ISO3 that `.current_area_lookup()`
  # already holds for an `area_code` must not change the answer, over EVERY
  # reporting area rather than a handful. Before the fix the `area_code`-only
  # frame resolved 8 of 266 areas (the override table) against 214 with the
  # ISO3 attached.
  lookup <- tibble::as_tibble(
    whep:::.current_area_lookup(include_unmapped = TRUE)
  )
  by_code <- tibble::tibble(area_code = lookup$area_code)
  by_both <- dplyr::mutate(by_code, iso3 = as.character(lookup$area_iso3c))

  testthat::expect_equal(
    whep:::.gleam_region_of(by_code),
    whep:::.gleam_region_of(by_both)
  )
  # Guards the measurement itself: a lookup that stopped carrying ISO3 codes
  # would make the equality above hold vacuously.
  testthat::expect_gt(sum(!is.na(whep:::.gleam_region_of(by_code))), 200L)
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
