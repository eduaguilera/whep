# test_livestock_ipcc_2019.R --------------------------------------------------

testthat::test_that("get_ipcc_2019_refinement_coefs loads all 3 verified CSVs", {
  testthat::skip_if_not_installed("pointblank")

  # 1. Enteric EF (Tables 10.11 + 10.10 Updated)
  ent <- whep::get_ipcc_2019_refinement_coefs("enteric_ef")
  ent |>
    pointblank::expect_col_exists(c(
      "edition",
      "region",
      "category",
      "tier_level",
      "productivity_system",
      "ef_kg_ch4_head_yr",
      "unit",
      "ipcc_table",
      "ipcc_page",
      "productivity_note",
      "source"
    )) |>
    pointblank::expect_col_vals_in_set("edition", "ipcc_2019_refinement") |>
    pointblank::expect_col_vals_in_set("tier_level", c("Tier 1", "Tier 1a"))
  testthat::expect_equal(nrow(ent), 60L)
  testthat::expect_equal(sum(is.na(ent$ef_kg_ch4_head_yr)), 3L)
  testthat::expect_true(all(startsWith(ent$ipcc_page, "p. 10.")))
  testthat::expect_true(all(grepl(
    "c1784e747af9bb307e93f4170c12679a",
    ent$source
  )))

  # Exact parity of all 37 Tier 1 non-NA cells with whep::ipcc_enteric_ef_tier1
  ent_t1 <- ent |>
    dplyr::filter(tier_level == "Tier 1", !is.na(ef_kg_ch4_head_yr)) |>
    dplyr::mutate(
      prod_key = dplyr::if_else(
        productivity_system == "Mean",
        "All",
        productivity_system
      )
    )
  pkg_ent <- whep::ipcc_enteric_ef_tier1
  testthat::expect_equal(nrow(ent_t1), nrow(pkg_ent))
  idx_ent <- match(
    paste(pkg_ent$region, pkg_ent$category, pkg_ent$productivity),
    paste(ent_t1$region, ent_t1$category, ent_t1$prod_key)
  )
  testthat::expect_false(anyNA(idx_ent))
  testthat::expect_equal(
    ent_t1$ef_kg_ch4_head_yr[idx_ent],
    pkg_ent$ef_kg_head_yr,
    tolerance = 1e-12
  )

  # All 20 Tier 1a rows sit in Table 10.11 and bracket each regional Tier 1 mean
  t1a <- ent |>
    dplyr::filter(tier_level == "Tier 1a")
  testthat::expect_equal(nrow(t1a), 20L)
  t1a_bounds <- t1a |>
    dplyr::summarise(
      lo = min(ef_kg_ch4_head_yr),
      hi = max(ef_kg_ch4_head_yr),
      .by = c("region", "category")
    )
  t1_means <- ent |>
    dplyr::filter(tier_level == "Tier 1") |>
    dplyr::inner_join(t1a_bounds, by = c("region", "category"))
  testthat::expect_equal(nrow(t1_means), 10L)
  testthat::expect_true(all(
    t1_means$ef_kg_ch4_head_yr >= t1_means$lo &
      t1_means$ef_kg_ch4_head_yr <= t1_means$hi
  ))

  # 2. Direct N2O EF3 (Table 10.21 Updated + Ch 11 Table 11.1 Updated)
  ef3 <- whep::get_ipcc_2019_refinement_coefs("n2o_ef3")
  ef3 |>
    pointblank::expect_col_exists(c(
      "edition",
      "system",
      "engine_mms_type",
      "animal_class",
      "climate_disaggregation",
      "ef3_kg_n2o_n_per_kg_n",
      "unit",
      "ipcc_system",
      "ipcc_table",
      "ipcc_page",
      "climate_productivity_note",
      "source"
    )) |>
    pointblank::expect_col_vals_in_set("edition", "ipcc_2019_refinement")
  testthat::expect_equal(nrow(ef3), 27L)
  testthat::expect_equal(sum(is.na(ef3$ef3_kg_n2o_n_per_kg_n)), 1L)
  testthat::expect_identical(
    ef3$system[is.na(ef3$ef3_kg_n2o_n_per_kg_n)],
    "Burned for Fuel"
  )

  # Exact parity of all 8 engine-mapped rows with whep::ipcc_manure_ef3
  ef3_eng <- ef3 |>
    dplyr::filter(!is.na(engine_mms_type))
  pkg_ef3 <- whep::ipcc_manure_ef3 |>
    dplyr::filter(edition == "ipcc_2019")
  testthat::expect_equal(nrow(ef3_eng), nrow(pkg_ef3))
  idx_ef3 <- match(
    paste(pkg_ef3$mms_type, pkg_ef3$animal_class),
    paste(ef3_eng$engine_mms_type, ef3_eng$animal_class)
  )
  testthat::expect_false(anyNA(idx_ef3))
  testthat::expect_equal(
    ef3_eng$ef3_kg_n2o_n_per_kg_n[idx_ef3],
    pkg_ef3$ef3,
    tolerance = 1e-12
  )

  # 3. Tier 1 N excretion (Eq. 10.30 = Table 10.19 Updated x Table 10A.5 New)
  nex <- whep::get_ipcc_2019_refinement_coefs("n_excretion")
  nex |>
    pointblank::expect_col_exists(c(
      "edition",
      "region",
      "category",
      "productivity_system",
      "nrate_kg_1000kg_day",
      "tam_kg",
      "nex_kg_head_yr",
      "unit",
      "ipcc_category",
      "nrate_table",
      "nrate_page",
      "tam_table",
      "tam_page",
      "source"
    )) |>
    pointblank::expect_col_vals_in_set("edition", "ipcc_2019_refinement")
  testthat::expect_equal(nrow(nex), 135L)
  testthat::expect_equal(sum(is.na(nex$nex_kg_head_yr)), 2L)
  testthat::expect_setequal(
    nex$region[is.na(nex$nex_kg_head_yr)],
    c("North America", "Oceania")
  )
  testthat::expect_true(all(
    nex$category[is.na(nex$nex_kg_head_yr)] == "Buffalo"
  ))

  nex_ok <- dplyr::filter(nex, !is.na(nex_kg_head_yr))
  testthat::expect_equal(
    nex_ok$nex_kg_head_yr,
    nex_ok$nrate_kg_1000kg_day * nex_ok$tam_kg * 365 / 1000,
    tolerance = 1e-12
  )
  pkg_nex <- whep::ipcc_n_excretion_tier1
  testthat::expect_equal(nrow(nex_ok), nrow(pkg_nex))
  idx_nex <- match(
    paste(pkg_nex$region, pkg_nex$category),
    paste(nex_ok$region, nex_ok$category)
  )
  testthat::expect_false(anyNA(idx_nex))
  testthat::expect_equal(
    nex_ok$nex_kg_head_yr[idx_nex],
    pkg_nex$nex_kg_n_head_yr,
    tolerance = 1e-12
  )

  # Invalid table name aborts cleanly
  testthat::expect_error(
    whep::get_ipcc_2019_refinement_coefs("bogus"),
    class = "rlang_error"
  )
})

testthat::test_that("diagnose_ipcc_2019_divergence audits all 4 legacy tables", {
  testthat::skip_if_not_installed("pointblank")

  div <- whep::diagnose_ipcc_2019_divergence()
  div |>
    pointblank::expect_col_exists(c(
      "legacy_dataset",
      "region",
      "category",
      "context",
      "unit",
      "stored_value",
      "verified_value",
      "diff_abs",
      "pct_change",
      "differs",
      "status",
      "stored_edition_provenance",
      "verified_source"
    )) |>
    pointblank::expect_col_vals_in_set(
      "legacy_dataset",
      c(
        "ipcc_2019_enteric_ef_cattle",
        "ipcc_2019_enteric_ef_other",
        "ipcc_2019_n2o_ef_direct",
        "ipcc_2019_n_excretion"
      )
    ) |>
    pointblank::expect_col_vals_in_set(
      "status",
      c("exact_match", "diverges", "no_ipcc_counterpart", "unpublished_in_2019")
    )

  # 1. Cattle enteric: 2 exact matches, 16 diverging, 2 Global no-counterpart
  cattle <- dplyr::filter(div, legacy_dataset == "ipcc_2019_enteric_ef_cattle")
  testthat::expect_equal(nrow(cattle), 20L)
  testthat::expect_equal(sum(cattle$status == "exact_match"), 2L)
  testthat::expect_equal(sum(cattle$status == "diverges"), 16L)
  testthat::expect_equal(sum(cattle$status == "no_ipcc_counterpart"), 2L)
  na_dairy <- dplyr::filter(
    cattle,
    region == "North America",
    category == "Dairy Cattle"
  )
  testthat::expect_equal(na_dairy$stored_value, 128)
  testthat::expect_equal(na_dairy$verified_value, 138)
  testthat::expect_equal(na_dairy$pct_change, 100 * 10 / 128, tolerance = 1e-12)

  # 2. Other enteric: Buffalo 9 regions, Sheep/Goats/Swine productivity splits
  other <- dplyr::filter(div, legacy_dataset == "ipcc_2019_enteric_ef_other")
  testthat::expect_equal(sum(other$category == "Buffalo"), 9L)
  buf_ind <- dplyr::filter(
    other,
    category == "Buffalo",
    region == "Indian Subcontinent"
  )
  testthat::expect_equal(buf_ind$stored_value, 55)
  testthat::expect_equal(buf_ind$verified_value, 85)
  testthat::expect_equal(buf_ind$status, "diverges")
  poultry <- dplyr::filter(other, category == "Poultry")
  testthat::expect_equal(poultry$status, "unpublished_in_2019")
  testthat::expect_true(is.na(poultry$verified_value))

  # 3. Direct N2O EF3: exact matches, key divergences, Pasture CPP/SO, composites
  ef3 <- dplyr::filter(div, legacy_dataset == "ipcc_2019_n2o_ef_direct")
  testthat::expect_equal(sum(ef3$status == "exact_match"), 4L)
  testthat::expect_equal(sum(ef3$status == "no_ipcc_counterpart"), 3L)
  testthat::expect_equal(sum(ef3$status == "unpublished_in_2019"), 1L)
  dry_lot <- dplyr::filter(ef3, category == "Dry Lot")
  testthat::expect_equal(dry_lot$stored_value, 0.005)
  testthat::expect_equal(dry_lot$verified_value, 0.02)
  testthat::expect_equal(dry_lot$pct_change, 300)
  pasture <- dplyr::filter(ef3, category == "Pasture/Range/Paddock")
  testthat::expect_equal(nrow(pasture), 2L)
  testthat::expect_setequal(pasture$verified_value, c(0.004, 0.003))
  digester <- dplyr::filter(ef3, category == "Anaerobic Digester")
  testthat::expect_equal(digester$stored_value, 0)
  testthat::expect_equal(digester$verified_value, 0.0006)
  testthat::expect_true(is.na(digester$pct_change))

  # 4. N excretion: all 18 regional cattle rows diverge + 2 Global + 90 non-cattle
  nex <- dplyr::filter(div, legacy_dataset == "ipcc_2019_n_excretion")
  testthat::expect_equal(nrow(nex), 110L)
  na_nex <- dplyr::filter(
    nex,
    region == "North America",
    category == "Dairy Cattle"
  )
  testthat::expect_equal(na_nex$stored_value, 105)
  testthat::expect_equal(na_nex$verified_value, 0.59 * 650 * 365 / 1000)

  # only_divergent = TRUE excludes exact matches
  only_div <- whep::diagnose_ipcc_2019_divergence(only_divergent = TRUE)
  testthat::expect_true(all(only_div$differs))
  testthat::expect_equal(nrow(only_div), sum(div$differs))
  testthat::expect_false(any(only_div$status == "exact_match"))

  # Error branch
  testthat::expect_error(
    whep::diagnose_ipcc_2019_divergence(only_divergent = "yes"),
    class = "whep_error_invalid_arg"
  )
})

testthat::test_that("check_excretion_faostat_floor catches 5-country floor and ratios", {
  # Exact 5-country cattle pattern documented in eduaguilera/whep#601 (Sep 29)
  # plus one feasible well-aligned country (DEU) and one high-ratio country (ARG)
  whep_tbl <- tibble::tribble(
    ~iso3, ~species_group, ~whep_excreted_n,
    "LBN", "cattle",          3097.293,
    "NPL", "cattle",         56938.649,
    "PSE", "cattle",          1400.951,
    "SAU", "cattle",         16735.019,
    "TUR", "cattle",        587899.490,
    "DEU", "cattle",        950000.000,
    "ARG", "cattle",       2500000.000
  )
  fao_tbl <- tibble::tribble(
    ~iso3, ~species_group, ~faostat_excreted_n, ~faostat_pasture_n, ~faostat_treated_n,
    "LBN", "cattle",          5509.097,         5509.097 * 0.882550, 5509.097 * (1 - 0.882550) - 371.587,
    "NPL", "cattle",        139621.035,       139621.035 * 0.500452, 139621.035 * (1 - 0.500452) - 36142.737,
    "PSE", "cattle",          2691.591,         2691.591 * 0.880968, 2691.591 * (1 - 0.880968) - 185.806,
    "SAU", "cattle",         35511.946,        35511.946 * 0.879049, 35511.946 * (1 - 0.879049) - 2519.607,
    "TUR", "cattle",       1015154.900,      1015154.900 * 0.879863, 1015154.900 * (1 - 0.879863) - 71199.590,
    "DEU", "cattle",        920000.000,       250000.000,            670000.000,
    "ARG", "cattle",       1000000.000,       850000.000,            150000.000
  )

  res <- whep::check_excretion_faostat_floor(whep_tbl, fao_tbl)

  five <- dplyr::filter(res, iso3 %in% c("LBN", "NPL", "PSE", "SAU", "TUR"))
  testthat::expect_true(all(five$is_below_residual_floor))
  testthat::expect_true(all(five$is_below_abs_floor))
  testthat::expect_equal(
    sum(five$residual_infeasibility_n),
    8792.826,
    tolerance = 0.5
  )
  # Nepal is the dominant infeasibility case
  npl <- dplyr::filter(res, iso3 == "NPL")
  testthat::expect_equal(
    npl$residual_infeasibility_n,
    7699.176,
    tolerance = 0.2
  )
  testthat::expect_equal(npl$ratio_flag, "below_lower")
  testthat::expect_true(npl$is_extreme_ratio)

  # DEU is within bounds and feasible; ARG is above_upper but still feasible
  deu <- dplyr::filter(res, iso3 == "DEU")
  testthat::expect_equal(deu$ratio_flag, "within_bounds")
  testthat::expect_false(deu$is_extreme_ratio)
  testthat::expect_false(deu$is_below_residual_floor)
  testthat::expect_false(deu$is_below_abs_floor)

  arg <- dplyr::filter(res, iso3 == "ARG")
  testthat::expect_equal(arg$ratio_flag, "above_upper")
  testthat::expect_true(arg$is_extreme_ratio)
  testthat::expect_false(arg$is_below_residual_floor)
  testthat::expect_equal(arg$whep_excreted_n, 2500000.0)
})

testthat::test_that("check_excretion_faostat_floor supports long FAOSTAT, years, and edge cases", {
  # Long FAOSTAT format with leaf cattle items summed automatically per key
  whep_yr <- tibble::tribble(
    ~polity_code,    ~year, ~species_group, ~manure_n_mg,
    "NPL-1950-2025", 2020L, "cattle",        40000,
    "NPL-1950-2025", 2020L, "cattle",        20000,
    "DEU-1990-2025", 2020L, "cattle",       950000,
    "ESP-1800-2025", 2020L, "cattle",       300000
  )
  fao_long <- tibble::tribble(
    ~polity_code,    ~year, ~species_group, ~element_code, ~value,
    "NPL-1950-2025", 2020L, "cattle",       72538L,         60000,
    "NPL-1950-2025", 2020L, "cattle",       72538L,         80000,
    "NPL-1950-2025", 2020L, "cattle",       72380L,         70000,
    "NPL-1950-2025", 2020L, "cattle",       72386L,         34000,
    "NPL-1950-2025", 2020L, "cattle",       99999L,        123456,
    "DEU-1990-2025", 2020L, "cattle",       72538L,        920000,
    "DEU-1990-2025", 2020L, "cattle",       72380L,        250000,
    "DEU-1990-2025", 2020L, "cattle",       72386L,        670000,
    "FRA-1945-2025", 2020L, "cattle",       72538L,             0
  )

  res <- whep::check_excretion_faostat_floor(
    whep_yr,
    fao_long,
    ratio_bounds = c(0.6, 1.5)
  )
  testthat::expect_true("year" %in% names(res))
  testthat::expect_equal(nrow(res), 4L)

  npl <- dplyr::filter(res, polity_code == "NPL-1950-2025")
  testthat::expect_equal(npl$whep_excreted_n, 60000)
  testthat::expect_equal(npl$faostat_excreted_n, 140000)
  testthat::expect_equal(npl$faostat_residual_n, 36000)
  testthat::expect_equal(npl$residual_infeasibility_n, 6000)
  testthat::expect_true(npl$is_below_residual_floor)
  testthat::expect_equal(npl$ratio_flag, "below_lower")

  # Unmatched WHEP-only and zero FAOSTAT rows stay uncomparable without crash
  esp <- dplyr::filter(res, polity_code == "ESP-1800-2025")
  testthat::expect_equal(esp$ratio_flag, "uncomparable")
  testthat::expect_false(esp$is_extreme_ratio)
  fra <- dplyr::filter(res, polity_code == "FRA-1945-2025")
  testthat::expect_equal(fra$ratio_flag, "uncomparable")

  # Empty inputs return typed 0-row tibble
  empty_res <- whep::check_excretion_faostat_floor(whep_yr[0, ], fao_long[0, ])
  testthat::expect_equal(nrow(empty_res), 0L)
  testthat::expect_true("residual_infeasibility_n" %in% names(empty_res))

  # Error branches
  testthat::expect_error(
    whep::check_excretion_faostat_floor(list(), fao_long),
    class = "whep_error_excretion_floor_input"
  )
  testthat::expect_error(
    whep::check_excretion_faostat_floor(
      whep_yr,
      fao_long,
      ratio_bounds = c(2, 1)
    ),
    class = "whep_error_excretion_floor_input"
  )
  testthat::expect_error(
    whep::check_excretion_faostat_floor(
      whep_yr,
      fao_long,
      ratio_bounds = c(0, 2)
    ),
    class = "whep_error_excretion_floor_input"
  )
  testthat::expect_error(
    whep::check_excretion_faostat_floor(
      dplyr::select(whep_yr, -polity_code),
      fao_long
    ),
    class = "whep_error_excretion_floor_input"
  )
  testthat::expect_error(
    whep::check_excretion_faostat_floor(
      dplyr::select(whep_yr, -manure_n_mg),
      fao_long
    ),
    class = "whep_error_excretion_floor_input"
  )
  testthat::expect_error(
    whep::check_excretion_faostat_floor(
      whep_yr,
      dplyr::filter(fao_long, element_code != 72538L)
    ),
    class = "whep_error_excretion_floor_input"
  )
})

testthat::test_that("opt-in ipcc_2019_refinement and ef_edition preserve defaults", {
  herd <- tibble::tribble(
    ~species,             ~polity_code,    ~heads,
    "Dairy Cattle",       "USA-1959-2025", 1000,
    "Cattle, non-dairy",  "DEU-1990-2025", 2000,
    "Buffalo",            "IND-1949-2025",  500,
    "Sheep",              "KEN-1963-2025", 3000,
    "Goats",              "AUS-1901-2025", 1500,
    "Pigs",               "BRA-1909-2025", 4000,
    "Chickens, layers",   "DEU-1990-2025", 5000
  )

  # Default outputs remain 100% bit-for-bit unchanged (Policy 18)
  res_default <- whep::calculate_livestock_emissions(herd, tier = 1)
  res_explicit_2019 <- whep::calculate_livestock_emissions(
    herd,
    tier = 1,
    options = list(
      enteric_ef_source = "ipcc_2019",
      ef3_source = "ipcc_2019",
      nex_source = "ipcc_2019"
    )
  )
  testthat::expect_identical(res_default, res_explicit_2019)

  # Opt-in ipcc_2019_refinement (CSV-backed) matches ipcc_2019 numerically
  res_ref <- whep::calculate_livestock_emissions(
    herd,
    tier = 1,
    options = list(
      ef_edition = "ipcc_2019_refinement",
      nex_source = "ipcc_2019_refinement"
    )
  )
  testthat::expect_equal(
    res_ref$enteric_ch4_tier1,
    res_default$enteric_ch4_tier1,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    res_ref$n_excretion,
    res_default$n_excretion,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    res_ref$manure_n2o_direct,
    res_default$manure_n2o_direct,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    res_ref$manure_n2o_total,
    res_default$manure_n2o_total,
    tolerance = 1e-12
  )
  # Provenance stamps record the explicit CSV-backed edition
  non_poultry <- res_ref$species != "Chickens, layers"
  testthat::expect_true(all(grepl(
    "enteric_ef_ipcc_2019_refinement",
    res_ref$method_enteric[non_poultry]
  )))
  testthat::expect_true(all(grepl(
    "nex_ipcc_2019_refinement",
    res_ref$method_manure_n2o
  )))
  testthat::expect_true(all(grepl(
    "ef3_ipcc_2019_refinement; slurry_crust_half",
    res_ref$method_manure_n2o
  )))

  # ef_edition = "legacy" reproduces as_shipped enteric EF & direct EF3 exactly
  res_legacy <- whep::calculate_livestock_emissions(
    herd,
    tier = 1,
    options = list(ef_edition = "legacy")
  )
  res_as_shipped <- whep::calculate_livestock_emissions(
    herd,
    tier = 1,
    options = list(enteric_ef_source = "as_shipped", ef3_source = "as_shipped")
  )
  testthat::expect_identical(res_legacy, res_as_shipped)
  testthat::expect_false(isTRUE(all.equal(
    res_legacy$enteric_ch4_tier1,
    res_ref$enteric_ch4_tier1
  )))
  testthat::expect_false(isTRUE(all.equal(
    res_legacy$manure_n2o_direct,
    res_ref$manure_n2o_direct
  )))

  # PR #1950 IPCC 2006 Tier 1 N excretion option remains fully compatible
  herd_dev <- dplyr::filter(
    herd,
    polity_code %in% c("USA-1959-2025", "DEU-1990-2025")
  )
  res_2006 <- whep::calculate_manure_emissions(
    herd_dev,
    tier = 1,
    options = list(nex_source = "ipcc_2006")
  )
  testthat::expect_true(all(grepl("nex_ipcc_2006", res_2006$method_manure_n2o)))

  # Strict missing-cell behavior under nex_source = "ipcc_2019_refinement"
  na_buf <- tibble::tibble(
    species = "Buffalo",
    polity_code = "USA-1959-2025",
    heads = 10
  )
  testthat::expect_error(
    whep::calculate_manure_emissions(
      na_buf,
      tier = 1,
      options = list(nex_source = "ipcc_2019_refinement")
    ),
    class = "whep_missing_nex"
  )
  fb_buf <- whep::calculate_manure_emissions(
    na_buf,
    tier = 1,
    options = list(
      nex_source = "ipcc_2019_refinement",
      nex_missing = "as_shipped"
    )
  )
  testthat::expect_true(grepl(
    "nex_as_shipped_fallback",
    fb_buf$method_manure_n2o
  ))

  # apply_management_losses supports ef3_source = "ipcc_2019_refinement"
  excretion <- tibble::tribble(
    ~year, ~territory,      ~sub_territory, ~livestock_category,
    ~n_excretion, ~c_excretion, ~vs_excretion,
    2020L, "ESP-1800-2025", NA,             "Cattle_milk",
    100,          1900,         60
  )
  sp <- whep::split_manure_management(excretion)
  loss_default <- whep::apply_management_losses(sp)
  loss_ref <- whep::apply_management_losses(
    sp,
    options = list(ef3_source = "ipcc_2019_refinement")
  )
  testthat::expect_equal(
    loss_ref$n2o_direct_n,
    loss_default$n2o_direct_n,
    tolerance = 1e-12
  )
  testthat::expect_true(all(
    loss_ref$method_direct_n2o == "ipcc_2019_refinement; slurry_crust_half"
  ))

  # Error branches: invalid ef_edition and conflicting option pairs
  testthat::expect_error(
    whep::calculate_livestock_emissions(
      herd,
      tier = 1,
      options = list(ef_edition = "ipcc_2006")
    ),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::calculate_livestock_emissions(
      herd,
      tier = 1,
      options = list(ef_edition = "legacy", ef3_source = "ipcc_2019")
    ),
    class = "whep_manure_options"
  )
  testthat::expect_error(
    whep::calculate_livestock_emissions(
      herd,
      tier = 1,
      options = list(
        ef_edition = "ipcc_2019_refinement",
        enteric_ef_source = "as_shipped"
      )
    ),
    class = "whep_manure_options"
  )
})

testthat::test_that("check_excretion_faostat_floor preserves dt immutability, access, and NA edges", {
  w_dt <- data.table::data.table(
    polity_code = c(
      "DEU-1990-2025",
      "DEU-1990-2025",
      "NPL-1950-2025",
      NA_character_
    ),
    year = c(2020L, 2020L, 2020L, 2020L),
    species_group = c("cattle", "cattle", "cattle", "cattle"),
    whep_excreted_n = c(0, NA_real_, NA_real_, 100)
  )
  f_dt <- data.table::data.table(
    polity_code = c("DEU-1990-2025", "NPL-1950-2025", NA_character_),
    year = c(2020, 2020, 2020),
    species_group = c("cattle", "cattle", "cattle"),
    faostat_excreted_n = c(100, 200, 100),
    faostat_pasture_n = c(NA_real_, 50, 20),
    faostat_treated_n = c(NA_real_, 50, 80)
  )
  w_snap <- data.table::copy(w_dt)
  f_snap <- data.table::copy(f_dt)

  res <- whep::check_excretion_faostat_floor(w_dt, f_dt)
  testthat::expect_identical(w_dt, w_snap)
  testthat::expect_identical(f_dt, f_snap)
  testthat::expect_null(attr(res, ".internal.selfref"))
  testthat::expect_identical(nrow(res), 3L)

  # Real zero stays 0, all-NA group stays NA_real_, NA key sorts last
  deu <- res[res$polity_code %in% "DEU-1990-2025", ]
  npl <- res[res$polity_code %in% "NPL-1950-2025", ]
  testthat::expect_identical(deu$whep_excreted_n, 0)
  testthat::expect_true(is.na(npl$whep_excreted_n))
  testthat::expect_true(is.na(res$polity_code[[3L]]))
  testthat::expect_equal(res$whep_to_faostat_ratio[[3L]], 1)

  # Single-sided empty inputs preserve schema and values
  one_side <- whep::check_excretion_faostat_floor(w_dt[0L], f_dt)
  testthat::expect_identical(nrow(one_side), 3L)
  testthat::expect_true(all(is.na(one_side$whep_excreted_n)))

  # Restricted provenance propagates on both non-empty and empty outputs
  w_res <- tibble::as_tibble(w_dt) |>
    dplyr::mutate(data_access = "restricted") |>
    whep::whep_carry_access()
  out_res <- whep::check_excretion_faostat_floor(w_res, tibble::as_tibble(f_dt))
  testthat::expect_identical(whep::whep_data_access(out_res), "restricted")
  testthat::expect_s3_class(out_res, "whep_restricted_tbl")
  testthat::expect_null(attr(out_res, ".internal.selfref"))

  empty_res <- whep::check_excretion_faostat_floor(
    w_res[0L, ],
    tibble::as_tibble(f_dt)[0L, ]
  )
  testthat::expect_identical(whep::whep_data_access(empty_res), "restricted")
  testthat::expect_identical(nrow(empty_res), 0L)
})

testthat::test_that("IPCC 2019 refinement tables obey key uniqueness, bounds, and tier/climate ordering", {
  # Default table argument resolves to "enteric_ef".
  ent <- whep::get_ipcc_2019_refinement_coefs()
  testthat::expect_identical(
    ent,
    whep::get_ipcc_2019_refinement_coefs("enteric_ef")
  )
  ef3 <- whep::get_ipcc_2019_refinement_coefs("n2o_ef3")
  nex <- whep::get_ipcc_2019_refinement_coefs("n_excretion")

  # Composite primary keys are unique in every table.
  testthat::expect_equal(
    anyDuplicated(ent[, c(
      "region",
      "category",
      "tier_level",
      "productivity_system"
    )]),
    0L
  )
  testthat::expect_equal(
    anyDuplicated(ef3[, c(
      "system",
      "animal_class",
      "climate_disaggregation"
    )]),
    0L
  )
  testthat::expect_equal(anyDuplicated(nex[, c("region", "category")]), 0L)
  testthat::expect_equal(
    dplyr::n_distinct(nex$region) * dplyr::n_distinct(nex$category),
    nrow(nex)
  )

  # Strict physical bounds for enteric EF, direct N2O EF3, and N excretion.
  ent_vals <- ent$ef_kg_ch4_head_yr[!is.na(ent$ef_kg_ch4_head_yr)]
  testthat::expect_true(all(is.finite(ent_vals) & ent_vals > 0))

  # Table 10.10 non-cattle High productivity EF strictly exceeds Low EF.
  t10_hi_lo <- ent |>
    dplyr::filter(
      .data$ipcc_table == "Table 10.10 (Updated)",
      .data$productivity_system %in% c("High", "Low")
    ) |>
    dplyr::select("category", "productivity_system", "ef_kg_ch4_head_yr") |>
    tidyr::pivot_wider(
      names_from = "productivity_system",
      values_from = "ef_kg_ch4_head_yr"
    )
  testthat::expect_equal(nrow(t10_hi_lo), 3L)
  testthat::expect_true(all(t10_hi_lo$High > t10_hi_lo$Low))

  ef3_vals <- ef3$ef3_kg_n2o_n_per_kg_n[!is.na(ef3$ef3_kg_n2o_n_per_kg_n)]
  testthat::expect_true(
    all(is.finite(ef3_vals) & ef3_vals >= 0 & ef3_vals < 0.1)
  )

  # Ch. 11 Pasture/Range/Paddock cattle_poultry_pigs: dry < aggregated < wet.
  prp_cpp <- ef3 |>
    dplyr::filter(
      .data$system == "Pasture/Range/Paddock",
      .data$animal_class == "cattle_poultry_pigs"
    )
  ef_dry <- prp_cpp$ef3_kg_n2o_n_per_kg_n[
    prp_cpp$climate_disaggregation == "dry"
  ]
  ef_agg <- prp_cpp$ef3_kg_n2o_n_per_kg_n[
    prp_cpp$climate_disaggregation == "aggregated"
  ]
  ef_wet <- prp_cpp$ef3_kg_n2o_n_per_kg_n[
    prp_cpp$climate_disaggregation == "wet"
  ]
  testthat::expect_lt(ef_dry, ef_agg)
  testthat::expect_lt(ef_agg, ef_wet)

  # N excretion positivity and NA consistency across components.
  nex_na <- is.na(nex$nex_kg_head_yr)
  testthat::expect_identical(
    nex_na,
    is.na(nex$nrate_kg_1000kg_day) | is.na(nex$tam_kg)
  )
  testthat::expect_true(all(nex$nrate_kg_1000kg_day[!nex_na] > 0))
  testthat::expect_true(all(nex$tam_kg[!nex_na] > 0))
  testthat::expect_true(all(nex$nex_kg_head_yr[!nex_na] > 0))
})

testthat::test_that("diagnose_ipcc_2019_divergence satisfies algebraic invariants and mocked reader dispatch", {
  div1 <- whep::diagnose_ipcc_2019_divergence(only_divergent = FALSE)
  div2 <- whep::diagnose_ipcc_2019_divergence(only_divergent = FALSE)
  testthat::expect_identical(div1, div2)
  testthat::expect_null(attr(div1, ".internal.selfref"))
  testthat::expect_false(dplyr::is_grouped_df(div1))

  # Global algebraic identities across every row of the audit table.
  both_ok <- !is.na(div1$stored_value) & !is.na(div1$verified_value)
  testthat::expect_equal(
    div1$diff_abs[both_ok],
    div1$verified_value[both_ok] - div1$stored_value[both_ok],
    tolerance = 1e-12
  )
  nz_ok <- both_ok & abs(div1$stored_value) > 0
  testthat::expect_equal(
    div1$pct_change[nz_ok],
    100 * div1$diff_abs[nz_ok] / div1$stored_value[nz_ok],
    tolerance = 1e-12
  )
  testthat::expect_true(all(is.na(div1$pct_change[!nz_ok])))
  testthat::expect_identical(div1$differs, div1$status != "exact_match")

  is_exact <- div1$status == "exact_match"
  is_div <- div1$status == "diverges"
  is_missing_ref <- div1$status %in%
    c("no_ipcc_counterpart", "unpublished_in_2019")
  testthat::expect_true(all(abs(div1$diff_abs[is_exact]) <= 1e-12))
  testthat::expect_true(all(
    !is.na(div1$verified_value[is_div]) & abs(div1$diff_abs[is_div]) > 1e-12
  ))
  testthat::expect_true(all(is.na(div1$verified_value[is_missing_ref])))
  testthat::expect_true(all(is.na(div1$diff_abs[is_missing_ref])))

  # only_divergent = TRUE is an exact subset of only_divergent = FALSE.
  only_div <- whep::diagnose_ipcc_2019_divergence(only_divergent = TRUE)
  testthat::expect_identical(
    only_div,
    div1[div1$differs, , drop = FALSE]
  )

  # Extra invalid only_divergent branches abort cleanly.
  for (bad_flag in list(NA, c(TRUE, FALSE), 1, NULL)) {
    testthat::expect_error(
      whep::diagnose_ipcc_2019_divergence(only_divergent = bad_flag),
      class = "whep_error_invalid_arg"
    )
  }

  # Mocked whep_coef_table verifies exact stem dispatch and live sensitivity.
  seen <- new.env(parent = emptyenv())
  seen$stems <- character()
  real_coef <- whep::whep_coef_table
  testthat::local_mocked_bindings(
    whep_coef_table = function(name, ...) {
      seen$stems <- c(seen$stems, name)
      tbl <- real_coef(name, ...)
      if (identical(name, "ipcc_2019_refinement_enteric_ef")) {
        hit <- tbl$tier_level == "Tier 1" &
          tbl$region == "North America" &
          tbl$category == "Dairy Cattle"
        tbl$ef_kg_ch4_head_yr[hit] <- 128
      }
      tbl
    }
  )

  div_mod <- whep::diagnose_ipcc_2019_divergence()
  testthat::expect_identical(
    seen$stems,
    c(
      "ipcc_2019_refinement_enteric_ef",
      "ipcc_2019_refinement_n2o_ef3",
      "ipcc_2019_refinement_n_excretion_tier1"
    )
  )
  na_row <- dplyr::filter(
    div_mod,
    .data$legacy_dataset == "ipcc_2019_enteric_ef_cattle",
    .data$region == "North America",
    .data$category == "Dairy Cattle"
  )
  testthat::expect_identical(na_row$status, "exact_match")
  testthat::expect_false(na_row$differs)
  testthat::expect_equal(na_row$diff_abs, 0)
})

testthat::test_that("check_excretion_faostat_floor obeys scale homogeneity, monotonicity, and boundary identities", {
  whep_tbl <- tibble::tribble(
    ~iso3, ~species_group, ~whep_excreted_n,
    "AAA", "cattle",         50,
    "BBB", "cattle",        100,
    "CCC", "cattle",        200,
    "DDD", "cattle",        140,
    "EEE", "cattle",         60
  )
  fao_tbl <- tibble::tribble(
    ~iso3, ~species_group, ~faostat_excreted_n, ~faostat_pasture_n, ~faostat_treated_n,
    "AAA", "cattle",        100,                 50,                 20,
    "BBB", "cattle",        100,                 50,                 20,
    "CCC", "cattle",        100,                 50,                 20,
    "DDD", "cattle",        100,                 70,                 50,
    "EEE", "cattle",        100,                 50,                 30
  )

  res_base <- whep::check_excretion_faostat_floor(
    whep_tbl,
    fao_tbl,
    ratio_bounds = c(0.5, 2.0)
  )

  # Scaling all mass terms by k > 0 preserves ratios/shares/flags and scales
  # every mass quantity linearly by k.
  scale_k <- 1000
  res_kg <- whep::check_excretion_faostat_floor(
    dplyr::mutate(whep_tbl, whep_excreted_n = .data$whep_excreted_n * scale_k),
    dplyr::mutate(
      fao_tbl,
      faostat_excreted_n = .data$faostat_excreted_n * scale_k,
      faostat_pasture_n = .data$faostat_pasture_n * scale_k,
      faostat_treated_n = .data$faostat_treated_n * scale_k
    ),
    ratio_bounds = c(0.5, 2.0)
  )
  testthat::expect_equal(
    res_kg$whep_to_faostat_ratio,
    res_base$whep_to_faostat_ratio,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    res_kg$faostat_pasture_share,
    res_base$faostat_pasture_share,
    tolerance = 1e-12
  )
  testthat::expect_identical(res_kg$ratio_flag, res_base$ratio_flag)
  testthat::expect_identical(res_kg$is_extreme_ratio, res_base$is_extreme_ratio)
  testthat::expect_identical(
    res_kg$is_below_abs_floor,
    res_base$is_below_abs_floor
  )
  testthat::expect_identical(
    res_kg$is_below_residual_floor,
    res_base$is_below_residual_floor
  )
  mass_cols <- c(
    "whep_excreted_n",
    "faostat_excreted_n",
    "faostat_pasture_n",
    "faostat_treated_n",
    "faostat_residual_n",
    "abs_floor_n",
    "abs_floor_infeasibility_n",
    "residual_infeasibility_n"
  )
  for (col in mass_cols) {
    testthat::expect_equal(
      res_kg[[col]],
      res_base[[col]] * scale_k,
      tolerance = 1e-9
    )
  }

  # Exact closed-interval ratio bounds: 0.5 and 2.0 stay within_bounds.
  aaa <- res_base[res_base$iso3 == "AAA", ]
  ccc <- res_base[res_base$iso3 == "CCC", ]
  testthat::expect_identical(aaa$ratio_flag, "within_bounds")
  testthat::expect_false(aaa$is_extreme_ratio)
  testthat::expect_identical(ccc$ratio_flag, "within_bounds")
  testthat::expect_false(ccc$is_extreme_ratio)

  # Exact residual & abs floor conservation identities and non-negativity.
  testthat::expect_true(all(res_base$faostat_residual_n >= 0))
  testthat::expect_true(all(res_base$abs_floor_infeasibility_n >= 0))
  testthat::expect_true(all(res_base$residual_infeasibility_n >= 0))

  # DDD: pasture + treated (120) > excreted (100) clips residual cleanly to 0.
  ddd <- res_base[res_base$iso3 == "DDD", ]
  testthat::expect_equal(ddd$faostat_residual_n, 0)
  testthat::expect_equal(ddd$abs_floor_n, 70)
  testthat::expect_equal(ddd$residual_infeasibility_n, 0)
  testthat::expect_false(ddd$is_below_residual_floor)

  # EEE: whep = 60, pasture = 50, treated = 30 => residual = 20,
  # whep * (1 - 0.5) = 30 >= 20 feasible; abs_floor = 70 => shortfall = 10.
  eee <- res_base[res_base$iso3 == "EEE", ]
  testthat::expect_equal(eee$faostat_residual_n, 20)
  testthat::expect_equal(eee$abs_floor_n, 70)
  testthat::expect_equal(eee$abs_floor_infeasibility_n, 10)
  testthat::expect_true(eee$is_below_abs_floor)
  testthat::expect_equal(eee$residual_infeasibility_n, 0)
  testthat::expect_false(eee$is_below_residual_floor)

  # Monotonicity as whep_excreted_n increases against fixed FAOSTAT streams.
  w_mono <- tibble::tibble(
    iso3 = c("K1", "K2", "K3", "K4", "K5"),
    species_group = "cattle",
    whep_excreted_n = c(20, 40, 60, 80, 120)
  )
  f_mono <- tibble::tibble(
    iso3 = c("K1", "K2", "K3", "K4", "K5"),
    species_group = "cattle",
    faostat_excreted_n = 100,
    faostat_pasture_n = 50,
    faostat_treated_n = 20
  )
  res_mono <- whep::check_excretion_faostat_floor(w_mono, f_mono)
  testthat::expect_true(all(diff(res_mono$whep_to_faostat_ratio) > 0))
  testthat::expect_true(all(diff(res_mono$abs_floor_infeasibility_n) <= 0))
  testthat::expect_true(all(diff(res_mono$residual_infeasibility_n) <= 0))

  # Row-order invariance under input permutations.
  perm_w <- rev(seq_len(nrow(whep_tbl)))
  perm_f <- c(3L, 5L, 1L, 4L, 2L)
  res_perm <- whep::check_excretion_faostat_floor(
    whep_tbl[perm_w, ],
    fao_tbl[perm_f, ],
    ratio_bounds = c(0.5, 2.0)
  )
  testthat::expect_identical(res_perm, res_base)
})

testthat::test_that("check_excretion_faostat_floor handles aliases, RHS restricted dt, and validation errors", {
  # area_code + species + excreted_n + long data.table with char element_code
  w_dt <- data.table::data.table(
    area_code = 79L,
    species = "cattle",
    excreted_n = 1000
  )
  f_dt <- data.table::data.table(
    area_code = c(79L, 79L, 79L, 79L),
    species = rep("cattle", 4L),
    element_code = c("72538", "72380", "72386", NA_character_),
    value = c(1000, 300, 500, 999)
  )
  w_snap <- data.table::copy(w_dt)
  f_snap <- data.table::copy(f_dt)

  res_long <- whep::check_excretion_faostat_floor(w_dt, f_dt)
  testthat::expect_identical(w_dt, w_snap)
  testthat::expect_identical(f_dt, f_snap)
  testthat::expect_null(attr(res_long, ".internal.selfref"))
  testthat::expect_equal(res_long$faostat_residual_n, 200)
  testthat::expect_equal(res_long$whep_to_faostat_ratio, 1)

  # Wide table omitting optional pasture/treated columns keeps NA floors.
  w_t <- tibble::tibble(iso3 = "DEU", species = "cattle", manure_n_t = 500)
  f_min <- tibble::tibble(
    iso3 = "DEU",
    species = "cattle",
    faostat_excreted_n = 500
  )
  res_min <- whep::check_excretion_faostat_floor(w_t, f_min)
  testthat::expect_equal(res_min$whep_to_faostat_ratio, 1)
  testthat::expect_true(is.na(res_min$faostat_pasture_share))
  testthat::expect_true(is.na(res_min$abs_floor_n))
  testthat::expect_false(res_min$is_below_abs_floor)
  testthat::expect_false(res_min$is_below_residual_floor)

  # Non-empty WHEP with 0-row long FAOSTAT returns uncomparable row cleanly.
  f_long_0 <- tibble::tibble(
    iso3 = character(),
    species = character(),
    element_code = integer(),
    value = double()
  )
  res_w_only <- whep::check_excretion_faostat_floor(w_t, f_long_0)
  testthat::expect_equal(nrow(res_w_only), 1L)
  testthat::expect_identical(res_w_only$ratio_flag, "uncomparable")

  # Grouped tibble inputs return ungrouped tibbles.
  w_grp <- dplyr::group_by(w_t, .data$iso3)
  testthat::expect_false(dplyr::is_grouped_df(
    whep::check_excretion_faostat_floor(w_grp, f_min)
  ))

  # RHS restricted provenance propagates even without data_access column.
  f_rhs_r <- whep::whep_carry_access(
    dplyr::mutate(f_min, data_access = "restricted")
  ) |>
    dplyr::select(-"data_access")
  res_rhs_r <- whep::check_excretion_faostat_floor(w_t, f_rhs_r)
  testthat::expect_identical(whep::whep_data_access(res_rhs_r), "restricted")
  testthat::expect_error(
    whep::whep_assert_publishable(res_rhs_r),
    class = "whep_restricted_publish"
  )

  # Restricted data.table on RHS also propagates on 0-row output.
  f_dt_r <- data.table::as.data.table(
    dplyr::mutate(f_min, data_access = "restricted")
  ) |>
    whep::whep_carry_access()
  res_0_r <- whep::check_excretion_faostat_floor(w_t[0L, ], f_dt_r[0L])
  testthat::expect_equal(nrow(res_0_r), 0L)
  testthat::expect_identical(whep::whep_data_access(res_0_r), "restricted")
  testthat::expect_null(attr(res_0_r, ".internal.selfref"))

  # Additional ratio_bounds and schema abort paths.
  bad_bounds <- list(
    c(NA_real_, 2),
    c(0.5, Inf),
    c(-0.5, 2),
    c(1, 1),
    0.5,
    c("0.5", "2")
  )
  for (rb in bad_bounds) {
    testthat::expect_error(
      whep::check_excretion_faostat_floor(w_t, f_min, ratio_bounds = rb),
      class = "whep_error_excretion_floor_input"
    )
  }
  testthat::expect_error(
    whep::check_excretion_faostat_floor(w_t, "not_a_df"),
    class = "whep_error_excretion_floor_input"
  )
  testthat::expect_error(
    whep::check_excretion_faostat_floor(
      w_t,
      dplyr::select(f_min, -"species")
    ),
    class = "whep_error_excretion_floor_input"
  )
  testthat::expect_error(
    whep::check_excretion_faostat_floor(
      w_t,
      dplyr::select(f_min, -"faostat_excreted_n")
    ),
    class = "whep_error_excretion_floor_input"
  )
})

testthat::test_that("check_excretion_faostat_floor rejects non-finite and non-numeric excretion columns", {
  w_ok <- tibble::tibble(
    iso3 = "DEU",
    species_group = "cattle",
    whep_excreted_n = 100
  )
  f_ok <- tibble::tibble(
    iso3 = "DEU",
    species_group = "cattle",
    faostat_excreted_n = 100,
    faostat_pasture_n = 40,
    faostat_treated_n = 50
  )

  # Inf / -Inf / NaN in any excretion column abort cleanly without NaN leaks.
  for (bad_v in c(Inf, -Inf, NaN)) {
    testthat::expect_error(
      whep::check_excretion_faostat_floor(
        dplyr::mutate(w_ok, whep_excreted_n = bad_v),
        f_ok
      ),
      class = "whep_error_excretion_floor_input"
    )
    testthat::expect_error(
      whep::check_excretion_faostat_floor(
        w_ok,
        dplyr::mutate(f_ok, faostat_excreted_n = bad_v)
      ),
      class = "whep_error_excretion_floor_input"
    )
    testthat::expect_error(
      whep::check_excretion_faostat_floor(
        w_ok,
        dplyr::mutate(f_ok, faostat_pasture_n = bad_v)
      ),
      class = "whep_error_excretion_floor_input"
    )
    testthat::expect_error(
      whep::check_excretion_faostat_floor(
        w_ok,
        dplyr::mutate(f_ok, faostat_treated_n = bad_v)
      ),
      class = "whep_error_excretion_floor_input"
    )
    f_long_bad <- tibble::tibble(
      iso3 = c("DEU", "DEU"),
      species_group = c("cattle", "cattle"),
      element_code = c(72538L, 72380L),
      value = c(bad_v, 40)
    )
    testthat::expect_error(
      whep::check_excretion_faostat_floor(w_ok, f_long_bad),
      class = "whep_error_excretion_floor_input"
    )
  }

  # Character excretion columns abort with zero coercion warnings.
  testthat::expect_no_warning(
    testthat::expect_error(
      whep::check_excretion_faostat_floor(
        dplyr::mutate(w_ok, whep_excreted_n = "bad"),
        f_ok
      ),
      class = "whep_error_excretion_floor_input"
    )
  )
  testthat::expect_no_warning(
    testthat::expect_error(
      whep::check_excretion_faostat_floor(
        w_ok,
        dplyr::mutate(f_ok, faostat_excreted_n = "bad")
      ),
      class = "whep_error_excretion_floor_input"
    )
  )
  testthat::expect_no_warning(
    testthat::expect_error(
      whep::check_excretion_faostat_floor(
        w_ok,
        dplyr::mutate(f_ok, faostat_pasture_n = "bad")
      ),
      class = "whep_error_excretion_floor_input"
    )
  )
  testthat::expect_no_warning(
    testthat::expect_error(
      whep::check_excretion_faostat_floor(
        w_ok,
        dplyr::mutate(f_ok, faostat_treated_n = "bad")
      ),
      class = "whep_error_excretion_floor_input"
    )
  )
  f_long_char <- tibble::tibble(
    iso3 = "DEU",
    species_group = "cattle",
    element_code = 72538L,
    value = "bad"
  )
  testthat::expect_no_warning(
    testthat::expect_error(
      whep::check_excretion_faostat_floor(w_ok, f_long_char),
      class = "whep_error_excretion_floor_input"
    )
  )

  # Direct internal assembly guards finite operands against NaN leakage.
  asm_inf <- whep:::.i19_assemble_floor_tbl(
    whep_agg = tibble::tibble(
      iso3 = "DEU",
      species_group = "cattle",
      whep_excreted_n = 100
    ),
    fao_agg = tibble::tibble(
      iso3 = "DEU",
      species_group = "cattle",
      faostat_excreted_n = Inf,
      faostat_pasture_n = Inf,
      faostat_treated_n = 50
    ),
    key_cols = c("iso3", "species_group"),
    ratio_bounds = c(0.5, 2.0)
  )
  testthat::expect_false(is.nan(asm_inf$faostat_pasture_share))
  testthat::expect_false(is.nan(asm_inf$faostat_residual_n))
  testthat::expect_false(is.nan(asm_inf$whep_to_faostat_ratio))
  testthat::expect_true(is.na(asm_inf$faostat_pasture_share))
  testthat::expect_true(is.na(asm_inf$faostat_residual_n))
})
