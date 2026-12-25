# Coefficient-table integrity. These check STRUCTURE and PHYSICAL RANGES, not
# exact values, so they survive legitimate coefficient updates while catching
# corruption: NA in a key column, an out-of-range fraction, a duplicate key, or
# a dropped fallback / flag.

test_that("bio_coefs is item-keyed, unique, and physically bounded", {
  x <- whep::whep_coef_table("bio_coefs")
  testthat::expect_false(any(is.na(x$item_prod_code)))
  testthat::expect_equal(nrow(x), dplyr::n_distinct(x$item_prod_code))
  pdm <- x$product_dm_kgfm[!is.na(x$product_dm_kgfm)]
  testthat::expect_true(all(pdm > 0 & pdm <= 1))
  rdm <- x$residue_dm_kgfm[!is.na(x$residue_dm_kgfm)]
  testthat::expect_true(all(rdm >= 0 & rdm <= 1))
  rsr <- x$root_shoot_ratio[!is.na(x$root_shoot_ratio)]
  testthat::expect_true(all(rsr >= 0))
  for (col in c("product_c_kgdm", "residue_c_kgdm", "root_mass_c_kgdm")) {
    v <- x[[col]][!is.na(x[[col]])]
    testthat::expect_true(all(v >= 0 & v <= 1), info = col)
  }
  rhizo_c <- x$rhizodeposit_mass_c_kgdm[
    !is.na(x$rhizodeposit_mass_c_kgdm)
  ]
  testthat::expect_true(all(rhizo_c >= 0))
  root_c <- x |>
    dplyr::filter(!is.na(root_c_kgdm), !is.na(root_mass_c_kgdm))
  testthat::expect_true(
    all(root_c$root_c_kgdm >= root_c$root_mass_c_kgdm),
    info = "root_c_kgdm includes root tissue plus rhizodeposit carbon"
  )
})

test_that("BNF parameters are within physical bounds", {
  b <- whep::whep_coef_table("bnf")
  for (col in c("ndfa", "leguminous_share")) {
    v <- b[[col]][!is.na(b[[col]])]
    testthat::expect_true(all(v >= 0 & v <= 1), info = col)
  }
  nb <- b$nonsymbiotic_base_kg_ha[!is.na(b$nonsymbiotic_base_kg_ha)]
  testthat::expect_true(all(nb >= 0))
})

test_that("residue recovery and feed fractions are in [0, 1] with a fallback", {
  ff <- whep::whep_coef_table("residue_feed_fraction")
  testthat::expect_true(all(
    ff$feed_use_fraction >= 0 & ff$feed_use_fraction <= 1
  ))
  testthat::expect_true("Global" %in% ff$region_un_sub)
  rk <- whep::whep_coef_table("residue_recovery")
  rr <- rk$recovery_rates[!is.na(rk$recovery_rates)]
  testthat::expect_true(all(rr >= 0 & rr <= 1))
})

test_that("Spain-specific tables carry the to_be_revised flag", {
  for (tbl in c("weed_npp_scaling", "residue_shares")) {
    x <- whep::whep_coef_table(tbl)
    testthat::expect_true("to_be_revised" %in% names(x), info = tbl)
    testthat::expect_true(all(x$to_be_revised), info = tbl)
  }
  rs <- whep::whep_coef_table("residue_shares")
  for (col in c("use_share", "burn_share")) {
    v <- rs[[col]][!is.na(rs[[col]])]
    testthat::expect_true(all(v >= 0 & v <= 1), info = col)
  }
})

test_that("every coefficient table loads with its key column and rows", {
  keys <- c(
    bio_coefs = "item_prod_code",
    ipcc_residue_coefs = "ipcc_crop",
    ipcc_root_coefs = "ipcc_crop",
    ipcc_crop_mapping = "item_prod_code",
    npp_model_coefs = "model",
    bnf = "name_bnf",
    names_bnf = "item_prod_code",
    crop_residue_item_map = "item_prod_code",
    weed_coefs = "root_shoot_ratio_weed"
  )
  for (nm in names(keys)) {
    x <- whep::whep_coef_table(nm)
    testthat::expect_true(keys[[nm]] %in% names(x), info = nm)
    testthat::expect_gt(nrow(x), 0)
  }
})

test_that("crop -> residue item map uses straw / other-residue codes only", {
  m <- whep::whep_coef_table("crop_residue_item_map")
  testthat::expect_false(any(is.na(m$residue_item_cbs_code)))
  testthat::expect_true(all(m$residue_item_cbs_code %in% c(2105, 2106)))
})

test_that("fonio is a cereal, like the other minor cereals (issue #1521)", {
  bio <- whep::whep_coef_table("bio_coefs") |>
    dplyr::filter(item_prod_code %in% c("92", "94"))
  fonio <- bio |> dplyr::filter(item_prod_code == "94")
  quinoa <- bio |> dplyr::filter(item_prod_code == "92")
  testthat::expect_equal(fonio$name_biomass, "Cereals nes")
  testthat::expect_equal(fonio$product_dm_kgfm, quinoa$product_dm_kgfm)
  testthat::expect_gt(fonio$product_dm_kgfm, 0.8)

  ipcc <- whep::whep_coef_table("ipcc_crop_mapping") |>
    dplyr::filter(item_prod_code == "94")
  testthat::expect_equal(ipcc$ipcc_crop, "Other_cereals")
  testthat::expect_equal(ipcc$crop_group, "Wheat")

  full <- whep::items_prod_full |>
    dplyr::filter(item_prod_code == "94")
  quinoa_full <- whep::items_prod_full |>
    dplyr::filter(item_prod_code == "92")
  testthat::expect_equal(full$Name_biomass, "Cereals nes")
  testthat::expect_equal(full$Cat_Ymax, quinoa_full$Cat_Ymax)

  map <- whep::whep_coef_table("crop_residue_item_map") |>
    dplyr::filter(item_prod_code == "94")
  testthat::expect_equal(map$residue_item_cbs_code, 2105)
})

test_that("ipcc_2006_n_excretion_tier1 satisfies Eq. 10.30, vocabulary and NA truthfulness", {
  x <- whep::whep_coef_table("ipcc_2006_n_excretion_tier1")
  req_cols <- c(
    "edition",
    "region",
    "category",
    "nex_kg_n_head_yr",
    "nrate_kg_n_1000kg_day",
    "tam_kg",
    "ipcc_category",
    "nrate_region",
    "nrate_source",
    "tam_source"
  )
  testthat::expect_true(all(req_cols %in% names(x)))
  testthat::expect_true(all(x$edition == "ipcc_2006"))
  testthat::expect_equal(nrow(x), 15L * 9L)
  testthat::expect_equal(
    nrow(dplyr::distinct(x, edition, region, category)),
    nrow(x)
  )

  # Exact region and category vocabularies shared with ipcc_n_excretion_tier1.
  ref <- whep::ipcc_n_excretion_tier1
  testthat::expect_setequal(unique(x$region), unique(ref$region))
  testthat::expect_setequal(unique(x$category), unique(ref$category))

  # Table 10.19 has 8 region columns; Indian Subcontinent maps to Asia.
  testthat::expect_true(all(
    x$nrate_region[x$region == "Indian Subcontinent"] == "Asia"
  ))
  testthat::expect_true(all(
    x$nrate_region[x$region != "Indian Subcontinent"] ==
      x$region[x$region != "Indian Subcontinent"]
  ))

  # Every Table 10.19 Nrate is positive and finite.
  testthat::expect_true(is.numeric(x$nrate_kg_n_1000kg_day))
  testthat::expect_false(anyNA(x$nrate_kg_n_1000kg_day))
  testthat::expect_true(all(
    is.finite(x$nrate_kg_n_1000kg_day) & x$nrate_kg_n_1000kg_day > 0
  ))

  # TAM and Nex are numeric; non-NA cells satisfy Eq. 10.30 exactly.
  testthat::expect_true(is.numeric(x$tam_kg))
  testthat::expect_true(is.numeric(x$nex_kg_n_head_yr))
  testthat::expect_identical(is.na(x$tam_kg), is.na(x$nex_kg_n_head_yr))

  complete <- dplyr::filter(x, !is.na(tam_kg))
  testthat::expect_equal(nrow(complete), 103L)
  testthat::expect_true(all(is.finite(complete$tam_kg) & complete$tam_kg > 0))
  testthat::expect_equal(
    complete$nex_kg_n_head_yr,
    complete$nrate_kg_n_1000kg_day * complete$tam_kg / 1000 * 365,
    tolerance = 1e-12
  )

  # Truthful NAs: 3 Buffalo (NAm/Oce/Afr), 20 Developing Poultry (NR), 9 Chickens.
  missing <- dplyr::filter(x, is.na(tam_kg))
  testthat::expect_equal(nrow(missing), 32L)
  dev_regions <- c(
    "Latin America",
    "Africa",
    "Middle East",
    "Asia",
    "Indian Subcontinent"
  )
  is_expected_na <- (missing$category == "Buffalo" &
    missing$region %in% c("North America", "Oceania", "Africa")) |
    (missing$category %in%
      c("Poultry - Layers", "Poultry - Broilers", "Turkeys", "Ducks") &
      missing$region %in% dev_regions) |
    (missing$category == "Chickens")
  testthat::expect_true(all(is_expected_na))

  # Provenance columns cite IPCC (2006) Vol. 4 Ch. 10 on every row.
  testthat::expect_false(any(is.na(x$nrate_source) | x$nrate_source == ""))
  testthat::expect_false(any(is.na(x$tam_source) | x$tam_source == ""))
  testthat::expect_true(all(grepl(
    "IPCC \\(2006\\) Vol\\. 4 Ch\\. 10",
    x$nrate_source
  )))
  testthat::expect_true(all(grepl(
    "IPCC \\(2006\\) Vol\\. 4 Ch\\. 10",
    x$tam_source
  )))
})

test_that("typical_animal_mass covers every animals_codes item with valid provenance", {
  x <- whep::whep_coef_table("typical_animal_mass")
  ac <- tibble::as_tibble(whep::animals_codes)
  regions <- unique(whep::ipcc_n_excretion_tier1$region)
  testthat::expect_equal(nrow(x), nrow(ac) * length(regions))
  testthat::expect_equal(
    nrow(dplyr::distinct(x, item_code, item_cbs, region)),
    nrow(x)
  )
  testthat::expect_setequal(unique(x$item_cbs), unique(ac$item_cbs))
  testthat::expect_true(all(
    x$coverage_status %in% c("sourced", "borrowed", "unsourced")
  ))
  sourced <- dplyr::filter(x, coverage_status == "sourced")
  testthat::expect_true(all(is.finite(sourced$tam_kg) & sourced$tam_kg > 0))
  unsourced <- dplyr::filter(x, coverage_status == "unsourced")
  testthat::expect_true(all(is.na(unsourced$tam_kg)))
})
