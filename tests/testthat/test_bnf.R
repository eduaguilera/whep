test_that("calculate_crop_bnf leaves modifiers at 1 with no drivers", {
  x <- tibble::tibble(
    item_prod_code = "176",
    crop_npp_n_t = 10,
    product_n_t = 5
  )
  out <- whep::calculate_crop_bnf(x)
  nb <- whep::whep_coef_table("names_bnf")
  bnf <- whep::whep_coef_table("bnf")
  p <- bnf[bnf$name_bnf == nb$name_bnf[nb$item_prod_code == "176"], ]

  testthat::expect_equal(out$f_env_symbiotic, 1)
  testthat::expect_equal(out$ndfa_adj, p$ndfa)
  testthat::expect_equal(out$crop_bnf_t, 10 * p$ndfa * p$leguminous_share)
  testthat::expect_equal(
    out$crop_bnf_anglade_t,
    5 * p$leguminous_share * p$ndfa * p$below_ground_n_ratio / p$n_harvest_index
  )
  testthat::expect_equal(out$bnf_product_ratio_npp, out$crop_bnf_t / 5)
})

test_that("calculate_crop_bnf nitrogen inhibition lowers fixation", {
  x <- tibble::tibble(
    item_prod_code = "176",
    crop_npp_n_t = 10,
    product_n_t = 5,
    n_synth_kg_ha = 200
  )
  out <- whep::calculate_crop_bnf(x)
  testthat::expect_equal(out$f_nitrogen_symbiotic, exp(-0.0035 * 200))
  testthat::expect_lt(out$crop_bnf_t, 10 * 0.40)
})

test_that("calculate_crop_bnf errors on missing columns", {
  testthat::expect_error(
    whep::calculate_crop_bnf(tibble::tibble(item_prod_code = "176")),
    "missing required"
  )
})

test_that("calculate_weed_bnf weights spontaneous and seeded legumes", {
  x <- tibble::tibble(
    weed_npp_n_t = 10,
    land_use = "Cropland",
    legumes_seeded = 0,
    seeded_cover_crop_share = 0
  )
  out <- whep::calculate_weed_bnf(x)
  bnf <- whep::whep_coef_table("bnf")
  legs <- whep::whep_coef_table("legs_spontweeds")
  ref <- bnf$ndfa[bnf$name_bnf == "Weeds"]
  spont <- legs$legumes_spontaneous[legs$land_use == "Cropland"]
  testthat::expect_equal(out$weed_ndfa_ref, ref)
  testthat::expect_equal(out$weed_leg_share, spont)
  testthat::expect_equal(out$weed_bnf_t, 10 * ref * spont)
})

test_that("calculate_nonsymbiotic_bnf uses base rate and area, no drivers", {
  out <- whep::calculate_nonsymbiotic_bnf(tibble::tibble(area_ha = 40))
  testthat::expect_equal(out$f_env_nonsymbiotic, 1)
  testthat::expect_equal(out$nonsymbiotic_base_kg_ha, 5)
  testthat::expect_equal(out$nonsymbiotic_bnf_t, 5 * 40 / 1000)
})

test_that("calculate_nonsymbiotic_bnf nitrogen inhibition is stronger", {
  out <- whep::calculate_nonsymbiotic_bnf(
    tibble::tibble(area_ha = 40, n_synth_kg_ha = 100)
  )
  testthat::expect_equal(out$f_nitrogen_nonsymbiotic, exp(-0.005 * 100))
})

test_that("calculate_nonsymbiotic_bnf joins the crop-specific base rate", {
  nb <- whep::whep_coef_table("names_bnf")
  bnf <- whep::whep_coef_table("bnf")
  m <- merge(nb, bnf, by = "name_bnf")
  hit <- m[!is.na(m$nonsymbiotic_base_kg_ha) & m$nonsymbiotic_base_kg_ha > 5, ][
    1,
  ]
  out <- whep::calculate_nonsymbiotic_bnf(
    tibble::tibble(
      item_prod_code = as.character(hit$item_prod_code),
      area_ha = 40
    )
  )
  testthat::expect_equal(
    out$nonsymbiotic_base_kg_ha,
    hit$nonsymbiotic_base_kg_ha
  )
})

test_that("calculate_bnf sums the three components", {
  x <- tibble::tibble(
    item_prod_code = "176",
    crop_npp_n_t = 10,
    product_n_t = 5,
    weed_npp_n_t = 4,
    land_use = "Cropland",
    legumes_seeded = 0,
    seeded_cover_crop_share = 0,
    area_ha = 40
  )
  out <- whep::calculate_bnf(x)
  testthat::expect_equal(
    out$bnf_t,
    out$crop_bnf_t + out$weed_bnf_t + out$nonsymbiotic_bnf_t
  )
  testthat::expect_equal(out$fert_type, "BNF")
})

test_that("summarize_bnf totals the components and adds percentages", {
  x <- tibble::tibble(
    item_prod_code = "176",
    crop_npp_n_t = 10,
    product_n_t = 5,
    weed_npp_n_t = 4,
    land_use = "Cropland",
    legumes_seeded = 0,
    seeded_cover_crop_share = 0,
    area_ha = 40
  ) |>
    whep::calculate_bnf()
  s <- whep::summarize_bnf(x)
  testthat::expect_equal(s$total_bnf_t, x$bnf_t)
  testthat::expect_true(
    all(c("pct_crop_bnf", "pct_weed_bnf", "pct_nonsymbiotic_bnf") %in% names(s))
  )
})

test_that("summarize_bnf reports NA means for all-missing modifiers", {
  s <- whep::summarize_bnf(tibble::tibble(
    item_prod_code = "15",
    crop_bnf_t = 0,
    weed_bnf_t = 0,
    nonsymbiotic_bnf_t = 1,
    bnf_t = 1
  ))
  testthat::expect_true(is.na(s$mean_ndfa_adj))
  testthat::expect_false(is.nan(s$mean_ndfa_adj))
  testthat::expect_true(is.na(s$mean_f_env_symbiotic))
  testthat::expect_false(is.nan(s$mean_f_env_symbiotic))
  testthat::expect_true(is.na(s$mean_f_env_nonsymbiotic))
  testthat::expect_false(is.nan(s$mean_f_env_nonsymbiotic))
})

test_that("calculate_crop_bnf gives zero BNF for a non-legume crop", {
  out <- whep::calculate_crop_bnf(
    tibble::tibble(item_prod_code = "15", crop_npp_n_t = 10, product_n_t = 5)
  )
  testthat::expect_equal(out$crop_bnf_t, 0)
})

test_that("weed BNF treats land_use case-insensitively (#1571)", {
  x <- tibble::tibble(
    weed_npp_n_t = 10,
    land_use = c("Cropland", "cropland", "Other"),
    legumes_seeded = 0,
    seeded_cover_crop_share = 0
  )
  out <- whep::calculate_weed_bnf(x)
  expect_equal(out$legumes_spontaneous[1], out$legumes_spontaneous[2])
  expect_equal(out$weed_bnf_t[1], out$weed_bnf_t[2])
  expect_gt(out$weed_bnf_t[3], out$weed_bnf_t[2])
})


testthat::test_that("weed BNF recognizes crop groups and missing land use", {
  x <- tibble::tibble(
    weed_npp_n_t = 10,
    land_use = c(
      "cropland",
      "cropland_irrigated_herbaceous",
      "cropland_rainfed_olive",
      "Other",
      NA_character_
    ),
    legumes_seeded = 0.1,
    seeded_cover_crop_share = 0.2
  )
  out <- whep::calculate_weed_bnf(x)
  testthat::expect_equal(out$legumes_spontaneous[1:3], rep(0.05, 3))
  testthat::expect_equal(out$seeded_cover_crop_share[1:3], rep(0.2, 3))
  testthat::expect_equal(out$weed_bnf_t[1:3], rep(out$weed_bnf_t[1], 3))
  testthat::expect_equal(out$seeded_cover_crop_share[4:5], c(0, 0))
  testthat::expect_false(anyNA(out$weed_bnf_t))
})

testthat::test_that("calculate_bnf uses the defaults for a missing climate", {
  data <- tibble::tibble(
    item_prod_code = "176",
    crop_npp_n_t = 10,
    product_n_t = 5,
    weed_npp_n_t = 4,
    land_use = "Cropland",
    legumes_seeded = 0,
    seeded_cover_crop_share = 0,
    area_ha = 40,
    temp_c = 10
  )
  missing <- dplyr::mutate(data, climate_type = NA_character_)
  defaults <- whep::calculate_bnf(data)

  # As many missing rows as there are climates in the parameter table.
  three <- whep::calculate_bnf(missing[c(1, 1, 1), ])
  testthat::expect_equal(three$bnf_t, rep(defaults$bnf_t, 3))

  one <- whep::calculate_bnf(missing)
  testthat::expect_equal(one$bnf_t, defaults$bnf_t)
  # exp(-(10 - 22)^2 / (2 * 12^2)) with the default t_opt and t_sigma.
  testthat::expect_equal(one$f_temperature_symbiotic, exp(-0.5))
})

testthat::test_that("zero rows give zero rows with the BNF columns", {
  x <- tibble::tibble(
    item_prod_code = "176",
    crop_npp_n_t = 10,
    product_n_t = 5,
    weed_npp_n_t = 4,
    land_use = "Cropland",
    legumes_seeded = 0,
    seeded_cover_crop_share = 0,
    area_ha = 40
  )
  with_climate <- dplyr::mutate(x, climate_type = "Temperate")
  missing_climate <- dplyr::mutate(x, climate_type = NA_character_)

  for (input in list(x, with_climate, missing_climate)) {
    out <- suppressWarnings(whep::calculate_bnf(input[0, ]))
    testthat::expect_identical(out, whep::calculate_bnf(input)[0, ])
  }
  testthat::expect_warning(whep::calculate_weed_bnf(x[0, ]), "zero rows")
  testthat::expect_error(
    suppressWarnings(whep::calculate_crop_bnf(tibble::tibble())),
    "missing required column"
  )
})
