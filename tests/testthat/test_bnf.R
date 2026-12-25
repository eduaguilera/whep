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

testthat::test_that("calculate_bnf with mixed climates matches per-row single-climate runs", {
  x <- tibble::tibble(
    row_id = 1:6,
    item_prod_code = c("176", "27", "236", "15", "641", "156"),
    crop_npp_n_t = c(10, 8, 12, 6, 15, 9),
    product_n_t = c(5, 4, 6, 0, 7, 3),
    weed_npp_n_t = c(4, 2, 3, 5, 1, 2),
    land_use = c(
      "Cropland",
      "cropland_irrigated_herbaceous",
      "Other",
      NA_character_,
      "cropland_rainfed_olive",
      "Cropland"
    ),
    legumes_seeded = c(0.1, NA_real_, 0.2, 0.05, 0, 0.15),
    seeded_cover_crop_share = c(0.25, 0.1, 0.3, 0.2, 0.15, 0),
    area_ha = c(40, 25, 60, 15, 80, 50),
    n_synth_kg_ha = c(50, 120, 0, 80, 30, 100),
    n_org_kg_ha = c(20, 10, 40, 0, 15, 25),
    temp_c = c(28, 14, NA_real_, 19, 31, 8),
    precip_mm = c(400, 300, 500, 300, 250, NA_real_),
    irrig_mm = c(100, 50, 0, 20, 150, 0),
    pet_mm = c(1200, 900, 1000, 1000, 0, 1100),
    som_pct = c(2.0, NA_real_, 3.5, 1.2, 4.0, 2.8),
    soil_ph = c(6.2, 7.5, 6.8, NA_real_, 5.8, 7.1),
    clay_pct = c(20, 35, NA_real_, 15, 45, 25),
    climate_type = c(
      "Tropical",
      "Mediterranean",
      "Temperate",
      "Boreal",
      NA_character_,
      "Tropical"
    )
  )
  sp <- list(t_opt = 23, t_sigma = 11, ai_threshold = 0.5)
  nsp <- list(nsbnf_default_kg_ha = 6, t_sigma = 13, ai_threshold = 0.4)
  soil <- list(ph_opt = 6.6, som_ref = 2.8)

  combined <- whep::calculate_bnf(
    x,
    symbiotic_params = sp,
    nonsymbiotic_params = nsp,
    soil_params = soil
  )
  by_row <- dplyr::bind_rows(lapply(seq_len(nrow(x)), function(i) {
    whep::calculate_bnf(
      x[i, ],
      symbiotic_params = sp,
      nonsymbiotic_params = nsp,
      soil_params = soil
    )
  }))

  testthat::expect_identical(combined$row_id, 1:6)
  testthat::expect_identical(names(combined), names(by_row))
  testthat::expect_equal(combined, by_row, tolerance = 1e-12)
  testthat::expect_false(isTRUE(all.equal(
    combined$f_water_symbiotic[[4L]],
    combined$f_water_nonsymbiotic[[4L]]
  )))
  testthat::expect_false(isTRUE(all.equal(
    combined$f_water_symbiotic[[1L]],
    combined$f_water_symbiotic[[2L]]
  )))
})

testthat::test_that("calculate_bnf respects distinct symbiotic and nonsymbiotic ai_threshold", {
  x <- tibble::tibble(
    item_prod_code = "176",
    crop_npp_n_t = 10,
    product_n_t = 5,
    weed_npp_n_t = 4,
    land_use = "Cropland",
    legumes_seeded = 0,
    seeded_cover_crop_share = 0,
    area_ha = 40,
    precip_mm = 300,
    pet_mm = 1000
  )
  out <- whep::calculate_bnf(
    x,
    symbiotic_params = list(ai_threshold = 0.6),
    nonsymbiotic_params = list(ai_threshold = 0.4)
  )
  testthat::expect_equal(
    out$f_water_symbiotic,
    0.35 + 0.65 * (0.3 / 0.6),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    out$f_water_nonsymbiotic,
    0.35 + 0.65 * (0.3 / 0.4),
    tolerance = 1e-12
  )
})

testthat::test_that("summarize_bnf handles NA keys, mixed categories, zero totals, and empty input", {
  x <- tibble::tibble(
    grp = c("b", "b", "a", "a", NA_character_, "c"),
    name_bnf = c("Beans", "Alfalfa", "Beans", "Beans", "Beans", "Rice"),
    crop_bnf_t = c(10, 20, 5, 5, 4, 0),
    weed_bnf_t = c(1, 2, 1, 1, 1, 0),
    nonsymbiotic_bnf_t = c(2, 3, 2, 2, 0, 0),
    bnf_t = c(13, 25, 8, 8, 5, 0),
    ndfa_adj = c(0.4, 0.7, 0.4, NA_real_, NA_real_, NA_real_),
    f_env_symbiotic = c(0.8, 0.9, 1.0, 0.6, 0.5, NA_real_),
    f_env_nonsymbiotic = c(0.7, 0.7, NA_real_, NA_real_, 0.9, NA_real_)
  )
  s <- whep::summarize_bnf(x, group_by = "grp")

  # Sorted ascending with NA group last, matching dplyr::group_by().
  testthat::expect_identical(s$grp, c("a", "b", "c", NA_character_))
  testthat::expect_identical(s$n, c(2L, 2L, 1L, 1L))
  # "a" has uniform "Grain"; "b" mixes "Grain" and "Fodder_pure" -> NA;
  # "c" ("Rice") is not in pure_legs -> NA; NA group has uniform "Grain".
  testthat::expect_identical(
    s$legume_category,
    c("Grain", NA_character_, NA_character_, "Grain")
  )
  testthat::expect_equal(s$total_bnf_t, c(16, 38, 0, 5))
  testthat::expect_equal(s$mean_ndfa_adj[1:2], c(0.4, 0.55))
  testthat::expect_true(all(is.na(s$mean_ndfa_adj[3:4])))
  testthat::expect_false(any(is.nan(s$mean_ndfa_adj)))
  # Zero total group reports NA percentages, never NaN.
  testthat::expect_true(is.na(s$pct_crop_bnf[[3L]]))
  testthat::expect_false(is.nan(s$pct_crop_bnf[[3L]]))

  # Ungrouped summary and zero-row schemas.
  s_all <- whep::summarize_bnf(x, group_by = NULL)
  testthat::expect_equal(nrow(s_all), 1L)
  testthat::expect_equal(s_all$n, 6L)
  testthat::expect_true(is.na(s_all$legume_category))
  testthat::expect_equal(s_all$total_bnf_t, sum(x$bnf_t))

  s_empty_grp <- suppressWarnings(whep::summarize_bnf(x[0, ], group_by = "grp"))
  testthat::expect_equal(nrow(s_empty_grp), 0L)
  testthat::expect_identical(names(s_empty_grp), names(s))

  s_empty_all <- suppressWarnings(whep::summarize_bnf(x[0, ], group_by = NULL))
  testthat::expect_equal(nrow(s_empty_all), 1L)
  testthat::expect_identical(s_empty_all$n, 0L)
  testthat::expect_equal(s_empty_all$total_bnf_t, 0)
  testthat::expect_true(is.na(s_empty_all$mean_ndfa_adj))
})

testthat::test_that("BNF functions carry restricted provenance across normal and 0-row inputs (#1615)", {
  mk_rest <- function(df, drop_col = TRUE) {
    out <- whep::whep_carry_access(
      dplyr::mutate(df, data_access = "restricted")
    )
    if (drop_col) {
      out <- dplyr::select(out, -"data_access")
    }
    out
  }
  expect_restricted_guard <- function(out) {
    testthat::expect_true(inherits(out, "whep_restricted_tbl"))
    testthat::expect_identical(whep::whep_data_access(out), "restricted")
    testthat::expect_error(
      whep::whep_assert_publishable(out),
      class = "whep_restricted_publish"
    )
    agg <- dplyr::summarise(out, n = dplyr::n())
    testthat::expect_identical(whep::whep_data_access(agg), "restricted")
    testthat::expect_error(
      whep::whep_assert_publishable(agg),
      class = "whep_restricted_publish"
    )
  }
  expect_unmarked_guard <- function(out) {
    testthat::expect_false(inherits(out, "whep_restricted_tbl"))
    testthat::expect_identical(whep::whep_data_access(out), "unknown")
    testthat::expect_no_error(whep::whep_assert_publishable(out))
  }

  base <- tibble::tibble(
    item_prod_code = c("176", "15"),
    crop_npp_n_t = c(10, 5),
    product_n_t = c(5, 2),
    weed_npp_n_t = c(4, 2),
    land_use = c("Cropland", "Cropland"),
    legumes_seeded = c(0, 0),
    seeded_cover_crop_share = c(0, 0),
    area_ha = c(40, 20)
  )
  rest <- mk_rest(base, drop_col = TRUE)
  rest_col <- mk_rest(base, drop_col = FALSE)
  rest_clim <- dplyr::mutate(rest, climate_type = c("Mediterranean", "Humid"))
  rest_empty <- rest[0L, ]

  # Component calculators: normal, with data_access col, 0-row, and open
  expect_restricted_guard(whep::calculate_crop_bnf(rest))
  expect_restricted_guard(whep::calculate_crop_bnf(rest_col))
  expect_restricted_guard(suppressWarnings(
    whep::calculate_crop_bnf(rest_empty)
  ))
  expect_unmarked_guard(whep::calculate_crop_bnf(base))

  expect_restricted_guard(whep::calculate_weed_bnf(rest))
  expect_restricted_guard(suppressWarnings(
    whep::calculate_weed_bnf(rest_empty)
  ))
  expect_unmarked_guard(whep::calculate_weed_bnf(base))

  expect_restricted_guard(whep::calculate_nonsymbiotic_bnf(rest))
  expect_restricted_guard(
    whep::calculate_nonsymbiotic_bnf(dplyr::select(rest, "area_ha"))
  )
  expect_restricted_guard(suppressWarnings(
    whep::calculate_nonsymbiotic_bnf(rest_empty)
  ))
  expect_unmarked_guard(whep::calculate_nonsymbiotic_bnf(base))

  # Combined calculator: default, climate_type split, 0-row, and open
  bnf_rest <- whep::calculate_bnf(rest)
  expect_restricted_guard(bnf_rest)
  expect_restricted_guard(whep::calculate_bnf(rest_clim))
  expect_restricted_guard(suppressWarnings(whep::calculate_bnf(rest_empty)))
  expect_unmarked_guard(whep::calculate_bnf(base))

  # summarize_bnf: grouped, ungrouped, 0-row grouped, 0-row ungrouped, open
  expect_restricted_guard(
    whep::summarize_bnf(bnf_rest, group_by = "item_prod_code")
  )
  expect_restricted_guard(whep::summarize_bnf(bnf_rest, group_by = NULL))
  expect_restricted_guard(suppressWarnings(
    whep::summarize_bnf(bnf_rest[0L, ], group_by = "item_prod_code")
  ))
  expect_restricted_guard(suppressWarnings(
    whep::summarize_bnf(bnf_rest[0L, ], group_by = NULL)
  ))
  expect_unmarked_guard(whep::summarize_bnf(whep::calculate_bnf(base)))
})
