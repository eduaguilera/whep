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

# -- Offline invariants, edge cases, data.table parity, and mocks -------------

testthat::test_that("BNF calculators obey linearity, zero-baseline, and additivity invariants", {
  base <- tibble::tibble(
    item_prod_code = c("176", "236", "15", "999999"),
    crop_npp_n_t = c(10, 12, 8, 6),
    product_n_t = c(5, 6, 4, 3),
    weed_npp_n_t = c(4, 3, 2, 5),
    land_use = c("Cropland", "Other", "cropland_rainfed_olive", "Cropland"),
    legumes_seeded = c(0.25, 0.4, 0.1, 0),
    seeded_cover_crop_share = c(0.3, 0.5, 0.2, 0),
    area_ha = c(40, 25, 60, 15),
    n_synth_kg_ha = c(50, 0, 100, 20),
    n_org_kg_ha = c(10, 30, 0, 15),
    temp_c = c(22, 16, 28, 12),
    water_input_mm = c(400, 200, 600, 100),
    pet_mm = c(1000, 1000, 1000, 1000),
    som_pct = c(2.5, 1.5, 4.0, 2.0),
    soil_ph = c(6.8, 5.5, 7.6, 6.2),
    clay_pct = c(25, 15, 40, 20)
  )

  out <- whep::calculate_bnf(base)

  # Exact component additivity and non-negativity.
  testthat::expect_equal(
    out$bnf_t,
    out$crop_bnf_t + out$weed_bnf_t + out$nonsymbiotic_bnf_t,
    tolerance = 1e-12
  )
  testthat::expect_true(all(out$crop_bnf_t >= 0))
  testthat::expect_true(all(out$crop_bnf_anglade_t >= 0))
  testthat::expect_true(all(out$weed_bnf_t >= 0))
  testthat::expect_true(all(out$nonsymbiotic_bnf_t >= 0))
  testthat::expect_true(all(out$bnf_t >= 0))

  # Unknown crop yields 0 crop BNF and default 5 kg/ha non-symbiotic base rate.
  testthat::expect_true(is.na(out$ndfa_adj[[4L]]))
  testthat::expect_equal(out$crop_bnf_t[[4L]], 0)
  testthat::expect_equal(out$crop_bnf_anglade_t[[4L]], 0)
  testthat::expect_equal(out$nonsymbiotic_base_kg_ha[[4L]], 5)

  # Homogeneity of degree 1: scaling activity drivers by k > 0 scales all BNF
  # masses by k while leaving ratios and environmental modifiers invariant.
  k <- 3.25
  scaled <- dplyr::mutate(
    base,
    crop_npp_n_t = .data$crop_npp_n_t * k,
    product_n_t = .data$product_n_t * k,
    weed_npp_n_t = .data$weed_npp_n_t * k,
    area_ha = .data$area_ha * k
  )
  out_k <- whep::calculate_bnf(scaled)
  testthat::expect_equal(
    out_k$crop_bnf_t,
    k * out$crop_bnf_t,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    out_k$crop_bnf_anglade_t,
    k * out$crop_bnf_anglade_t,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    out_k$weed_bnf_t,
    k * out$weed_bnf_t,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    out_k$nonsymbiotic_bnf_t,
    k * out$nonsymbiotic_bnf_t,
    tolerance = 1e-12
  )
  testthat::expect_equal(out_k$bnf_t, k * out$bnf_t, tolerance = 1e-12)
  testthat::expect_equal(
    out_k$bnf_product_ratio_npp,
    out$bnf_product_ratio_npp,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    out_k$bnf_product_ratio_anglade,
    out$bnf_product_ratio_anglade,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    out_k$f_env_symbiotic,
    out$f_env_symbiotic,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    out_k$f_env_nonsymbiotic,
    out$f_env_nonsymbiotic,
    tolerance = 1e-12
  )

  # Zero activity baseline yields exact zero BNF and NA product ratios.
  zeroed <- dplyr::mutate(
    base,
    crop_npp_n_t = 0,
    product_n_t = 0,
    weed_npp_n_t = 0,
    area_ha = 0
  )
  out_z <- whep::calculate_bnf(zeroed)
  testthat::expect_true(all(out_z$crop_bnf_t == 0))
  testthat::expect_true(all(out_z$crop_bnf_anglade_t == 0))
  testthat::expect_true(all(out_z$weed_bnf_t == 0))
  testthat::expect_true(all(out_z$nonsymbiotic_bnf_t == 0))
  testthat::expect_true(all(out_z$bnf_t == 0))
  testthat::expect_true(all(is.na(out_z$bnf_product_ratio_npp)))
  testthat::expect_true(all(is.na(out_z$bnf_product_ratio_anglade)))
})

testthat::test_that("BNF environmental modifiers obey bounds, symmetry, caps, and monotonicity", {
  # Nitrogen inhibition: monotonic decrease, stronger for non-symbiotic than
  # symbiotic, and stronger per kg for synthetic than organic N.
  n_grid <- tibble::tibble(
    item_prod_code = "176",
    crop_npp_n_t = 10,
    product_n_t = 5,
    weed_npp_n_t = 4,
    land_use = "Cropland",
    legumes_seeded = 0,
    seeded_cover_crop_share = 0,
    area_ha = 40,
    n_synth_kg_ha = c(0, 50, 100, 200),
    n_org_kg_ha = c(0, 0, 0, 0)
  )
  out_n <- whep::calculate_bnf(n_grid)
  testthat::expect_true(all(diff(out_n$f_nitrogen_symbiotic) < 0))
  testthat::expect_true(all(diff(out_n$f_nitrogen_nonsymbiotic) < 0))
  testthat::expect_true(all(diff(out_n$crop_bnf_t) < 0))
  testthat::expect_true(all(diff(out_n$nonsymbiotic_bnf_t) < 0))
  testthat::expect_equal(out_n$f_nitrogen_symbiotic[[1L]], 1)
  testthat::expect_equal(out_n$f_nitrogen_nonsymbiotic[[1L]], 1)
  testthat::expect_true(all(
    out_n$f_nitrogen_nonsymbiotic[-1L] < out_n$f_nitrogen_symbiotic[-1L]
  ))

  # Synthetic vs organic at equal 100 kg/ha: synthetic inhibits more strongly.
  n_cmp <- tibble::tibble(
    item_prod_code = "176",
    crop_npp_n_t = 10,
    product_n_t = 5,
    area_ha = 40,
    n_synth_kg_ha = c(100, 0),
    n_org_kg_ha = c(0, 100)
  )
  c_cmp <- whep::calculate_crop_bnf(n_cmp)
  ns_cmp <- whep::calculate_nonsymbiotic_bnf(n_cmp)
  testthat::expect_lt(
    c_cmp$f_nitrogen_symbiotic[[1L]],
    c_cmp$f_nitrogen_symbiotic[[2L]]
  )
  testthat::expect_lt(
    ns_cmp$f_nitrogen_nonsymbiotic[[1L]],
    ns_cmp$f_nitrogen_nonsymbiotic[[2L]]
  )

  # Temperature: peak 1 at t_opt (22), steeper drop above t_opt (sigma * 0.5).
  t_tbl <- tibble::tibble(
    item_prod_code = "176",
    crop_npp_n_t = 10,
    product_n_t = 5,
    temp_c = c(12, 22, 32)
  )
  out_t <- whep::calculate_crop_bnf(t_tbl)
  testthat::expect_equal(out_t$f_temperature_symbiotic[[2L]], 1)
  testthat::expect_lt(
    out_t$f_temperature_symbiotic[[3L]],
    out_t$f_temperature_symbiotic[[1L]]
  )
  testthat::expect_true(all(
    out_t$f_temperature_symbiotic > 0 & out_t$f_temperature_symbiotic <= 1
  ))

  # Water: floor 0.35 at 0, monotone to cap 1 at ai_threshold = 0.45, and
  # pet_mm <= 0 leaves f_water at 1.
  w_tbl <- tibble::tibble(
    item_prod_code = "176",
    crop_npp_n_t = 10,
    product_n_t = 5,
    water_input_mm = c(0, 225, 450, 900, 100, 100),
    pet_mm = c(1000, 1000, 1000, 1000, 0, -50)
  )
  out_w <- whep::calculate_crop_bnf(w_tbl)
  testthat::expect_equal(out_w$f_water_symbiotic[[1L]], 0.35)
  testthat::expect_equal(
    out_w$f_water_symbiotic[[2L]],
    0.675,
    tolerance = 1e-12
  )
  testthat::expect_equal(out_w$f_water_symbiotic[[3L]], 1)
  testthat::expect_equal(out_w$f_water_symbiotic[[4L]], 1)
  testthat::expect_equal(out_w$f_water_symbiotic[[5L]], 1)
  testthat::expect_equal(out_w$f_water_symbiotic[[6L]], 1)

  # Soil modifiers: SOM and clay = 0 at 0, 1 at ref, > 1 above ref; pH peak 1
  # at ph_opt and symmetric around ph_opt.
  s_tbl <- tibble::tibble(
    area_ha = 40,
    som_pct = c(0, 2.5, 6.0),
    soil_ph = c(5.8, 6.8, 7.8),
    clay_pct = c(0, 25, 50)
  )
  out_s <- whep::calculate_nonsymbiotic_bnf(s_tbl)
  testthat::expect_equal(out_s$f_som_nonsymbiotic[[1L]], 0)
  testthat::expect_equal(out_s$f_som_nonsymbiotic[[2L]], 1)
  testthat::expect_gt(out_s$f_som_nonsymbiotic[[3L]], 1)
  testthat::expect_equal(out_s$f_clay_nonsymbiotic[[1L]], 0)
  testthat::expect_equal(out_s$f_clay_nonsymbiotic[[2L]], 1)
  testthat::expect_gt(out_s$f_clay_nonsymbiotic[[3L]], 1)
  testthat::expect_equal(out_s$f_ph_nonsymbiotic[[2L]], 1)
  testthat::expect_equal(
    out_s$f_ph_nonsymbiotic[[1L]],
    out_s$f_ph_nonsymbiotic[[3L]],
    tolerance = 1e-12
  )
  testthat::expect_equal(out_s$nonsymbiotic_bnf_t[[1L]], 0)

  # Weed legume share is a convex combination on Cropland, ignores cover crop
  # on Other, and weed_ndfa is capped at weed_ndfa_ref.
  wd_tbl <- tibble::tibble(
    weed_npp_n_t = 10,
    land_use = c("Cropland", "Cropland", "Cropland", "Other"),
    legumes_spontaneous = c(0.10, 0.10, 0.10, 0.20),
    legumes_seeded = c(0.60, 0.60, 0.60, 0.80),
    seeded_cover_crop_share = c(0, 0.4, 1, 0.5)
  )
  out_wd <- whep::calculate_weed_bnf(wd_tbl)
  testthat::expect_equal(
    out_wd$weed_leg_share,
    c(0.10, 0.30, 0.60, 0.20),
    tolerance = 1e-12
  )
  testthat::expect_true(all(out_wd$weed_ndfa <= out_wd$weed_ndfa_ref))
})

testthat::test_that("BNF calculators are idempotent, row-order invariant, and match data.table", {
  x <- tibble::tibble(
    region = c("ESP", "ESP", "FRA", "FRA"),
    item_prod_code = c(176L, 236L, 15L, 176L),
    crop_npp_n_t = c(10, 12, 8, 6),
    product_n_t = c(5, 6, 4, 3),
    weed_npp_n_t = c(4, 2, 3, 1),
    land_use = c("Cropland", "Other", "Cropland", "Cropland"),
    legumes_seeded = c(0.1, 0.2, 0, 0.3),
    seeded_cover_crop_share = c(0.2, 0.1, 0, 0.5),
    area_ha = c(40, 20, 50, 30),
    temp_c = c(20, 15, 25, 18),
    precip_mm = c(300, 450, 250, 600),
    pet_mm = c(1000, 900, 1100, 1000),
    climate_type = c(
      "Mediterranean",
      "Temperate",
      "UnlistedClim",
      NA_character_
    )
  )

  # Integer item_prod_code matches character item_prod_code bit-for-bit.
  out_int <- whep::calculate_bnf(x)
  out_chr <- whep::calculate_bnf(dplyr::mutate(
    x,
    item_prod_code = as.character(item_prod_code)
  ))
  testthat::expect_identical(out_int, out_chr)

  # Unlisted climate_type gives exact same result as NA_character_.
  r_unlisted <- whep::calculate_bnf(x[3L, ])
  r_na_clim <- whep::calculate_bnf(dplyr::mutate(
    x[3L, ],
    climate_type = NA_character_
  ))
  testthat::expect_equal(r_unlisted$bnf_t, r_na_clim$bnf_t, tolerance = 1e-12)

  # Idempotency across all four calculation functions.
  testthat::expect_identical(whep::calculate_bnf(out_int), out_int)
  c1 <- whep::calculate_crop_bnf(x)
  testthat::expect_identical(whep::calculate_crop_bnf(c1), c1)
  w1 <- whep::calculate_weed_bnf(x)
  testthat::expect_identical(whep::calculate_weed_bnf(w1), w1)
  ns1 <- whep::calculate_nonsymbiotic_bnf(x)
  testthat::expect_identical(whep::calculate_nonsymbiotic_bnf(ns1), ns1)

  # Row-order invariance.
  perm <- c(4L, 2L, 1L, 3L)
  out_perm <- whep::calculate_bnf(x[perm, ])
  testthat::expect_equal(out_perm, out_int[perm, ], tolerance = 1e-12)

  # data.table parity for all five exported functions with zero selfref leaks
  # and zero in-place mutation.
  dt_in <- data.table::as.data.table(x)
  dt_snap <- data.table::copy(dt_in)
  dt_crop <- whep::calculate_crop_bnf(dt_in)
  dt_weed <- whep::calculate_weed_bnf(dt_in)
  dt_ns <- whep::calculate_nonsymbiotic_bnf(dt_in)
  dt_all <- whep::calculate_bnf(dt_in)
  dt_sum <- whep::summarize_bnf(
    data.table::as.data.table(dt_all),
    group_by = c("region", "item_prod_code")
  )
  tb_sum <- whep::summarize_bnf(
    out_int,
    group_by = c("region", "item_prod_code")
  )

  testthat::expect_identical(dt_in, dt_snap)
  testthat::expect_identical(dt_crop, c1)
  testthat::expect_identical(dt_weed, w1)
  testthat::expect_identical(dt_ns, ns1)
  testthat::expect_identical(dt_all, out_int)
  testthat::expect_identical(dt_sum, tb_sum)
  for (obj in list(dt_crop, dt_weed, dt_ns, dt_all, dt_sum)) {
    testthat::expect_s3_class(obj, "tbl_df")
    testthat::expect_null(attr(obj, ".internal.selfref"))
  }

  # summarize_bnf conservation invariants: component sums and 100% shares.
  testthat::expect_identical(sum(tb_sum$n), nrow(out_int))
  testthat::expect_equal(
    sum(tb_sum$total_bnf_t),
    sum(out_int$bnf_t),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    tb_sum$total_bnf_t,
    tb_sum$total_crop_bnf_t +
      tb_sum$total_weed_bnf_t +
      tb_sum$total_nonsymbiotic_bnf_t,
    tolerance = 1e-12
  )
  pos_g <- tb_sum$total_bnf_t > 0
  testthat::expect_equal(
    tb_sum$pct_crop_bnf[pos_g] +
      tb_sum$pct_weed_bnf[pos_g] +
      tb_sum$pct_nonsymbiotic_bnf[pos_g],
    rep(100, sum(pos_g)),
    tolerance = 1e-12
  )
})

testthat::test_that("BNF handles Inf/NA drivers, overrides, validation errors, and mocked tables", {
  # Inf drivers (N, temp, water) stay bounded and finite; NA activity propagates.
  edge_df <- tibble::tibble(
    item_prod_code = c("176", "176", "176", "176"),
    crop_npp_n_t = c(10, 10, NA_real_, 10),
    product_n_t = c(5, 5, 5, NA_real_),
    weed_npp_n_t = c(4, 4, 4, 4),
    land_use = "Cropland",
    legumes_seeded = 0,
    seeded_cover_crop_share = 0,
    area_ha = c(40, 40, NA_real_, 0),
    n_synth_kg_ha = c(Inf, 0, 0, 0),
    temp_c = c(22, Inf, 22, -Inf),
    water_input_mm = c(Inf, 500, 500, 500),
    pet_mm = c(1000, 1000, 1000, 1000)
  )
  out_e <- whep::calculate_bnf(edge_df)
  testthat::expect_equal(out_e$f_nitrogen_symbiotic[[1L]], 0)
  testthat::expect_equal(out_e$f_water_symbiotic[[1L]], 1)
  testthat::expect_equal(out_e$bnf_t[[1L]], 0)
  testthat::expect_equal(out_e$f_temperature_symbiotic[[2L]], 0)
  testthat::expect_equal(out_e$bnf_t[[2L]], 0)
  testthat::expect_true(is.na(out_e$crop_bnf_t[[3L]]))
  testthat::expect_true(is.na(out_e$nonsymbiotic_bnf_t[[3L]]))
  testthat::expect_true(is.na(out_e$bnf_product_ratio_npp[[4L]]))
  testthat::expect_equal(out_e$nonsymbiotic_bnf_t[[4L]], 0)

  # Pre-supplied water_input_mm takes precedence over precip_mm + irrig_mm;
  # pre-supplied nonsymbiotic_base_kg_ha overrides crop lookup (NA falls back).
  ov <- tibble::tibble(
    item_prod_code = c("176", "176"),
    area_ha = c(100, 100),
    nonsymbiotic_base_kg_ha = c(12, NA_real_),
    water_input_mm = c(450, 450),
    precip_mm = c(0, 0),
    irrig_mm = c(0, 0),
    pet_mm = c(1000, 1000)
  )
  out_ov <- whep::calculate_nonsymbiotic_bnf(
    ov,
    nonsymbiotic_params = list(nsbnf_default_kg_ha = 7)
  )
  testthat::expect_equal(out_ov$f_water_nonsymbiotic, c(1, 1))
  testthat::expect_equal(out_ov$nonsymbiotic_base_kg_ha, c(12, 7))
  testthat::expect_equal(out_ov$nonsymbiotic_bnf_t, c(1.2, 0.7))

  # summarize_bnf respects pre-supplied legume_category and falls back when
  # group_by names an absent column.
  sum_in <- tibble::tibble(
    item_prod_code = c("176", "176"),
    legume_category = c("CustomCat", "CustomCat"),
    crop_bnf_t = c(2, 3),
    weed_bnf_t = c(1, 1),
    nonsymbiotic_bnf_t = c(1, 2),
    bnf_t = c(4, 6)
  )
  s_cat <- whep::summarize_bnf(sum_in, group_by = "item_prod_code")
  testthat::expect_identical(s_cat$legume_category, "CustomCat")
  s_miss <- whep::summarize_bnf(sum_in, group_by = "absent_col")
  testthat::expect_identical(nrow(s_miss), 1L)
  testthat::expect_equal(s_miss$total_bnf_t, 10)

  # Validation aborts on non-data.frame and missing required columns.
  testthat::expect_error(whep::calculate_crop_bnf(list(a = 1)), "data frame")
  testthat::expect_error(whep::calculate_weed_bnf(NULL), "data frame")
  testthat::expect_error(whep::calculate_nonsymbiotic_bnf(1:3), "data frame")
  testthat::expect_error(whep::summarize_bnf("bad"), "data frame")
  testthat::expect_error(
    whep::calculate_weed_bnf(tibble::tibble(weed_npp_n_t = 1)),
    "missing required"
  )
  testthat::expect_error(
    whep::calculate_nonsymbiotic_bnf(tibble::tibble(x = 1)),
    "missing required"
  )
  testthat::expect_error(
    whep::summarize_bnf(tibble::tibble(crop_bnf_t = 1)),
    "missing required"
  )
  testthat::expect_error(
    whep::calculate_bnf(tibble::tibble(item_prod_code = "176")),
    "missing required"
  )

  # Mocked whep_coef_table() verifies analytical formulas offline without CSVs.
  mock_env <- new.env(parent = emptyenv())
  mock_env$tables <- character(0)
  mock_tables <- list(
    names_bnf = tibble::tibble(item_prod_code = "500", name_bnf = "TestBean"),
    bnf = tibble::tribble(
      ~name_bnf,  ~ndfa, ~n_harvest_index, ~below_ground_n_ratio,
      ~nonsymbiotic_base_kg_ha, ~leguminous_share,
      "TestBean", 0.6,   0.5,              1.5,
      10,                       0.8,
      "Weeds",    0.5,   NA_real_,         NA_real_,
      NA_real_,                 NA_real_
    ),
    legs_spontweeds = tibble::tibble(
      land_use = c("Cropland", "Other"),
      legumes_spontaneous = c(0.1, 0.2)
    ),
    bnf_climate_params = tibble::tibble(
      climate_type = "MockClim",
      t_sigma_symb = 10,
      t_sigma_ns = 20,
      ai_threshold = 0.5,
      ph_opt = 7.0,
      ph_sigma = 2.0,
      som_ref = 3.0
    ),
    pure_legs = tibble::tibble(
      name_bnf = "TestBean",
      legume_category = "MockGrain"
    )
  )
  testthat::local_mocked_bindings(
    whep_coef_table = function(name) {
      mock_env$tables <- c(mock_env$tables, name)
      mock_tables[[name]]
    },
    .package = "whep"
  )

  mock_in <- tibble::tibble(
    item_prod_code = "500",
    crop_npp_n_t = 10,
    product_n_t = 5,
    weed_npp_n_t = 20,
    land_use = "Cropland",
    legumes_seeded = 0,
    seeded_cover_crop_share = 0,
    area_ha = 100,
    climate_type = "MockClim"
  )
  mock_out <- whep::calculate_bnf(mock_in)
  mock_sum <- whep::summarize_bnf(mock_out)

  # Exact closed-form checks: no environmental stress -> all modifiers = 1.
  testthat::expect_equal(mock_out$crop_bnf_t, 10 * 0.6 * 0.8, tolerance = 1e-12)
  testthat::expect_equal(
    mock_out$crop_bnf_anglade_t,
    5 * 0.8 * 0.6 * 1.5 / 0.5,
    tolerance = 1e-12
  )
  testthat::expect_equal(mock_out$weed_bnf_t, 20 * 0.5 * 0.1, tolerance = 1e-12)
  testthat::expect_equal(
    mock_out$nonsymbiotic_bnf_t,
    10 * 100 / 1000,
    tolerance = 1e-12
  )
  testthat::expect_equal(mock_out$bnf_t, 4.8 + 1.0 + 1.0, tolerance = 1e-12)
  testthat::expect_identical(mock_sum$legume_category, "MockGrain")
  testthat::expect_true(all(
    c(
      "names_bnf",
      "bnf",
      "legs_spontweeds",
      "bnf_climate_params",
      "pure_legs"
    ) %in%
      mock_env$tables
  ))
})

testthat::test_that("calculate_bnf validates data.frame input cleanly (#2162)", {
  for (bad_x in list(
    NULL,
    list(a = 1),
    list(climate_type = "Tropical"),
    1:3,
    "x"
  )) {
    testthat::expect_error(
      whep::calculate_bnf(bad_x),
      "data frame"
    )
  }
})

testthat::test_that("BNF joins missing param columns when a subset is pre-supplied (#2162)", {
  ref <- whep::calculate_crop_bnf(tibble::tibble(
    item_prod_code = "176",
    crop_npp_n_t = 10,
    product_n_t = 5
  ))

  out_ndfa <- whep::calculate_crop_bnf(tibble::tibble(
    item_prod_code = "176",
    crop_npp_n_t = 10,
    product_n_t = 5,
    ndfa = 0.5
  ))
  testthat::expect_false(any(grepl("\\.(x|y)$", names(out_ndfa))))
  testthat::expect_equal(out_ndfa$ndfa, 0.5)
  testthat::expect_equal(
    out_ndfa$crop_bnf_t,
    10 * 0.5 * ref$leguminous_share,
    tolerance = 1e-12
  )

  out_pair <- whep::calculate_crop_bnf(tibble::tibble(
    item_prod_code = "176",
    crop_npp_n_t = 10,
    product_n_t = 5,
    ndfa = 0.5,
    nonsymbiotic_base_kg_ha = 5
  ))
  testthat::expect_false(any(grepl("\\.(x|y)$", names(out_pair))))
  testthat::expect_equal(out_pair$leguminous_share, ref$leguminous_share)
  testthat::expect_equal(
    out_pair$crop_bnf_t,
    10 * 0.5 * ref$leguminous_share,
    tolerance = 1e-12
  )

  out_nm <- whep::calculate_crop_bnf(tibble::tibble(
    item_prod_code = "176",
    crop_npp_n_t = 10,
    product_n_t = 5,
    name_bnf = "CustomBean"
  ))
  testthat::expect_false(any(grepl("\\.(x|y)$", names(out_nm))))
  testthat::expect_identical(out_nm$name_bnf, "CustomBean")
  testthat::expect_equal(out_nm$crop_bnf_t, ref$crop_bnf_t, tolerance = 1e-12)

  ref_ns <- whep::calculate_nonsymbiotic_bnf(tibble::tibble(
    item_prod_code = "27",
    area_ha = 40
  ))
  out_ns_nm <- whep::calculate_nonsymbiotic_bnf(tibble::tibble(
    item_prod_code = "27",
    area_ha = 40,
    name_bnf = "CustomRice"
  ))
  testthat::expect_false(any(grepl("\\.(x|y)$", names(out_ns_nm))))
  testthat::expect_identical(out_ns_nm$name_bnf, "CustomRice")
  testthat::expect_equal(
    out_ns_nm$nonsymbiotic_base_kg_ha,
    ref_ns$nonsymbiotic_base_kg_ha
  )
})
