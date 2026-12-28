.npp_coef_ref <- function(coefs, model, param, component = NULL) {
  m <- coefs$model == model & coefs$parameter == param
  if (!is.null(component)) {
    m <- m & coefs$component == component
  }
  coefs$value[m]
}

test_that("calculate_potential_npp miami matches the afsetools formula", {
  x <- tibble::tibble(temp_c = 15, water_input_mm = 600, aet_mm = 450)
  out <- whep::calculate_potential_npp(x, method = "miami")

  testthat::expect_true(
    all(c("npp_potential_dm_t_ha", "method_npp_potential") %in% names(out))
  )
  testthat::expect_equal(out$method_npp_potential, "miami")

  coefs <- whep::whep_coef_table("npp_model_coefs")
  t_max <- .npp_coef_ref(coefs, "Miami", "Max_gCm2yr", "F_MAT")
  t_mid <- .npp_coef_ref(coefs, "Miami", "Midpoint", "F_MAT")
  t_rate <- .npp_coef_ref(coefs, "Miami", "Rate", "F_MAT")
  p_max <- .npp_coef_ref(coefs, "Miami", "Max_gCm2yr", "F_MAP")
  p_rate <- .npp_coef_ref(coefs, "Miami", "Rate", "F_MAP")
  expected <- pmin(
    (t_max / (1 + exp(t_mid - t_rate * 15))) / 100,
    (p_max * (1 - exp(-p_rate * 600))) / 100
  )
  testthat::expect_equal(out$npp_potential_dm_t_ha, expected)
})

test_that("calculate_potential_npp nceas uses non-tree ANPP", {
  x <- tibble::tibble(temp_c = 15, water_input_mm = 600, aet_mm = 450)
  out <- whep::calculate_potential_npp(x, method = "nceas")

  coefs <- whep::whep_coef_table("npp_model_coefs")
  carbon_fraction <- whep::whep_coef_table("weed_coefs")$residue_c_kgdm_weed
  a_max <- .npp_coef_ref(coefs, "NCEAS_nontree_ANPP", "Max_gCm2yr")
  a_rate <- .npp_coef_ref(coefs, "NCEAS_nontree_ANPP", "Rate")
  expected <- a_max * (1 - exp(-a_rate * 600)) / (100 * carbon_fraction)

  testthat::expect_equal(out$npp_potential_dm_t_ha, expected)
  testthat::expect_gt(out$npp_potential_dm_t_ha, 0)
})

test_that("lpjml potential-NPP uses gross above-ground grass NPP", {
  cells <- whep::read_lpjml_grass_productivity(example = TRUE)
  x <- dplyr::select(cells, lon, lat, year)
  out <- whep::calculate_potential_npp(
    x,
    method = "lpjml",
    lpjml = list(example = TRUE)
  )
  sh <- whep::grass_access_shares()
  joined <- dplyr::left_join(out, cells, by = c("lon", "lat", "year"))
  testthat::expect_equal(
    joined$npp_potential_dm_t_ha,
    joined$grass_npp * sh$aboveground * sh$grazable * 0.01 / sh$w_c_dm
  )
  testthat::expect_equal(unique(out$method_npp_potential), "lpjml")
})

test_that("lpjml potential-NPP errors without grid coordinates", {
  testthat::expect_error(
    whep::calculate_potential_npp(
      tibble::tibble(year = 2000),
      method = "lpjml"
    ),
    "lon"
  )
})

test_that("calculate_crop_residues ipcc matches the IPCC linear model", {
  x <- tibble::tibble(item_prod_code = "15", production_t = 100, area_ha = 40)
  out <- whep::calculate_crop_residues(x, method = "ipcc")

  bc <- whep::whep_coef_table("bio_coefs")
  rc <- whep::whep_coef_table("ipcc_residue_coefs")
  mp <- whep::whep_coef_table("ipcc_crop_mapping")
  pd <- bc$product_dm_kgfm[bc$item_prod_code == "15"]
  ic <- mp$ipcc_crop[mp$item_prod_code == "15"]
  sl <- rc$slope_ag[rc$ipcc_crop == ic]
  it <- rc$intercept_ag_dm_t_ha[rc$ipcc_crop == ic]
  expected <- pmax(sl * (100 * pd / 40) + it, 0) * 40

  testthat::expect_equal(out$residue_dm_t, expected)
  testthat::expect_equal(out$method_residue, "ipcc")
  testthat::expect_equal(out$product_dm_t, 100 * pd)
})

test_that("calculate_crop_residues ratio uses the bio_coefs ratio", {
  x <- tibble::tibble(item_prod_code = "15", production_t = 100, area_ha = 40)
  out <- whep::calculate_crop_residues(x, method = "ratio")
  bc <- whep::whep_coef_table("bio_coefs")
  rr <- bc$residue_kg_product_fm_kg[bc$item_prod_code == "15"]
  rd <- bc$residue_dm_kgfm[bc$item_prod_code == "15"]
  testthat::expect_equal(out$residue_dm_t, 100 * rr * rd)
})

test_that("calculate_crop_residues ensemble blends ipcc and ratio", {
  x <- tibble::tibble(item_prod_code = "15", production_t = 100, area_ha = 40)
  ens <- whep::calculate_crop_residues(x, method = "ensemble")$residue_dm_t
  ipcc <- whep::calculate_crop_residues(x, method = "ipcc")$residue_dm_t
  ratio <- whep::calculate_crop_residues(x, method = "ratio")$residue_dm_t
  testthat::expect_equal(ens, 0.5 * ipcc + 0.5 * ratio)
})

test_that("calculate_crop_residues errors on missing columns", {
  testthat::expect_error(
    whep::calculate_crop_residues(tibble::tibble(item_prod_code = "15")),
    "missing required"
  )
})

test_that("calculate_crop_roots root_shoot uses the IPCC RS ratio", {
  x <- tibble::tibble(
    item_prod_code = "15",
    product_dm_t = 87.9,
    residue_dm_t = 135.75,
    area_ha = 40
  )
  out <- whep::calculate_crop_roots(x, method = "root_shoot")
  rk <- whep::whep_coef_table("ipcc_root_coefs")
  mp <- whep::whep_coef_table("ipcc_crop_mapping")
  rs <- rk$rs_default[rk$ipcc_crop == mp$ipcc_crop[mp$item_prod_code == "15"]]
  testthat::expect_equal(out$root_dm_t, (87.9 + 135.75) * rs)
  testthat::expect_equal(out$method_root, "root_shoot")
})

test_that("calculate_crop_roots reference uses BG ref per hectare", {
  x <- tibble::tibble(
    item_prod_code = "15",
    product_dm_t = 87.9,
    residue_dm_t = 135.75,
    area_ha = 40
  )
  out <- whep::calculate_crop_roots(x, method = "reference")
  rk <- whep::whep_coef_table("ipcc_root_coefs")
  mp <- whep::whep_coef_table("ipcc_crop_mapping")
  bg <- rk$bg_ref_dm_t_ha[
    rk$ipcc_crop == mp$ipcc_crop[mp$item_prod_code == "15"]
  ]
  testthat::expect_equal(out$root_dm_t, bg * 40)
})

test_that("calculate_crop_roots ensemble blends RS and reference", {
  x <- tibble::tibble(
    item_prod_code = "15",
    product_dm_t = 87.9,
    residue_dm_t = 135.75,
    area_ha = 40
  )
  ens <- whep::calculate_crop_roots(x, method = "ensemble")$root_dm_t
  rs <- whep::calculate_crop_roots(x, method = "root_shoot")$root_dm_t
  ref <- whep::calculate_crop_roots(x, method = "reference")$root_dm_t
  testthat::expect_equal(ens, 0.5 * rs + 0.5 * ref)
})

test_that("calculate_crop_npp sums product, residue and root", {
  x <- tibble::tibble(item_prod_code = "15", production_t = 100, area_ha = 40)
  out <- whep::calculate_crop_npp(x)
  testthat::expect_true(
    all(
      c(
        "product_dm_t",
        "residue_dm_t",
        "root_dm_t",
        "crop_npp_dm_t",
        "method_residue",
        "method_root"
      ) %in%
        names(out)
    )
  )
  testthat::expect_equal(
    out$crop_npp_dm_t,
    out$product_dm_t + out$residue_dm_t + out$root_dm_t
  )
})

test_that("calculate_npp_carbon_nitrogen partitions N and C", {
  base <- tibble::tibble(
    item_prod_code = "15",
    production_t = 100,
    area_ha = 40
  ) |>
    whep::calculate_crop_npp()
  out <- whep::calculate_npp_carbon_nitrogen(base)
  bc <- whep::whep_coef_table("bio_coefs")
  r <- bc[bc$item_prod_code == "15", ]
  testthat::expect_equal(out$product_n_t, out$product_dm_t * r$product_n_kgdm)
  testthat::expect_equal(
    out$root_n_t,
    out$root_dm_t * r$root_n_kgdm * (1 + r$rhizodeposit_n_kgn_krootn)
  )
  testthat::expect_equal(
    out$crop_npp_n_t,
    out$product_n_t + out$residue_n_t + out$root_n_t
  )
  testthat::expect_equal(out$total_npp_dm_t, out$crop_npp_dm_t)
  testthat::expect_false("residue_soil_n_t" %in% names(out))
})

test_that("calculate_npp_carbon_nitrogen adds soil residue when destiny present", {
  base <- tibble::tibble(
    item_prod_code = "15",
    production_t = 100,
    area_ha = 40,
    residue_soil_dm_t = 50
  ) |>
    whep::calculate_crop_npp()
  out <- whep::calculate_npp_carbon_nitrogen(base)
  bc <- whep::whep_coef_table("bio_coefs")
  rn <- bc$residue_n_kgdm[bc$item_prod_code == "15"]
  testthat::expect_equal(out$residue_soil_n_t, 50 * rn)
})

test_that("calculate_crop_npp_components scales weeds and flags provisional", {
  base <- tibble::tibble(
    item_prod_code = "15",
    production_t = 100,
    area_ha = 40,
    year = 2000,
    npp_potential_dm_t_ha = 5
  ) |>
    whep::calculate_crop_npp()
  out <- suppressWarnings(whep::calculate_crop_npp_components(base))
  ws <- whep::whep_coef_table("weed_npp_scaling")
  sc <- ws$weed_scaling[ws$item_prod_code == "15" & ws$year == 2000]
  testthat::expect_equal(out$weed_ag_dm_t, 40 * sc * 5)
  testthat::expect_true(out$weed_scaling_to_be_revised)
  testthat::expect_true(
    all(c("weed_npp_dm_t", "total_npp_n_t", "weed_npp_c_t") %in% names(out))
  )
})

test_that("calculate_crop_npp_components warns it is Spain-specific", {
  rlang::local_options(rlib_warning_verbosity = "verbose")
  base <- tibble::tibble(
    item_prod_code = "15",
    production_t = 100,
    area_ha = 40,
    year = 2000,
    npp_potential_dm_t_ha = 5
  ) |>
    whep::calculate_crop_npp()
  testthat::expect_warning(
    whep::calculate_crop_npp_components(base),
    "to_be_revised|Spain"
  )
})

test_that("calculate_crop_residues handles zero area and unknown items", {
  z <- whep::calculate_crop_residues(
    tibble::tibble(item_prod_code = "15", production_t = 100, area_ha = 0)
  )
  testthat::expect_equal(z$yield_dm_t_ha, 0)
  testthat::expect_true(is.finite(z$residue_dm_t))
  u <- whep::calculate_crop_residues(
    tibble::tibble(item_prod_code = "NOPE", production_t = 100, area_ha = 40)
  )
  testthat::expect_equal(u$residue_dm_t, 0)
  testthat::expect_equal(nrow(u), 1L)
})

test_that("calculate_crop_roots floors at zero for items with no RS source", {
  out <- whep::calculate_crop_roots(tibble::tibble(
    item_prod_code = "NOPE",
    product_dm_t = 10,
    residue_dm_t = 5,
    area_ha = 4
  ))
  testthat::expect_equal(out$root_dm_t, 0)
})

# whep#1034. The weed carbon stream is a required input of
# build_soil_carbon_inputs(), and on the default path it is identically zero
# because nothing on that path produces weed biomass. Every property the NPP
# partition is tested by is satisfied by that zero.

test_that("an absent weed stream is stamped, not merely zeroed", {
  out <- tibble::tibble(
    item_prod_code = c("15", "56"),
    production_t = c(100, 200),
    area_ha = c(40, 60)
  ) |>
    whep::calculate_crop_npp() |>
    whep::calculate_npp_carbon_nitrogen()

  # The additivity property test in test_properties.R holds here exactly.
  testthat::expect_equal(
    out$total_npp_c_t,
    out$crop_npp_c_t + out$weed_npp_c_t
  )
  testthat::expect_true(all(out$weed_npp_c_t == 0))
  # And the stamp is what tells the two states apart.
  testthat::expect_true(all(out$method_weed_npp == "absent_zero"))
})

test_that("a supplied weed stream is stamped per row", {
  out <- tibble::tibble(
    item_prod_code = c("15", "56"),
    production_t = c(100, 200),
    area_ha = c(40, 60),
    weed_ag_dm_t = c(5, NA_real_)
  ) |>
    whep::calculate_crop_npp() |>
    whep::calculate_npp_carbon_nitrogen()

  testthat::expect_equal(out$method_weed_npp, c("supplied", "absent_zero"))
  testthat::expect_gt(out$weed_npp_c_t[[1]], 0)
  testthat::expect_equal(out$weed_npp_c_t[[2]], 0)
})

test_that("stamping the weed stream moves no number", {
  out <- tibble::tibble(
    item_prod_code = c("15", "56"),
    production_t = c(100, 200),
    area_ha = c(40, 60)
  ) |>
    whep::calculate_crop_npp() |>
    whep::calculate_npp_carbon_nitrogen()

  testthat::expect_equal(out$weed_ag_dm_t, c(0, 0))
  testthat::expect_equal(out$weed_npp_n_t, c(0, 0))
  testthat::expect_equal(out$total_npp_c_t, out$crop_npp_c_t)
})

test_that("residues stamp items with no IPCC crop group as uncorrected", {
  mapping <- whep::whep_coef_table("ipcc_crop_mapping")
  unmapped <- setdiff(
    whep::whep_coef_table("bio_coefs")$item_prod_code,
    mapping$item_prod_code[!is.na(mapping$crop_group)]
  )
  testthat::skip_if(length(unmapped) == 0L)
  x <- tibble::tibble(
    item_prod_code = c("15", unmapped[[1]]),
    production_t = 100,
    area_ha = 40
  )
  out <- whep::calculate_crop_residues(x)
  testthat::expect_equal(
    out$method_residue_group,
    c("ipcc_group", "unmapped_uncorrected")
  )
  # stamping moves no number
  testthat::expect_equal(
    out$residue_dm_t[[1]],
    whep::calculate_crop_residues(x[1, ])$residue_dm_t
  )
})

# Modern-variety adoption is tabulated by decade (1900, 1920, 1940, 1950, ...,
# 2020). Joined on the exact year, every year that does not end in a zero found
# no row, and `replace_na(modern_share, 1)` switched the harvest-index
# correction off: a sawtooth, residue high on decade years only (whep#1034).
.variety_wheat <- function(years, region = "Sub-saharan Africa") {
  tibble::tibble(
    item_prod_code = "15",
    production_t = 100,
    area_ha = 40,
    year = years,
    region_hanpp = region
  )
}

.variety_share <- function(region, crop, year) {
  whep::whep_coef_table("modern_variety_adoption") |>
    dplyr::filter(
      region_hanpp == region,
      crop_group == crop,
      year == !!year
    ) |>
    dplyr::pull(modern_share)
}

test_that("modern-variety adoption reaches the years between decades", {
  out <- whep::calculate_crop_residues(.variety_wheat(1970:1980))
  residue <- out$residue_dm_t
  bare <- whep::calculate_crop_residues(
    dplyr::select(.variety_wheat(1975), -year, -region_hanpp)
  )$residue_dm_t
  share_1975 <- (.variety_share("Sub-saharan Africa", "Wheat", 1970) +
    .variety_share("Sub-saharan Africa", "Wheat", 1980)) /
    2
  gap <- whep::whep_coef_table("hi_crop_ranges") |>
    dplyr::filter(crop_group == "Wheat") |>
    dplyr::pull(hi_gap_factor)

  testthat::expect_true(all(diff(residue) < 0))
  testthat::expect_equal(
    residue[out$year == 1975],
    bare * (1 + (1 - share_1975) * (gap - 1))
  )
})

test_that("modern-variety adoption holds its end values beyond the table", {
  out <- whep::calculate_crop_residues(.variety_wheat(c(
    1850,
    1900,
    2020,
    2023
  )))
  residue <- rlang::set_names(out$residue_dm_t, out$year)

  testthat::expect_equal(residue[["1850"]], residue[["1900"]])
  testthat::expect_equal(residue[["2023"]], residue[["2020"]])
})

test_that("a moved region vocabulary is refused, not read as fully modern", {
  moved <- .variety_wheat(2010, region = "Africa (Sub-Saharan)")
  out <- testthat::with_mocked_bindings(
    whep::calculate_crop_residues(moved),
    check_labels_supplied = function(data, ...) invisible(data)
  )
  bare <- whep::calculate_crop_residues(
    dplyr::select(moved, -year, -region_hanpp)
  )

  expect_supplied_guard(
    identity = isTRUE(all.equal(out$residue_dm_t, bare$residue_dm_t)),
    guard = whep::calculate_crop_residues(moved),
    class = "whep_absent_label"
  )
})

test_that("a polity with no HANPP region keeps the uncorrected residue", {
  out <- whep::calculate_crop_residues(.variety_wheat(2010, NA_character_))
  bare <- whep::calculate_crop_residues(
    dplyr::select(.variety_wheat(2010), -year, -region_hanpp)
  )

  testthat::expect_equal(out$residue_dm_t, bare$residue_dm_t)
})

# afsetools' IPCC_crop_mapping lists cotton, bananas, coconuts, coffee, cocoa,
# green maize and the other forages, but under spellings ("Coffee green",
# "Maize green") the biomass vocabulary does not use, so the port inherited
# none of them and 12.8% of 2010 harvested area got no variety correction
# (whep#1437).
test_that("the largest crops by area carry an IPCC crop group", {
  big <- c("328", "645", "636", "248", "656", "661", "639", "486")
  mapping <- whep::whep_coef_table("ipcc_crop_mapping")

  testthat::expect_setequal(
    mapping$item_prod_code[!is.na(mapping$crop_group)] |> intersect(big),
    big
  )
  testthat::expect_equal(
    mapping$crop_group[match(big, mapping$item_prod_code)],
    rep("Other", length(big))
  )
})

test_that("coffee residue gets the modern-variety correction", {
  x <- tibble::tibble(
    item_prod_code = "656",
    production_t = 100,
    area_ha = 40,
    year = 1970,
    region_hanpp = "Sub-saharan Africa"
  )
  out <- whep::calculate_crop_residues(x)
  bare <- whep::calculate_crop_residues(dplyr::select(x, -year, -region_hanpp))
  share <- .variety_share("Sub-saharan Africa", "Other", 1970)
  gap <- whep::whep_coef_table("hi_crop_ranges") |>
    dplyr::filter(crop_group == "Other") |>
    dplyr::pull(hi_gap_factor)

  testthat::expect_lt(share, 1)
  testthat::expect_equal(out$method_residue_group, "ipcc_group")
  testthat::expect_equal(
    out$residue_dm_t,
    bare$residue_dm_t * (1 + (1 - share) * (gap - 1))
  )
})

.root_regime_rows <- function(item, regime = c("Rainfed", "Irrigated")) {
  tibble::tibble(
    item_prod_code = item,
    product_dm_t = 87.9,
    residue_dm_t = 135.75,
    area_ha = 40,
    water_regime = regime
  )
}

.root_irrigated_ratio <- function(item, ...) {
  out <- whep::calculate_crop_roots(
    .root_regime_rows(item),
    method = "root_shoot",
    ...
  )
  out$root_dm_t[2] / out$root_dm_t[1]
}

test_that("irrigated root:shoot spares paddy rice and no other crop", {
  irr <- whep::whep_coef_table("irrigation_adj")
  factor <- irr$rs_ratio_factor[irr$water_regime == "Irrigated"]
  # Paddy is flooded either way; maize, wheat, soybean, rapeseed, potatoes
  # and cotton all take the full factor.
  testthat::expect_equal(.root_irrigated_ratio("27"), 1)
  purrr::walk(
    c("56", "15", "236", "270", "116", "329"),
    \(item) testthat::expect_equal(.root_irrigated_ratio(item), factor)
  )
})

test_that("the all-crops and switched-off root irrigation stay selectable", {
  irr <- whep::whep_coef_table("irrigation_adj")
  factor <- irr$rs_ratio_factor[irr$water_regime == "Irrigated"]
  testthat::expect_equal(
    .root_irrigated_ratio("27", irrigation = "all_crops"),
    factor
  )
  testthat::expect_equal(.root_irrigated_ratio("56", irrigation = "none"), 1)
})

test_that("the root irrigation method is stamped on regime rows", {
  out <- whep::calculate_crop_roots(.root_regime_rows("56"))
  testthat::expect_equal(
    out$method_root_irrigation,
    rep("except_paddy", 2)
  )
  plain <- whep::calculate_crop_roots(
    .root_regime_rows("56")[, -5],
    irrigation = "all_crops"
  )
  testthat::expect_false(rlang::has_name(plain, "method_root_irrigation"))
})

test_that("calculate_crop_npp passes the root irrigation choice on", {
  x <- tibble::tibble(
    item_prod_code = "27",
    production_t = 100,
    area_ha = 40,
    water_regime = c("Rainfed", "Irrigated")
  )
  paddy <- whep::calculate_crop_npp(x, root_method = "root_shoot")
  every <- whep::calculate_crop_npp(
    x,
    root_method = "root_shoot",
    root_irrigation = "all_crops"
  )
  # Rice has residue sensitivity 0, so both regimes share one aerial biomass.
  testthat::expect_equal(paddy$root_dm_t[2], paddy$root_dm_t[1])
  testthat::expect_equal(
    every$root_dm_t[2] / every$root_dm_t[1],
    0.85
  )
})

test_that("an unknown root irrigation method is refused", {
  testthat::expect_error(
    whep::calculate_crop_roots(.root_regime_rows("56"), irrigation = "half"),
    class = "rlang_error"
  )
})

# A `water_regime` label outside the `irrigation_adj` vocabulary used to join
# nothing, so the row took a residue and root:shoot factor of 1 -- read as
# rainfed -- with no message (whep#1034). WHEP's own regime columns elsewhere
# spell the labels in lower case, so that is the label a caller is most likely
# to pass.
.regime_label_rows <- function(regime) {
  tibble::tibble(
    item_prod_code = "56",
    production_t = 100,
    area_ha = 40,
    water_regime = regime
  )
}

test_that("an unrecognised water_regime label is refused, not read as 1", {
  bad <- .regime_label_rows(c("rainfed", "irrigated"))
  testthat::expect_error(
    whep::calculate_crop_residues(bad),
    class = "whep_regime_label"
  )
  testthat::expect_error(
    whep::calculate_crop_roots(
      dplyr::mutate(
        .root_regime_rows("56"),
        water_regime = c("rainfed", "irrigated")
      )
    ),
    class = "whep_regime_label"
  )
  testthat::expect_error(
    whep::calculate_crop_npp(bad),
    class = "whep_regime_label"
  )
})

test_that("a missing water_regime value is refused, not read as rainfed", {
  testthat::expect_error(
    whep::calculate_crop_residues(.regime_label_rows(c("Irrigated", NA))),
    class = "whep_regime_label"
  )
  testthat::expect_error(
    whep::calculate_crop_roots(.root_regime_rows("56", c("Irrigated", NA))),
    class = "whep_regime_label"
  )
})

test_that("every irrigation_adj label still moves the residue", {
  irr <- whep::whep_coef_table("irrigation_adj")
  out <- whep::calculate_crop_residues(
    .regime_label_rows(irr$water_regime),
    method = "ratio"
  )
  # Maize has residue sensitivity 1, so each row carries its own factor.
  testthat::expect_equal(
    out$residue_dm_t / out$residue_dm_t[irr$water_regime == "Rainfed"],
    irr$residue_ratio_factor /
      irr$residue_ratio_factor[
        irr$water_regime == "Rainfed"
      ]
  )
})

test_that("ipcc_root_coefs citations are truthful and table-specific (#1541)", {
  root <- whep::whep_coef_table("ipcc_root_coefs")
  src_cols <- c("source_rs_default", "source_rs_variants", "source_bg_ref")
  testthat::expect_true(all(src_cols %in% names(root)))
  testthat::expect_false("source" %in% names(root))
  for (col in src_cols) {
    vals <- root[[col]]
    testthat::expect_false(any(is.na(vals) | stringr::str_trim(vals) == ""))
  }

  # All eleven crop categories absent from IPCC (2006) Vol. 4 Ch. 11 Table 11.2
  # and IPCC (2019) Refinement Vol. 4 Ch. 11 Table 11.1a must be declared
  # assumed rather than citing a nonexistent IPCC table row.
  non_ipcc <- c(
    "Groundnuts",
    "Rapeseed",
    "Sunflower",
    "Sesame",
    "Other_oilseeds",
    "Sugar_beet",
    "Sugarcane",
    "Cotton",
    "Other_fiber",
    "Permanent_crops",
    "Vegetables"
  )
  non_ipcc_rows <- dplyr::filter(root, ipcc_crop %in% non_ipcc)
  testthat::expect_equal(nrow(non_ipcc_rows), length(non_ipcc))
  testthat::expect_true(all(stringr::str_starts(
    non_ipcc_rows$source_rs_default,
    stringr::fixed("assumed, unverified:")
  )))

  # Every IPCC-sourced row must name an explicit IPCC table (Tab.11.2 or
  # Tab.11.1a, lowercase 'a') rather than a bare year or analogy.
  ipcc_rows <- dplyr::filter(root, !ipcc_crop %in% non_ipcc)
  testthat::expect_equal(nrow(ipcc_rows), nrow(root) - length(non_ipcc))
  testthat::expect_true(all(stringr::str_detect(
    ipcc_rows$source_rs_default,
    "IPCC (2006 Tab\\.11\\.2|2019 Tab\\.11\\.1a)"
  )))
  testthat::expect_false(any(stringr::str_detect(
    ipcc_rows$source_rs_default,
    "Tab\\.11\\.1A"
  )))

  # Proxy rows that diverge from their generic IPCC group must note the group
  # value explicitly.
  other_c <- root$source_rs_default[root$ipcc_crop == "Other_cereals"]
  fodder <- root$source_rs_default[root$ipcc_crop == "Fodder_crops"]
  testthat::expect_true(stringr::str_detect(other_c, "0\\.22"))
  testthat::expect_true(stringr::str_detect(fodder, "0\\.54"))
})

test_that("calculate_crop_roots reads ipcc_root_coefs cleanly for all crops", {
  root <- whep::whep_coef_table("ipcc_root_coefs")
  mp <- whep::whep_coef_table("ipcc_crop_mapping") |>
    dplyr::filter(!is.na(ipcc_crop)) |>
    dplyr::distinct(ipcc_crop, .keep_all = TRUE)
  inp <- tibble::tibble(
    item_prod_code = mp$item_prod_code,
    product_dm_t = 40,
    residue_dm_t = 60,
    area_ha = 1
  )

  rs <- whep::calculate_crop_roots(inp, method = "root_shoot")
  ref <- whep::calculate_crop_roots(inp, method = "reference")
  ens <- whep::calculate_crop_roots(inp, method = "ensemble")
  idx <- match(mp$ipcc_crop, root$ipcc_crop)

  testthat::expect_false(any(is.na(rs$root_dm_t)))
  testthat::expect_false(any(is.na(ref$root_dm_t)))
  testthat::expect_equal(rs$root_dm_t, 100 * root$rs_default[idx])
  testthat::expect_equal(ref$root_dm_t, root$bg_ref_dm_t_ha[idx])
  testthat::expect_equal(
    ens$root_dm_t,
    0.5 * rs$root_dm_t + 0.5 * ref$root_dm_t
  )

  # Numeric invariance guard on key non-cereal and proxy rows touched by #1541:
  # citation updates must never alter live root coefficients.
  pinned <- tibble::tribble(
    ~ipcc_crop,        ~rs_default, ~bg_ref_dm_t_ha,
    "Permanent_crops", 0.15,        2.5,
    "Sunflower",       0.10,        1.0,
    "Sugarcane",       0.04,        2.0,
    "Other_cereals",   0.24,        2.0,
    "Fodder_crops",    0.80,        4.0,
    "Groundnuts",      0.20,        1.5
  )
  got <- dplyr::left_join(
    pinned,
    dplyr::select(
      root,
      ipcc_crop,
      got_rs = rs_default,
      got_bg = bg_ref_dm_t_ha
    ),
    by = "ipcc_crop"
  )
  testthat::expect_equal(got$got_rs, got$rs_default)
  testthat::expect_equal(got$got_bg, got$bg_ref_dm_t_ha)
})

# whep#1663: unmapped crops (absent from ipcc_crop_mapping) previously took the
# Wheat maximum rs_n_sensitivity = 1 silently whenever n_input_kg_ha was present.
# Default numeric behavior stays unchanged ("wheat_reference") while every row
# is stamped in method_root_n_group and "uncorrected" (sensitivity = 0, matching
# the residue side) is explicitly opt-in.

test_that("mapped crops keep IPCC N root:shoot response regardless of unmapped_root_n (#1663)", {
  x <- tibble::tibble(
    item_prod_code = c("15", "15", "236", "236", "56", "56"),
    product_dm_t = 50,
    residue_dm_t = 60,
    area_ha = 10,
    n_input_kg_ha = c(0, 200, 0, 200, 0, 200)
  )
  def <- whep::calculate_crop_roots(x, method = "root_shoot")
  wheat <- whep::calculate_crop_roots(
    x,
    method = "root_shoot",
    unmapped_root_n = "wheat_reference"
  )
  uncorr <- whep::calculate_crop_roots(
    x,
    method = "root_shoot",
    unmapped_root_n = "uncorrected"
  )

  testthat::expect_identical(def, wheat)
  testthat::expect_identical(def, uncorr)
  testthat::expect_equal(def$method_root_n_group, rep("ipcc_group", nrow(x)))

  mp <- whep::whep_coef_table("ipcc_crop_mapping")
  rk <- whep::whep_coef_table("ipcc_root_coefs")
  resp <- whep::whep_coef_table("crop_rs_n_response")
  cg <- mp$crop_group[match(x$item_prod_code, mp$item_prod_code)]
  ic <- mp$ipcc_crop[match(x$item_prod_code, mp$item_prod_code)]
  rs <- rk$rs_default[match(ic, rk$ipcc_crop)]
  sens <- resp$rs_n_sensitivity[match(cg, resp$crop_group)]
  raw_f <- rep(c(1.2, 0.8), 3)
  testthat::expect_equal(def$root_dm_t, 110 * rs * (1 + (raw_f - 1) * sens))
})

test_that("unmapped crop 711 stamps provenance and switches wheat_reference vs uncorrected (#1663)", {
  mp <- whep::whep_coef_table("ipcc_crop_mapping")
  testthat::expect_false("711" %in% mp$item_prod_code[!is.na(mp$crop_group)])
  bio <- whep::whep_coef_table("bio_coefs")
  rs_711 <- bio$root_shoot_ratio[bio$item_prod_code == "711"]

  x <- tibble::tibble(
    item_prod_code = c("711", "711"),
    product_dm_t = c(50, 50),
    residue_dm_t = c(60, 60),
    area_ha = c(10, 10),
    n_input_kg_ha = c(0, 200)
  )
  def <- whep::calculate_crop_roots(x)
  wheat <- whep::calculate_crop_roots(x, unmapped_root_n = "wheat_reference")
  uncorr <- whep::calculate_crop_roots(x, unmapped_root_n = "uncorrected")
  bare <- whep::calculate_crop_roots(dplyr::select(x, -n_input_kg_ha))

  testthat::expect_identical(def, wheat)
  testthat::expect_equal(
    def$method_root_n_group,
    c("unmapped_wheat_reference", "unmapped_wheat_reference")
  )
  testthat::expect_equal(def$root_dm_t, 110 * rs_711 * c(1.2, 0.8))

  testthat::expect_equal(
    uncorr$method_root_n_group,
    c("unmapped_uncorrected", "unmapped_uncorrected")
  )
  testthat::expect_equal(uncorr$root_dm_t, 110 * rs_711 * c(1, 1))
  testthat::expect_equal(uncorr$root_dm_t, bare$root_dm_t)

  mixed <- tibble::tibble(
    item_prod_code = c("15", "711"),
    product_dm_t = c(50, 50),
    residue_dm_t = c(60, 60),
    area_ha = c(10, 10),
    n_input_kg_ha = c(0, 0)
  )
  m_def <- whep::calculate_crop_roots(mixed)
  m_unc <- whep::calculate_crop_roots(mixed, unmapped_root_n = "uncorrected")
  testthat::expect_equal(
    m_def$method_root_n_group,
    c("ipcc_group", "unmapped_wheat_reference")
  )
  testthat::expect_equal(
    m_unc$method_root_n_group,
    c("ipcc_group", "unmapped_uncorrected")
  )
  testthat::expect_identical(m_def$root_dm_t[[1]], m_unc$root_dm_t[[1]])
  testthat::expect_equal(m_def$root_dm_t[[2]] / m_unc$root_dm_t[[2]], 1.2)
})

test_that("method_root_n_group stamps not_applied without n_input_kg_ha and forwards in calculate_crop_npp (#1663)", {
  plain <- tibble::tibble(
    item_prod_code = c("15", "711"),
    product_dm_t = c(50, 50),
    residue_dm_t = c(60, 60),
    area_ha = c(10, 10)
  )
  r_def <- whep::calculate_crop_roots(plain)
  r_unc <- whep::calculate_crop_roots(plain, unmapped_root_n = "uncorrected")
  testthat::expect_identical(r_def, r_unc)
  testthat::expect_equal(
    r_def$method_root_n_group,
    c("not_applied", "not_applied")
  )

  npp_in <- tibble::tibble(
    item_prod_code = c("15", "711"),
    production_t = c(100, 100),
    area_ha = c(40, 40),
    n_input_kg_ha = c(0, 0)
  )
  npp_def <- whep::calculate_crop_npp(npp_in)
  npp_wh <- whep::calculate_crop_npp(
    npp_in,
    unmapped_root_n = "wheat_reference"
  )
  npp_unc <- whep::calculate_crop_npp(npp_in, unmapped_root_n = "uncorrected")
  testthat::expect_identical(npp_def, npp_wh)
  testthat::expect_equal(
    npp_def$method_root_n_group,
    c("ipcc_group", "unmapped_wheat_reference")
  )
  testthat::expect_equal(
    npp_unc$method_root_n_group,
    c("ipcc_group", "unmapped_uncorrected")
  )
  testthat::expect_identical(npp_def$root_dm_t[[1]], npp_unc$root_dm_t[[1]])
  testthat::expect_equal(npp_def$root_dm_t[[2]] / npp_unc$root_dm_t[[2]], 1.2)
  testthat::expect_equal(
    npp_unc$crop_npp_dm_t,
    npp_unc$product_dm_t + npp_unc$residue_dm_t + npp_unc$root_dm_t
  )
})

test_that("calculate_crop_roots and calculate_crop_npp handle zero-row inputs and invalid unmapped_root_n (#1663)", {
  z_roots_n <- tibble::tibble(
    item_prod_code = character(),
    product_dm_t = numeric(),
    residue_dm_t = numeric(),
    area_ha = numeric(),
    n_input_kg_ha = numeric()
  )
  z_roots_plain <- dplyr::select(z_roots_n, -n_input_kg_ha)
  for (mode in c("wheat_reference", "uncorrected")) {
    out_n <- whep::calculate_crop_roots(z_roots_n, unmapped_root_n = mode)
    out_p <- whep::calculate_crop_roots(z_roots_plain, unmapped_root_n = mode)
    testthat::expect_equal(nrow(out_n), 0L)
    testthat::expect_equal(nrow(out_p), 0L)
    testthat::expect_identical(out_n$method_root_n_group, character())
    testthat::expect_identical(out_p$method_root_n_group, character())
  }

  z_npp <- tibble::tibble(
    item_prod_code = character(),
    production_t = numeric(),
    area_ha = numeric(),
    n_input_kg_ha = numeric()
  )
  out_npp <- whep::calculate_crop_npp(z_npp, unmapped_root_n = "uncorrected")
  testthat::expect_equal(nrow(out_npp), 0L)
  testthat::expect_identical(out_npp$method_root_n_group, character())

  x_roots <- tibble::tibble(
    item_prod_code = "711",
    product_dm_t = 50,
    residue_dm_t = 60,
    area_ha = 10,
    n_input_kg_ha = 0
  )
  testthat::expect_error(
    whep::calculate_crop_roots(x_roots, unmapped_root_n = "other"),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::calculate_crop_npp(
      tibble::tibble(item_prod_code = "711", production_t = 50, area_ha = 10),
      unmapped_root_n = "other"
    ),
    class = "rlang_error"
  )
})

# whep#1498: opt-in ipcc_crop_scope ("core" vs "extended") for the 62
# crop_group "Other" rows whose ipcc_crop stays NA under "core". Default "core"
# keeps all published residue and root values unchanged; "extended" coalesces
# ipcc_crop with ipcc_crop_extended (Cotton, Other_fiber, Permanent_crops,
# Fodder_crops, Vegetables).

test_that("ipcc_crop_mapping carries a valid disjoint ipcc_crop_extended contract (#1498)", {
  mp <- whep::whep_coef_table("ipcc_crop_mapping")
  res <- whep::whep_coef_table("ipcc_residue_coefs")
  root <- whep::whep_coef_table("ipcc_root_coefs")

  testthat::expect_true("ipcc_crop_extended" %in% names(mp))
  core <- !is.na(mp$ipcc_crop)
  ext <- !is.na(mp$ipcc_crop_extended)

  # Strictly disjoint partition covering all 173 rows (111 core + 62 extended).
  testthat::expect_identical(sum(core), 111L)
  testthat::expect_identical(sum(ext), 62L)
  testthat::expect_identical(sum(core & ext), 0L)
  testthat::expect_identical(sum(!core & !ext), 0L)
  testthat::expect_true(all(mp$crop_group[ext] == "Other"))

  expected_counts <- c(
    Cotton = 1L,
    Fodder_crops = 10L,
    Other_fiber = 13L,
    Permanent_crops = 34L,
    Vegetables = 4L
  )
  got_counts <- table(mp$ipcc_crop_extended[ext])
  testthat::expect_identical(
    as.integer(got_counts[names(expected_counts)]),
    unname(expected_counts)
  )
  testthat::expect_setequal(names(got_counts), names(expected_counts))

  # Every extended class resolves to an existing row in both coef tables.
  testthat::expect_true(all(names(expected_counts) %in% res$ipcc_crop))
  testthat::expect_true(all(names(expected_counts) %in% root$ipcc_crop))

  # Four of the five extended classes are declared assumed/unverified in both
  # coefficient tables; only Fodder_crops cites IPCC Table 11.2 / 11.1a.
  unverified <- c("Cotton", "Other_fiber", "Permanent_crops", "Vegetables")
  testthat::expect_true(all(stringr::str_starts(
    res$source_slope_intercept[match(unverified, res$ipcc_crop)],
    stringr::fixed("assumed, unverified:")
  )))
  testthat::expect_true(all(stringr::str_starts(
    root$source_rs_default[match(unverified, root$ipcc_crop)],
    stringr::fixed("assumed, unverified:")
  )))
  testthat::expect_true(stringr::str_detect(
    res$source_slope_intercept[res$ipcc_crop == "Fodder_crops"],
    "IPCC 2006 Tab\\.11\\.2"
  ))
  testthat::expect_true(stringr::str_detect(
    root$source_rs_default[root$ipcc_crop == "Fodder_crops"],
    "perennial grasses.*0\\.54"
  ))
})

test_that("ipcc_crop_scope default 'core' keeps extended items on bio_coefs and stamps provenance (#1498)", {
  x <- tibble::tribble(
    ~item_prod_code, ~production_t, ~area_ha,
    "15",            100,           40,
    "328",           120,           60,
    "780",            80,           40,
    "486",           500,           20,
    "636",          1200,           30,
    "358",           600,           20,
    "711",            50,           25
  )

  res_def <- whep::calculate_crop_residues(x)
  res_core <- whep::calculate_crop_residues(x, ipcc_crop_scope = "core")
  testthat::expect_identical(res_def, res_core)
  testthat::expect_equal(
    res_def$method_ipcc_crop_scope,
    rep("core", nrow(x))
  )

  # Under "core", the five extended items have no IPCC linear residue model.
  ext_idx <- 2:6
  res_ipcc_core <- whep::calculate_crop_residues(
    x,
    method = "ipcc",
    ipcc_crop_scope = "core"
  )
  res_ratio_core <- whep::calculate_crop_residues(
    x,
    method = "ratio",
    ipcc_crop_scope = "core"
  )
  testthat::expect_equal(res_ipcc_core$residue_dm_t[ext_idx], rep(0, 5))
  testthat::expect_equal(
    res_def$residue_dm_t[ext_idx],
    res_ratio_core$residue_dm_t[ext_idx]
  )

  npp_def <- whep::calculate_crop_npp(x)
  npp_core <- whep::calculate_crop_npp(x, ipcc_crop_scope = "core")
  testthat::expect_identical(npp_def, npp_core)
  testthat::expect_equal(
    npp_def$method_ipcc_crop_scope,
    rep("core", nrow(x))
  )

  roots_def <- whep::calculate_crop_roots(res_def)
  roots_core <- whep::calculate_crop_roots(res_def, ipcc_crop_scope = "core")
  testthat::expect_identical(roots_def, roots_core)
  testthat::expect_equal(
    roots_def$method_ipcc_crop_scope,
    rep("core", nrow(x))
  )
})

test_that("ipcc_crop_scope = 'extended' enables IPCC residue and root models for the 5 extended classes only (#1498)", {
  x <- tibble::tribble(
    ~item_prod_code, ~production_t, ~area_ha,
    "15",            100,           40,
    "328",           120,           60,
    "780",            80,           40,
    "486",           500,           20,
    "636",          1200,           30,
    "358",           600,           20,
    "711",            50,           25
  )

  mp <- whep::whep_coef_table("ipcc_crop_mapping")
  rc <- whep::whep_coef_table("ipcc_residue_coefs")
  rk <- whep::whep_coef_table("ipcc_root_coefs")

  res_core <- whep::calculate_crop_residues(x, ipcc_crop_scope = "core")
  res_ext <- whep::calculate_crop_residues(x, ipcc_crop_scope = "extended")
  res_ext_ipcc <- whep::calculate_crop_residues(
    x,
    method = "ipcc",
    ipcc_crop_scope = "extended"
  )
  res_ext_ratio <- whep::calculate_crop_residues(
    x,
    method = "ratio",
    ipcc_crop_scope = "extended"
  )

  testthat::expect_equal(
    res_ext$method_ipcc_crop_scope,
    rep("extended", nrow(x))
  )
  # Core (15) and unmapped (711) rows are bit-for-bit unchanged.
  testthat::expect_identical(
    res_ext$residue_dm_t[c(1, 7)],
    res_core$residue_dm_t[c(1, 7)]
  )
  # Extended rows (2:6) match the exact IPCC linear equation and 50/50 ensemble.
  ext_idx <- 2:6
  ext_cls <- mp$ipcc_crop_extended[
    match(x$item_prod_code[ext_idx], mp$item_prod_code)
  ]
  sl <- rc$slope_ag[match(ext_cls, rc$ipcc_crop)]
  it <- rc$intercept_ag_dm_t_ha[match(ext_cls, rc$ipcc_crop)]
  expected_ipcc <- pmax(
    sl * res_ext$yield_dm_t_ha[ext_idx] + it,
    0
  ) *
    x$area_ha[ext_idx]
  testthat::expect_equal(res_ext_ipcc$residue_dm_t[ext_idx], expected_ipcc)
  testthat::expect_equal(
    res_ext$residue_dm_t[ext_idx],
    0.5 * expected_ipcc + 0.5 * res_ext_ratio$residue_dm_t[ext_idx]
  )
  testthat::expect_true(all(
    res_ext$residue_dm_t[ext_idx] != res_core$residue_dm_t[ext_idx]
  ))

  # Root models under "extended": exact rs_default and bg_ref_dm_t_ha parity.
  roots_in <- tibble::tibble(
    item_prod_code = x$item_prod_code,
    product_dm_t = res_core$product_dm_t,
    residue_dm_t = res_core$residue_dm_t,
    area_ha = x$area_ha
  )
  rt_core <- whep::calculate_crop_roots(roots_in, ipcc_crop_scope = "core")
  rt_ext <- whep::calculate_crop_roots(roots_in, ipcc_crop_scope = "extended")
  rt_ext_rs <- whep::calculate_crop_roots(
    roots_in,
    method = "root_shoot",
    ipcc_crop_scope = "extended"
  )
  rt_ext_ref <- whep::calculate_crop_roots(
    roots_in,
    method = "reference",
    ipcc_crop_scope = "extended"
  )

  testthat::expect_equal(
    rt_ext$method_ipcc_crop_scope,
    rep("extended", nrow(x))
  )
  testthat::expect_identical(
    rt_ext$root_dm_t[c(1, 7)],
    rt_core$root_dm_t[c(1, 7)]
  )

  aerial_ext <- roots_in$product_dm_t[ext_idx] + roots_in$residue_dm_t[ext_idx]
  rs_ext <- rk$rs_default[match(ext_cls, rk$ipcc_crop)]
  bg_ext <- rk$bg_ref_dm_t_ha[match(ext_cls, rk$ipcc_crop)]
  expected_rs <- aerial_ext * rs_ext
  expected_ref <- pmin(bg_ext * roots_in$area_ha[ext_idx], expected_rs * 3)
  testthat::expect_equal(rt_ext_rs$root_dm_t[ext_idx], expected_rs)
  testthat::expect_equal(rt_ext_ref$root_dm_t[ext_idx], expected_ref)
  testthat::expect_equal(
    rt_ext$root_dm_t[ext_idx],
    pmin(
      0.5 * expected_rs + 0.5 * bg_ext * roots_in$area_ha[ext_idx],
      expected_rs * 3
    )
  )

  # calculate_crop_npp forwards ipcc_crop_scope to both steps and preserves
  # additivity.
  npp_core <- whep::calculate_crop_npp(x, ipcc_crop_scope = "core")
  npp_ext <- whep::calculate_crop_npp(x, ipcc_crop_scope = "extended")
  testthat::expect_equal(
    npp_ext$method_ipcc_crop_scope,
    rep("extended", nrow(x))
  )
  testthat::expect_identical(
    npp_ext$crop_npp_dm_t[c(1, 7)],
    npp_core$crop_npp_dm_t[c(1, 7)]
  )
  testthat::expect_equal(
    npp_ext$crop_npp_dm_t,
    npp_ext$product_dm_t + npp_ext$residue_dm_t + npp_ext$root_dm_t
  )
  # Directional checks matching #1498 physics: forage maize (636) roots jump
  # under Fodder_crops (rs 0.80, bg_ref 4.0 vs bio_coefs 0.54, 1.28), cotton
  # (328) residue rises, bananas (486) residue drops.
  testthat::expect_gt(npp_ext$root_dm_t[5], npp_core$root_dm_t[5])
  testthat::expect_gt(npp_ext$residue_dm_t[2], npp_core$residue_dm_t[2])
  testthat::expect_lt(npp_ext$residue_dm_t[4], npp_core$residue_dm_t[4])
})

test_that("calculate_crop_* handle zero-row inputs and reject invalid ipcc_crop_scope (#1498)", {
  z_res <- tibble::tibble(
    item_prod_code = character(),
    production_t = numeric(),
    area_ha = numeric()
  )
  z_rt <- tibble::tibble(
    item_prod_code = character(),
    product_dm_t = numeric(),
    residue_dm_t = numeric(),
    area_ha = numeric()
  )
  for (sc in c("core", "extended")) {
    out_res <- whep::calculate_crop_residues(z_res, ipcc_crop_scope = sc)
    out_rt <- whep::calculate_crop_roots(z_rt, ipcc_crop_scope = sc)
    out_npp <- whep::calculate_crop_npp(z_res, ipcc_crop_scope = sc)
    testthat::expect_equal(nrow(out_res), 0L)
    testthat::expect_equal(nrow(out_rt), 0L)
    testthat::expect_equal(nrow(out_npp), 0L)
    testthat::expect_identical(out_res$method_ipcc_crop_scope, character())
    testthat::expect_identical(out_rt$method_ipcc_crop_scope, character())
    testthat::expect_identical(out_npp$method_ipcc_crop_scope, character())
  }

  x_res <- tibble::tibble(
    item_prod_code = "328",
    production_t = 100,
    area_ha = 40
  )
  x_rt <- tibble::tibble(
    item_prod_code = "328",
    product_dm_t = 50,
    residue_dm_t = 60,
    area_ha = 40
  )
  testthat::expect_error(
    whep::calculate_crop_residues(x_res, ipcc_crop_scope = "all"),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::calculate_crop_roots(x_rt, ipcc_crop_scope = "all"),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::calculate_crop_npp(x_res, ipcc_crop_scope = "all"),
    class = "rlang_error"
  )
})

test_that("calculate_crop_npp matches chained residues and roots across regimes and regions", {
  x <- tibble::tribble(
    ~item_prod_code, ~production_t, ~area_ha, ~water_regime, ~year, ~region_hanpp,        ~n_input_kg_ha, ~npp_potential_dm_t_ha,
    "15",            120,           40,       "Irrigated",   1975L, "West Europe",        150,            8.5,
    "27",            200,           50,       "Irrigated",   1975L, "East Asia",          120,            9.0,
    "56",            180,           30,       "Rainfed",     1995L, "Sub-saharan Africa", 20,             6.0,
    "328",           90,            45,       "Mixed",       2005L, "South and Central Asia", 60,         7.0,
    "711",           30,            10,       "Rainfed",     2015L, NA_character_,        40,             5.0,
    "15",            NA_real_,      0,        "Rainfed",     2015L, "West Europe",        10,             8.0
  )

  direct <- whep::calculate_crop_npp(x)
  chained <- x |>
    whep::calculate_crop_residues() |>
    whep::calculate_crop_roots() |>
    dplyr::mutate(crop_npp_dm_t = product_dm_t + residue_dm_t + root_dm_t)

  testthat::expect_identical(direct, chained)

  # Group-mean weed scaling fills missing crop-years inside a group while an
  # all-missing group stays NA_real_ rather than NaN.
  comp_in <- direct |>
    dplyr::bind_rows(tibble::tibble(
      item_prod_code = "NOPE",
      production_t = 10,
      area_ha = 5,
      water_regime = "Rainfed",
      year = 1800L,
      region_hanpp = "West Europe",
      n_input_kg_ha = 10,
      npp_potential_dm_t_ha = 5,
      product_dm_t = 0,
      yield_dm_t_ha = 0,
      method_residue_group = "unmapped_uncorrected",
      residue_dm_t = 0,
      method_residue = "ensemble",
      method_residue_anchor = "ensemble",
      method_ipcc_crop_scope = "core",
      method_root_n_group = "unmapped_wheat_reference",
      method_root_irrigation = "except_paddy",
      root_dm_t = 0,
      method_root = "ensemble",
      crop_npp_dm_t = 0
    ))
  comp <- suppressWarnings(whep::calculate_crop_npp_components(
    comp_in,
    .by = c("region_hanpp", "year")
  ))
  testthat::expect_true(is.na(comp$weed_scaling[nrow(comp)]))
  testthat::expect_false(is.nan(comp$weed_scaling[nrow(comp)]))
  testthat::expect_identical(
    comp$method_weed_npp[nrow(comp)],
    "absent_zero"
  )
  testthat::expect_equal(
    comp$total_npp_c_t,
    comp$crop_npp_c_t + comp$weed_npp_c_t,
    tolerance = 1e-12
  )

  empty_comp <- suppressWarnings(whep::calculate_crop_npp_components(
    comp_in[0L, , drop = FALSE],
    .by = c("region_hanpp", "year")
  ))
  testthat::expect_identical(nrow(empty_comp), 0L)
  testthat::expect_identical(names(empty_comp), names(comp))
})

# Offline invariant and edge-case tests ----------------------------------------

test_that("calculate_potential_npp covers rosenzweig, monotonicity, mocked lpjml, and 0-row", {
  coefs <- whep::whep_coef_table("npp_model_coefs")
  slope <- .npp_coef_ref(coefs, "Rosenzweig", "Slope")
  intercept <- .npp_coef_ref(coefs, "Rosenzweig", "Intercept")

  # Rosenzweig exact formula, zero boundary, NA propagation, and monotonicity.
  x_ros <- tibble::tibble(aet_mm = c(0, 100, 500, 1000, NA_real_))
  out_ros <- whep::calculate_potential_npp(x_ros, method = "rosenzweig")
  testthat::expect_equal(out_ros$method_npp_potential, rep("rosenzweig", 5L))
  testthat::expect_identical(out_ros$npp_potential_dm_t_ha[[1L]], 0)
  testthat::expect_true(is.na(out_ros$npp_potential_dm_t_ha[[5L]]))
  expected_pos <- 10^(slope * log10(c(100, 500, 1000)) + intercept) / 100
  testthat::expect_equal(
    out_ros$npp_potential_dm_t_ha[2:4],
    expected_pos,
    tolerance = 1e-12
  )
  testthat::expect_true(all(diff(out_ros$npp_potential_dm_t_ha[1:4]) > 0))

  # Miami monotonicity in temperature and water input, plus asymptotic ceiling.
  t_max <- .npp_coef_ref(coefs, "Miami", "Max_gCm2yr", "F_MAT")
  p_max <- .npp_coef_ref(coefs, "Miami", "Max_gCm2yr", "F_MAP")
  x_miami_t <- tibble::tibble(
    temp_c = c(-10, 0, 10, 20, 30),
    water_input_mm = rep(3000, 5L)
  )
  out_mt <- whep::calculate_potential_npp(x_miami_t, method = "miami")
  testthat::expect_true(all(diff(out_mt$npp_potential_dm_t_ha) > 0))
  testthat::expect_true(all(
    out_mt$npp_potential_dm_t_ha < min(t_max, p_max) / 100
  ))

  x_miami_p <- tibble::tibble(
    temp_c = rep(25, 5L),
    water_input_mm = c(0, 200, 600, 1500, 4000)
  )
  out_mp <- whep::calculate_potential_npp(x_miami_p, method = "miami")
  testthat::expect_identical(out_mp$npp_potential_dm_t_ha[[1L]], 0)
  testthat::expect_true(all(diff(out_mp$npp_potential_dm_t_ha) >= 0))

  # NCEAS zero boundary, strict monotonicity, and asymptotic upper bound.
  a_max <- .npp_coef_ref(coefs, "NCEAS_nontree_ANPP", "Max_gCm2yr")
  c_frac <- whep::whep_coef_table("weed_coefs")$residue_c_kgdm_weed
  x_nc <- tibble::tibble(water_input_mm = c(0, 200, 800, 2000, NA_real_))
  out_nc <- whep::calculate_potential_npp(x_nc, method = "nceas")
  testthat::expect_identical(out_nc$npp_potential_dm_t_ha[[1L]], 0)
  testthat::expect_true(all(diff(out_nc$npp_potential_dm_t_ha[1:4]) > 0))
  testthat::expect_true(all(
    out_nc$npp_potential_dm_t_ha[1:4] < a_max / (100 * c_frac)
  ))
  testthat::expect_true(is.na(out_nc$npp_potential_dm_t_ha[[5L]]))

  # Mocked LPJmL reader: 2-decimal rounding join, unmatched cell dropped,
  # options forwarded cleanly.
  testthat::local_mocked_bindings(
    read_lpjml_grass_productivity = function(tag = NULL, ...) {
      testthat::expect_identical(tag, "offline_stub")
      tibble::tribble(
        ~lon,   ~lat,    ~year, ~grass_npp,
        0.254,  40.246,  2000L, 600,
        1.750,  41.250,  2000L, 400
      )
    }
  )
  x_grid <- tibble::tribble(
    ~lon,   ~lat,    ~year,
    0.251,  40.252,  2000L,
    9.990,  9.990,   2000L
  )
  out_lp <- whep::calculate_potential_npp(
    x_grid,
    method = "lpjml",
    lpjml = list(tag = "offline_stub")
  )
  sh <- whep::grass_access_shares()
  testthat::expect_identical(nrow(out_lp), 1L)
  testthat::expect_equal(out_lp$lon, 0.25)
  testthat::expect_equal(out_lp$lat, 40.25)
  testthat::expect_equal(
    out_lp$npp_potential_dm_t_ha,
    600 * sh$aboveground * sh$grazable * 0.01 / sh$w_c_dm,
    tolerance = 1e-12
  )

  # 0-row inputs across all 4 methods preserve typed schema.
  z_all <- tibble::tibble(
    temp_c = numeric(),
    water_input_mm = numeric(),
    aet_mm = numeric(),
    lon = numeric(),
    lat = numeric(),
    year = integer()
  )
  for (m in c("miami", "nceas", "rosenzweig", "lpjml")) {
    out0 <- whep::calculate_potential_npp(
      z_all,
      method = m,
      lpjml = list(tag = "offline_stub")
    )
    testthat::expect_identical(nrow(out0), 0L)
    testthat::expect_type(out0$npp_potential_dm_t_ha, "double")
    testthat::expect_type(out0$method_npp_potential, "character")
  }

  # Invalid method aborts via rlang::arg_match.
  testthat::expect_error(
    whep::calculate_potential_npp(x_nc, method = "thornthwaite"),
    class = "rlang_error"
  )
})

test_that("crop NPP obeys additive conservation, scale linearity, weight limits, and 3x cap", {
  panel <- tibble::tribble(
    ~item_prod_code, ~production_t, ~area_ha, ~weed_ag_dm_t, ~residue_soil_dm_t,
    "15",            120,           40,       8,             50,
    "27",            200,           50,       12,            60,
    "56",            180,           30,       5,             45,
    "236",           80,            25,       3,             20,
    "156",           600,           10,       2,             30,
    "254",           166.18,        9.7,      4,             40,
    "328",           90,            45,       6,             15,
    "711",           30,            10,       1,             5
  )

  bio <- whep::whep_coef_table("bio_coefs")
  dm_frac <- bio$residue_dm_kgfm[match(
    panel$item_prod_code,
    bio$item_prod_code
  )]

  scale_k <- 3.5
  panel_scaled <- panel |>
    dplyr::mutate(
      production_t = .data$production_t * scale_k,
      area_ha = .data$area_ha * scale_k,
      weed_ag_dm_t = .data$weed_ag_dm_t * scale_k,
      residue_soil_dm_t = .data$residue_soil_dm_t * scale_k
    )

  for (rm in c("ensemble", "ipcc", "ratio")) {
    for (rtm in c("ensemble", "root_shoot", "reference")) {
      out1 <- panel |>
        whep::calculate_crop_npp(residue_method = rm, root_method = rtm) |>
        whep::calculate_npp_carbon_nitrogen()
      out_k <- panel_scaled |>
        whep::calculate_crop_npp(residue_method = rm, root_method = rtm) |>
        whep::calculate_npp_carbon_nitrogen()

      # Non-negativity and exact DM, N, C additive conservation.
      testthat::expect_true(all(out1$product_dm_t >= 0))
      testthat::expect_true(all(out1$residue_dm_t >= 0))
      testthat::expect_true(all(out1$root_dm_t >= 0))
      testthat::expect_equal(
        out1$crop_npp_dm_t,
        out1$product_dm_t + out1$residue_dm_t + out1$root_dm_t,
        tolerance = 1e-12
      )
      testthat::expect_equal(
        out1$crop_npp_n_t,
        out1$product_n_t + out1$residue_n_t + out1$root_n_t,
        tolerance = 1e-12
      )
      testthat::expect_equal(
        out1$crop_npp_c_t,
        out1$product_c_t + out1$residue_c_t + out1$root_c_t,
        tolerance = 1e-12
      )
      testthat::expect_equal(
        out1$weed_npp_dm_t,
        out1$weed_ag_dm_t + out1$weed_bg_dm_t,
        tolerance = 1e-12
      )
      testthat::expect_equal(
        out1$weed_npp_n_t,
        out1$weed_ag_n_t + out1$weed_bg_n_t,
        tolerance = 1e-12
      )
      testthat::expect_equal(
        out1$weed_npp_c_t,
        out1$weed_ag_c_t + out1$weed_bg_c_t,
        tolerance = 1e-12
      )
      testthat::expect_equal(
        out1$total_npp_dm_t,
        out1$crop_npp_dm_t + out1$weed_npp_dm_t,
        tolerance = 1e-12
      )
      testthat::expect_equal(
        out1$total_npp_n_t,
        out1$crop_npp_n_t + out1$weed_npp_n_t,
        tolerance = 1e-12
      )
      testthat::expect_equal(
        out1$total_npp_c_t,
        out1$crop_npp_c_t + out1$weed_npp_c_t,
        tolerance = 1e-12
      )
      testthat::expect_equal(
        out1$residue_fm_t * dm_frac,
        out1$residue_dm_t,
        tolerance = 1e-12
      )

      # Soil-residue N and C share equals soil-residue DM share where res > 0.
      pos_res <- out1$residue_dm_t > 0
      testthat::expect_equal(
        out1$residue_soil_n_t[pos_res] / out1$residue_n_t[pos_res],
        out1$residue_soil_dm_t[pos_res] / out1$residue_dm_t[pos_res],
        tolerance = 1e-12
      )
      testthat::expect_equal(
        out1$residue_soil_c_t[pos_res] / out1$residue_c_t[pos_res],
        out1$residue_soil_dm_t[pos_res] / out1$residue_dm_t[pos_res],
        tolerance = 1e-12
      )

      # Positive homogeneity: yield invariant; all extensive totals scale by k.
      testthat::expect_equal(
        out_k$yield_dm_t_ha,
        out1$yield_dm_t_ha,
        tolerance = 1e-12
      )
      for (col in c(
        "product_dm_t",
        "residue_dm_t",
        "root_dm_t",
        "crop_npp_dm_t",
        "total_npp_dm_t",
        "total_npp_n_t",
        "total_npp_c_t",
        "residue_fm_t"
      )) {
        testthat::expect_equal(
          out_k[[col]],
          out1[[col]] * scale_k,
          tolerance = 1e-11
        )
      }
    }
  }

  # Ensemble weight boundaries reduce identically to single-method endpoints.
  x_one <- tibble::tibble(
    item_prod_code = "15",
    production_t = 100,
    area_ha = 40
  )
  testthat::expect_equal(
    whep::calculate_crop_residues(
      x_one,
      weights = list(w_ipcc = 0)
    )$residue_dm_t,
    whep::calculate_crop_residues(x_one, method = "ratio")$residue_dm_t
  )
  testthat::expect_equal(
    whep::calculate_crop_residues(
      x_one,
      weights = list(w_ipcc = 1)
    )$residue_dm_t,
    whep::calculate_crop_residues(x_one, method = "ipcc")$residue_dm_t
  )
  rt_in <- tibble::tibble(
    item_prod_code = "15",
    product_dm_t = 87.9,
    residue_dm_t = 135.75,
    area_ha = 40
  )
  testthat::expect_equal(
    whep::calculate_crop_roots(rt_in, weights = list(w_ref = 0))$root_dm_t,
    whep::calculate_crop_roots(rt_in, method = "root_shoot")$root_dm_t
  )
  testthat::expect_equal(
    whep::calculate_crop_roots(rt_in, weights = list(w_ref = 1))$root_dm_t,
    whep::calculate_crop_roots(rt_in, method = "reference")$root_dm_t
  )

  # Out-of-range finite and infinite weights abort cleanly.
  for (bad_w in c(-0.01, 1.01, Inf, -Inf)) {
    testthat::expect_error(
      whep::calculate_crop_residues(x_one, weights = list(w_ipcc = bad_w)),
      class = "rlang_error"
    )
    testthat::expect_error(
      whep::calculate_crop_roots(rt_in, weights = list(w_ref = bad_w)),
      class = "rlang_error"
    )
  }

  # Root 3x rs_base cap binds when area-based reference dwarfs aerial biomass.
  x_low_aerial <- tibble::tibble(
    item_prod_code = "15",
    product_dm_t = 0.5,
    residue_dm_t = 0.5,
    area_ha = 100
  )
  rs_only <- whep::calculate_crop_roots(x_low_aerial, method = "root_shoot")
  ref_capped <- whep::calculate_crop_roots(x_low_aerial, method = "reference")
  ens_capped <- whep::calculate_crop_roots(x_low_aerial, method = "ensemble")
  testthat::expect_equal(ref_capped$root_dm_t, 3 * rs_only$root_dm_t)
  testthat::expect_equal(ens_capped$root_dm_t, 3 * rs_only$root_dm_t)
})

test_that("residue_anchor = 'cbs_anchored' anchors oil palm and sugarcane and guards error branches", {
  x <- tibble::tribble(
    ~item_prod_code, ~production_t, ~area_ha,
    "254",           83.09,         4.85,
    "156",           100,           2,
    "15",            100,           40
  )

  ens <- whep::calculate_crop_residues(x, residue_anchor = "ensemble")
  anc <- whep::calculate_crop_residues(x, residue_anchor = "cbs_anchored")

  testthat::expect_equal(anc$method_residue_anchor, rep("cbs_anchored", 3L))
  # Oil palm fruit: 60e6 / 83090935 t DM per t fresh fruit (Malaysia NBS 2013
  # over FAOSTAT 83,090,935 t fresh fruit bunches).
  testthat::expect_equal(
    anc$residue_dm_t[[1L]],
    83.09 * (60e6 / 83090935),
    tolerance = 1e-12
  )
  # Sugar cane: 0.14 t DM per t fresh stalk -> 14 t DM for 100 t.
  testthat::expect_equal(anc$residue_dm_t[[2L]], 14, tolerance = 1e-12)
  # Non-anchored crops stay identical to ensemble.
  testthat::expect_identical(anc$residue_dm_t[[3L]], ens$residue_dm_t[[3L]])
  testthat::expect_identical(anc$method_residue[[3L]], "ensemble")

  # calculate_crop_npp forwards residue_anchor and preserves additivity.
  npp_anc <- whep::calculate_crop_npp(x, residue_anchor = "cbs_anchored")
  testthat::expect_equal(npp_anc$residue_dm_t, anc$residue_dm_t)
  testthat::expect_equal(
    npp_anc$crop_npp_dm_t,
    npp_anc$product_dm_t + npp_anc$residue_dm_t + npp_anc$root_dm_t,
    tolerance = 1e-12
  )

  # Per-hectare oil palm anchor via mocked CBS default + zero-area abort.
  testthat::with_mocked_bindings(
    {
      ph <- whep::calculate_crop_residues(x, residue_anchor = "cbs_anchored")
      testthat::expect_equal(ph$residue_dm_t[[1L]], 60, tolerance = 1e-12)
      testthat::expect_identical(
        ph$method_residue[[1L]],
        "malaysia_nbs_per_hectare"
      )
      testthat::expect_error(
        whep::calculate_crop_residues(
          tibble::tibble(
            item_prod_code = "254",
            production_t = 50,
            area_ha = 0
          ),
          residue_anchor = "cbs_anchored"
        ),
        class = "whep_oil_palm_no_product"
      )
      testthat::expect_error(
        whep::calculate_crop_residues(
          tibble::tibble(
            item_prod_code = "254",
            production_t = 50,
            area_ha = NA_real_
          ),
          residue_anchor = "cbs_anchored"
        ),
        class = "whep_residue_anchor_no_product"
      )
    },
    .cbs_palm_residue_method = function() "per_hectare"
  )

  # Unsupported CBS anchor methods abort with whep_soil_residue_method.
  testthat::with_mocked_bindings(
    testthat::expect_error(
      whep::calculate_crop_residues(x, residue_anchor = "cbs_anchored"),
      class = "whep_soil_residue_method"
    ),
    .cbs_palm_residue_method = function() "unknown_palm_method"
  )
  testthat::with_mocked_bindings(
    testthat::expect_error(
      whep::calculate_crop_residues(x, residue_anchor = "cbs_anchored"),
      class = "whep_soil_residue_method"
    ),
    .cbs_cane_residue_method = function() "supplied"
  )

  # Invalid residue_anchor argument aborts via rlang::arg_match.
  testthat::expect_error(
    whep::calculate_crop_residues(x, residue_anchor = "none"),
    class = "rlang_error"
  )
})

test_that("crop NPP handles numeric codes, idempotency, NA years, computed potential, and aborts", {
  # Numeric item_prod_code matches character code bit-for-bit.
  x_num <- tibble::tibble(
    item_prod_code = c(15L, 56L),
    production_t = c(100, 150),
    area_ha = c(40, 30)
  )
  x_chr <- dplyr::mutate(
    x_num,
    item_prod_code = as.character(.data$item_prod_code)
  )
  testthat::expect_identical(
    whep::calculate_crop_npp(x_num),
    whep::calculate_crop_npp(x_chr)
  )

  # Pre-existing temp/coef columns on a tibble are stripped cleanly and
  # calculate_npp_carbon_nitrogen is idempotent on repeated application.
  x_dirty <- x_chr |>
    dplyr::mutate(crop_group = "Stale", slope_ag = 999, modern_share = 0.1)
  res_clean <- whep::calculate_crop_residues(x_chr)
  res_dirty <- whep::calculate_crop_residues(x_dirty)
  testthat::expect_identical(res_dirty, res_clean)
  testthat::expect_false(any(
    c("crop_group", "slope_ag", "modern_share") %in% names(res_dirty)
  ))

  cn_once <- whep::calculate_crop_npp(x_chr) |>
    dplyr::mutate(weed_ag_dm_t = c(5, 8)) |>
    whep::calculate_npp_carbon_nitrogen()
  cn_twice <- whep::calculate_npp_carbon_nitrogen(cn_once)
  testthat::expect_identical(cn_twice, cn_once)

  # NA and NaN production_t coerce to 0; NA year with region_hanpp stays
  # uncorrected without crashing even when all years are NA.
  x_na_prod <- tibble::tibble(
    item_prod_code = c("15", "15"),
    production_t = c(NA_real_, NaN),
    area_ha = c(40, 40)
  )
  out_na_prod <- whep::calculate_crop_residues(x_na_prod)
  testthat::expect_equal(out_na_prod$production_t, c(0, 0))
  testthat::expect_equal(out_na_prod$product_dm_t, c(0, 0))

  x_na_yr <- tibble::tibble(
    item_prod_code = "15",
    production_t = 100,
    area_ha = 40,
    year = NA_integer_,
    region_hanpp = "West Europe"
  )
  bare_15 <- whep::calculate_crop_residues(
    tibble::tibble(item_prod_code = "15", production_t = 100, area_ha = 40)
  )
  testthat::expect_equal(
    whep::calculate_crop_residues(x_na_yr)$residue_dm_t,
    bare_15$residue_dm_t
  )

  # calculate_crop_npp_components computes missing npp_potential_dm_t_ha via
  # potential$method and fills unmatched weed scaling via global mean when
  # .by = NULL (or NA_real_ if all rows are unmatched).
  x_comp <- tibble::tribble(
    ~item_prod_code, ~production_t, ~area_ha, ~year, ~temp_c, ~water_input_mm,
    "15",            100,           40,       2000L, 15,      700,
    "NOPE",          20,            10,       2000L, 15,      700
  ) |>
    whep::calculate_crop_npp()
  comp_miami <- suppressWarnings(whep::calculate_crop_npp_components(
    x_comp,
    .by = NULL,
    potential = list(method = "miami")
  ))
  testthat::expect_true(all(comp_miami$method_npp_potential == "miami"))
  testthat::expect_equal(
    comp_miami$weed_scaling[[2L]],
    comp_miami$weed_scaling[[1L]]
  )
  testthat::expect_equal(
    comp_miami$total_npp_dm_t,
    comp_miami$crop_npp_dm_t + comp_miami$weed_npp_dm_t,
    tolerance = 1e-12
  )

  # All-unmatched weed scaling with .by = NULL produces NA_real_, never NaN.
  x_unmatched <- x_comp[2L, ]
  comp_unm <- suppressWarnings(whep::calculate_crop_npp_components(
    x_unmatched,
    .by = NULL,
    potential = list(method = "miami")
  ))
  testthat::expect_true(is.na(comp_unm$weed_scaling))
  testthat::expect_false(is.nan(comp_unm$weed_scaling))
  testthat::expect_identical(comp_unm$method_weed_npp, "absent_zero")

  # Missing-column validation across exported functions.
  testthat::expect_error(
    whep::calculate_crop_roots(tibble::tibble(item_prod_code = "15")),
    "missing required"
  )
  testthat::expect_error(
    whep::calculate_crop_npp(tibble::tibble(item_prod_code = "15")),
    "missing required"
  )
  testthat::expect_error(
    whep::calculate_npp_carbon_nitrogen(tibble::tibble(item_prod_code = "15")),
    "missing required"
  )
  testthat::expect_error(
    whep::calculate_crop_npp_components(tibble::tibble(item_prod_code = "15")),
    "missing required"
  )

  # 0-row inputs across residues (with all optional cols), C/N, and components.
  z_res <- tibble::tibble(
    item_prod_code = character(),
    production_t = numeric(),
    area_ha = numeric(),
    water_regime = character(),
    year = integer(),
    region_hanpp = character()
  )
  out_zres <- whep::calculate_crop_residues(
    z_res,
    residue_anchor = "cbs_anchored"
  )
  testthat::expect_identical(nrow(out_zres), 0L)

  z_cn <- tibble::tibble(
    item_prod_code = character(),
    product_dm_t = numeric(),
    residue_dm_t = numeric(),
    root_dm_t = numeric(),
    weed_ag_dm_t = numeric(),
    residue_soil_dm_t = numeric()
  )
  out_zcn <- whep::calculate_npp_carbon_nitrogen(z_cn)
  testthat::expect_identical(nrow(out_zcn), 0L)
  testthat::expect_true(all(
    c("residue_soil_n_t", "residue_soil_c_t", "method_weed_npp") %in%
      names(out_zcn)
  ))

  out_zcomp <- suppressWarnings(whep::calculate_crop_npp_components(
    x_comp[0L, ],
    potential = list(method = "miami")
  ))
  testthat::expect_identical(nrow(out_zcomp), 0L)
})

test_that("crop NPP functions propagate restricted-input provenance", {
  r_tag <- tibble::tibble(data_access = "restricted")
  base_pub <- tibble::tribble(
    ~item_prod_code, ~production_t, ~area_ha, ~year, ~lon,  ~lat,   ~temp_c, ~water_input_mm, ~aet_mm,
    "15",            100,           40,       2000L, 0.25,  40.25,  15,      700,             500,
    "254",           83.09,         4.85,     2000L, 0.25,  40.25,  26,      2200,            1400,
    "156",           100,           2,        2000L, 0.25,  40.25,  24,      1500,            1100
  )
  base_r <- whep::whep_carry_access(base_pub, r_tag)

  testthat::local_mocked_bindings(
    read_lpjml_grass_productivity = function(...) {
      tibble::tibble(lon = 0.25, lat = 40.25, year = 2000L, grass_npp = 500)
    }
  )

  for (m in c("miami", "nceas", "rosenzweig", "lpjml")) {
    out_p <- whep::calculate_potential_npp(base_r, method = m)
    testthat::expect_identical(whep::whep_data_access(out_p), "restricted")
  }

  r_res <- whep::calculate_crop_residues(
    base_r,
    residue_anchor = "cbs_anchored"
  )
  r_rt <- whep::calculate_crop_roots(r_res)
  r_npp <- whep::calculate_crop_npp(base_r)
  r_cn <- whep::calculate_npp_carbon_nitrogen(r_npp)
  r_comp <- suppressWarnings(whep::calculate_crop_npp_components(
    r_npp,
    potential = list(method = "miami")
  ))

  for (obj in list(r_res, r_rt, r_npp, r_cn, r_comp)) {
    testthat::expect_identical(whep::whep_data_access(obj), "restricted")
    testthat::expect_error(
      whep::whep_assert_publishable(obj),
      class = "whep_restricted_publish"
    )
  }

  # Unmarked input stays publishable.
  pub_out <- whep::calculate_crop_npp(base_pub) |>
    whep::calculate_npp_carbon_nitrogen()
  testthat::expect_identical(whep::whep_data_access(pub_out), "unknown")
  testthat::expect_no_error(whep::whep_assert_publishable(pub_out))
})

# Mechanical bug regression tests (PR #2155 catalog) ---------------------------

test_that("crop NPP functions accept data.table inputs without crash, leak, or mutation", {
  base_tbl <- tibble::tribble(
    ~item_prod_code, ~production_t, ~area_ha, ~year, ~region_hanpp, ~lon, ~lat,  ~temp_c, ~water_input_mm, ~aet_mm, ~npp_potential_dm_t_ha, ~crop_group, ~rs_default, ~product_n_kgdm,
    "15",            100,           40,       2000L, "West Europe", 0.25, 40.25, 15,      700,             500,     6.0,                    "Stale",     99,          99,
    "NOPE",          20,            10,       2000L, "West Europe", 0.25, 40.25, 15,      700,             500,     6.0,                    "Stale",     99,          99
  )
  base_dt <- data.table::as.data.table(base_tbl)
  base_dt_snap <- data.table::copy(base_dt)

  testthat::local_mocked_bindings(
    read_lpjml_grass_productivity = function(...) {
      tibble::tibble(lon = 0.25, lat = 40.25, year = 2000L, grass_npp = 500)
    }
  )

  for (m in c("miami", "nceas", "rosenzweig", "lpjml")) {
    p_tbl <- whep::calculate_potential_npp(base_tbl, method = m)
    p_dt <- whep::calculate_potential_npp(base_dt, method = m)
    testthat::expect_identical(p_dt, p_tbl)
    testthat::expect_s3_class(p_dt, "tbl_df")
    testthat::expect_false(data.table::is.data.table(p_dt))
    testthat::expect_null(attr(p_dt, ".internal.selfref"))
  }

  res_tbl <- whep::calculate_crop_residues(base_tbl)
  res_dt <- whep::calculate_crop_residues(base_dt)
  testthat::expect_identical(res_dt, res_tbl)
  testthat::expect_false(data.table::is.data.table(res_dt))
  testthat::expect_null(attr(res_dt, ".internal.selfref"))

  rt_in_dt <- data.table::as.data.table(res_tbl)
  rt_in_dt[, rs_default := 99]
  rt_tbl <- whep::calculate_crop_roots(res_tbl)
  rt_dt <- whep::calculate_crop_roots(rt_in_dt)
  testthat::expect_identical(rt_dt, rt_tbl)
  testthat::expect_false(data.table::is.data.table(rt_dt))
  testthat::expect_null(attr(rt_dt, ".internal.selfref"))

  npp_tbl <- whep::calculate_crop_npp(base_tbl)
  npp_dt <- whep::calculate_crop_npp(base_dt)
  testthat::expect_identical(npp_dt, npp_tbl)
  testthat::expect_false(data.table::is.data.table(npp_dt))
  testthat::expect_null(attr(npp_dt, ".internal.selfref"))

  cn_in_dt <- data.table::as.data.table(npp_tbl)
  cn_in_dt[, product_n_kgdm := 99]
  cn_tbl <- whep::calculate_npp_carbon_nitrogen(npp_tbl)
  cn_dt <- whep::calculate_npp_carbon_nitrogen(cn_in_dt)
  testthat::expect_identical(cn_dt, cn_tbl)
  testthat::expect_false(data.table::is.data.table(cn_dt))
  testthat::expect_null(attr(cn_dt, ".internal.selfref"))

  comp_in_dt <- data.table::as.data.table(npp_tbl)
  comp_tbl <- suppressWarnings(whep::calculate_crop_npp_components(
    npp_tbl,
    .by = c("region_hanpp", "year")
  ))
  comp_dt <- suppressWarnings(whep::calculate_crop_npp_components(
    comp_in_dt,
    .by = c("region_hanpp", "year")
  ))
  testthat::expect_identical(comp_dt, comp_tbl)
  testthat::expect_false(data.table::is.data.table(comp_dt))
  testthat::expect_null(attr(comp_dt, ".internal.selfref"))

  # Restricted data.table preserves restricted provenance as whep_restricted_tbl.
  r_tag <- tibble::tibble(data_access = "restricted")
  r_dt <- whep::whep_carry_access(data.table::copy(base_dt), r_tag)
  r_out <- whep::calculate_crop_npp(r_dt)
  testthat::expect_identical(whep::whep_data_access(r_out), "restricted")
  testthat::expect_false(data.table::is.data.table(r_out))
  testthat::expect_null(attr(r_out, ".internal.selfref"))

  # Caller data.table is never mutated.
  testthat::expect_identical(base_dt, base_dt_snap)
})

test_that("crop NPP weight validators abort cleanly on NA, NaN, vector, and non-numeric inputs", {
  x_res <- tibble::tibble(
    item_prod_code = "15",
    production_t = 100,
    area_ha = 40
  )
  x_rt <- tibble::tibble(
    item_prod_code = "15",
    product_dm_t = 87.9,
    residue_dm_t = 135.75,
    area_ha = 40
  )

  bad_vals <- list(NA_real_, NA, NaN, c(0.2, 0.8), numeric(0), "0.5", TRUE)
  for (bw in bad_vals) {
    testthat::expect_error(
      whep::calculate_crop_residues(x_res, weights = list(w_ipcc = bw)),
      regexp = "w_ipcc",
      class = "rlang_error"
    )
    testthat::expect_error(
      whep::calculate_crop_roots(x_rt, weights = list(w_ref = bw)),
      regexp = "w_ref",
      class = "rlang_error"
    )
    testthat::expect_error(
      whep::calculate_crop_npp(x_res, weights = list(w_ipcc = bw, w_ref = 0.5)),
      regexp = "w_ipcc",
      class = "rlang_error"
    )
    testthat::expect_error(
      whep::calculate_crop_npp(x_res, weights = list(w_ipcc = 0.5, w_ref = bw)),
      regexp = "w_ref",
      class = "rlang_error"
    )
  }

  testthat::expect_error(
    whep::calculate_crop_residues(x_res, weights = 0.5),
    regexp = "weights",
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::calculate_crop_roots(x_rt, weights = 0.5),
    regexp = "weights",
    class = "rlang_error"
  )
})

test_that("calculate_potential_npp(method = 'lpjml') propagates restricted grass provenance", {
  x_pub <- tibble::tibble(lon = 0.25, lat = 40.25, year = 2000L)
  r_tag <- tibble::tibble(data_access = "restricted")

  # Marked restricted grass reader output.
  out_marked <- testthat::with_mocked_bindings(
    whep::calculate_potential_npp(x_pub, method = "lpjml"),
    read_lpjml_grass_productivity = function(...) {
      whep::whep_carry_access(
        tibble::tibble(lon = 0.25, lat = 40.25, year = 2000L, grass_npp = 500),
        r_tag
      )
    }
  )
  testthat::expect_identical(whep::whep_data_access(out_marked), "restricted")
  testthat::expect_error(
    whep::whep_assert_publishable(out_marked),
    class = "whep_restricted_publish"
  )

  # Plain tibble with data_access = "restricted" column before select().
  out_col <- testthat::with_mocked_bindings(
    whep::calculate_potential_npp(x_pub, method = "lpjml"),
    read_lpjml_grass_productivity = function(...) {
      tibble::tibble(
        lon = 0.25,
        lat = 40.25,
        year = 2000L,
        grass_npp = 500,
        data_access = "restricted"
      )
    }
  )
  testthat::expect_identical(whep::whep_data_access(out_col), "restricted")
  testthat::expect_error(
    whep::whep_assert_publishable(out_col),
    class = "whep_restricted_publish"
  )
})

test_that("negative and NA area_ha do not corrupt ensemble estimates or leak NA yields", {
  x_res <- tibble::tibble(
    item_prod_code = "15",
    production_t = 100,
    area_ha = c(0, -5, NA_real_)
  )
  ens_res <- whep::calculate_crop_residues(x_res, method = "ensemble")
  ipcc_res <- whep::calculate_crop_residues(x_res, method = "ipcc")
  ratio_res <- whep::calculate_crop_residues(x_res, method = "ratio")

  # yield_dm_t_ha is 0 (never NA) for zero, negative, and NA area_ha.
  testthat::expect_identical(ens_res$yield_dm_t_ha, c(0, 0, 0))
  # Negative area_ha does not drag down ensemble below 0.5 * (ipcc + ratio).
  testthat::expect_equal(
    ens_res$residue_dm_t[[2L]],
    ens_res$residue_dm_t[[1L]],
    tolerance = 1e-12
  )
  testthat::expect_equal(
    ens_res$residue_dm_t[[2L]],
    0.5 * ipcc_res$residue_dm_t[[2L]] + 0.5 * ratio_res$residue_dm_t[[2L]],
    tolerance = 1e-12
  )
  # NA area_ha falls back to ratio under ensemble and preserves NA in area_ha.
  testthat::expect_equal(
    ens_res$residue_dm_t[[3L]],
    ratio_res$residue_dm_t[[3L]],
    tolerance = 1e-12
  )
  testthat::expect_true(is.na(ens_res$area_ha[[3L]]))

  # Same ensemble non-corruption invariant for calculate_crop_roots().
  x_rt <- tibble::tibble(
    item_prod_code = "15",
    product_dm_t = 87.9,
    residue_dm_t = 135.75,
    area_ha = c(0, -5, NA_real_)
  )
  ens_rt <- whep::calculate_crop_roots(x_rt, method = "ensemble")
  rs_rt <- whep::calculate_crop_roots(x_rt, method = "root_shoot")
  ref_rt <- whep::calculate_crop_roots(x_rt, method = "reference")

  testthat::expect_equal(
    ens_rt$root_dm_t[[2L]],
    ens_rt$root_dm_t[[1L]],
    tolerance = 1e-12
  )
  testthat::expect_equal(
    ens_rt$root_dm_t[[2L]],
    0.5 * rs_rt$root_dm_t[[2L]] + 0.5 * ref_rt$root_dm_t[[2L]],
    tolerance = 1e-12
  )
  testthat::expect_equal(
    ens_rt$root_dm_t[[3L]],
    rs_rt$root_dm_t[[3L]],
    tolerance = 1e-12
  )
})

test_that("calculate_npp_carbon_nitrogen re-entry preserves absent_zero stamp", {
  base_no_weed <- tibble::tibble(
    item_prod_code = c("15", "56"),
    production_t = c(100, 200),
    area_ha = c(40, 60)
  ) |>
    whep::calculate_crop_npp()

  once <- whep::calculate_npp_carbon_nitrogen(base_no_weed)
  twice <- whep::calculate_npp_carbon_nitrogen(once)
  testthat::expect_identical(twice, once)
  testthat::expect_identical(
    twice$method_weed_npp,
    c("absent_zero", "absent_zero")
  )

  # Mixed supplied + absent_zero stays idempotent on re-entry.
  mix_once <- base_no_weed |>
    dplyr::mutate(weed_ag_dm_t = c(5, NA_real_)) |>
    whep::calculate_npp_carbon_nitrogen()
  mix_twice <- whep::calculate_npp_carbon_nitrogen(mix_once)
  testthat::expect_identical(mix_twice, mix_once)
  testthat::expect_identical(
    mix_twice$method_weed_npp,
    c("supplied", "absent_zero")
  )

  # Replacing absent_zero with a real positive weed mass updates to "supplied".
  supplied_later <- once |>
    dplyr::mutate(weed_ag_dm_t = c(4, 0)) |>
    whep::calculate_npp_carbon_nitrogen()
  testthat::expect_identical(
    supplied_later$method_weed_npp,
    c("supplied", "absent_zero")
  )
})

test_that("calculate_crop_npp and calculate_potential_npp validate names, columns, and domain", {
  # calculate_crop_npp reports its own name, not calculate_crop_residues.
  testthat::expect_error(
    whep::calculate_crop_npp(tibble::tibble(item_prod_code = "15")),
    regexp = "calculate_crop_npp: missing required",
    class = "rlang_error"
  )

  # Climate methods validate required columns via .crop_npp_validate.
  testthat::expect_error(
    whep::calculate_potential_npp(
      tibble::tibble(temp_c = 15),
      method = "miami"
    ),
    regexp = "calculate_potential_npp: missing required.*water_input_mm",
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::calculate_potential_npp(
      tibble::tibble(temp_c = 15),
      method = "nceas"
    ),
    regexp = "calculate_potential_npp: missing required.*water_input_mm",
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::calculate_potential_npp(
      tibble::tibble(temp_c = 15),
      method = "rosenzweig"
    ),
    regexp = "calculate_potential_npp: missing required.*aet_mm",
    class = "rlang_error"
  )

  # Negative aet_mm aborts cleanly without emitting base NaNs warning.
  testthat::expect_no_warning(
    testthat::expect_error(
      whep::calculate_potential_npp(
        tibble::tibble(aet_mm = -10),
        method = "rosenzweig"
      ),
      regexp = "aet_mm.*non-negative",
      class = "rlang_error"
    )
  )
})

test_that(".potential_npp_lpjml passes grazable = 1 explicitly to grass_access_shares", {
  seen <- new.env(parent = emptyenv())
  seen$grazable <- NULL
  seen$explicit <- FALSE

  testthat::local_mocked_bindings(
    read_lpjml_grass_productivity = function(...) {
      tibble::tibble(
        lon = -3.75,
        lat = 40.25,
        year = 2010L,
        grass_npp = 500
      )
    },
    grass_access_shares = function(
      aboveground = 0.46,
      grazable = 0.5,
      w_c_dm = 0.45
    ) {
      seen$explicit <- !missing(grazable)
      seen$grazable <- grazable
      list(aboveground = aboveground, grazable = grazable, w_c_dm = w_c_dm)
    },
    .package = "whep"
  )

  x <- tibble::tibble(lon = -3.75, lat = 40.25, year = 2010L)
  out <- whep::calculate_potential_npp(x, method = "lpjml")

  testthat::expect_true(seen$explicit)
  testthat::expect_identical(seen$grazable, 1)
  testthat::expect_equal(
    out$npp_potential_dm_t_ha,
    500 * 0.46 * 1 * 0.01 / 0.45,
    tolerance = 1e-12
  )
})

test_that("unmapped_root_n = 'uncorrected' keeps factor = 1 when n_input_kg_ha is NA (#2291)", {
  bio <- whep::whep_coef_table("bio_coefs")
  rs_711 <- bio$root_shoot_ratio[bio$item_prod_code == "711"]

  x_na <- tibble::tibble(
    item_prod_code = c("711", "711"),
    product_dm_t = c(50, 50),
    residue_dm_t = c(60, 60),
    area_ha = c(10, 10),
    n_input_kg_ha = c(NA_real_, 100)
  )
  bare <- whep::calculate_crop_roots(dplyr::select(x_na, -"n_input_kg_ha"))
  uncorr <- whep::calculate_crop_roots(x_na, unmapped_root_n = "uncorrected")

  testthat::expect_equal(uncorr$root_dm_t, bare$root_dm_t, tolerance = 1e-12)
  testthat::expect_equal(uncorr$root_dm_t, rep(110 * rs_711, 2L))
  testthat::expect_identical(
    uncorr$method_root_n_group,
    c("unmapped_uncorrected", "unmapped_uncorrected")
  )

  # Helper directly returns factor = 1 whenever s_val == 0 despite NA N input.
  n_res <- whep:::.cnwp_root_n_factor(
    x_na,
    crop_group = c(NA_character_, NA_character_),
    unmapped_root_n = "uncorrected"
  )
  testthat::expect_identical(n_res$factor, c(1, 1))

  # Mixed mapped (finite N) + unmapped (NA N): mapped keeps IPCC N response,
  # unmapped stays uncorrected rather than collapsing to 0.
  mixed <- tibble::tibble(
    item_prod_code = c("15", "711"),
    product_dm_t = c(50, 50),
    residue_dm_t = c(60, 60),
    area_ha = c(10, 10),
    n_input_kg_ha = c(0, NA_real_)
  )
  m_unc <- whep::calculate_crop_roots(mixed, unmapped_root_n = "uncorrected")
  m_fin <- whep::calculate_crop_roots(
    dplyr::mutate(mixed, n_input_kg_ha = c(0, 100)),
    unmapped_root_n = "uncorrected"
  )
  testthat::expect_equal(m_unc$root_dm_t, m_fin$root_dm_t, tolerance = 1e-12)
  testthat::expect_gt(m_unc$root_dm_t[[2L]], 0)

  # Zero-row tibble with n_input_kg_ha still returns empty double vector.
  out0 <- whep::calculate_crop_roots(
    x_na[0L, ],
    unmapped_root_n = "uncorrected"
  )
  testthat::expect_identical(nrow(out0), 0L)
  testthat::expect_identical(out0$root_dm_t, double())
})
