# Offline mathematical invariant, conservation, boundary, and abort tests for:
# - Crop-residue calculations (R/crop_npp.R, R/residue_base.R,
#   R/residue_destiny.R, R/residue_dry_matter.R, R/residue_bedding.R,
#   R/regime_residue.R, R/residue_2106_diag.R)
# - Smil (2001) synthetic-N backcasting (R/synthetic_n_backcast.R)
# - Pre-1961 panel backcast drivers (R/panel_drivers.R)
#
# Every test runs 100% offline on inline tibble::tribble() fixtures and shipped
# package data, with zero pins, zero rasters, and zero network calls.

# ---- Shared offline fixtures ------------------------------------------------

.cri_crop_prod <- function() {
  tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~unit,    ~value,
    2010L, "ESP-1800-2025", "15",            "tonnes", 1000,
    2010L, "ESP-1800-2025", "15",            "ha",     300,
    2010L, "ESP-1800-2025", "27",            "tonnes", 500,
    2010L, "ESP-1800-2025", "27",            "ha",     100,
    2010L, "RUS-1991-2014", "56",            "tonnes", 900,
    2010L, "RUS-1991-2014", "56",            "ha",     225,
    2010L, "ESP-1800-2025", "116",           "tonnes", 800,
    2010L, "ESP-1800-2025", "116",           "ha",     40,
    2010L, "ESP-1800-2025", "201",           "tonnes", 240,
    2010L, "ESP-1800-2025", "201",           "ha",     120,
    2010L, "BRA-1909-2025", "236",           "tonnes", 1200,
    2010L, "BRA-1909-2025", "236",           "ha",     400,
    2010L, "MYS-1965-2025", "254",           "tonnes", 2000,
    2010L, "MYS-1965-2025", "254",           "ha",     100,
    2010L, "BRA-1909-2025", "156",           "tonnes", 5000,
    2010L, "BRA-1909-2025", "156",           "ha",     80,
    2010L, "ESP-1800-2025", "388",           "tonnes", 600,
    2010L, "ESP-1800-2025", "388",           "ha",     20,
    2010L, "ESP-1800-2025", "515",           "tonnes", 400,
    2010L, "ESP-1800-2025", "515",           "ha",     25
  )
}

.cri_npp_input <- function() {
  tibble::tribble(
    ~item_prod_code, ~production_t, ~area_ha, ~year, ~region_hanpp,
    "15",            1000,          300,      2010L, "West Europe",
    "27",            600,           120,      2010L, "South and Central Asia",
    "56",            900,           180,      2010L, "North America and Oceania",
    "116",           800,           40,       2010L, "West Europe",
    "236",           1200,          400,      2010L, "Latin America and Caribbean",
    "156",           5000,          80,       2010L, "Latin America and Caribbean",
    "254",           2000,          100,      2010L, "South and Central Asia",
    "388",           600,           20,       2010L, "West Europe"
  )
}

.cri_destiny_input <- function() {
  tibble::tribble(
    ~year, ~item_prod_code, ~residue_dm_t, ~region_krausmann, ~region_un_sub,
    2010L, "15",            1000,          "Western Europe", "Southern Europe",
    2010L, "27",            800,           "Southern Asia", "Southern Asia",
    2010L, "56",            600,           "Central Asia and Russian Federation", "Eastern Europe",
    2010L, "116",           300,           "Western Europe", "Western Europe",
    2010L, "156",           1200,          "Latin America and the Caribbean", "Latin America and the Caribbean",
    2010L, "201",           200,           "Western Europe", "Southern Europe",
    2010L, "236",           500,           "Latin America and the Caribbean", "Latin America and the Caribbean",
    2010L, "27",            450,           "Southeastern Asia", "South-eastern Asia"
  )
}

.cri_smil_faostat <- function() {
  tidyr::expand_grid(
    year = 1961L:1965L,
    tibble::tribble(
      ~polity_code,    ~synthetic_n_t,
      "ESP-1800-2025", 1.56e6,
      "FRA-1919-2025", 4.68e6,
      "IND-1949-2025", 6.24e6,
      "BRA-1909-2025", 3.12e6
    )
  ) |>
    dplyr::bind_rows(tibble::tribble(
      ~year, ~polity_code,    ~synthetic_n_t,
      1970L, "ESP-1800-2025", 2.10e6,
      1970L, "FRA-1919-2025", 5.40e6,
      1980L, "IND-1949-2025", 9.80e6,
      1980L, "BRA-1909-2025", 4.50e6
    ))
}

.cri_smil_yearly <- function(smil_tbl = whep::smil_2001_synthetic_n_global) {
  yr_min <- min(as.integer(smil_tbl$year))
  yr_max <- max(as.integer(smil_tbl$year))
  all_yrs <- seq.int(yr_min, yr_max)
  g_t <- if ("global_t" %in% names(smil_tbl)) {
    as.numeric(smil_tbl$global_t)
  } else {
    as.numeric(smil_tbl$global_kt_n) * 1000
  }
  vals <- stats::approx(
    x = as.integer(smil_tbl$year),
    y = g_t,
    xout = all_yrs,
    rule = 2
  )$y
  tibble::tibble(year = all_yrs, global_t = vals)
}

.cri_driver_panel <- function(
  yrs = 1951L:1974L,
  pols = c("ESP-1800-2025", "FRA-1919-2025")
) {
  n_t <- length(yrs)
  t_idx <- seq_along(yrs) - 1L
  rows <- lapply(seq_along(pols), function(i) {
    crop <- (100 + 35 * i) * exp(0.006 * t_idx + 0.02 * sin(0.4 * t_idx + i))
    past <- (80 + 20 * i) * exp(0.003 * t_idx + 0.015 * cos(0.3 * t_idx + i))
    pop <- (200 + 50 * i) * exp(0.02 * t_idx)
    stock <- (60 + 15 * i) * exp(0.012 * t_idx + 0.02 * sin(0.25 * t_idx))
    yld <- (1.1 + 0.15 * i) * exp(0.01 * t_idx)
    val <- 2.0 * sqrt(crop * pop) * exp(0.005 * t_idx)
    anc <- rep(NA_real_, n_t)
    anc_pos <- unique(pmin(c(1L, 8L, 16L), n_t))
    anc[anc_pos] <- val[anc_pos]
    tibble::tibble(
      polity_code = rep(pols[[i]], n_t),
      year = as.integer(yrs),
      value = val,
      luh2_cropland = crop,
      luh2_pasture = past,
      population = pop,
      ruminant_heads = stock,
      yield_driver = yld,
      anchor_value = anc
    )
  })
  dplyr::bind_rows(rows)
}

# ---- 1. Crop-residue non-negativity, linearity, and DM consistency ----------

testthat::test_that("calculate_crop_residues obeys non-negativity, homogeneity, and convexity", {
  testthat::skip_if_not_installed("pointblank")

  x <- .cri_npp_input()
  scale_k <- 3.7
  x_joint <- dplyr::mutate(
    x,
    production_t = .data$production_t * scale_k,
    area_ha = .data$area_ha * scale_k
  )

  for (meth in c("ensemble", "ipcc", "ratio")) {
    for (anc in c("ensemble", "cbs_anchored")) {
      for (scope in c("core", "extended")) {
        base <- whep::calculate_crop_residues(
          x,
          method = meth,
          residue_anchor = anc,
          ipcc_crop_scope = scope
        )
        scaled <- whep::calculate_crop_residues(
          x_joint,
          method = meth,
          residue_anchor = anc,
          ipcc_crop_scope = scope
        )

        pointblank::expect_col_exists(
          base,
          columns = c(
            "product_dm_t",
            "yield_dm_t_ha",
            "residue_dm_t",
            "method_residue",
            "method_residue_anchor",
            "method_ipcc_crop_scope",
            "method_residue_group"
          )
        )
        pointblank::expect_col_vals_not_null(
          base,
          columns = c("product_dm_t", "yield_dm_t_ha", "residue_dm_t")
        )
        pointblank::expect_col_vals_gte(
          base,
          columns = c("product_dm_t", "yield_dm_t_ha", "residue_dm_t"),
          value = 0
        )

        # Joint scaling of production and area keeps yield invariant and
        # scales product_dm_t and residue_dm_t linearly by scale_k.
        testthat::expect_equal(
          scaled$yield_dm_t_ha,
          base$yield_dm_t_ha,
          tolerance = 1e-12
        )
        testthat::expect_equal(
          scaled$product_dm_t,
          base$product_dm_t * scale_k,
          tolerance = 1e-10
        )
        testthat::expect_equal(
          scaled$residue_dm_t,
          base$residue_dm_t * scale_k,
          tolerance = 1e-10
        )
      }
    }
  }

  # Strict linearity in production_t alone (fixed area_ha) for pure ratio
  # method and for per-product CBS anchors (sugar cane 156, oil palm 254).
  x_prod <- dplyr::mutate(x, production_t = .data$production_t * 2.4)
  ratio_base <- whep::calculate_crop_residues(x, method = "ratio")
  ratio_scaled <- whep::calculate_crop_residues(x_prod, method = "ratio")
  testthat::expect_equal(
    ratio_scaled$residue_dm_t,
    ratio_base$residue_dm_t * 2.4,
    tolerance = 1e-10
  )

  anc_base <- whep::calculate_crop_residues(
    x,
    method = "ensemble",
    residue_anchor = "cbs_anchored"
  )
  anc_scaled <- whep::calculate_crop_residues(
    x_prod,
    method = "ensemble",
    residue_anchor = "cbs_anchored"
  )
  is_anc <- x$item_prod_code %in% c("156", "254")
  testthat::expect_equal(
    anc_scaled$residue_dm_t[is_anc],
    anc_base$residue_dm_t[is_anc] * 2.4,
    tolerance = 1e-10
  )
  testthat::expect_equal(
    anc_base$residue_dm_t[x$item_prod_code == "156"],
    5000 * 0.14,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    anc_base$residue_dm_t[x$item_prod_code == "254"],
    2000 * (60e6 / 83090935),
    tolerance = 1e-10
  )

  # Exact convex combination in ensemble weight w_ipcc on IPCC-mapped crops.
  x_ipcc <- dplyr::filter(x, .data$item_prod_code %in% c("15", "27", "116"))
  r_ipcc <- whep::calculate_crop_residues(x_ipcc, method = "ipcc")
  r_ratio <- whep::calculate_crop_residues(x_ipcc, method = "ratio")
  for (w in c(0, 0.25, 0.5, 0.75, 1)) {
    r_ens <- whep::calculate_crop_residues(
      x_ipcc,
      method = "ensemble",
      weights = list(w_ipcc = w)
    )
    testthat::expect_equal(
      r_ens$residue_dm_t,
      w * r_ipcc$residue_dm_t + (1 - w) * r_ratio$residue_dm_t,
      tolerance = 1e-12
    )
  }

  # Monotonicity in production_t (fixed area_ha) across all 3 methods.
  for (meth in c("ensemble", "ipcc", "ratio")) {
    r_lo <- whep::calculate_crop_residues(x, method = meth)
    r_hi <- whep::calculate_crop_residues(x_prod, method = meth)
    testthat::expect_true(all(r_hi$residue_dm_t >= r_lo$residue_dm_t))
  }

  # Water-regime ordering: Maize (sensitivity 1.0) strictly decreases under
  # irrigation (Irrigated < Mixed < Rainfed), while Wheat (sensitivity 0)
  # stays invariant across water regimes for above-ground residue.
  x_reg <- tibble::tribble(
    ~item_prod_code, ~production_t, ~area_ha, ~water_regime,
    "56",            1000,          300,      "Rainfed",
    "56",            1000,          300,      "Mixed",
    "56",            1000,          300,      "Irrigated",
    "15",            1000,          300,      "Rainfed",
    "15",            1000,          300,      "Irrigated"
  )
  r_reg <- whep::calculate_crop_residues(x_reg, method = "ensemble")
  testthat::expect_lt(r_reg$residue_dm_t[[3L]], r_reg$residue_dm_t[[2L]])
  testthat::expect_lt(r_reg$residue_dm_t[[2L]], r_reg$residue_dm_t[[1L]])
  testthat::expect_equal(
    r_reg$residue_dm_t[[5L]],
    r_reg$residue_dm_t[[4L]],
    tolerance = 1e-12
  )

  # Zero-production and zero-area edge cases stay finite and non-negative.
  x_zero <- tibble::tribble(
    ~item_prod_code, ~production_t, ~area_ha,
    "15",            0,             0,
    "15",            0,             50,
    "15",            100,           0,
    "156",           0,             0
  )
  z_ratio <- whep::calculate_crop_residues(x_zero, method = "ratio")
  testthat::expect_true(all(is.finite(z_ratio$residue_dm_t)))
  testthat::expect_equal(z_ratio$residue_dm_t[c(1L, 2L, 4L)], c(0, 0, 0))
  testthat::expect_gt(z_ratio$residue_dm_t[[3L]], 0)

  z_ipcc <- whep::calculate_crop_residues(x_zero, method = "ipcc")
  testthat::expect_true(all(is.finite(z_ipcc$residue_dm_t)))
  testthat::expect_true(all(z_ipcc$residue_dm_t >= 0))
  testthat::expect_equal(z_ipcc$residue_dm_t[[1L]], 0)
  testthat::expect_equal(z_ipcc$residue_dm_t[[3L]], 0)

  # 0-row input preserves schema without error.
  z_empty <- whep::calculate_crop_residues(x[0L, ])
  testthat::expect_identical(nrow(z_empty), 0L)
  testthat::expect_true("residue_dm_t" %in% names(z_empty))
})

testthat::test_that("build_crop_residues enforces non-negativity, linearity, and DM identity", {
  testthat::skip_if_not_installed("pointblank")

  prod <- .cri_crop_prod()
  res <- whep::build_crop_residues(prod)

  pointblank::expect_col_exists(
    res,
    columns = c(
      "year",
      "polity_code",
      "reporting_polity_code",
      "item_cbs_code_crop",
      "item_cbs_code_residue",
      "value",
      "value_dm",
      "residue_kgdm_kgfm",
      "method_residue"
    )
  )
  pointblank::expect_col_vals_not_null(
    res,
    columns = c("value", "value_dm", "residue_kgdm_kgfm", "method_residue")
  )
  pointblank::expect_col_vals_gt(
    res,
    columns = c("value", "value_dm", "residue_kgdm_kgfm"),
    value = 0
  )
  pointblank::expect_col_vals_lte(res, columns = "residue_kgdm_kgfm", value = 1)
  pointblank::expect_col_vals_in_set(
    res,
    columns = "item_cbs_code_residue",
    set = c(2105L, 2106L, 2107L)
  )

  # Exact fresh-to-dry identity and biomass_coefs match across all methods.
  configs <- tibble::tribble(
    ~cereal,     ~palm,         ~non_cereal, ~other,
    "ipcc",      "per_product", "ipcc",      "ensemble",
    "ensemble",  "per_hectare", "ensemble",  "ratio",
    "ratio",     "per_product", "ratio",     "ratio",
    "wirsenius", "per_product", "ratio",     "ratio"
  )
  for (i in seq_len(nrow(configs))) {
    out <- whep::build_crop_residues(
      prod,
      cereal_residue = configs$cereal[[i]],
      oil_palm_residue = configs$palm[[i]],
      non_cereal_residue = configs$non_cereal[[i]],
      other_residue = configs$other[[i]]
    )
    testthat::expect_identical(nrow(out), 10L)
    testthat::expect_true(all(out$value > 0 & out$value_dm > 0))
    testthat::expect_true(all(out$value_dm <= out$value))
    testthat::expect_equal(
      out$value_dm,
      out$value * out$residue_kgdm_kgfm,
      tolerance = 1e-12
    )
    testthat::expect_true(all(
      out$residue_kgdm_kgfm > 0 & out$residue_kgdm_kgfm <= 1
    ))
  }

  # Exact single-crop DM fraction check against shipped biomass_coefs.
  palm_row <- dplyr::filter(res, .data$item_cbs_code_crop == 254L)
  cane_row <- dplyr::filter(res, .data$item_cbs_code_crop == 2536L)
  testthat::expect_equal(palm_row$residue_kgdm_kgfm, 0.396, tolerance = 1e-12)
  testthat::expect_equal(cane_row$residue_kgdm_kgfm, 0.48, tolerance = 1e-12)
  testthat::expect_equal(
    cane_row$value_dm,
    5000 * 0.14,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    cane_row$value,
    5000 * 0.14 / 0.48,
    tolerance = 1e-10
  )

  # Joint degree-1 scaling homogeneity (production and area scaled by 2.5):
  # fresh and dry residue scale by 2.5; residue_kgdm_kgfm is invariant.
  prod_25 <- dplyr::mutate(prod, value = .data$value * 2.5)
  res_25 <- whep::build_crop_residues(prod_25) |>
    dplyr::arrange(.data$polity_code, .data$item_cbs_code_crop)
  res_ord <- dplyr::arrange(res, .data$polity_code, .data$item_cbs_code_crop)
  testthat::expect_equal(res_25$value, res_ord$value * 2.5, tolerance = 1e-10)
  testthat::expect_equal(
    res_25$value_dm,
    res_ord$value_dm * 2.5,
    tolerance = 1e-10
  )
  testthat::expect_equal(
    res_25$residue_kgdm_kgfm,
    res_ord$residue_kgdm_kgfm,
    tolerance = 1e-12
  )

  # Pure production-linear configuration scales strictly with tonnes alone.
  prod_t3 <- dplyr::mutate(
    prod,
    value = dplyr::if_else(.data$unit == "tonnes", .data$value * 3, .data$value)
  )
  lin_1 <- whep::build_crop_residues(
    prod,
    cereal_residue = "wirsenius",
    oil_palm_residue = "per_product",
    non_cereal_residue = "ratio",
    sugar_cane_residue = "per_product",
    other_residue = "ratio"
  ) |>
    dplyr::arrange(.data$polity_code, .data$item_cbs_code_crop)
  lin_3 <- whep::build_crop_residues(
    prod_t3,
    cereal_residue = "wirsenius",
    oil_palm_residue = "per_product",
    non_cereal_residue = "ratio",
    sugar_cane_residue = "per_product",
    other_residue = "ratio"
  ) |>
    dplyr::arrange(.data$polity_code, .data$item_cbs_code_crop)
  testthat::expect_equal(lin_3$value, lin_1$value * 3, tolerance = 1e-10)
  testthat::expect_equal(lin_3$value_dm, lin_1$value_dm * 3, tolerance = 1e-10)

  # Oil palm per_hectare is invariant to tonnes and linear in ha.
  palm_1 <- dplyr::filter(prod, .data$item_prod_code == "254")
  palm_t5 <- dplyr::mutate(
    palm_1,
    value = dplyr::if_else(.data$unit == "tonnes", .data$value * 5, .data$value)
  )
  palm_ha2 <- dplyr::mutate(
    palm_1,
    value = dplyr::if_else(.data$unit == "ha", .data$value * 2, .data$value)
  )
  r_p1 <- whep::build_crop_residues(palm_1, oil_palm_residue = "per_hectare")
  r_pt5 <- whep::build_crop_residues(palm_t5, oil_palm_residue = "per_hectare")
  r_pha2 <- whep::build_crop_residues(
    palm_ha2,
    oil_palm_residue = "per_hectare"
  )
  testthat::expect_equal(r_pt5$value_dm, r_p1$value_dm, tolerance = 1e-12)
  testthat::expect_equal(r_pha2$value_dm, r_p1$value_dm * 2, tolerance = 1e-10)

  # Sugar cane supplied method preserves exact DM and FM conversion.
  cane_sup <- tibble::tribble(
    ~reporting_polity_code, ~year, ~residue_dm_t, ~source,
    "BRA-1909-2025",        2010L, 912.5,         "local_field_trial"
  )
  r_sup <- whep::build_crop_residues(
    dplyr::filter(prod, .data$item_prod_code == "156"),
    sugar_cane_residue = "supplied",
    sugar_cane_data = cane_sup
  )
  testthat::expect_equal(r_sup$value_dm, 912.5, tolerance = 1e-12)
  testthat::expect_equal(r_sup$value, 912.5 / 0.48, tolerance = 1e-10)
  testthat::expect_identical(
    r_sup$method_residue,
    "supplied_gross_dm:local_field_trial"
  )

  # Row-order permutation invariance.
  rev_res <- whep::build_crop_residues(prod[rev(seq_len(nrow(prod))), ]) |>
    dplyr::arrange(.data$polity_code, .data$item_cbs_code_crop)
  testthat::expect_equal(rev_res$value_dm, res_ord$value_dm, tolerance = 1e-12)
  testthat::expect_equal(rev_res$value, res_ord$value, tolerance = 1e-12)

  # Zero-production and 0-row inputs return canonical 0-row schema.
  empty_zero <- whep::build_crop_residues(dplyr::mutate(prod, value = 0))
  empty_0row <- whep::build_crop_residues(prod[0L, ])
  testthat::expect_identical(nrow(empty_zero), 0L)
  testthat::expect_identical(nrow(empty_0row), 0L)
  testthat::expect_identical(names(empty_zero), names(res))
  testthat::expect_identical(names(empty_0row), names(res))
})

testthat::test_that("crop NPP and C/N partitioning preserve DM/FM, additive, and C:N identities", {
  testthat::skip_if_not_installed("pointblank")

  x <- .cri_npp_input() |>
    dplyr::mutate(
      region_krausmann = "Western Europe",
      region_un_sub = "Southern Europe"
    )
  npp_cn <- x |>
    whep::calculate_crop_npp() |>
    whep::calculate_residue_destinies() |>
    whep::calculate_npp_carbon_nitrogen()

  pointblank::expect_col_vals_gte(
    npp_cn,
    columns = c(
      "product_dm_t",
      "residue_dm_t",
      "residue_fm_t",
      "root_dm_t",
      "crop_npp_dm_t",
      "total_npp_dm_t",
      "product_c_t",
      "residue_c_t",
      "root_c_t",
      "crop_npp_c_t",
      "residue_soil_c_t",
      "product_n_t",
      "residue_n_t",
      "root_n_t",
      "crop_npp_n_t",
      "residue_soil_n_t"
    ),
    value = 0
  )

  # Fresh-to-dry residue consistency against bio_coefs.
  bio <- whep::whep_coef_table("bio_coefs")
  res_kgdm <- bio$residue_dm_kgfm[match(
    npp_cn$item_prod_code,
    bio$item_prod_code
  )]
  testthat::expect_equal(
    npp_cn$residue_fm_t * res_kgdm,
    npp_cn$residue_dm_t,
    tolerance = 1e-10
  )
  testthat::expect_true(all(npp_cn$residue_dm_t <= npp_cn$residue_fm_t))

  # Additive NPP conservation across DM, C, and N.
  testthat::expect_equal(
    npp_cn$crop_npp_dm_t,
    npp_cn$product_dm_t + npp_cn$residue_dm_t + npp_cn$root_dm_t,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    npp_cn$crop_npp_c_t,
    npp_cn$product_c_t + npp_cn$residue_c_t + npp_cn$root_c_t,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    npp_cn$crop_npp_n_t,
    npp_cn$product_n_t + npp_cn$residue_n_t + npp_cn$root_n_t,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    npp_cn$total_npp_dm_t,
    npp_cn$crop_npp_dm_t + npp_cn$weed_npp_dm_t,
    tolerance = 1e-12
  )
  testthat::expect_true(all(npp_cn$method_weed_npp == "absent_zero"))

  # Soil-returned residue C and N stay <= gross residue and preserve C:N.
  testthat::expect_true(all(npp_cn$residue_soil_c_t <= npp_cn$residue_c_t))
  testthat::expect_true(all(npp_cn$residue_soil_n_t <= npp_cn$residue_n_t))
  has_soil <- npp_cn$residue_soil_n_t > 0
  testthat::expect_true(any(has_soil))
  testthat::expect_equal(
    npp_cn$residue_soil_c_t[has_soil] / npp_cn$residue_soil_n_t[has_soil],
    npp_cn$residue_c_t[has_soil] / npp_cn$residue_n_t[has_soil],
    tolerance = 1e-12
  )

  # Joint scaling homogeneity of degree 1 through the entire C/N chain.
  npp_cn_2 <- x |>
    dplyr::mutate(
      production_t = .data$production_t * 2,
      area_ha = .data$area_ha * 2
    ) |>
    whep::calculate_crop_npp() |>
    whep::calculate_residue_destinies() |>
    whep::calculate_npp_carbon_nitrogen()
  testthat::expect_equal(
    npp_cn_2$crop_npp_c_t,
    npp_cn$crop_npp_c_t * 2,
    tolerance = 1e-10
  )
  testthat::expect_equal(
    npp_cn_2$crop_npp_n_t,
    npp_cn$crop_npp_n_t * 2,
    tolerance = 1e-10
  )
  testthat::expect_equal(
    npp_cn_2$residue_fm_t,
    npp_cn$residue_fm_t * 2,
    tolerance = 1e-10
  )
})

# ---- 2. Destinies, bedding, DM origin tracing, 2106, and regime factors -----

testthat::test_that("calculate_residue_destinies conserves mass, non-negativity, and linearity", {
  testthat::skip_if_not_installed("pointblank")

  x <- .cri_destiny_input()
  combos <- tidyr::expand_grid(
    recovery = c("wirsenius", "legacy"),
    feed_share = c("wirsenius", "legacy"),
    bedding = c("wirsenius", "fraction")
  )

  for (i in seq_len(nrow(combos))) {
    bed_mode <- combos$bedding[[i]]
    bed_frac <- if (identical(bed_mode, "fraction")) 0.25 else 0
    out <- whep::calculate_residue_destinies(
      x,
      method = "recovery_regional",
      recovery = combos$recovery[[i]],
      feed_share = combos$feed_share[[i]],
      bedding = bed_mode,
      bedding_fraction = bed_frac
    )
    pointblank::expect_col_vals_gte(
      out,
      columns = c(
        "residue_feed_dm_t",
        "residue_bedding_dm_t",
        "residue_burn_dm_t",
        "residue_soil_dm_t"
      ),
      value = 0
    )
    # Exact 4-destiny partition identity.
    tot <- out$residue_feed_dm_t +
      out$residue_bedding_dm_t +
      out$residue_burn_dm_t +
      out$residue_soil_dm_t
    testthat::expect_equal(tot, x$residue_dm_t, tolerance = 1e-12)
    testthat::expect_true(all(out$residue_recovery_matched))
  }

  # Bedding carves ONLY from recovered non-feed residue: soil and feed never
  # move across bedding rules, and bedding + burn is invariant.
  d_wirs <- whep::calculate_residue_destinies(x, bedding = "wirsenius")
  d_f0 <- whep::calculate_residue_destinies(
    x,
    bedding = "fraction",
    bedding_fraction = 0
  )
  d_f4 <- whep::calculate_residue_destinies(
    x,
    bedding = "fraction",
    bedding_fraction = 0.4
  )
  d_f1 <- whep::calculate_residue_destinies(
    x,
    bedding = "fraction",
    bedding_fraction = 1
  )
  testthat::expect_equal(
    d_wirs$residue_soil_dm_t,
    d_f0$residue_soil_dm_t,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    d_wirs$residue_feed_dm_t,
    d_f0$residue_feed_dm_t,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    d_wirs$residue_bedding_dm_t + d_wirs$residue_burn_dm_t,
    d_f0$residue_burn_dm_t,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    d_f4$residue_soil_dm_t,
    d_f0$residue_soil_dm_t,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    d_f4$residue_bedding_dm_t,
    0.4 * d_f0$residue_burn_dm_t,
    tolerance = 1e-12
  )
  testthat::expect_equal(d_f1$residue_burn_dm_t, rep(0, nrow(x)))

  # Under wirsenius bedding, non-cereals bed identically 0.
  is_non_cereal <- !(x$item_prod_code %in% c("15", "27", "56"))
  testthat::expect_true(all(d_wirs$residue_bedding_dm_t[is_non_cereal] == 0))
  testthat::expect_true(all(d_wirs$residue_bedding_dm_t[!is_non_cereal] > 0))

  # Recovery variant ordering: wirsenius recovery >= legacy recovery everywhere,
  # so soil(wirsenius) <= soil(legacy).
  d_leg <- whep::calculate_residue_destinies(x, recovery = "legacy")
  testthat::expect_true(all(
    d_wirs$residue_soil_dm_t <= d_leg$residue_soil_dm_t + 1e-12
  ))

  # Exact degree-1 linearity in residue_dm_t.
  d_scaled <- whep::calculate_residue_destinies(
    dplyr::mutate(x, residue_dm_t = .data$residue_dm_t * 4.2)
  )
  for (col in c(
    "residue_feed_dm_t",
    "residue_bedding_dm_t",
    "residue_burn_dm_t",
    "residue_soil_dm_t"
  )) {
    testthat::expect_equal(
      d_scaled[[col]],
      d_wirs[[col]] * 4.2,
      tolerance = 1e-10
    )
  }

  # Shares method also preserves exact non-negativity and 4-way sum.
  d_shares <- suppressWarnings(
    whep::calculate_residue_destinies(
      x,
      method = "shares",
      bedding = "fraction",
      bedding_fraction = 0.2
    )
  )
  testthat::expect_equal(
    d_shares$residue_feed_dm_t +
      d_shares$residue_bedding_dm_t +
      d_shares$residue_burn_dm_t +
      d_shares$residue_soil_dm_t,
    x$residue_dm_t,
    tolerance = 1e-12
  )
  testthat::expect_true(all(d_shares$residue_soil_dm_t >= 0))

  # Zero-mass and 0-row edge cases.
  d_zero <- whep::calculate_residue_destinies(
    dplyr::mutate(x, residue_dm_t = 0)
  )
  testthat::expect_true(all(
    d_zero$residue_feed_dm_t == 0 &
      d_zero$residue_bedding_dm_t == 0 &
      d_zero$residue_burn_dm_t == 0 &
      d_zero$residue_soil_dm_t == 0
  ))
  d_empty <- whep::calculate_residue_destinies(x[0L, ])
  testthat::expect_identical(nrow(d_empty), 0L)
})

testthat::test_that("residue bedding supply and manure bedding conserve DM, C, and N", {
  testthat::skip_if_not_installed("pointblank")

  dest <- tibble::tribble(
    ~year, ~territory, ~item_prod_code, ~residue_dm_t, ~region_krausmann, ~region_un_sub,
    2020L, "203",      "15",            1000,          "Western Europe",  "Southern Europe",
    2020L, "203",      "56",            500,           "Western Europe",  "Southern Europe"
  ) |>
    whep::calculate_residue_destinies(bedding = "wirsenius")

  supply <- whep::build_residue_bedding_supply(dest)
  pointblank::expect_col_vals_gt(
    supply,
    columns = c("bedding_dm_t", "bedding_c_t", "bedding_n_t"),
    value = 0
  )
  testthat::expect_equal(
    supply$bedding_dm_t,
    sum(dest$residue_bedding_dm_t),
    tolerance = 1e-12
  )

  # Exact degree-1 linearity in residue_bedding_dm_t.
  supply_3 <- whep::build_residue_bedding_supply(
    dplyr::mutate(
      dest,
      residue_bedding_dm_t = .data$residue_bedding_dm_t * 3
    )
  )
  testthat::expect_equal(
    supply_3$bedding_dm_t,
    supply$bedding_dm_t * 3,
    tolerance = 1e-10
  )
  testthat::expect_equal(
    supply_3$bedding_c_t,
    supply$bedding_c_t * 3,
    tolerance = 1e-10
  )
  testthat::expect_equal(
    supply_3$bedding_n_t,
    supply$bedding_n_t * 3,
    tolerance = 1e-10
  )

  excr <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~livestock_category, ~n_excretion, ~c_excretion, ~vs_excretion,
    2020L, "203",      NA_character_,  "Cattle_milk",       100,          1000,         210
  )
  split_mms <- whep::split_manure_management(excr)

  for (mms_opt in c("ipcc_2019", "with_daily_spread")) {
    bedded <- whep::add_manure_bedding(
      split_mms,
      supply,
      options = list(mms_bedding = mms_opt)
    )
    pointblank::expect_col_vals_gte(
      bedded,
      columns = c("dm_bedding", "c_bedding", "n_bedding"),
      value = 0
    )
    testthat::expect_equal(
      sum(bedded$dm_bedding),
      supply$bedding_dm_t,
      tolerance = 1e-12
    )
    testthat::expect_equal(
      sum(bedded$c_bedding),
      supply$bedding_c_t,
      tolerance = 1e-12
    )
    testthat::expect_equal(
      sum(bedded$n_bedding),
      supply$bedding_n_t,
      tolerance = 1e-12
    )

    # Grazing and liquid systems NEVER receive bedding.
    non_litter <- bedded$mms_type %in%
      c("Pasture/Range/Paddock", "Liquid/Slurry", "Anaerobic Lagoon")
    testthat::expect_true(all(bedded$dm_bedding[non_litter] == 0))
    testthat::expect_true(all(bedded$n_bedding[non_litter] == 0))

    # C:N ratio on every bedded stream equals the supply C:N ratio.
    pos <- bedded$n_bedding > 0
    testthat::expect_true(any(pos))
    testthat::expect_equal(
      bedded$c_bedding[pos] / bedded$n_bedding[pos],
      rep(supply$bedding_c_t / supply$bedding_n_t, sum(pos)),
      tolerance = 1e-12
    )
  }

  # Explicit zero bedding passes cleanly with zero placed mass.
  zero_bed <- tibble::tibble(
    year = 2020L,
    territory = "203",
    bedding_dm_t = 0,
    bedding_c_t = 0,
    bedding_n_t = 0
  )
  bedded_0 <- whep::add_manure_bedding(split_mms, zero_bed)
  testthat::expect_true(all(
    bedded_0$dm_bedding == 0 &
      bedded_0$c_bedding == 0 &
      bedded_0$n_bedding == 0
  ))
})

testthat::test_that("origin residue DM tracing satisfies bounds, convexity, and scale invariance", {
  testthat::skip_if_not_installed("pointblank")

  prod <- .cri_crop_prod()
  res <- whep::build_crop_residues(prod)
  dom_kgdm <- whep:::.residue_feed_kgdm(res)

  pointblank::expect_col_vals_gt(
    dom_kgdm,
    columns = "residue_kgdm_kgfm",
    value = 0
  )
  pointblank::expect_col_vals_lte(
    dom_kgdm,
    columns = "residue_kgdm_kgfm",
    value = 1
  )

  # Scale invariance of .residue_feed_kgdm under uniform scaling of value and
  # value_dm.
  dom_scaled <- whep:::.residue_feed_kgdm(
    dplyr::mutate(
      res,
      value = .data$value * 7.3,
      value_dm = .data$value_dm * 7.3
    )
  )
  testthat::expect_equal(
    dom_scaled$residue_kgdm_kgfm,
    dom_kgdm$residue_kgdm_kgfm,
    tolerance = 1e-12
  )

  # Multi-regime origin tracing: domestic, direct import, 1-hop re-export,
  # mixed domestic+import, and unresolved 2-cycle (NGA <-> CHN).
  cbs <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~production, ~import, ~feed,
    2010L, "ESP-1800-2025", 2106L,          1000,        0,       400,
    2010L, "BRA-1909-2025", 2106L,          2000,        0,       800,
    2010L, "SGP-1965-2025", 2106L,          0,           500,     250,
    2010L, "MYS-1965-2025", 2106L,          0,           300,     150,
    2010L, "FRA-1919-2025", 2106L,          300,         700,     500
  )
  dom_tbl <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~residue_kgdm_kgfm,
    2010L, "ESP-1800-2025", 2106L,          0.20,
    2010L, "BRA-1909-2025", 2106L,          0.48,
    2010L, "FRA-1919-2025", 2106L,          0.80
  )
  bilat <- tibble::tribble(
    ~year, ~item_cbs_code, ~from_polity_code, ~to_polity_code, ~value,
    2010L, 2106L,          "ESP-1800-2025",   "SGP-1965-2025", 200,
    2010L, 2106L,          "BRA-1909-2025",   "SGP-1965-2025", 300,
    2010L, 2106L,          "SGP-1965-2025",   "MYS-1965-2025", 300,
    2010L, 2106L,          "ESP-1800-2025",   "FRA-1919-2025", 700
  )

  traced <- whep::build_origin_residue_kgdm(
    cbs,
    dom_tbl,
    bilateral_trade = bilat,
    unresolved_policy = "abort"
  )
  pointblank::expect_col_vals_gt(
    traced,
    columns = "residue_kgdm_kgfm",
    value = 0
  )
  pointblank::expect_col_vals_lte(
    traced,
    columns = "residue_kgdm_kgfm",
    value = 1
  )
  pointblank::expect_col_vals_between(
    traced,
    columns = c("domestic_share", "import_share"),
    left = 0,
    right = 1
  )

  # Supply-share conservation and fresh-to-dry feed conservation.
  testthat::expect_equal(
    traced$domestic_share + traced$import_share,
    rep(1, nrow(traced)),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    traced$feed_dm_t,
    traced$feed_fm_t * traced$residue_kgdm_kgfm,
    tolerance = 1e-12
  )
  testthat::expect_true(all(traced$feed_dm_t <= traced$feed_fm_t))

  # 1-hop re-export (MYS <- SGP <- {ESP, BRA}) equals SGP's direct mix.
  sgp <- dplyr::filter(traced, .data$polity_code == "SGP-1965-2025")
  mys <- dplyr::filter(traced, .data$polity_code == "MYS-1965-2025")
  fra <- dplyr::filter(traced, .data$polity_code == "FRA-1919-2025")
  expected_sgp <- (200 * 0.20 + 300 * 0.48) / 500
  testthat::expect_equal(
    sgp$residue_kgdm_kgfm,
    expected_sgp,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    mys$residue_kgdm_kgfm,
    expected_sgp,
    tolerance = 1e-12
  )
  testthat::expect_identical(mys$method_residue_dm, "import_origin_mix")
  testthat::expect_equal(mys$bilateral_reexport_t, 300, tolerance = 1e-12)

  # Mixed supply convex-hull and exact linear blend.
  testthat::expect_identical(fra$method_residue_dm, "mixed_origin_mix")
  testthat::expect_gte(
    fra$residue_kgdm_kgfm,
    min(fra$domestic_kgdm_kgfm, fra$import_kgdm_kgfm)
  )
  testthat::expect_lte(
    fra$residue_kgdm_kgfm,
    max(fra$domestic_kgdm_kgfm, fra$import_kgdm_kgfm)
  )
  testthat::expect_equal(
    fra$residue_kgdm_kgfm,
    0.3 * 0.80 + 0.7 * 0.20,
    tolerance = 1e-12
  )

  # Degree-0 scale invariance of ratios and degree-1 scaling of feed_dm_t.
  traced_5 <- whep::build_origin_residue_kgdm(
    dplyr::mutate(
      cbs,
      production = .data$production * 5.1,
      import = .data$import * 5.1,
      feed = .data$feed * 5.1
    ),
    dom_tbl,
    bilateral_trade = dplyr::mutate(bilat, value = .data$value * 5.1),
    unresolved_policy = "abort"
  )
  testthat::expect_equal(
    traced_5$residue_kgdm_kgfm,
    traced$residue_kgdm_kgfm,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    traced_5$domestic_share,
    traced$domestic_share,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    traced_5$feed_dm_t,
    traced$feed_dm_t * 5.1,
    tolerance = 1e-10
  )

  # Non-producer bilateral cycle terminates cleanly without resolving.
  cbs_cyc <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~production, ~import, ~feed,
    2010L, "NGA-1961-2025", 2106L,          0,           100,     50,
    2010L, "CHN-1950-2025", 2106L,          0,           100,     50
  )
  bilat_cyc <- tibble::tribble(
    ~year, ~item_cbs_code, ~from_polity_code, ~to_polity_code, ~value,
    2010L, 2106L,          "NGA-1961-2025",   "CHN-1950-2025", 100,
    2010L, 2106L,          "CHN-1950-2025",   "NGA-1961-2025", 100
  )
  cyc_na <- whep::build_origin_residue_kgdm(
    cbs_cyc,
    dom_tbl,
    bilateral_trade = bilat_cyc,
    unresolved_policy = "na"
  )
  testthat::expect_true(all(is.na(cyc_na$residue_kgdm_kgfm)))
  testthat::expect_true(all(cyc_na$method_residue_dm == "unresolved_na"))

  # 0-row CBS and 0-row residues return canonical empty schemas.
  testthat::expect_identical(
    nrow(whep::build_origin_residue_kgdm(cbs[0L, ], dom_tbl)),
    0L
  )
  testthat::expect_identical(nrow(whep:::.residue_feed_kgdm(res[0L, ])), 0L)
})

testthat::test_that("2106 diagnostics and regime factors obey partition and affine invariants", {
  testthat::skip_if_not_installed("pointblank")

  # Shipped 2106 crop classification covers 100% of herbaceous 2106 crops.
  testthat::expect_no_error(whep:::.check_residue_2106_classes())

  prod <- .cri_crop_prod()
  res <- whep::build_crop_residues(prod)
  sh <- whep:::.residue_2106_feed_shares(res)
  dg <- whep:::.diagnose_residue_2106(res)

  pointblank::expect_col_vals_gte(
    sh,
    columns = c(
      "gross_dm_t",
      "gross_fibrous_dm_t",
      "gross_non_fibrous_dm_t",
      "recovered_dm_t",
      "soil_dm_t",
      "other_uses_dm_t",
      "feed_dm_t",
      "avail_feed_dm_t"
    ),
    value = 0
  )

  # Exact mass-balance and fibrous/non-fibrous partition identities.
  testthat::expect_equal(
    sh$recovered_dm_t + sh$soil_dm_t,
    sh$gross_dm_t,
    tolerance = 1e-10
  )
  testthat::expect_equal(
    sh$feed_dm_t + sh$other_uses_dm_t,
    sh$recovered_dm_t,
    tolerance = 1e-10
  )
  testthat::expect_equal(
    sh$gross_fibrous_dm_t +
      sh$gross_non_fibrous_dm_t +
      sh$gross_unclassified_dm_t,
    sh$gross_dm_t,
    tolerance = 1e-10
  )
  testthat::expect_equal(
    sh$feed_fibrous_dm_t +
      sh$feed_non_fibrous_dm_t +
      sh$feed_unclassified_dm_t,
    sh$feed_dm_t,
    tolerance = 1e-10
  )
  testthat::expect_true(all(sh$avail_feed_dm_t <= sh$feed_dm_t + 1e-12))

  # Annual diagnostic shares sum identically to 1.
  testthat::expect_equal(sum(dg$gross_share), 1, tolerance = 1e-12)
  testthat::expect_equal(sum(dg$feed_share), 1, tolerance = 1e-12)
  testthat::expect_equal(
    sum(dg$gross_dm_t),
    sum(sh$gross_dm_t),
    tolerance = 1e-10
  )

  # 0-row empty behavior.
  testthat::expect_identical(
    nrow(whep:::.residue_2106_feed_shares(res[0L, ])),
    0L
  )
  testthat::expect_identical(
    nrow(whep:::.diagnose_residue_2106(res[0L, ])),
    0L
  )

  # Regime part yields: exact area-weighted mean yield conservation.
  y_mean <- c(3.0, 5.5, 2.2)
  irr_s <- c(0.0, 0.35, 1.0)
  ratios <- c(1.0, 1.6, 2.1)
  py <- whep:::.rr_part_yields(y_mean, irr_s, ratios)
  testthat::expect_equal(
    (1 - irr_s) * py$rainfed + irr_s * py$irrigated,
    y_mean,
    tolerance = 1e-12
  )
  testthat::expect_equal(py$irrigated / py$rainfed, ratios, tolerance = 1e-12)
  testthat::expect_equal(py$rainfed[[1L]], y_mean[[1L]], tolerance = 1e-12)

  # Regime part factors: identity at ratio == 1 (rainfed), affine conservation
  # across rainfed yield split, irrigated root reduction on wheat (15,
  # residue sensitivity 0), and irrigated residue + root reduction on maize
  # (56, residue sensitivity 1.0).
  s_wt <- 0.4
  py_w <- whep:::.rr_part_yields(4.0, s_wt, 1.8)
  parts_aff <- tibble::tribble(
    ~item_prod_code, ~polity_code,    ~year, ~yield_mean, ~yield_part,         ~water_regime,
    "15",            "ESP-1800-2025", 2010L, 4.0,         4.0,                 "rainfed",
    "15",            "ESP-1800-2025", 2010L, 4.0,         py_w$rainfed[[1]],   "rainfed",
    "15",            "ESP-1800-2025", 2010L, 4.0,         py_w$irrigated[[1]], "rainfed",
    "15",            "ESP-1800-2025", 2010L, 4.0,         4.0,                 "irrigated",
    "56",            "ESP-1800-2025", 2010L, 5.0,         5.0,                 "rainfed",
    "56",            "ESP-1800-2025", 2010L, 5.0,         5.0,                 "irrigated"
  )
  fac <- whep:::.rr_part_factors(parts_aff)
  testthat::expect_true(all(fac$residue_factor > 0 & fac$root_factor > 0))
  testthat::expect_equal(fac$residue_factor[[1L]], 1, tolerance = 1e-12)
  testthat::expect_equal(fac$root_factor[[1L]], 1, tolerance = 1e-12)
  testthat::expect_equal(
    (1 - s_wt) * fac$residue_factor[[2L]] + s_wt * fac$residue_factor[[3L]],
    1,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    fac$residue_factor[[4L]],
    fac$residue_factor[[1L]],
    tolerance = 1e-12
  )
  testthat::expect_lt(fac$root_factor[[4L]], fac$root_factor[[1L]])
  testthat::expect_lt(fac$residue_factor[[6L]], fac$residue_factor[[5L]])
  testthat::expect_lt(fac$root_factor[[6L]], fac$root_factor[[5L]])

  # 0-row regime parts returns empty tibble.
  fac_0 <- whep:::.rr_part_factors(parts_aff[0L, ])
  testthat::expect_identical(nrow(fac_0), 0L)
  testthat::expect_identical(names(fac_0), c("residue_factor", "root_factor"))
})

# ---- 3. Smil (2001) synthetic-N backcasting invariants ----------------------

testthat::test_that("backcast_synthetic_n_smil conserves Smil global N and obeys scaling laws", {
  testthat::skip_if_not_installed("pointblank")

  faostat <- .cri_smil_faostat()
  smil_ref <- .cri_smil_yearly()

  # Full span covering pre-1913, 1913-1960 backcast, and post-1960 observed.
  req_yrs <- c(1850L, 1900L, 1912L, 1913L:1960L, 1961L, 1970L, 1980L)
  out_smil <- whep::backcast_synthetic_n_smil(
    faostat_synth = faostat,
    years = req_yrs,
    share_divisor = "smil_window"
  )

  pointblank::expect_col_exists(
    out_smil,
    columns = c(
      "year",
      "polity_code",
      "reporting_polity_code",
      "synthetic_n_t",
      "method_synthetic_n"
    )
  )
  pointblank::expect_col_vals_not_null(
    out_smil,
    columns = c("year", "polity_code", "synthetic_n_t", "method_synthetic_n")
  )
  pointblank::expect_col_vals_gte(
    out_smil,
    columns = "synthetic_n_t",
    value = 0
  )
  pointblank::expect_col_vals_in_set(
    out_smil,
    columns = "method_synthetic_n",
    set = c("zero_pre_haber_bosch", "smil_2001_backcast", "faostat")
  )

  # Regime partition: pre-1913 == 0; 1913-1960 > 0; >= 1961 exact FAOSTAT.
  pre <- dplyr::filter(out_smil, .data$year < 1913L)
  bc <- dplyr::filter(out_smil, .data$year >= 1913L, .data$year <= 1960L)
  obs <- dplyr::filter(out_smil, .data$year >= 1961L)
  testthat::expect_true(all(pre$synthetic_n_t == 0))
  testthat::expect_true(all(pre$method_synthetic_n == "zero_pre_haber_bosch"))
  testthat::expect_true(all(bc$synthetic_n_t > 0))
  testthat::expect_true(all(bc$method_synthetic_n == "smil_2001_backcast"))
  testthat::expect_true(all(obs$method_synthetic_n == "faostat"))

  # Exact Smil global N total conservation across ALL 48 years 1913:1960.
  annual_smil <- bc |>
    dplyr::summarise(total_t = sum(.data$synthetic_n_t), .by = "year") |>
    dplyr::inner_join(smil_ref, by = "year")
  testthat::expect_identical(nrow(annual_smil), 48L)
  testthat::expect_lt(
    max(abs(annual_smil$total_t - annual_smil$global_t)),
    1e-8
  )

  # Constant polity shares across all 48 backcast years (10%, 30%, 40%, 20%).
  shares_yr <- bc |>
    dplyr::mutate(
      yr_tot = sum(.data$synthetic_n_t),
      share = .data$synthetic_n_t / .data$yr_tot,
      .by = "year"
    ) |>
    dplyr::summarise(
      min_sh = min(.data$share),
      max_sh = max(.data$share),
      .by = "polity_code"
    ) |>
    dplyr::arrange(.data$polity_code)
  testthat::expect_equal(
    shares_yr$min_sh,
    c(0.2, 0.1, 0.3, 0.4),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    shares_yr$max_sh,
    c(0.2, 0.1, 0.3, 0.4),
    tolerance = 1e-12
  )

  # Partial agricultural share (95% of Smil): smil_window keeps exact 0.95
  # global ratio in every year, while faostat_window closes to 100% of Smil.
  fao_95 <- dplyr::mutate(faostat, synthetic_n_t = .data$synthetic_n_t * 0.95)
  bc_smil_95 <- whep::backcast_synthetic_n_smil(
    fao_95,
    years = 1913L:1960L,
    share_divisor = "smil_window"
  )
  bc_fao_95 <- whep::backcast_synthetic_n_smil(
    fao_95,
    years = 1913L:1960L,
    share_divisor = "faostat_window"
  )
  ann_s95 <- bc_smil_95 |>
    dplyr::summarise(total_t = sum(.data$synthetic_n_t), .by = "year") |>
    dplyr::inner_join(smil_ref, by = "year")
  ann_f95 <- bc_fao_95 |>
    dplyr::summarise(total_t = sum(.data$synthetic_n_t), .by = "year") |>
    dplyr::inner_join(smil_ref, by = "year")
  testthat::expect_equal(
    ann_s95$total_t / ann_s95$global_t,
    rep(0.95, 48L),
    tolerance = 1e-12
  )
  testthat::expect_lt(max(abs(ann_f95$total_t - ann_f95$global_t)), 1e-8)

  # Exact dual homogeneity laws:
  # (a) Scaling FAOSTAT by k = 2.75: faostat_window is degree-0 invariant;
  #     smil_window is degree-1 homogeneous.
  fao_k <- dplyr::mutate(faostat, synthetic_n_t = .data$synthetic_n_t * 2.75)
  f_base <- whep::backcast_synthetic_n_smil(
    faostat,
    years = 1913L:1960L,
    share_divisor = "faostat_window"
  )
  f_k <- whep::backcast_synthetic_n_smil(
    fao_k,
    years = 1913L:1960L,
    share_divisor = "faostat_window"
  )
  s_k <- whep::backcast_synthetic_n_smil(
    fao_k,
    years = 1913L:1960L,
    share_divisor = "smil_window"
  )
  testthat::expect_equal(
    f_k$synthetic_n_t,
    f_base$synthetic_n_t,
    tolerance = 1e-9
  )
  testthat::expect_equal(
    s_k$synthetic_n_t,
    bc$synthetic_n_t * 2.75,
    tolerance = 1e-8
  )

  # (b) Scaling smil_global by c = 1.6: faostat_window scales by c;
  #     smil_window is degree-0 invariant (c cancels between numerator and
  #     anchor-window mean denominator).
  smil_c <- dplyr::mutate(
    whep::smil_2001_synthetic_n_global,
    global_kt_n = .data$global_kt_n * 1.6
  )
  f_c <- whep::backcast_synthetic_n_smil(
    faostat,
    years = 1913L:1960L,
    smil_global = smil_c,
    share_divisor = "faostat_window"
  )
  s_c <- whep::backcast_synthetic_n_smil(
    faostat,
    years = 1913L:1960L,
    smil_global = smil_c,
    share_divisor = "smil_window"
  )
  testthat::expect_equal(
    f_c$synthetic_n_t,
    f_base$synthetic_n_t * 1.6,
    tolerance = 1e-8
  )
  testthat::expect_equal(s_c$synthetic_n_t, bc$synthetic_n_t, tolerance = 1e-9)

  # Unit equivalence: global_t == 1000 * global_kt_n gives identical output.
  smil_t <- dplyr::transmute(
    whep::smil_2001_synthetic_n_global,
    year = .data$year,
    global_t = .data$global_kt_n * 1000
  )
  out_t <- whep::backcast_synthetic_n_smil(
    faostat,
    years = c(1913L, 1935L, 1950L, 1960L),
    smil_global = smil_t
  )
  out_kt <- whep::backcast_synthetic_n_smil(
    faostat,
    years = c(1913L, 1935L, 1950L, 1960L)
  )
  testthat::expect_identical(out_t, out_kt)

  # Row-order permutation invariance & zero-row-alongside-positive edge case.
  perm <- whep::backcast_synthetic_n_smil(
    faostat[rev(seq_len(nrow(faostat))), ],
    years = c(1910L, 1950L, 1961L)
  )
  ref_3 <- whep::backcast_synthetic_n_smil(
    faostat,
    years = c(1910L, 1950L, 1961L)
  )
  testthat::expect_identical(perm, ref_3)

  fao_with_zero <- dplyr::bind_rows(
    faostat,
    tibble::tibble(
      year = 1961L:1965L,
      polity_code = "SGP-1965-2025",
      synthetic_n_t = 0
    )
  )
  out_z <- whep::backcast_synthetic_n_smil(
    fao_with_zero,
    years = c(1950L, 1961L),
    share_divisor = "faostat_window"
  )
  testthat::expect_false(
    "SGP-1965-2025" %in% out_z$polity_code[out_z$year == 1950L]
  )
  testthat::expect_equal(
    sum(out_z$synthetic_n_t[out_z$year == 1950L]),
    3.7e6,
    tolerance = 1e-8
  )

  # Single-year custom smil_global constant anchor & example = TRUE contract.
  one_smil <- tibble::tibble(year = 1960L, global_t = 1000)
  out_one <- whep::backcast_synthetic_n_smil(
    tibble::tibble(
      year = 1960L,
      polity_code = "ESP-1800-2025",
      synthetic_n_t = 500
    ),
    years = c(1959L, 1960L),
    smil_global = one_smil,
    anchor_years = 1960L
  )
  testthat::expect_equal(
    out_one$synthetic_n_t[out_one$year == 1959L],
    0,
    tolerance = 0
  )
  testthat::expect_equal(
    out_one$synthetic_n_t[out_one$year == 1960L],
    500,
    tolerance = 0
  )

  ex <- whep::backcast_synthetic_n_smil(example = TRUE)
  testthat::expect_true(all(ex$synthetic_n_t >= 0))
})

# ---- 4. Panel backcast driver invariants (R/panel_drivers.R) ----------------

testthat::test_that("build_backcast_drivers satisfies positivity, scale invariance, and bounds", {
  testthat::skip_if_not_installed("pointblank")

  panel <- .cri_driver_panel()
  drv_l <- whep::build_backcast_drivers(
    panel,
    time_col = year,
    .by = "polity_code",
    options = list(ref_col = "value")
  )
  drv_w <- whep::build_backcast_drivers(
    panel,
    time_col = year,
    .by = "polity_code",
    options = list(ref_col = "value", format = "wide")
  )

  pointblank::expect_col_exists(
    drv_l,
    columns = c(
      "polity_code",
      "year",
      "candidate",
      "driver_value",
      "driver_sd_log",
      "driver_basis"
    )
  )
  pointblank::expect_col_vals_gt(drv_l, columns = "driver_value", value = 0)

  ht <- dplyr::filter(drv_l, .data$candidate == "hist_trend_model_var")
  det <- dplyr::filter(drv_l, .data$candidate != "hist_trend_model_var")
  pointblank::expect_col_vals_gte(ht, columns = "driver_sd_log", value = 0)
  testthat::expect_true(all(is.finite(ht$driver_sd_log)))
  testthat::expect_true(all(is.na(det$driver_sd_log)))

  # Long vs wide equivalence.
  for (cand in unique(drv_l$candidate)) {
    sub <- dplyr::filter(drv_l, .data$candidate == cand) |>
      dplyr::arrange(.data$polity_code, .data$year)
    testthat::expect_equal(drv_w[[cand]], sub$driver_value, tolerance = 1e-12)
  }

  # Exact log-difference scale invariance across all 5 candidates and exact
  # driver_sd_log invariance under independent covariate rescaling.
  panel_sc <- dplyr::mutate(
    panel,
    luh2_cropland = .data$luh2_cropland * 11.3,
    luh2_pasture = .data$luh2_pasture * 0.07,
    population = .data$population * 0.002,
    ruminant_heads = .data$ruminant_heads * 4.9,
    yield_driver = .data$yield_driver * 3.1,
    anchor_value = .data$anchor_value * 6.4,
    value = .data$value * 6.4
  )
  drv_sc <- whep::build_backcast_drivers(
    panel_sc,
    time_col = year,
    .by = "polity_code",
    options = list(ref_col = "value")
  )
  for (cand in unique(drv_l$candidate)) {
    for (pol in unique(panel$polity_code)) {
      a <- dplyr::filter(
        drv_l,
        .data$candidate == cand,
        .data$polity_code == pol
      ) |>
        dplyr::arrange(.data$year)
      b <- dplyr::filter(
        drv_sc,
        .data$candidate == cand,
        .data$polity_code == pol
      ) |>
        dplyr::arrange(.data$year)
      testthat::expect_equal(
        diff(log(a$driver_value)),
        diff(log(b$driver_value)),
        tolerance = 1e-10
      )
      if (identical(cand, "hist_trend_model_var")) {
        testthat::expect_equal(
          a$driver_sd_log,
          b$driver_sd_log,
          tolerance = 1e-10
        )
      }
    }
  }

  # Per-capita land: degree-1 joint homogeneity and convex geometric bounds
  # min(L, P) <= driver <= max(L, P) across pop_elasticity in [0, 1].
  p_ord <- dplyr::arrange(panel, .data$polity_code, .data$year)
  lo_lp <- pmin(p_ord$luh2_cropland, p_ord$population)
  hi_lp <- pmax(p_ord$luh2_cropland, p_ord$population)
  alphas <- c(0, 0.25, 0.5, 0.75, 1)
  pc_vals <- lapply(alphas, function(a) {
    whep::build_backcast_drivers(
      panel,
      .by = "polity_code",
      candidates = "per_capita_land",
      options = list(pop_elasticity = a, format = "wide")
    )$per_capita_land
  })
  for (v in pc_vals) {
    testthat::expect_true(all(v >= lo_lp - 1e-10 & v <= hi_lp + 1e-10))
  }
  # Since population > luh2_cropland everywhere in panel, strictly increasing
  # in alpha.
  for (j in seq_len(length(alphas) - 1L)) {
    testthat::expect_true(all(pc_vals[[j + 1L]] > pc_vals[[j]]))
  }

  # Joint degree-1 scaling of land and population scales per_capita_land by k.
  p_k <- dplyr::mutate(
    panel,
    luh2_cropland = .data$luh2_cropland * 3.3,
    population = .data$population * 3.3
  )
  pc_k <- whep::build_backcast_drivers(
    p_k,
    .by = "polity_code",
    candidates = "per_capita_land",
    options = list(pop_elasticity = 0.35, format = "wide")
  )$per_capita_land
  pc_1 <- whep::build_backcast_drivers(
    panel,
    .by = "polity_code",
    candidates = "per_capita_land",
    options = list(pop_elasticity = 0.35, format = "wide")
  )$per_capita_land
  testthat::expect_equal(pc_k, pc_1 * 3.3, tolerance = 1e-10)

  # Grazing driver: invariant to multiplying grazing_weights by any c > 0,
  # and grazing_yield_exp = 0 matches omitting yield_driver.
  g_w1 <- whep::build_backcast_drivers(
    panel,
    .by = "polity_code",
    candidates = "grazing_driver",
    options = list(
      grazing_weights = c(pasture = 0.5, stock = 0.3, population = 0.2),
      format = "wide"
    )
  )
  g_w4 <- whep::build_backcast_drivers(
    panel,
    .by = "polity_code",
    candidates = "grazing_driver",
    options = list(
      grazing_weights = c(pasture = 2.0, stock = 1.2, population = 0.8),
      format = "wide"
    )
  )
  testthat::expect_equal(
    g_w4$grazing_driver,
    g_w1$grazing_driver,
    tolerance = 1e-12
  )

  g_y0 <- whep::build_backcast_drivers(
    panel,
    .by = "polity_code",
    candidates = "grazing_driver",
    options = list(grazing_yield_exp = 0, format = "wide")
  )
  g_noy <- whep::build_backcast_drivers(
    dplyr::select(panel, -"yield_driver"),
    .by = "polity_code",
    candidates = "grazing_driver",
    options = list(format = "wide")
  )
  testthat::expect_equal(
    g_y0$grazing_driver,
    g_noy$grazing_driver,
    tolerance = 1e-12
  )

  # Anchor backcast: exact anchor reproduction under linear & monotone_cubic,
  # and log-ratio convexity between anchors under linear interpolation.
  for (im in c("linear", "monotone_cubic")) {
    anc_out <- whep::build_backcast_drivers(
      panel,
      .by = "polity_code",
      candidates = "anchor_backcast",
      options = list(anchor_interp = im, format = "wide")
    )
    hit <- is.finite(p_ord$anchor_value)
    testthat::expect_equal(
      anc_out$anchor_backcast[hit],
      p_ord$anchor_value[hit],
      tolerance = 1e-10
    )
    if (identical(im, "linear")) {
      esp_idx <- p_ord$polity_code == "ESP-1800-2025"
      log_r <- log(anc_out$anchor_backcast[esp_idx]) -
        log(p_ord$luh2_cropland[esp_idx])
      anc_r <- log_r[is.finite(p_ord$anchor_value[esp_idx])]
      testthat::expect_true(all(
        log_r >= min(anc_r) - 1e-12 & log_r <= max(anc_r) + 1e-12
      ))
    }
  }

  # hist_trend_model_var: driver_sd_log >= trend_prior_sd and monotonically
  # non-increasing toward the end of the series (covariate_trend_var mode).
  ht_cov <- whep::build_backcast_drivers(
    panel,
    .by = "polity_code",
    candidates = "hist_trend_model_var",
    options = list(trend_prior_sd = 0.03)
  ) |>
    dplyr::filter(.data$polity_code == "ESP-1800-2025") |>
    dplyr::arrange(.data$year)
  testthat::expect_true(all(ht_cov$driver_sd_log >= 0.03 - 1e-12))
  testthat::expect_true(all(diff(ht_cov$driver_sd_log) <= 1e-12))
  testthat::expect_gt(
    ht_cov$driver_sd_log[[1L]],
    ht_cov$driver_sd_log[[nrow(ht_cov)]]
  )

  # Row-order permutation invariance.
  drv_perm <- whep::build_backcast_drivers(
    panel[rev(seq_len(nrow(panel))), ],
    .by = "polity_code",
    options = list(ref_col = "value")
  )
  testthat::expect_equal(
    drv_perm$driver_value,
    drv_l$driver_value,
    tolerance = 1e-12
  )

  # Zero covariate values map to NA_real_ (strict positivity never violated),
  # and 0-row inputs return canonical 0-row tibbles in both long & wide mode.
  p_zero <- panel
  p_zero$luh2_cropland[[1L]] <- 0
  z_drv <- whep::build_backcast_drivers(
    p_zero,
    .by = "polity_code",
    candidates = c("luh2_baseline", "per_capita_land"),
    options = list(format = "wide")
  )
  testthat::expect_true(is.na(z_drv$luh2_baseline[[1L]]))
  testthat::expect_true(is.na(z_drv$per_capita_land[[1L]]))
  testthat::expect_true(all(z_drv$luh2_baseline[-1L] > 0))

  emp_l <- whep::build_backcast_drivers(panel[0L, ], .by = "polity_code")
  emp_w <- whep::build_backcast_drivers(
    panel[0L, ],
    .by = "polity_code",
    options = list(format = "wide")
  )
  testthat::expect_identical(nrow(emp_l), 0L)
  testthat::expect_identical(nrow(emp_w), 0L)
  testthat::expect_identical(names(emp_l), names(drv_l))
  testthat::expect_identical(names(emp_w), names(drv_w))
})

testthat::test_that("benchmark_driver_candidates satisfies delta-zero, anti-leakage, and schema", {
  testthat::skip_if_not_installed("pointblank")

  panel <- .cri_driver_panel()
  cands <- c("luh2_baseline", "per_capita_land", "hist_trend_model_var")
  bench <- whep::benchmark_driver_candidates(
    panel,
    value,
    .by = "polity_code",
    candidates = cands,
    options = list(scenarios = "backcast", backcast_len = 6L, seed = 7L)
  )

  testthat::expect_s3_class(bench, "whep_driver_benchmark")
  testthat::expect_setequal(
    names(bench),
    c(
      "summary",
      "by_distance",
      "horizon_caps",
      "delta_vs_baseline",
      "cell_errors"
    )
  )

  pointblank::expect_col_vals_gte(
    bench$summary,
    columns = c(
      "mean_mae_log",
      "med_mae_log",
      "med_mase",
      "mean_crps",
      "mean_width_log"
    ),
    value = 0
  )
  pointblank::expect_col_vals_between(
    bench$summary,
    columns = "coverage",
    left = 0,
    right = 1
  )
  pointblank::expect_col_vals_gt(
    bench$cell_errors,
    columns = c("truth", "estimate", "sd_log"),
    value = 0
  )
  pointblank::expect_col_vals_gte(
    bench$cell_errors,
    columns = "abs_log_err",
    value = 0
  )

  # Exact baseline delta == 0 invariant.
  base_d <- dplyr::filter(
    bench$delta_vs_baseline,
    .data$candidate == "luh2_baseline"
  )
  testthat::expect_identical(nrow(base_d), 1L)
  testthat::expect_equal(base_d$delta_mean_mae_log, 0, tolerance = 0)
  testthat::expect_equal(base_d$delta_med_mae_log, 0, tolerance = 0)
  testthat::expect_equal(base_d$delta_med_mase, 0, tolerance = 0)
  testthat::expect_equal(base_d$delta_mean_crps, 0, tolerance = 0)
  testthat::expect_identical(base_d$delta_horizon_cap, 0L)
  testthat::expect_equal(base_d$rel_mae_change_pct, 0, tolerance = 0)

  # Exact arithmetic consistency of delta_vs_baseline against summary.
  base_s <- dplyr::filter(bench$summary, .data$candidate == "luh2_baseline")
  joined <- dplyr::inner_join(
    bench$summary,
    bench$delta_vs_baseline,
    by = c("scenario", "candidate")
  )
  testthat::expect_equal(
    joined$delta_mean_mae_log,
    joined$mean_mae_log - base_s$mean_mae_log,
    tolerance = 1e-12
  )

  # Anti-leakage invariant for covariate-only candidates: perturbing masked
  # backcast target truth (first 6 years) leaves estimates and sd_log
  # bit-for-bit identical.
  panel_pert <- dplyr::mutate(
    panel,
    value = dplyr::if_else(.data$year <= 1956L, .data$value * 10, .data$value)
  )
  cov_cands <- c("luh2_baseline", "per_capita_land")
  bench_pert <- whep::benchmark_driver_candidates(
    panel_pert,
    value,
    .by = "polity_code",
    candidates = cov_cands,
    options = list(scenarios = "backcast", backcast_len = 6L, seed = 7L)
  )
  ce_orig <- dplyr::filter(
    bench$cell_errors,
    .data$candidate %in% cov_cands
  ) |>
    dplyr::arrange(.data$candidate, .data$polity_code, .data$year)
  ce_pert <- bench_pert$cell_errors |>
    dplyr::arrange(.data$candidate, .data$polity_code, .data$year)
  testthat::expect_equal(
    ce_pert$estimate,
    ce_orig$estimate,
    tolerance = 1e-12
  )
  testthat::expect_equal(ce_pert$sd_log, ce_orig$sd_log, tolerance = 1e-12)

  # Seed determinism: identical inputs and seed reproduce identical summary.
  bench_rep <- whep::benchmark_driver_candidates(
    panel,
    value,
    .by = "polity_code",
    candidates = cands,
    options = list(scenarios = "backcast", backcast_len = 6L, seed = 7L)
  )
  testthat::expect_equal(
    bench_rep$summary$mean_mae_log,
    bench$summary$mean_mae_log,
    tolerance = 1e-12
  )

  # 0-row input returns canonical empty benchmark structure.
  empty_b <- whep::benchmark_driver_candidates(
    panel[0L, ],
    value,
    .by = "polity_code",
    candidates = c("luh2_baseline", "per_capita_land")
  )
  testthat::expect_s3_class(empty_b, "whep_driver_benchmark")
  testthat::expect_identical(nrow(empty_b$summary), 0L)
  testthat::expect_identical(nrow(empty_b$cell_errors), 0L)
})

# ---- 5. Invalid-method, missing-column, and bad-value aborts ----------------

testthat::test_that("crop residue functions abort cleanly on invalid methods and bad schemas", {
  npp_x <- .cri_npp_input()
  prod_x <- .cri_crop_prod()
  dest_x <- .cri_destiny_input()

  # calculate_crop_residues(): invalid methods, weights, missing cols, regime.
  testthat::expect_error(
    whep::calculate_crop_residues(npp_x, method = "bogus"),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::calculate_crop_residues(npp_x, residue_anchor = "bogus"),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::calculate_crop_residues(npp_x, ipcc_crop_scope = "bogus"),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::calculate_crop_residues(npp_x, weights = list(w_ipcc = 1.5))
  )
  testthat::expect_error(
    whep::calculate_crop_residues(npp_x, weights = "not_a_list")
  )
  testthat::expect_error(
    whep::calculate_crop_residues(dplyr::select(npp_x, -"production_t"))
  )
  testthat::expect_error(
    whep::calculate_crop_residues(dplyr::select(npp_x, -"area_ha"))
  )
  testthat::expect_error(
    whep::calculate_crop_residues(dplyr::mutate(npp_x, water_regime = "Dry")),
    class = "whep_regime_label"
  )

  # build_crop_residues(): invalid methods, missing cols, non-finite, anchors.
  testthat::expect_error(
    whep::build_crop_residues(prod_x, cereal_residue = "bogus"),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::build_crop_residues(prod_x, oil_palm_residue = "bogus"),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::build_crop_residues(prod_x, non_cereal_residue = "bogus"),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::build_crop_residues(prod_x, sugar_cane_residue = "bogus"),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::build_crop_residues(prod_x, other_residue = "bogus"),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::build_crop_residues("not_a_df"),
    class = "whep_residue_missing_columns"
  )
  testthat::expect_error(
    whep::build_crop_residues(dplyr::select(prod_x, -"unit")),
    class = "whep_residue_missing_columns"
  )
  testthat::expect_error(
    whep::build_crop_residues(dplyr::select(prod_x, -"polity_code")),
    class = "whep_residue_missing_columns"
  )
  testthat::expect_error(
    whep::build_crop_residues(
      dplyr::mutate(
        prod_x,
        value = replace(.data$value, 1L, Inf)
      )
    ),
    class = "whep_residue_bad_value"
  )
  testthat::expect_error(
    whep::build_crop_residues(
      dplyr::filter(
        prod_x,
        .data$item_prod_code == "254",
        .data$unit == "tonnes"
      ),
      oil_palm_residue = "per_hectare"
    ),
    class = "whep_oil_palm_no_product"
  )
  cane_sup <- tibble::tibble(
    reporting_polity_code = "BRA-1909-2025",
    year = 2010L,
    residue_dm_t = 500,
    source = "trial"
  )
  testthat::expect_error(
    whep::build_crop_residues(
      prod_x,
      sugar_cane_residue = "per_product",
      sugar_cane_data = cane_sup
    ),
    class = "whep_cane_unused_data"
  )
  testthat::expect_error(
    whep::build_crop_residues(
      prod_x,
      sugar_cane_residue = "supplied",
      sugar_cane_data = dplyr::mutate(cane_sup, residue_dm_t = -5)
    ),
    class = "whep_cane_invalid_data"
  )
  testthat::expect_error(
    whep::build_crop_residues(
      prod_x,
      sugar_cane_residue = "supplied",
      sugar_cane_data = dplyr::mutate(cane_sup, year = 1999L)
    ),
    class = "whep_cane_missing_data"
  )

  # calculate_residue_destinies(): invalid methods, conflicts, missing cols.
  testthat::expect_error(
    whep::calculate_residue_destinies(dest_x, method = "bogus"),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::calculate_residue_destinies(dest_x, recovery = "bogus"),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::calculate_residue_destinies(dest_x, feed_share = "bogus"),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::calculate_residue_destinies(dest_x, bedding = "bogus"),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::calculate_residue_destinies(
      dest_x,
      bedding = "wirsenius",
      bedding_fraction = 0.1
    ),
    class = "whep_bedding_rule_conflict"
  )
  testthat::expect_error(
    whep::calculate_residue_destinies(
      dest_x,
      bedding = "fraction",
      bedding_fraction = 1.2
    )
  )
  testthat::expect_error(
    whep::calculate_residue_destinies(dplyr::select(dest_x, -"residue_dm_t"))
  )
  testthat::expect_error(
    whep::calculate_residue_destinies(
      dplyr::select(dest_x, -"region_un_sub")
    )
  )
  testthat::expect_error(
    whep::calculate_residue_destinies(
      dplyr::select(dest_x, -"year"),
      method = "shares"
    )
  )
  testthat::expect_error(
    whep::calculate_residue_destinies(
      dplyr::mutate(dest_x, residue_dm_t = "bad")
    ),
    class = "whep_invalid_residue_dm"
  )
  testthat::expect_error(
    whep::calculate_residue_destinies(
      dplyr::mutate(dest_x, region_krausmann = "Atlantis"),
      unmatched_recovery = "abort"
    ),
    class = "whep_unmatched_recovery"
  )

  # Bedding supply & manure bedding aborts (including zero-bedding guard).
  zero_bed_in <- tibble::tibble(
    year = 2020L,
    territory = "203",
    item_prod_code = "15",
    residue_bedding_dm_t = 0
  )
  testthat::expect_error(whep::build_residue_bedding_supply(zero_bed_in))
  testthat::expect_error(
    whep::build_residue_bedding_supply(dplyr::select(zero_bed_in, -"territory"))
  )
  testthat::expect_error(
    whep::build_residue_bedding_supply(
      dplyr::mutate(zero_bed_in, residue_bedding_dm_t = -1)
    )
  )
  excr <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~livestock_category, ~n_excretion, ~c_excretion, ~vs_excretion,
    2020L, "203",      NA_character_,  "Cattle_milk",       100,          1000,         210
  )
  sp <- whep::split_manure_management(excr)
  bed_ok <- tibble::tibble(
    year = 2020L,
    territory = "203",
    bedding_dm_t = 10,
    bedding_c_t = 4,
    bedding_n_t = 0.1
  )
  testthat::expect_error(
    whep::add_manure_bedding(sp, bed_ok, options = list(mms_bedding = "bogus")),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::add_manure_bedding(sp, dplyr::bind_rows(bed_ok, bed_ok)),
    class = "whep_bedding_duplicate_keys"
  )

  # build_origin_residue_kgdm() and .residue_feed_kgdm() aborts.
  cbs_ok <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~production, ~import, ~feed,
    2010L, "ESP-1800-2025", 2106L,          100,         0,       50
  )
  dom_ok <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~residue_kgdm_kgfm,
    2010L, "ESP-1800-2025", 2106L,          0.5
  )
  testthat::expect_error(
    whep::build_origin_residue_kgdm(
      cbs_ok,
      dom_ok,
      unresolved_policy = "bogus"
    ),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::build_origin_residue_kgdm(
      dplyr::select(cbs_ok, -"import"),
      dom_ok
    ),
    class = "whep_invalid_residue_supply"
  )
  testthat::expect_error(
    whep::build_origin_residue_kgdm(
      dplyr::mutate(cbs_ok, production = -10),
      dom_ok
    ),
    class = "whep_invalid_residue_supply"
  )
  testthat::expect_error(
    whep::build_origin_residue_kgdm(
      dplyr::bind_rows(cbs_ok, cbs_ok),
      dom_ok
    ),
    class = "whep_duplicate_residue_cbs"
  )
  testthat::expect_error(
    whep::build_origin_residue_kgdm(
      cbs_ok,
      dplyr::mutate(dom_ok, residue_kgdm_kgfm = 1.2)
    ),
    class = "whep_invalid_residue_kgdm"
  )
  testthat::expect_error(
    whep::build_origin_residue_kgdm(
      cbs_ok,
      dplyr::bind_rows(dom_ok, dom_ok)
    ),
    class = "whep_duplicate_residue_kgdm"
  )
  testthat::expect_error(
    whep::build_origin_residue_kgdm(
      cbs_ok,
      dom_ok[0L, ],
      unresolved_policy = "abort"
    ),
    class = "whep_unresolved_residue_dm"
  )
  testthat::expect_error(
    whep::build_origin_residue_kgdm(
      cbs_ok,
      dom_ok,
      bilateral_trade = tibble::tibble(
        year = 2010L,
        item_cbs_code = 2106L,
        from_polity_code = "ESP-1800-2025",
        to_polity_code = "FRA-1919-2025",
        value = -5
      )
    ),
    class = "whep_invalid_bilateral_trade"
  )
  res_ok <- whep::build_crop_residues(prod_x)
  testthat::expect_error(
    whep:::.residue_feed_kgdm(dplyr::select(res_ok, -"value_dm")),
    class = "whep_residue_no_dry_matter"
  )
  testthat::expect_error(
    whep:::.residue_feed_kgdm(
      dplyr::mutate(res_ok, value_dm = .data$value * 1.5)
    ),
    class = "whep_invalid_residue_kgdm"
  )

  # Regime residue and 2106 diagnostic aborts.
  testthat::expect_error(
    whep:::.rr_part_yields(4, 0.5, 0),
    class = "whep_regime_part_yield"
  )
  testthat::expect_error(
    whep:::.rr_part_yields(4, 1.2, 1.5),
    class = "whep_regime_part_yield"
  )
  testthat::expect_error(
    whep:::.rr_part_factors(
      tibble::tibble(item_prod_code = "15", year = 2010L)
    ),
    class = "whep_regime_schema"
  )
  testthat::expect_error(
    whep:::.diagnose_residue_2106(
      res_ok,
      classes = whep:::.residue_2106_crop_classes()[0L, ],
      unclassified = "abort"
    ),
    class = "whep_residue_2106_unclassified"
  )
})

testthat::test_that("synthetic N backcasting and panel drivers abort on invalid args and schemas", {
  faostat <- .cri_smil_faostat()

  # backcast_synthetic_n_smil(): invalid method, years, anchors, smil, input.
  testthat::expect_error(
    whep::backcast_synthetic_n_smil(faostat, share_divisor = "bogus"),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::backcast_synthetic_n_smil(faostat, years = 1950.25),
    class = "whep_synthetic_n_backcast_years"
  )
  testthat::expect_error(
    whep::backcast_synthetic_n_smil(faostat, years = integer()),
    class = "whep_synthetic_n_backcast_years"
  )
  testthat::expect_error(
    whep::backcast_synthetic_n_smil(faostat, anchor_years = c(1961, NA)),
    class = "whep_synthetic_n_backcast_anchor"
  )
  testthat::expect_error(
    whep::backcast_synthetic_n_smil(
      dplyr::mutate(faostat, synthetic_n_t = 0),
      years = 1950L
    ),
    class = "whep_synthetic_n_backcast_anchor"
  )
  testthat::expect_error(
    whep::backcast_synthetic_n_smil(
      faostat,
      years = 1950L,
      smil_global = tibble::tibble(year = 1950L)
    ),
    class = "whep_synthetic_n_backcast_smil"
  )
  testthat::expect_error(
    whep::backcast_synthetic_n_smil(
      faostat,
      years = 1950L,
      smil_global = tibble::tibble(
        year = c(1950L, 1950L),
        global_kt_n = c(1, 2)
      )
    ),
    class = "whep_synthetic_n_backcast_smil"
  )
  testthat::expect_error(
    whep::backcast_synthetic_n_smil(
      faostat,
      years = 1950L,
      smil_global = tibble::tibble(
        year = c(1950L, 1965L),
        global_kt_n = c(-1, 2)
      )
    ),
    class = "whep_synthetic_n_backcast_smil"
  )
  testthat::expect_error(
    whep::backcast_synthetic_n_smil(
      faostat,
      years = 1950L,
      smil_global = tibble::tibble(
        year = c(1913L, 1955L),
        global_kt_n = c(7, 6300)
      )
    ),
    class = "whep_synthetic_n_backcast_smil"
  )
  testthat::expect_error(
    whep::backcast_synthetic_n_smil("not_a_df", years = 1950L),
    class = "whep_synthetic_n_backcast_input"
  )
  testthat::expect_error(
    whep::backcast_synthetic_n_smil(
      dplyr::select(faostat, -"year"),
      years = 1950L
    ),
    class = "whep_synthetic_n_backcast_input"
  )
  testthat::expect_error(
    whep::backcast_synthetic_n_smil(
      dplyr::select(faostat, -"synthetic_n_t"),
      years = 1950L
    ),
    class = "whep_synthetic_n_backcast_input"
  )

  # build_backcast_drivers(): invalid candidates, options, schemas, values.
  panel <- .cri_driver_panel()
  testthat::expect_error(
    whep::build_backcast_drivers(panel, candidates = "bogus"),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::build_backcast_drivers(panel, candidates = character())
  )
  testthat::expect_error(
    whep::build_backcast_drivers(panel, options = list(domain = "bogus")),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::build_backcast_drivers(
      panel,
      options = list(anchor_interp = "bogus")
    ),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::build_backcast_drivers(panel, options = list(format = "bogus")),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::build_backcast_drivers(
      panel,
      options = list(pop_elasticity = 1.5)
    )
  )
  testthat::expect_error(
    whep::build_backcast_drivers(
      panel,
      options = list(trend_half_life = 0)
    )
  )
  testthat::expect_error(
    whep::build_backcast_drivers(
      panel,
      options = list(grazing_weights = c(pasture = 0, stock = 1))
    ),
    class = "whep_driver_input_error"
  )
  testthat::expect_error(
    whep::build_backcast_drivers(
      dplyr::select(panel, -"luh2_cropland"),
      candidates = "luh2_baseline"
    ),
    class = "whep_driver_input_error"
  )
  testthat::expect_error(
    whep::build_backcast_drivers(
      dplyr::select(panel, -"population"),
      candidates = "per_capita_land"
    ),
    class = "whep_driver_input_error"
  )
  testthat::expect_error(
    whep::build_backcast_drivers(
      dplyr::select(panel, -"polity_code"),
      .by = "polity_code",
      candidates = "luh2_baseline"
    ),
    class = "whep_driver_input_error"
  )
  testthat::expect_error(
    whep::build_backcast_drivers(
      dplyr::mutate(
        panel,
        luh2_cropland = replace(.data$luh2_cropland, 1L, -1)
      ),
      candidates = "luh2_baseline"
    ),
    class = "whep_driver_input_error"
  )
  testthat::expect_error(
    whep::build_backcast_drivers(
      dplyr::mutate(
        panel,
        luh2_cropland = replace(.data$luh2_cropland, 1L, Inf)
      ),
      candidates = "luh2_baseline"
    ),
    class = "whep_driver_input_error"
  )
  testthat::expect_error(
    whep::build_backcast_drivers(
      dplyr::bind_rows(panel, panel[1L, ]),
      candidates = "luh2_baseline"
    )
  )

  # benchmark_driver_candidates(): invalid base_method, baseline, drivers.
  testthat::expect_error(
    whep::benchmark_driver_candidates(
      panel,
      value,
      base_method = "bogus",
      candidates = "luh2_baseline"
    ),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::benchmark_driver_candidates(
      panel,
      value,
      candidates = "per_capita_land",
      options = list(baseline = "luh2_baseline")
    )
  )
  drv_sub <- whep::build_backcast_drivers(
    panel,
    candidates = "luh2_baseline"
  )
  testthat::expect_error(
    whep::benchmark_driver_candidates(
      panel,
      value,
      drivers = drv_sub,
      candidates = c("luh2_baseline", "per_capita_land")
    ),
    class = "whep_driver_input_error"
  )
})
