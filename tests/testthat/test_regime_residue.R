# Tests for R/regime_residue.R: residue and root of each regime part,
# re-evaluated from the package's residue and root model at the part's yield.

# Maize in Spain in 2010 at a national yield of 6 t/ha, split half irrigated
# with R = 1.5: Y_r = 6 / (0.5 + 0.5 * 1.5) = 4.8 and Y_i = 7.2 t/ha.
.rrs_maize_parts <- function() {
  tibble::tribble(
    ~item_prod_code, ~polity_code,    ~year, ~yield_mean, ~yield_part, ~water_regime,
    56L,             "ESP-1800-2025", 2010L, 6,           4.8,         "rainfed",
    56L,             "ESP-1800-2025", 2010L, 6,           7.2,         "irrigated"
  )
}

testthat::test_that("irrigated maize takes x0.9 on residue and x0.85 on root:shoot, by hand", {
  # The two irrigation terms the model applies, as the coefficient tables
  # state them.
  irr <- whep::whep_coef_table("irrigation_adj")
  testthat::expect_identical(
    irr$residue_ratio_factor[irr$water_regime == "Irrigated"],
    0.9
  )
  testthat::expect_identical(
    irr$rs_ratio_factor[irr$water_regime == "Irrigated"],
    0.85
  )
  sens <- whep::whep_coef_table("irr_residue_crop_adj")
  testthat::expect_equal(
    sens$irr_residue_sensitivity[sens$crop_group == "Maize"],
    1
  )
  out <- whep:::.rr_part_factors(.rrs_maize_parts())
  mean <- .rs_maize_by_hand(6)
  rainfed <- .rs_maize_by_hand(4.8)
  irrigated <- .rs_maize_by_hand(7.2, residue_factor = 0.9, rs_factor = 0.85)
  testthat::expect_equal(
    out$residue_factor,
    c(rainfed$residue, irrigated$residue) / mean$residue,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    out$root_factor,
    c(rainfed$root, irrigated$root) / mean$root,
    tolerance = 1e-12
  )
  # Proportional scaling would give the irrigated part Y_i / Y = 1.2 times
  # the crop's residue; the affine residue and the irrigation terms give it
  # less.
  testthat::expect_lt(out$residue_factor[2], 7.2 / 6)
  testthat::expect_lt(out$root_factor[2], 7.2 / 6)
})

testthat::test_that("a part at the crop's mean yield in rainfed regime has factor 1 exactly", {
  parts <- dplyr::mutate(
    .rrs_maize_parts(),
    yield_part = .data$yield_mean,
    water_regime = "rainfed"
  )
  out <- whep:::.rr_part_factors(parts)
  testthat::expect_identical(out$residue_factor, c(1, 1))
  testthat::expect_identical(out$root_factor, c(1, 1))
})

testthat::test_that("with the irrigation terms neutral, the parts' residue and root sum to the crop's", {
  .rs_neutral_irrigation()
  parts <- .rrs_maize_parts()
  out <- whep:::.rr_part_factors(parts)
  # Half the area in each part, so the area-weighted factors average to 1:
  # the model is affine in yield and the parts keep the crop's production.
  testthat::expect_lt(abs(mean(out$residue_factor) - 1), 1e-12)
  testthat::expect_lt(abs(mean(out$root_factor) - 1), 1e-12)
  # Not vacuous: the irrigated hectare carries more than the rainfed one.
  testthat::expect_gt(out$residue_factor[2], out$residue_factor[1])
  testthat::expect_gt(out$root_factor[2], out$root_factor[1])
})

testthat::test_that("the irrigation-label guard fires on a capitalisation mismatch", {
  read_coef <- whep:::.read_coef
  testthat::local_mocked_bindings(
    .read_coef = function(name) {
      out <- read_coef(name)
      if (name == "irrigation_adj") {
        out$water_regime <- tolower(out$water_regime)
      }
      out
    },
    .package = "whep"
  )
  row <- tibble::tibble(item_prod_code = "56", production_t = 7.2, area_ha = 1)
  # The mismatch used to leave an identity intact -- the irrigated row took
  # factor 1 and equalled the unadjusted one. The exported model now refuses
  # the label itself (whep#1034), and the part split's own guard still fires.
  testthat::expect_error(
    whep::calculate_crop_npp(dplyr::mutate(row, water_regime = "Irrigated")),
    class = "whep_regime_label"
  )
  testthat::expect_no_error(whep::calculate_crop_npp(row))
  testthat::expect_error(
    whep:::.rr_part_factors(.rrs_maize_parts()),
    class = "whep_absent_label"
  )
})

testthat::test_that("a part label outside rainfed/irrigated aborts", {
  parts <- dplyr::mutate(.rrs_maize_parts(), water_regime = "Irrigated")
  testthat::expect_error(
    whep:::.rr_part_factors(parts),
    class = "whep_regime_label"
  )
})

testthat::test_that("a part without a yield aborts instead of taking the zero-yield intercept", {
  # Why the guard exists: the model books a missing production as zero and
  # still hands the hectare its residue intercept, so a part with no yield
  # would come back with a finite, plausible-looking factor.
  row <- tibble::tibble(
    item_prod_code = "56",
    production_t = NA_real_,
    area_ha = 1
  )
  at_na <- whep::calculate_crop_residues(row)
  testthat::expect_true(all(is.finite(at_na$residue_dm_t)))
  testthat::expect_gt(at_na$residue_dm_t, 0)
  no_part <- dplyr::mutate(
    .rrs_maize_parts(),
    yield_part = c(4.8, NA_real_)
  )
  testthat::expect_error(
    whep:::.rr_part_factors(no_part),
    class = "whep_regime_part_yield"
  )
  no_mean <- dplyr::mutate(.rrs_maize_parts(), yield_mean = NA_real_)
  testthat::expect_error(
    whep:::.rr_part_factors(no_mean),
    class = "whep_regime_part_yield"
  )
})

testthat::test_that("a crop with no residue or root in the model keeps factor 1", {
  # Item 999999 is in no coefficient table: the model gives it no residue and
  # no root at any yield, so there is nothing to scale.
  parts <- dplyr::mutate(.rrs_maize_parts()[2, ], item_prod_code = 999999L)
  out <- whep:::.rr_part_factors(parts)
  testthat::expect_identical(out$residue_factor, 1)
  testthat::expect_identical(out$root_factor, 1)
})

testthat::test_that("a lined non-cereal's regime evaluates the CBS's model", {
  # Soybean has its own IPCC Table 11.2 line, so the soil chain prices it
  # with get_primary_residues()'s `non_cereal_residue` default (whep#1609),
  # and the regime split must evaluate that same model.
  part <- tibble::tibble(
    item_prod_code = "236",
    polity_code = "ESP-1800-2025",
    year = 2010L,
    region_hanpp = "West Europe",
    yield_t_ha = 2.5,
    water_regime = "Irrigated"
  )
  out <- whep:::.rr_model_at(part, "yield_t_ha", with_regime = TRUE)
  on_hectare <- dplyr::mutate(part, production_t = 2.5, area_ha = 1)
  cbs <- whep::calculate_crop_npp(on_hectare, residue_method = "ipcc")
  ensemble <- whep::calculate_crop_npp(on_hectare)
  testthat::expect_equal(out$residue_dm_t, cbs$residue_dm_t)
  testthat::expect_equal(out$root_dm_t, cbs$root_dm_t)
  testthat::expect_false(isTRUE(all.equal(
    out$residue_dm_t,
    ensemble$residue_dm_t
  )))
})

# ---- Policy 11: pure polity_code operation and parity (#1674) --------------

testthat::test_that(".rr_part_factors runs natively on polity_code and reporting_polity_code", {
  parts_pol <- .rrs_maize_parts()
  parts_rpc <- dplyr::rename(parts_pol, reporting_polity_code = "polity_code")

  out_pol <- whep:::.rr_part_factors(parts_pol)
  out_rpc <- whep:::.rr_part_factors(parts_rpc)

  testthat::expect_identical(out_rpc, out_pol)

  rows_pol <- whep:::.rr_model_rows(parts_pol)
  testthat::expect_false("area_code" %in% names(rows_pol))
  testthat::expect_identical(
    rows_pol$region_hanpp,
    c("West Europe", "West Europe")
  )
})

# ---- Opt-in CBS residue anchors for sugar cane and oil palm (#1653) --------

.rrs_anchor_parts <- function() {
  y_cane <- 717462101 / 9076706
  y_palm <- 83090935 / 4850000
  y_wheat <- 4
  yc <- whep:::.rr_part_yields(y_cane, 0.4, 1.5)
  yp <- whep:::.rr_part_yields(y_palm, 0.3, 1.4)
  yw <- whep:::.rr_part_yields(y_wheat, 0.25, 1.8)
  tibble::tribble(
    ~item_prod_code, ~polity_code,    ~year, ~yield_mean, ~yield_part,  ~water_regime,
    156L,            "BRA-1909-2025", 2010L, y_cane,      yc$rainfed,   "rainfed",
    156L,            "BRA-1909-2025", 2010L, y_cane,      yc$irrigated, "irrigated",
    254L,            "MYS-1965-2025", 2010L, y_palm,      yp$rainfed,   "rainfed",
    254L,            "MYS-1965-2025", 2010L, y_palm,      yp$irrigated, "irrigated",
    15L,             "ESP-1800-2025", 2010L, y_wheat,     yw$rainfed,   "rainfed",
    15L,             "ESP-1800-2025", 2010L, y_wheat,     yw$irrigated, "irrigated"
  )
}

testthat::test_that(".rr_part_factors threads residue_anchor and conserves CBS cane/palm DM (#1653)", {
  parts <- .rrs_anchor_parts()
  f_def <- whep:::.rr_part_factors(parts)
  f_ens <- whep:::.rr_part_factors(parts, residue_anchor = "ensemble")
  f_anc <- whep:::.rr_part_factors(parts, residue_anchor = "cbs_anchored")

  # Default "ensemble" is bit-for-bit identical to omitting residue_anchor.
  testthat::expect_identical(f_def, f_ens)

  # Under "cbs_anchored", sugar cane (156) and oil palm (254) residues are
  # strictly linear in yield (zero intercept), so residue_factor equals
  # yield_part / yield_mean and area-weighted factors sum to 1 exactly.
  cane_i <- parts$item_prod_code == 156L
  palm_i <- parts$item_prod_code == 254L
  wheat_i <- parts$item_prod_code == 15L

  testthat::expect_equal(
    f_anc$residue_factor[cane_i],
    parts$yield_part[cane_i] / parts$yield_mean[cane_i],
    tolerance = 1e-12
  )
  testthat::expect_equal(
    f_anc$residue_factor[palm_i],
    parts$yield_part[palm_i] / parts$yield_mean[palm_i],
    tolerance = 1e-12
  )
  testthat::expect_equal(
    sum(c(0.6, 0.4) * f_anc$residue_factor[cane_i]),
    1,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    sum(c(0.7, 0.3) * f_anc$residue_factor[palm_i]),
    1,
    tolerance = 1e-12
  )

  # Non-vacuous: ensemble factors differ from cbs_anchored on cane and palm
  # (IPCC intercepts skew ensemble factors away from yield_part / yield_mean)
  # and anchored above-ground biomass also shifts root_factor.
  testthat::expect_false(isTRUE(all.equal(
    f_anc$residue_factor[cane_i],
    f_ens$residue_factor[cane_i]
  )))
  testthat::expect_false(isTRUE(all.equal(
    f_anc$residue_factor[palm_i],
    f_ens$residue_factor[palm_i]
  )))
  testthat::expect_false(isTRUE(all.equal(
    f_anc$root_factor[cane_i],
    f_ens$root_factor[cane_i]
  )))
  testthat::expect_false(isTRUE(all.equal(
    f_anc$root_factor[palm_i],
    f_ens$root_factor[palm_i]
  )))

  # Wheat (15) is bit-for-bit unchanged.
  testthat::expect_identical(
    f_anc$residue_factor[wheat_i],
    f_ens$residue_factor[wheat_i]
  )
  testthat::expect_identical(
    f_anc$root_factor[wheat_i],
    f_ens$root_factor[wheat_i]
  )

  # .rr_model_at evaluates exact Hassuani (0.14) and Malaysia NBS (60/83.09)
  # per-product DM on 1 ha under cbs_anchored.
  base <- whep:::.rr_model_rows(parts)
  m_def <- whep:::.rr_model_at(base, "yield_part", with_regime = TRUE)
  m_ens <- whep:::.rr_model_at(
    base,
    "yield_part",
    with_regime = TRUE,
    residue_anchor = "ensemble"
  )
  m_anc <- whep:::.rr_model_at(
    base,
    "yield_part",
    with_regime = TRUE,
    residue_anchor = "cbs_anchored"
  )
  testthat::expect_identical(m_def, m_ens)
  testthat::expect_equal(
    m_anc$residue_dm_t[cane_i],
    0.14 * parts$yield_part[cane_i],
    tolerance = 1e-12
  )
  testthat::expect_equal(
    m_anc$residue_dm_t[palm_i],
    (60e6 / 83090935) * parts$yield_part[palm_i],
    tolerance = 1e-12
  )

  # Invalid residue_anchor aborts via rlang::arg_match().
  testthat::expect_error(
    whep:::.rr_part_factors(parts, residue_anchor = "invalid"),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep:::.rr_model_at(
      base,
      "yield_part",
      with_regime = TRUE,
      residue_anchor = "invalid"
    ),
    class = "rlang_error"
  )
})

# ---- Mechanical invariant hardening -----------------------------------------

testthat::test_that("data.table and grouped_df inputs match tibble without leaks or mutation", {
  parts <- .rrs_maize_parts()
  ref_factors <- whep:::.rr_part_factors(parts)
  ref_rows <- whep:::.rr_model_rows(parts)
  ref_at <- whep:::.rr_model_at(ref_rows, "yield_part", with_regime = TRUE)

  parts_dt <- data.table::as.data.table(parts)
  parts_dt_snap <- data.table::copy(parts_dt)
  got_dt <- whep:::.rr_part_factors(parts_dt)
  testthat::expect_identical(got_dt, ref_factors)
  testthat::expect_identical(parts_dt, parts_dt_snap)
  testthat::expect_null(attr(got_dt, ".internal.selfref", exact = TRUE))

  rows_dt <- whep:::.rr_model_rows(parts_dt)
  testthat::expect_identical(rows_dt, ref_rows)
  testthat::expect_false(data.table::is.data.table(rows_dt))
  testthat::expect_null(attr(rows_dt, ".internal.selfref", exact = TRUE))

  base_dt <- data.table::as.data.table(ref_rows)
  base_dt_snap <- data.table::copy(base_dt)
  at_dt <- whep:::.rr_model_at(base_dt, "yield_part", with_regime = TRUE)
  testthat::expect_identical(at_dt, ref_at)
  testthat::expect_identical(base_dt, base_dt_snap)
  testthat::expect_null(attr(at_dt, ".internal.selfref", exact = TRUE))

  parts_grp <- dplyr::group_by(
    dplyr::mutate(parts, grp = c("a", "b")),
    .data$grp
  )
  testthat::expect_no_message(rows_grp <- whep:::.rr_model_rows(parts_grp))
  testthat::expect_identical(rows_grp, ref_rows)
  testthat::expect_false(dplyr::is_grouped_df(rows_grp))
  testthat::expect_identical(whep:::.rr_part_factors(parts_grp), ref_factors)
})

testthat::test_that(".rr_model_regime maps factor by label, not integer code, and rejects bad types", {
  fac_reg <- factor(c("irrigated", "rainfed"))
  testthat::expect_identical(
    whep:::.rr_model_regime(fac_reg),
    c("Irrigated", "Rainfed")
  )

  parts_fac <- dplyr::mutate(
    .rrs_maize_parts(),
    water_regime = factor(.data$water_regime)
  )
  testthat::expect_identical(
    whep:::.rr_part_factors(parts_fac),
    whep:::.rr_part_factors(.rrs_maize_parts())
  )

  for (bad_reg in list(c(1L, 2L), c(TRUE, FALSE), matrix("rainfed", 1L, 1L))) {
    testthat::expect_error(
      whep:::.rr_model_regime(bad_reg),
      class = "whep_regime_label"
    )
  }

  cnd_brace <- testthat::expect_error(
    whep:::.rr_model_regime("{1+1}"),
    class = "whep_regime_label"
  )
  testthat::expect_match(conditionMessage(cnd_brace), "\\{1\\+1\\}")
})

testthat::test_that(".rr_model_rows and .rr_model_at reject bad yields, years, and schemas", {
  parts <- .rrs_maize_parts()

  for (bad_y in c(Inf, -Inf, NaN, -1)) {
    testthat::expect_error(
      whep:::.rr_part_factors(dplyr::mutate(parts, yield_part = c(bad_y, 7.2))),
      class = "whep_regime_part_yield"
    )
    testthat::expect_error(
      whep:::.rr_part_factors(dplyr::mutate(parts, yield_mean = c(bad_y, 6))),
      class = "whep_regime_part_yield"
    )
  }

  parts_chr_y <- dplyr::mutate(parts, yield_mean = c("bad", "6"))
  testthat::expect_error(
    testthat::expect_no_warning(whep:::.rr_model_rows(parts_chr_y)),
    class = "whep_regime_part_yield"
  )

  parts_pm <- data.frame(
    item_prod_code = 56L,
    polity_code = "ESP-1800-2025",
    year = 2010L,
    yield_mean_x = 6,
    yield_part = 4.8,
    water_regime = "rainfed",
    stringsAsFactors = FALSE
  )
  testthat::expect_error(
    whep:::.rr_model_rows(parts_pm),
    class = "whep_regime_schema"
  )
  testthat::expect_error(
    whep:::.rr_model_rows("not_a_df"),
    class = "whep_regime_schema"
  )
  testthat::expect_error(
    whep:::.rr_model_rows(dplyr::mutate(parts, year = c(2010.5, 2010))),
    class = "whep_regime_schema"
  )
  testthat::expect_error(
    testthat::expect_no_warning(
      whep:::.rr_model_rows(dplyr::mutate(parts, year = c(3e9, 2010)))
    ),
    class = "whep_regime_schema"
  )

  base_int <- tibble::tibble(
    item_prod_code = 56L,
    year = 2010L,
    region_hanpp = "West Europe",
    yield_t_ha = 6L,
    water_regime = "Irrigated"
  )
  base_chr <- dplyr::mutate(
    base_int,
    item_prod_code = "56",
    yield_t_ha = 6
  )
  testthat::expect_identical(
    whep:::.rr_model_at(base_int, "yield_t_ha", with_regime = TRUE),
    whep:::.rr_model_at(base_chr, "yield_t_ha", with_regime = TRUE)
  )

  testthat::expect_error(
    whep:::.rr_model_at(base_chr, "yield_t_ha", with_regime = NA),
    class = "whep_regime_schema"
  )
  testthat::expect_error(
    whep:::.rr_model_at(base_chr, "missing_col", with_regime = FALSE),
    class = "whep_regime_schema"
  )
  testthat::expect_error(
    whep:::.rr_model_at(
      dplyr::mutate(base_chr, yield_t_ha = Inf),
      "yield_t_ha",
      with_regime = TRUE
    ),
    class = "whep_regime_part_yield"
  )

  old_nr <- data.table::getNumericRounding()
  withr::defer(data.table::setNumericRounding(old_nr))
  parts_tiny <- tibble::tribble(
    ~item_prod_code, ~polity_code,    ~year, ~yield_mean, ~yield_part,     ~water_regime,
    56L,             "ESP-1800-2025", 2010L, 6.0,         4.8,             "rainfed",
    56L,             "ESP-1800-2025", 2010L, 6.0,         4.8 + 1e-12,     "rainfed"
  )
  data.table::setNumericRounding(0L)
  ref_tiny <- whep:::.rr_part_factors(parts_tiny)
  data.table::setNumericRounding(2L)
  got_tiny <- whep:::.rr_part_factors(parts_tiny)
  testthat::expect_identical(got_tiny, ref_tiny)
  testthat::expect_identical(data.table::getNumericRounding(), 2L)
})

testthat::test_that(".rr_check_model_labels aborts on 0-row irrigation_adj", {
  read_coef_orig <- whep:::.read_coef
  testthat::local_mocked_bindings(
    .read_coef = function(name) {
      out <- read_coef_orig(name)
      if (identical(name, "irrigation_adj")) {
        out[0L, , drop = FALSE]
      } else {
        out
      }
    },
    .package = "whep"
  )
  testthat::expect_error(
    whep:::.rr_check_model_labels(),
    class = "whep_absent_label"
  )
})

testthat::test_that(".rr_part_yields, .rr_residue_stamp, and .rr_ratio enforce invariants", {
  # Conservation invariant across yield / share / ratio grid
  y_grid <- c(0, 2.5, 6, 12.4)
  s_grid <- c(0, 0.25, 0.5, 1)
  r_grid <- c(0.6, 1, 1.5, 2.2)
  res <- whep:::.rr_part_yields(y_grid, s_grid, r_grid)
  testthat::expect_equal(
    (1 - s_grid) * res$rainfed + s_grid * res$irrigated,
    y_grid,
    tolerance = 1e-12
  )
  pos <- y_grid > 0
  testthat::expect_equal(
    res$irrigated[pos] / res$rainfed[pos],
    r_grid[pos],
    tolerance = 1e-12
  )

  # Zero/negative denominator, invalid domain, and bad lengths abort
  testthat::expect_error(whep:::.rr_part_yields(6, 1, 0))
  testthat::expect_error(whep:::.rr_part_yields(6, 0.5, -1))
  testthat::expect_error(whep:::.rr_part_yields(-1, 0.5, 1.5))
  testthat::expect_error(whep:::.rr_part_yields(6, -0.1, 1.5))
  testthat::expect_error(whep:::.rr_part_yields(6, 1.1, 1.5))
  testthat::expect_error(whep:::.rr_part_yields(Inf, 0.5, 1.5))
  testthat::expect_error(whep:::.rr_part_yields(c(4, 6), c(0.5, 0.5, 0.5), 1.5))

  # .rr_residue_stamp rejects NA and non-logical inputs
  testthat::expect_error(whep:::.rr_residue_stamp(NA, FALSE))
  testthat::expect_error(whep:::.rr_residue_stamp(TRUE, NA))
  testthat::expect_error(whep:::.rr_residue_stamp(1L, FALSE))
  testthat::expect_identical(
    whep:::.rr_residue_stamp(logical(0L), FALSE),
    character(0L)
  )

  # .rr_ratio rejects Inf/NaN and incompatible lengths
  testthat::expect_error(whep:::.rr_ratio(Inf, 2))
  testthat::expect_error(whep:::.rr_ratio(1, NaN))
  testthat::expect_error(whep:::.rr_ratio(c(1, 2), c(1, 2, 3)))
})

testthat::test_that("regime_residue propagates restricted provenance including 0-row", {
  parts <- .rrs_maize_parts()
  parts_rest <- whep::whep_carry_access(
    dplyr::mutate(parts, data_access = "restricted")
  )
  parts_rest_dt <- whep::whep_carry_access(
    data.table::as.data.table(dplyr::mutate(parts, data_access = "restricted"))
  )

  f_rest <- whep:::.rr_part_factors(parts_rest)
  testthat::expect_identical(whep::whep_data_access(f_rest), "restricted")
  testthat::expect_s3_class(f_rest, "whep_restricted_tbl")

  f_rest_dt <- whep:::.rr_part_factors(parts_rest_dt)
  testthat::expect_identical(whep::whep_data_access(f_rest_dt), "restricted")
  testthat::expect_s3_class(f_rest_dt, "whep_restricted_tbl")
  testthat::expect_null(attr(f_rest_dt, ".internal.selfref", exact = TRUE))

  f_rest_0 <- whep:::.rr_part_factors(parts_rest[0L, ])
  testthat::expect_identical(nrow(f_rest_0), 0L)
  testthat::expect_identical(whep::whep_data_access(f_rest_0), "restricted")

  r_rest <- whep:::.rr_model_rows(parts_rest)
  testthat::expect_identical(whep::whep_data_access(r_rest), "restricted")

  at_rest <- whep:::.rr_model_at(r_rest, "yield_part", with_regime = TRUE)
  testthat::expect_identical(whep::whep_data_access(at_rest), "restricted")
  at_rest_0 <- whep:::.rr_model_at(
    r_rest[0L, ],
    "yield_part",
    with_regime = TRUE
  )
  testthat::expect_identical(whep::whep_data_access(at_rest_0), "restricted")
})
