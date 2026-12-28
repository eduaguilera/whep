# test_livestock_uncertainty.R --------------------------------------------------

testthat::test_that("uncertainty bounds returns lower and upper", {
  testthat::skip_if_not_installed("pointblank")
  input <- tibble::tibble(
    species = "Dairy Cattle",
    enteric_ch4_tier2 = 12000,
    heads = 100
  )
  result <- calculate_uncertainty_bounds(input)

  result |>
    pointblank::expect_col_exists(
      c("enteric_ch4_tier2_lower", "enteric_ch4_tier2_upper")
    )
})

testthat::test_that("lower bound < central < upper bound", {
  input <- tibble::tibble(
    species = "Dairy Cattle",
    enteric_ch4_tier2 = 12000,
    heads = 100
  )
  result <- calculate_uncertainty_bounds(input)

  lower <- result |> dplyr::pull(enteric_ch4_tier2_lower)
  upper <- result |> dplyr::pull(enteric_ch4_tier2_upper)

  testthat::expect_lt(lower, 12000)
  testthat::expect_gt(upper, 12000)
})

testthat::test_that("calculate_uncertainty_bounds() rejects non-data-frame input", {
  for (bad in list(NULL, list(enteric_ch4_tier2 = 100), c(1, 2), "bad")) {
    testthat::expect_error(
      whep::calculate_uncertainty_bounds(bad),
      class = "rlang_error"
    )
  }
})

testthat::test_that("calculate_uncertainty_bounds() strips data.table selfref and keeps restricted provenance", {
  dt <- data.table::data.table(
    species = "Dairy Cattle",
    enteric_ch4_tier2 = 1000
  )
  dt_copy <- data.table::copy(dt)
  out_dt <- whep::calculate_uncertainty_bounds(dt)
  testthat::expect_true(tibble::is_tibble(out_dt))
  testthat::expect_false(data.table::is.data.table(out_dt))
  testthat::expect_null(attr(out_dt, ".internal.selfref"))
  testthat::expect_identical(dt, dt_copy)
  testthat::expect_equal(out_dt$enteric_ch4_tier2_lower, 850)
  testthat::expect_equal(out_dt$enteric_ch4_tier2_upper, 1150)

  dt_no_emis <- data.table::data.table(species = "Dairy Cattle", heads = 10)
  testthat::expect_warning(
    out_no_emis <- whep::calculate_uncertainty_bounds(dt_no_emis),
    "No emission columns"
  )
  testthat::expect_true(tibble::is_tibble(out_no_emis))
  testthat::expect_false(data.table::is.data.table(out_no_emis))
  testthat::expect_null(attr(out_no_emis, ".internal.selfref"))
  testthat::expect_identical(
    out_no_emis,
    tibble::tibble(species = "Dairy Cattle", heads = 10)
  )

  dt_rest <- whep::whep_carry_access(
    data.table::data.table(
      species = "Dairy Cattle",
      enteric_ch4_tier2 = 1000,
      data_access = "restricted"
    )
  )
  out_rest <- whep::calculate_uncertainty_bounds(dt_rest)
  testthat::expect_true(tibble::is_tibble(out_rest))
  testthat::expect_false(data.table::is.data.table(out_rest))
  testthat::expect_null(attr(out_rest, ".internal.selfref"))
  testthat::expect_identical(whep::whep_data_access(out_rest), "restricted")

  tbl_rest <- whep::whep_carry_access(
    tibble::tibble(
      species = "Dairy Cattle",
      enteric_ch4_tier2 = 1000,
      data_access = "restricted"
    )
  )
  out_tbl_rest <- whep::calculate_uncertainty_bounds(tbl_rest)
  testthat::expect_identical(
    whep::whep_data_access(out_tbl_rest),
    "restricted"
  )
})

testthat::test_that("calculate_uncertainty_bounds() rejects non-numeric emission columns", {
  chr_df <- tibble::tibble(species = "Cattle", enteric_ch4_tier2 = "100")
  lgl_df <- tibble::tibble(
    species = c("Cattle", "Sheep"),
    enteric_ch4_tier2 = c(TRUE, FALSE)
  )
  fct_df <- tibble::tibble(species = "Cattle", manure_ch4_tier2 = factor("50"))
  for (bad_df in list(chr_df, lgl_df, fct_df)) {
    testthat::expect_error(
      whep::calculate_uncertainty_bounds(bad_df),
      class = "rlang_error"
    )
  }

  # All-NA logical placeholder stays supported and yields NA_real_ bounds.
  na_df <- tibble::tibble(species = "Cattle", enteric_ch4_tier2 = NA)
  out_na <- whep::calculate_uncertainty_bounds(na_df)
  testthat::expect_identical(out_na$enteric_ch4_tier2_lower, NA_real_)
  testthat::expect_identical(out_na$enteric_ch4_tier2_upper, NA_real_)
})

testthat::test_that("calculate_uncertainty_bounds() handles all 9 columns, 0 rows, NA/Inf, and grouped_df", {
  all9 <- tibble::tibble(
    species = c("A", "B", "C"),
    enteric_ch4_tier1 = c(100, 0, NA_real_),
    enteric_ch4_tier2 = c(120, Inf, 50),
    manure_ch4_tier1 = c(30, 0, 10),
    manure_ch4_tier2 = c(40, NA_real_, 20),
    manure_n2o_direct = c(5, 1, 2),
    manure_n2o_indirect = c(1.5, 0, 0.5),
    manure_n2o_direct_pasture = c(2, 0.5, 1),
    manure_n2o_indirect_pasture = c(0.5, 0.1, 0.2),
    manure_n2o_total = c(6.5, 1, 2.5)
  )
  out9 <- whep::calculate_uncertainty_bounds(all9)
  expected_new <- c(
    paste0(names(all9)[-1L], "_lower"),
    paste0(names(all9)[-1L], "_upper")
  )
  testthat::expect_true(all(expected_new %in% names(out9)))
  testthat::expect_true(is.na(out9$enteric_ch4_tier1_lower[3L]))
  testthat::expect_identical(out9$enteric_ch4_tier2_upper[2L], Inf)

  out0 <- whep::calculate_uncertainty_bounds(all9[0L, ])
  testthat::expect_identical(nrow(out0), 0L)
  testthat::expect_true(all(expected_new %in% names(out0)))

  grp <- dplyr::group_by(all9, .data$species)
  out_grp <- whep::calculate_uncertainty_bounds(grp)
  testthat::expect_true(dplyr::is_grouped_df(out_grp))
  testthat::expect_identical(dplyr::group_vars(out_grp), "species")
  testthat::expect_identical(dplyr::ungroup(out_grp), out9)
})

testthat::test_that(".get_uncertainty_bounds() guards shadowing, bad param, duplicates, and malformed multipliers", {
  # Column named `param` must not shadow argument `param`.
  unc_shadow <- tibble::tibble(
    parameter = c("Ym", "MCF"),
    param = c("MCF", "Ym"),
    lower_mult = c(0.85, 0.70),
    upper_mult = c(1.15, 1.30)
  )
  got_ym <- whep:::.get_uncertainty_bounds(unc_shadow, "Ym")
  testthat::expect_identical(got_ym, list(lower = 0.85, upper = 1.15))

  # Invalid param inputs abort cleanly.
  for (bad_p in list(NA_character_, "", c("Ym", "MCF"), NULL, 123)) {
    testthat::expect_error(
      whep:::.get_uncertainty_bounds(whep::uncertainty_ranges, bad_p),
      class = "rlang_error"
    )
  }

  # Invalid unc schema aborts cleanly.
  testthat::expect_error(
    whep:::.get_uncertainty_bounds(list(parameter = "Ym"), "Ym"),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep:::.get_uncertainty_bounds(tibble::tibble(parameter = "Ym"), "Ym"),
    class = "rlang_error"
  )

  # Duplicate parameter rows abort cleanly.
  unc_dup <- tibble::tibble(
    parameter = c("Ym", "Ym"),
    lower_mult = c(0.85, 0.50),
    upper_mult = c(1.15, 1.50)
  )
  testthat::expect_error(
    whep:::.get_uncertainty_bounds(unc_dup, "Ym"),
    class = "rlang_error"
  )

  # Non-finite, negative, or inverted multipliers abort cleanly.
  bad_unc_list <- list(
    tibble::tibble(parameter = "Ym", lower_mult = NA_real_, upper_mult = 1.15),
    tibble::tibble(parameter = "Ym", lower_mult = 0.85, upper_mult = Inf),
    tibble::tibble(parameter = "Ym", lower_mult = -0.1, upper_mult = 1.15),
    tibble::tibble(parameter = "Ym", lower_mult = 1.20, upper_mult = 0.80)
  )
  for (bad_u in bad_unc_list) {
    testthat::expect_error(
      whep:::.get_uncertainty_bounds(bad_u, "Ym"),
      class = "rlang_error"
    )
  }
})

testthat::test_that(".get_uncertainty_bounds() aborts on missing parameter instead of hardcoded fallback", {
  testthat::expect_error(
    whep:::.get_uncertainty_bounds(whep::uncertainty_ranges, "UnknownParam"),
    class = "whep_uncertainty_param_missing"
  )

  unc_na <- tibble::tribble(
    ~parameter,    ~lower_mult, ~upper_mult,
    NA_character_, 0.5,         1.5,
    "Ym",          0.85,        1.15
  )
  testthat::expect_error(
    whep:::.get_uncertainty_bounds(unc_na, "UnknownParam"),
    class = "whep_uncertainty_param_missing"
  )
  testthat::expect_identical(
    whep:::.get_uncertainty_bounds(unc_na, "Ym"),
    list(lower = 0.85, upper = 1.15)
  )
})
