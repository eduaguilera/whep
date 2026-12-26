testthat::test_that("n_boundary_params carries the locked boundary constants", {
  testthat::skip_if_not_installed("pointblank")
  p <- whep::n_boundary_params
  pointblank::expect_col_exists(
    p,
    c("parameter", "value", "unit", "description")
  )
  val <- function(nm) p$value[p$parameter == nm]
  testthat::expect_equal(val("boundary_low"), 60)
  testthat::expect_equal(val("boundary_high"), 125)
  testthat::expect_equal(val("boundary_top"), 205)
  testthat::expect_equal(val("per_capita_cap"), 40)
  testthat::expect_equal(val("food_agri_share"), 0.95)
  testthat::expect_equal(val("syn_tot_agri_ratio"), (109 + 33) / (0.85 * 109))
})

testthat::test_that("nourishment_thresholds applies the 1.35 waste factor", {
  testthat::skip_if_not_installed("pointblank")
  n <- whep::nourishment_thresholds
  pointblank::expect_col_exists(
    n,
    c("metric", "bound", "value", "unit", "provenance")
  )
  v <- function(m, b) n$value[n$metric == m & n$bound == b]
  testthat::expect_equal(v("protein_raw", "floor"), 46)
  testthat::expect_equal(v("protein_raw", "ceiling"), 63)
  testthat::expect_equal(v("protein", "floor"), 62.1)
  testthat::expect_equal(v("protein", "ceiling"), 85.05)
  testthat::expect_equal(v("energy", "floor"), 2300)
  testthat::expect_equal(v("energy", "ceiling"), 2900)
  testthat::expect_equal(v("waste_inequality", "factor"), 1.35)
  testthat::expect_equal(v("class", "under"), 1)
  testthat::expect_equal(v("class", "over"), 2)
})

testthat::test_that("the upper bound is named ceiling, not target", {
  # normalize_nourishment() uses it as the top of the Adequate band, above
  # which a country is classified Over. "target" read as something to aim at,
  # which is the opposite (whep#753).
  n <- whep::nourishment_thresholds
  testthat::expect_false("target" %in% n$bound)
  testthat::expect_setequal(
    n$bound[n$metric %in% c("protein_raw", "protein", "energy")],
    c("floor", "ceiling")
  )
})

testthat::test_that("every shipped threshold declares its provenance", {
  testthat::skip_if_not_installed("pointblank")
  # The point of the column: a number with no source must not be able to look
  # like one that has a source. Only the protein floor is cited.
  n <- whep::nourishment_thresholds
  pointblank::expect_col_vals_in_set(
    n,
    columns = "provenance",
    set = c(
      "trs935_table46_55kg_safe_level",
      "derived_raw_times_waste_inequality",
      "inherited_unsourced",
      "definition"
    )
  )
  cited <- n$provenance == "trs935_table46_55kg_safe_level"
  testthat::expect_equal(n$value[cited], 46)
  # The 1.35 factor and everything built only on it stay labelled: whep#753
  # established the author had no source for it.
  unsourced <- n[n$provenance == "inherited_unsourced", ]
  testthat::expect_setequal(unsourced$value, c(63, 2300, 2900, 1.35))
})

testthat::test_that("sjos/nourish level tables are ordered and coloured", {
  testthat::skip_if_not_installed("pointblank")
  s <- whep::sjos_levels
  nl <- whep::nourish_levels
  pointblank::expect_col_exists(s, c("level", "order", "colour"))
  pointblank::expect_col_exists(nl, c("level", "order", "colour"))
  # 2-way boundary axis crossed with the 3-way nourishment axis, in the
  # realised afsetools SJOS_levels order (load_vectors.R:684 wraps the vector
  # in rev(), so "Exceedance Over" is element 1).
  afsetools_sjos_levels <- rev(c(
    "Within_boundary Under",
    "Within_boundary Adequate",
    "Within_boundary Over",
    "Exceedance Under",
    "Exceedance Adequate",
    "Exceedance Over"
  ))
  testthat::expect_equal(s$level, afsetools_sjos_levels)
  # order is the row order, so it is the factor/legend order too.
  testthat::expect_equal(s$order, seq_along(afsetools_sjos_levels))
  testthat::expect_equal(nl$level, c("Over", "Adequate", "Under"))
  # Colours ported by value from afsetools::load_vectors() (R colour names).
  testthat::expect_equal(
    s$colour[s$level == "Within_boundary Under"],
    "lightseagreen"
  )
  testthat::expect_equal(s$colour[s$level == "Exceedance Over"], "indianred3")
  testthat::expect_equal(nl$colour[nl$level == "Under"], "blue")
  testthat::expect_equal(nl$colour[nl$level == "Over"], "red")
  testthat::expect_true(all(nzchar(s$colour)))
  testthat::expect_true(all(nzchar(nl$colour)))
})

testthat::test_that("SJOS-N datasets satisfy schema, domain, and access invariants", {
  params <- whep::n_boundary_params
  thresh <- whep::nourishment_thresholds
  sjos <- whep::sjos_levels
  nour <- whep::nourish_levels

  for (tbl in list(params, thresh, sjos, nour)) {
    testthat::expect_s3_class(tbl, "tbl_df")
    testthat::expect_gt(nrow(tbl), 0L)
    testthat::expect_false(anyNA(tbl))
    testthat::expect_identical(whep::whep_data_access(tbl), "unknown")
    testthat::expect_null(attr(tbl, ".internal.selfref", exact = TRUE))
  }

  # n_boundary_params: unique keys, finite positive values, ordered bounds
  testthat::expect_identical(anyDuplicated(params$parameter), 0L)
  testthat::expect_true(all(is.finite(params$value) & params$value > 0))
  testthat::expect_true(all(nzchar(params$unit) & nzchar(params$description)))
  pval <- function(nm) params$value[params$parameter == nm]
  testthat::expect_lt(pval("boundary_low"), pval("boundary_high"))
  testthat::expect_lt(pval("boundary_high"), pval("boundary_top"))
  testthat::expect_gt(pval("food_agri_share"), 0)
  testthat::expect_lte(pval("food_agri_share"), 1)
  testthat::expect_gt(pval("syn_tot_agri_ratio"), 1)

  # nourishment_thresholds: unique (metric, bound), ordered floor < ceiling
  keys <- paste(thresh$metric, thresh$bound, sep = "|")
  testthat::expect_identical(anyDuplicated(keys), 0L)
  testthat::expect_true(all(is.finite(thresh$value) & thresh$value > 0))
  testthat::expect_true(all(nzchar(thresh$unit) & nzchar(thresh$provenance)))
  tval <- function(m, b) thresh$value[thresh$metric == m & thresh$bound == b]
  factor_wi <- tval("waste_inequality", "factor")
  for (m in c("protein_raw", "protein", "energy")) {
    testthat::expect_lt(tval(m, "floor"), tval(m, "ceiling"))
  }
  testthat::expect_equal(
    tval("protein", "floor"),
    tval("protein_raw", "floor") * factor_wi
  )
  testthat::expect_equal(
    tval("protein", "ceiling"),
    tval("protein_raw", "ceiling") * factor_wi
  )
  testthat::expect_lt(tval("class", "under"), tval("class", "over"))

  # sjos_levels & nourish_levels: Cartesian bijection, valid R colours, 1..n
  testthat::expect_identical(sjos$order, seq_len(nrow(sjos)))
  testthat::expect_identical(nour$order, seq_len(nrow(nour)))
  testthat::expect_identical(anyDuplicated(sjos$level), 0L)
  testthat::expect_identical(anyDuplicated(nour$level), 0L)
  testthat::expect_identical(anyDuplicated(sjos$colour), 0L)
  testthat::expect_identical(anyDuplicated(nour$colour), 0L)
  testthat::expect_true(all(sjos$colour %in% grDevices::colors()))
  testthat::expect_true(all(nour$colour %in% grDevices::colors()))
  expected_grid <- as.vector(outer(
    c("Exceedance", "Within_boundary"),
    nour$level,
    paste
  ))
  testthat::expect_setequal(sjos$level, expected_grid)
})
