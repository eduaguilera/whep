testthat::test_that("europe_fao_spain_trade satisfies schema and invariants", {
  et <- whep::europe_fao_spain_trade

  testthat::expect_s3_class(et, "tbl_df")
  testthat::expect_false(dplyr::is_grouped_df(et))
  testthat::expect_null(attr(et, "spec", exact = TRUE))
  testthat::expect_null(attr(et, "problems", exact = TRUE))
  testthat::expect_null(attr(et, ".internal.selfref", exact = TRUE))
  testthat::expect_identical(whep::whep_data_access(et), "unknown")

  testthat::expect_identical(
    names(et),
    c("Element", "Item", "Year", "value_fm")
  )
  testthat::expect_type(et$Element, "character")
  testthat::expect_type(et$Item, "character")
  testthat::expect_type(et$Year, "integer")
  testthat::expect_type(et$value_fm, "double")

  testthat::expect_gt(nrow(et), 0L)
  testthat::expect_false(anyNA(et$Element))
  testthat::expect_false(anyNA(et$Item))
  testthat::expect_false(anyNA(et$Year))
  testthat::expect_false(anyNA(et$value_fm))

  testthat::expect_setequal(unique(et$Element), c("Export", "Import"))
  testthat::expect_true(all(nzchar(trimws(et$Item))))
  testthat::expect_identical(et$Item, trimws(et$Item))
  testthat::expect_identical(range(et$Year), c(1849L, 1960L))
  testthat::expect_true(all(is.finite(et$value_fm)))
  testthat::expect_true(all(et$value_fm > 0))
  testthat::expect_identical(
    anyDuplicated(et[c("Element", "Item", "Year")]),
    0L
  )

  if (requireNamespace("pointblank", quietly = TRUE)) {
    et |>
      pointblank::expect_col_exists(
        c("Element", "Item", "Year", "value_fm")
      ) |>
      pointblank::expect_col_vals_in_set("Element", c("Export", "Import")) |>
      pointblank::expect_col_vals_between("Year", 1849L, 1960L) |>
      pointblank::expect_col_vals_gt("value_fm", 0)
  }
})
