# Helper fixtures -------------------------------------------------------

io_two_country_fixture <- function() {
  su <- tibble::tribble(
    ~year, ~area_code, ~proc_group, ~proc_cbs_code, ~item_cbs_code, ~type, ~value,
    2000, 1, "crop_production", 10, 10, "supply", 100,
    2000, 1, "crop_production", 10, 10, "use", 5,
    2000, 1, "processing", 10, 20, "supply", 40,
    2000, 1, "processing", 10, 10, "use", 50,
    2000, 2, "crop_production", 10, 10, "supply", 80,
    2000, 2, "crop_production", 10, 10, "use", 3,
    2000, 2, "processing", 10, 20, "supply", 30,
    2000, 2, "processing", 10, 10, "use", 40,
  )

  btd <- tibble::tibble(
    year = c(2000L, 2000L),
    item_cbs_code = c(10, 20),
    bilateral_trade = list(
      matrix(c(0, 10, 5, 0), nrow = 2),
      matrix(c(0, 2, 3, 0), nrow = 2)
    )
  )

  cbs <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~production, ~import, ~export, ~food, ~other_uses, ~stock_withdrawal, ~stock_addition,
    2000, 1, 10, 100, 5, 10, 20, 5, 3, 0,
    2000, 1, 20, 40, 3, 2, 30, 5, 0, 2,
    2000, 2, 10, 80, 10, 5, 15, 10, 0, 4,
    2000, 2, 20, 30, 2, 3, 20, 4, 1, 0,
  )

  list(su = su, btd = btd, cbs = cbs)
}

io_single_country_fixture <- function() {
  su <- tibble::tribble(
    ~year, ~area_code, ~proc_group, ~proc_cbs_code, ~item_cbs_code, ~type, ~value,
    2000, 1, "crop_production", 10, 10, "supply", 100,
    2000, 1, "crop_production", 10, 10, "use", 5,
    2000, 1, "processing", 10, 20, "supply", 40,
    2000, 1, "processing", 10, 10, "use", 50,
  )

  btd <- tibble::tibble(
    year = c(2000L, 2000L),
    item_cbs_code = c(10, 20),
    bilateral_trade = list(
      matrix(0, nrow = 1, ncol = 1),
      matrix(0, nrow = 1, ncol = 1)
    )
  )

  cbs <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~production, ~import, ~export, ~food, ~other_uses, ~stock_withdrawal, ~stock_addition,
    2000, 1, 10, 100, 0, 0, 30, 10, 5, 0,
    2000, 1, 20, 40, 0, 0, 25, 10, 0, 3,
  )

  list(su = su, btd = btd, cbs = cbs)
}

io_multi_output_fixture <- function() {
  # One processing process turns 80 of crop 10 into co-products 20 (mass 90)
  # and 21 (mass 10). Export prices 1 and 9 give value shares 90:90 = 50:50,
  # vs mass shares 90:10.
  su <- tibble::tribble(
    ~year, ~area_code, ~proc_group, ~proc_cbs_code, ~item_cbs_code, ~type, ~value,
    2000, 1, "crop_production", 10, 10, "supply", 100,
    2000, 1, "processing", 10, 10, "use", 80,
    2000, 1, "processing", 10, 20, "supply", 90,
    2000, 1, "processing", 10, 21, "supply", 10,
  )
  btd <- tibble::tibble(
    year = rep(2000L, 3),
    item_cbs_code = c(10, 20, 21),
    bilateral_trade = list(matrix(0, 1, 1), matrix(0, 1, 1), matrix(0, 1, 1))
  )
  cbs <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~production, ~import, ~export, ~food, ~other_uses, ~stock_withdrawal, ~stock_addition,
    2000, 1, 10, 100, 0, 0, 20, 0, 0, 0,
    2000, 1, 20, 90, 0, 0, 80, 0, 0, 0,
    2000, 1, 21, 10, 0, 0, 9, 0, 0, 0,
  )
  prices <- tibble::tribble(
    ~year, ~element, ~item_cbs_code, ~price,
    2000, "export", 20, 1,
    2000, "export", 21, 9,
  )
  list(su = su, btd = btd, cbs = cbs, prices = prices)
}

testthat::test_that("mass is the default and value allocation reweights co-products", {
  f <- io_multi_output_fixture()
  z_default <- whep::build_io_model(f$su, f$btd, f$cbs)$Z[[1]]
  z_mass <- whep::build_io_model(f$su, f$btd, f$cbs, method = "mass")$Z[[1]]
  z_value <- whep::build_io_model(
    f$su,
    f$btd,
    f$cbs,
    method = "value",
    prices = f$prices
  )$Z[[1]]

  # default == mass (regression guard)
  testthat::expect_equal(as.matrix(z_mass), as.matrix(z_default))
  # crop 10's use (80) splits across co-products 20, 21 (sorted cols 2, 3)
  testthat::expect_equal(unname(Matrix::colSums(z_mass)[2:3]), c(72, 8))
  testthat::expect_equal(unname(Matrix::colSums(z_value)[2:3]), c(40, 40))
})

testthat::test_that("value allocation falls back to mass when a price is missing", {
  f <- io_multi_output_fixture()
  z_mass <- whep::build_io_model(f$su, f$btd, f$cbs, method = "mass")$Z[[1]]
  z_partial <- whep::build_io_model(
    f$su,
    f$btd,
    f$cbs,
    method = "value",
    prices = dplyr::filter(f$prices, item_cbs_code == 20)
  )$Z[[1]]

  testthat::expect_equal(as.matrix(z_partial), as.matrix(z_mass))
})

# build_io_model --------------------------------------------------------

testthat::test_that("build_io_model handles 2-country 2-item example", {
  f <- io_two_country_fixture()
  result <- build_io_model(f$su, f$btd, f$cbs)

  testthat::expect_s3_class(result, "tbl_df")
  testthat::expect_equal(nrow(result), 1)
  pointblank::expect_col_exists(
    result,
    c("year", "Z", "Y", "X", "labels")
  )

  z <- result$Z[[1]]
  y <- result$Y[[1]]
  x <- result$X[[1]]
  n <- 2 * 2

  testthat::expect_equal(dim(z), c(n, n))
  testthat::expect_equal(nrow(y), n)
  testthat::expect_equal(length(x), n)
})

testthat::test_that("build_io_model works with explicit inputs", {
  f <- io_two_country_fixture()

  result <- whep::build_io_model(f$su, f$btd, f$cbs, years = 2000)

  testthat::expect_s3_class(result, "tbl_df")
  testthat::expect_equal(nrow(result), 1)
  testthat::expect_equal(result$year[[1]], 2000)
})

testthat::test_that("X uses reported production output", {
  f <- io_single_country_fixture()
  result <- build_io_model(f$su, f$btd, f$cbs)

  x <- result$X[[1]]

  testthat::expect_equal(
    as.numeric(x),
    f$cbs$production
  )
})

testthat::test_that("z has no negative values", {
  f <- io_two_country_fixture()
  result <- build_io_model(f$su, f$btd, f$cbs)
  z <- result$Z[[1]]

  testthat::expect_true(all(z >= -1e-10))
})

testthat::test_that("labels have correct dimensions", {
  f <- io_two_country_fixture()
  result <- build_io_model(f$su, f$btd, f$cbs)
  labels <- result$labels[[1]]

  pointblank::expect_col_exists(
    labels,
    c(
      "area_code",
      "polity_area_code",
      "reporting_polity_code",
      "reporting_polity_name",
      "reporting_polity_has_geometry",
      "item_cbs_code"
    )
  )
  pointblank::expect_col_vals_not_null(labels, reporting_polity_code)
  testthat::expect_equal(
    nrow(labels),
    length(result$X[[1]])
  )
})

testthat::test_that("build_io_model returns fd_labels with correct shape", {
  f <- io_two_country_fixture()
  result <- build_io_model(f$su, f$btd, f$cbs)
  fd_labs <- result$fd_labels[[1]]

  pointblank::expect_col_exists(
    fd_labs,
    c(
      "area_code",
      "polity_area_code",
      "reporting_polity_code",
      "reporting_polity_name",
      "reporting_polity_has_geometry",
      "fd_col"
    )
  )
  pointblank::expect_col_vals_not_null(fd_labs, reporting_polity_code)
  # 2 areas * 3 fd_cols (food, other_uses, stock_addition) = 6
  testthat::expect_equal(nrow(fd_labs), 6L)
  testthat::expect_equal(
    ncol(result$Y[[1]]),
    nrow(fd_labs)
  )
  pointblank::expect_col_vals_in_set(
    fd_labs,
    fd_col,
    set = c("food", "other_uses", "stock_addition")
  )
})

testthat::test_that("build_io_model validates missing columns", {
  f <- io_two_country_fixture()
  bad_su <- dplyr::select(f$su, -value)
  testthat::expect_error(
    build_io_model(bad_su, f$btd, f$cbs),
    class = "whep_error_schema_violation"
  )
})

# whep#181: boundary contracts at the build_io_model seam. Each malformed
# input below used to build a model -- silently short of mass or of a whole
# demand category -- rather than stop.

testthat::test_that("build_io_model refuses a cbs without a final-demand column", {
  f <- io_two_country_fixture()
  purrr::walk(c("food", "other_uses"), function(col) {
    testthat::expect_error(
      build_io_model(f$su, f$btd, dplyr::select(f$cbs, -dplyr::all_of(col))),
      class = "whep_error_schema_violation"
    )
  })
})

testthat::test_that("the dropped final-demand column used to vanish from Y", {
  # What the guard prevents, shown on the unguarded internals: without `food`
  # the detected final demand simply has no food category.
  f <- io_two_country_fixture()
  fd_cols <- .detect_fd_columns(dplyr::select(f$cbs, -food))
  testthat::expect_false("food" %in% fd_cols)
})

testthat::test_that("build_io_model refuses NA area or item codes", {
  f <- io_two_country_fixture()
  na_item_su <- dplyr::mutate(
    f$su,
    item_cbs_code = dplyr::if_else(dplyr::row_number() == 3L, NA, item_cbs_code)
  )
  na_area_cbs <- dplyr::mutate(
    f$cbs,
    area_code = dplyr::if_else(dplyr::row_number() == 1L, NA, area_code)
  )
  testthat::expect_error(
    build_io_model(na_item_su, f$btd, f$cbs),
    class = "whep_error_schema_violation"
  )
  testthat::expect_error(
    build_io_model(f$su, f$btd, na_area_cbs),
    class = "whep_error_schema_violation"
  )
})

testthat::test_that("a NA item code used to leave the model with its mass", {
  # The mechanism the NA guard closes: the item axis drops NA, and the
  # matrix builder filters the unplaceable row out, so 40 t of supply
  # disappears from the supply matrix without a message.
  f <- io_single_country_fixture()
  su_pol <- whep:::.ensure_polity_key(f$su)
  cbs_pol <- whep:::.ensure_polity_key(f$cbs)
  su <- dplyr::mutate(
    su_pol,
    item_cbs_code = dplyr::if_else(dplyr::row_number() == 3L, NA, item_cbs_code)
  )
  dims <- .get_io_dims(su, cbs_pol)
  supply <- .build_mr_supply(su, dims)
  full <- .build_mr_supply(su_pol, .get_io_dims(su_pol, cbs_pol))
  testthat::expect_equal(sum(full) - sum(supply), 40)
})

testthat::test_that("endogenize_losses = TRUE without losses warns", {
  f <- io_two_country_fixture()
  testthat::expect_warning(
    with_losses <- build_io_model(
      f$su,
      f$btd,
      f$cbs,
      endogenize_losses = TRUE
    ),
    class = "whep_endogenize_losses_unmet"
  )
  without <- build_io_model(f$su, f$btd, f$cbs)
  testthat::expect_equal(with_losses$Z, without$Z)
  testthat::expect_equal(with_losses$Y, without$Y)
})

testthat::test_that("endogenize_losses = TRUE with losses does not warn", {
  f <- io_two_country_fixture()
  cbs <- dplyr::mutate(f$cbs, losses = 1)
  testthat::expect_no_warning(
    build_io_model(f$su, f$btd, cbs, endogenize_losses = TRUE),
    class = "whep_endogenize_losses_unmet"
  )
})

testthat::test_that("build_io_model with years = NULL computes all years", {
  f <- io_two_country_fixture()
  result <- build_io_model(f$su, f$btd, f$cbs, years = NULL)

  testthat::expect_equal(nrow(result), 1)
  testthat::expect_equal(result$year[[1]], 2000)
})

testthat::test_that("build_io_model with years filters to specified years", {
  f <- io_two_country_fixture()
  result <- build_io_model(
    f$su,
    f$btd,
    f$cbs,
    years = c(2000)
  )

  testthat::expect_equal(nrow(result), 1)
  testthat::expect_equal(result$year[[1]], 2000)
})

testthat::test_that("build_io_model with invalid years raises error", {
  f <- io_two_country_fixture()
  testthat::expect_error(
    build_io_model(f$su, f$btd, f$cbs, years = c(2001)),
    "not available in data"
  )
})

testthat::test_that("build_io_model with non-numeric years raises error", {
  f <- io_two_country_fixture()
  testthat::expect_error(
    build_io_model(f$su, f$btd, f$cbs, years = "2000"),
    "must be numeric or NULL"
  )
})

testthat::test_that("IO default build helpers scope cache keys by requested years", {
  testthat::expect_null(.build_years(NULL))
  testthat::expect_equal(.build_years(c(2001, 1999)), 1999:2001)
  testthat::expect_true(.io_years_are_contiguous(c(2001, 1999, 2000)))
  testthat::expect_false(.io_years_are_contiguous(c(2001, 1999)))
  testthat::expect_equal(
    .cache_key("primary_prod", NULL),
    "primary_prod"
  )
  testthat::expect_equal(
    .cache_key("primary_prod", c(2001, 1999)),
    "primary_prod__1999__2001"
  )
  # The IO model caches a plain (no reporting-polity columns, no QC)
  # cbs_wide object; get_wide_cbs() caches the reporting version under
  # the bare "cbs_wide" slot. Their keys must never collide (issue #243).
  testthat::expect_false(.cache_key("cbs_wide_io", NULL) == "cbs_wide")
  testthat::expect_false(
    .cache_key("cbs_wide_io", c(1999, 2001)) == "cbs_wide"
  )
})

testthat::test_that("sparse default IO builds run requested years independently", {
  f <- io_two_country_fixture()

  testthat::expect_true(.io_should_build_sparse_years(
    c(1999, 2001),
    supply_use = NULL,
    cbs = f$cbs
  ))
  testthat::expect_false(.io_should_build_sparse_years(
    c(1999, 2001),
    supply_use = f$su,
    cbs = f$cbs
  ))
  testthat::expect_false(.io_should_build_sparse_years(
    c(1999, 2000, 2001),
    supply_use = NULL,
    cbs = NULL
  ))
})

testthat::test_that(".build_output_vector falls back when production is absent", {
  dims <- list(
    areas = "ESP-1800-2025",
    items = c(10L, 20L)
  )
  cbs <- tibble::tribble(
    ~polity_code,    ~item_cbs_code, ~production,
    "ESP-1800-2025", 10L,            100,
    "ESP-1800-2025", 20L,            0
  )

  result <- .build_output_vector(cbs, dims, fallback = c(80, 70))

  testthat::expect_equal(result, c(100, 70))
})

# Private helpers -------------------------------------------------------

testthat::test_that(".block_diag builds correct block-diagonal", {
  a <- matrix(1:4, 2, 2)
  b <- matrix(5:7, 1, 3)
  result <- .block_diag(list(a, b))

  testthat::expect_equal(dim(result), c(3, 5))
  testthat::expect_equal(
    as.matrix(result[1:2, 1:2]),
    a
  )
  testthat::expect_equal(
    as.numeric(result[3, 3:5]),
    as.vector(b)
  )
  testthat::expect_equal(sum(result[1:2, 3:5]), 0)
  testthat::expect_equal(sum(result[3, 1:2]), 0)
})

testthat::test_that(".row_normalize normalises rows to sum 1", {
  m <- matrix(c(10, 20, 30, 60), nrow = 2)
  result <- .row_normalize(m)

  testthat::expect_equal(
    as.numeric(Matrix::rowSums(result)),
    c(1, 1)
  )
})

testthat::test_that(".row_normalize handles zero rows gracefully", {
  m <- matrix(c(0, 5, 0, 10), nrow = 2)
  result <- .row_normalize(m)

  testthat::expect_equal(result[1, ], c(0, 0))
  testthat::expect_equal(sum(result[2, ]), 1)
})

testthat::test_that(".build_shares_matrix produces correct shares", {
  shares <- list(
    "10" = matrix(
      c(0.9, 0.1, 0.05, 0.95),
      nrow = 2
    ),
    "20" = diag(2)
  )
  mat <- .build_shares_matrix(
    shares,
    c(10, 20),
    2,
    2
  )

  testthat::expect_equal(dim(mat), c(4, 2))
  # Row 1 = area 1, item 10 => shares[["10"]][1, ]
  testthat::expect_equal(
    mat[1, ],
    c(0.9, 0.05)
  )
  # Row 2 = area 1, item 20 => shares[["20"]][1, ]
  testthat::expect_equal(mat[2, ], c(1, 0))
  # Row 3 = area 2, item 10 => shares[["10"]][2, ]
  testthat::expect_equal(
    mat[3, ],
    c(0.1, 0.95)
  )
})

testthat::test_that(".extract_trade_matrix preserves off-diagonal named trade", {
  trade <- matrix(
    c(
      0,
      10,
      2,
      5,
      0,
      3,
      7,
      4,
      0
    ),
    nrow = 3,
    byrow = TRUE,
    dimnames = list(c("1", "2", "3"), c("1", "2", "3"))
  )

  result <- .extract_trade_matrix(trade, areas = c(2L, 1L))

  testthat::expect_equal(
    result,
    matrix(
      c(0, 5, 10, 0),
      nrow = 2,
      byrow = TRUE
    )
  )
})

testthat::test_that(".fix_negative_output returns both X and Y", {
  z <- matrix(c(5, 0, 0, 3), nrow = 2)
  y <- matrix(c(10, 20), ncol = 1)
  result <- .fix_negative_output(z, y)

  testthat::expect_true(is.list(result))
  testthat::expect_true("X" %in% names(result))
  testthat::expect_true("Y" %in% names(result))
  testthat::expect_equal(
    result$X,
    rowSums(z) + rowSums(y)
  )
})

testthat::test_that(".endogenize_losses conserves X across source blocks", {
  # 2 countries x 2 items. Rows/cols indexed (source, item):
  # 1=(A1,I1) 2=(A1,I2) 3=(A2,I1) 4=(A2,I2). fd_cols = food, losses,
  # so Y columns are (consume A1, food/losses, consume A2, food/losses).
  dims <- list(n_areas = 2L, n_items = 2L)
  fd_cols <- c("food", "losses")

  z0 <- diag(c(20, 10, 15, 12))
  # Row 1 carries an imported loss: item I1 sourced from A1 but
  # consumed (and lost) in A2 -> col 4. That off-diagonal-block loss
  # is what the old domestic-only code silently discarded.
  y0 <- rbind(
    c(10, 3, 5, 7),
    c(4, 1, 0, 0),
    c(0, 0, 8, 2),
    c(2, 0, 6, 5)
  )

  x_before <- rowSums(z0) + rowSums(y0)
  total_losses <- sum(y0[, c(2, 4)])

  endo <- .endogenize_losses(z0, y0, dims, fd_cols)
  x_after <- Matrix::rowSums(endo$Z) + Matrix::rowSums(endo$Y)

  # Total output is conserved (fails with the domestic-only version,
  # which loses the imported 7 on row 1).
  testthat::expect_equal(as.numeric(x_after), as.numeric(x_before))

  # All losses removed from Y are absorbed onto the Z diagonal.
  absorbed <- sum(Matrix::diag(endo$Z) - diag(z0))
  testthat::expect_equal(absorbed, total_losses)

  # Row 1 gains both its domestic (3) and imported (7) losses.
  testthat::expect_equal(Matrix::diag(endo$Z)[1] - z0[1, 1], 10)

  # Losses columns are dropped from Y and fd_cols.
  testthat::expect_equal(endo$fd_cols, "food")
  testthat::expect_equal(ncol(endo$Y), 2L)
})

testthat::test_that("build_io_model passes trade_recovery to the chain", {
  # whep#762: without this the IO model always builds the CBS under the
  # default method, so a recovered CBS handed in as `cbs` would sit beside
  # supply-use tables and processing coefficients derived from a different
  # one -- the silent drift the shared chain exists to prevent.
  testthat::expect_true(
    "trade_recovery" %in% names(formals(whep::build_io_model))
  )

  seen <- NULL
  testthat::local_mocked_bindings(
    .cached_cbs_built = function(years, trade_recovery = "none") {
      seen <<- trade_recovery
      rlang::abort("chain reached", class = "whep_chain_probe")
    },
    .package = "whep"
  )

  testthat::expect_error(
    whep::build_io_model(years = 2010, trade_recovery = "none"),
    class = "whep_chain_probe"
  )
  testthat::expect_equal(seen, "none")
})

# whep#181: `import` is not part of the cbs contract of the IO step itself; it
# is read only by get_bilateral_trade() when bilateral_trade is built
# internally. With bilateral_trade supplied, a cbs without it builds the same
# model.
testthat::test_that("build_io_model does not read import when trade is given", {
  f <- io_two_country_fixture()
  testthat::expect_true(rlang::has_name(f$cbs, "import"))
  with_import <- build_io_model(f$su, f$btd, f$cbs)
  without_import <- build_io_model(f$su, f$btd, dplyr::select(f$cbs, -import))
  testthat::expect_equal(without_import$Z, with_import$Z)
  testthat::expect_equal(without_import$X, with_import$X)
  testthat::expect_equal(without_import$Y, with_import$Y)
})

test_that("losses and tourist uses enter FD without inventing stock origin", {
  f <- io_two_country_fixture()
  f$cbs$losses <- 7
  f$cbs$tourist_consumption <- 5
  f$cbs$residuals <- -12
  with_discrepancy <- whep::build_io_model(f$su, f$btd, f$cbs)
  expect_equal(nrow(with_discrepancy), 1L)
  expect_equal(length(with_discrepancy$X[[1]]), 4L)
  expect_true(sum(abs(with_discrepancy$Y[[1]])) > 0)
  expect_true(all(
    c("losses", "tourist_consumption") %in%
      whep:::.detect_fd_columns(f$cbs)
  ))
  f$cbs$residuals <- 0
  without_discrepancy <- whep::build_io_model(f$su, f$btd, f$cbs)
  expect_equal(with_discrepancy$Z, without_discrepancy$Z)
  expect_equal(with_discrepancy$Y, without_discrepancy$Y)
  expect_equal(with_discrepancy$X, without_discrepancy$X)
})

test_that("unknown stocks remain explicit while IO uses known flows", {
  f <- io_two_country_fixture()
  f$cbs$stock_withdrawal[[1]] <- NA_real_
  f$cbs$stock_addition[[1]] <- NA_real_
  expect_warning(
    actual <- whep::build_io_model(f$su, f$btd, f$cbs),
    class = "whep_io_stock_coverage"
  )
  expect_true(all(is.finite(actual$X[[1]])))
  expect_true(all(is.finite(actual$Y[[1]])))
  expect_equal(actual$method_stock_coverage, "known_flows")
  expect_error(
    whep::build_io_model(f$su, f$btd, f$cbs, stock_coverage = "abort"),
    class = "whep_io_stock_coverage"
  )
})

# Polity-native IO model (whep#1674) ------------------------------------

io_three_polity_fixture <- function() {
  # Three real polities: SDN-2011-2025 & SSD-2011-2025 (both fold to FABIO
  # 206) plus ESP-1800-2025 (FABIO 203). Zero `area_code` column anywhere.
  su <- tibble::tribble(
    ~year, ~polity_code,    ~proc_group,       ~proc_cbs_code, ~item_cbs_code, ~type,    ~value,
    2015L, "ESP-1800-2025", "crop_production", 2511L,          2511L,          "supply", 100,
    2015L, "ESP-1800-2025", "crop_production", 2511L,          2511L,          "use",    5,
    2015L, "ESP-1800-2025", "processing",      2511L,          2513L,          "supply", 40,
    2015L, "ESP-1800-2025", "processing",      2511L,          2511L,          "use",    50,
    2015L, "SDN-2011-2025", "crop_production", 2511L,          2511L,          "supply", 80,
    2015L, "SDN-2011-2025", "crop_production", 2511L,          2511L,          "use",    4,
    2015L, "SDN-2011-2025", "processing",      2511L,          2513L,          "supply", 30,
    2015L, "SDN-2011-2025", "processing",      2511L,          2511L,          "use",    40,
    2015L, "SSD-2011-2025", "crop_production", 2511L,          2511L,          "supply", 60,
    2015L, "SSD-2011-2025", "crop_production", 2511L,          2511L,          "use",    2,
    2015L, "SSD-2011-2025", "processing",      2511L,          2513L,          "supply", 20,
    2015L, "SSD-2011-2025", "processing",      2511L,          2511L,          "use",    25
  )

  # Long-format bilateral trade keyed exclusively on polity_code /
  # partner_polity_code (no area_code).
  btd_long <- tibble::tribble(
    ~year, ~polity_code,    ~partner_polity_code, ~item_cbs_code, ~value,
    2015L, "ESP-1800-2025", "SDN-2011-2025",      2511L,          15,
    2015L, "ESP-1800-2025", "SSD-2011-2025",      2511L,          10,
    2015L, "SDN-2011-2025", "ESP-1800-2025",      2511L,          5,
    2015L, "SDN-2011-2025", "SSD-2011-2025",      2513L,          6,
    2015L, "SSD-2011-2025", "ESP-1800-2025",      2513L,          4
  )

  # Balanced CBS: production + import + sw == export + use + food + other + sa
  cbs <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~production, ~import, ~export, ~food, ~other_uses, ~stock_withdrawal, ~stock_addition,
    2015L, "ESP-1800-2025", 2511L,          100,         5,       25,      20,    5,           0,                 0,
    2015L, "ESP-1800-2025", 2513L,          40,          4,       0,       36,    8,           0,                 0,
    2015L, "SDN-2011-2025", 2511L,          80,          15,      5,       36,    10,          0,                 0,
    2015L, "SDN-2011-2025", 2513L,          30,          0,       6,       20,    4,           0,                 0,
    2015L, "SSD-2011-2025", 2511L,          60,          10,      0,       33,    10,          0,                 0,
    2015L, "SSD-2011-2025", 2513L,          20,          6,       4,       18,    4,           0,                 0
  )

  list(su = su, btd_long = btd_long, cbs = cbs)
}

testthat::test_that("build_io_model supports polity_code primary key with no area_code", {
  f <- io_three_polity_fixture()
  io <- whep::build_io_model(f$su, f$btd_long, f$cbs)

  testthat::expect_s3_class(io, "tbl_df")
  testthat::expect_equal(nrow(io), 1L)
  testthat::expect_equal(dim(io$Z[[1]]), c(6L, 6L))
  testthat::expect_equal(nrow(io$Y[[1]]), 6L)
  testthat::expect_equal(length(io$X[[1]]), 6L)

  labs <- io$labels[[1]]
  fd_labs <- io$fd_labels[[1]]
  testthat::expect_false("area_code" %in% names(labs))
  testthat::expect_false("area_code" %in% names(fd_labs))
  pointblank::expect_col_exists(
    labs,
    c(
      "polity_code",
      "item_cbs_code",
      "index",
      "reporting_polity_code",
      "reporting_polity_name",
      "reporting_polity_has_geometry"
    )
  )
  pointblank::expect_col_exists(
    fd_labs,
    c(
      "polity_code",
      "fd_col",
      "reporting_polity_code",
      "reporting_polity_name",
      "reporting_polity_has_geometry"
    )
  )
  testthat::expect_setequal(
    unique(labs$polity_code),
    c("ESP-1800-2025", "SDN-2011-2025", "SSD-2011-2025")
  )
  testthat::expect_true(all(!is.na(labs$reporting_polity_name)))

  # Legacy FAOSTAT area_code build (203=ESP, 276=SDN, 277=SSD) normalises at
  # Boundary 1 to identical Z, Y, X matrices
  code_map <- c(
    "ESP-1800-2025" = 203L,
    "SDN-2011-2025" = 276L,
    "SSD-2011-2025" = 277L
  )
  su_int <- f$su |>
    dplyr::mutate(area_code = unname(code_map[.data$polity_code])) |>
    dplyr::select(-"polity_code")
  cbs_int <- f$cbs |>
    dplyr::mutate(area_code = unname(code_map[.data$polity_code])) |>
    dplyr::select(-"polity_code")
  m_2511 <- matrix(
    0,
    3,
    3,
    dimnames = list(c("203", "276", "277"), c("203", "276", "277"))
  )
  m_2511["203", "276"] <- 15
  m_2511["203", "277"] <- 10
  m_2511["276", "203"] <- 5
  m_2513 <- matrix(
    0,
    3,
    3,
    dimnames = list(c("203", "276", "277"), c("203", "276", "277"))
  )
  m_2513["276", "277"] <- 6
  m_2513["277", "203"] <- 4
  btd_int <- tibble::tibble(
    year = c(2015L, 2015L),
    item_cbs_code = c(2511L, 2513L),
    bilateral_trade = list(m_2511, m_2513)
  )
  io_int <- whep::build_io_model(su_int, btd_int, cbs_int)

  testthat::expect_equal(as.matrix(io$Z[[1]]), as.matrix(io_int$Z[[1]]))
  testthat::expect_equal(as.matrix(io$Y[[1]]), as.matrix(io_int$Y[[1]]))
  testthat::expect_equal(io$X[[1]], io_int$X[[1]])

  # Polity-named list-column bilateral_trade yields identical matrices
  pol_names <- c("ESP-1800-2025", "SDN-2011-2025", "SSD-2011-2025")
  dimnames(m_2511) <- list(pol_names, pol_names)
  dimnames(m_2513) <- list(pol_names, pol_names)
  btd_mat <- tibble::tibble(
    year = c(2015L, 2015L),
    item_cbs_code = c(2511L, 2513L),
    bilateral_trade = list(m_2511, m_2513)
  )
  io_mat <- whep::build_io_model(f$su, btd_mat, f$cbs)
  testthat::expect_equal(as.matrix(io$Z[[1]]), as.matrix(io_mat$Z[[1]]))
  testthat::expect_equal(as.matrix(io$Y[[1]]), as.matrix(io_mat$Y[[1]]))
  testthat::expect_equal(io$X[[1]], io_mat$X[[1]])
})

testthat::test_that("polity-native build_io_model supports value allocation and leftovers", {
  f <- io_three_polity_fixture()
  cbs_left <- dplyr::mutate(
    f$cbs,
    processing = c(55, 0, 42, 0, 27, 0),
    seed = c(6, 0, 5, 0, 3, 0)
  )
  prices <- tibble::tribble(
    ~year, ~element, ~item_cbs_code, ~price,
    2015L, "export", 2511L,          1,
    2015L, "export", 2513L,          4
  )
  io_val <- whep::build_io_model(
    f$su,
    f$btd_long,
    cbs_left,
    method = "value",
    prices = prices
  )
  testthat::expect_equal(nrow(io_val), 1L)
  testthat::expect_false("area_code" %in% names(io_val$labels[[1]]))
  testthat::expect_true(all(is.finite(io_val$X[[1]])))
})

testthat::test_that("polity-native build_io_model refuses NA polity_code", {
  f <- io_three_polity_fixture()
  f$cbs$polity_code[1] <- NA_character_
  testthat::expect_error(
    whep::build_io_model(f$su, f$btd_long, f$cbs),
    class = "whep_error_schema_violation"
  )
})
