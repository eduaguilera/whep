# Helper fixtures -------------------------------------------------------

io_two_country_fixture <- function() {
  pols <- c("AFG-1919-2025", "ARM-1991-2025")
  su <- tibble::tribble(
    ~year, ~polity_code, ~proc_group, ~proc_cbs_code, ~item_cbs_code, ~type, ~value,
    2000L, "AFG-1919-2025", "crop_production", 10L, 10L, "supply", 100,
    2000L, "AFG-1919-2025", "crop_production", 10L, 10L, "use", 5,
    2000L, "AFG-1919-2025", "processing", 10L, 20L, "supply", 40,
    2000L, "AFG-1919-2025", "processing", 10L, 10L, "use", 50,
    2000L, "ARM-1991-2025", "crop_production", 10L, 10L, "supply", 80,
    2000L, "ARM-1991-2025", "crop_production", 10L, 10L, "use", 3,
    2000L, "ARM-1991-2025", "processing", 10L, 20L, "supply", 30,
    2000L, "ARM-1991-2025", "processing", 10L, 10L, "use", 40,
  )

  btd <- tibble::tibble(
    year = c(2000L, 2000L),
    item_cbs_code = c(10L, 20L),
    bilateral_trade = list(
      matrix(c(0, 10, 5, 0), nrow = 2, dimnames = list(pols, pols)),
      matrix(c(0, 2, 3, 0), nrow = 2, dimnames = list(pols, pols))
    )
  )

  cbs <- tibble::tribble(
    ~year, ~polity_code, ~item_cbs_code, ~production, ~import, ~export, ~food, ~other_uses, ~stock_withdrawal, ~stock_addition,
    2000L, "AFG-1919-2025", 10L, 100, 5, 10, 20, 5, 3, 0,
    2000L, "AFG-1919-2025", 20L, 40, 3, 2, 30, 5, 0, 2,
    2000L, "ARM-1991-2025", 10L, 80, 10, 5, 15, 10, 0, 4,
    2000L, "ARM-1991-2025", 20L, 30, 2, 3, 20, 4, 1, 0,
  )

  list(su = su, btd = btd, cbs = cbs)
}

io_single_country_fixture <- function() {
  su <- tibble::tribble(
    ~year, ~polity_code, ~proc_group, ~proc_cbs_code, ~item_cbs_code, ~type, ~value,
    2000L, "ARM-1991-2025", "crop_production", 10L, 10L, "supply", 100,
    2000L, "ARM-1991-2025", "crop_production", 10L, 10L, "use", 5,
    2000L, "ARM-1991-2025", "processing", 10L, 20L, "supply", 40,
    2000L, "ARM-1991-2025", "processing", 10L, 10L, "use", 50,
  )

  m0 <- matrix(
    0,
    nrow = 1,
    ncol = 1,
    dimnames = list("ARM-1991-2025", "ARM-1991-2025")
  )
  btd <- tibble::tibble(
    year = c(2000L, 2000L),
    item_cbs_code = c(10L, 20L),
    bilateral_trade = list(m0, m0)
  )

  cbs <- tibble::tribble(
    ~year, ~polity_code, ~item_cbs_code, ~production, ~import, ~export, ~food, ~other_uses, ~stock_withdrawal, ~stock_addition,
    2000L, "ARM-1991-2025", 10L, 100, 0, 0, 30, 10, 5, 0,
    2000L, "ARM-1991-2025", 20L, 40, 0, 0, 25, 10, 0, 3,
  )

  list(su = su, btd = btd, cbs = cbs)
}

io_multi_output_fixture <- function() {
  # One processing process turns 80 of crop 10 into co-products 20 (mass 90)
  # and 21 (mass 10). Export prices 1 and 9 give value shares 90:90 = 50:50,
  # vs mass shares 90:10.
  su <- tibble::tribble(
    ~year, ~polity_code, ~proc_group, ~proc_cbs_code, ~item_cbs_code, ~type, ~value,
    2000L, "ARM-1991-2025", "crop_production", 10L, 10L, "supply", 100,
    2000L, "ARM-1991-2025", "processing", 10L, 10L, "use", 80,
    2000L, "ARM-1991-2025", "processing", 10L, 20L, "supply", 90,
    2000L, "ARM-1991-2025", "processing", 10L, 21L, "supply", 10,
  )
  m0 <- matrix(
    0,
    1,
    1,
    dimnames = list("ARM-1991-2025", "ARM-1991-2025")
  )
  btd <- tibble::tibble(
    year = rep(2000L, 3),
    item_cbs_code = c(10L, 20L, 21L),
    bilateral_trade = list(m0, m0, m0)
  )
  cbs <- tibble::tribble(
    ~year, ~polity_code, ~item_cbs_code, ~production, ~import, ~export, ~food, ~other_uses, ~stock_withdrawal, ~stock_addition,
    2000L, "ARM-1991-2025", 10L, 100, 0, 0, 20, 0, 0, 0,
    2000L, "ARM-1991-2025", 20L, 90, 0, 0, 80, 0, 0, 0,
    2000L, "ARM-1991-2025", 21L, 10, 0, 0, 9, 0, 0, 0,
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
  testthat::skip_if_not_installed("pointblank")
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
  testthat::skip_if_not_installed("pointblank")
  f <- io_two_country_fixture()
  result <- build_io_model(f$su, f$btd, f$cbs)
  labels <- result$labels[[1]]

  pointblank::expect_col_exists(
    labels,
    c(
      "polity_code",
      "reporting_polity_code",
      "reporting_polity_name",
      "reporting_polity_has_geometry",
      "item_cbs_code"
    )
  )
  testthat::expect_false("area_code" %in% names(labels))
  pointblank::expect_col_vals_not_null(labels, reporting_polity_code)
  testthat::expect_equal(
    nrow(labels),
    length(result$X[[1]])
  )
})

testthat::test_that("build_io_model returns fd_labels with correct shape", {
  testthat::skip_if_not_installed("pointblank")
  f <- io_two_country_fixture()
  result <- build_io_model(f$su, f$btd, f$cbs)
  fd_labs <- result$fd_labels[[1]]

  pointblank::expect_col_exists(
    fd_labs,
    c(
      "polity_code",
      "reporting_polity_code",
      "reporting_polity_name",
      "reporting_polity_has_geometry",
      "fd_col"
    )
  )
  testthat::expect_false("area_code" %in% names(fd_labs))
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

testthat::test_that("build_io_model refuses NA polity or item codes", {
  f <- io_two_country_fixture()
  na_item_su <- dplyr::mutate(
    f$su,
    item_cbs_code = dplyr::if_else(dplyr::row_number() == 3L, NA, item_cbs_code)
  )
  na_pol_cbs <- dplyr::mutate(
    f$cbs,
    polity_code = dplyr::if_else(
      dplyr::row_number() == 1L,
      NA_character_,
      polity_code
    )
  )
  testthat::expect_error(
    build_io_model(na_item_su, f$btd, f$cbs),
    class = "whep_error_schema_violation"
  )
  testthat::expect_error(
    build_io_model(f$su, f$btd, na_pol_cbs),
    class = "whep_error_schema_violation"
  )
})

testthat::test_that("a NA item code used to leave the model with its mass", {
  # The mechanism the NA guard closes: the item axis drops NA, and the
  # matrix builder filters the unplaceable row out, so 40 t of supply
  # disappears from the supply matrix without a message.
  f <- io_single_country_fixture()
  su <- dplyr::mutate(
    f$su,
    item_cbs_code = dplyr::if_else(dplyr::row_number() == 3L, NA, item_cbs_code)
  )
  dims <- .get_io_dims(su, f$cbs)
  supply <- .build_mr_supply(su, dims)
  full <- .build_mr_supply(f$su, .get_io_dims(f$su, f$cbs))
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
  pols <- c("AFG-1919-2025", "ARM-1991-2025", "AUS-1901-2025")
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
    dimnames = list(pols, pols)
  )

  result <- .extract_trade_matrix(
    trade,
    areas = c("ARM-1991-2025", "AFG-1919-2025")
  )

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
  testthat::skip_if_not_installed("pointblank")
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

# Sparse matrix construction and batched mutation parity ----------------

testthat::test_that(".expand_with_shares matches dense reference across shapes", {
  ref_expand <- function(flat_mat, shares_mat, n_areas, n_cols_per_area) {
    n_items <- nrow(flat_mat)
    x_exp <- flat_mat[rep(seq_len(n_items), n_areas), , drop = FALSE]
    y_exp <- shares_mat[,
      rep(seq_len(n_areas), each = n_cols_per_area),
      drop = FALSE
    ]
    Matrix::drop0(methods::as(y_exp * x_exp, "CsparseMatrix"))
  }

  # Branch 1: sparse multi-item minority (< 50% of columns have >1 item)
  n_areas <- 3L
  n_items <- 4L
  n_cpa <- 4L
  flat_sparse <- Matrix::sparseMatrix(
    i = c(1L, 2L, 3L, 1L, 4L, 2L),
    j = c(1L, 2L, 5L, 6L, 6L, 11L),
    x = c(10, 20, 30, 40, 50, 60),
    dims = c(n_items, n_areas * n_cpa),
    repr = "C"
  )
  shares_sparse <- Matrix::sparseMatrix(
    i = c(1L, 5L, 9L, 2L, 6L, 3L, 11L, 4L, 8L, 12L),
    j = c(1L, 1L, 1L, 1L, 3L, 2L, 2L, 2L, 2L, 2L),
    x = c(0.5, 0.3, 0.2, 1.0, 0.4, 0.7, 0.3, 0.1, 0.4, 0.5),
    dims = c(n_areas * n_items, n_areas),
    repr = "C"
  )
  got1 <- whep:::.expand_with_shares(flat_sparse, shares_sparse, n_areas, n_cpa)
  ref1 <- ref_expand(flat_sparse, shares_sparse, n_areas, n_cpa)
  testthat::expect_s4_class(got1, "dgCMatrix")
  testthat::expect_true(methods::validObject(got1))
  testthat::expect_equal(dim(got1), dim(ref1))
  testthat::expect_equal(Matrix::nnzero(got1), Matrix::nnzero(ref1))
  testthat::expect_equal(as.matrix(got1), as.matrix(ref1), tolerance = 1e-12)

  # Branch 2: multi-item majority (>= 50% of columns have >1 item) + dimnames
  flat_dense_cols <- Matrix::sparseMatrix(
    i = c(1L, 2L, 3L, 2L, 4L, 1L, 3L),
    j = c(1L, 1L, 2L, 2L, 3L, 3L, 4L),
    x = c(5, 7, 11, 13, 17, 19, 23),
    dims = c(4L, 4L),
    dimnames = list(paste0("i", 1:4), paste0("c", 1:4)),
    repr = "C"
  )
  shares_named <- Matrix::sparseMatrix(
    i = c(1L, 5L, 2L, 6L, 3L, 7L, 4L, 8L),
    j = c(1L, 1L, 1L, 2L, 2L, 1L, 2L, 2L),
    x = c(0.6, 0.4, 1.0, 0.8, 0.5, 0.5, 0.2, 0.8),
    dims = c(8L, 2L),
    dimnames = list(paste0("r", 1:8), c("A1", "A2")),
    repr = "C"
  )
  got2 <- whep:::.expand_with_shares(flat_dense_cols, shares_named, 2L, 2L)
  ref2 <- ref_expand(flat_dense_cols, shares_named, 2L, 2L)
  testthat::expect_true(methods::validObject(got2))
  testthat::expect_identical(dimnames(got2), dimnames(ref2))
  testthat::expect_equal(as.matrix(got2), as.matrix(ref2), tolerance = 1e-12)

  # Symmetric dense input (coercion to dgCMatrix must not lose triangle)
  flat_sym <- diag(c(2, 3))
  shares_sym <- matrix(c(0.5, 0.2, 0.5, 0.8, 0.1, 0.3, 0.9, 0.7), 4L, 2L)
  got_sym <- whep:::.expand_with_shares(flat_sym, shares_sym, 2L, 1L)
  ref_sym <- ref_expand(flat_sym, shares_sym, 2L, 1L)
  testthat::expect_s4_class(got_sym, "dgCMatrix")
  testthat::expect_equal(
    as.matrix(got_sym),
    as.matrix(ref_sym),
    tolerance = 1e-12
  )

  # Non-overlapping nonzeros and empty inputs return valid zero dgCMatrix
  flat_disj <- Matrix::sparseMatrix(
    i = 1L,
    j = 1L,
    x = 5,
    dims = c(2L, 2L),
    repr = "C"
  )
  shares_disj <- Matrix::sparseMatrix(
    i = 2L,
    j = 2L,
    x = 1,
    dims = c(4L, 2L),
    repr = "C"
  )
  got_disj <- whep:::.expand_with_shares(flat_disj, shares_disj, 2L, 1L)
  testthat::expect_s4_class(got_disj, "dgCMatrix")
  testthat::expect_equal(dim(got_disj), c(4L, 2L))
  testthat::expect_equal(Matrix::nnzero(got_disj), 0L)

  flat_zero <- Matrix::sparseMatrix(
    i = integer(0L),
    j = integer(0L),
    x = numeric(0L),
    dims = c(2L, 2L),
    repr = "C"
  )
  got_zero <- whep:::.expand_with_shares(flat_zero, shares_disj, 2L, 1L)
  testthat::expect_s4_class(got_zero, "dgCMatrix")
  testthat::expect_equal(Matrix::nnzero(got_zero), 0L)
})

testthat::test_that(".merge_stock_into_fd batches sparse updates and drops exact zeros", {
  dims <- list(
    areas = c("ESP-1800-2025", "FRA-1800-2025"),
    items = c(10L, 20L),
    n_areas = 2L,
    n_items = 2L
  )
  fd_cols <- c("food", "stock_addition")
  cbs_yr <- tibble::tribble(
    ~polity_code,    ~item_cbs_code, ~stock_withdrawal,
    "ESP-1800-2025", 10L,            5,
    "ESP-1800-2025", 20L,            0,
    "FRA-1800-2025", 10L,            12,
    "FRA-1800-2025", 20L,            4
  )
  y_sp <- Matrix::sparseMatrix(
    i = c(1L, 1L, 3L, 4L),
    j = c(1L, 2L, 4L, 4L),
    x = c(30, 5, 10, 9),
    dims = c(4L, 4L),
    repr = "C"
  )
  got_sp <- whep:::.merge_stock_into_fd(y_sp, cbs_yr, NULL, dims, fd_cols)
  got_dn <- whep:::.merge_stock_into_fd(
    as.matrix(y_sp),
    cbs_yr,
    NULL,
    dims,
    fd_cols
  )

  testthat::expect_s4_class(got_sp, "dgCMatrix")
  testthat::expect_true(methods::validObject(got_sp))
  # Entry (1, 2) cancelled 5 - 5 = 0 and was dropped from stored nonzeros
  testthat::expect_equal(got_sp[1L, 2L], 0)
  testthat::expect_equal(got_sp[3L, 4L], -2)
  testthat::expect_equal(got_sp[4L, 4L], 5)
  testthat::expect_equal(as.matrix(got_sp), got_dn, tolerance = 1e-12)
  testthat::expect_equal(length(got_sp@x), Matrix::nnzero(got_sp))
})

testthat::test_that(".rebalance_diagonal matches sparse and dense paths and conserves X", {
  # 2 areas x 2 items = 4 sectors; 2 fd_cols -> Y is 4 x 4
  dims <- list(
    areas = c("A1", "A2"),
    items = c(10L, 20L),
    n_areas = 2L,
    n_items = 2L
  )
  fd_cols <- c("food", "other_uses")
  # Sector 1 (A1, item 10): diag=50, off-diag Z[1,2]=-10, dom Y=(12, 8) ->
  #   X = 50 - 10 + 20 = 60? Need diag >= X with positive domestic Y:
  #   put off-diag Z = 0, foreign Y[1, 3] = -25, dom Y[1, 1:2] = (12, 8) ->
  #   X[1] = 50 + (20 - 25) = 45 <= diag(50), domestic Y sum = 20 > 0!
  # Sector 3 (A2, item 10): diag=60, dom Y[3, 3:4] = (-3, -2) ->
  #   X[3] = 55 <= diag(60), domestic Y sum = -5 <= 0 -> global fallback!
  #   Global for item 10 = (12 - 3, 8 - 2) = (9, 6), sum = 15 > 0.
  # Sector 4 (A2, item 20): diag=40, dom Y[4, 3:4] = (-5, -5) ->
  #   X[4] = 30 <= diag(40), global for item 20 = (-5, -5) <= 0 -> skipped!
  z_sp <- Matrix::sparseMatrix(
    i = c(1L, 2L, 3L, 4L),
    j = c(1L, 2L, 3L, 4L),
    x = c(50, 10, 60, 40),
    dims = c(4L, 4L),
    repr = "C"
  )
  y_sp <- Matrix::sparseMatrix(
    i = c(1L, 1L, 1L, 2L, 3L, 3L, 4L, 4L),
    j = c(1L, 2L, 3L, 1L, 3L, 4L, 3L, 4L),
    x = c(12, 8, -25, 5, -3, -2, -5, -5),
    dims = c(4L, 4L),
    repr = "C"
  )
  x_before <- as.numeric(Matrix::rowSums(z_sp) + Matrix::rowSums(y_sp))

  res_sp <- whep:::.rebalance_diagonal(z_sp, y_sp, dims, fd_cols)
  res_dn <- whep:::.rebalance_diagonal(
    as.matrix(z_sp),
    as.matrix(y_sp),
    dims,
    fd_cols
  )

  testthat::expect_s4_class(res_sp$Z, "dgCMatrix")
  testthat::expect_s4_class(res_sp$Y, "dgCMatrix")
  testthat::expect_true(methods::validObject(res_sp$Z))
  testthat::expect_true(methods::validObject(res_sp$Y))
  testthat::expect_equal(as.matrix(res_sp$Z), res_dn$Z, tolerance = 1e-12)
  testthat::expect_equal(as.matrix(res_sp$Y), res_dn$Y, tolerance = 1e-12)

  # Sector 1 used domestic shares (12/20, 8/20) on bal = 40
  testthat::expect_equal(res_sp$Z[1L, 1L], 10)
  testthat::expect_equal(res_sp$Y[1L, 1L], 12 + 40 * 12 / 20, tolerance = 1e-12)
  testthat::expect_equal(res_sp$Y[1L, 2L], 8 + 40 * 8 / 20, tolerance = 1e-12)
  # Sector 3 fell back to global item-10 shares (9/15, 6/15) on bal = 48
  testthat::expect_equal(res_sp$Z[3L, 3L], 12)
  testthat::expect_equal(res_sp$Y[3L, 3L], -3 + 48 * 9 / 15, tolerance = 1e-12)
  testthat::expect_equal(res_sp$Y[3L, 4L], -2 + 48 * 6 / 15, tolerance = 1e-12)
  # Sector 4 skipped (global sum <= 0)
  testthat::expect_equal(res_sp$Z[4L, 4L], 40)

  # Total output X is strictly conserved for every sector
  x_after <- as.numeric(Matrix::rowSums(res_sp$Z) + Matrix::rowSums(res_sp$Y))
  testthat::expect_equal(x_after, x_before, tolerance = 1e-12)
})

testthat::test_that(".fix_negative_output adjusts first negative Y col with empty cols", {
  # 4 sectors x 5 Y columns; cols 1 and 3 are completely empty (tests findInterval)
  z_sp <- Matrix::sparseMatrix(
    i = c(1L, 2L, 3L, 4L),
    j = c(1L, 2L, 3L, 4L),
    x = c(5, 2, 10, -4),
    dims = c(4L, 4L),
    repr = "C"
  )
  # Row 1: negative in cols 2 and 4 -> must adjust col 2 (first negative)
  # Row 2: negative only in col 5 -> must adjust col 5
  # Row 3: positive X -> untouched
  # Row 4: negative X from Z, positive Y -> untouched
  y_sp <- Matrix::sparseMatrix(
    i = c(1L, 1L, 2L, 3L, 4L),
    j = c(2L, 4L, 5L, 2L, 5L),
    x = c(-10, -8, -7, 20, 1),
    dims = c(4L, 5L),
    repr = "C"
  )
  res_sp <- whep:::.fix_negative_output(z_sp, y_sp)
  res_dn <- whep:::.fix_negative_output(as.matrix(z_sp), as.matrix(y_sp))

  testthat::expect_s4_class(res_sp$Y, "dgCMatrix")
  testthat::expect_true(methods::validObject(res_sp$Y))
  testthat::expect_equal(as.matrix(res_sp$Y), res_dn$Y, tolerance = 1e-12)
  testthat::expect_equal(res_sp$X, res_dn$X, tolerance = 1e-12)
  # Row 1 deficit = 13 added to col 2 (-10 + 13 = 3), col 4 stays -8
  testthat::expect_equal(res_sp$Y[1L, 2L], 3)
  testthat::expect_equal(res_sp$Y[1L, 4L], -8)
  # Row 2 deficit = 5 added to col 5 (-7 + 5 = -2)
  testthat::expect_equal(res_sp$Y[2L, 5L], -2)
  # Row 4 had no negative Y entry so stays negative (-3)
  testthat::expect_equal(res_sp$X, c(0, 0, 30, -3), tolerance = 1e-12)
})

testthat::test_that(".build_shares_matrix handles sparse, dense, diagonal, and empty blocks", {
  shares <- list(
    "10" = Matrix::Diagonal(x = c(0.9, 0.8)),
    "20" = Matrix::sparseMatrix(
      i = c(1L, 2L),
      j = c(2L, 1L),
      x = c(0.4, 0.6),
      dims = c(2L, 2L),
      repr = "C"
    ),
    "30" = matrix(0, nrow = 2L, ncol = 2L)
  )
  got <- whep:::.build_shares_matrix(shares, c(10L, 20L, 30L), 2L, 3L)
  testthat::expect_s4_class(got, "dgCMatrix")
  testthat::expect_true(methods::validObject(got))
  testthat::expect_equal(dim(got), c(6L, 2L))
  testthat::expect_equal(as.numeric(got[1L, ]), c(0.9, 0))
  testthat::expect_equal(as.numeric(got[2L, ]), c(0, 0.4))
  testthat::expect_equal(as.numeric(got[3L, ]), c(0, 0))
  testthat::expect_equal(as.numeric(got[4L, ]), c(0, 0.8))
  testthat::expect_equal(as.numeric(got[5L, ]), c(0.6, 0))
  testthat::expect_equal(as.numeric(got[6L, ]), c(0, 0))

  empty <- whep:::.build_shares_matrix(list(), integer(0L), 2L, 0L)
  testthat::expect_s4_class(empty, "dgCMatrix")
  testthat::expect_equal(dim(empty), c(0L, 2L))
})

testthat::test_that("polity-native build_io_model preserves footprint conservation invariants", {
  f <- io_three_polity_fixture()
  io <- whep::build_io_model(f$su, f$btd_long, f$cbs)
  z_mat <- io$Z[[1L]]
  y_mat <- io$Y[[1L]]
  x_vec <- io$X[[1L]]
  labels <- io$labels[[1L]]
  ext <- c(100, 0, 80, 0, 60, 0)

  l_inv <- whep::compute_leontief_inverse(z_mat, x_vec, max_column_sum = 100)
  fp <- whep::compute_footprint(
    l_inv = l_inv,
    x_vec = x_vec,
    y_mat = y_mat,
    extensions = ext,
    labels = labels
  )
  cons <- whep::check_footprint_conservation(fp, ext, labels, x_vec)
  testthat::expect_true(all(cons$status == "ok"))
  testthat::expect_no_error(
    whep::assert_footprint_invariants(fp, ext, labels, x_vec)
  )
})

# CBS physical gap reconciliation (whep#1625) ---------------------------

io_gap_reconciliation_fixture <- function() {
  # Two polities (ESP, FRA), three items:
  # - 2563 (olives): ESP has supply 5984, processing 8219, food 476, losses 402
  #   (total uses 9097, deficit 3113 -- mirroring Spain olives 2015 in #1625).
  # - 2580 (olive oil): processed from 2563, exported partially to FRA.
  # - 2511 (wheat): ESP has supply 100, stock_addition 10, other_uses 15,
  #   processing 20, food 60, seed 10, feed 15 (total uses 130, deficit 30).
  pols <- c("ESP-1800-2025", "FRA-1800-2025")
  su <- tibble::tribble(
    ~year, ~polity_code,    ~proc_group,       ~proc_cbs_code, ~item_cbs_code, ~type,    ~value,
    2015L, "ESP-1800-2025", "crop_production", 2563L,          2563L,          "supply", 5984,
    2015L, "ESP-1800-2025", "processing",      2563L,          2563L,          "use",    8219,
    2015L, "ESP-1800-2025", "processing",      2563L,          2580L,          "supply", 1200,
    2015L, "ESP-1800-2025", "crop_production", 2511L,          2511L,          "supply", 100,
    2015L, "ESP-1800-2025", "crop_production", 2511L,          2511L,          "use",    10,
    2015L, "ESP-1800-2025", "husbandry",       961L,           2511L,          "use",    15,
    2015L, "ESP-1800-2025", "husbandry",       961L,           961L,           "supply", 50,
    2015L, "ESP-1800-2025", "processing",      2511L,          2511L,          "use",    20,
    2015L, "ESP-1800-2025", "processing",      2511L,          2513L,          "supply", 16,
    2015L, "FRA-1800-2025", "crop_production", 2511L,          2511L,          "supply", 80,
    2015L, "FRA-1800-2025", "crop_production", 2511L,          2511L,          "use",    5
  )

  btd_long <- tibble::tribble(
    ~year, ~polity_code,    ~partner_polity_code, ~item_cbs_code, ~value,
    2015L, "ESP-1800-2025", "FRA-1800-2025",      2580L,          400
  )

  cbs <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~production, ~import, ~export, ~stock_withdrawal, ~stock_addition, ~food, ~feed, ~seed, ~processing, ~other_uses, ~losses, ~tourist_consumption, ~residuals, ~balance_discrepancy,
    2015L, "ESP-1800-2025", 2563L,          5984,        0,       0,       0,                 0,               476,   0,     0,     8219,        0,           402,     0,                    -3113,      0,
    2015L, "ESP-1800-2025", 2580L,          1200,        0,       400,     0,                 0,               750,   0,     0,     0,           50,          0,       0,                    0,          0,
    2015L, "ESP-1800-2025", 2511L,          100,         0,       0,       0,                 10,              60,    15,    10,    20,          15,          0,       0,                    -20,        -10,
    2015L, "ESP-1800-2025", 2513L,          16,          0,       0,       0,                 0,               16,    0,     0,     0,           0,           0,       0,                    0,          0,
    2015L, "ESP-1800-2025", 961L,           50,          0,       0,       0,                 0,               50,    0,     0,     0,           0,           0,       0,                    0,          0,
    2015L, "FRA-1800-2025", 2580L,          0,           400,     0,       0,                 0,               380,   0,     0,     0,           20,          0,       0,                    0,          0,
    2015L, "FRA-1800-2025", 2511L,          80,          0,       0,       0,                 0,               70,    0,     5,     0,           5,           0,       0,                    0,          0
  )

  list(su = su, btd_long = btd_long, cbs = cbs, pols = pols)
}

testthat::test_that("gap_reconciliation defaults to 'none' with exact parity and provenance", {
  f <- io_gap_reconciliation_fixture()
  io_default <- whep::build_io_model(f$su, f$btd_long, f$cbs)
  io_none <- whep::build_io_model(
    f$su,
    f$btd_long,
    f$cbs,
    gap_reconciliation = "none"
  )

  testthat::expect_identical(io_default$method_gap_reconciliation, "none")
  testthat::expect_identical(io_default, io_none)
})

testthat::test_that(".reconcile_io_cbs_gaps applies FABIO sequential order with conservation", {
  cbs <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~production, ~import, ~export, ~stock_withdrawal, ~stock_addition, ~other_uses, ~processing, ~food, ~feed, ~seed, ~losses, ~tourist_consumption,
    # 1: absorbed solely by stock_addition (deficit = 10)
    2015L, "ESP-1800-2025", 1L,             100,         0,       0,       0,                 30,              20,          20,          40,    0,     0,     0,       0,
    # 2: exhausts stock_addition (10) + trims other_uses by 15 (deficit = 25)
    2015L, "ESP-1800-2025", 2L,             100,         0,       0,       0,                 10,              25,          20,          70,    0,     0,     0,       0,
    # 3: exhausts stock_addition (5) + other_uses (10) + trims processing by 10 (deficit = 25)
    2015L, "ESP-1800-2025", 3L,             100,         0,       0,       0,                 5,               10,          40,          70,    0,     0,     0,       0,
    # 4: exhausts sa (5) + other (5) + proc (10) + 50% proportional cut on remaining 100 (deficit = 70)
    2015L, "ESP-1800-2025", 4L,             50,          0,       0,       0,                 5,               5,           10,          40,    30,    10,    15,      5,
    # 5: deficit (40) exceeds all reducible uses (30) -> all uses drop to 0, none negative
    2015L, "ESP-1800-2025", 5L,             0,           0,       10,      0,                 5,               5,           0,           20,    0,     0,     0,       0,
    # 6: surplus row (supply 120 > uses 90) -> completely untouched
    2015L, "ESP-1800-2025", 6L,             100,         20,      0,       0,                 10,              10,          20,          50,    0,     0,     0,       0,
    # 7: unobserved stock (NA) -> stays NA, deficit (20) absorbed from other_uses
    2015L, "ESP-1800-2025", 7L,             100,         0,       0,       NA_real_,          NA_real_,        40,          0,           80,    0,     0,     0,       0
  )

  # "none" is bit-for-bit identical
  testthat::expect_identical(
    whep:::.reconcile_io_cbs_gaps(cbs, "none"),
    cbs
  )

  got <- whep:::.reconcile_io_cbs_gaps(cbs, "fabio")

  # Row 1: only stock_addition trimmed (30 -> 20)
  testthat::expect_equal(got$stock_addition[1], 20)
  testthat::expect_equal(got$other_uses[1], 20)
  testthat::expect_equal(got$processing[1], 20)
  testthat::expect_equal(got$food[1], 40)

  # Row 2: stock_addition -> 0, other_uses -> 10, processing/food untouched
  testthat::expect_equal(got$stock_addition[2], 0)
  testthat::expect_equal(got$other_uses[2], 10)
  testthat::expect_equal(got$processing[2], 20)
  testthat::expect_equal(got$food[2], 70)

  # Row 3: stock_addition -> 0, other_uses -> 0, processing -> 30, food untouched
  testthat::expect_equal(got$stock_addition[3], 0)
  testthat::expect_equal(got$other_uses[3], 0)
  testthat::expect_equal(got$processing[3], 30)
  testthat::expect_equal(got$food[3], 70)

  # Row 4: stages 1-3 -> 0; remaining uses halved proportionally
  testthat::expect_equal(got$stock_addition[4], 0)
  testthat::expect_equal(got$other_uses[4], 0)
  testthat::expect_equal(got$processing[4], 0)
  testthat::expect_equal(got$food[4], 20)
  testthat::expect_equal(got$feed[4], 15)
  testthat::expect_equal(got$seed[4], 5)
  testthat::expect_equal(got$losses[4], 7.5)
  testthat::expect_equal(got$tourist_consumption[4], 2.5)

  # Row 5: floored at 0 (no negative use created)
  use_cols <- c(
    "stock_addition",
    "other_uses",
    "processing",
    "food",
    "feed",
    "seed",
    "losses",
    "tourist_consumption"
  )
  for (col in use_cols) {
    testthat::expect_equal(got[[col]][5], 0)
    vals <- got[[col]]
    testthat::expect_true(all(vals[!is.na(vals)] >= 0))
  }

  # Row 6: surplus untouched
  testthat::expect_identical(got[6, ], cbs[6, ])

  # Row 7: unobserved stock stays NA, other_uses absorbed the 20 deficit
  testthat::expect_true(is.na(got$stock_addition[7]))
  testthat::expect_true(is.na(got$stock_withdrawal[7]))
  testthat::expect_equal(got$other_uses[7], 20)
  testthat::expect_equal(got$food[7], 80)

  # Conservation invariant: mass absorbed == min(deficit, total_reducible_uses)
  avail <- cbs$production +
    cbs$import +
    dplyr::coalesce(cbs$stock_withdrawal, 0) -
    cbs$export
  before_u <- rowSums(
    dplyr::mutate(
      dplyr::select(cbs, dplyr::all_of(use_cols)),
      dplyr::across(dplyr::everything(), ~ dplyr::coalesce(.x, 0))
    )
  )
  after_u <- rowSums(
    dplyr::mutate(
      dplyr::select(got, dplyr::all_of(use_cols)),
      dplyr::across(dplyr::everything(), ~ dplyr::coalesce(.x, 0))
    )
  )
  deficit <- pmax(before_u - avail, 0)
  testthat::expect_equal(before_u - after_u, pmin(deficit, before_u))

  # Physical supply-use balance closes on every row with non-negative supply
  # and observed stock (rows 1..4)
  bal <- whep::check_supply_use_balance(got[1:4, ])
  testthat::expect_true(all(bal$balanced))
})

testthat::test_that(".reconcile_io_cbs_gaps processing_cap trims only processing overrun", {
  cbs <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~production, ~import, ~export, ~stock_withdrawal, ~stock_addition, ~other_uses, ~processing, ~food, ~losses,
    # Pure Spain olives processing overrun: supply 5984, processing 8219 -> 5984
    2015L, "ESP-1800-2025", 2563L,          5984,        0,       0,       0,                 0,               0,           8219,        0,     0,
    # Spain olives with food + losses: deficit = 3113 -> processing 8219 -> 5106, others untouched
    2015L, "ESP-1800-2025", 2564L,          5984,        0,       0,       0,                 0,               0,           8219,        476,   402,
    # Deficit (45) > processing (30) with positive stock_addition & other_uses:
    # only processing drops 30 -> 0; stock_addition, other_uses, food untouched
    2015L, "ESP-1800-2025", 2511L,          80,          0,       0,       0,                 15,              20,          30,          60,    0,
    # Non-deficit row -> untouched
    2015L, "ESP-1800-2025", 2580L,          100,         0,       0,       0,                 0,               10,          40,          40,    0
  )

  got <- whep:::.reconcile_io_cbs_gaps(cbs, "processing_cap")

  testthat::expect_equal(got$processing, c(5984, 5106, 0, 40))
  testthat::expect_identical(got$stock_addition, cbs$stock_addition)
  testthat::expect_identical(got$other_uses, cbs$other_uses)
  testthat::expect_identical(got$food, cbs$food)
  testthat::expect_identical(got$losses, cbs$losses)
})

testthat::test_that("build_io_model propagates gap reconciliation into Z, Y and footprints", {
  f <- io_gap_reconciliation_fixture()
  io_none <- whep::build_io_model(
    f$su,
    f$btd_long,
    f$cbs,
    gap_reconciliation = "none"
  )
  io_proc <- whep::build_io_model(
    f$su,
    f$btd_long,
    f$cbs,
    gap_reconciliation = "processing_cap"
  )
  io_fabio <- whep::build_io_model(
    f$su,
    f$btd_long,
    f$cbs,
    gap_reconciliation = "fabio"
  )

  testthat::expect_equal(io_none$method_gap_reconciliation, "none")
  testthat::expect_equal(io_proc$method_gap_reconciliation, "processing_cap")
  testthat::expect_equal(io_fabio$method_gap_reconciliation, "fabio")

  labs <- io_none$labels[[1L]]
  idx_olives <- which(
    labs$polity_code == "ESP-1800-2025" & labs$item_cbs_code == 2563L
  )
  idx_oil <- which(
    labs$polity_code == "ESP-1800-2025" & labs$item_cbs_code == 2580L
  )
  idx_wheat <- which(
    labs$polity_code == "ESP-1800-2025" & labs$item_cbs_code == 2511L
  )
  idx_flour <- which(
    labs$polity_code == "ESP-1800-2025" & labs$item_cbs_code == 2513L
  )

  # Olives -> olive oil Z flow drops from 8219 to 5106 under both modes
  testthat::expect_equal(io_none$Z[[1L]][idx_olives, idx_oil], 8219)
  testthat::expect_equal(io_proc$Z[[1L]][idx_olives, idx_oil], 5106)
  testthat::expect_equal(io_fabio$Z[[1L]][idx_olives, idx_oil], 5106)

  # Wheat (deficit 30, sa 10, other 15, proc 20):
  # - processing_cap wipes wheat processing (20 -> 0), leaves Y unchanged!
  # - fabio absorbs sa (10) + other (15) + proc (5 -> 15), reducing wheat Y by 25!
  testthat::expect_equal(io_none$Z[[1L]][idx_wheat, idx_flour], 20)
  testthat::expect_equal(io_proc$Z[[1L]][idx_wheat, idx_flour], 0)
  testthat::expect_equal(io_fabio$Z[[1L]][idx_wheat, idx_flour], 15)
  testthat::expect_equal(
    as.matrix(io_proc$Y[[1L]]),
    as.matrix(io_none$Y[[1L]])
  )
  testthat::expect_equal(
    sum(io_none$Y[[1L]][idx_wheat, ]) - sum(io_fabio$Y[[1L]][idx_wheat, ]),
    25
  )

  # Footprint conservation & invariants hold under all three modes
  ext <- numeric(nrow(labs))
  ext[idx_olives] <- 2500
  ext[idx_wheat] <- 100
  ext[which(
    labs$polity_code == "FRA-1800-2025" & labs$item_cbs_code == 2511L
  )] <- 80

  fp_by_mode <- purrr::map(
    list(none = io_none, processing_cap = io_proc, fabio = io_fabio),
    function(io) {
      l_inv <- whep::compute_leontief_inverse(
        io$Z[[1L]],
        io$X[[1L]],
        max_column_sum = 100
      )
      fp <- whep::compute_footprint(
        l_inv = l_inv,
        x_vec = io$X[[1L]],
        y_mat = io$Y[[1L]],
        extensions = ext,
        labels = io$labels[[1L]],
        fd_labels = io$fd_labels[[1L]]
      )
      cons <- whep::check_footprint_conservation(
        fp,
        ext,
        io$labels[[1L]],
        io$X[[1L]]
      )
      testthat::expect_true(all(cons$status == "ok"))
      testthat::expect_no_error(
        whep::assert_footprint_invariants(
          fp,
          ext,
          io$labels[[1L]],
          io$X[[1L]]
        )
      )
      fp
    }
  )

  # Trimming Spain olive processing overrun shifts land footprint from olive
  # oil (2580) toward direct table olives (2563)
  oil_fp <- purrr::map_dbl(fp_by_mode, function(fp) {
    sum(fp$value[fp$origin_item == 2563L & fp$target_item == 2580L])
  })
  testthat::expect_lt(oil_fp[["processing_cap"]], oil_fp[["none"]])
  testthat::expect_equal(oil_fp[["fabio"]], oil_fp[["processing_cap"]])
})

testthat::test_that("fabio stage-4 proportional cuts propagate into seed and feed Z flows", {
  # Wheat supply 50 against food 40, seed 20, feed 40 (no stock/other/proc):
  # deficit = 50 -> 50% proportional cut across food (20), seed (10), feed (20).
  su <- tibble::tribble(
    ~year, ~polity_code,    ~proc_group,       ~proc_cbs_code, ~item_cbs_code, ~type,    ~value,
    2015L, "ESP-1800-2025", "crop_production", 2511L,          2511L,          "supply", 50,
    2015L, "ESP-1800-2025", "crop_production", 2511L,          2511L,          "use",    20,
    2015L, "ESP-1800-2025", "husbandry",       961L,           2511L,          "use",    40,
    2015L, "ESP-1800-2025", "husbandry",       961L,           961L,           "supply", 30
  )
  m0 <- matrix(
    0,
    nrow = 1L,
    ncol = 1L,
    dimnames = list("ESP-1800-2025", "ESP-1800-2025")
  )
  btd <- tibble::tibble(
    year = c(2015L, 2015L),
    item_cbs_code = c(2511L, 961L),
    bilateral_trade = list(m0, m0)
  )
  cbs <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~production, ~import, ~export, ~stock_withdrawal, ~stock_addition, ~food, ~feed, ~seed, ~processing, ~other_uses,
    2015L, "ESP-1800-2025", 2511L,          50,          0,       0,       0,                 0,               40,    40,    20,    0,           0,
    2015L, "ESP-1800-2025", 961L,           30,          0,       0,       0,                 0,               30,    0,     0,     0,           0
  )

  io_none <- whep::build_io_model(su, btd, cbs, gap_reconciliation = "none")
  io_proc <- whep::build_io_model(
    su,
    btd,
    cbs,
    gap_reconciliation = "processing_cap"
  )
  io_fabio <- whep::build_io_model(su, btd, cbs, gap_reconciliation = "fabio")

  labs <- io_none$labels[[1L]]
  idx_w <- which(labs$item_cbs_code == 2511L)
  idx_c <- which(labs$item_cbs_code == 961L)

  # processing_cap leaves non-processing rows identical to none
  testthat::expect_equal(as.matrix(io_proc$Z[[1L]]), as.matrix(io_none$Z[[1L]]))
  testthat::expect_equal(as.matrix(io_proc$Y[[1L]]), as.matrix(io_none$Y[[1L]]))

  # fabio halves seed (20 -> 10), feed (40 -> 20), and food (40 -> 20)
  testthat::expect_equal(io_fabio$Z[[1L]][idx_w, idx_w], 10)
  testthat::expect_equal(io_fabio$Z[[1L]][idx_w, idx_c], 20)
  testthat::expect_equal(sum(io_fabio$Y[[1L]][idx_w, ]), 20)
  testthat::expect_equal(
    sum(io_fabio$Z[[1L]][idx_w, ]) + sum(io_fabio$Y[[1L]][idx_w, ]),
    50
  )
})

testthat::test_that("gap_reconciliation forwards through sparse multi-year helper", {
  f <- io_gap_reconciliation_fixture()
  su2 <- dplyr::bind_rows(f$su, dplyr::mutate(f$su, year = 2017L))
  btd2 <- dplyr::bind_rows(f$btd_long, dplyr::mutate(f$btd_long, year = 2017L))
  cbs2 <- dplyr::bind_rows(f$cbs, dplyr::mutate(f$cbs, year = 2017L))

  out <- whep:::.build_io_sparse_years(
    supply_use = su2,
    bilateral_trade = btd2,
    cbs = cbs2,
    years = c(2015L, 2017L),
    endogenize_losses = FALSE,
    gap_reconciliation = "processing_cap"
  )
  testthat::expect_equal(out$year, c(2015L, 2017L))
  testthat::expect_equal(
    out$method_gap_reconciliation,
    c("processing_cap", "processing_cap")
  )
})

testthat::test_that("gap_reconciliation validates mode, required columns, and empty inputs", {
  f <- io_two_country_fixture()

  testthat::expect_error(
    whep::build_io_model(f$su, f$btd, f$cbs, gap_reconciliation = "invalid")
  )
  testthat::expect_error(
    whep:::.reconcile_io_cbs_gaps(f$cbs, "invalid")
  )
  testthat::expect_error(
    whep::build_io_model(
      f$su,
      f$btd,
      dplyr::select(f$cbs, -"import"),
      gap_reconciliation = "fabio"
    ),
    class = "whep_error_schema_violation"
  )

  empty_cbs <- f$cbs[0L, ]
  for (mode in c("none", "fabio", "processing_cap")) {
    res <- whep:::.reconcile_io_cbs_gaps(empty_cbs, mode)
    testthat::expect_equal(nrow(res), 0L)
    testthat::expect_identical(names(res), names(empty_cbs))
  }
})

testthat::test_that(".build_shares_matrix_direct matches .build_trade_shares + .build_shares_matrix", {
  pols <- c("AFG-1919-2025", "ARM-1991-2025", "ESP-1800-2025")
  m1 <- matrix(
    c(0, 10, 0, 5, 0, 3, 2, 0, 0),
    nrow = 3,
    dimnames = list(rev(pols), rev(pols))
  )
  m2 <- matrix(
    c(0, NA_real_, 4, 0),
    nrow = 2,
    dimnames = list(pols[1:2], pols[1:2])
  )
  btd <- tibble::tibble(
    year = c(2015L, 2015L),
    item_cbs_code = c(10L, 20L),
    bilateral_trade = list(m1, m2)
  )
  cbs_yr <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~production, ~export, ~stock_withdrawal,
    2015L, "AFG-1919-2025", 10L,            100,         10,      5,
    2015L, "ARM-1991-2025", 10L,            50,          5,       0,
    2015L, "ESP-1800-2025", 10L,            80,          20,      NA_real_,
    2015L, "AFG-1919-2025", 20L,            40,          0,       0,
    2015L, "ARM-1991-2025", 20L,            30,          0,       0
  )
  dims <- list(
    areas = pols,
    items = c(10L, 20L, 30L),
    n_areas = 3L,
    n_items = 3L
  )
  ref_ts <- whep:::.build_trade_shares(btd, cbs_yr, dims)
  ref_sm <- whep:::.build_shares_matrix(
    ref_ts,
    dims$items,
    dims$n_areas,
    dims$n_items
  )
  dir_sm <- whep:::.build_shares_matrix_direct(btd, cbs_yr, dims)
  testthat::expect_equal(
    as.matrix(dir_sm),
    as.matrix(ref_sm),
    tolerance = 1e-15
  )
})

testthat::test_that(".btd_long_to_matrices aggregates duplicates and build_io_model carries restricted provenance", {
  btd_long <- whep::whep_carry_access(
    tibble::tribble(
      ~year, ~polity_code,    ~partner_polity_code, ~item_cbs_code, ~value,   ~data_access,
      2000L, "AFG-1919-2025", "ARM-1991-2025",      10L,            4,        "restricted",
      2000L, "AFG-1919-2025", "ARM-1991-2025",      10L,            6,        "restricted",
      2000L, "AFG-1919-2025", "AFG-1919-2025",      10L,            99,       "restricted",
      2000L, "ARM-1991-2025", "AFG-1919-2025",      10L,            NA_real_, "restricted"
    )
  )
  mats <- whep:::.btd_long_to_matrices(btd_long)
  testthat::expect_identical(whep::whep_data_access(mats), "restricted")
  m <- mats$bilateral_trade[[1L]]
  testthat::expect_equal(m["AFG-1919-2025", "ARM-1991-2025"], 10)
  testthat::expect_equal(m["AFG-1919-2025", "AFG-1919-2025"], 0)
  testthat::expect_equal(m["ARM-1991-2025", "AFG-1919-2025"], 0)

  f <- io_two_country_fixture()
  cbs_r <- whep::whep_carry_access(
    dplyr::mutate(f$cbs, data_access = "restricted")
  )
  io_r <- suppressMessages(whep::build_io_model(f$su, f$btd, cbs_r))
  testthat::expect_identical(whep::whep_data_access(io_r), "restricted")
})

# Invariants, edge cases, data.table parity, and mocked readers ---------

testthat::test_that("multi-year build matches single-year builds and is deterministic", {
  f <- io_three_polity_fixture()
  su_multi <- dplyr::bind_rows(f$su, dplyr::mutate(f$su, year = 2016L))
  btd_multi <- dplyr::bind_rows(
    f$btd_long,
    dplyr::mutate(f$btd_long, year = 2016L)
  )
  cbs_multi <- dplyr::bind_rows(f$cbs, dplyr::mutate(f$cbs, year = 2016L))
  prices_multi <- tibble::tribble(
    ~year, ~element, ~item_cbs_code, ~price,
    2015L, "export", 2511L,          1,
    2015L, "export", 2513L,          4,
    2016L, "export", 2511L,          2,
    2016L, "export", 2513L,          5
  )

  io_a <- suppressMessages(whep::build_io_model(
    su_multi,
    btd_multi,
    cbs_multi,
    method = "value",
    prices = prices_multi
  ))
  io_b <- suppressMessages(whep::build_io_model(
    su_multi,
    btd_multi,
    cbs_multi,
    method = "value",
    prices = prices_multi
  ))
  testthat::expect_identical(io_a, io_b)
  testthat::expect_identical(io_a$year, c(2015L, 2016L))
  testthat::expect_equal(nrow(attr(io_a, "unknown_stock_accounts")), 0L)

  for (idx in seq_len(nrow(io_a))) {
    yr <- io_a$year[[idx]]
    one <- suppressMessages(whep::build_io_model(
      dplyr::filter(su_multi, .data$year == yr),
      dplyr::filter(btd_multi, .data$year == yr),
      dplyr::filter(cbs_multi, .data$year == yr),
      method = "value",
      prices = dplyr::filter(prices_multi, .data$year == yr)
    ))
    testthat::expect_equal(
      as.matrix(io_a$Z[[idx]]),
      as.matrix(one$Z[[1L]]),
      tolerance = 1e-12
    )
    testthat::expect_equal(
      as.matrix(io_a$Y[[idx]]),
      as.matrix(one$Y[[1L]]),
      tolerance = 1e-12
    )
    testthat::expect_equal(io_a$X[[idx]], one$X[[1L]], tolerance = 1e-12)
  }
})

testthat::test_that("minimal single-polity single-item model satisfies IO invariants", {
  su_one <- tibble::tribble(
    ~year, ~polity_code,    ~proc_group,       ~proc_cbs_code, ~item_cbs_code, ~type,    ~value,
    2015L, "ESP-1800-2025", "crop_production", 2511L,          2511L,          "supply", 100,
    2015L, "ESP-1800-2025", "crop_production", 2511L,          2511L,          "use",    10
  )
  btd_one <- tibble::tibble(
    year = 2015L,
    item_cbs_code = 2511L,
    bilateral_trade = list(matrix(
      0,
      1L,
      1L,
      dimnames = list("ESP-1800-2025", "ESP-1800-2025")
    ))
  )
  cbs_one <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~production, ~import, ~export, ~food, ~other_uses, ~stock_withdrawal, ~stock_addition,
    2015L, "ESP-1800-2025", 2511L,          100,         0,       0,       80,    10,          0,                 0
  )

  io <- suppressMessages(whep::build_io_model(su_one, btd_one, cbs_one))
  testthat::expect_equal(dim(io$Z[[1L]]), c(1L, 1L))
  testthat::expect_equal(dim(io$Y[[1L]]), c(1L, 3L))
  testthat::expect_equal(io$X[[1L]], 100)
  testthat::expect_equal(
    as.numeric(Matrix::rowSums(io$Z[[1L]]) + Matrix::rowSums(io$Y[[1L]])),
    100,
    tolerance = 1e-12
  )

  l_inv <- whep::compute_leontief_inverse(
    io$Z[[1L]],
    io$X[[1L]],
    max_column_sum = 100
  )
  fp <- whep::compute_footprint(
    l_inv = l_inv,
    x_vec = io$X[[1L]],
    y_mat = io$Y[[1L]],
    extensions = 50,
    labels = io$labels[[1L]],
    fd_labels = io$fd_labels[[1L]]
  )
  testthat::expect_no_error(
    whep::assert_footprint_invariants(fp, 50, io$labels[[1L]], io$X[[1L]])
  )
})

testthat::test_that("endogenize_losses and value allocation preserve IO and footprint conservation", {
  f <- io_multi_output_fixture()
  # Physically balanced CBS: use + food + losses == production for all 3 items
  cbs_l <- dplyr::mutate(
    f$cbs,
    food = c(18, 85, 9),
    losses = c(2, 5, 1)
  )

  io_mass <- suppressMessages(whep::build_io_model(
    f$su,
    f$btd,
    cbs_l,
    method = "mass",
    endogenize_losses = FALSE
  ))
  io_val <- suppressMessages(whep::build_io_model(
    f$su,
    f$btd,
    cbs_l,
    method = "value",
    prices = f$prices,
    endogenize_losses = FALSE
  ))
  io_endo <- suppressMessages(whep::build_io_model(
    f$su,
    f$btd,
    cbs_l,
    method = "mass",
    endogenize_losses = TRUE
  ))

  # Value vs mass preserves row sums of Z, Y, and X
  testthat::expect_equal(
    as.numeric(Matrix::rowSums(io_val$Z[[1L]])),
    as.numeric(Matrix::rowSums(io_mass$Z[[1L]])),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    as.matrix(io_val$Y[[1L]]),
    as.matrix(io_mass$Y[[1L]]),
    tolerance = 1e-12
  )
  testthat::expect_equal(io_val$X[[1L]], io_mass$X[[1L]])

  # Endogenizing losses preserves rowSums(Z) + rowSums(Y) and moves all losses into Z
  tot_before <- as.numeric(
    Matrix::rowSums(io_mass$Z[[1L]]) + Matrix::rowSums(io_mass$Y[[1L]])
  )
  tot_after <- as.numeric(
    Matrix::rowSums(io_endo$Z[[1L]]) + Matrix::rowSums(io_endo$Y[[1L]])
  )
  testthat::expect_equal(tot_after, tot_before, tolerance = 1e-12)
  testthat::expect_equal(
    sum(io_endo$Z[[1L]]) - sum(io_mass$Z[[1L]]),
    sum(cbs_l$losses),
    tolerance = 1e-12
  )
  testthat::expect_false("losses" %in% io_endo$fd_labels[[1L]]$fd_col)

  ext <- c(100, 0, 0)
  for (io in list(io_mass, io_val, io_endo)) {
    l_inv <- whep::compute_leontief_inverse(
      io$Z[[1L]],
      io$X[[1L]],
      max_column_sum = 100
    )
    fp <- whep::compute_footprint(
      l_inv = l_inv,
      x_vec = io$X[[1L]],
      y_mat = io$Y[[1L]],
      extensions = ext,
      labels = io$labels[[1L]],
      fd_labels = io$fd_labels[[1L]]
    )
    cons <- whep::check_footprint_conservation(
      fp,
      ext,
      io$labels[[1L]],
      io$X[[1L]]
    )
    testthat::expect_true(all(cons$status == "ok"))
    testthat::expect_no_error(
      whep::assert_footprint_invariants(fp, ext, io$labels[[1L]], io$X[[1L]])
    )
  }
})

testthat::test_that("value allocation falls back to mass on zero, negative, NA, NaN, Inf, or import-only prices", {
  f <- io_multi_output_fixture()
  z_mass <- suppressMessages(whep::build_io_model(
    f$su,
    f$btd,
    f$cbs,
    method = "mass"
  ))$Z[[1L]]

  bad_vals <- c(0, -5, NA_real_, NaN, Inf)
  for (bad_p in bad_vals) {
    pr_bad <- dplyr::mutate(
      f$prices,
      price = dplyr::if_else(.data$item_cbs_code == 21, bad_p, .data$price)
    )
    io_bad <- suppressMessages(whep::build_io_model(
      f$su,
      f$btd,
      f$cbs,
      method = "value",
      prices = pr_bad
    ))
    testthat::expect_equal(
      as.matrix(io_bad$Z[[1L]]),
      as.matrix(z_mass),
      tolerance = 1e-12
    )
    testthat::expect_true(all(is.finite(as.numeric(io_bad$Z[[1L]]))))
  }

  pr_import <- dplyr::mutate(f$prices, element = "import")
  io_imp <- suppressMessages(whep::build_io_model(
    f$su,
    f$btd,
    f$cbs,
    method = "value",
    prices = pr_import
  ))
  testthat::expect_equal(as.matrix(io_imp$Z[[1L]]), as.matrix(z_mass))
})

testthat::test_that("gap reconciliation is idempotent and cuts processing_primary proportionally", {
  f <- io_gap_reconciliation_fixture()
  cbs_pp <- dplyr::mutate(
    f$cbs,
    processing_primary = dplyr::if_else(.data$item_cbs_code == 2511L, 30, 0)
  )

  for (mode in c("fabio", "processing_cap")) {
    once <- whep:::.reconcile_io_cbs_gaps(cbs_pp, mode)
    twice <- whep:::.reconcile_io_cbs_gaps(once, mode)
    testthat::expect_equal(twice, once, tolerance = 1e-12)
  }

  rec_f <- whep:::.reconcile_io_cbs_gaps(cbs_pp, "fabio")
  w_row <- dplyr::filter(
    rec_f,
    .data$polity_code == "ESP-1800-2025",
    .data$item_cbs_code == 2511L
  )
  # Supply 100, uses: sa=10, other=15, proc=20, food=60, feed=15, seed=10, pp=30
  # Deficit = 60 -> sa/other/proc absorb 45; rem=15 over (60+15+10+30=115)
  frac <- 15 / 115
  testthat::expect_equal(w_row$processing_primary, 30 * (1 - frac))
  testthat::expect_equal(w_row$food, 60 * (1 - frac))
})

testthat::test_that("trade shares normalize columns, clamp re-exports, and handle edge matrices", {
  pols <- c("AFG-1919-2025", "ARM-1991-2025")
  # AFG exports 120 > production 100 (re-export): domestic own-use clamps to 0.
  # ARM imports 120 from AFG and produces 30 -> AFG share = 0.8, ARM = 0.2.
  cbs_re <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~production, ~export, ~stock_withdrawal,
    2000L, "AFG-1919-2025", 10L,            100,         120,     0,
    2000L, "ARM-1991-2025", 10L,            30,          0,       0,
    2000L, "AFG-1919-2025", 20L,            0,           0,       0,
    2000L, "ARM-1991-2025", 20L,            0,           0,       0
  )
  btd_re <- tibble::tibble(
    year = c(2000L, 2000L),
    item_cbs_code = c(10L, 20L),
    bilateral_trade = list(
      matrix(c(0, 0, 120, 0), nrow = 2L, dimnames = list(pols, pols)),
      matrix(0, nrow = 2L, ncol = 2L, dimnames = list(pols, pols))
    )
  )
  dims <- list(
    areas = pols,
    items = c(10L, 20L, 30L),
    n_areas = 2L,
    n_items = 3L
  )

  sm <- whep:::.build_shares_matrix_direct(btd_re, cbs_re, dims)
  testthat::expect_true(all(sm@x >= 0))
  # Item 10 (rows 1, 4): AFG col has 0 total supply -> sum 0; ARM col sums to 1
  testthat::expect_equal(as.numeric(sm[c(1L, 4L), 1L]), c(0, 0))
  testthat::expect_equal(
    as.numeric(sm[c(1L, 4L), 2L]),
    c(0.8, 0.2),
    tolerance = 1e-12
  )
  # Item 20 (rows 2, 5): all-zero trade and production -> zero shares
  testthat::expect_equal(sum(sm[c(2L, 5L), ]), 0)
  # Item 30 (rows 3, 6): absent from btd -> 100% domestic diagonal
  testthat::expect_equal(as.numeric(sm[c(3L, 6L), 1L]), c(1, 0))
  testthat::expect_equal(as.numeric(sm[c(3L, 6L), 2L]), c(0, 1))

  # .col_normalize handles zero columns without NaN
  m_zero <- matrix(c(0, 0, 4, 6), nrow = 2L)
  cn <- whep:::.col_normalize(m_zero)
  testthat::expect_equal(as.numeric(cn[, 1L]), c(0, 0))
  testthat::expect_equal(as.numeric(cn[, 2L]), c(0.4, 0.6))
})

testthat::test_that(".btd_long_to_matrices and .adjust_food_for_leftovers cover empty and boundary cases", {
  # 0-row long btd preserves restricted provenance and typed schema
  empty_btd <- whep::whep_carry_access(tibble::tibble(
    year = 2000L,
    polity_code = "AFG-1919-2025",
    partner_polity_code = "ARM-1991-2025",
    item_cbs_code = 10L,
    value = 1,
    data_access = "restricted"
  ))[0L, ] |>
    dplyr::select(-"data_access")
  res_0 <- whep:::.btd_long_to_matrices(empty_btd)
  testthat::expect_equal(nrow(res_0), 0L)
  testthat::expect_named(res_0, c("year", "item_cbs_code", "bilateral_trade"))
  testthat::expect_identical(whep::whep_data_access(res_0), "restricted")

  # 1-row long btd builds a 2x2 directed trade matrix
  one_btd <- tibble::tibble(
    year = 2000L,
    polity_code = "AFG-1919-2025",
    partner_polity_code = "ARM-1991-2025",
    item_cbs_code = 10L,
    value = 12
  )
  res_1 <- whep:::.btd_long_to_matrices(one_btd)
  testthat::expect_equal(nrow(res_1), 1L)
  testthat::expect_equal(
    res_1$bilateral_trade[[1L]]["AFG-1919-2025", "ARM-1991-2025"],
    12
  )
  testthat::expect_equal(
    res_1$bilateral_trade[[1L]]["ARM-1991-2025", "AFG-1919-2025"],
    0
  )

  # NA keys and missing columns abort with whep_error_schema_violation
  testthat::expect_error(
    whep:::.btd_long_to_matrices(dplyr::mutate(
      one_btd,
      partner_polity_code = NA_character_
    )),
    class = "whep_error_schema_violation"
  )
  testthat::expect_error(
    whep:::.btd_long_to_matrices(dplyr::select(one_btd, -"value")),
    class = "whep_error_schema_violation"
  )

  # Leftover adjustment: positive leftover added, negative clamped at 0,
  # slaughtering counts as processing, and no-use su adds all processing/seed
  cbs_lo <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~food, ~processing, ~seed,
    2000L, "ESP-1800-2025", 10L,            20,    30,          10,
    2000L, "ESP-1800-2025", 20L,            15,    10,          0
  )
  su_lo <- tibble::tribble(
    ~year, ~polity_code,    ~proc_group,       ~proc_cbs_code, ~item_cbs_code, ~type,    ~value,
    2000L, "ESP-1800-2025", "slaughtering",    10L,            10L,            "use",    22,
    2000L, "ESP-1800-2025", "crop_production", 10L,            10L,            "use",    4,
    2000L, "ESP-1800-2025", "processing",      20L,            20L,            "use",    25
  )
  adj_lo <- whep:::.adjust_food_for_leftovers(cbs_lo, su_lo)
  # Item 10: food 20 + (30-22) + (10-4) = 34; Item 20: 10-25 clamped to 0 -> 15
  testthat::expect_equal(adj_lo$food, c(34, 15))

  su_supply_only <- dplyr::mutate(su_lo[1L, ], type = "supply")
  adj_nu <- whep:::.adjust_food_for_leftovers(cbs_lo, su_supply_only)
  testthat::expect_equal(adj_nu$food, c(60, 25))
  testthat::expect_equal(
    nrow(whep:::.adjust_food_for_leftovers(cbs_lo[0L, ], su_lo)),
    0L
  )
})

testthat::test_that("build_io_model data.table inputs match tibbles without selfref or mutation", {
  f <- io_gap_reconciliation_fixture()
  prices <- tibble::tribble(
    ~year, ~element, ~item_cbs_code, ~price,
    2015L, "export", 2563L,          1,
    2015L, "export", 2580L,          5,
    2015L, "export", 2511L,          1,
    2015L, "export", 2513L,          3,
    2015L, "export", 961L,           8
  )
  su_dt <- data.table::as.data.table(f$su)
  btd_dt <- data.table::as.data.table(f$btd_long)
  cbs_dt <- data.table::as.data.table(f$cbs)
  pr_dt <- data.table::as.data.table(prices)
  su_snap <- data.table::copy(su_dt)
  cbs_snap <- data.table::copy(cbs_dt)

  io_tbl <- suppressMessages(whep::build_io_model(
    f$su,
    f$btd_long,
    f$cbs,
    method = "value",
    prices = prices,
    gap_reconciliation = "fabio"
  ))
  io_dt <- suppressMessages(whep::build_io_model(
    su_dt,
    btd_dt,
    cbs_dt,
    method = "value",
    prices = pr_dt,
    gap_reconciliation = "fabio"
  ))

  testthat::expect_s3_class(io_dt, "tbl_df")
  testthat::expect_null(attr(io_dt, ".internal.selfref"))
  testthat::expect_null(attr(io_dt$labels[[1L]], ".internal.selfref"))
  testthat::expect_null(attr(io_dt$fd_labels[[1L]], ".internal.selfref"))
  testthat::expect_equal(as.matrix(io_dt$Z[[1L]]), as.matrix(io_tbl$Z[[1L]]))
  testthat::expect_equal(as.matrix(io_dt$Y[[1L]]), as.matrix(io_tbl$Y[[1L]]))
  testthat::expect_equal(io_dt$X[[1L]], io_tbl$X[[1L]])
  testthat::expect_identical(su_dt, su_snap)
  testthat::expect_identical(cbs_dt, cbs_snap)
})

testthat::test_that("build_io_model propagates restricted provenance from every input and refuses publish", {
  mark_res <- function(df) {
    whep::whep_carry_access(dplyr::mutate(df, data_access = "restricted")) |>
      dplyr::select(-"data_access")
  }
  f <- io_multi_output_fixture()
  io_plain <- suppressMessages(whep::build_io_model(
    f$su,
    f$btd,
    f$cbs,
    method = "value",
    prices = f$prices
  ))
  testthat::expect_identical(whep::whep_data_access(io_plain), "unknown")

  cases <- list(
    suppressMessages(whep::build_io_model(mark_res(f$su), f$btd, f$cbs)),
    suppressMessages(whep::build_io_model(f$su, mark_res(f$btd), f$cbs)),
    suppressMessages(whep::build_io_model(f$su, f$btd, mark_res(f$cbs))),
    suppressMessages(whep::build_io_model(
      f$su,
      f$btd,
      f$cbs,
      method = "value",
      prices = mark_res(f$prices)
    ))
  )
  for (res in cases) {
    testthat::expect_identical(whep::whep_data_access(res), "restricted")
    testthat::expect_error(
      whep::whep_assert_publishable(res),
      class = "whep_restricted_publish"
    )
  }

  # Legacy area_code seam also carries restricted provenance
  su_leg <- tibble::tribble(
    ~year, ~area_code, ~proc_group,       ~proc_cbs_code, ~item_cbs_code, ~type,    ~value,
    2015L, 203L,       "crop_production", 2511L,          2511L,          "supply", 100,
    2015L, 203L,       "crop_production", 2511L,          2511L,          "use",    5
  )
  cbs_leg <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~production, ~import, ~export, ~food, ~other_uses, ~stock_withdrawal, ~stock_addition,
    2015L, 203L,       2511L,          100,         0,       0,       80,    15,          0,                 0
  )
  btd_leg <- tibble::tibble(
    year = 2015L,
    item_cbs_code = 2511L,
    bilateral_trade = list(matrix(0, 1L, 1L, dimnames = list("203", "203")))
  )
  io_leg <- suppressMessages(whep::build_io_model(
    mark_res(su_leg),
    btd_leg,
    cbs_leg
  ))
  testthat::expect_identical(whep::whep_data_access(io_leg), "restricted")
})

testthat::test_that("build_io_model validates arguments, schemas, and calls mocked readers when NULL", {
  f <- io_multi_output_fixture()

  testthat::expect_error(
    whep::build_io_model(f$su, f$btd, f$cbs, method = "bogus"),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::build_io_model(f$su, f$btd, f$cbs, stock_coverage = "bogus"),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::build_io_model(f$su, f$btd, f$cbs, trade_recovery = "bogus"),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::build_io_model(f$su, dplyr::select(f$btd, -"bilateral_trade"), f$cbs),
    class = "whep_error_schema_violation"
  )
  testthat::expect_error(
    whep::build_io_model(f$su, f$btd, dplyr::select(f$cbs, -"production")),
    class = "whep_error_schema_violation"
  )
  # Mixed key space (polity_code on su, legacy area_code only on cbs) aborts
  cbs_ac <- dplyr::mutate(
    dplyr::select(f$cbs, -"polity_code"),
    area_code = 1L
  )
  testthat::expect_error(
    whep::build_io_model(f$su, f$btd, cbs_ac),
    class = "whep_error_schema_violation"
  )

  # Offline mocked readers when bilateral_trade = NULL and prices = NULL
  calls <- new.env(parent = emptyenv())
  calls$btd_n <- 0L
  calls$pr_n <- 0L
  testthat::local_mocked_bindings(
    .cache_get = function(key, expr) force(expr),
    get_bilateral_trade = function(cbs, ...) {
      calls$btd_n <- calls$btd_n + 1L
      f$btd
    },
    build_cbs_prices = function(cbs, ...) {
      calls$pr_n <- calls$pr_n + 1L
      f$prices
    },
    .package = "whep"
  )

  io_mock <- suppressMessages(whep::build_io_model(
    supply_use = f$su,
    bilateral_trade = NULL,
    cbs = f$cbs,
    years = 2000L,
    method = "value",
    prices = NULL
  ))
  io_ref <- suppressMessages(whep::build_io_model(
    supply_use = f$su,
    bilateral_trade = f$btd,
    cbs = f$cbs,
    years = 2000L,
    method = "value",
    prices = f$prices
  ))
  testthat::expect_identical(calls$btd_n, 1L)
  testthat::expect_identical(calls$pr_n, 1L)
  testthat::expect_equal(
    as.matrix(io_mock$Z[[1L]]),
    as.matrix(io_ref$Z[[1L]]),
    tolerance = 1e-12
  )
  testthat::expect_equal(io_mock$X[[1L]], io_ref$X[[1L]])
})

testthat::test_that("NA processing/seed leftovers do not wipe food demand (BUG-IO-1)", {
  su <- tibble::tribble(
    ~year, ~polity_code,    ~proc_group,       ~proc_cbs_code, ~item_cbs_code, ~type,    ~value,
    2000L, "AFG-1919-2025", "crop_production", 10L,            10L,            "supply", 100,
    2000L, "AFG-1919-2025", "crop_production", 10L,            10L,            "use",    5
  )
  btd <- tibble::tibble(
    year = 2000L,
    item_cbs_code = 10L,
    bilateral_trade = list(matrix(
      0,
      1L,
      1L,
      dimnames = list("AFG-1919-2025", "AFG-1919-2025")
    ))
  )
  cbs <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~production, ~import, ~export, ~food, ~other_uses, ~stock_withdrawal, ~stock_addition, ~processing, ~seed,
    2000L, "AFG-1919-2025", 10L,            100,         0,       0,       20,    5,           0,                 0,               NA_real_,    NA_real_
  )
  io <- suppressMessages(whep::build_io_model(su, btd, cbs))
  testthat::expect_equal(io$Y[[1L]][1L, 1L], 20, tolerance = 1e-12)
  testthat::expect_equal(io$Y[[1L]][1L, 2L], 5, tolerance = 1e-12)

  # Supply-only su and unrelated use proc_group branches also coalesce NA
  su_sup <- dplyr::filter(su, .data$type == "supply")
  adj_sup <- whep:::.adjust_food_for_leftovers(cbs, su_sup)
  testthat::expect_equal(adj_sup$food, 20)

  su_husb <- dplyr::mutate(
    dplyr::filter(su, .data$type == "use"),
    proc_group = "husbandry"
  )
  adj_husb <- whep:::.adjust_food_for_leftovers(cbs, su_husb)
  testthat::expect_equal(adj_husb$food, 20)

  # NA food with positive processing leftover still receives the leftover
  cbs_na_food <- dplyr::mutate(cbs, food = NA_real_, processing = 12)
  adj_na_food <- whep:::.adjust_food_for_leftovers(cbs_na_food, su_sup)
  testthat::expect_equal(adj_na_food$food, 12)
})

testthat::test_that("NA production, export, or bilateral trade do not crash or leak NA (BUG-IO-2)", {
  su <- tibble::tribble(
    ~year, ~polity_code,    ~proc_group,       ~proc_cbs_code, ~item_cbs_code, ~type,    ~value,
    2000L, "AFG-1919-2025", "crop_production", 10L,            10L,            "supply", 100,
    2000L, "AFG-1919-2025", "crop_production", 10L,            10L,            "use",    5
  )
  btd <- tibble::tibble(
    year = 2000L,
    item_cbs_code = 10L,
    bilateral_trade = list(matrix(
      0,
      1L,
      1L,
      dimnames = list("AFG-1919-2025", "AFG-1919-2025")
    ))
  )
  cbs <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~production, ~import, ~export, ~food, ~other_uses, ~stock_withdrawal, ~stock_addition,
    2000L, "AFG-1919-2025", 10L,            100,         0,       0,       20,    5,           0,                 0
  )

  # NA production matches 0 production without crashing on if (n_neg > 0)
  io_na_prod <- suppressMessages(whep::build_io_model(
    su,
    btd,
    dplyr::mutate(cbs, production = NA_real_)
  ))
  io_zero_prod <- suppressMessages(whep::build_io_model(
    su,
    btd,
    dplyr::mutate(cbs, production = 0)
  ))
  testthat::expect_false(anyNA(as.numeric(io_na_prod$Z[[1L]])))
  testthat::expect_false(anyNA(as.numeric(io_na_prod$Y[[1L]])))
  testthat::expect_false(anyNA(io_na_prod$X[[1L]]))
  testthat::expect_equal(
    as.matrix(io_na_prod$Z[[1L]]),
    as.matrix(io_zero_prod$Z[[1L]])
  )
  testthat::expect_equal(
    as.matrix(io_na_prod$Y[[1L]]),
    as.matrix(io_zero_prod$Y[[1L]])
  )
  testthat::expect_equal(io_na_prod$X[[1L]], io_zero_prod$X[[1L]])

  # NA export matches 0 export without populating Z/Y with NA
  io_na_exp <- suppressMessages(whep::build_io_model(
    su,
    btd,
    dplyr::mutate(cbs, export = NA_real_)
  ))
  io_ref <- suppressMessages(whep::build_io_model(su, btd, cbs))
  testthat::expect_false(anyNA(as.numeric(io_na_exp$Z[[1L]])))
  testthat::expect_false(anyNA(as.numeric(io_na_exp$Y[[1L]])))
  testthat::expect_equal(
    as.matrix(io_na_exp$Z[[1L]]),
    as.matrix(io_ref$Z[[1L]])
  )
  testthat::expect_equal(
    as.matrix(io_na_exp$Y[[1L]]),
    as.matrix(io_ref$Y[[1L]])
  )

  # NA entry inside a bilateral_trade matrix matches 0 without leaking NA
  pols <- c("AFG-1919-2025", "ARM-1991-2025")
  su2 <- tibble::tribble(
    ~year, ~polity_code,    ~proc_group,       ~proc_cbs_code, ~item_cbs_code, ~type,    ~value,
    2000L, "AFG-1919-2025", "crop_production", 10L,            10L,            "supply", 100,
    2000L, "AFG-1919-2025", "crop_production", 10L,            10L,            "use",    5,
    2000L, "ARM-1991-2025", "crop_production", 10L,            10L,            "supply", 50,
    2000L, "ARM-1991-2025", "crop_production", 10L,            10L,            "use",    2
  )
  cbs2 <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~production, ~import, ~export, ~food, ~other_uses, ~stock_withdrawal, ~stock_addition,
    2000L, "AFG-1919-2025", 10L,            100,         0,       10,      80,    5,           0,                 0,
    2000L, "ARM-1991-2025", 10L,            50,          10,      0,       55,    3,           0,                 0
  )
  btd_na <- tibble::tibble(
    year = 2000L,
    item_cbs_code = 10L,
    bilateral_trade = list(matrix(
      c(0, NA_real_, 10, 0),
      2L,
      2L,
      dimnames = list(pols, pols)
    ))
  )
  btd_ok <- tibble::tibble(
    year = 2000L,
    item_cbs_code = 10L,
    bilateral_trade = list(matrix(
      c(0, 0, 10, 0),
      2L,
      2L,
      dimnames = list(pols, pols)
    ))
  )
  io_btd_na <- suppressMessages(whep::build_io_model(su2, btd_na, cbs2))
  io_btd_ok <- suppressMessages(whep::build_io_model(su2, btd_ok, cbs2))
  testthat::expect_false(anyNA(as.numeric(io_btd_na$Z[[1L]])))
  testthat::expect_false(anyNA(as.numeric(io_btd_na$Y[[1L]])))
  testthat::expect_equal(
    as.matrix(io_btd_na$Z[[1L]]),
    as.matrix(io_btd_ok$Z[[1L]])
  )
  testthat::expect_equal(
    as.matrix(io_btd_na$Y[[1L]]),
    as.matrix(io_btd_ok$Y[[1L]])
  )
})

testthat::test_that(".build_io_sparse_years binds unknown_stock_accounts and restricted provenance across all years (BUG-IO-3)", {
  f <- io_multi_output_fixture()
  su_sp <- dplyr::bind_rows(f$su, dplyr::mutate(f$su, year = 2002L))
  btd_sp <- dplyr::bind_rows(f$btd, dplyr::mutate(f$btd, year = 2002L))
  cbs_2002 <- dplyr::mutate(
    f$cbs,
    year = 2002L,
    stock_withdrawal = dplyr::if_else(
      .data$item_cbs_code == 10L,
      NA_real_,
      .data$stock_withdrawal
    )
  )
  cbs_sp <- dplyr::bind_rows(f$cbs, cbs_2002)

  io_sp <- suppressMessages(suppressWarnings(
    whep:::.build_io_sparse_years(
      su_sp,
      btd_sp,
      cbs_sp,
      years = c(2000L, 2002L),
      endogenize_losses = FALSE
    )
  ))
  unk <- attr(io_sp, "unknown_stock_accounts")
  testthat::expect_s3_class(unk, "tbl_df")
  testthat::expect_identical(nrow(unk), 1L)
  testthat::expect_identical(unk$year, 2002L)
  testthat::expect_identical(unk$item_cbs_code, 10L)

  # Restricted provenance present only in year 2002 propagates to output
  pr_sp <- dplyr::bind_rows(
    dplyr::mutate(f$prices, data_access = "public"),
    dplyr::mutate(f$prices, year = 2002L, data_access = "restricted")
  )
  io_sp_pr <- suppressMessages(whep:::.build_io_sparse_years(
    su_sp,
    btd_sp,
    dplyr::bind_rows(f$cbs, dplyr::mutate(f$cbs, year = 2002L)),
    years = c(2000L, 2002L),
    endogenize_losses = FALSE,
    method = "value",
    prices = pr_sp
  ))
  testthat::expect_identical(whep::whep_data_access(io_sp_pr), "restricted")
  testthat::expect_error(
    whep::whep_assert_publishable(io_sp_pr),
    class = "whep_restricted_publish"
  )
})

testthat::test_that("empty inputs, disjoint years, and empty years return 0-row tibble without warnings (BUG-IO-4)", {
  f <- io_multi_output_fixture()

  # 0-row inputs emit zero warnings
  io_0 <- testthat::expect_no_warning(suppressMessages(
    whep::build_io_model(f$su[0L, ], f$btd[0L, ], f$cbs[0L, ])
  ))
  testthat::expect_s3_class(io_0, "tbl_df")
  testthat::expect_identical(nrow(io_0), 0L)
  testthat::expect_true(all(
    c("year", "Z", "Y", "X", "labels", "fd_labels") %in% names(io_0)
  ))

  # Disjoint years with years = NULL emit zero warnings
  io_disj <- testthat::expect_no_warning(suppressMessages(
    whep::build_io_model(
      f$su,
      dplyr::mutate(f$btd, year = 2005L),
      f$cbs
    )
  ))
  testthat::expect_identical(nrow(io_disj), 0L)

  # years = numeric(0) returns clean 0-row tibble without crashing in .build_years()
  io_empty_yr <- testthat::expect_no_warning(suppressMessages(
    whep::build_io_model(f$su, f$btd, f$cbs, years = numeric(0L))
  ))
  testthat::expect_s3_class(io_empty_yr, "tbl_df")
  testthat::expect_identical(nrow(io_empty_yr), 0L)

  # years = integer(0) with NULL defaults does not trigger pipeline build or crash
  io_empty_null <- testthat::expect_no_warning(suppressMessages(
    whep::build_io_model(years = integer(0L))
  ))
  testthat::expect_s3_class(io_empty_null, "tbl_df")
  testthat::expect_identical(nrow(io_empty_null), 0L)

  # NA year aborts cleanly with zero warnings
  testthat::expect_no_warning(
    testthat::expect_error(
      whep::build_io_model(f$su, f$btd, f$cbs, years = NA_real_)
    )
  )
})

testthat::test_that("malformed prices schema aborts with whep_error_schema_violation and no warnings (BUG-IO-5)", {
  f <- io_multi_output_fixture()
  bad_cases <- list(
    dplyr::select(f$prices, -"element"),
    dplyr::select(f$prices, -"year"),
    dplyr::select(f$prices, -"item_cbs_code"),
    dplyr::select(f$prices, -"price"),
    list(year = 2000L, element = "export", item_cbs_code = 10L, price = 1)
  )
  for (bad_pr in bad_cases) {
    testthat::expect_no_warning(
      testthat::expect_error(
        whep::build_io_model(
          f$su,
          f$btd,
          f$cbs,
          method = "value",
          prices = bad_pr
        ),
        class = "whep_error_schema_violation"
      )
    )
  }
})

testthat::test_that("build_io_model isolates .build_cache when caller supplies custom cbs", {
  whep::whep_clear_cache()
  withr::defer(whep::whep_clear_cache())

  pols <- c("AFG-1919-2025", "ARM-1991-2025")
  su <- tibble::tribble(
    ~year, ~polity_code,    ~proc_group,       ~proc_cbs_code, ~item_cbs_code, ~type,    ~value,
    2000L, "AFG-1919-2025", "crop_production", 10L,            10L,            "supply", 100,
    2000L, "AFG-1919-2025", "crop_production", 10L,            10L,            "use",    5,
    2000L, "ARM-1991-2025", "crop_production", 10L,            10L,            "supply", 80,
    2000L, "ARM-1991-2025", "crop_production", 10L,            10L,            "use",    3
  )
  make_cbs <- function(exp_a) {
    tibble::tribble(
      ~year, ~polity_code,    ~item_cbs_code, ~production, ~import, ~export, ~food,       ~other_uses, ~stock_withdrawal, ~stock_addition,
      2000L, "AFG-1919-2025", 10L,            100,         0,       exp_a,   100 - exp_a, 0,           0,                 0,
      2000L, "ARM-1991-2025", 10L,            80,          exp_a,   0,       80 + exp_a,  0,           0,                 0
    )
  }
  calls <- new.env(parent = emptyenv())
  calls$trade <- 0L
  calls$prices <- 0L
  calls$su <- 0L
  fake_trade <- function(cbs = NULL, ...) {
    calls$trade <- calls$trade + 1L
    ex <- cbs$export[cbs$polity_code == "AFG-1919-2025"]
    tibble::tibble(
      year = 2000L,
      item_cbs_code = 10L,
      bilateral_trade = list(matrix(
        c(0, ex, 0, 0),
        nrow = 2L,
        dimnames = list(pols, pols)
      ))
    )
  }
  fake_prices <- function(cbs = NULL, ...) {
    calls$prices <- calls$prices + 1L
    ex <- cbs$export[cbs$polity_code == "AFG-1919-2025"]
    tibble::tibble(
      year = 2000L,
      element = "export",
      item_cbs_code = 10L,
      price = ex / 10
    )
  }

  testthat::local_mocked_bindings(
    get_bilateral_trade = fake_trade,
    build_cbs_prices = fake_prices,
    .package = "whep"
  )

  # Two consecutive custom-cbs calls must recompute trade and prices without
  # reading from or writing to .build_cache.
  io_a <- suppressMessages(whep::build_io_model(
    years = 2000L,
    cbs = make_cbs(10),
    supply_use = su,
    bilateral_trade = NULL,
    method = "value",
    prices = NULL
  ))
  io_b <- suppressMessages(whep::build_io_model(
    years = 2000L,
    cbs = make_cbs(50),
    supply_use = su,
    bilateral_trade = NULL,
    method = "value",
    prices = NULL
  ))
  whep::whep_clear_cache()
  io_b_fresh <- suppressMessages(whep::build_io_model(
    years = 2000L,
    cbs = make_cbs(50),
    supply_use = su,
    bilateral_trade = NULL,
    method = "value",
    prices = NULL
  ))

  testthat::expect_identical(calls$trade, 3L)
  testthat::expect_identical(calls$prices, 3L)
  testthat::expect_equal(
    as.matrix(io_b$Y[[1L]]),
    as.matrix(io_b_fresh$Y[[1L]]),
    tolerance = 1e-12
  )
  testthat::expect_gt(
    max(abs(as.matrix(io_a$Y[[1L]]) - as.matrix(io_b$Y[[1L]]))),
    1
  )

  # Custom-cbs calls must not leave bilateral_trade or cbs_prices slots behind.
  cache_env <- whep:::.build_cache
  testthat::expect_length(
    ls(cache_env, pattern = "^(bilateral_trade|cbs_prices|supply_use)__"),
    0L
  )

  # Pre-populated default cache slots must neither leak into custom-cbs runs
  # nor be overwritten by them (including when supply_use = NULL).
  btd_key <- "bilateral_trade__byproduct_residual__2000__2000"
  pr_key <- "cbs_prices__byproduct_residual__2000__2000"
  su_key <- "supply_use__byproduct_residual__2000__2000"
  assign(btd_key, "default_btd_sentinel", envir = cache_env)
  assign(pr_key, "default_pr_sentinel", envir = cache_env)
  assign(su_key, "default_su_sentinel", envir = cache_env)

  testthat::local_mocked_bindings(
    .cached_cbs_built = function(...) tibble::tibble(year = 2000L),
    .cached_cbs_primary_prod = function(...) tibble::tibble(year = 2000L),
    .build_proc_coefs_years = function(...) tibble::tibble(year = 2000L),
    get_primary_residues = function(...) tibble::tibble(year = 2000L),
    .build_redistribute_intake = function(...) tibble::tibble(year = 2000L),
    .build_supply_use_from_inputs = function(cbs, ...) {
      calls$su <- calls$su + 1L
      su
    },
    .package = "whep"
  )

  io_custom_su <- suppressMessages(whep::build_io_model(
    years = 2000L,
    cbs = make_cbs(50),
    supply_use = NULL,
    bilateral_trade = NULL,
    method = "value",
    prices = NULL
  ))
  testthat::expect_identical(calls$su, 1L)
  testthat::expect_identical(calls$trade, 4L)
  testthat::expect_identical(calls$prices, 4L)
  testthat::expect_equal(
    as.matrix(io_custom_su$Y[[1L]]),
    as.matrix(io_b_fresh$Y[[1L]]),
    tolerance = 1e-12
  )
  testthat::expect_identical(
    get0(btd_key, envir = cache_env, inherits = FALSE),
    "default_btd_sentinel"
  )
  testthat::expect_identical(
    get0(pr_key, envir = cache_env, inherits = FALSE),
    "default_pr_sentinel"
  )
  testthat::expect_identical(
    get0(su_key, envir = cache_env, inherits = FALSE),
    "default_su_sentinel"
  )
})
