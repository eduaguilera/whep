# Helper fixtures -------------------------------------------------------

footprint_2sector_fixture <- function() {
  z <- matrix(
    c(10, 5, 3, 2),
    nrow = 2,
    byrow = TRUE
  )
  x <- c(100, 50)
  l_inv <- compute_leontief_inverse(z, x)
  y <- matrix(c(82, 43), ncol = 1)
  extensions <- c(50, 20)
  labels <- tibble::tibble(
    polity_code = c("ARM-1991-2025", "ARM-1991-2025"),
    item_cbs_code = c(10L, 20L)
  )
  list(
    z = z,
    x = x,
    l_inv = l_inv,
    y = y,
    extensions = extensions,
    labels = labels
  )
}

# compute_footprint -----------------------------------------------------

testthat::test_that("compute_footprint returns tidy tibble", {
  testthat::skip_if_not_installed("pointblank")
  f <- footprint_2sector_fixture()
  result <- compute_footprint(
    f$l_inv,
    f$x,
    f$y,
    f$extensions,
    f$labels
  )

  testthat::expect_s3_class(result, "tbl_df")
  pointblank::expect_col_exists(
    result,
    c(
      "origin_polity_code",
      "origin_polity_name",
      "origin_polity_has_geometry",
      "origin_item",
      "target_polity_code",
      "target_polity_name",
      "target_polity_has_geometry",
      "target_item",
      "value"
    )
  )
  testthat::expect_false("origin_area" %in% names(result))
  testthat::expect_false("target_area" %in% names(result))
  testthat::expect_true(nrow(result) > 0)
})

testthat::test_that("footprint sums match total extensions", {
  z <- matrix(
    c(5, 10, 3, 2),
    nrow = 2,
    byrow = TRUE
  )
  y <- matrix(c(85, 45), ncol = 1)
  x <- rowSums(z) + as.vector(y)
  l_inv <- compute_leontief_inverse(z, x)
  extensions <- c(30, 10)
  labels <- tibble::tibble(
    polity_code = c("ARM-1991-2025", "ARM-1991-2025"),
    item_cbs_code = c(10L, 20L)
  )

  result <- compute_footprint(
    l_inv,
    x,
    y,
    extensions,
    labels
  )

  testthat::expect_equal(
    sum(result$value),
    sum(extensions),
    tolerance = 1e-6
  )
})

testthat::test_that("footprint zeros yield no rows", {
  z <- matrix(c(0, 0, 0, 0), nrow = 2)
  x <- c(100, 200)
  l_inv <- compute_leontief_inverse(z, x)
  y <- matrix(c(100, 200), ncol = 1)
  extensions <- c(0, 0)
  labels <- tibble::tibble(
    polity_code = c("ARM-1991-2025", "ARM-1991-2025"),
    item_cbs_code = c(10L, 20L)
  )

  result <- compute_footprint(
    l_inv,
    x,
    y,
    extensions,
    labels
  )
  testthat::expect_equal(nrow(result), 0)
})

testthat::test_that("extension conservation does not inflate partial demand", {
  l_inv <- diag(1)
  x <- 100
  y <- matrix(50, ncol = 1)
  extensions <- 100
  labels <- tibble::tibble(
    polity_code = "ARM-1991-2025",
    item_cbs_code = 10L
  )

  result <- compute_footprint(
    l_inv,
    x,
    y,
    extensions,
    labels
  )

  testthat::expect_equal(sum(result$value), 50)
})

testthat::test_that("near-zero output sectors have zero intensity", {
  l_inv <- diag(2)
  x <- c(1e-10, 100)
  y <- matrix(c(1, 100), ncol = 1)
  extensions <- c(50, 20)
  labels <- tibble::tibble(
    polity_code = c("ARM-1991-2025", "ARM-1991-2025"),
    item_cbs_code = c(10L, 20L)
  )

  testthat::expect_warning(
    result <- compute_footprint(
      l_inv,
      x,
      y,
      extensions,
      labels
    ),
    "Ignoring extensions"
  )

  testthat::expect_equal(result$origin_item, 20L)
  testthat::expect_equal(sum(result$value), 20)
})

testthat::test_that("compute_footprint validates inputs", {
  l_inv <- matrix(1, 2, 2)
  x <- c(1, 2)
  y <- matrix(1, 2, 1)
  ext <- c(1, 2)
  labels <- tibble::tibble(
    polity_code = "ARM-1991-2025",
    item_cbs_code = 10L
  )

  testthat::expect_error(
    compute_footprint(l_inv, x, y, ext, labels),
    "must have 2 rows"
  )
  testthat::expect_error(
    compute_footprint(
      x_vec = x,
      y_mat = y,
      extensions = ext,
      labels = labels
    ),
    "Provide either"
  )
  testthat::expect_error(
    compute_footprint(
      l_inv,
      x,
      y,
      ext,
      tibble::tibble(
        polity_code = c("ARM-1991-2025", "ARM-1991-2025"),
        item_cbs_code = c(10L, 20L)
      ),
      conserve_extensions = NA
    ),
    "conserve_extensions"
  )
})

testthat::test_that("2-country footprint traces origin correctly", {
  z <- matrix(
    c(5, 2, 1, 0, 3, 1, 0, 2, 0, 1, 4, 0, 1, 0, 1, 3),
    nrow = 4,
    byrow = TRUE
  )
  y <- diag(4) * 50
  x <- rowSums(z) + rowSums(y)
  l_inv <- compute_leontief_inverse(z, x)
  extensions <- c(10, 5, 8, 3)
  labels <- tibble::tibble(
    polity_code = c(
      "ARM-1991-2025",
      "ARM-1991-2025",
      "AFG-1919-2025",
      "AFG-1919-2025"
    ),
    item_cbs_code = c(10L, 20L, 10L, 20L)
  )

  result <- compute_footprint(
    l_inv,
    x,
    y,
    extensions,
    labels
  )

  testthat::expect_true(nrow(result) > 0)
  testthat::expect_equal(
    sum(result$value),
    sum(extensions),
    tolerance = 1e-6
  )
})

testthat::test_that("sparse path (z_mat) matches dense path (l_inv)", {
  f <- footprint_2sector_fixture()
  dense <- compute_footprint(
    f$l_inv,
    f$x,
    f$y,
    f$extensions,
    f$labels
  )
  sparse <- compute_footprint(
    x_vec = f$x,
    y_mat = f$y,
    extensions = f$extensions,
    labels = f$labels,
    z_mat = f$z
  )

  testthat::expect_equal(
    sum(sparse$value),
    sum(dense$value),
    tolerance = 1e-6
  )
  testthat::expect_equal(nrow(sparse), nrow(dense))
})

testthat::test_that("sparse and dense paths agree when A stays productive", {
  # Column sums of A are 0.13 and 0.14 (< 1), so L is non-negative and
  # the two paths must produce identical footprints, not just equal sums.
  f <- footprint_2sector_fixture()

  dense <- compute_footprint(
    f$l_inv,
    f$x,
    f$y,
    f$extensions,
    f$labels
  )
  sparse <- testthat::expect_no_warning(
    compute_footprint(
      x_vec = f$x,
      y_mat = f$y,
      extensions = f$extensions,
      labels = f$labels,
      z_mat = f$z
    )
  )

  key <- c(
    "origin_polity_code",
    "origin_item",
    "target_polity_code",
    "target_item"
  )
  dense <- dplyr::arrange(dense, dplyr::across(dplyr::all_of(key)))
  sparse <- dplyr::arrange(sparse, dplyr::across(dplyr::all_of(key)))

  testthat::expect_equal(
    dplyr::select(sparse, -method_a_denominator),
    dplyr::select(dense, -method_a_denominator),
    tolerance = 1e-8
  )
})

testthat::test_that("sparse path warns when A column sum reaches 1", {
  # A column 2 sums to 1.3 (>= 1): the sparse solve can diverge from a
  # dense l_inv, so the divergence must be signalled, not silent.
  z <- matrix(c(0, 0, 70, 60), nrow = 2)
  x <- c(100, 100)
  y <- matrix(c(40, 50), ncol = 1)
  extensions <- c(20, 10)
  labels <- tibble::tibble(
    polity_code = c("ARM-1991-2025", "ARM-1991-2025"),
    item_cbs_code = c(10L, 20L)
  )

  testthat::expect_warning(
    compute_footprint(
      x_vec = x,
      y_mat = y,
      extensions = extensions,
      labels = labels,
      z_mat = z
    ),
    "may diverge"
  )
})

testthat::test_that("fd_labels length must match ncol(y_mat)", {
  z <- matrix(
    c(5, 2, 1, 0, 3, 1, 0, 2, 0, 1, 4, 0, 1, 0, 1, 3),
    nrow = 4,
    byrow = TRUE
  )
  y <- matrix(
    c(30, 20, 10, 5, 25, 15, 8, 3),
    nrow = 4,
    ncol = 4
  )
  x <- rowSums(z) + rowSums(y)
  l_inv <- compute_leontief_inverse(z, x)
  extensions <- c(10, 5, 8, 3)
  labels <- tibble::tibble(
    polity_code = c(
      "ARM-1991-2025",
      "ARM-1991-2025",
      "AFG-1919-2025",
      "AFG-1919-2025"
    ),
    item_cbs_code = c(10L, 20L, 10L, 20L)
  )
  # Only 2 rows for 4 Y columns: stale/wrong-year fd_labels.
  fd_labels <- tibble::tibble(
    polity_code = c("ARM-1991-2025", "AFG-1919-2025"),
    fd_col = c("food", "food")
  )

  testthat::expect_error(
    compute_footprint(
      l_inv,
      x,
      y,
      extensions,
      labels,
      fd_labels = fd_labels
    ),
    "one row per"
  )
})

testthat::test_that("sparse path caps closed sectors with value_added_floor", {
  z <- Matrix::sparseMatrix(
    i = 1,
    j = 1,
    x = 10,
    dims = c(2, 2)
  )
  x <- c(10, 100)
  y <- matrix(c(1, 0), ncol = 1)
  extensions <- c(10, 0)
  labels <- tibble::tibble(
    polity_code = c("ARM-1991-2025", "ARM-1991-2025"),
    item_cbs_code = c(10L, 20L)
  )

  testthat::expect_warning(
    result <- compute_footprint(
      x_vec = x,
      y_mat = y,
      extensions = extensions,
      labels = labels,
      z_mat = z,
      value_added_floor = 0.01,
      max_column_sum = 1 - 0.01
    ),
    "Capping"
  )

  testthat::expect_true(all(is.finite(result$value)))
  testthat::expect_lt(max(result$value), 101)
  testthat::expect_equal(sum(result$value), 10, tolerance = 1e-8)

  testthat::expect_warning(
    raw <- compute_footprint(
      x_vec = x,
      y_mat = y,
      extensions = extensions,
      labels = labels,
      z_mat = z,
      value_added_floor = 0.01,
      max_column_sum = 1 - 0.01,
      conserve_extensions = FALSE
    ),
    "Capping"
  )
  testthat::expect_gt(sum(raw$value), sum(result$value))
})

testthat::test_that("fd_labels populates target_polity_code and target_item", {
  testthat::skip_if_not_installed("pointblank")
  z <- matrix(
    c(5, 2, 1, 0, 3, 1, 0, 2, 0, 1, 4, 0, 1, 0, 1, 3),
    nrow = 4,
    byrow = TRUE
  )
  y <- matrix(
    c(30, 20, 10, 5, 25, 15, 8, 3),
    nrow = 4,
    ncol = 4
  )
  x <- rowSums(z) + rowSums(y)
  l_inv <- compute_leontief_inverse(z, x)
  extensions <- c(10, 5, 8, 3)
  labels <- tibble::tibble(
    polity_code = c(
      "ARM-1991-2025",
      "ARM-1991-2025",
      "AFG-1919-2025",
      "AFG-1919-2025"
    ),
    item_cbs_code = c(10L, 20L, 10L, 20L)
  )
  fd_labels <- tibble::tibble(
    polity_code = c(
      "ARM-1991-2025",
      "ARM-1991-2025",
      "AFG-1919-2025",
      "AFG-1919-2025"
    ),
    fd_col = c("food", "other", "food", "other")
  )

  result <- compute_footprint(
    l_inv,
    x,
    y,
    extensions,
    labels,
    fd_labels = fd_labels
  )

  pointblank::expect_col_vals_not_null(
    result,
    target_polity_code
  )
  pointblank::expect_col_vals_not_null(
    result,
    target_item
  )
  pointblank::expect_col_vals_in_set(
    result,
    target_polity_code,
    set = c("ARM-1991-2025", "AFG-1919-2025")
  )
  pointblank::expect_col_vals_in_set(
    result,
    target_item,
    set = c(10L, 20L)
  )
})

testthat::test_that("fd_labels yields target_fd and target_item columns", {
  testthat::skip_if_not_installed("pointblank")
  pols <- c("AFG-1919-2025", "ARM-1991-2025")
  su <- tibble::tribble(
    ~year, ~polity_code, ~proc_group, ~proc_cbs_code, ~item_cbs_code, ~type, ~value,
    2000L, "AFG-1919-2025", "crop", 10L, 10L, "supply", 100,
    2000L, "AFG-1919-2025", "crop", 10L, 10L, "use", 10,
    2000L, "ARM-1991-2025", "crop", 10L, 10L, "supply", 80,
    2000L, "ARM-1991-2025", "crop", 10L, 10L, "use", 8,
  )
  btd <- tibble::tibble(
    year = 2000L,
    item_cbs_code = 10L,
    bilateral_trade = list(
      matrix(c(0, 5, 3, 0), 2, dimnames = list(pols, pols))
    )
  )
  cbs <- tibble::tribble(
    ~year, ~polity_code, ~item_cbs_code, ~production, ~import, ~export, ~food, ~other_uses, ~stock_withdrawal, ~stock_addition,
    2000L, "AFG-1919-2025", 10L, 100, 3, 5, 50, 20, 0, 0,
    2000L, "ARM-1991-2025", 10L, 80, 5, 3, 40, 15, 0, 0,
  )

  io <- build_io_model(su, btd, cbs)

  # fd_labels is present in io output
  pointblank::expect_col_exists(io, "fd_labels")
  fd_labs <- io$fd_labels[[1]]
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
  pointblank::expect_col_vals_not_null(fd_labs, reporting_polity_code)
  pointblank::expect_col_vals_not_null(fd_labs, fd_col)

  # compute_footprint with fd_labels adds target_fd
  x <- io$X[[1]]
  ext <- rep(1, length(x))
  result <- compute_footprint(
    x_vec = x,
    y_mat = io$Y[[1]],
    extensions = ext,
    labels = io$labels[[1]],
    z_mat = io$Z[[1]],
    fd_labels = fd_labs
  )

  pointblank::expect_col_exists(result, "target_fd")
  pointblank::expect_col_exists(
    result,
    c(
      "origin_polity_code",
      "origin_polity_name",
      "origin_polity_has_geometry",
      "target_polity_code",
      "target_polity_name",
      "target_polity_has_geometry"
    )
  )
  pointblank::expect_col_vals_not_null(result, target_polity_code)
  pointblank::expect_col_vals_not_null(result, target_item)
  pointblank::expect_col_vals_in_set(
    result,
    target_fd,
    set = c("food", "other_uses", "stock_addition")
  )
  pointblank::expect_col_vals_in_set(
    result,
    target_item,
    set = io$labels[[1]]$item_cbs_code
  )
})

testthat::test_that("fd_labels zero footprint keeps output schema", {
  z <- Matrix::Matrix(0, nrow = 2, ncol = 2, sparse = TRUE)
  x <- c(100, 200)
  y <- matrix(0, nrow = 2, ncol = 2)
  extensions <- c(0, 0)
  labels <- tibble::tibble(
    polity_code = c("ARM-1991-2025", "ARM-1991-2025"),
    item_cbs_code = c(10L, 20L)
  )
  fd_labels <- tibble::tibble(
    polity_code = c("ARM-1991-2025", "AFG-1919-2025"),
    fd_col = c("food", "food")
  )

  result <- compute_footprint(
    x_vec = x,
    y_mat = y,
    extensions = extensions,
    labels = labels,
    z_mat = z,
    fd_labels = fd_labels
  )

  testthat::expect_equal(nrow(result), 0L)
  testthat::expect_equal(
    names(result),
    c(
      "origin_polity_code",
      "origin_polity_name",
      "origin_polity_has_geometry",
      "origin_item",
      "target_polity_code",
      "target_polity_name",
      "target_polity_has_geometry",
      "target_item",
      "target_fd",
      "value",
      "method_a_denominator"
    )
  )
})

# Issue whep#1110: the intensity step treats `x_vec <= output_tol` as residue
# and zeroes that sector's extension, but A used to divide by any non-zero
# output. Sector 2 below has a residue output (1e-12) yet takes 5 of sector 1
# as input and delivers 5 to final demand -- the inconsistent shape a CBS
# production residue would produce.
.residue_io_fixture <- function() {
  list(
    z_mat = matrix(c(0, 0, 5, 0), nrow = 2),
    x_vec = c(100, 1e-12),
    y_mat = matrix(c(95, 5), ncol = 1),
    extensions = c(10, 0),
    labels = tibble::tibble(
      polity_code = c("ARM-1991-2025", "ARM-1991-2025"),
      item_cbs_code = c(10L, 20L)
    ),
    fd_labels = tibble::tibble(polity_code = "ARM-1991-2025", fd_col = "food")
  )
}

.residue_footprint <- function(fx, ...) {
  compute_footprint(
    x_vec = fx$x_vec,
    y_mat = fx$y_mat,
    extensions = fx$extensions,
    labels = fx$labels,
    z_mat = fx$z_mat,
    fd_labels = fx$fd_labels,
    ...
  )
}

testthat::test_that("A treats residue outputs as the intensities do (#1110)", {
  fx <- .residue_io_fixture()

  testthat::expect_warning(
    result <- .residue_footprint(fx, conserve_extensions = FALSE),
    class = "whep_residue_output_inputs"
  )

  # Only sector 1's own final demand carries its pressure: 0.1 * 95. The 5 it
  # shipped into the residue sector is not traced, and that is reported (the
  # warning above, the conservation check below) instead of being multiplied
  # by 1e12 and capped at 100.
  testthat::expect_equal(sum(result$value), 9.5)
  testthat::expect_equal(result$target_item, 10L)
  testthat::expect_equal(unique(result$method_a_denominator), "traceable")

  report <- check_footprint_conservation(
    result,
    fx$extensions,
    fx$labels,
    fx$x_vec
  )
  origin_1 <- report[report$origin_item == 10L, ]
  testthat::expect_equal(origin_1$status, "under_traced")
  testthat::expect_equal(origin_1$rel_discrepancy, -0.05)
})

testthat::test_that("a_denominator = 'nonzero' keeps the old A (#1110)", {
  fx <- .residue_io_fixture()

  warnings <- character()
  result <- withCallingHandlers(
    .residue_footprint(
      fx,
      a_denominator = "nonzero",
      conserve_extensions = FALSE
    ),
    warning = function(w) {
      warnings <<- c(warnings, class(w)[1])
      invokeRestart("muffleWarning")
    }
  )
  testthat::expect_true("whep_residue_output_inputs" %in% warnings)

  # 0.1 * (95 + 100 * 5): the capped 1 / 1e-12 multiplier over-traces sector
  # 1 six-fold, and 50 of the 59.5 lands on the residue sector's demand.
  testthat::expect_equal(sum(result$value), 59.5)
  testthat::expect_equal(result$value[result$target_item == 20L], 50)
  testthat::expect_equal(unique(result$method_a_denominator), "nonzero")

  report <- check_footprint_conservation(
    result,
    fx$extensions,
    fx$labels,
    fx$x_vec
  )
  testthat::expect_equal(
    report$status[report$origin_item == 10L],
    "over_traced"
  )
})

testthat::test_that("residue columns without inputs give identical A", {
  fx <- .residue_io_fixture()
  fx$z_mat <- matrix(0, 2, 2)
  fx$y_mat <- matrix(c(100, 1e-12), ncol = 1)

  traceable <- testthat::expect_no_warning(.residue_footprint(fx))
  nonzero <- testthat::expect_no_warning(
    .residue_footprint(fx, a_denominator = "nonzero")
  )

  testthat::expect_equal(
    dplyr::select(traceable, -method_a_denominator),
    dplyr::select(nonzero, -method_a_denominator)
  )
  testthat::expect_equal(sum(traceable$value), 10)
})

testthat::test_that("compute_footprint validates a_denominator", {
  fx <- .residue_io_fixture()
  testthat::expect_error(
    .residue_footprint(fx, a_denominator = "bogus"),
    class = "rlang_error"
  )
})

testthat::test_that("a precomputed l_inv is recorded as such", {
  result <- compute_footprint(
    diag(2),
    c(100, 100),
    matrix(c(1, 1), ncol = 1),
    c(1, 1),
    tibble::tibble(
      polity_code = c("ARM-1991-2025", "ARM-1991-2025"),
      item_cbs_code = c(10L, 20L)
    )
  )
  testthat::expect_equal(
    unique(result$method_a_denominator),
    "precomputed_l_inv"
  )
})

# Polity-native end-to-end MRIO -> footprint -> conservation -> FABIO (whep#1674)

testthat::test_that("polity-native MRIO footprint conserves mass and projects cleanly to FABIO regions", {
  testthat::skip_if_not_installed("pointblank")
  # Miniature 3-polity economy keyed EXCLUSIVELY on polity_code /
  # partner_polity_code (zero area_code column!). SDN-2011-2025 and
  # SSD-2011-2025 both fold to FABIO region 206; ESP-1800-2025 stays 203.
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
  btd <- tibble::tribble(
    ~year, ~polity_code,    ~partner_polity_code, ~item_cbs_code, ~value,
    2015L, "ESP-1800-2025", "SDN-2011-2025",      2511L,          15,
    2015L, "ESP-1800-2025", "SSD-2011-2025",      2511L,          10,
    2015L, "SDN-2011-2025", "ESP-1800-2025",      2511L,          5,
    2015L, "SDN-2011-2025", "SSD-2011-2025",      2513L,          6,
    2015L, "SSD-2011-2025", "ESP-1800-2025",      2513L,          4
  )
  cbs <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~production, ~import, ~export, ~food, ~other_uses, ~stock_withdrawal, ~stock_addition,
    2015L, "ESP-1800-2025", 2511L,          100,         5,       25,      20,    5,           0,                 0,
    2015L, "ESP-1800-2025", 2513L,          40,          4,       0,       36,    8,           0,                 0,
    2015L, "SDN-2011-2025", 2511L,          80,          15,      5,       36,    10,          0,                 0,
    2015L, "SDN-2011-2025", 2513L,          30,          0,       6,       20,    4,           0,                 0,
    2015L, "SSD-2011-2025", 2511L,          60,          10,      0,       33,    10,          0,                 0,
    2015L, "SSD-2011-2025", 2513L,          20,          6,       4,       18,    4,           0,                 0
  )
  extension <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~impact_u,
    2015L, "ESP-1800-2025", 2511L,          500,
    2015L, "SDN-2011-2025", 2511L,          320,
    2015L, "SSD-2011-2025", 2511L,          180
  )

  # Supply-use balance check retains polity_code
  su_bal <- whep::check_supply_use_balance(
    cbs |>
      dplyr::mutate(
        feed = 0,
        seed = c(5, 0, 4, 0, 2, 0),
        processing = c(50, 0, 40, 0, 25, 0)
      )
  )
  testthat::expect_true("polity_code" %in% names(su_bal))
  testthat::expect_true(all(su_bal$balanced))

  # 1. Build polity-native IO model
  io <- whep::build_io_model(su, btd, cbs)
  testthat::expect_false("area_code" %in% names(io$labels[[1]]))

  # 2. Compute polity-native footprint end-to-end
  fp <- whep::build_footprint(extension, io = io)
  testthat::expect_false("origin_area" %in% names(fp))
  testthat::expect_false("target_area" %in% names(fp))
  pointblank::expect_col_exists(
    fp,
    c(
      "year",
      "origin_polity_code",
      "origin_polity_name",
      "origin_polity_has_geometry",
      "origin_item",
      "target_polity_code",
      "target_polity_name",
      "target_polity_has_geometry",
      "target_item",
      "target_fd",
      "value"
    )
  )

  # 3. Exact global conservation (< 1e-6) via conservation and invariant checks.
  aligned <- whep::align_extension(extension, io$labels[[1]], 2015L)
  report <- whep::check_footprint_conservation(
    fp,
    extensions = aligned,
    labels = io$labels[[1]],
    x_vec = io$X[[1]]
  )
  testthat::expect_true("origin_polity_code" %in% names(report))
  summary <- whep::assert_footprint_invariants(
    fp,
    extensions = aligned,
    labels = io$labels[[1]],
    x_vec = io$X[[1]],
    max_rel_loss = 1e-6
  )
  testthat::expect_equal(summary$n_over_traced, 0L)
  testthat::expect_equal(summary$n_flagged, 0L)
  testthat::expect_equal(
    summary$total_embodied,
    sum(extension$impact_u),
    tolerance = 1e-6
  )
  testthat::expect_equal(
    sum(fp$value),
    sum(extension$impact_u),
    tolerance = 1e-6
  )

  # 4. Direct compute_footprint() without fd_labels also works natively
  fp_direct <- whep::compute_footprint(
    z_mat = io$Z[[1]],
    x_vec = io$X[[1]],
    y_mat = io$Y[[1]],
    extensions = aligned,
    labels = io$labels[[1]]
  )
  testthat::expect_false("origin_area" %in% names(fp_direct))
  testthat::expect_equal(
    sum(fp_direct$value),
    sum(extension$impact_u),
    tolerance = 1e-6
  )

  # 5. Boundary-2 FABIO projection collapses SDN-2011-2025 + SSD-2011-2025 into
  # FABIO region 206 with exact global sum conservation (< 1e-6)
  fp_fabio <- whep::build_footprint(extension, io = io, project_fabio = TRUE)
  testthat::expect_setequal(
    unique(fp_fabio$origin_polity_area_code),
    c(203L, 206L)
  )
  testthat::expect_setequal(
    unique(fp_fabio$target_polity_area_code),
    c(203L, 206L)
  )
  testthat::expect_equal(
    sum(fp_fabio$value),
    sum(fp$value),
    tolerance = 1e-6
  )
  # Origin 206 equals SDN + SSD direct extension (320 + 180 = 500)
  orig_206 <- sum(fp_fabio$value[fp_fabio$origin_polity_area_code == 206L])
  testthat::expect_equal(orig_206, 500, tolerance = 1e-6)

  # Direct .project_to_fabio_regions() on consumer totals also conserves sum
  by_consumer <- fp |>
    dplyr::summarise(
      value = sum(.data$value),
      .by = c("year", "target_polity_code")
    )
  fabio_consumer <- whep:::.project_to_fabio_regions(
    by_consumer,
    value_cols = "value",
    polity_col = "target_polity_code"
  )
  testthat::expect_setequal(fabio_consumer$polity_area_code, c(203L, 206L))
  testthat::expect_equal(
    sum(fabio_consumer$value),
    sum(fp$value),
    tolerance = 1e-6
  )
})

testthat::test_that("compute_footprint pure polity_code matches area_code numerically", {
  z <- matrix(
    c(5, 2, 1, 0, 3, 1, 0, 2, 0, 1, 4, 0, 1, 0, 1, 3),
    nrow = 4,
    byrow = TRUE
  )
  y <- matrix(
    c(30, 20, 10, 5, 25, 15, 8, 3),
    nrow = 4,
    ncol = 4
  )
  x <- rowSums(z) + rowSums(y)
  l_inv <- compute_leontief_inverse(z, x)
  extensions <- c(10, 5, 8, 3)

  # Spain (203 -> ESP-1800-2025), Australia (10 -> AUS-1901-2025)
  area_to_pol <- c("203" = "ESP-1800-2025", "10" = "AUS-1901-2025")
  labels_area <- tibble::tibble(
    area_code = c(203L, 203L, 10L, 10L),
    item_cbs_code = c(2511L, 2513L, 2511L, 2513L)
  )
  fd_area <- tibble::tibble(
    area_code = c(203L, 203L, 10L, 10L),
    fd_col = c("food", "other_uses", "food", "other_uses")
  )
  labels_pol <- tibble::tibble(
    polity_code = c(
      "ESP-1800-2025",
      "ESP-1800-2025",
      "AUS-1901-2025",
      "AUS-1901-2025"
    ),
    item_cbs_code = c(2511L, 2513L, 2511L, 2513L)
  )
  fd_pol <- tibble::tibble(
    polity_code = c(
      "ESP-1800-2025",
      "ESP-1800-2025",
      "AUS-1901-2025",
      "AUS-1901-2025"
    ),
    fd_col = c("food", "other_uses", "food", "other_uses")
  )

  # Dense l_inv + fd_labels: pure polity_code vs area_code exact parity
  fp_area <- compute_footprint(
    l_inv = l_inv,
    x_vec = x,
    y_mat = y,
    extensions = extensions,
    labels = labels_area,
    fd_labels = fd_area
  ) |>
    dplyr::mutate(
      origin_key = unname(area_to_pol[as.character(.data$origin_area)]),
      target_key = unname(area_to_pol[as.character(.data$target_area)])
    ) |>
    dplyr::arrange(
      .data$origin_key,
      .data$origin_item,
      .data$target_key,
      .data$target_item,
      .data$target_fd
    )

  fp_pol <- compute_footprint(
    l_inv = l_inv,
    x_vec = x,
    y_mat = y,
    extensions = extensions,
    labels = labels_pol,
    fd_labels = fd_pol
  ) |>
    dplyr::arrange(
      .data$origin_polity_code,
      .data$origin_item,
      .data$target_polity_code,
      .data$target_item,
      .data$target_fd
    )

  testthat::expect_false("origin_area" %in% names(fp_pol))
  testthat::expect_false("target_area" %in% names(fp_pol))
  testthat::expect_equal(fp_pol$origin_polity_code, fp_area$origin_key)
  testthat::expect_equal(fp_pol$target_polity_code, fp_area$target_key)
  testthat::expect_equal(fp_pol$value, fp_area$value, tolerance = 1e-12)
  testthat::expect_equal(sum(fp_pol$value), sum(extensions), tolerance = 1e-6)

  # Boundary-1 promotion: reporting_polity_code-only labels + (area_code, year)
  # fd_labels resolve cleanly onto polity_code with exact parity.
  labels_rep <- dplyr::rename(labels_pol, reporting_polity_code = "polity_code")
  fd_legacy_yr <- dplyr::mutate(fd_area, year = 2015L)
  fp_boundary <- compute_footprint(
    z_mat = z,
    x_vec = x,
    y_mat = y,
    extensions = extensions,
    labels = labels_rep,
    fd_labels = fd_legacy_yr
  ) |>
    dplyr::arrange(
      .data$origin_polity_code,
      .data$origin_item,
      .data$target_polity_code,
      .data$target_item,
      .data$target_fd
    )
  testthat::expect_false("origin_area" %in% names(fp_boundary))
  testthat::expect_false("target_area" %in% names(fp_boundary))
  testthat::expect_equal(fp_boundary$value, fp_pol$value, tolerance = 1e-8)

  # Direct (no fd_labels) + zero-extension polity schema
  fp_zero <- compute_footprint(
    z_mat = Matrix::Matrix(0, nrow = 4, ncol = 4, sparse = TRUE),
    x_vec = x,
    y_mat = matrix(0, nrow = 4, ncol = 4),
    extensions = rep(0, 4),
    labels = labels_pol,
    fd_labels = fd_pol
  )
  testthat::expect_equal(nrow(fp_zero), 0L)
  testthat::expect_false("origin_area" %in% names(fp_zero))
  testthat::expect_true("origin_polity_code" %in% names(fp_zero))
})

testthat::test_that("compute_footprint core peeling, dual/primal, and folding match dense L", {
  # 3-country x 6-item economy containing all three (C, P, S) blocks:
  # items 1-2: pure primary P (zero cols in A_KK), items 3-4: coupled core C,
  # items 5-6: sinks S (zero rows in A).
  set.seed(303)
  n_a <- 3L
  n_it <- 6L
  n <- n_a * n_it
  n_fd <- 4L
  polities <- c("AUS-1901-2025", "FRA-1919-2025", "ESP-1800-2025")
  items <- seq_len(n_it) * 10L

  z <- matrix(0, n, n)
  for (a in seq_len(n_a)) {
    for (c_it in 3:6) {
      col <- (a - 1L) * n_it + c_it
      for (sa in seq_len(n_a)) {
        for (sit in 1:4) {
          if ((sa + sit + col) %% 3L == 0L) {
            z[(sa - 1L) * n_it + sit, col] <- 1 + ((sa * sit) %% 4L)
          }
        }
      }
    }
  }

  # Collinear trade-share FD cols (food/other/losses) + non-collinear stock_addition
  y <- matrix(0, n, n_a * n_fd)
  for (a in seq_len(n_a)) {
    for (it in seq_len(n_it)) {
      sh <- c(0.5, 0.3, 0.2)
      rows <- (seq_len(n_a) - 1L) * n_it + it
      dems <- c(20, 8, 5, 3) + a + it * 0.5
      for (d in seq_len(n_fd)) {
        y[rows, (a - 1L) * n_fd + d] <- sh * dems[d]
      }
      # Domestic stock_withdrawal breaks collinearity on stock_addition (d = 3)
      y[(a - 1L) * n_it + it, (a - 1L) * n_fd + 3L] <-
        y[(a - 1L) * n_it + it, (a - 1L) * n_fd + 3L] - 12
    }
  }

  x <- rowSums(z) + rowSums(abs(y)) + 25
  ext <- seq_len(n) * 3.5
  ext[c(6L, 12L)] <- 0
  l_inv <- compute_leontief_inverse(z, x)
  labels <- tibble::tibble(
    polity_code = rep(polities, each = n_it),
    item_cbs_code = rep(items, times = n_a)
  )
  fd_labels <- tibble::tibble(
    polity_code = rep(polities, each = n_fd),
    fd_col = rep(c("food", "other_uses", "stock_addition", "losses"), n_a)
  )

  # Dual path (n_dual = 12 <= n_primal after folding) with fd_labels
  fp_sparse <- compute_footprint(
    z_mat = Matrix::Matrix(z, sparse = TRUE),
    x_vec = x,
    y_mat = Matrix::Matrix(y, sparse = TRUE),
    extensions = ext,
    labels = labels,
    fd_labels = fd_labels,
    conserve_extensions = TRUE
  )
  fp_dense <- compute_footprint(
    l_inv = l_inv,
    x_vec = x,
    y_mat = y,
    extensions = ext,
    labels = labels,
    fd_labels = fd_labels,
    conserve_extensions = TRUE
  )

  keys <- c(
    "origin_polity_code",
    "origin_item",
    "target_polity_code",
    "target_item",
    "target_fd"
  )
  sp_ord <- dplyr::arrange(fp_sparse, dplyr::across(dplyr::all_of(keys)))
  dn_ord <- dplyr::arrange(fp_dense, dplyr::across(dplyr::all_of(keys)))
  testthat::expect_null(attr(fp_sparse, ".internal.selfref"))
  testthat::expect_equal(
    dplyr::select(sp_ord, -method_a_denominator),
    dplyr::select(dn_ord, -method_a_denominator),
    tolerance = 1e-8
  )

  # Primal path (direct 1-column Y -> n_primal = 1 < n_dual)
  y1 <- matrix(rowSums(pmax(y, 0)), ncol = 1L)
  fp_dir_sp <- compute_footprint(
    z_mat = Matrix::Matrix(z, sparse = TRUE),
    x_vec = x,
    y_mat = y1,
    extensions = ext,
    labels = labels,
    conserve_extensions = FALSE
  )
  fp_dir_dn <- compute_footprint(
    l_inv = l_inv,
    x_vec = x,
    y_mat = y1,
    extensions = ext,
    labels = labels,
    conserve_extensions = FALSE
  )
  dir_keys <- c(
    "origin_polity_code",
    "origin_item",
    "target_polity_code",
    "target_item"
  )
  testthat::expect_equal(
    dplyr::arrange(fp_dir_sp, dplyr::across(dplyr::all_of(dir_keys)))$value,
    dplyr::arrange(fp_dir_dn, dplyr::across(dplyr::all_of(dir_keys)))$value,
    tolerance = 1e-8
  )

  # Balanced economy satisfies conservation invariants cleanly
  y_pos <- pmax(y, 0)
  x_bal <- rowSums(z) + rowSums(y_pos)
  fp_bal <- compute_footprint(
    z_mat = Matrix::Matrix(z, sparse = TRUE),
    x_vec = x_bal,
    y_mat = Matrix::Matrix(y_pos, sparse = TRUE),
    extensions = ext,
    labels = labels,
    fd_labels = fd_labels
  )
  inv <- assert_footprint_invariants(
    fp_bal,
    ext,
    labels,
    x_bal,
    max_rel_loss = 1e-6
  )
  testthat::expect_equal(inv$n_over_traced, 0L)
  testthat::expect_equal(inv$n_flagged, 0L)
})

testthat::test_that("compute_footprint handles pure DAG, all-sink, n=1, and sparse-LU fallback", {
  # Pure 2-layer DAG (C is empty; raw dtCMatrix input)
  z_dag <- matrix(0, 4, 4)
  z_dag[1:2, 3:4] <- matrix(c(5, 2, 1, 4), 2, 2)
  y_dag <- matrix(c(10, 5, 20, 15, 5, 2.5, 10, 7.5), 4, 2)
  x_dag <- rowSums(z_dag) + rowSums(y_dag)
  ext_dag <- c(40, 20, 10, 5)
  lbl_dag <- tibble::tibble(
    polity_code = rep(c("ESP-1800-2025", "AUS-1901-2025"), each = 2L),
    item_cbs_code = c(10L, 20L, 10L, 20L)
  )
  fd_dag <- tibble::tibble(
    polity_code = c("ESP-1800-2025", "ESP-1800-2025"),
    fd_col = c("food", "losses")
  )
  l_dag <- compute_leontief_inverse(z_dag, x_dag)
  fp_dag_sp <- compute_footprint(
    z_mat = Matrix::Matrix(z_dag, sparse = TRUE),
    x_vec = x_dag,
    y_mat = y_dag,
    extensions = ext_dag,
    labels = lbl_dag,
    fd_labels = fd_dag
  )
  fp_dag_dn <- compute_footprint(
    l_inv = l_dag,
    x_vec = x_dag,
    y_mat = y_dag,
    extensions = ext_dag,
    labels = lbl_dag,
    fd_labels = fd_dag
  )
  k_pol <- c(
    "origin_polity_code",
    "origin_item",
    "target_polity_code",
    "target_item",
    "target_fd"
  )
  testthat::expect_equal(
    dplyr::arrange(fp_dag_sp, dplyr::across(dplyr::all_of(k_pol)))$value,
    dplyr::arrange(fp_dag_dn, dplyr::across(dplyr::all_of(k_pol)))$value,
    tolerance = 1e-8
  )

  # All-sink (A == 0, raw ddiMatrix) and n = 1 non-zero A
  fp_zero_a <- compute_footprint(
    z_mat = Matrix::Diagonal(n = 4L, x = rep(0, 4L)),
    x_vec = x_dag,
    y_mat = y_dag,
    extensions = ext_dag,
    labels = lbl_dag,
    fd_labels = fd_dag
  )
  testthat::expect_equal(
    sum(fp_zero_a$value),
    sum(ext_dag * rowSums(y_dag) / x_dag),
    tolerance = 1e-8
  )

  fp_n1 <- compute_footprint(
    z_mat = matrix(50, 1L, 1L),
    x_vec = 100,
    y_mat = matrix(50, 1L, 1L),
    extensions = 40,
    labels = tibble::tibble(
      polity_code = "ESP-1800-2025",
      item_cbs_code = 10L
    ),
    fd_labels = tibble::tibble(
      polity_code = "ESP-1800-2025",
      fd_col = "food"
    )
  )
  testthat::expect_equal(fp_n1$value, 40, tolerance = 1e-8)

  # Sparse-LU fallback (nc = 520 > 512 and nnz(a_cc) = 520 < 2 * nc)
  n_sp <- 520L
  z_sp <- Matrix::Diagonal(n = n_sp, x = rep(20, n_sp))
  x_sp <- rep(100, n_sp)
  y_sp <- Matrix::sparseMatrix(
    i = seq_len(n_sp),
    j = rep(1:4, length.out = n_sp),
    x = rep(80, n_sp),
    dims = c(n_sp, 4L)
  )
  lbl_sp <- tibble::tibble(
    polity_code = rep(c("ESP-1800-2025", "AUS-1901-2025"), each = n_sp / 2L),
    item_cbs_code = rep(seq_len(n_sp / 2L), 2L)
  )
  fd_sp <- tibble::tibble(
    polity_code = c(
      "ESP-1800-2025",
      "ESP-1800-2025",
      "AUS-1901-2025",
      "AUS-1901-2025"
    ),
    fd_col = c("food", "other_uses", "food", "other_uses")
  )
  # Dual sparse-LU (n_dual = 10 <= n_primal = 520)
  ext_few <- c(rep(10, 10L), rep(0, n_sp - 10L))
  fp_sp_dual <- compute_footprint(
    z_mat = z_sp,
    x_vec = x_sp,
    y_mat = y_sp,
    extensions = ext_few,
    labels = lbl_sp,
    fd_labels = fd_sp,
    conserve_extensions = FALSE
  )
  testthat::expect_equal(sum(fp_sp_dual$value), 100, tolerance = 1e-7)

  # Primal sparse-LU (direct 4-col Y -> n_primal = 4 < n_dual = 520)
  fp_sp_primal <- compute_footprint(
    z_mat = z_sp,
    x_vec = x_sp,
    y_mat = y_sp,
    extensions = rep(10, n_sp),
    labels = lbl_sp,
    conserve_extensions = FALSE
  )
  testthat::expect_equal(sum(fp_sp_primal$value), 5200, tolerance = 1e-6)
})

testthat::test_that(".conserve_footprint_extensions handles duplicates, unmatched keys, NA, and dt fallback", {
  # Duplicate origin sector in labels, over-traced key, under-traced key,
  # unmatched origin, NA value, and polity_code mode.
  labels <- tibble::tribble(
    ~polity_code    , ~item_cbs_code ,
    "ESP-1800-2025" ,            10L ,
    "ESP-1800-2025" ,            10L ,
    "AUS-1901-2025" ,            20L
  )
  extensions <- c(30, 20, 100) # ESP-10 total = 50, AUS-20 total = 100
  x_vec <- c(100, 100, 100)
  res <- tibble::tribble(
    ~origin_polity_code , ~origin_item , ~value  ,
    "ESP-1800-2025"     ,          10L ,    60   ,
    "ESP-1800-2025"     ,          10L ,    40   ,
    "AUS-1901-2025"     ,          20L ,    25   ,
    "UNKNOWN-1900-2025" ,          10L ,    15   ,
    "AUS-1901-2025"     ,          20L , NA_real_
  )

  conserved <- whep:::.conserve_footprint_extensions(
    res,
    labels,
    extensions,
    x_vec,
    output_tol = 1e-8
  )
  testthat::expect_s3_class(conserved, "tbl_df")
  testthat::expect_null(attr(conserved, ".internal.selfref"))
  testthat::expect_equal(nrow(conserved), 3L)
  testthat::expect_equal(conserved$value, c(30, 20, 25), tolerance = 1e-12)

  # Direct parity between integer-packed and 2-column data.table scale helpers
  s_int <- whep:::.fp_conserve_scales_int(
    c(1L, 1L, 2L),
    c(1L, 1L, 2L),
    c(1L, 1L, 2L, NA_integer_, 2L),
    c(1L, 1L, 2L, 1L, 2L),
    extensions,
    c(60, 40, 25, 15, 0),
    4L,
    2L
  )
  s_dt <- whep:::.fp_conserve_scales_dt(
    c(1L, 1L, 2L),
    c(1L, 1L, 2L),
    c(1L, 1L, 2L, NA_integer_, 2L),
    c(1L, 1L, 2L, 1L, 2L),
    extensions,
    c(60, 40, 25, 15, 0)
  )
  testthat::expect_equal(s_dt, s_int, tolerance = 1e-15)
})

testthat::test_that("sparse-LU core path with P/C/S blocks matches dense l_inv and preserves restricted provenance", {
  # Build a 600-sector block-sparse system (nc = 550 > 512) with pure primary
  # inputs P (25 sectors), cyclic core C (550 sectors in 25 decoupled blocks),
  # and sinks S (25 sectors) so .fp_prepare_core_lu() takes the sparse LU path
  # and exercises .fp_add_row_subset() for P rows in .fp_solve_dual().
  n_p <- 25L
  n_c <- 550L
  n_s <- 25L
  n <- n_p + n_c + n_s
  c_off <- n_p
  s_off <- n_p + n_c
  c_chain <- which(seq_len(n_c) %% 22L != 0L)
  ii <- c(
    seq_len(n_p),
    seq_len(n_p),
    c_off + seq_len(n_c),
    c_off + c_chain,
    c_off + seq_len(n_s)
  )
  jj <- c(
    c_off + seq_len(n_p),
    s_off + seq_len(n_p),
    c_off + seq_len(n_c),
    c_off + c_chain + 1L,
    s_off + seq_len(n_s)
  )
  xx <- c(
    rep(10, n_p),
    rep(5, n_p),
    rep(8, n_c),
    rep(4, length(c_chain)),
    rep(12, n_s)
  )
  z_mat <- Matrix::sparseMatrix(
    i = ii,
    j = jj,
    x = xx,
    dims = c(n, n),
    repr = "C"
  )
  y_mat <- Matrix::sparseMatrix(
    i = c(seq_len(n_p), c_off + seq_len(n_c), s_off + seq_len(n_s)),
    j = c(rep(1L, n_p), ((seq_len(n_c) - 1L) %% 25L) + 1L, seq_len(n_s)),
    x = rep(50, n),
    dims = c(n, 25L),
    repr = "C"
  )
  x_vec <- as.numeric(Matrix::rowSums(z_mat) + Matrix::rowSums(y_mat))
  ext <- rep(0, n)
  ext[seq_len(n_p)] <- 20
  ext[c_off + seq_len(30L)] <- 15
  pols <- head(whep::polities$polity_code, 25L)
  labels <- whep::whep_carry_access(
    tibble::tibble(
      polity_code = rep(pols, length.out = n),
      item_cbs_code = rep(seq_len(24L), each = 25L),
      data_access = "restricted"
    )
  )
  fd_labels <- tibble::tibble(polity_code = pols, fd_col = rep("food", 25L))

  a_mat <- whep:::.technical_coefficients(z_mat, x_vec, min_output = 1e-8)
  core <- whep:::.fp_peel_core(a_mat)
  core_lu <- whep:::.fp_prepare_core_lu(
    core$a_cc,
    eps = 1e-10,
    n_rhs = 55L,
    transpose = TRUE
  )
  testthat::expect_false(core_lu$dense)

  l_inv <- suppressMessages(whep::compute_leontief_inverse(z_mat, x_vec))
  fp_sp <- suppressMessages(whep::compute_footprint(
    x_vec = x_vec,
    y_mat = y_mat,
    extensions = ext,
    labels = labels,
    z_mat = z_mat,
    fd_labels = fd_labels
  ))
  fp_dn <- suppressMessages(whep::compute_footprint(
    l_inv = l_inv,
    x_vec = x_vec,
    y_mat = y_mat,
    extensions = ext,
    labels = labels,
    fd_labels = fd_labels
  ))
  testthat::expect_identical(whep::whep_data_access(fp_sp), "restricted")
  testthat::expect_identical(whep::whep_data_access(fp_dn), "restricted")
  testthat::expect_equal(sum(fp_sp$value), sum(ext), tolerance = 1e-6)
  testthat::expect_equal(sum(fp_sp$value), sum(fp_dn$value), tolerance = 1e-9)

  ord_keys <- c(
    "origin_polity_code",
    "origin_item",
    "target_polity_code",
    "target_item",
    "target_fd"
  )
  sp_s <- dplyr::arrange(fp_sp, dplyr::across(dplyr::all_of(ord_keys)))
  dn_s <- dplyr::arrange(fp_dn, dplyr::across(dplyr::all_of(ord_keys)))
  # Sparse path uses eps = 1e-10 diagonal regularisation vs eps = 0 in l_inv.
  testthat::expect_equal(sp_s$value, dn_s$value, tolerance = 1e-7)

  # Direct sparse-LU vs dense-LU parity inside .fp_solve_dual() at same eps
  intensity <- whep:::.extension_intensity(ext, x_vec, 1e-8)
  u_items <- sort(unique(labels$item_cbs_code))
  rhs <- whep:::.fp_build_fd_rhs(
    y_mat,
    match(labels$item_cbs_code, u_items),
    length(u_items)
  )
  fold <- whep:::.fp_fold_rhs(rhs, fd_labels$polity_code)
  c_ext <- which(intensity[core$c_idx] != 0)
  p_ext <- which(intensity[core$p_idx] != 0)
  a_t <- Matrix::t(core$a_cc)
  a_t@x <- -a_t@x
  m_t <- methods::as(a_t, "unpackedMatrix")
  Matrix::diag(m_t) <- Matrix::diag(m_t) + 1 + 1e-10
  lu_dense <- list(dense = TRUE, lu_d = Matrix::lu(m_t))
  ch_sp <- whep:::.fp_solve_dual(
    core,
    intensity,
    fold$v_u,
    c_ext,
    p_ext,
    1e-10,
    core_lu
  )
  ch_dn <- whep:::.fp_solve_dual(
    core,
    intensity,
    fold$v_u,
    c_ext,
    p_ext,
    1e-10,
    lu_dense
  )
  tbl_sp <- whep:::.fp_chunks_to_fd_tbl(ch_sp, fold, labels, u_items, fd_labels)
  tbl_dn <- whep:::.fp_chunks_to_fd_tbl(ch_dn, fold, labels, u_items, fd_labels)
  tbl_sp <- dplyr::arrange(tbl_sp, dplyr::across(dplyr::all_of(ord_keys)))
  tbl_dn <- dplyr::arrange(tbl_dn, dplyr::across(dplyr::all_of(ord_keys)))
  testthat::expect_equal(tbl_sp$value, tbl_dn$value, tolerance = 1e-13)
})

testthat::test_that("compute_footprint infers target labels when labels$polity_code contains NA", {
  labels <- tibble::tibble(
    polity_code = rep(
      c("ESP-1800-2025", "FRA-1800-2025", NA_character_),
      each = 2L
    ),
    item_cbs_code = rep(c(2511L, 2513L), 3L)
  )
  fp <- suppressMessages(whep::compute_footprint(
    l_inv = diag(6L),
    x_vec = rep(10, 6L),
    y_mat = matrix(1, 6L, 3L),
    extensions = rep(1, 6L),
    labels = labels,
    fd_labels = NULL
  ))

  testthat::expect_s3_class(fp, "tbl_df")
  testthat::expect_equal(nrow(fp), 18L)
  testthat::expect_setequal(
    unique(fp$target_polity_code),
    c("ESP-1800-2025", "FRA-1800-2025", NA_character_)
  )
  testthat::expect_equal(sum(fp$value), 1.8, tolerance = 1e-12)

  # Degenerate 0-row labels must not crash on n_cols %% 0L.
  inferred_empty <- whep:::.infer_target_labels(
    matrix(0, nrow = 0L, ncol = 2L),
    labels[0L, ]
  )
  testthat::expect_identical(nrow(inferred_empty), 2L)
  testthat::expect_true(all(is.na(inferred_empty$polity_code)))
})
