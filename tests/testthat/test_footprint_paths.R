testthat::test_that("compute_footprint_paths decomposes first intermediate use", {
  z_mat <- matrix(c(0, 50, 0, 0), nrow = 2, byrow = TRUE)
  x_vec <- c(100, 200)
  y_mat <- matrix(c(10, 100), nrow = 2)
  extensions <- c(200, 0)
  labels <- tibble::tibble(
    polity_code = c("ARM-1991-2025", "ARM-1991-2025"),
    item_cbs_code = c(10L, 20L)
  )
  fd_labels <- tibble::tibble(
    polity_code = "AFG-1919-2025",
    fd_col = "food"
  )

  paths <- compute_footprint_paths(
    z_mat = z_mat,
    x_vec = x_vec,
    y_mat = y_mat,
    extensions = extensions,
    labels = labels,
    fd_labels = fd_labels,
    origin_area = "ARM-1991-2025",
    origin_item = 10L,
    conserve_extensions = FALSE
  )

  testthat::expect_equal(nrow(paths), 2)
  testthat::expect_equal(sum(paths$value), 70)

  direct <- dplyr::filter(paths, path_type == "final_demand")
  testthat::expect_equal(direct$use_polity_code, "AFG-1919-2025")
  testthat::expect_equal(direct$use_item, 10L)
  testthat::expect_equal(direct$value, 20)

  intermediate <- dplyr::filter(paths, path_type == "intermediate")
  testthat::expect_equal(intermediate$use_polity_code, "ARM-1991-2025")
  testthat::expect_equal(intermediate$use_item, 20L)
  testthat::expect_equal(intermediate$target_polity_code, "AFG-1919-2025")
  testthat::expect_equal(intermediate$target_item, 20L)
  testthat::expect_equal(intermediate$value, 50)
})

testthat::test_that("path totals reconcile with footprint under equal cap", {
  # Column 2 of A sums to 100 / 50 = 2, i.e. within (0.999, 100]. The old
  # path default cap of 0.999 would clip it while compute_footprint's cap of
  # 100 would not, breaking reconciliation. With a shared cap the path totals
  # must equal the footprint totals exactly.
  z_mat <- matrix(c(0, 100, 0, 0), nrow = 2, byrow = TRUE)
  x_vec <- c(100, 50)
  y_mat <- matrix(c(0, 50), nrow = 2)
  extensions <- c(100, 0)
  labels <- tibble::tibble(
    polity_code = c("ARM-1991-2025", "ARM-1991-2025"),
    item_cbs_code = c(10L, 20L)
  )
  fd_labels <- tibble::tibble(polity_code = "AFG-1919-2025", fd_col = "food")

  fp <- compute_footprint(
    x_vec = x_vec,
    y_mat = y_mat,
    extensions = extensions,
    labels = labels,
    z_mat = z_mat,
    fd_labels = fd_labels,
    conserve_extensions = FALSE
  )
  paths <- compute_footprint_paths(
    z_mat = z_mat,
    x_vec = x_vec,
    y_mat = y_mat,
    extensions = extensions,
    labels = labels,
    fd_labels = fd_labels,
    conserve_extensions = FALSE
  )
  product_paths <- compute_fp_product_paths(
    z_mat = z_mat,
    x_vec = x_vec,
    y_mat = y_mat,
    extensions = extensions,
    labels = labels,
    fd_labels = fd_labels,
    conserve_extensions = FALSE
  )

  testthat::expect_equal(sum(fp$value), 100)
  testthat::expect_equal(sum(paths$value), sum(fp$value))
  testthat::expect_equal(sum(product_paths$value), sum(fp$value))
})

testthat::test_that("compute_footprint_paths validates max_column_sum", {
  testthat::expect_error(
    compute_footprint_paths(
      z_mat = matrix(0, nrow = 1, ncol = 1),
      x_vec = 1,
      y_mat = matrix(1, nrow = 1),
      extensions = 1,
      labels = tibble::tibble(
        polity_code = "ARM-1991-2025",
        item_cbs_code = 1L
      ),
      fd_labels = tibble::tibble(
        polity_code = "ARM-1991-2025",
        fd_col = "food"
      ),
      max_column_sum = -1
    ),
    "max_column_sum"
  )
})

testthat::test_that("compute_footprint_paths returns empty output for extension-free origin", {
  # This used to select a polity absent from `labels`, which is now an error
  # rather than a silent empty table. The empty-output schema still has to
  # hold, so reach it the legitimate way: a selected origin polity that
  # carries no extension at all.
  paths <- compute_footprint_paths(
    z_mat = matrix(0, nrow = 2, ncol = 2),
    x_vec = c(1, 1),
    y_mat = matrix(c(1, 1), nrow = 2),
    extensions = c(0, 1),
    labels = tibble::tibble(
      polity_code = c("ARM-1991-2025", "AFG-1919-2025"),
      item_cbs_code = c(1L, 2L)
    ),
    fd_labels = tibble::tibble(polity_code = "ARM-1991-2025", fd_col = "food"),
    origin_area = "ARM-1991-2025"
  )

  testthat::expect_equal(nrow(paths), 0)
  testthat::expect_named(
    paths,
    c(
      "origin_polity_code",
      "origin_polity_name",
      "origin_polity_has_geometry",
      "origin_item",
      "use_polity_code",
      "use_polity_name",
      "use_polity_has_geometry",
      "use_item",
      "target_polity_code",
      "target_polity_name",
      "target_polity_has_geometry",
      "target_item",
      "target_fd",
      "path_type",
      "value"
    )
  )
})

testthat::test_that("origin_area selects unfolded polity_code directly", {
  z_mat <- matrix(c(0, 50, 0, 0), nrow = 2, byrow = TRUE)
  x_vec <- c(100, 200)
  y_mat <- matrix(c(10, 100), nrow = 2)
  extensions <- c(200, 0)
  labels <- tibble::tibble(
    polity_code = c("SDN-2011-2025", "SSD-2011-2025"),
    item_cbs_code = c(10L, 20L)
  )
  fd_labels <- tibble::tibble(polity_code = "SSD-2011-2025", fd_col = "food")

  by_polity <- compute_footprint_paths(
    z_mat = z_mat,
    x_vec = x_vec,
    y_mat = y_mat,
    extensions = extensions,
    labels = labels,
    fd_labels = fd_labels,
    origin_area = "SDN-2011-2025",
    conserve_extensions = FALSE
  )

  testthat::expect_equal(nrow(by_polity), 2)
  testthat::expect_equal(unique(by_polity$origin_polity_code), "SDN-2011-2025")
})

testthat::test_that("origin_area matches ROW polity_code directly", {
  z_mat <- matrix(0, nrow = 2, ncol = 2)
  x_vec <- c(100, 200)
  y_mat <- matrix(c(10, 20), nrow = 2)
  extensions <- c(100, 200)
  labels <- tibble::tibble(
    polity_code = c("SDN-2011-2025", "ROW-1850-2025"),
    item_cbs_code = c(10L, 20L)
  )
  fd_labels <- tibble::tibble(polity_code = "ROW-1850-2025", fd_col = "food")

  by_polity <- compute_footprint_paths(
    z_mat = z_mat,
    x_vec = x_vec,
    y_mat = y_mat,
    extensions = extensions,
    labels = labels,
    fd_labels = fd_labels,
    origin_area = "ROW-1850-2025",
    conserve_extensions = FALSE
  )

  testthat::expect_equal(by_polity$origin_polity_code, "ROW-1850-2025")
})

testthat::test_that("origin_area rejects values that resolve to no sector", {
  # An unresolvable value is a caller mistake, and used to produce an empty
  # table indistinguishable from a genuine zero footprint. A partly resolvable
  # vector stays backward compatible -- the resolvable polities are still
  # traced -- but the dropped values are reported instead of vanishing.
  args <- list(
    z_mat = matrix(0, nrow = 2, ncol = 2),
    x_vec = c(100, 200),
    y_mat = matrix(c(10, 20), nrow = 2),
    extensions = c(100, 200),
    labels = tibble::tibble(
      polity_code = c("SDN-2011-2025", "SSD-2011-2025"),
      item_cbs_code = c(10L, 20L)
    ),
    fd_labels = tibble::tibble(polity_code = "SSD-2011-2025", fd_col = "food"),
    conserve_extensions = FALSE
  )

  testthat::expect_error(
    do.call(compute_footprint_paths, c(args, list(origin_area = "NO-POLITY"))),
    "matches no sector"
  )
  testthat::expect_error(
    do.call(compute_fp_product_paths, c(args, list(origin_area = "NO-POLITY"))),
    "matches no sector"
  )

  testthat::expect_warning(
    partial <- do.call(
      compute_footprint_paths,
      c(args, list(origin_area = c("SDN-2011-2025", "NO-POLITY")))
    ),
    "no sector"
  )
  testthat::expect_equal(unique(partial$origin_polity_code), "SDN-2011-2025")
})

testthat::test_that("compute_fp_product_paths keeps supplied product polity and item", {
  z_mat <- matrix(c(0, 50, 0, 0), nrow = 2, byrow = TRUE)
  x_vec <- c(100, 200)
  y_mat <- matrix(c(10, 100), nrow = 2)
  extensions <- c(200, 0)
  labels <- tibble::tibble(
    polity_code = c("ARM-1991-2025", "ESP-1800-2025"),
    item_cbs_code = c(10L, 20L)
  )
  fd_labels <- tibble::tibble(
    polity_code = "AFG-1919-2025",
    fd_col = "food"
  )

  paths <- compute_fp_product_paths(
    z_mat = z_mat,
    x_vec = x_vec,
    y_mat = y_mat,
    extensions = extensions,
    labels = labels,
    fd_labels = fd_labels,
    origin_area = "ARM-1991-2025",
    origin_item = 10L,
    conserve_extensions = FALSE
  )

  testthat::expect_equal(nrow(paths), 2)
  testthat::expect_equal(sum(paths$value), 70)

  direct <- dplyr::filter(paths, product_item == 10L)
  testthat::expect_equal(direct$product_polity_code, "ARM-1991-2025")
  testthat::expect_equal(direct$target_polity_code, "AFG-1919-2025")
  testthat::expect_equal(direct$value, 20)

  downstream <- dplyr::filter(paths, product_item == 20L)
  testthat::expect_equal(downstream$product_polity_code, "ESP-1800-2025")
  testthat::expect_equal(downstream$target_polity_code, "AFG-1919-2025")
  testthat::expect_equal(downstream$value, 50)
})

testthat::test_that("add_footprint_product_stage splits by supplier shares", {
  footprints <- tibble::tibble(
    origin_polity_code = "ARM-1991-2025",
    origin_item = 10L,
    target_polity_code = "ARM-1991-2025",
    target_polity_name = "Armenia",
    target_item = 20L,
    target_fd = "food",
    value = 100
  )
  y_mat <- Matrix::Matrix(c(80, 20), nrow = 2, sparse = TRUE)
  labels <- tibble::tibble(
    polity_code = c("ARM-1991-2025", "AFG-1919-2025"),
    item_cbs_code = c(20L, 20L)
  )
  fd_labels <- tibble::tibble(
    polity_code = "ARM-1991-2025",
    fd_col = "food"
  )

  result <- add_footprint_product_stage(
    footprints,
    y_mat,
    labels,
    fd_labels,
    max_product_areas = 1
  )

  testthat::expect_equal(sum(result$value), 100)
  testthat::expect_equal(nrow(result), 2)
  testthat::expect_true("Other" %in% result$product_area_name)
  testthat::expect_equal(
    result$value[result$product_area_name == "Other"],
    20
  )
  testthat::expect_equal(unique(result$product_item), 20L)
})

testthat::test_that("product_area_name matches crosswalk polity name", {
  footprints <- tibble::tibble(
    origin_polity_code = "ESP-1800-2025",
    origin_item = 10L,
    target_polity_code = "ESP-1800-2025",
    target_polity_name = "Spain",
    target_item = 20L,
    target_fd = "food",
    value = 100
  )
  y_mat <- Matrix::Matrix(c(60, 40), nrow = 2, sparse = TRUE)
  labels <- tibble::tibble(
    polity_code = c("ESP-1800-2025", "FRA-1919-2025"),
    item_cbs_code = c(20L, 20L)
  )
  fd_labels <- tibble::tibble(polity_code = "ESP-1800-2025", fd_col = "food")

  result <- add_footprint_product_stage(
    footprints,
    y_mat,
    labels,
    fd_labels,
    max_product_areas = 2
  )

  testthat::expect_equal(nrow(result), 2)
  testthat::expect_false("Other" %in% result$product_area_name)
  testthat::expect_equal(
    result$product_area_name,
    result$product_polity_name
  )
})

testthat::test_that("add_footprint_product_stage fills fallback product polity code", {
  footprints <- tibble::tibble(
    origin_polity_code = "ARM-1991-2025",
    origin_item = 10L,
    target_polity_code = "AFG-1919-2025",
    target_polity_name = "Target",
    target_item = 20L,
    target_fd = "food",
    value = 100
  )
  y_mat <- Matrix::Matrix(100, nrow = 1, sparse = TRUE)
  labels <- tibble::tibble(
    polity_code = "ARM-1991-2025",
    item_cbs_code = 99L
  )
  fd_labels <- tibble::tibble(
    polity_code = "AFG-1919-2025",
    fd_col = "food"
  )

  result <- add_footprint_product_stage(
    footprints,
    y_mat,
    labels,
    fd_labels
  )

  testthat::expect_equal(result$product_polity_code, "AFG-1919-2025")
  testthat::expect_equal(result$product_area_name, "Target")
  testthat::expect_equal(result$product_item, 20L)
  testthat::expect_equal(result$value, 100)
})

testthat::test_that("add_footprint_product_stage applies min_share per split row", {
  footprints <- tibble::tibble(
    origin_polity_code = c("ARM-1991-2025", "ARM-1991-2025"),
    origin_item = c(10L, 10L),
    target_polity_code = c("ARM-1991-2025", "ARM-1991-2025"),
    target_polity_name = c("Armenia", "Armenia"),
    target_item = c(20L, 20L),
    target_fd = c("food", "food"),
    value = c(40, 40)
  )
  y_mat <- Matrix::Matrix(c(50, 50), nrow = 2, sparse = TRUE)
  labels <- tibble::tibble(
    polity_code = c("ARM-1991-2025", "AFG-1919-2025"),
    item_cbs_code = c(20L, 20L)
  )
  fd_labels <- tibble::tibble(
    polity_code = "ARM-1991-2025",
    fd_col = "food"
  )

  result <- add_footprint_product_stage(
    footprints,
    y_mat,
    labels,
    fd_labels,
    max_product_areas = 2,
    min_share = 30
  )

  testthat::expect_equal(nrow(result), 0)
})

testthat::test_that("add_footprint_product_stage rejects invalid area labels", {
  footprints <- tibble::tibble(
    origin_polity_code = "ARM-1991-2025",
    origin_item = 10L,
    target_polity_code = "ARM-1991-2025",
    target_polity_name = "Armenia",
    target_item = 20L,
    target_fd = "food",
    value = 100
  )
  y_mat <- Matrix::Matrix(100, nrow = 1, sparse = TRUE)
  labels <- tibble::tibble(
    polity_code = "ARM-1991-2025",
    item_cbs_code = 20L
  )
  fd_labels <- tibble::tibble(
    polity_code = "ARM-1991-2025",
    fd_col = "food"
  )

  testthat::expect_error(
    add_footprint_product_stage(
      footprints,
      y_mat,
      labels,
      fd_labels,
      other_area_name = NA_character_
    ),
    "other_area_name"
  )
})

testthat::test_that("paths share compute_footprint's A denominator (#1110)", {
  # Sector 2 has a residue output (1e-12) but takes 5 of sector 1 as input.
  args <- list(
    z_mat = matrix(c(0, 0, 5, 0), nrow = 2),
    x_vec = c(100, 1e-12),
    y_mat = matrix(c(95, 5), ncol = 1),
    extensions = c(10, 0),
    labels = tibble::tibble(
      polity_code = c("ARM-1991-2025", "ARM-1991-2025"),
      item_cbs_code = c(10L, 20L)
    ),
    fd_labels = tibble::tibble(polity_code = "ARM-1991-2025", fd_col = "food"),
    conserve_extensions = FALSE
  )
  totals <- purrr::map(c("traceable", "nonzero"), function(rule) {
    run <- function(f) {
      suppressWarnings(
        do.call(f, c(args, a_denominator = rule))
      )$value |>
        sum()
    }
    c(
      footprint = run(compute_footprint),
      first_use = run(compute_footprint_paths),
      product = run(compute_fp_product_paths)
    )
  })

  testthat::expect_equal(unname(totals[[1]]), rep(9.5, 3))
  testthat::expect_equal(unname(totals[[2]]), rep(59.5, 3))
})

testthat::test_that("footprint paths and product stage support polity_code without area_code", {
  z_mat <- matrix(c(0, 50, 0, 0), nrow = 2, byrow = TRUE)
  x_vec <- c(100, 200)
  y_mat <- matrix(c(10, 100), nrow = 2)
  extensions <- c(200, 0)
  labels <- tibble::tibble(
    polity_code = c("ESP-1800-2025", "ESP-1800-2025"),
    item_cbs_code = c(2511L, 2513L)
  )
  fd_labels <- tibble::tibble(
    polity_code = "SDN-2011-2025",
    fd_col = "food"
  )

  fp <- whep::compute_footprint(
    z_mat = z_mat,
    x_vec = x_vec,
    y_mat = y_mat,
    extensions = extensions,
    labels = labels,
    fd_labels = fd_labels,
    conserve_extensions = FALSE
  )
  paths <- whep::compute_footprint_paths(
    z_mat = z_mat,
    x_vec = x_vec,
    y_mat = y_mat,
    extensions = extensions,
    labels = labels,
    fd_labels = fd_labels,
    origin_area = "ESP-1800-2025",
    conserve_extensions = FALSE
  )
  prod_paths <- whep::compute_fp_product_paths(
    z_mat = z_mat,
    x_vec = x_vec,
    y_mat = y_mat,
    extensions = extensions,
    labels = labels,
    fd_labels = fd_labels,
    conserve_extensions = FALSE
  )
  staged <- whep::add_footprint_product_stage(
    footprints = fp,
    y_mat = y_mat,
    labels = labels,
    fd_labels = fd_labels
  )

  testthat::expect_false("origin_area" %in% names(paths))
  testthat::expect_false("origin_area" %in% names(prod_paths))
  testthat::expect_true("use_polity_code" %in% names(paths))
  testthat::expect_true("product_polity_code" %in% names(prod_paths))
  testthat::expect_true("product_polity_code" %in% names(staged))
  testthat::expect_equal(sum(paths$value), sum(fp$value), tolerance = 1e-6)
  testthat::expect_equal(sum(prod_paths$value), sum(fp$value), tolerance = 1e-6)
  testthat::expect_equal(sum(staged$value), sum(fp$value), tolerance = 1e-6)

  # Pure polity_code origin_area error / warning branches and empty schema
  testthat::expect_error(
    whep::compute_footprint_paths(
      z_mat = z_mat,
      x_vec = x_vec,
      y_mat = y_mat,
      extensions = extensions,
      labels = labels,
      fd_labels = fd_labels,
      origin_area = "NO-SUCH-POLITY"
    ),
    "matches no sector"
  )
  empty_pol <- whep::compute_footprint_paths(
    z_mat = z_mat,
    x_vec = x_vec,
    y_mat = y_mat,
    extensions = c(0, 0),
    labels = labels,
    fd_labels = fd_labels
  )
  testthat::expect_equal(nrow(empty_pol), 0L)
  testthat::expect_false("origin_area" %in% names(empty_pol))
  testthat::expect_true("use_polity_code" %in% names(empty_pol))

  # Conservation with conserve_extensions = TRUE on pure polity_code paths
  paths_cons <- whep::compute_footprint_paths(
    z_mat = z_mat,
    x_vec = x_vec,
    y_mat = y_mat,
    extensions = extensions,
    labels = labels,
    fd_labels = fd_labels,
    conserve_extensions = TRUE
  )
  testthat::expect_lte(sum(paths_cons$value), sum(extensions) + 1e-6)
})

testthat::test_that("vectorized footprint path builders reconcile totals, strip selfref, and carry restricted provenance", {
  tag <- whep::whep_carry_access(
    tibble::tibble(x = 1, data_access = "restricted")
  )
  # 4 sectors, 3 FD cols (including one all-zero FD column to exercise skip).
  z_mat <- Matrix::sparseMatrix(
    i = c(1L, 2L, 3L),
    j = c(2L, 3L, 4L),
    x = c(30, 20, 10),
    dims = c(4L, 4L)
  )
  x_vec <- c(100, 100, 100, 100)
  y_mat <- Matrix::sparseMatrix(
    i = c(1L, 2L, 4L, 3L),
    j = c(1L, 1L, 1L, 3L),
    x = c(10, 40, 50, 25),
    dims = c(4L, 3L)
  )
  extensions <- c(200, 50, 0, 0)
  labels <- tibble::tibble(
    polity_code = c(
      "ARM-1991-2025",
      "ARM-1991-2025",
      "AFG-1919-2025",
      "AFG-1919-2025"
    ),
    item_cbs_code = c(10L, 20L, 10L, 20L)
  ) |>
    whep::whep_carry_access(tag)
  fd_labels <- tibble::tibble(
    polity_code = c("ARM-1991-2025", "AFG-1919-2025", "AFG-1919-2025"),
    fd_col = c("food", "other", "food")
  )

  fp <- whep::compute_footprint(
    x_vec = x_vec,
    y_mat = y_mat,
    extensions = extensions,
    labels = labels,
    z_mat = z_mat,
    fd_labels = fd_labels,
    conserve_extensions = FALSE
  )
  p_first <- whep::compute_footprint_paths(
    z_mat = z_mat,
    x_vec = x_vec,
    y_mat = y_mat,
    extensions = extensions,
    labels = labels,
    fd_labels = fd_labels,
    conserve_extensions = FALSE
  )
  p_prod <- whep::compute_fp_product_paths(
    z_mat = z_mat,
    x_vec = x_vec,
    y_mat = y_mat,
    extensions = extensions,
    labels = labels,
    fd_labels = fd_labels,
    conserve_extensions = FALSE
  )
  staged <- whep::add_footprint_product_stage(
    footprints = whep::whep_carry_access(fp, tag),
    y_mat = y_mat,
    labels = labels,
    fd_labels = fd_labels
  )
  staged_empty <- whep::add_footprint_product_stage(
    footprints = whep::whep_carry_access(fp, tag),
    y_mat = y_mat,
    labels = labels,
    fd_labels = fd_labels,
    min_share = 200
  )

  testthat::expect_equal(sum(p_first$value), sum(fp$value), tolerance = 1e-6)
  testthat::expect_equal(sum(p_prod$value), sum(fp$value), tolerance = 1e-12)
  testthat::expect_equal(sum(staged$value), sum(fp$value), tolerance = 1e-12)

  for (tbl in list(p_first, p_prod, staged, staged_empty)) {
    testthat::expect_null(attr(tbl, ".internal.selfref"))
    testthat::expect_true(inherits(tbl, "whep_restricted_tbl"))
  }
})
