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

# ---- expanded offline coverage: chains, cycles, cutoffs, legacy, errors -----

testthat::test_that("multi-hop supply chain conserves totals per origin, target, and fd", {
  # 4-sector chain: S1 -> S2 -> S3 -> S4 across distinct polities and 2 FD cols.
  # A_12 = 0.5, A_23 = 0.4, A_34 = 0.25 -> L_14 = 0.5 * 0.4 * 0.25 = 0.05.
  z_mat <- Matrix::sparseMatrix(
    i = c(1L, 2L, 3L),
    j = c(2L, 3L, 4L),
    x = c(50, 40, 25),
    dims = c(4L, 4L)
  )
  x_vec <- c(100, 100, 100, 100)
  y_mat <- Matrix::sparseMatrix(
    i = c(1L, 3L, 4L, 4L),
    j = c(1L, 1L, 1L, 2L),
    x = c(10, 20, 40, 60),
    dims = c(4L, 2L)
  )
  extensions <- c(200, 0, 0, 0) # intensity of S1 is 2.0
  labels <- tibble::tibble(
    polity_code = c(
      "ARM-1991-2025",
      "ESP-1800-2025",
      "FRA-1919-2025",
      "AFG-1919-2025"
    ),
    item_cbs_code = c(10L, 20L, 30L, 40L)
  )
  fd_labels <- tibble::tibble(
    polity_code = c("USA-1959-2025", "DEU-1990-2025"),
    fd_col = c("food", "other")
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

  # Exact analytical values for S1 (intensity = 2):
  # Direct FD(1, col1)=10 -> 20
  # Via S2->S3: L_13 = 0.2, Y(3, col1)=20 -> 2 * 0.2 * 20 = 8
  # Via S2->S3->S4: L_14 = 0.05, Y(4, col1)=40 -> 4; Y(4, col2)=60 -> 6
  expected_tot <- 20 + 8 + 4 + 6
  testthat::expect_equal(sum(fp$value), expected_tot, tolerance = 1e-6)
  testthat::expect_equal(sum(p_first$value), expected_tot, tolerance = 1e-6)
  testthat::expect_equal(sum(p_prod$value), expected_tot, tolerance = 1e-6)

  # Every intermediate path from S1 uses S2 (ESP-1800-2025, item 20L) first.
  inter <- dplyr::filter(p_first, .data$path_type == "intermediate")
  testthat::expect_true(all(inter$use_polity_code == "ESP-1800-2025"))
  testthat::expect_true(all(inter$use_item == 20L))

  # Final-product paths carry the downstream supplier polity (AFG for item 40).
  p40 <- dplyr::filter(p_prod, .data$product_item == 40L)
  testthat::expect_true(all(p40$product_polity_code == "AFG-1919-2025"))
  testthat::expect_equal(sum(p40$value), 10, tolerance = 1e-6)

  # Per (origin, target, fd) totals reconcile exactly across all three outputs.
  key_cols <- c(
    "origin_polity_code",
    "origin_item",
    "target_polity_code",
    "target_fd"
  )
  fp_by <- fp |>
    dplyr::summarise(v_fp = sum(.data$value), .by = dplyr::all_of(key_cols))
  fu_by <- p_first |>
    dplyr::summarise(v_fu = sum(.data$value), .by = dplyr::all_of(key_cols))
  pr_by <- p_prod |>
    dplyr::summarise(v_pr = sum(.data$value), .by = dplyr::all_of(key_cols))
  joined <- fp_by |>
    dplyr::left_join(fu_by, by = key_cols) |>
    dplyr::left_join(pr_by, by = key_cols)
  testthat::expect_equal(joined$v_fu, joined$v_fp, tolerance = 1e-6)
  testthat::expect_equal(joined$v_pr, joined$v_fp, tolerance = 1e-6)
})

testthat::test_that("self-loop and mutual feedback cycles reconcile analytically", {
  # 1. Self-loop: A_11 = 0.2, x = 100, y = 80, e = 100 -> L_11 = 1.25.
  # Direct FD = 80, intermediate self-loop = A_11 * (L_11 * 80) = 20, total 100.
  z_self <- matrix(20, nrow = 1L, ncol = 1L)
  x_self <- 100
  y_self <- matrix(80, nrow = 1L, ncol = 1L)
  e_self <- 100
  lab_self <- tibble::tibble(
    polity_code = "ARM-1991-2025",
    item_cbs_code = 10L
  )
  fd_self <- tibble::tibble(polity_code = "AFG-1919-2025", fd_col = "food")

  fp_s <- whep::compute_footprint(
    z_mat = z_self,
    x_vec = x_self,
    y_mat = y_self,
    extensions = e_self,
    labels = lab_self,
    fd_labels = fd_self,
    conserve_extensions = FALSE
  )
  fu_s <- whep::compute_footprint_paths(
    z_mat = z_self,
    x_vec = x_self,
    y_mat = y_self,
    extensions = e_self,
    labels = lab_self,
    fd_labels = fd_self,
    conserve_extensions = FALSE
  )
  pr_s <- whep::compute_fp_product_paths(
    z_mat = z_self,
    x_vec = x_self,
    y_mat = y_self,
    extensions = e_self,
    labels = lab_self,
    fd_labels = fd_self,
    conserve_extensions = FALSE
  )

  testthat::expect_equal(sum(fp_s$value), 100, tolerance = 1e-6)
  testthat::expect_equal(sum(fu_s$value), 100, tolerance = 1e-6)
  testthat::expect_equal(sum(pr_s$value), 100, tolerance = 1e-6)
  testthat::expect_equal(
    fu_s$value[fu_s$path_type == "final_demand"],
    80,
    tolerance = 1e-6
  )
  inter_s <- dplyr::filter(fu_s, .data$path_type == "intermediate")
  testthat::expect_equal(inter_s$use_polity_code, "ARM-1991-2025")
  testthat::expect_equal(inter_s$use_item, 10L)
  testthat::expect_equal(inter_s$value, 20, tolerance = 1e-6)

  # 2. Two-sector mutual cycle: A_12 = 0.25, A_21 = 0.20 (spectral radius < 1).
  # Exact (I - A)^{-1} = (1 / 0.95) * [[1, 0.25], [0.20, 1]].
  z_cyc <- matrix(c(0, 25, 20, 0), nrow = 2L, byrow = TRUE)
  x_cyc <- c(100, 100)
  y_cyc <- matrix(c(50, 40), nrow = 2L)
  e_cyc <- c(100, 200)
  lab_cyc <- tibble::tibble(
    polity_code = c("ARM-1991-2025", "ESP-1800-2025"),
    item_cbs_code = c(10L, 20L)
  )
  fd_cyc <- tibble::tibble(polity_code = "FRA-1919-2025", fd_col = "food")

  a_cyc <- z_cyc / rep(x_cyc, each = 2L)
  l_exact <- solve(diag(2L) - a_cyc)
  req_exact <- as.numeric(l_exact %*% y_cyc)
  exp_orig <- req_exact * (e_cyc / x_cyc)

  fp_c <- whep::compute_footprint(
    z_mat = z_cyc,
    x_vec = x_cyc,
    y_mat = y_cyc,
    extensions = e_cyc,
    labels = lab_cyc,
    fd_labels = fd_cyc,
    conserve_extensions = FALSE
  )
  fu_c <- whep::compute_footprint_paths(
    z_mat = z_cyc,
    x_vec = x_cyc,
    y_mat = y_cyc,
    extensions = e_cyc,
    labels = lab_cyc,
    fd_labels = fd_cyc,
    conserve_extensions = FALSE
  )
  pr_c <- whep::compute_fp_product_paths(
    z_mat = z_cyc,
    x_vec = x_cyc,
    y_mat = y_cyc,
    extensions = e_cyc,
    labels = lab_cyc,
    fd_labels = fd_cyc,
    conserve_extensions = FALSE
  )

  for (tbl in list(fp_c, fu_c, pr_c)) {
    by_o <- tbl |>
      dplyr::summarise(v = sum(.data$value), .by = "origin_polity_code")
    testthat::expect_equal(
      by_o$v[match(
        c("ARM-1991-2025", "ESP-1800-2025"),
        by_o$origin_polity_code
      )],
      exp_orig,
      tolerance = 1e-6
    )
  }
})

testthat::test_that("conserve_extensions rescales excess flows and min_value filters pre and post conservation", {
  # Raw flows exceed extensions: x = 100, e = 100 (intensity = 1),
  # y_mat = c(40, 160) across two FD columns -> raw total = 200 > 100.
  # With conserve_extensions = TRUE, values halve to c(20, 80), summing to 100.
  z_mat <- matrix(0, nrow = 1L, ncol = 1L)
  x_vec <- 100
  y_mat <- matrix(c(40, 160), nrow = 1L, ncol = 2L)
  extensions <- 100
  tag <- whep::whep_carry_access(
    tibble::tibble(x = 1, data_access = "restricted")
  )
  labels <- tibble::tibble(
    polity_code = "ARM-1991-2025",
    item_cbs_code = 10L
  ) |>
    whep::whep_carry_access(tag)
  fd_labels <- tibble::tibble(
    polity_code = c("AFG-1919-2025", "ESP-1800-2025"),
    fd_col = c("food", "other")
  )

  fu_raw <- whep::compute_footprint_paths(
    z_mat,
    x_vec,
    y_mat,
    extensions,
    labels,
    fd_labels,
    conserve_extensions = FALSE
  )
  fu_con <- whep::compute_footprint_paths(
    z_mat,
    x_vec,
    y_mat,
    extensions,
    labels,
    fd_labels,
    conserve_extensions = TRUE
  )
  pr_con <- whep::compute_fp_product_paths(
    z_mat,
    x_vec,
    y_mat,
    extensions,
    labels,
    fd_labels,
    conserve_extensions = TRUE
  )

  testthat::expect_equal(sum(fu_raw$value), 200, tolerance = 1e-6)
  testthat::expect_equal(sum(fu_con$value), 100, tolerance = 1e-6)
  testthat::expect_equal(sum(pr_con$value), 100, tolerance = 1e-6)
  testthat::expect_equal(sort(fu_con$value), c(20, 80), tolerance = 1e-6)
  testthat::expect_equal(sort(pr_con$value), c(20, 80), tolerance = 1e-6)

  # min_value = 30 lies strictly between raw (40) and conserved (20): both
  # builders drop the rescaled 20 row via post-conservation filtering.
  fu_cut <- whep::compute_footprint_paths(
    z_mat,
    x_vec,
    y_mat,
    extensions,
    labels,
    fd_labels,
    conserve_extensions = TRUE,
    min_value = 30
  )
  pr_cut <- whep::compute_fp_product_paths(
    z_mat,
    x_vec,
    y_mat,
    extensions,
    labels,
    fd_labels,
    conserve_extensions = TRUE,
    min_value = 30
  )
  testthat::expect_equal(fu_cut$value, 80, tolerance = 1e-6)
  testthat::expect_equal(pr_cut$value, 80, tolerance = 1e-6)

  # High min_value filters every flow and returns a clean 0-row schema carrying
  # restricted provenance.
  fu_hi <- whep::compute_footprint_paths(
    z_mat,
    x_vec,
    y_mat,
    extensions,
    labels,
    fd_labels,
    min_value = 500
  )
  pr_hi <- whep::compute_fp_product_paths(
    z_mat,
    x_vec,
    y_mat,
    extensions,
    labels,
    fd_labels,
    min_value = 500
  )
  testthat::expect_equal(nrow(fu_hi), 0L)
  testthat::expect_equal(nrow(pr_hi), 0L)
  testthat::expect_true(inherits(fu_hi, "whep_restricted_tbl"))
  testthat::expect_true(inherits(pr_hi, "whep_restricted_tbl"))
})

testthat::test_that("empty y_mat, empty origins, batching >64 origins, and helper edge guards work", {
  z_mat <- matrix(c(0, 50, 0, 0), nrow = 2L, byrow = TRUE)
  x_vec <- c(100, 200)
  y_zero <- Matrix::Matrix(0, nrow = 2L, ncol = 1L, sparse = TRUE)
  labels <- tibble::tibble(
    polity_code = c("ARM-1991-2025", "ESP-1800-2025"),
    item_cbs_code = c(10L, 20L)
  )
  fd_labels <- tibble::tibble(polity_code = "AFG-1919-2025", fd_col = "food")

  # All-zero y_mat returns 0-row schema on both builders.
  fu_zy <- whep::compute_footprint_paths(
    z_mat,
    x_vec,
    y_zero,
    c(200, 0),
    labels,
    fd_labels
  )
  pr_zy <- whep::compute_fp_product_paths(
    z_mat,
    x_vec,
    y_zero,
    c(200, 0),
    labels,
    fd_labels
  )
  testthat::expect_equal(nrow(fu_zy), 0L)
  testthat::expect_equal(nrow(pr_zy), 0L)
  testthat::expect_true("product_polity_code" %in% names(pr_zy))

  # Extension-free origin / unmatched origin_item on compute_fp_product_paths.
  pr_no_ext <- whep::compute_fp_product_paths(
    z_mat,
    x_vec,
    matrix(c(10, 20), nrow = 2L),
    c(0, 0),
    labels,
    fd_labels
  )
  testthat::expect_equal(nrow(pr_no_ext), 0L)
  testthat::expect_true(all(
    c("origin_polity_name", "product_polity_name", "target_polity_name") %in%
      names(pr_no_ext)
  ))

  pr_no_item <- whep::compute_fp_product_paths(
    z_mat,
    x_vec,
    matrix(c(10, 20), nrow = 2L),
    c(200, 0),
    labels,
    fd_labels,
    origin_item = 999L
  )
  testthat::expect_equal(nrow(pr_no_item), 0L)

  # 66-origin sparse economy exercises multi-batch (>64) solve in
  # .fp_product_all_origins() and reconciles exactly with compute_footprint().
  n_sec <- 66L
  z_big <- Matrix::sparseMatrix(
    i = seq_len(n_sec - 1L),
    j = seq.int(2L, n_sec),
    x = rep(10, n_sec - 1L),
    dims = c(n_sec, n_sec)
  )
  x_big <- rep(100, n_sec)
  y_big <- Matrix::Matrix(
    rep(10, n_sec),
    nrow = n_sec,
    ncol = 1L,
    sparse = TRUE
  )
  e_big <- rep(50, n_sec)
  lab_big <- tibble::tibble(
    polity_code = rep("ARM-1991-2025", n_sec),
    item_cbs_code = seq_len(n_sec)
  )
  fd_big <- tibble::tibble(polity_code = "AFG-1919-2025", fd_col = "food")

  fp_big <- whep::compute_footprint(
    z_mat = z_big,
    x_vec = x_big,
    y_mat = y_big,
    extensions = e_big,
    labels = lab_big,
    fd_labels = fd_big,
    conserve_extensions = FALSE
  )
  pr_big <- whep::compute_fp_product_paths(
    z_mat = z_big,
    x_vec = x_big,
    y_mat = y_big,
    extensions = e_big,
    labels = lab_big,
    fd_labels = fd_big,
    conserve_extensions = FALSE
  )
  testthat::expect_equal(sum(pr_big$value), sum(fp_big$value), tolerance = 1e-6)

  # Private helper edge guards: zero-intensity origins, negative A entries,
  # zero-column weight slice, and fd_labels = NULL normalisation.
  lu_id <- Matrix::lu(Matrix::Diagonal(2L))
  testthat::expect_equal(
    nrow(whep:::.fp_first_use_all_fd(
      origin_idx = 1L,
      intensity = c(0, 0),
      a_mat = Matrix::Diagonal(2L, 0),
      lu_fact = lu_id,
      y_mat = matrix(c(1, 1), nrow = 2L),
      labels = labels,
      fd_labels = fd_labels,
      items = c(10L, 20L),
      min_value = 0
    )),
    0L
  )
  testthat::expect_equal(
    nrow(whep:::.fp_product_all_origins(
      origin_idx = 1L,
      intensity = c(0, 0),
      lu_fact = lu_id,
      y_mat = matrix(c(1, 1), nrow = 2L),
      labels = labels,
      fd_labels = fd_labels,
      min_value = 0
    )),
    0L
  )
  edges_neg <- whep:::.fp_extract_a_edges(
    Matrix::Matrix(c(-0.1, 0.2, 0, 0), nrow = 2L, byrow = TRUE, sparse = TRUE),
    pos_origins = 1L,
    intensity = c(2, 0)
  )
  testthat::expect_equal(edges_neg$use_idx, 2L)
  testthat::expect_equal(edges_neg$weight, 0.4, tolerance = 1e-12)

  norm_no_fd <- whep:::.fp_paths_normalize_labels(labels, fd_labels = NULL)
  testthat::expect_null(norm_no_fd$fd_labels)
  testthat::expect_null(norm_no_fd$area_map)
})

testthat::test_that("legacy area_code-only labels match native polity_code values and attach role areas", {
  z_mat <- matrix(c(0, 50, 0, 0), nrow = 2L, byrow = TRUE)
  x_vec <- c(100, 200)
  y_mat <- matrix(c(10, 100), nrow = 2L)
  extensions <- c(200, 0)

  lab_pol <- tibble::tibble(
    polity_code = c("ARM-1991-2025", "ARM-1991-2025"),
    item_cbs_code = c(10L, 20L)
  )
  fd_pol <- tibble::tibble(polity_code = "AFG-1919-2025", fd_col = "food")
  lab_leg <- tibble::tibble(area_code = c(1L, 1L), item_cbs_code = c(10L, 20L))
  fd_leg <- tibble::tibble(area_code = 2L, fd_col = "food")

  fu_pol <- whep::compute_footprint_paths(
    z_mat,
    x_vec,
    y_mat,
    extensions,
    lab_pol,
    fd_pol,
    conserve_extensions = FALSE
  )
  fu_leg <- whep::compute_footprint_paths(
    z_mat,
    x_vec,
    y_mat,
    extensions,
    lab_leg,
    fd_leg,
    conserve_extensions = FALSE
  )
  pr_pol <- whep::compute_fp_product_paths(
    z_mat,
    x_vec,
    y_mat,
    extensions,
    lab_pol,
    fd_pol,
    conserve_extensions = FALSE
  )
  pr_leg <- whep::compute_fp_product_paths(
    z_mat,
    x_vec,
    y_mat,
    extensions,
    lab_leg,
    fd_leg,
    conserve_extensions = FALSE
  )

  testthat::expect_equal(fu_leg$value, fu_pol$value)
  testthat::expect_equal(pr_leg$value, pr_pol$value)
  testthat::expect_true(all(
    c("origin_area", "use_area", "target_area") %in% names(fu_leg)
  ))
  testthat::expect_true(all(
    c("origin_area", "product_area", "target_area") %in% names(pr_leg)
  ))
  testthat::expect_equal(unique(fu_leg$origin_area), 1L)
  testthat::expect_equal(unique(fu_leg$target_area), 2L)

  # Mixed legacy labels + native polity_code fd_labels and 0-row legacy output.
  fu_mix <- whep::compute_footprint_paths(
    z_mat,
    x_vec,
    y_mat,
    extensions,
    lab_leg,
    fd_pol,
    conserve_extensions = FALSE
  )
  testthat::expect_equal(fu_mix$value, fu_pol$value)

  fu_leg_empty <- whep::compute_footprint_paths(
    z_mat,
    x_vec,
    y_mat,
    c(0, 0),
    lab_leg,
    fd_leg
  )
  testthat::expect_equal(nrow(fu_leg_empty), 0L)
  testthat::expect_type(fu_leg_empty$origin_area, "integer")
})

testthat::test_that("add_footprint_product_stage handles top-k grouping, partial cutoff, fallbacks, and empty inputs", {
  # 4 suppliers (with duplicate supplier row summed) + max_product_areas = 2.
  fp <- tibble::tibble(
    origin_polity_code = "ARM-1991-2025",
    origin_item = 10L,
    target_polity_code = "USA-1959-2025",
    target_polity_name = "United States",
    target_item = 20L,
    target_fd = "food",
    value = 100
  )
  y_mat <- Matrix::Matrix(c(40, 10, 25, 15, 10), nrow = 5L, sparse = TRUE)
  labels <- tibble::tibble(
    polity_code = c(
      "ARM-1991-2025",
      "ARM-1991-2025",
      "ESP-1800-2025",
      "FRA-1919-2025",
      "AFG-1919-2025"
    ),
    item_cbs_code = rep(20L, 5L)
  )
  fd_labels <- tibble::tibble(polity_code = "USA-1959-2025", fd_col = "food")

  top2 <- whep::add_footprint_product_stage(
    fp,
    y_mat,
    labels,
    fd_labels,
    max_product_areas = 2L,
    other_area_name = "Rest of suppliers"
  )
  # ARM = 50% (40+10), ESP = 25%, Rest (FRA 15 + AFG 10) = 25%.
  testthat::expect_equal(nrow(top2), 3L)
  testthat::expect_equal(sum(top2$value), 100, tolerance = 1e-10)
  testthat::expect_equal(sum(top2$product_share), 1, tolerance = 1e-10)
  testthat::expect_equal(
    top2$value[top2$product_area_name == "Rest of suppliers"],
    25,
    tolerance = 1e-10
  )

  # Partial min_share keeps only rows strictly above threshold (30% of 100 = 30).
  partial_cut <- whep::add_footprint_product_stage(
    fp,
    y_mat,
    labels,
    fd_labels,
    max_product_areas = 4L,
    min_share = 30
  )
  testthat::expect_equal(nrow(partial_cut), 1L)
  testthat::expect_equal(partial_cut$product_polity_code, "ARM-1991-2025")
  testthat::expect_equal(partial_cut$value, 50, tolerance = 1e-10)

  # All-zero y_mat and negative-only y_mat fall back to target_polity_code with
  # share 1; missing target_polity_name and origin_polity_code handled cleanly.
  fp_minimal <- tibble::tibble(
    target_polity_code = "USA-1959-2025",
    target_item = 20L,
    target_fd = "food",
    value = 80
  )
  y_zero <- Matrix::Matrix(0, nrow = 5L, ncol = 1L, sparse = TRUE)
  y_neg <- Matrix::Matrix(rep(-5, 5L), nrow = 5L, ncol = 1L, sparse = TRUE)
  res_zero <- whep::add_footprint_product_stage(
    fp_minimal,
    y_zero,
    labels,
    fd_labels
  )
  res_neg <- whep::add_footprint_product_stage(
    fp_minimal,
    y_neg,
    labels,
    fd_labels
  )
  for (res in list(res_zero, res_neg)) {
    testthat::expect_equal(res$product_polity_code, "USA-1959-2025")
    testthat::expect_equal(res$product_area_name, "USA-1959-2025")
    testthat::expect_equal(res$product_share, 1)
    testthat::expect_equal(res$value, 80)
    testthat::expect_false("origin_polity_name" %in% names(res))
  }

  # 0-row footprints preserves restricted provenance and expected columns.
  r_tag <- whep::whep_carry_access(
    tibble::tibble(x = 1, data_access = "restricted")
  )
  fp_empty <- whep::whep_carry_access(fp[0L, ], r_tag)
  res_empty <- whep::add_footprint_product_stage(
    fp_empty,
    y_mat,
    labels,
    fd_labels
  )
  testthat::expect_equal(nrow(res_empty), 0L)
  testthat::expect_true(inherits(res_empty, "whep_restricted_tbl"))

  # Direct .fd_product_polity_shares() without reporting_polity_name attaches it.
  sh <- whep:::.fd_product_polity_shares(
    y_mat,
    labels,
    fd_labels,
    max_product_areas = 5L,
    other_area_name = "Other"
  )
  testthat::expect_equal(sum(sh$product_share), 1, tolerance = 1e-10)
  testthat::expect_false(anyNA(sh$product_area_name))
})

testthat::test_that("validation guards abort cleanly on invalid path and stage inputs", {
  z_mat <- matrix(0, nrow = 2L, ncol = 2L)
  x_vec <- c(100, 100)
  y_mat <- matrix(c(10, 20), nrow = 2L)
  extensions <- c(100, 100)
  labels <- tibble::tibble(
    polity_code = c("ARM-1991-2025", "AFG-1919-2025"),
    item_cbs_code = c(10L, 20L)
  )
  fd_labels <- tibble::tibble(polity_code = "ARM-1991-2025", fd_col = "food")

  # compute_footprint_paths / compute_fp_product_paths input guards
  testthat::expect_error(
    whep::compute_footprint_paths(
      z_mat,
      x_vec,
      y_mat,
      extensions,
      labels,
      fd_labels,
      a_denominator = "bad"
    ),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::compute_footprint_paths(
      z_mat,
      x_vec,
      y_mat,
      extensions,
      labels,
      fd_labels = list()
    ),
    "one row per Y column"
  )
  testthat::expect_error(
    whep::compute_footprint_paths(
      z_mat,
      x_vec,
      y_mat,
      extensions,
      labels,
      fd_labels = tibble::tibble(polity_code = "ARM-1991-2025")
    ),
    "fd_col"
  )
  testthat::expect_error(
    whep::compute_footprint_paths(
      z_mat,
      x_vec,
      y_mat,
      extensions,
      labels,
      fd_labels = tibble::tibble(fd_col = "food")
    ),
    "polity_code"
  )
  testthat::expect_error(
    whep::compute_footprint_paths(
      z_mat,
      x_vec,
      y_mat,
      extensions,
      labels,
      fd_labels,
      min_value = -1
    ),
    "min_value"
  )
  testthat::expect_error(
    whep::compute_fp_product_paths(
      z_mat,
      x_vec,
      y_mat,
      extensions,
      labels,
      fd_labels,
      min_value = NA_real_
    ),
    "min_value"
  )
  testthat::expect_warning(
    partial_pr <- whep::compute_fp_product_paths(
      z_mat,
      x_vec,
      y_mat,
      extensions,
      labels,
      fd_labels,
      origin_area = c("ARM-1991-2025", NA_character_),
      conserve_extensions = FALSE
    ),
    "no sector"
  )
  testthat::expect_equal(unique(partial_pr$origin_polity_code), "ARM-1991-2025")

  # add_footprint_product_stage input guards
  fp <- tibble::tibble(
    target_polity_code = "ARM-1991-2025",
    target_item = 10L,
    target_fd = "food",
    value = 50
  )
  testthat::expect_error(
    whep::add_footprint_product_stage(list(), y_mat, labels, fd_labels),
    "data frame"
  )
  testthat::expect_error(
    whep::add_footprint_product_stage(
      dplyr::select(fp, -"target_fd"),
      y_mat,
      labels,
      fd_labels
    ),
    "target_fd"
  )
  testthat::expect_error(
    whep::add_footprint_product_stage(
      dplyr::mutate(fp, value = "50"),
      y_mat,
      labels,
      fd_labels
    ),
    "numeric"
  )
  testthat::expect_error(
    whep::add_footprint_product_stage(fp, c(10, 20), labels, fd_labels),
    "matrix"
  )
  testthat::expect_error(
    whep::add_footprint_product_stage(fp, y_mat, labels[1L, ], fd_labels),
    "one row per row"
  )
  testthat::expect_error(
    whep::add_footprint_product_stage(fp, y_mat, labels, fd_labels[0L, ]),
    "one row per column"
  )
  testthat::expect_error(
    whep::add_footprint_product_stage(
      fp,
      y_mat,
      dplyr::select(labels, -"item_cbs_code"),
      fd_labels
    ),
    "item_cbs_code"
  )
  testthat::expect_error(
    whep::add_footprint_product_stage(
      fp,
      y_mat,
      labels,
      dplyr::select(fd_labels, -"fd_col")
    ),
    "fd_col"
  )
  testthat::expect_error(
    whep::add_footprint_product_stage(
      fp,
      y_mat,
      labels,
      fd_labels,
      max_product_areas = 0
    ),
    "max_product_areas"
  )
  testthat::expect_error(
    whep::add_footprint_product_stage(
      fp,
      y_mat,
      labels,
      fd_labels,
      other_area_name = ""
    ),
    "other_area_name"
  )
  testthat::expect_error(
    whep::add_footprint_product_stage(
      fp,
      y_mat,
      labels,
      fd_labels,
      min_share = -5
    ),
    "min_share"
  )
})

testthat::test_that("add_footprint_product_stage keeps grouped Other suppliers unattributed to target", {
  # Domestic target polity is the top supplier (80%); AFG (20%) is grouped into
  # "Other" and must NOT inherit target_polity_code or target_polity_name.
  fp_dom <- tibble::tibble(
    origin_polity_code = "ARM-1991-2025",
    origin_item = 10L,
    target_polity_code = "ARM-1991-2025",
    target_polity_name = "Armenia",
    target_item = 20L,
    target_fd = "food",
    value = 100
  )
  y_dom <- Matrix::Matrix(c(80, 20), nrow = 2L, sparse = TRUE)
  lab_dom <- tibble::tibble(
    polity_code = c("ARM-1991-2025", "AFG-1919-2025"),
    item_cbs_code = c(20L, 20L)
  )
  fd_dom <- tibble::tibble(polity_code = "ARM-1991-2025", fd_col = "food")

  res_dom <- whep::add_footprint_product_stage(
    fp_dom,
    y_dom,
    lab_dom,
    fd_dom,
    max_product_areas = 1L
  )
  other_dom <- dplyr::filter(res_dom, .data$product_area_name == "Other")
  arm_dom <- dplyr::filter(res_dom, .data$product_area_name != "Other")

  testthat::expect_equal(nrow(other_dom), 1L)
  testthat::expect_true(is.na(other_dom$product_polity_code))
  testthat::expect_true(is.na(other_dom$product_polity_name))
  testthat::expect_true(is.na(other_dom$product_polity_has_geometry))
  testthat::expect_equal(other_dom$value, 20, tolerance = 1e-10)
  testthat::expect_equal(other_dom$product_share, 0.2, tolerance = 1e-10)

  testthat::expect_equal(arm_dom$product_polity_code, "ARM-1991-2025")
  testthat::expect_equal(arm_dom$product_polity_name, "Armenia")
  testthat::expect_equal(arm_dom$value, 80, tolerance = 1e-10)
  testthat::expect_equal(sum(res_dom$value), 100, tolerance = 1e-10)

  # Mixed batch: one matched row with grouped "Rest of suppliers" alongside one
  # unmatched row (no FD share for item 99L) that must still fall back to
  # target_polity_code with product_share = 1.
  fp_mix <- tibble::tibble(
    origin_polity_code = c("ARM-1991-2025", "ARM-1991-2025"),
    origin_item = c(10L, 10L),
    target_polity_code = c("USA-1959-2025", "USA-1959-2025"),
    target_polity_name = c("United States", "United States"),
    target_item = c(20L, 99L),
    target_fd = c("food", "food"),
    value = c(100, 40)
  )
  y_mix <- Matrix::Matrix(c(50, 25, 15, 10), nrow = 4L, sparse = TRUE)
  lab_mix <- tibble::tibble(
    polity_code = c(
      "ARM-1991-2025",
      "ESP-1800-2025",
      "FRA-1919-2025",
      "AFG-1919-2025"
    ),
    item_cbs_code = rep(20L, 4L)
  )
  fd_mix <- tibble::tibble(polity_code = "USA-1959-2025", fd_col = "food")

  res_mix <- whep::add_footprint_product_stage(
    fp_mix,
    y_mix,
    lab_mix,
    fd_mix,
    max_product_areas = 2L,
    other_area_name = "Rest of suppliers"
  )
  rest_row <- dplyr::filter(
    res_mix,
    .data$product_area_name == "Rest of suppliers"
  )
  fb_row <- dplyr::filter(res_mix, .data$product_item == 99L)

  testthat::expect_equal(nrow(rest_row), 1L)
  testthat::expect_true(is.na(rest_row$product_polity_code))
  testthat::expect_true(is.na(rest_row$product_polity_name))
  testthat::expect_true(is.na(rest_row$product_polity_has_geometry))
  testthat::expect_equal(rest_row$value, 25, tolerance = 1e-10)

  testthat::expect_equal(nrow(fb_row), 1L)
  testthat::expect_equal(fb_row$product_polity_code, "USA-1959-2025")
  testthat::expect_equal(fb_row$product_area_name, "United States")
  testthat::expect_equal(fb_row$product_share, 1)
  testthat::expect_equal(fb_row$value, 40)
  testthat::expect_equal(sum(res_mix$value), 140, tolerance = 1e-10)
})
