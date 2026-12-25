.fp_labels <- function() {
  tibble::tibble(
    index = 1:2,
    polity_code = c("ARM-1991-2025", "ARM-1991-2025"),
    item_cbs_code = c(10L, 20L)
  )
}

.fp_io <- function() {
  tibble::tibble(
    year = 2000L,
    Z = list(matrix(c(0, 5, 10, 0), nrow = 2)),
    X = list(c(100, 200)),
    Y = list(matrix(c(85, 195), ncol = 1)),
    labels = list(.fp_labels()),
    fd_labels = list(tibble::tibble(
      polity_code = "ARM-1991-2025",
      fd_col = "food"
    ))
  )
}

testthat::test_that("align_extension orders by index and zero-fills missing sectors", {
  extension <- tibble::tibble(
    year = 2000L,
    polity_code = "ARM-1991-2025",
    item_cbs_code = 10L,
    impact_u = 5
  )
  result <- whep::align_extension(extension, .fp_labels(), 2000L)

  testthat::expect_equal(result, c(5, 0))
})

testthat::test_that("align_extension sums duplicate sectors and drops out-of-model rows", {
  extension <- tibble::tribble(
    ~year, ~polity_code, ~item_cbs_code, ~impact_u,
    2000L, "ARM-1991-2025", 10L, 3,
    2000L, "ARM-1991-2025", 10L, 4, # duplicate sector -> summed
    2000L, "AFG-1919-2025", 99L, 100, # outside the model -> dropped
    1999L, "ARM-1991-2025", 20L, 50 # wrong year -> ignored
  )
  result <- whep::align_extension(extension, .fp_labels(), 2000L)

  testthat::expect_equal(result, c(7, 0))
})

testthat::test_that("align_extension honours an alternative value column", {
  extension <- tibble::tibble(
    year = 2000L,
    polity_code = "ARM-1991-2025",
    item_cbs_code = 20L,
    co2e = 42
  )
  result <- whep::align_extension(
    extension,
    .fp_labels(),
    2000L,
    value_col = "co2e"
  )

  testthat::expect_equal(result, c(0, 42))
})

testthat::test_that("align_extension requires an index column on labels", {
  extension <- tibble::tibble(
    year = 2000L,
    polity_code = "ARM-1991-2025",
    item_cbs_code = 10L,
    impact_u = 5
  )
  testthat::expect_error(
    whep::align_extension(
      extension,
      tibble::tibble(polity_code = "ARM-1991-2025", item_cbs_code = 10L),
      2000L
    ),
    "index"
  )
})

testthat::test_that("build_footprint matches a manual compute_footprint call", {
  io <- .fp_io()
  extension <- tibble::tibble(
    year = 2000L,
    polity_code = "ARM-1991-2025",
    item_cbs_code = c(10L, 20L),
    impact_u = c(50, 30)
  )

  result <- whep::build_footprint(extension, io = io)

  manual <- whep::compute_footprint(
    z_mat = io$Z[[1]],
    x_vec = io$X[[1]],
    y_mat = io$Y[[1]],
    extensions = whep::align_extension(extension, io$labels[[1]], 2000L),
    labels = io$labels[[1]],
    fd_labels = io$fd_labels[[1]]
  )

  testthat::expect_true(all(result$year == 2000L))
  testthat::expect_equal(
    dplyr::arrange(result, origin_item, target_item)$value,
    dplyr::arrange(manual, origin_item, target_item)$value
  )
})

testthat::test_that("build_footprint validates its inputs", {
  io <- .fp_io()
  good <- tibble::tibble(
    year = 2000L,
    polity_code = "ARM-1991-2025",
    item_cbs_code = 10L,
    impact_u = 1
  )

  testthat::expect_error(
    whep::build_footprint(dplyr::select(good, -item_cbs_code), io = io),
    "item_cbs_code"
  )
  testthat::expect_error(
    whep::build_footprint(good, io = dplyr::select(io, -fd_labels)),
    "fd_labels"
  )
})

# Issue whep#1034: every sector an extension does not reach is zero-filled, so
# an extension whose upstream label vanished becomes a zero vector, and every
# conservation check the footprint machinery owns is satisfied by it.

testthat::test_that("a zero footprint passes the conservation invariants", {
  io <- .fp_io()
  labels <- io$labels[[1]]
  zero_footprint <- whep::compute_footprint(
    z_mat = io$Z[[1]],
    x_vec = io$X[[1]],
    y_mat = io$Y[[1]],
    extensions = c(0, 0),
    labels = labels,
    fd_labels = io$fd_labels[[1]]
  )

  # This is what the checks report about a footprint of nothing at all.
  testthat::expect_equal(nrow(zero_footprint), 0L)
  status <- whep::check_footprint_conservation(
    zero_footprint,
    extensions = c(0, 0),
    labels = labels,
    x_vec = io$X[[1]]
  )
  testthat::expect_true(all(status$status == "ok"))
  testthat::expect_true(all(status$discrepancy == 0))
  summary <- whep::assert_footprint_invariants(
    zero_footprint,
    extensions = c(0, 0),
    labels = labels,
    x_vec = io$X[[1]]
  )
  testthat::expect_equal(summary$n_flagged, 0L)
  testthat::expect_equal(summary$n_ok, 2L)
})

testthat::test_that("an extension that reaches no sector at all is refused", {
  io <- .fp_io()
  # Keys built on a polity the model does not share -- whep#1016's shape.
  stranded <- tibble::tibble(
    year = 2000L,
    polity_code = "ESP-1800-2025",
    item_cbs_code = c(10L, 20L),
    impact_u = c(50, 30)
  )

  expect_supplied_guard(
    identity = isTRUE(all.equal(
      whep::align_extension(stranded, io$labels[[1]], 2000L),
      c(0, 0)
    )),
    guard = whep::build_footprint(stranded, io = io)
  )
})

testthat::test_that("an extension of literal zeros is refused before the model", {
  io <- .fp_io()
  zeroed <- tibble::tibble(
    year = 2000L,
    polity_code = "ARM-1991-2025",
    item_cbs_code = c(10L, 20L),
    impact_u = c(0, 0)
  )
  condition <- tryCatch(
    whep::build_footprint(zeroed, io = io),
    whep_absent_input = function(e) e
  )
  testthat::expect_identical(condition$absent, "extension magnitude")
})

testthat::test_that("an extension shorter than the model warns and names years", {
  io <- dplyr::bind_rows(.fp_io(), dplyr::mutate(.fp_io(), year = 2001L))
  extension <- tibble::tibble(
    year = 2000L,
    polity_code = "ARM-1991-2025",
    item_cbs_code = c(10L, 20L),
    impact_u = c(50, 30)
  )

  testthat::expect_warning(
    result <- whep::build_footprint(extension, io = io),
    class = "whep_absent_input"
  )
  # The run completes: 2001 contributes nothing, and says so rather than
  # quietly reporting a zero footprint for that year.
  testthat::expect_setequal(unique(result$year), 2000L)
  condition <- tryCatch(
    whep::build_footprint(extension, io = io),
    whep_absent_input = function(w) w
  )
  testthat::expect_identical(condition$absent, "2001")
})

testthat::test_that("an extension that reaches every year is silent", {
  io <- .fp_io()
  extension <- tibble::tibble(
    year = 2000L,
    polity_code = "ARM-1991-2025",
    item_cbs_code = c(10L, 20L),
    impact_u = c(50, 30)
  )
  testthat::expect_no_warning(whep::build_footprint(extension, io = io))
})

# whep#181: a row whose year, polity or item code is NA matches no sector label,
# so align_extension() used to drop it, and its magnitude, with no message.

testthat::test_that("a NA-coded extension row used to vanish from the vector", {
  # The mechanism the guard closes, on the unguarded join: 40 of 45 units
  # carry a NA code and match nothing, so only 5 reach the model.
  extension <- tibble::tribble(
    ~year, ~polity_code, ~item_cbs_code, ~impact_u,
    2000L, "ARM-1991-2025", 10L, 5,
    2000L, NA_character_, 10L, 25,
    2000L, "ARM-1991-2025", NA, 15
  )
  reached <- extension |>
    dplyr::summarise(
      value = sum(impact_u),
      .by = c(polity_code, item_cbs_code)
    ) |>
    dplyr::right_join(.fp_labels(), by = c("polity_code", "item_cbs_code"))
  testthat::expect_equal(sum(reached$value, na.rm = TRUE), 5)
})

testthat::test_that("align_extension refuses NA year, polity or item codes", {
  good <- tibble::tibble(
    year = 2000L,
    polity_code = "ARM-1991-2025",
    item_cbs_code = 10L,
    impact_u = 5
  )
  purrr::walk(c("year", "polity_code", "item_cbs_code"), function(col) {
    bad <- dplyr::bind_rows(good, dplyr::mutate(good, "{col}" := NA))
    testthat::expect_error(
      whep::align_extension(bad, .fp_labels(), 2000L),
      class = "whep_error_schema_violation"
    )
    testthat::expect_error(
      whep::build_footprint(bad, io = .fp_io()),
      class = "whep_error_schema_violation"
    )
  })
})

testthat::test_that("align_extension still accepts a NA magnitude", {
  # A NA value is an absent-input question (whep#1034), not a key defect.
  extension <- tibble::tibble(
    year = 2000L,
    polity_code = "ARM-1991-2025",
    item_cbs_code = c(10L, 10L),
    impact_u = c(5, NA)
  )
  testthat::expect_equal(
    whep::align_extension(extension, .fp_labels(), 2000L),
    c(5, 0)
  )
})

testthat::test_that("align_extension's column checks carry the schema class", {
  extension <- tibble::tibble(
    year = 2000L,
    polity_code = "ARM-1991-2025",
    impact_u = 5
  )
  testthat::expect_error(
    whep::align_extension(extension, .fp_labels(), 2000L),
    class = "whep_error_schema_violation"
  )
  testthat::expect_error(
    whep::align_extension(
      dplyr::mutate(extension, item_cbs_code = 10L),
      dplyr::select(.fp_labels(), -index),
      2000L
    ),
    class = "whep_error_schema_violation"
  )
})

testthat::test_that("align_extension and build_footprint work purely on polity_code", {
  labels <- tibble::tibble(
    index = 1:2,
    polity_code = c("ESP-1800-2025", "ESP-1800-2025"),
    item_cbs_code = c(2511L, 2513L)
  )
  io <- tibble::tibble(
    year = 2015L,
    Z = list(matrix(c(0, 5, 10, 0), nrow = 2)),
    X = list(c(100, 200)),
    Y = list(matrix(c(90, 195), ncol = 1)),
    labels = list(labels),
    fd_labels = list(tibble::tibble(
      polity_code = "ESP-1800-2025",
      fd_col = "food"
    ))
  )
  ext <- tibble::tibble(
    year = 2015L,
    polity_code = c("ESP-1800-2025", "ESP-1800-2025"),
    item_cbs_code = c(2511L, 2513L),
    impact_u = c(50, 30)
  )

  aligned <- whep::align_extension(ext, labels, 2015L)
  testthat::expect_equal(aligned, c(50, 30))

  fp <- whep::build_footprint(ext, io = io)
  testthat::expect_false("origin_area" %in% names(fp))
  testthat::expect_false("target_area" %in% names(fp))
  testthat::expect_true(all(fp$origin_polity_code == "ESP-1800-2025"))
  summary <- whep::assert_footprint_invariants(
    fp,
    extensions = aligned,
    labels = labels,
    x_vec = io$X[[1]]
  )
  testthat::expect_equal(summary$n_flagged, 0L)

  # Legacy area_code extension aligns against polity_code labels via Boundary 1
  ext_legacy <- tibble::tibble(
    year = 2015L,
    area_code = c(203L, 203L),
    item_cbs_code = c(2511L, 2513L),
    impact_u = c(50, 30)
  )
  testthat::expect_equal(
    whep::align_extension(ext_legacy, labels, 2015L),
    aligned
  )

  # NA polity_code is refused
  bad_ext <- dplyr::bind_rows(
    ext,
    tibble::tibble(
      year = 2015L,
      polity_code = NA_character_,
      item_cbs_code = 2511L,
      impact_u = 10
    )
  )
  testthat::expect_error(
    whep::align_extension(bad_ext, labels, 2015L),
    class = "whep_error_schema_violation"
  )
})

testthat::test_that("align_extension handles unsorted, duplicate and empty inputs", {
  labels_unsorted <- tibble::tibble(
    index = c(3L, 1L, 2L),
    polity_code = c("ARM-1991-2025", "ARM-1991-2025", "ARM-1991-2025"),
    item_cbs_code = c(30L, 10L, 20L)
  )
  ext <- tibble::tibble(
    year = 2000L,
    polity_code = c("ARM-1991-2025", "ARM-1991-2025"),
    item_cbs_code = c(10L, 30L),
    impact_u = c(5, 9)
  )
  testthat::expect_equal(
    whep::align_extension(ext, labels_unsorted, 2000L),
    c(5, 0, 9)
  )

  # Duplicate sector labels receive the summed value at each matching index
  dup_lab <- tibble::tibble(
    index = c(1L, 2L),
    polity_code = c("ARM-1991-2025", "ARM-1991-2025"),
    item_cbs_code = c(10L, 10L)
  )
  dup_ext <- tibble::tibble(
    year = c(2000L, 2000L),
    polity_code = c("ARM-1991-2025", "ARM-1991-2025"),
    item_cbs_code = c(10L, 10L),
    impact_u = c(2, 3)
  )
  testthat::expect_equal(
    whep::align_extension(dup_ext, dup_lab, 2000L),
    c(5, 5)
  )

  # Empty extension and empty labels
  testthat::expect_equal(
    whep::align_extension(ext[0L, ], labels_unsorted, 2000L),
    c(0, 0, 0)
  )
  testthat::expect_equal(
    whep::align_extension(ext, labels_unsorted[0L, ], 2000L),
    numeric(0L)
  )
})

testthat::test_that(".project_fp_to_fabio preserves data.table, NAs and access", {
  fp <- tibble::tribble(
    ~year, ~origin_polity_code, ~origin_item, ~target_polity_code, ~target_item, ~target_fd, ~value,
    2015L, "SDN-2011-2025",     10L,          "ESP-1800-2025",     20L,          "food",     4,
    2015L, "SSD-2011-2025",     10L,          "ESP-1800-2025",     20L,          "food",     6,
    2015L, "SDN-2011-2025",     11L,          "ESP-1800-2025",     20L,          "food",     NA_real_,
    2015L, "SSD-2011-2025",     11L,          "ESP-1800-2025",     20L,          "food",     NA_real_
  )
  fp_dt <- data.table::as.data.table(fp)
  snap <- serialize(fp_dt, NULL)
  proj <- whep:::.project_fp_to_fabio(fp_dt)
  testthat::expect_identical(serialize(fp_dt, NULL), snap)
  testthat::expect_null(attr(proj, ".internal.selfref"))
  testthat::expect_equal(nrow(proj), 2L)
  testthat::expect_equal(proj$value[proj$origin_item == 10L], 10)
  testthat::expect_true(is.na(proj$value[proj$origin_item == 11L]))

  # Empty input
  empty_proj <- whep:::.project_fp_to_fabio(fp[0L, ])
  testthat::expect_equal(nrow(empty_proj), 0L)
  testthat::expect_identical(names(empty_proj), names(proj))

  # Restricted provenance propagation
  fp_res <- whep::whep_carry_access(
    dplyr::mutate(fp, data_access = "restricted")
  )
  proj_res <- whep:::.project_fp_to_fabio(fp_res)
  testthat::expect_identical(whep::whep_data_access(proj_res), "restricted")
  testthat::expect_s3_class(proj_res, "whep_restricted_tbl")
})
