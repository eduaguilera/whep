.fp_labels <- function() {
  tibble::tibble(
    index = 1:2,
    area_code = c(1L, 1L),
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
    fd_labels = list(tibble::tibble(area_code = 1L, fd_col = "food"))
  )
}

testthat::test_that("align_extension orders by index and zero-fills missing sectors", {
  extension <- tibble::tibble(
    year = 2000L,
    area_code = 1L,
    item_cbs_code = 10L,
    impact_u = 5
  )
  result <- whep::align_extension(extension, .fp_labels(), 2000L)

  testthat::expect_equal(result, c(5, 0))
})

testthat::test_that("align_extension sums duplicate sectors and drops out-of-model rows", {
  extension <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~impact_u,
    2000L, 1L, 10L, 3,
    2000L, 1L, 10L, 4, # duplicate sector -> summed
    2000L, 9L, 99L, 100, # outside the model -> dropped
    1999L, 1L, 20L, 50 # wrong year -> ignored
  )
  result <- whep::align_extension(extension, .fp_labels(), 2000L)

  testthat::expect_equal(result, c(7, 0))
})

testthat::test_that("align_extension honours an alternative value column", {
  extension <- tibble::tibble(
    year = 2000L,
    area_code = 1L,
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
    area_code = 1L,
    item_cbs_code = 10L,
    impact_u = 5
  )
  testthat::expect_error(
    whep::align_extension(
      extension,
      tibble::tibble(area_code = 1L, item_cbs_code = 10L),
      2000L
    ),
    "index"
  )
})

testthat::test_that("build_footprint matches a manual compute_footprint call", {
  io <- .fp_io()
  extension <- tibble::tibble(
    year = 2000L,
    area_code = 1L,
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
    area_code = 1L,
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
  # Keys built on a vocabulary the model does not share -- whep#1016's shape.
  stranded <- tibble::tibble(
    year = 2000L,
    area_code = 999L,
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
    area_code = 1L,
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
    area_code = 1L,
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
    area_code = 1L,
    item_cbs_code = c(10L, 20L),
    impact_u = c(50, 30)
  )
  testthat::expect_no_warning(whep::build_footprint(extension, io = io))
})

# whep#181: a row whose year, area or item code is NA matches no sector label,
# so align_extension() used to drop it, and its magnitude, with no message.

testthat::test_that("a NA-coded extension row used to vanish from the vector", {
  # The mechanism the guard closes, on the unguarded join: 40 of 45 units
  # carry a NA code and match nothing, so only 5 reach the model.
  extension <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~impact_u,
    2000L, 1L,         10L,            5,
    2000L, NA,         10L,            25,
    2000L, 1L,         NA,             15
  )
  reached <- extension |>
    dplyr::summarise(
      value = sum(impact_u),
      .by = c(area_code, item_cbs_code)
    ) |>
    dplyr::right_join(.fp_labels(), by = c("area_code", "item_cbs_code"))
  testthat::expect_equal(sum(reached$value, na.rm = TRUE), 5)
})

testthat::test_that("align_extension refuses NA year, area or item codes", {
  good <- tibble::tibble(
    year = 2000L,
    area_code = 1L,
    item_cbs_code = 10L,
    impact_u = 5
  )
  purrr::walk(c("year", "area_code", "item_cbs_code"), function(col) {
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
    area_code = 1L,
    item_cbs_code = c(10L, 10L),
    impact_u = c(5, NA)
  )
  testthat::expect_equal(
    whep::align_extension(extension, .fp_labels(), 2000L),
    c(5, 0)
  )
})

testthat::test_that("align_extension's column checks carry the schema class", {
  extension <- tibble::tibble(year = 2000L, area_code = 1L, impact_u = 5)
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
