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

# ---- Expanded offline invariants and edge cases -----------------------------

.fp_closed_io <- function(years = c(2000L, 2001L)) {
  labs <- tibble::tibble(
    index = c(1L, 2L, 3L, 4L),
    polity_code = c(
      "ESP-1800-2025",
      "ESP-1800-2025",
      "FRA-1919-2025",
      "FRA-1919-2025"
    ),
    item_cbs_code = c(2511L, 2515L, 2511L, 2515L)
  )
  fd_labs <- tibble::tibble(
    polity_code = c("ESP-1800-2025", "FRA-1919-2025"),
    fd_col = c("food", "other_uses")
  )
  z_mat <- matrix(
    c(
      0,
      20,
      10,
      0,
      5,
      0,
      0,
      10,
      10,
      0,
      0,
      15,
      0,
      5,
      5,
      0
    ),
    nrow = 4L,
    byrow = TRUE
  )
  y_mat <- matrix(
    c(
      50,
      20,
      70,
      15,
      25,
      50,
      10,
      80
    ),
    nrow = 4L,
    byrow = TRUE
  )
  x_vec <- rowSums(z_mat) + rowSums(y_mat)

  purrr::map_dfr(seq_along(years), function(k) {
    scale <- 1 + 0.1 * (k - 1)
    tibble::tibble(
      year = years[[k]],
      Z = list(z_mat * scale),
      X = list(x_vec * scale),
      Y = list(y_mat * scale),
      labels = list(labs),
      fd_labels = list(fd_labs)
    )
  })
}

testthat::test_that("build_footprint upholds conservation, non-negativity, linearity, and order-invariance", {
  io <- .fp_closed_io(c(2000L, 2001L))
  ext1 <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~impact_u,
    2000L, "ESP-1800-2025", 2511L,          40,
    2000L, "ESP-1800-2025", 2515L,          10,
    2000L, "FRA-1919-2025", 2511L,          60,
    2001L, "ESP-1800-2025", 2511L,          55,
    2001L, "FRA-1919-2025", 2515L,          25
  )
  ext2 <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~impact_u,
    2000L, "ESP-1800-2025", 2511L,          15,
    2000L, "FRA-1919-2025", 2515L,          35,
    2001L, "FRA-1919-2025", 2511L,          20
  )

  fp1 <- suppressMessages(whep::build_footprint(ext1, io = io))
  testthat::expect_s3_class(fp1, "tbl_df")
  testthat::expect_null(attr(fp1, ".internal.selfref", exact = TRUE))
  testthat::expect_true(all(fp1$value >= 0))
  testthat::expect_setequal(unique(fp1$year), c(2000L, 2001L))

  # Exact per-year conservation against aligned extensions.
  for (k in seq_len(nrow(io))) {
    yr <- io$year[[k]]
    fp_yr <- dplyr::filter(fp1, .data$year == yr)
    al_yr <- whep::align_extension(ext1, io$labels[[k]], yr)
    rep_yr <- whep::check_footprint_conservation(
      fp_yr,
      extensions = al_yr,
      labels = io$labels[[k]],
      x_vec = io$X[[k]]
    )
    testthat::expect_true(all(rep_yr$status == "ok"))
    testthat::expect_equal(
      rep_yr$discrepancy,
      rep(0, nrow(rep_yr)),
      tolerance = 1e-8
    )
    inv <- suppressMessages(whep::assert_footprint_invariants(
      fp_yr,
      extensions = al_yr,
      labels = io$labels[[k]],
      x_vec = io$X[[k]]
    ))
    testthat::expect_identical(inv$n_flagged, 0L)
    testthat::expect_equal(sum(fp_yr$value), sum(al_yr), tolerance = 1e-8)
  }

  # Homogeneity (scaling by 3.5 scales every flow by 3.5).
  fp_scaled <- suppressMessages(whep::build_footprint(
    dplyr::mutate(ext1, impact_u = .data$impact_u * 3.5),
    io = io
  ))
  sort_fp <- function(df) {
    dplyr::arrange(
      df,
      .data$year,
      .data$origin_polity_code,
      .data$origin_item,
      .data$target_polity_code,
      .data$target_item,
      .data$target_fd
    )
  }
  testthat::expect_equal(
    sort_fp(fp_scaled)$value,
    sort_fp(fp1)$value * 3.5,
    tolerance = 1e-8
  )

  # Additivity: fp(ext1 + ext2) == fp(ext1) + fp(ext2).
  fp2 <- suppressMessages(whep::build_footprint(ext2, io = io))
  fp_sum <- suppressMessages(whep::build_footprint(
    dplyr::bind_rows(ext1, ext2),
    io = io
  ))
  key_cols <- c(
    "year",
    "origin_polity_code",
    "origin_item",
    "target_polity_code",
    "target_item",
    "target_fd"
  )
  manual_sum <- dplyr::bind_rows(fp1, fp2) |>
    dplyr::summarise(value = sum(.data$value), .by = dplyr::all_of(key_cols)) |>
    sort_fp()
  testthat::expect_equal(
    sort_fp(fp_sum)$value,
    manual_sum$value,
    tolerance = 1e-8
  )

  # Order-invariance on reversed extension and reversed io rows.
  fp_rev <- suppressMessages(whep::build_footprint(
    ext1[rev(seq_len(nrow(ext1))), ],
    io = io[rev(seq_len(nrow(io))), ]
  ))
  testthat::expect_equal(sort_fp(fp_rev), sort_fp(fp1))
})

testthat::test_that("build_footprint(project_fabio = TRUE) conserves totals across folded polities and carries io label provenance", {
  labs <- whep::whep_carry_access(tibble::tibble(
    index = c(1L, 2L, 3L),
    polity_code = c("SDN-2011-2025", "SSD-2011-2025", "ESP-1800-2025"),
    item_cbs_code = c(10L, 10L, 20L),
    data_access = "restricted"
  ))
  fd_labs <- tibble::tibble(
    polity_code = c("SDN-2011-2025", "SSD-2011-2025", "ESP-1800-2025"),
    fd_col = c("food", "food", "food")
  )
  z_mat <- matrix(
    c(
      0,
      5,
      10,
      5,
      0,
      5,
      10,
      5,
      0
    ),
    nrow = 3L,
    byrow = TRUE
  )
  y_mat <- matrix(
    c(
      40,
      10,
      35,
      10,
      50,
      30,
      20,
      10,
      55
    ),
    nrow = 3L,
    byrow = TRUE
  )
  x_vec <- rowSums(z_mat) + rowSums(y_mat)
  io <- tibble::tibble(
    year = 2015L,
    Z = list(z_mat),
    X = list(x_vec),
    Y = list(y_mat),
    labels = list(labs),
    fd_labels = list(fd_labs)
  )
  ext <- tibble::tibble(
    year = 2015L,
    polity_code = c("SDN-2011-2025", "SSD-2011-2025", "ESP-1800-2025"),
    item_cbs_code = c(10L, 10L, 20L),
    impact_u = c(30, 20, 50)
  )

  fp_nat <- suppressMessages(whep::build_footprint(ext, io = io))
  fp_fab <- suppressMessages(whep::build_footprint(
    ext,
    io = io,
    project_fabio = TRUE
  ))

  testthat::expect_equal(sum(fp_fab$value), sum(fp_nat$value), tolerance = 1e-8)
  testthat::expect_equal(sum(fp_fab$value), 100, tolerance = 1e-8)
  testthat::expect_false("origin_polity_code" %in% names(fp_fab))
  testthat::expect_false("target_polity_code" %in% names(fp_fab))
  testthat::expect_setequal(
    unique(fp_fab$origin_polity_area_code),
    c(206L, 203L)
  )
  testthat::expect_setequal(
    unique(fp_fab$target_polity_area_code),
    c(206L, 203L)
  )
  testthat::expect_null(attr(fp_fab, ".internal.selfref", exact = TRUE))
  # Restricted provenance on io$labels propagates to both native and projected outputs.
  testthat::expect_identical(whep::whep_data_access(fp_nat), "restricted")
  testthat::expect_identical(whep::whep_data_access(fp_fab), "restricted")
  testthat::expect_error(
    whep::whep_assert_publishable(fp_fab),
    class = "whep_restricted_publish"
  )
})

testthat::test_that("build_footprint mocks build_io_model when io = NULL and forwards arguments", {
  cap <- new.env(parent = emptyenv())
  io_2yr <- .fp_closed_io(c(2000L, 2001L))
  testthat::local_mocked_bindings(
    build_io_model = function(years, method) {
      cap$years <- years
      cap$method <- method
      dplyr::filter(io_2yr, .data$year %in% years)
    }
  )

  ext <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~impact_u,
    2001L, "ESP-1800-2025", 2511L,          10,
    2000L, "FRA-1919-2025", 2511L,          20
  )

  # Default years = sort(unique(extension$year)) and method = "mass".
  fp_def <- suppressMessages(whep::build_footprint(ext))
  testthat::expect_identical(cap$years, c(2000L, 2001L))
  testthat::expect_identical(cap$method, "mass")
  testthat::expect_equal(sum(fp_def$value), 30, tolerance = 1e-8)

  # Explicit years, method = "value", and forwarded compute_footprint args.
  fp_val <- suppressMessages(whep::build_footprint(
    ext,
    years = 2001L,
    method = "value",
    a_denominator = "nonzero",
    conserve_extensions = FALSE
  ))
  testthat::expect_identical(cap$years, 2001L)
  testthat::expect_identical(cap$method, "value")
  testthat::expect_identical(unique(fp_val$year), 2001L)
  testthat::expect_identical(unique(fp_val$method_a_denominator), "nonzero")
})

testthat::test_that("build_footprint validates arguments, missing io columns, empty/NaN/negative extensions, and multi-year warnings", {
  io <- .fp_io()
  good <- tibble::tibble(
    year = 2000L,
    polity_code = "ARM-1991-2025",
    item_cbs_code = 10L,
    impact_u = 10
  )

  # Invalid method and invalid project_fabio abort.
  testthat::expect_error(
    whep::build_footprint(good, io = io, method = "price"),
    class = "rlang_error"
  )
  for (bad_pf in list(NA, "yes", 1, c(TRUE, FALSE))) {
    testthat::expect_error(
      whep::build_footprint(good, io = io, project_fabio = bad_pf),
      "project_fabio"
    )
  }

  # Missing every required column on io aborts naming that column.
  for (col in c("year", "Z", "X", "Y", "labels", "fd_labels")) {
    testthat::expect_error(
      whep::build_footprint(good, io = dplyr::select(io, -dplyr::all_of(col))),
      col
    )
  }

  # Missing custom value_col, 0-row extension, and all-NA impact_u abort.
  testthat::expect_error(
    whep::build_footprint(good, io = io, value_col = "co2e"),
    class = "whep_error_schema_violation"
  )
  testthat::expect_error(
    whep::build_footprint(good[0L, ], io = io),
    class = "whep_absent_input"
  )
  testthat::expect_error(
    whep::build_footprint(dplyr::mutate(good, impact_u = NA_real_), io = io),
    class = "whep_absent_input"
  )

  # 8-year IO where 7 years are unreached triggers capped warning list (>6 years).
  io_8yr <- purrr::map_dfr(2000L + seq.int(0L, 7L), function(yr) {
    dplyr::mutate(io, year = yr)
  })
  cap_w <- new.env(parent = emptyenv())
  res_8 <- suppressMessages(withCallingHandlers(
    whep::build_footprint(good, io = io_8yr),
    whep_absent_input = function(w) {
      cap_w$cond <- w
      invokeRestart("muffleWarning")
    }
  ))
  testthat::expect_identical(unique(res_8$year), 2000L)
  testthat::expect_identical(length(cap_w$cond$absent), 7L)
  testthat::expect_setequal(
    cap_w$cond$absent,
    as.character(seq.int(2001L, 2007L))
  )

  # Negative + positive extension keeps output non-negative; NaN is ignored cleanly.
  ext_neg <- tibble::tibble(
    year = 2000L,
    polity_code = "ARM-1991-2025",
    item_cbs_code = c(10L, 20L),
    impact_u = c(-15, 20)
  )
  fp_neg <- suppressMessages(whep::build_footprint(ext_neg, io = io))
  testthat::expect_true(all(fp_neg$value >= 0))
  testthat::expect_false(10L %in% fp_neg$origin_item)

  ext_nan <- tibble::tibble(
    year = 2000L,
    polity_code = "ARM-1991-2025",
    item_cbs_code = c(10L, 20L),
    impact_u = c(NaN, 20)
  )
  fp_nan <- suppressMessages(whep::build_footprint(ext_nan, io = io))
  testthat::expect_equal(fp_nan$value, fp_neg$value)
})

testthat::test_that("align_extension and .project_fp_to_fabio handle data.table, legacy labels, NAs, and abort paths", {
  # align_extension preserves data.table immutability and supports legacy area_code labels.
  ext_dt <- data.table::data.table(
    year = c(2000L, 2000L),
    polity_code = c("ESP-1800-2025", "ESP-1800-2025"),
    item_cbs_code = c(10L, 20L),
    impact_u = c(25, NaN)
  )
  lab_leg <- tibble::tibble(
    index = c(2L, 1L),
    area_code = c(203L, 203L),
    item_cbs_code = c(20L, 10L)
  )
  snap_e <- serialize(ext_dt, NULL)
  testthat::expect_equal(
    whep::align_extension(ext_dt, lab_leg, 2000L),
    c(25, 0)
  )
  testthat::expect_identical(serialize(ext_dt, NULL), snap_e)

  # Labels containing NA keys or NA index do not crash and yield 0 for NA slots.
  lab_na <- tibble::tibble(
    index = c(2L, 1L, NA_integer_),
    polity_code = c("ESP-1800-2025", "ESP-1800-2025", NA_character_),
    item_cbs_code = c(20L, 10L, NA_integer_)
  )
  testthat::expect_equal(
    whep::align_extension(ext_dt, lab_na, 2000L),
    c(25, 0, 0)
  )

  # .project_fp_to_fabio without year column, mixed NA+finite values, unknown polity,
  # legacy metadata column dropping, and extra column preservation.
  fp_noyr <- tibble::tribble(
    ~origin_polity_code, ~origin_area, ~origin_polity_name, ~origin_item,
    ~target_polity_code, ~target_area, ~target_item, ~target_fd, ~extra_col, ~value,
    "SDN-2011-2025",     206L,         "Sudan",             10L,
    "ESP-1800-2025",     203L,         20L,          "food",     "k1",       4,
    "SSD-2011-2025",     206L,         "South Sudan",       10L,
    "ESP-1800-2025",     203L,         20L,          "food",     "k1",       NA_real_,
    "UNKNOWN-POL",       9999L,        "Unknown",           10L,
    "ESP-1800-2025",     203L,         20L,          "food",     "k1",       7
  )
  proj <- whep:::.project_fp_to_fabio(fp_noyr)
  testthat::expect_false("year" %in% names(proj))
  testthat::expect_false("origin_area" %in% names(proj))
  testthat::expect_false("origin_polity_name" %in% names(proj))
  testthat::expect_false("target_area" %in% names(proj))
  testthat::expect_true("extra_col" %in% names(proj))
  testthat::expect_equal(nrow(proj), 2L)
  testthat::expect_equal(sum(proj$value), 11)
  testthat::expect_equal(
    proj$value[which(proj$origin_polity_area_code == 206L)],
    4
  )
  testthat::expect_equal(
    proj$value[which(is.na(proj$origin_polity_area_code))],
    7
  )

  # Invalid inputs to .project_fp_to_fabio abort cleanly.
  testthat::expect_error(whep:::.project_fp_to_fabio("bad"), "data frame")
  testthat::expect_error(
    whep:::.project_fp_to_fabio(dplyr::select(fp_noyr, -"origin_polity_code")),
    class = "whep_missing_polity_key"
  )
  testthat::expect_error(
    whep:::.project_fp_to_fabio(dplyr::select(fp_noyr, -"target_polity_code")),
    class = "whep_missing_polity_key"
  )
  testthat::expect_error(
    whep:::.project_fp_to_fabio(dplyr::select(fp_noyr, -"value")),
    "value"
  )
  testthat::expect_error(
    whep:::.project_fp_to_fabio(dplyr::mutate(fp_noyr, value = "ten")),
    "numeric"
  )
})

testthat::test_that("build_footprint carries restricted provenance from extension and outer io (Bug 13)", {
  io <- .fp_io()
  ext_pub <- tibble::tibble(
    year = 2000L,
    polity_code = "ARM-1991-2025",
    item_cbs_code = c(10L, 20L),
    impact_u = c(50, 30)
  )
  ext_res <- whep::whep_carry_access(
    dplyr::mutate(ext_pub, data_access = "restricted")
  )
  io_res <- whep::whep_carry_access(
    dplyr::mutate(io, data_access = "restricted")
  )

  for (pf in c(FALSE, TRUE)) {
    fp_ext <- suppressMessages(
      whep::build_footprint(ext_res, io = io, project_fabio = pf)
    )
    testthat::expect_identical(whep::whep_data_access(fp_ext), "restricted")
    testthat::expect_error(
      whep::whep_assert_publishable(fp_ext),
      class = "whep_restricted_publish"
    )

    fp_io <- suppressMessages(
      whep::build_footprint(ext_pub, io = io_res, project_fabio = pf)
    )
    testthat::expect_identical(whep::whep_data_access(fp_io), "restricted")
    testthat::expect_error(
      whep::whep_assert_publishable(fp_io),
      class = "whep_restricted_publish"
    )
  }
})

testthat::test_that("build_footprint returns typed empty schema on 0-row io with and without FABIO projection (Bug 14)", {
  io_empty <- .fp_io()[0L, ]
  ext_res <- whep::whep_carry_access(tibble::tibble(
    year = 2000L,
    polity_code = "ARM-1991-2025",
    item_cbs_code = 10L,
    impact_u = 10,
    data_access = "restricted"
  ))

  out_nat <- whep::build_footprint(ext_res, io = io_empty)
  testthat::expect_identical(nrow(out_nat), 0L)
  testthat::expect_named(
    out_nat,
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
      "method_a_denominator",
      "year"
    )
  )
  testthat::expect_identical(whep::whep_data_access(out_nat), "restricted")

  out_fab <- whep::build_footprint(
    ext_res,
    io = io_empty,
    project_fabio = TRUE
  )
  testthat::expect_identical(nrow(out_fab), 0L)
  testthat::expect_named(
    out_fab,
    c(
      "year",
      "origin_polity_area_code",
      "origin_item",
      "target_polity_area_code",
      "target_item",
      "target_fd",
      "value",
      "method_a_denominator"
    )
  )
  testthat::expect_identical(whep::whep_data_access(out_fab), "restricted")
})

testthat::test_that("align_extension aborts cleanly via cli on invalid year (Bug 15)", {
  ext <- tibble::tibble(
    year = 2000L,
    polity_code = "ARM-1991-2025",
    item_cbs_code = 10L,
    impact_u = 5
  )
  labs <- .fp_labels()
  for (bad_yr in list(
    NA_integer_,
    NA_real_,
    NaN,
    Inf,
    -Inf,
    integer(0),
    c(2000L, 2001L),
    "2000"
  )) {
    testthat::expect_error(
      whep::align_extension(ext, labs, bad_yr),
      class = "whep_error_invalid_year"
    )
  }
})

testthat::test_that(".project_fp_to_fabio drops pre-existing polity_area_code columns without duplicates (Bug 16)", {
  fp <- tibble::tibble(
    year = 2000L,
    origin_polity_code = "ESP-1800-2025",
    origin_polity_area_code = 999L,
    origin_item = 10L,
    target_polity_code = "ESP-1800-2025",
    target_polity_area_code = 999L,
    target_item = 20L,
    target_fd = "food",
    value = 10
  )
  out <- whep:::.project_fp_to_fabio(fp)
  testthat::expect_false(any(grepl("\\.1$", names(out))))
  testthat::expect_identical(names(out), unique(names(out)))
  testthat::expect_identical(out$origin_polity_area_code, 203L)
  testthat::expect_identical(out$target_polity_area_code, 203L)

  out0 <- whep:::.project_fp_to_fabio(fp[0L, ])
  testthat::expect_identical(nrow(out0), 0L)
  testthat::expect_identical(names(out0), names(out))
})
