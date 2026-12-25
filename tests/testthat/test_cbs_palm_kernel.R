# Offline tests for R/cbs_palm_kernel.R native polity_code execution
# (Polities Policy 11, whep#1674).

.pk_polity_fixture <- function(polity = "ESP-1800-2025") {
  old <- tibble::tribble(
    ~year, ~item_cbs_code, ~item_cbs,        ~element,     ~value,
    2012L, 2562L,          "Palm kernels",   "processing", 80,
    2012L, 2562L,          "Palm kernels",   "food",       8,
    2012L, 2562L,          "Palm kernels",   "other_uses", 16,
    2012L, 2576L,          "Palmkernel Oil", "production", 40,
    2013L, 2562L,          "Palm kernels",   "processing", 100,
    2013L, 2562L,          "Palm kernels",   "food",       10,
    2013L, 2562L,          "Palm kernels",   "other_uses", 20,
    2013L, 2576L,          "Palmkernel Oil", "production", 50
  ) |>
    dplyr::mutate(polity_code = polity, unit = "tonnes")

  new <- tibble::tribble(
    ~year, ~item_cbs_code, ~item_cbs,        ~element,     ~value,
    2014L, 2576L,          "Palmkernel Oil", "production", 75,
    2015L, 2576L,          "Palmkernel Oil", "production", 100
  ) |>
    dplyr::mutate(polity_code = polity, unit = "tonnes")

  list(fbs_old = old, fbs_new = new)
}

test_that(".fix_palm_kernels runs natively on polity_code", {
  pol <- .pk_polity_fixture()
  res_pol <- whep:::.fix_palm_kernels(pol) |>
    dplyr::arrange(.data$year, .data$element)

  expect_false("area_code" %in% names(res_pol))
  expect_false("area" %in% names(res_pol))
  expect_true("polity_code" %in% names(res_pol))
  expect_true(all(res_pol$polity_code == "ESP-1800-2025"))

  # Conservation: domestic supply equals sum of destinies
  check <- res_pol |>
    dplyr::summarise(
      ds = sum(.data$value[.data$element == "domestic_supply"]),
      uses = sum(.data$value[.data$element != "domestic_supply"]),
      .by = c("year", "polity_code")
    )
  expect_equal(check$ds, check$uses, tolerance = 1e-12)
  expect_equal(
    res_pol$value[res_pol$year == 2015L & res_pol$element == "processing"],
    200
  )
})

test_that(".fix_palm_kernels keeps distinct polities separate and aborts when unkeyed", {
  p1 <- .pk_polity_fixture("ESP-1800-2025")
  p2 <- .pk_polity_fixture("FRA-1962-2025")
  p2$fbs_old <- dplyr::mutate(p2$fbs_old, value = .data$value * 2)
  p2$fbs_new <- dplyr::mutate(p2$fbs_new, value = .data$value * 2)
  combined <- list(
    fbs_old = dplyr::bind_rows(p1$fbs_old, p2$fbs_old),
    fbs_new = dplyr::bind_rows(p1$fbs_new, p2$fbs_new)
  )

  res <- whep:::.fix_palm_kernels(combined) |>
    dplyr::filter(.data$year == 2015L, .data$element == "processing") |>
    dplyr::arrange(.data$polity_code)
  expect_equal(res$polity_code, c("ESP-1800-2025", "FRA-1962-2025"))
  expect_equal(res$value, c(200, 400))

  unkeyed <- list(
    fbs_old = dplyr::select(p1$fbs_old, -"polity_code"),
    fbs_new = dplyr::select(p1$fbs_new, -"polity_code")
  )
  expect_error(whep:::.fix_palm_kernels(unkeyed))
})

testthat::test_that(".cbs_palm_item_codes and .cbs_palm_item_names return exact lookup keys", {
  testthat::expect_identical(whep:::.cbs_palm_item_codes(), c(2562L, 2576L))
  testthat::expect_identical(
    whep:::.cbs_palm_item_names(),
    c("Palm kernels", "Palmkernel Oil")
  )
})

testthat::test_that(".cbs_palm_support short-circuits <=2013 and reuses covered extracts offline", {
  fx <- .pk_polity_fixture()
  noise <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~item_cbs, ~element,     ~value, ~unit,
    2013L, "ESP-1800-2025", 2511L,          "Wheat",   "production", 9999,   "tonnes"
  )
  old_dt <- data.table::as.data.table(dplyr::bind_rows(fx$fbs_old, noise))
  attr(old_dt, "cbs_extract_query") <- list(
    pin_alias = "faostat-fbs-old",
    all_years = FALSE,
    years = 1961L:2013L,
    elements = NULL
  )
  new_dt <- data.table::as.data.table(dplyr::bind_rows(
    fx$fbs_new,
    tibble::tribble(
      ~year, ~polity_code,    ~item_cbs_code, ~item_cbs,        ~element,     ~value, ~unit,
      2013L, "ESP-1800-2025", 2576L,          "Palmkernel Oil", "production", 50,     "tonnes",
      2014L, "ESP-1800-2025", 2511L,          "Wheat",          "production", 8888,   "tonnes"
    )
  ))
  attr(new_dt, "cbs_extract_query") <- list(
    pin_alias = "faostat-fbs-new",
    all_years = FALSE,
    years = 2014L:2016L,
    elements = NULL
  )

  old_orig <- data.table::copy(old_dt)
  new_orig <- data.table::copy(new_dt)
  calls <- new.env(parent = emptyenv())
  calls$n <- 0L

  testthat::local_mocked_bindings(
    .extract_cb = function(pin_alias, years = NULL, item_codes = NULL) {
      calls$n <- calls$n + 1L
      tibble::tibble()
    },
    .package = "whep"
  )

  # Pre-2014 horizons need no palm support and make zero extractor calls.
  testthat::expect_null(whep:::.cbs_palm_support(
    list(fbs_old = old_dt, fbs_new = new_dt),
    years = 1950L:2013L
  ))
  testthat::expect_null(whep:::.cbs_palm_support(
    list(fbs_old = old_dt, fbs_new = new_dt),
    years = 2013L
  ))
  testthat::expect_identical(calls$n, 0L)

  # Covered queries reuse caller tables without invoking .extract_cb().
  sup <- whep:::.cbs_palm_support(
    list(fbs_old = old_dt, fbs_new = new_dt),
    years = 2014L:2015L
  )
  testthat::expect_identical(calls$n, 0L)
  testthat::expect_s3_class(sup$fbs_old, "tbl_df")
  testthat::expect_s3_class(sup$fbs_new, "tbl_df")
  testthat::expect_true(all(sup$fbs_old$item_cbs_code %in% c(2562L, 2576L)))
  testthat::expect_true(all(sup$fbs_new$item_cbs_code %in% c(2562L, 2576L)))
  testthat::expect_true(all(sup$fbs_new$year %in% 2014L:2015L))
  testthat::expect_identical(
    attr(sup$fbs_old, "cbs_extract_query")$pin_alias,
    "faostat-fbs-old"
  )
  testthat::expect_identical(
    attr(sup$fbs_new, "cbs_extract_query")$pin_alias,
    "faostat-fbs-new"
  )
  # Caller data.tables remain untouched.
  testthat::expect_identical(old_dt, old_orig)
  testthat::expect_identical(new_dt, new_orig)

  # .cbs_palm_coverage records query metadata and row counts accurately.
  inputs_none <- list(fbs_old = old_dt, fbs_new = new_dt)
  testthat::expect_null(
    attr(whep:::.cbs_palm_coverage(inputs_none), "palm_kernel_support")
  )
  inputs_sup <- list(fbs_old = old_dt, fbs_new = new_dt, palm_support = sup)
  cov_out <- whep:::.cbs_palm_coverage(inputs_sup)
  cov_attr <- attr(cov_out, "palm_kernel_support")
  testthat::expect_identical(
    cov_attr$rows_used,
    c(fbs_old = nrow(sup$fbs_old), fbs_new = nrow(sup$fbs_new))
  )
  testthat::expect_identical(
    cov_attr$sources$fbs_old$rows_read,
    nrow(sup$fbs_old)
  )
  testthat::expect_identical(
    cov_attr$sources$fbs_new$rows_read,
    nrow(sup$fbs_new)
  )
})

testthat::test_that(".cbs_palm_source calls mocked .extract_cb when uncovered and filters by name fallback", {
  fx <- .pk_polity_fixture()
  seen <- new.env(parent = emptyenv())
  seen$log <- list()

  testthat::local_mocked_bindings(
    .extract_cb = function(pin_alias, years = NULL, item_codes = NULL) {
      seen$log[[length(seen$log) + 1L]] <- list(
        pin_alias = pin_alias,
        years = years,
        item_codes = item_codes
      )
      out <- if (identical(pin_alias, "faostat-fbs-old")) {
        fx$fbs_old
      } else {
        fx$fbs_new
      }
      attr(out, "cbs_extract_query") <- list(
        pin_alias = pin_alias,
        all_years = is.null(years),
        years = years,
        elements = NULL
      )
      out
    },
    .package = "whep"
  )

  # Partial old span (missing 2013) forces re-extraction with years = NULL.
  partial_old <- fx$fbs_old
  attr(partial_old, "cbs_extract_query") <- list(
    pin_alias = "faostat-fbs-old",
    all_years = FALSE,
    years = 1961L:2012L,
    elements = NULL
  )
  # Element-filtered new extract forces re-extraction for 2014:2015.
  elem_new <- fx$fbs_new
  attr(elem_new, "cbs_extract_query") <- list(
    pin_alias = "faostat-fbs-new",
    all_years = TRUE,
    years = NULL,
    elements = "production"
  )

  sup <- whep:::.cbs_palm_support(
    list(fbs_old = partial_old, fbs_new = elem_new),
    years = 2014L:2015L
  )
  testthat::expect_equal(length(seen$log), 2L)
  testthat::expect_identical(seen$log[[1L]]$pin_alias, "faostat-fbs-old")
  testthat::expect_null(seen$log[[1L]]$years)
  testthat::expect_identical(seen$log[[1L]]$item_codes, c(2562L, 2576L))
  testthat::expect_identical(seen$log[[2L]]$pin_alias, "faostat-fbs-new")
  testthat::expect_identical(seen$log[[2L]]$years, 2014L:2015L)
  testthat::expect_identical(seen$log[[2L]]$item_codes, c(2562L, 2576L))
  testthat::expect_equal(nrow(sup$fbs_old), nrow(fx$fbs_old))
  testthat::expect_equal(nrow(sup$fbs_new), nrow(fx$fbs_new))

  # Name-column fallback when item_cbs_code is absent + 0-row preservation.
  no_code <- dplyr::bind_rows(
    dplyr::select(fx$fbs_old, -"item_cbs_code"),
    tibble::tibble(
      year = 2013L,
      polity_code = "ESP-1800-2025",
      item_cbs = "Wheat",
      element = "production",
      value = 500,
      unit = "tonnes"
    )
  )
  q_all <- list(
    pin_alias = "faostat-fbs-old",
    all_years = TRUE,
    years = NULL,
    elements = NULL
  )
  attr(no_code, "cbs_extract_query") <- q_all
  sub_nm <- whep:::.cbs_palm_source(no_code, "faostat-fbs-old", NULL)
  testthat::expect_true(all(
    sub_nm$item_cbs %in% c("Palm kernels", "Palmkernel Oil")
  ))
  testthat::expect_equal(nrow(sub_nm), nrow(fx$fbs_old))

  empty_src <- no_code[0L, ]
  attr(empty_src, "cbs_extract_query") <- q_all
  sub_empty <- whep:::.cbs_palm_source(empty_src, "faostat-fbs-old", NULL)
  testthat::expect_equal(nrow(sub_empty), 0L)
  testthat::expect_identical(attr(sub_empty, "cbs_extract_query"), q_all)
})

testthat::test_that(".fix_palm_kernels satisfies extraction ratios, scale equivariance, and idempotency", {
  fx <- .pk_polity_fixture("IDN-1949-2025")
  res <- whep:::.fix_palm_kernels(fx)

  # Exact ratio conservation against 2013 anchor:
  # oil 50 -> 75 (1.5x) in 2014 and 100 (2.0x) in 2015.
  val_of <- function(df, yr, el) {
    df$value[df$year == yr & df$element == el]
  }
  testthat::expect_equal(
    val_of(res, 2014L, "processing"),
    150,
    tolerance = 1e-12
  )
  testthat::expect_equal(val_of(res, 2014L, "food"), 15, tolerance = 1e-12)
  testthat::expect_equal(
    val_of(res, 2014L, "other_uses"),
    30,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    val_of(res, 2014L, "domestic_supply"),
    195,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    val_of(res, 2015L, "processing"),
    200,
    tolerance = 1e-12
  )
  testthat::expect_equal(val_of(res, 2015L, "food"), 20, tolerance = 1e-12)
  testthat::expect_equal(
    val_of(res, 2015L, "other_uses"),
    40,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    val_of(res, 2015L, "domestic_supply"),
    260,
    tolerance = 1e-12
  )

  # Scale equivariance: multiplying all inputs by k scales all outputs by k.
  k_scale <- 3.5
  fx_scaled <- list(
    fbs_old = dplyr::mutate(fx$fbs_old, value = .data$value * k_scale),
    fbs_new = dplyr::mutate(fx$fbs_new, value = .data$value * k_scale)
  )
  res_scaled <- whep:::.fix_palm_kernels(fx_scaled) |>
    dplyr::arrange(.data$year, .data$element)
  res_sorted <- dplyr::arrange(res, .data$year, .data$element)
  testthat::expect_equal(
    res_scaled$value,
    res_sorted$value * k_scale,
    tolerance = 1e-12
  )

  # Permutation invariance and determinism across shuffled rows & data.table.
  fx_shuf <- list(
    fbs_old = data.table::as.data.table(fx$fbs_old[
      rev(seq_len(nrow(fx$fbs_old))),
    ]),
    fbs_new = data.table::as.data.table(fx$fbs_new[
      rev(seq_len(nrow(fx$fbs_new))),
    ])
  )
  res_shuf <- whep:::.fix_palm_kernels(fx_shuf) |>
    dplyr::arrange(.data$year, .data$element)
  testthat::expect_identical(res_shuf, res_sorted)

  # palm_support takes precedence over top-level fbs_old / fbs_new.
  with_sup <- list(
    fbs_old = fx$fbs_old[0L, ],
    fbs_new = fx$fbs_new[0L, ],
    palm_support = fx
  )
  res_sup <- whep:::.fix_palm_kernels(with_sup) |>
    dplyr::arrange(.data$year, .data$element)
  testthat::expect_identical(res_sup, res_sorted)
})

testthat::test_that(".fix_palm_kernels handles empty, partial-destiny, zero-oil, boundary, key, and restricted edges", {
  fx <- .pk_polity_fixture()

  # 0-row inputs return 0-row tibble with expected 7-column schema.
  res0 <- whep:::.fix_palm_kernels(list(
    fbs_old = fx$fbs_old[0L, ],
    fbs_new = fx$fbs_new[0L, ]
  ))
  testthat::expect_s3_class(res0, "tbl_df")
  testthat::expect_equal(nrow(res0), 0L)
  testthat::expect_identical(
    names(res0),
    c(
      "year",
      "polity_code",
      "item_cbs",
      "item_cbs_code",
      "unit",
      "element",
      "value"
    )
  )

  # Missing anchor or proxy components cleanly return 0 rows.
  testthat::expect_equal(
    nrow(whep:::.fix_palm_kernels(list(
      fbs_old = fx$fbs_old[fx$fbs_old$item_cbs == "Palmkernel Oil", ],
      fbs_new = fx$fbs_new
    ))),
    0L
  )
  testthat::expect_equal(
    nrow(whep:::.fix_palm_kernels(list(
      fbs_old = fx$fbs_old[fx$fbs_old$item_cbs == "Palm kernels", ],
      fbs_new = fx$fbs_new[0L, ]
    ))),
    0L
  )
  zero_proc <- dplyr::mutate(
    fx$fbs_old,
    value = dplyr::if_else(.data$element == "processing", 0, .data$value)
  )
  testthat::expect_equal(
    nrow(whep:::.fix_palm_kernels(list(
      fbs_old = zero_proc,
      fbs_new = fx$fbs_new
    ))),
    0L
  )

  # Partial destinies: processing only (neither food nor other_uses in old).
  proc_only <- fx$fbs_old[
    !(fx$fbs_old$element %in% c("food", "other_uses")),
  ]
  res_po <- whep:::.fix_palm_kernels(list(
    fbs_old = proc_only,
    fbs_new = fx$fbs_new
  ))
  testthat::expect_setequal(
    unique(res_po$element),
    c("processing", "domestic_supply")
  )
  testthat::expect_equal(
    res_po$value[res_po$year == 2014L & res_po$element == "domestic_supply"],
    res_po$value[res_po$year == 2014L & res_po$element == "processing"],
    tolerance = 1e-12
  )

  # Zero Palmkernel Oil in 2014 emits balanced 0s for 2014.
  zero_oil14 <- dplyr::mutate(
    fx$fbs_new,
    value = dplyr::if_else(.data$year == 2014L, 0, .data$value)
  )
  res_z14 <- whep:::.fix_palm_kernels(list(
    fbs_old = fx$fbs_old,
    fbs_new = zero_oil14
  ))
  r14 <- res_z14[res_z14$year == 2014L, ]
  testthat::expect_true(all(r14$value == 0))
  testthat::expect_setequal(
    r14$element,
    c("processing", "food", "other_uses", "domestic_supply")
  )

  # Boundary: fbs_new <= 2013 rows are ignored; output contains only > 2013.
  new_with_13 <- dplyr::bind_rows(
    tibble::tibble(
      year = 2013L,
      polity_code = "ESP-1800-2025",
      item_cbs_code = 2576L,
      item_cbs = "Palmkernel Oil",
      element = "production",
      value = 999,
      unit = "tonnes"
    ),
    fx$fbs_new[fx$fbs_new$year == 2014L, ]
  )
  res_b <- whep:::.fix_palm_kernels(list(
    fbs_old = fx$fbs_old,
    fbs_new = new_with_13
  ))
  testthat::expect_identical(unique(res_b$year), 2014L)
  testthat::expect_equal(
    res_b$value[res_b$element == "processing"],
    150,
    tolerance = 1e-12
  )

  # reporting_polity_code and area_code territorial key resolution.
  fx_rep <- list(
    fbs_old = dplyr::rename(fx$fbs_old, reporting_polity_code = "polity_code"),
    fbs_new = dplyr::rename(fx$fbs_new, reporting_polity_code = "polity_code")
  )
  res_rep <- whep:::.fix_palm_kernels(fx_rep)
  testthat::expect_true(all(res_rep$polity_code == "ESP-1800-2025"))

  fx_area <- list(
    fbs_old = fx$fbs_old |>
      dplyr::select(-"polity_code") |>
      dplyr::mutate(area_code = 203L),
    fbs_new = fx$fbs_new |>
      dplyr::select(-"polity_code") |>
      dplyr::mutate(area_code = 203L)
  )
  res_area <- whep:::.fix_palm_kernels(fx_area)
  testthat::expect_true(all(res_area$polity_code == "ESP-1800-2025"))

  # Restricted provenance on fbs_old propagates through .fix_palm_kernels().
  old_r <- fx$fbs_old
  old_r$data_access <- "restricted"
  old_r <- whep::whep_carry_access(old_r)
  old_r$data_access <- NULL
  res_r <- whep:::.fix_palm_kernels(list(fbs_old = old_r, fbs_new = fx$fbs_new))
  testthat::expect_identical(whep::whep_data_access(res_r), "restricted")

  # Direct .add_palm_kernel_ds() check with NA value and 0-row input.
  ds_in <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs,      ~item_cbs_code, ~unit,    ~element,     ~value,
    2014L, "ESP-1800-2025", "Palm kernels", 2562,           "tonnes", "processing", 100,
    2014L, "ESP-1800-2025", "Palm kernels", 2562,           "tonnes", "food",       NA_real_,
    2014L, "ESP-1800-2025", "Palm kernels", 2562,           "tonnes", "other_uses", 25
  )
  ds_out <- whep:::.add_palm_kernel_ds(ds_in)
  testthat::expect_equal(
    ds_out$value[ds_out$element == "domestic_supply"],
    125,
    tolerance = 1e-12
  )
  testthat::expect_equal(nrow(whep:::.add_palm_kernel_ds(ds_in[0L, ])), 0L)
})

testthat::test_that("cbs_palm_kernel regression guards: selfref, provenance, non-tonnes unit, missing code, >2013 old, duplicates, and empty/NA years", {
  fx <- .pk_polity_fixture("IDN-1949-2025")
  ref <- whep:::.fix_palm_kernels(fx) |>
    dplyr::arrange(.data$year, .data$element)

  mk_r <- function(df) {
    d <- df
    d$data_access <- "restricted"
    d <- whep::whep_carry_access(d)
    d$data_access <- NULL
    d
  }

  # Bug 16: .cbs_palm_source() strips .internal.selfref, suppresses non-numeric code warnings, carries access.
  q_old <- list(
    pin_alias = "faostat-fbs-old",
    all_years = TRUE,
    years = NULL,
    elements = NULL
  )
  src_chr <- dplyr::bind_rows(
    dplyr::mutate(
      fx$fbs_old,
      item_cbs_code = as.character(.data$item_cbs_code)
    ),
    tibble::tibble(
      year = 2013L,
      polity_code = "IDN-1949-2025",
      item_cbs_code = "non_numeric",
      item_cbs = "Misc",
      element = "production",
      value = 999,
      unit = "tonnes"
    )
  )
  src_chr_r <- mk_r(src_chr)
  attr(src_chr_r, "cbs_extract_query") <- q_old
  src_out <- testthat::expect_no_warning(
    whep:::.cbs_palm_source(src_chr_r, "faostat-fbs-old", NULL)
  )
  testthat::expect_s3_class(src_out, "tbl_df")
  testthat::expect_null(attr(src_out, ".internal.selfref"))
  testthat::expect_equal(nrow(src_out), nrow(fx$fbs_old))
  testthat::expect_identical(whep::whep_data_access(src_out), "restricted")
  testthat::expect_s3_class(src_out, "whep_restricted_tbl")

  # Bug 17: .fix_palm_kernels() carries restricted provenance when fbs_new is restricted.
  res_new_r <- whep:::.fix_palm_kernels(list(
    fbs_old = fx$fbs_old,
    fbs_new = mk_r(fx$fbs_new)
  ))
  testthat::expect_identical(whep::whep_data_access(res_new_r), "restricted")
  testthat::expect_s3_class(res_new_r, "whep_restricted_tbl")

  res_0_new_r <- whep:::.fix_palm_kernels(list(
    fbs_old = fx$fbs_old[0L, ],
    fbs_new = mk_r(fx$fbs_new)[0L, ]
  ))
  testthat::expect_identical(whep::whep_data_access(res_0_new_r), "restricted")
  testthat::expect_s3_class(res_0_new_r, "whep_restricted_tbl")

  # Bug 18: non-"tonnes" unit on fbs_old preserves food & other_uses destinies.
  fx_unit_t <- list(
    fbs_old = dplyr::mutate(fx$fbs_old, unit = "t"),
    fbs_new = dplyr::mutate(fx$fbs_new, unit = "t")
  )
  res_unit_t <- whep:::.fix_palm_kernels(fx_unit_t) |>
    dplyr::arrange(.data$year, .data$element)
  testthat::expect_setequal(
    unique(res_unit_t$element),
    c("processing", "food", "other_uses", "domestic_supply")
  )
  testthat::expect_equal(res_unit_t$value, ref$value, tolerance = 1e-12)

  # Bug 19: absent item_cbs_code column works without crashing.
  fx_nocode <- list(
    fbs_old = dplyr::select(fx$fbs_old, -"item_cbs_code"),
    fbs_new = dplyr::select(fx$fbs_new, -"item_cbs_code")
  )
  res_nocode <- whep:::.fix_palm_kernels(fx_nocode) |>
    dplyr::arrange(.data$year, .data$element)
  testthat::expect_identical(res_nocode, ref)

  # Bug 20: extra year > 2013 rows in fbs_old do not corrupt 2014 or drop 2015.
  old_over <- dplyr::bind_rows(
    fx$fbs_old,
    tibble::tribble(
      ~year, ~polity_code,    ~item_cbs_code, ~item_cbs,        ~element,     ~value, ~unit,
      2014L, "IDN-1949-2025", 2562L,          "Palm kernels",   "processing", 999,    "tonnes",
      2014L, "IDN-1949-2025", 2562L,          "Palm kernels",   "food",       99,     "tonnes",
      2014L, "IDN-1949-2025", 2562L,          "Palm kernels",   "other_uses", 199,    "tonnes",
      2014L, "IDN-1949-2025", 2576L,          "Palmkernel Oil", "production", 500,    "tonnes"
    )
  )
  res_over <- whep:::.fix_palm_kernels(list(
    fbs_old = old_over,
    fbs_new = fx$fbs_new
  )) |>
    dplyr::arrange(.data$year, .data$element)
  testthat::expect_identical(res_over, ref)

  # Bug 21: duplicate (year, polity_code, item_cbs, element) rows in fbs_old aggregate cleanly.
  old_split <- dplyr::bind_rows(
    dplyr::mutate(fx$fbs_old, value = .data$value * 0.4),
    dplyr::mutate(fx$fbs_old, value = .data$value * 0.6)
  )
  res_dup <- testthat::expect_no_warning(
    whep:::.fix_palm_kernels(list(fbs_old = old_split, fbs_new = fx$fbs_new))
  ) |>
    dplyr::arrange(.data$year, .data$element)
  testthat::expect_equal(res_dup$value, ref$value, tolerance = 1e-12)
  testthat::expect_identical(res_dup$element, ref$element)
  testthat::expect_identical(res_dup$year, ref$year)

  # Bug 22: .cbs_palm_support() handles empty and NA years cleanly without warnings or crashes.
  testthat::expect_no_warning(
    testthat::expect_null(whep:::.cbs_palm_support(fx, integer(0)))
  )
  testthat::expect_no_warning(
    testthat::expect_null(whep:::.cbs_palm_support(fx, NA_integer_))
  )
  testthat::expect_no_warning(
    testthat::expect_null(whep:::.cbs_palm_support(fx, c(2010L, NA_integer_)))
  )
  old_cov <- fx$fbs_old
  attr(old_cov, "cbs_extract_query") <- q_old
  new_cov <- fx$fbs_new
  attr(new_cov, "cbs_extract_query") <- list(
    pin_alias = "faostat-fbs-new",
    all_years = TRUE,
    years = NULL,
    elements = NULL
  )
  sup_na <- testthat::expect_no_warning(
    whep:::.cbs_palm_support(
      list(fbs_old = old_cov, fbs_new = new_cov),
      c(2014L, NA_integer_)
    )
  )
  testthat::expect_equal(unique(sup_na$fbs_new$year), 2014L)
})
