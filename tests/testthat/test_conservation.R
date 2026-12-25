# Fixtures ------------------------------------------------------------

.conservation_labels <- function() {
  tibble::tibble(
    polity_code = c("ARM-1991-2025", "ARM-1991-2025", "AFG-1919-2025"),
    item_cbs_code = c(10L, 20L, 10L)
  )
}

# Footprint where origin (ARM,10) is fully traced, (ARM,20) is
# under-traced, and (AFG,10) never appears (silently dropped).
.partial_footprint <- function() {
  tibble::tibble(
    origin_polity_code = c("ARM-1991-2025", "ARM-1991-2025"),
    origin_item = c(10L, 20L),
    value = c(50, 15)
  )
}

.cbs_balance_fixture <- function() {
  tibble::tribble(
    ~year, ~polity_code, ~item_cbs_code,
    ~production, ~import, ~stock_withdrawal,
    ~export, ~food, ~feed, ~seed, ~processing, ~other_uses,
    ~stock_addition,
    # balanced: supply 6000 == use 6000
    2000L, "ESP-1800-2025", 2511L, 5000, 1000, 0, 500, 3000, 1500, 200, 500, 300, 0,
    # unbalanced: supply 3500 != use 3500 - 100
    2000L, "FRA-1871-2025", 2514L, 3000, 500, 0, 200, 2000, 800, 100, 200, 100, 0
  )
}

# check_footprint_conservation ----------------------------------------

testthat::test_that("conservation report flags under-traced and dropped", {
  testthat::skip_if_not_installed("pointblank")
  report <- whep::check_footprint_conservation(
    .partial_footprint(),
    extensions = c(50, 30, 8),
    labels = .conservation_labels(),
    x_vec = c(100, 200, 50)
  )

  report |>
    pointblank::expect_col_exists(
      c("origin_polity_code", "origin_item", "direct", "embodied", "status")
    )

  status_by_origin <- report |>
    dplyr::select(origin_polity_code, origin_item, status) |>
    dplyr::arrange(origin_polity_code, origin_item)

  testthat::expect_equal(
    status_by_origin$status,
    c("dropped", "ok", "under_traced")
  )
})

testthat::test_that("conservation flags over-tracing", {
  report <- whep::check_footprint_conservation(
    tibble::tibble(
      origin_polity_code = "ARM-1991-2025",
      origin_item = 10L,
      value = 60
    ),
    extensions = 50,
    labels = tibble::tibble(
      polity_code = "ARM-1991-2025",
      item_cbs_code = 10L
    ),
    x_vec = 100
  )

  testthat::expect_equal(report$status, "over_traced")
  testthat::expect_equal(report$discrepancy, 10)
})

testthat::test_that("near-zero-output sectors contribute no direct pressure", {
  report <- whep::check_footprint_conservation(
    tibble::tibble(
      origin_polity_code = character(),
      origin_item = integer(),
      value = numeric()
    ),
    extensions = 99,
    labels = tibble::tibble(
      polity_code = "ARM-1991-2025",
      item_cbs_code = 10L
    ),
    x_vec = 1e-12
  )

  testthat::expect_equal(report$direct, 0)
  testthat::expect_equal(report$status, "ok")
})

testthat::test_that("conservation holds for a real compute_footprint run", {
  z_mat <- matrix(c(0, 5, 10, 0), nrow = 2)
  x_vec <- c(100, 200)
  y_mat <- matrix(c(85, 195), ncol = 1)
  extensions <- c(50, 30)
  labels <- tibble::tibble(
    polity_code = c("ARM-1991-2025", "ARM-1991-2025"),
    item_cbs_code = c(1L, 2L)
  )

  fp <- whep::compute_footprint(
    x_vec = x_vec,
    y_mat = y_mat,
    extensions = extensions,
    labels = labels,
    z_mat = z_mat
  )
  summary <- whep::check_footprint_conservation(
    fp,
    extensions,
    labels,
    x_vec
  ) |>
    whep::summarise_conservation()

  # Engine bounds embodied <= direct, so no over-tracing.
  testthat::expect_equal(summary$n_over_traced, 0)
  testthat::expect_true(summary$total_embodied <= summary$total_direct + 1e-6)
})

testthat::test_that("conservation input validation aborts", {
  testthat::expect_error(
    whep::check_footprint_conservation(
      tibble::tibble(origin_polity_code = "ARM-1991-2025"),
      extensions = 1,
      labels = tibble::tibble(
        polity_code = "ARM-1991-2025",
        item_cbs_code = 1L
      ),
      x_vec = 1
    ),
    "missing column"
  )
})

# summarise_conservation ----------------------------------------------

testthat::test_that("summary rolls up status counts", {
  summary <- whep::check_footprint_conservation(
    .partial_footprint(),
    extensions = c(50, 30, 8),
    labels = .conservation_labels(),
    x_vec = c(100, 200, 50)
  ) |>
    whep::summarise_conservation()

  testthat::expect_equal(summary$n_origin, 3)
  testthat::expect_equal(summary$n_ok, 1)
  testthat::expect_equal(summary$n_under_traced, 1)
  testthat::expect_equal(summary$n_dropped, 1)
  testthat::expect_equal(summary$total_direct, 88)
  testthat::expect_equal(summary$total_embodied, 65)
})

# assert_footprint_invariants -----------------------------------------

testthat::test_that("assert passes on a conserving footprint", {
  z_mat <- matrix(c(0, 5, 10, 0), nrow = 2)
  x_vec <- c(100, 200)
  y_mat <- matrix(c(85, 195), ncol = 1)
  extensions <- c(50, 30)
  labels <- tibble::tibble(
    polity_code = c("ARM-1991-2025", "ARM-1991-2025"),
    item_cbs_code = c(1L, 2L)
  )

  fp <- whep::compute_footprint(
    x_vec = x_vec,
    y_mat = y_mat,
    extensions = extensions,
    labels = labels,
    z_mat = z_mat
  )
  summary <- whep::assert_footprint_invariants(fp, extensions, labels, x_vec)
  testthat::expect_equal(summary$n_over_traced, 0)
})

testthat::test_that("assert aborts on over-tracing", {
  testthat::expect_error(
    whep::assert_footprint_invariants(
      tibble::tibble(
        origin_polity_code = "ARM-1991-2025",
        origin_item = 10L,
        value = 60
      ),
      extensions = 50,
      labels = tibble::tibble(
        polity_code = "ARM-1991-2025",
        item_cbs_code = 10L
      ),
      x_vec = 100
    ),
    "over-traces"
  )
})

testthat::test_that("assert aborts when too much pressure is lost", {
  testthat::expect_error(
    whep::assert_footprint_invariants(
      .partial_footprint(),
      extensions = c(50, 30, 8),
      labels = .conservation_labels(),
      x_vec = c(100, 200, 50),
      max_rel_loss = 0.01
    ),
    "loses"
  )
})

# check_supply_use_balance --------------------------------------------

testthat::test_that("supply-use balance flags unbalanced rows", {
  report <- whep::check_supply_use_balance(.cbs_balance_fixture())

  balanced_by_item <- report |>
    dplyr::arrange(item_cbs_code)

  testthat::expect_equal(balanced_by_item$balanced, c(TRUE, FALSE))
  testthat::expect_equal(max(report$abs_diff), 100)
})

testthat::test_that("supply-use balance requires the accounting columns", {
  testthat::expect_error(
    whep::check_supply_use_balance(tibble::tibble(production = 1)),
    "missing column"
  )
})

testthat::test_that("supply-use balance counts processing_primary (whep#143)", {
  # Seed cotton-like row: the entire domestic supply is destined for
  # processing via `processing_primary`, not `processing`. Before whep#143
  # was fixed, `processing_primary` was invisible to the balance formula,
  # so this row was wrongly flagged as unbalanced (use = 0, supply = 5000).
  cbs <- tibble::tribble(
    ~year, ~polity_code, ~item_cbs_code,
    ~production, ~import, ~stock_withdrawal,
    ~export, ~food, ~feed, ~seed, ~processing, ~processing_primary,
    ~other_uses, ~stock_addition,
    2000L, "ESP-1800-2025", 2559L, 5000, 0, 0, 0, 0, 0, 0, 0, 5000, 0, 0
  )

  report <- whep::check_supply_use_balance(cbs)

  testthat::expect_true(report$balanced)
  testthat::expect_equal(report$supply, 5000)
  testthat::expect_equal(report$use, 5000)
})

testthat::test_that("supply-use balance treats missing processing_primary as 0", {
  # .cbs_balance_fixture() carries no processing_primary column at all --
  # older CBS-shaped tibbles (and get_livestock_cbs() before whep#143's
  # fix) must keep working without it.
  report <- whep::check_supply_use_balance(.cbs_balance_fixture())
  testthat::expect_equal(nrow(report), 2L)
})

# report_conservation flag --------------------------------------------

testthat::test_that("compute_footprint reports conservation when asked", {
  z_mat <- matrix(c(0, 5, 10, 0), nrow = 2)
  x_vec <- c(100, 200)
  y_mat <- matrix(c(85, 195), ncol = 1)
  extensions <- c(50, 30)
  labels <- tibble::tibble(
    polity_code = c("ARM-1991-2025", "ARM-1991-2025"),
    item_cbs_code = c(1L, 2L)
  )

  testthat::expect_message(
    whep::compute_footprint(
      z_mat = z_mat,
      x_vec = x_vec,
      y_mat = y_mat,
      extensions = extensions,
      labels = labels,
      report_conservation = TRUE
    ),
    "Conservation"
  )
  testthat::expect_error(
    whep::compute_footprint(
      z_mat = z_mat,
      x_vec = x_vec,
      y_mat = y_mat,
      extensions = extensions,
      labels = labels,
      report_conservation = "yes"
    ),
    "must be"
  )
})

testthat::test_that("over-tracing is reported honestly, not clamped to 0%", {
  # Inconsistent single-sector system (final demand exceeds output, the
  # same kind of imbalance `build_io_model()` can leave behind), traced
  # with `conserve_extensions = FALSE` so the over-trace isn't rescaled
  # away before it reaches the report.
  z_mat <- matrix(0)
  x_vec <- c(50)
  y_mat <- matrix(100)
  extensions <- c(50)
  labels <- tibble::tibble(polity_code = "ARM-1991-2025", item_cbs_code = 1L)

  msgs <- testthat::capture_messages(
    whep::compute_footprint(
      z_mat = z_mat,
      x_vec = x_vec,
      y_mat = y_mat,
      extensions = extensions,
      labels = labels,
      conserve_extensions = FALSE,
      report_conservation = TRUE
    )
  )
  headline <- msgs[grepl("Conservation:", msgs)]

  testthat::expect_length(headline, 1)
  # The headline itself must state the over-trace, not clamp it to 0%.
  testthat::expect_match(
    headline,
    "exceeds direct extension by\\s*100%",
    perl = TRUE
  )
  testthat::expect_no_match(headline, "Conservation:\\s*0%")
})

# .qc_supply_use_balance ----------------------------------------------

.cbs_gross_imbalance_fixture <- function() {
  tibble::tribble(
    ~year, ~polity_code, ~item_cbs_code,
    ~production, ~import, ~stock_withdrawal,
    ~export, ~food, ~feed, ~seed, ~processing, ~other_uses,
    ~stock_addition,
    # two distinct items, each supply 100 / use 1000 -> rel_diff 9.0, well
    # above the 50% gate. Multiple items exercise the plural-message path.
    2016L, "ARM-1991-2025", 2597L, 100, 0, 0, 1000, 0, 0, 0, 0, 0, 0,
    2016L, "ARM-1991-2025", 2731L, 100, 0, 0, 1000, 0, 0, 0, 0, 0, 0
  )
}

testthat::test_that("supply-use QC warns about material imbalances", {
  # Two affected items must pluralise without aborting: the warning's
  # quantity has to come from the item count, not the code vector itself.
  testthat::expect_warning(
    whep:::.qc_supply_use_balance(.cbs_gross_imbalance_fixture()),
    "Most-affected item codes"
  )
})

testthat::test_that("supply-use QC is silent below the threshold", {
  # both fixture rows are within ~3%, far below the 50% gate
  testthat::expect_no_warning(
    whep:::.qc_supply_use_balance(.cbs_balance_fixture())
  )
})

# Policy 11: pure polity_code operation (#1674) -----------------------

testthat::test_that("conservation runs natively on pure polity_code and reporting_polity_code", {
  polity_labels <- .conservation_labels()
  polity_fp <- .partial_footprint()
  ext <- c(50, 30, 8)
  x_vec <- c(100, 200, 50)

  rep_polity <- whep::check_footprint_conservation(
    polity_fp,
    extensions = ext,
    labels = polity_labels,
    x_vec = x_vec
  )

  testthat::expect_true("origin_polity_code" %in% names(rep_polity))
  testthat::expect_false("origin_area" %in% names(rep_polity))

  # reporting_polity_code on labels also resolves natively without area_code.
  rep_rpc <- whep::check_footprint_conservation(
    polity_fp,
    extensions = ext,
    labels = dplyr::rename(
      polity_labels,
      reporting_polity_code = "polity_code"
    ),
    x_vec = x_vec
  )
  testthat::expect_identical(rep_rpc, rep_polity)
})

testthat::test_that("assert_footprint_invariants and supply-use work on pure polity_code", {
  z_mat <- matrix(c(0, 5, 10, 0), nrow = 2)
  x_vec <- c(100, 200)
  y_mat <- matrix(c(85, 195), ncol = 1)
  extensions <- c(50, 30)
  pol_labels <- tibble::tibble(
    polity_code = c("ESP-1800-2025", "ESP-1800-2025"),
    item_cbs_code = c(1L, 2L)
  )

  fp_pol <- whep::compute_footprint(
    x_vec = x_vec,
    y_mat = y_mat,
    extensions = extensions,
    labels = pol_labels,
    z_mat = z_mat
  )
  sum_pol <- whep::assert_footprint_invariants(
    fp_pol,
    extensions,
    pol_labels,
    x_vec
  )
  testthat::expect_equal(sum_pol$n_over_traced, 0L)

  bal_pol <- whep::check_supply_use_balance(.cbs_balance_fixture())
  testthat::expect_true("polity_code" %in% names(bal_pol))
  testthat::expect_false("area_code" %in% names(bal_pol))
})

testthat::test_that("conservation handles empty, NA, dt immutability, and access", {
  emp_fp <- .partial_footprint()[0L, ]
  emp_lbl <- .conservation_labels()[0L, ]
  emp_rep <- whep::check_footprint_conservation(
    emp_fp,
    extensions = numeric(),
    labels = emp_lbl,
    x_vec = numeric()
  )
  testthat::expect_identical(nrow(emp_rep), 0L)
  testthat::expect_null(attr(emp_rep, ".internal.selfref"))
  emp_sum <- whep::summarise_conservation(emp_rep)
  testthat::expect_identical(emp_sum$n_origin, 0L)
  testthat::expect_true(is.na(emp_sum$global_rel_discrepancy))

  # data.table caller immutability + output isolation
  dt_fp <- data.table::as.data.table(.partial_footprint())
  dt_cbs <- data.table::as.data.table(.cbs_balance_fixture())
  snap_fp <- serialize(dt_fp, NULL)
  snap_cbs <- serialize(dt_cbs, NULL)
  rep_dt <- whep::check_footprint_conservation(
    dt_fp,
    extensions = c(50, 30, 8),
    labels = .conservation_labels(),
    x_vec = c(100, 200, 50)
  )
  bal_dt <- whep::check_supply_use_balance(dt_cbs)
  testthat::expect_identical(serialize(dt_fp, NULL), snap_fp)
  testthat::expect_identical(serialize(dt_cbs, NULL), snap_cbs)
  testthat::expect_null(attr(rep_dt, ".internal.selfref"))
  testthat::expect_null(attr(bal_dt, ".internal.selfref"))
  snap_rep <- serialize(rep_dt, NULL)
  snap_bal <- serialize(bal_dt, NULL)
  data.table::setorderv(dt_fp, "value")
  data.table::setorderv(dt_cbs, "production")
  testthat::expect_identical(serialize(rep_dt, NULL), snap_rep)
  testthat::expect_identical(serialize(bal_dt, NULL), snap_bal)

  # Restricted provenance propagation
  r_fp <- whep::whep_carry_access(
    .partial_footprint(),
    tibble::tibble(data_access = "restricted")
  )
  r_rep <- whep::check_footprint_conservation(
    r_fp,
    extensions = c(50, 30, 8),
    labels = .conservation_labels(),
    x_vec = c(100, 200, 50)
  )
  r_sum <- whep::summarise_conservation(r_rep)
  r_cbs <- whep::whep_carry_access(
    .cbs_balance_fixture(),
    tibble::tibble(data_access = "restricted")
  )
  r_bal <- whep::check_supply_use_balance(r_cbs)
  for (tbl in list(r_rep, r_sum, r_bal)) {
    testthat::expect_s3_class(tbl, "whep_restricted_tbl")
    testthat::expect_identical(whep::whep_data_access(tbl), "restricted")
  }

  # NA stock_withdrawal / stock_addition handling
  na_cbs <- .cbs_balance_fixture()
  na_cbs$stock_withdrawal[1L] <- NA_real_
  na_bal <- whep::check_supply_use_balance(na_cbs)
  testthat::expect_true(anyNA(na_bal$balanced))
  testthat::expect_false(anyNA(na_bal$accounting_balanced))
})
