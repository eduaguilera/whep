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

testthat::test_that("check_footprint_conservation honours exact tol, output_tol, aggregation, ordering, and extra origins", {
  lbl1 <- tibble::tibble(polity_code = "ARM-1991-2025", item_cbs_code = 10L)

  # Exact tolerance boundaries for tol = 0.01 around direct = 100.
  status_for <- function(emb, tol = 0.01) {
    whep::check_footprint_conservation(
      tibble::tibble(
        origin_polity_code = "ARM-1991-2025",
        origin_item = 10L,
        value = emb
      ),
      extensions = 100,
      labels = lbl1,
      x_vec = 100,
      tol = tol
    )$status
  }
  testthat::expect_identical(status_for(0), "dropped")
  testthat::expect_identical(status_for(98.999), "under_traced")
  testthat::expect_identical(status_for(99), "ok")
  testthat::expect_identical(status_for(100), "ok")
  testthat::expect_identical(status_for(101), "ok")
  testthat::expect_identical(status_for(101.001), "over_traced")
  # Strict tol = 0 flags any non-zero discrepancy.
  testthat::expect_identical(status_for(100, tol = 0), "ok")
  testthat::expect_identical(status_for(99.999, tol = 0), "under_traced")
  testthat::expect_identical(status_for(100.001, tol = 0), "over_traced")

  # Exact output_tol boundary: x_vec <= output_tol zeroes direct pressure.
  emp_fp <- tibble::tibble(
    origin_polity_code = character(),
    origin_item = integer(),
    value = numeric()
  )
  at_tol <- whep::check_footprint_conservation(
    emp_fp,
    extensions = 50,
    labels = lbl1,
    x_vec = 1e-8,
    output_tol = 1e-8
  )
  above_tol <- whep::check_footprint_conservation(
    emp_fp,
    extensions = 50,
    labels = lbl1,
    x_vec = 2e-8,
    output_tol = 1e-8
  )
  testthat::expect_equal(at_tol$direct, 0)
  testthat::expect_identical(at_tol$status, "ok")
  testthat::expect_equal(above_tol$direct, 50)
  testthat::expect_identical(above_tol$status, "dropped")

  # Negative extensions, NA extensions, and NA x_vec contribute 0 direct.
  neg_rep <- whep::check_footprint_conservation(
    emp_fp,
    extensions = c(-50, NA_real_, 30),
    labels = .conservation_labels(),
    x_vec = c(100, 100, NA_real_)
  )
  testthat::expect_equal(neg_rep$direct, c(0, 0, 0))
  testthat::expect_true(all(neg_rep$status == "ok"))
  testthat::expect_true(all(is.na(neg_rep$rel_discrepancy)))

  # Duplicate origin keys in labels and footprint aggregate cleanly, and NA
  # footprint values are summed with na.rm = TRUE.
  dup_lbl <- tibble::tibble(
    polity_code = c("ARM-1991-2025", "ARM-1991-2025"),
    item_cbs_code = c(10L, 10L)
  )
  dup_fp <- tibble::tibble(
    origin_polity_code = c("ARM-1991-2025", "ARM-1991-2025", "ARM-1991-2025"),
    origin_item = c(10L, 10L, 10L),
    value = c(20, 30, NA_real_)
  )
  dup_rep <- whep::check_footprint_conservation(
    dup_fp,
    extensions = c(25, 25),
    labels = dup_lbl,
    x_vec = c(100, 100)
  )
  testthat::expect_identical(nrow(dup_rep), 1L)
  testthat::expect_equal(dup_rep$direct, 50)
  testthat::expect_equal(dup_rep$embodied, 50)
  testthat::expect_equal(dup_rep$discrepancy, 0)
  testthat::expect_identical(dup_rep$status, "ok")

  # Extra origin in footprint not present in labels is flagged over_traced and
  # causes assert_footprint_invariants() to abort.
  extra_fp <- tibble::tibble(
    origin_polity_code = c("ARM-1991-2025", "ESP-1800-2025"),
    origin_item = c(10L, 99L),
    value = c(50, 5)
  )
  extra_rep <- whep::check_footprint_conservation(
    extra_fp,
    extensions = c(50, 0, 0),
    labels = .conservation_labels(),
    x_vec = c(100, 100, 100)
  )
  esp_row <- extra_rep[extra_rep$origin_polity_code == "ESP-1800-2025", ]
  testthat::expect_equal(esp_row$direct, 0)
  testthat::expect_equal(esp_row$embodied, 5)
  testthat::expect_true(is.na(esp_row$rel_discrepancy))
  testthat::expect_identical(esp_row$status, "over_traced")
  testthat::expect_error(
    whep::assert_footprint_invariants(
      extra_fp,
      extensions = c(50, 0, 0),
      labels = .conservation_labels(),
      x_vec = c(100, 100, 100)
    ),
    "over-traces"
  )

  # Accounting identities, descending abs(rel_discrepancy) order, and summary
  # count conservation.
  full_rep <- whep::check_footprint_conservation(
    .partial_footprint(),
    extensions = c(50, 30, 8),
    labels = .conservation_labels(),
    x_vec = c(100, 200, 50)
  )
  testthat::expect_equal(
    full_rep$discrepancy,
    full_rep$embodied - full_rep$direct,
    tolerance = 1e-12
  )
  pos <- full_rep$direct > 0
  testthat::expect_equal(
    full_rep$rel_discrepancy[pos],
    full_rep$discrepancy[pos] / full_rep$direct[pos],
    tolerance = 1e-12
  )
  testthat::expect_true(all(diff(abs(full_rep$rel_discrepancy[pos])) <= 0))

  sm <- whep::summarise_conservation(full_rep)
  testthat::expect_identical(sm$n_ok + sm$n_flagged, sm$n_origin)
  testthat::expect_identical(
    sm$n_flagged,
    sm$n_dropped + sm$n_under_traced + sm$n_over_traced
  )
  testthat::expect_equal(
    sm$global_rel_discrepancy,
    (sm$total_embodied - sm$total_direct) / sm$total_direct,
    tolerance = 1e-12
  )
})

testthat::test_that("check_supply_use_balance covers optional terms, exact tol, empty/zero rows, and ordering", {
  # All optional flow and statistical columns + key preservation + integer cast.
  cbs_full <- tibble::tribble(
    ~year, ~polity_code, ~reporting_polity_code, ~item_cbs_code, ~unit,
    ~production, ~import, ~stock_withdrawal,
    ~export, ~food, ~feed, ~seed, ~processing, ~processing_primary,
    ~other_uses, ~stock_addition, ~losses, ~tourist_consumption,
    ~residuals, ~balance_discrepancy,
    2000L, "ESP-1800-2025", "ESP-1800-2025", 2511L, "t",
    1000, 200, 50, 100, 600, 100, 50, 100, 25L, 25, 50, 100L, 50L, 30L, 20L,
    2000L, "FRA-1871-2025", "FRA-1871-2025", 2514L, "t",
    0, 0, 0, 0, 0, 0, 0, 0, 0L, 0, 0, 0L, 0L, 0L, 0L,
    2000L, "DEU-1990-2025", "DEU-1990-2025", 2517L, "t",
    500, 0, NA_real_, 0, 500, 0, 0, 0, 0L, 0, NA_real_, 0L, 0L, 0L, 0L
  )
  bal <- whep::check_supply_use_balance(cbs_full, tol = 1e-6)
  testthat::expect_true(all(
    c(
      "year",
      "polity_code",
      "reporting_polity_code",
      "item_cbs_code",
      "unit"
    ) %in%
      names(bal)
  ))
  # Descending abs_diff ordering puts ESP (50), FRA (0), DEU (NA last).
  testthat::expect_identical(
    bal$polity_code,
    c("ESP-1800-2025", "FRA-1871-2025", "DEU-1990-2025")
  )
  esp <- bal[1L, ]
  testthat::expect_equal(esp$supply, 1250)
  testthat::expect_equal(esp$use, 1200)
  testthat::expect_equal(esp$abs_diff, 50)
  testthat::expect_equal(esp$rel_diff, 50 / 1250, tolerance = 1e-12)
  testthat::expect_false(esp$balanced)
  testthat::expect_equal(esp$accounting_diff, 0)
  testthat::expect_true(esp$accounting_balanced)

  # Zero supply row: balanced = TRUE and rel_diff = NA.
  fra <- bal[2L, ]
  testthat::expect_equal(fra$abs_diff, 0)
  testthat::expect_true(is.na(fra$rel_diff))
  testthat::expect_true(fra$balanced)
  testthat::expect_true(fra$accounting_balanced)

  # NA stock_withdrawal & stock_addition: physical balanced is NA, accounting
  # treats unobserved stock change as 0 and balances.
  deu <- bal[3L, ]
  testthat::expect_true(is.na(deu$balanced))
  testthat::expect_equal(deu$accounting_diff, 0)
  testthat::expect_true(deu$accounting_balanced)

  # Exact tolerance boundary.
  cbs_tol <- .cbs_balance_fixture()[2L, ]
  testthat::expect_true(
    whep::check_supply_use_balance(cbs_tol, tol = 100)$balanced
  )
  testthat::expect_false(
    whep::check_supply_use_balance(cbs_tol, tol = 100 - 1e-6)$balanced
  )
  testthat::expect_true(
    whep::check_supply_use_balance(
      .cbs_balance_fixture()[1L, ],
      tol = 0
    )$balanced
  )

  # 0-row CBS returns valid 0-row tibble with expected schema and no selfref.
  bal0 <- whep::check_supply_use_balance(.cbs_balance_fixture()[0L, ])
  testthat::expect_identical(nrow(bal0), 0L)
  testthat::expect_true(all(
    c(
      "supply",
      "use",
      "abs_diff",
      "rel_diff",
      "balanced",
      "accounting_balanced"
    ) %in%
      names(bal0)
  ))
  testthat::expect_null(attr(bal0, ".internal.selfref", exact = TRUE))
})

testthat::test_that("assert_footprint_invariants, labels DT, restricted labels, QC singular, and validation guards work", {
  # Exact max_rel_loss boundary: 10% loss passes at 0.10, aborts at 0.099.
  lbl1 <- tibble::tibble(polity_code = "ARM-1991-2025", item_cbs_code = 10L)
  fp_90 <- tibble::tibble(
    origin_polity_code = "ARM-1991-2025",
    origin_item = 10L,
    value = 90
  )
  ok_sum <- suppressMessages(whep::assert_footprint_invariants(
    fp_90,
    extensions = 100,
    labels = lbl1,
    x_vec = 100,
    max_rel_loss = 0.10
  ))
  testthat::expect_equal(
    ok_sum$global_rel_discrepancy,
    -0.10,
    tolerance = 1e-12
  )
  testthat::expect_error(
    whep::assert_footprint_invariants(
      fp_90,
      extensions = 100,
      labels = lbl1,
      x_vec = 100,
      max_rel_loss = 0.099
    ),
    "loses"
  )

  # Zero-extension / 0-row footprint passes assert_footprint_invariants cleanly.
  emp_fp <- fp_90[0L, ]
  z_sum <- suppressMessages(whep::assert_footprint_invariants(
    emp_fp,
    extensions = 0,
    labels = lbl1,
    x_vec = 100
  ))
  testthat::expect_identical(z_sum$n_ok, 1L)
  testthat::expect_true(is.na(z_sum$global_rel_discrepancy))

  # data.table labels immutability and restricted provenance from labels.
  dt_lbl <- data.table::as.data.table(.conservation_labels())
  snap_lbl <- data.table::copy(dt_lbl)
  rep_dt <- whep::check_footprint_conservation(
    .partial_footprint(),
    extensions = c(50, 30, 8),
    labels = dt_lbl,
    x_vec = c(100, 200, 50)
  )
  testthat::expect_identical(dt_lbl, snap_lbl)
  testthat::expect_null(attr(rep_dt, ".internal.selfref", exact = TRUE))

  r_lbl <- whep::whep_carry_access(
    lbl1,
    tibble::tibble(data_access = "restricted")
  )
  r_sum <- suppressMessages(whep::assert_footprint_invariants(
    tibble::tibble(
      origin_polity_code = "ARM-1991-2025",
      origin_item = 10L,
      value = 100
    ),
    extensions = 100,
    labels = r_lbl,
    x_vec = 100
  ))
  testthat::expect_s3_class(r_sum, "whep_restricted_tbl")
  testthat::expect_identical(whep::whep_data_access(r_sum), "restricted")

  # Input validation aborts: mismatched lengths, missing columns, invalid tol.
  testthat::expect_error(
    whep::check_footprint_conservation(
      .partial_footprint(),
      extensions = c(50, 30),
      labels = .conservation_labels(),
      x_vec = c(100, 200, 50)
    ),
    "length"
  )
  testthat::expect_error(
    whep::check_footprint_conservation(
      .partial_footprint(),
      extensions = c(50, 30, 8),
      labels = .conservation_labels()[1:2, ],
      x_vec = c(100, 200, 50)
    ),
    "rows"
  )
  testthat::expect_error(
    whep::check_footprint_conservation(
      .partial_footprint(),
      extensions = c(50, 30, 8),
      labels = dplyr::select(.conservation_labels(), -"item_cbs_code"),
      x_vec = c(100, 200, 50)
    ),
    "missing column"
  )
  testthat::expect_error(
    whep::summarise_conservation(tibble::tibble(direct = 1, embodied = 1)),
    "missing column"
  )
  for (bad_tol in list(-0.1, NA_real_, Inf, c(0.01, 0.02), "0.01")) {
    testthat::expect_error(
      whep::check_footprint_conservation(
        fp_90,
        extensions = 100,
        labels = lbl1,
        x_vec = 100,
        tol = bad_tol
      ),
      "non-negative number"
    )
    testthat::expect_error(
      whep::check_supply_use_balance(.cbs_balance_fixture(), tol = bad_tol),
      "non-negative number"
    )
    testthat::expect_error(
      whep::assert_footprint_invariants(
        fp_90,
        extensions = 100,
        labels = lbl1,
        x_vec = 100,
        max_rel_loss = bad_tol
      ),
      "non-negative number"
    )
  }

  # .qc_supply_use_balance singular wording, custom threshold, and return value.
  single_bad <- .cbs_gross_imbalance_fixture()[1L, ]
  testthat::expect_warning(
    flagged <- whep:::.qc_supply_use_balance(single_bad, threshold = 0.5),
    "Most-affected item code:"
  )
  testthat::expect_identical(nrow(flagged), 1L)
  testthat::expect_null(
    whep:::.qc_supply_use_balance(.cbs_balance_fixture(), threshold = 0.5)
  )
})

testthat::test_that(".qc_supply_use_balance warns cleanly when item_cbs_code is absent", {
  cbs_no_item <- tibble::tribble(
    ~production, ~import, ~stock_withdrawal,
    ~export, ~food, ~feed, ~seed, ~processing, ~other_uses, ~stock_addition,
    100, 0, 0, 1000, 0, 0, 0, 0, 0, 0
  )
  testthat::expect_warning(
    flagged <- whep:::.qc_supply_use_balance(cbs_no_item),
    "supply-use imbalance"
  )
  testthat::expect_identical(nrow(flagged), 1L)
  testthat::expect_false("item_cbs_code" %in% names(flagged))
})

testthat::test_that("check_footprint_conservation rejects infinite extensions cleanly", {
  lbl <- tibble::tibble(polity_code = "ARM-1991-2025", item_cbs_code = 10L)
  fp <- tibble::tibble(
    origin_polity_code = "ARM-1991-2025",
    origin_item = 10L,
    value = 50
  )
  for (bad_ext in list(Inf, -Inf)) {
    testthat::expect_error(
      whep::check_footprint_conservation(
        fp,
        extensions = bad_ext,
        labels = lbl,
        x_vec = 100
      ),
      "infinite"
    )
    testthat::expect_error(
      whep::assert_footprint_invariants(
        fp,
        extensions = bad_ext,
        labels = lbl,
        x_vec = 100
      ),
      "infinite"
    )
  }
})

testthat::test_that("check_footprint_conservation carries restricted provenance from extensions and x_vec", {
  lbl <- tibble::tibble(polity_code = "ARM-1991-2025", item_cbs_code = 10L)
  fp <- tibble::tibble(
    origin_polity_code = "ARM-1991-2025",
    origin_item = 10L,
    value = 50
  )

  ext_r <- 50
  attr(ext_r, "whep_access") <- "restricted"
  rep_ext <- whep::check_footprint_conservation(
    fp,
    extensions = ext_r,
    labels = lbl,
    x_vec = 100
  )
  testthat::expect_s3_class(rep_ext, "whep_restricted_tbl")
  testthat::expect_identical(whep::whep_data_access(rep_ext), "restricted")

  x_r <- 100
  attr(x_r, "whep_access") <- "restricted"
  rep_x <- whep::check_footprint_conservation(
    fp,
    extensions = 50,
    labels = lbl,
    x_vec = x_r
  )
  testthat::expect_s3_class(rep_x, "whep_restricted_tbl")
  testthat::expect_identical(whep::whep_data_access(rep_x), "restricted")

  inv_x <- suppressMessages(whep::assert_footprint_invariants(
    fp,
    extensions = 50,
    labels = lbl,
    x_vec = x_r
  ))
  testthat::expect_s3_class(inv_x, "whep_restricted_tbl")
  testthat::expect_identical(whep::whep_data_access(inv_x), "restricted")
})

testthat::test_that("summarise_conservation handles NA status rows without wiping counts to NA", {
  rep_na <- tibble::tibble(
    direct = c(50, 30, 20),
    embodied = c(50, 0, 20),
    status = c("ok", "dropped", NA_character_)
  )
  sm <- whep::summarise_conservation(rep_na)
  testthat::expect_identical(sm$n_origin, 3L)
  testthat::expect_identical(sm$n_ok, 1L)
  testthat::expect_identical(sm$n_flagged, 2L)
  testthat::expect_identical(sm$n_dropped, 1L)
  testthat::expect_identical(sm$n_under_traced, 0L)
  testthat::expect_identical(sm$n_over_traced, 0L)
  testthat::expect_identical(sm$n_ok + sm$n_flagged, sm$n_origin)
})
