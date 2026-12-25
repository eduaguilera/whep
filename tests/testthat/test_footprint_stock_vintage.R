# Tests for diagnose_stock_vintage_footprint() and R/conservation.R negative-FD
# behavior (whep#1094).

# Fixtures ---------------------------------------------------------------------

.fsv_closed_cycle_panel <- function() {
  tibble::tribble(
    ~polity_code,    ~item_cbs_code, ~year, ~stock_addition, ~stock_withdrawal, ~unit_intensity, ~other_fd,
    "ESP-1800-2025", 2511L,          2015L, 10,              0,                 2.0,             90,
    "ESP-1800-2025", 2511L,          2018L, 0,               10,                1.0,             110
  )
}

.fsv_stacked_vintages_panel <- function() {
  tibble::tribble(
    ~polity_code,    ~item_cbs_code, ~year, ~stock_addition, ~stock_withdrawal, ~unit_intensity, ~other_fd,
    "FRA-1871-2025", 2511L,          2001L, 10,              0,                 2.0,             50,
    "FRA-1871-2025", 2511L,          2002L, 10,              0,                 1.0,             50,
    "FRA-1871-2025", 2511L,          2003L, 0,               10,                0.5,             60
  )
}

.fsv_single_sector_io <- function(
  production = 100,
  food = 120,
  stock_withdrawal = 20,
  stock_addition = 0
) {
  pol <- "ESP-1800-2025"
  su <- tibble::tribble(
    ~year, ~polity_code, ~proc_group,       ~proc_cbs_code, ~item_cbs_code, ~type,    ~value,
    2018L, pol,          "crop_production", 2511L,          2511L,          "supply", production
  )
  btd <- tibble::tibble(
    year = 2018L,
    item_cbs_code = 2511L,
    bilateral_trade = list(matrix(0, 1L, 1L, dimnames = list(pol, pol)))
  )
  cbs <- tibble::tribble(
    ~year, ~polity_code, ~item_cbs_code, ~production, ~import, ~export, ~food, ~other_uses, ~stock_withdrawal, ~stock_addition,
    2018L, pol,          2511L,          production,  0,       0,       food,  0,           stock_withdrawal,  stock_addition
  )
  whep::build_io_model(su, btd, cbs, years = 2018L)
}

# Closed-cycle conservation ----------------------------------------------------

testthat::test_that("closed cycle conserves exactly under vintaging and leaks under current", {
  testthat::skip_if_not_installed("pointblank")
  panel <- .fsv_closed_cycle_panel()

  for (meth in c("fifo", "weighted_avg")) {
    res <- whep::diagnose_stock_vintage_footprint(panel, method = meth)

    testthat::expect_named(
      res,
      c("series", "by_item", "summary", "negative_fd")
    )
    res$series |>
      pointblank::expect_col_exists(c(
        "polity_code",
        "item_cbs_code",
        "year",
        "current_net_stock_fp",
        "vintaged_net_stock_fp",
        "stock_non_conservation",
        "closing_stock_qty",
        "closing_stock_fp",
        "total_fp_current",
        "total_fp_vintaged"
      ))

    # Year 2015: +10 * 2.0 = +20; Year 2018: -10 * 1.0 = -10 (current) vs -20 (vintaged)
    testthat::expect_equal(res$series$current_net_stock_fp, c(20, -10))
    testthat::expect_equal(res$series$vintaged_net_stock_fp, c(20, -20))
    testthat::expect_equal(res$series$stock_non_conservation, c(0, 10))
    testthat::expect_equal(res$series$vintage_withdrawal_intensity, c(NA, 2.0))

    # Total footprint: production-year (200, 100) vs consumption-year (180, 120)
    testthat::expect_equal(res$series$total_fp_current, c(200, 100))
    testthat::expect_equal(res$series$total_fp_vintaged, c(180, 120))
    testthat::expect_equal(
      sum(res$series$total_fp_vintaged),
      sum(res$series$total_fp_current),
      tolerance = 1e-12
    )

    # Exact closed-cycle conservation invariant
    testthat::expect_true(res$summary$is_closed_cycle)
    testthat::expect_lte(abs(res$summary$cum_vintaged_net_stock_fp), 1e-12)
    testthat::expect_lte(abs(res$summary$conservation_residual), 1e-12)
    testthat::expect_equal(res$summary$cum_current_net_stock_fp, 10)
    testthat::expect_equal(res$summary$cum_stock_non_conservation, 10)
    testthat::expect_equal(
      res$by_item$conservation_residual,
      0,
      tolerance = 1e-12
    )
  }
})

testthat::test_that("constant intensity produces zero non-conservation", {
  panel <- tibble::tribble(
    ~polity_code,    ~item_cbs_code, ~year, ~stock_addition, ~stock_withdrawal, ~unit_intensity,
    "ESP-1800-2025", 2511L,          2000L, 15,              0,                 0.4,
    "ESP-1800-2025", 2511L,          2001L, 0,               10,                0.4,
    "ESP-1800-2025", 2511L,          2002L, 0,               5,                 0.4
  )
  res <- whep::diagnose_stock_vintage_footprint(panel)

  testthat::expect_equal(
    res$summary$cum_current_net_stock_fp,
    0,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    res$summary$cum_vintaged_net_stock_fp,
    0,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    res$summary$cum_stock_non_conservation,
    0,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    res$summary$gross_abs_non_conservation,
    0,
    tolerance = 1e-12
  )
})

# FIFO vs weighted average -----------------------------------------------------

testthat::test_that("FIFO and weighted_avg diverge when stacked vintages differ", {
  panel <- .fsv_stacked_vintages_panel()

  fifo <- whep::diagnose_stock_vintage_footprint(panel, method = "fifo")
  wavg <- whep::diagnose_stock_vintage_footprint(panel, method = "weighted_avg")

  # FIFO releases oldest lot (10 @ 2.0 = 20), leaving (10 @ 1.0 = 10)
  testthat::expect_equal(fifo$series$vintaged_withdrawal_fp[3L], 20)
  testthat::expect_equal(fifo$series$vintage_withdrawal_intensity[3L], 2.0)
  testthat::expect_equal(fifo$series$closing_stock_qty[3L], 10)
  testthat::expect_equal(fifo$series$closing_stock_fp[3L], 10)
  testthat::expect_equal(fifo$summary$cum_stock_non_conservation, 15)

  # Weighted avg blends (10 @ 2.0 + 10 @ 1.0) -> avg 1.5, releases 15, leaves 15
  testthat::expect_equal(wavg$series$vintaged_withdrawal_fp[3L], 15)
  testthat::expect_equal(wavg$series$vintage_withdrawal_intensity[3L], 1.5)
  testthat::expect_equal(wavg$series$closing_stock_qty[3L], 10)
  testthat::expect_equal(wavg$series$closing_stock_fp[3L], 15)
  testthat::expect_equal(wavg$summary$cum_stock_non_conservation, 10)

  # Open-series conservation identity holds exactly for both
  testthat::expect_lte(abs(fifo$summary$conservation_residual), 1e-12)
  testthat::expect_lte(abs(wavg$summary$conservation_residual), 1e-12)
  testthat::expect_false(fifo$summary$is_closed_cycle)
})

testthat::test_that("FIFO partial multi-lot withdrawals and sorting work cleanly", {
  # Deliberately shuffled rows across two independent polities and 3 lots
  panel <- tibble::tribble(
    ~polity_code,    ~item_cbs_code, ~year, ~stock_addition, ~stock_withdrawal, ~unit_intensity,
    "ESP-1800-2025", 2514L,          2004L, 0,               12,                0.5,
    "ESP-1800-2025", 2514L,          2002L, 5,               0,                 1.5,
    "ESP-1800-2025", 2514L,          2001L, 5,               0,                 2.0,
    "ESP-1800-2025", 2514L,          2003L, 10,              0,                 1.0,
    "USA-1783-2025", 2514L,          2001L, 4,               2,                 3.0
  )
  res <- whep::diagnose_stock_vintage_footprint(panel, method = "fifo")
  esp <- res$series[res$series$polity_code == "ESP-1800-2025", , drop = FALSE]
  usa <- res$series[res$series$polity_code == "USA-1783-2025", , drop = FALSE]

  # ESP withdraws 12 across (5 @ 2.0) + (5 @ 1.5) + (2 @ 1.0) = 19.5; leaves 8 @ 1.0
  testthat::expect_equal(esp$year, c(2001L, 2002L, 2003L, 2004L))
  testthat::expect_equal(esp$vintaged_withdrawal_fp[4L], 19.5)
  testthat::expect_equal(esp$closing_stock_qty[4L], 8)
  testthat::expect_equal(esp$closing_stock_fp[4L], 8)

  # USA simultaneous add (4) and withdraw (2) at 3.0 leaves 2 @ 3.0 = 6
  testthat::expect_equal(usa$vintaged_withdrawal_fp, 6)
  testthat::expect_equal(usa$closing_stock_qty, 2)
  testthat::expect_equal(usa$closing_stock_fp, 6)
  testthat::expect_lte(abs(res$summary$conservation_residual), 1e-12)
})

# Opening-stock deficit handling -----------------------------------------------

testthat::test_that("opening-stock deficit respects first_year vs withdrawal_year", {
  panel <- tibble::tribble(
    ~polity_code,    ~item_cbs_code, ~year, ~stock_addition, ~stock_withdrawal, ~unit_intensity,
    "ESP-1800-2025", 2511L,          1961L, 0,               10,                2.0,
    "ESP-1800-2025", 2511L,          1962L, 4,               0,                 1.5,
    "ESP-1800-2025", 2511L,          1963L, 0,               9,                 1.0
  )

  for (meth in c("fifo", "weighted_avg")) {
    first_yr <- whep::diagnose_stock_vintage_footprint(
      panel,
      method = meth,
      initial_intensity = "first_year"
    )
    wd_yr <- whep::diagnose_stock_vintage_footprint(
      panel,
      method = meth,
      initial_intensity = "withdrawal_year"
    )

    # 1961: 10 opening deficit at 2.0 (same under both)
    # 1963: 4 tracked from 1962 (@ 1.5 = 6) + 5 opening deficit (@ 2.0 vs @ 1.0)
    testthat::expect_equal(first_yr$series$tracked_withdrawal_qty, c(0, 0, 4))
    testthat::expect_equal(first_yr$series$opening_deficit_qty, c(10, 0, 5))
    testthat::expect_equal(first_yr$series$vintaged_withdrawal_fp, c(20, 0, 16))
    testthat::expect_equal(first_yr$series$stock_non_conservation, c(0, 0, 7))

    testthat::expect_equal(wd_yr$series$vintaged_withdrawal_fp, c(20, 0, 11))
    # Only the 4 tracked tonnes drift: 4 * (1.5 - 1.0) = 2
    testthat::expect_equal(wd_yr$series$stock_non_conservation, c(0, 0, 2))

    # Open-series identity sum(vintaged_net) == closing_fp - sum(opening_fp)
    testthat::expect_lte(abs(first_yr$summary$conservation_residual), 1e-12)
    testthat::expect_lte(abs(wd_yr$summary$conservation_residual), 1e-12)
  }
})

# Negative FD census and optional total footprint ------------------------------

testthat::test_that("negative_fd census tracks stock FD and negative total footprints", {
  panel <- tibble::tribble(
    ~polity_code,    ~item_cbs_code, ~year, ~stock_addition, ~stock_withdrawal, ~unit_intensity, ~other_fd,
    "ESP-1800-2025", 2511L,          2010L, 10,              0,                 1.0,             100,
    "ESP-1800-2025", 2511L,          2011L, 0,               15,                1.0,             10,
    "FRA-1871-2025", 2511L,          2011L, 0,               5,                 1.0,             20,
    "FRA-1871-2025", 2514L,          2011L, 2,               6,                 0.5,             0
  )

  res <- whep::diagnose_stock_vintage_footprint(panel)

  # 2010: 0 negative stock FD; 2011: all 3 rows negative stock FD, 2 negative total FD/fp
  testthat::expect_equal(res$negative_fd$year, c(2010L, 2011L))
  testthat::expect_equal(res$negative_fd$n_negative_stock_fd, c(0L, 3L))
  testthat::expect_equal(res$negative_fd$n_polities_neg_stock_fd, c(0L, 2L))
  testthat::expect_equal(res$negative_fd$n_items_neg_stock_fd, c(0L, 2L))
  testthat::expect_equal(res$negative_fd$total_neg_stock_qty, c(0, 24))
  testthat::expect_equal(res$negative_fd$total_neg_stock_fp, c(0, -22))
  testthat::expect_equal(res$negative_fd$n_negative_total_fd, c(0L, 2L))
  testthat::expect_equal(res$negative_fd$n_negative_total_fp, c(0L, 2L))
  testthat::expect_equal(res$negative_fd$total_neg_total_fp, c(0, -7))
  testthat::expect_equal(res$summary$n_negative_stock_fd, 3L)
  testthat::expect_equal(res$summary$n_negative_total_fp, 2L)

  # Explicit total_footprint_current takes precedence over other_fd for total_fp_current
  panel_tfp <- panel
  panel_tfp$total_footprint_current <- c(110, -12, 15, -3)
  res_tfp <- whep::diagnose_stock_vintage_footprint(panel_tfp)
  testthat::expect_equal(res_tfp$series$total_fp_current, c(110, -12, 15, -3))
  testthat::expect_equal(res_tfp$negative_fd$total_neg_total_fp, c(0, -15))
})

# Live R/io_model.R + R/footprint.R + R/conservation.R negative-FD audit -------

testthat::test_that("build_io_model emits negative Y stock_addition and compute_footprint drops it", {
  io <- .fsv_single_sector_io(
    production = 100,
    food = 120,
    stock_withdrawal = 20,
    stock_addition = 0
  )
  y_mat <- io$Y[[1L]]
  fd_labs <- io$fd_labels[[1L]]
  sa_col <- which(fd_labs$fd_col == "stock_addition")

  # .merge_stock_into_fd() places -20 into the stock_addition column of Y
  testthat::expect_equal(as.numeric(y_mat[1L, sa_col]), -20)
  testthat::expect_equal(as.numeric(Matrix::rowSums(y_mat)), 100)

  ext <- 100
  # With conserve_extensions = FALSE: negative stock_addition credit is dropped
  # by >0 extraction, leaving food = 120 > direct = 100 -> over_traced + abort.
  fp_uncons <- whep::compute_footprint(
    z_mat = io$Z[[1L]],
    x_vec = io$X[[1L]],
    y_mat = y_mat,
    extensions = ext,
    labels = io$labels[[1L]],
    fd_labels = fd_labs,
    conserve_extensions = FALSE
  )
  testthat::expect_true(all(fp_uncons$value > 0))
  testthat::expect_false("stock_addition" %in% fp_uncons$target_fd)
  testthat::expect_equal(sum(fp_uncons$value), 120, tolerance = 1e-6)

  rep_uncons <- whep::check_footprint_conservation(
    fp_uncons,
    extensions = ext,
    labels = io$labels[[1L]],
    x_vec = io$X[[1L]]
  )
  testthat::expect_equal(rep_uncons$status, "over_traced")
  testthat::expect_equal(rep_uncons$discrepancy, 20, tolerance = 1e-6)
  testthat::expect_error(
    whep::assert_footprint_invariants(
      fp_uncons,
      extensions = ext,
      labels = io$labels[[1L]],
      x_vec = io$X[[1L]]
    ),
    "over-traces"
  )

  # With conserve_extensions = TRUE (default): positive food flow is rescaled
  # down from 120 to 100, so conservation reports "ok" and invariants pass.
  fp_cons <- whep::compute_footprint(
    z_mat = io$Z[[1L]],
    x_vec = io$X[[1L]],
    y_mat = y_mat,
    extensions = ext,
    labels = io$labels[[1L]],
    fd_labels = fd_labs,
    conserve_extensions = TRUE
  )
  testthat::expect_true(all(fp_cons$value > 0))
  testthat::expect_false("stock_addition" %in% fp_cons$target_fd)
  testthat::expect_equal(sum(fp_cons$value), 100, tolerance = 1e-6)

  rep_cons <- whep::check_footprint_conservation(
    fp_cons,
    extensions = ext,
    labels = io$labels[[1L]],
    x_vec = io$X[[1L]]
  )
  testthat::expect_equal(rep_cons$status, "ok")
  sum_cons <- whep::assert_footprint_invariants(
    fp_cons,
    extensions = ext,
    labels = io$labels[[1L]],
    x_vec = io$X[[1L]]
  )
  testthat::expect_equal(sum_cons$n_over_traced, 0L)
})

testthat::test_that("R/conservation.R behavior on signed negative footprint rows is pinned", {
  labels_1 <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    item_cbs_code = 2511L
  )

  # Case 1: Positive food (+120) + negative stock credit (-20) nets to direct (100).
  # check_footprint_conservation() sums with sign and passes silently without
  # flagging the negative flow row.
  fp_net_ok <- tibble::tibble(
    origin_polity_code = c("ESP-1800-2025", "ESP-1800-2025"),
    origin_item = c(2511L, 2511L),
    target_fd = c("food", "stock_addition"),
    value = c(120, -20)
  )
  rep_ok <- whep::check_footprint_conservation(
    fp_net_ok,
    extensions = 100,
    labels = labels_1,
    x_vec = 100
  )
  testthat::expect_equal(rep_ok$embodied, 100)
  testthat::expect_equal(rep_ok$status, "ok")
  sum_ok <- whep::assert_footprint_invariants(
    fp_net_ok,
    extensions = 100,
    labels = labels_1,
    x_vec = 100
  )
  testthat::expect_equal(sum_ok$n_flagged, 0L)

  # Case 2: Net embodied is negative (-30) while direct > 0 (100).
  # Classified as "dropped" (no separate negative status) with rel_discrepancy = -1.3;
  # assert_footprint_invariants() aborts with >100% loss.
  fp_net_neg <- tibble::tibble(
    origin_polity_code = c("ESP-1800-2025", "ESP-1800-2025"),
    origin_item = c(2511L, 2511L),
    value = c(50, -80)
  )
  rep_neg <- whep::check_footprint_conservation(
    fp_net_neg,
    extensions = 100,
    labels = labels_1,
    x_vec = 100
  )
  testthat::expect_equal(rep_neg$embodied, -30)
  testthat::expect_equal(rep_neg$status, "dropped")
  testthat::expect_equal(rep_neg$rel_discrepancy, -1.3)
  testthat::expect_error(
    whep::assert_footprint_invariants(
      fp_net_neg,
      extensions = 100,
      labels = labels_1,
      x_vec = 100
    ),
    "loses 130%"
  )

  # Case 3: Negative embodied (-20) on a zero-direct sector alongside an ok sector.
  # direct <= 0 branch classifies the sector as "ok", yet summarise_conservation()
  # subtracts -20 from total_embodied, turning global_rel_discrepancy negative.
  labels_2 <- tibble::tibble(
    polity_code = c("ESP-1800-2025", "FRA-1871-2025"),
    item_cbs_code = c(2511L, 2511L)
  )
  fp_zero_dir <- tibble::tibble(
    origin_polity_code = c("ESP-1800-2025", "FRA-1871-2025"),
    origin_item = c(2511L, 2511L),
    value = c(1000, -20)
  )
  rep_zd <- whep::check_footprint_conservation(
    fp_zero_dir,
    extensions = c(1000, 0),
    labels = labels_2,
    x_vec = c(1000, 0)
  )
  testthat::expect_true(all(rep_zd$status == "ok"))
  sum_zd <- whep::summarise_conservation(rep_zd)
  testthat::expect_equal(sum_zd$total_direct, 1000)
  testthat::expect_equal(sum_zd$total_embodied, 980)
  testthat::expect_equal(sum_zd$global_rel_discrepancy, -0.02)
})

# Edge cases and validation aborts ---------------------------------------------

testthat::test_that("empty stock_panel returns typed empty tables with matching schema", {
  empty <- .fsv_closed_cycle_panel()[0L, , drop = FALSE]
  non_empty <- whep::diagnose_stock_vintage_footprint(.fsv_closed_cycle_panel())
  res <- whep::diagnose_stock_vintage_footprint(
    empty,
    method = "weighted_avg",
    initial_intensity = "withdrawal_year"
  )

  testthat::expect_identical(names(res$series), names(non_empty$series))
  testthat::expect_identical(names(res$by_item), names(non_empty$by_item))
  testthat::expect_identical(names(res$summary), names(non_empty$summary))
  testthat::expect_identical(
    names(res$negative_fd),
    names(non_empty$negative_fd)
  )
  testthat::expect_equal(nrow(res$series), 0L)
  testthat::expect_equal(nrow(res$by_item), 0L)
  testthat::expect_equal(nrow(res$negative_fd), 0L)
  testthat::expect_equal(nrow(res$summary), 1L)
  testthat::expect_equal(res$summary$n_rows, 0L)
  testthat::expect_equal(res$summary$method, "weighted_avg")
  testthat::expect_equal(res$summary$initial_intensity, "withdrawal_year")
})

testthat::test_that("invalid arguments and malformed panels abort with typed classes", {
  base <- .fsv_closed_cycle_panel()

  testthat::expect_error(
    whep::diagnose_stock_vintage_footprint(list(a = 1)),
    class = "whep_fsv_invalid_arg"
  )
  testthat::expect_error(
    whep::diagnose_stock_vintage_footprint(base[, c("polity_code", "year")]),
    class = "whep_fsv_missing_cols"
  )
  testthat::expect_error(
    whep::diagnose_stock_vintage_footprint(base, method = "lifo"),
    regexp = "must be one of",
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::diagnose_stock_vintage_footprint(
      base,
      initial_intensity = "zero"
    ),
    regexp = "must be one of",
    class = "rlang_error"
  )

  bad_pol <- base
  bad_pol$polity_code[1L] <- NA_character_
  testthat::expect_error(
    whep::diagnose_stock_vintage_footprint(bad_pol),
    class = "whep_fsv_invalid_value"
  )

  bad_yr <- base
  bad_yr$year <- c(2015.5, 2018)
  testthat::expect_error(
    whep::diagnose_stock_vintage_footprint(bad_yr),
    class = "whep_fsv_invalid_value"
  )

  bad_neg <- base
  bad_neg$stock_withdrawal[1L] <- -1
  testthat::expect_error(
    whep::diagnose_stock_vintage_footprint(bad_neg),
    class = "whep_fsv_invalid_value"
  )

  bad_na <- base
  bad_na$unit_intensity[2L] <- NA_real_
  testthat::expect_error(
    whep::diagnose_stock_vintage_footprint(bad_na),
    class = "whep_fsv_invalid_value"
  )

  bad_tfp <- base
  bad_tfp$total_footprint_current <- c(100, Inf)
  testthat::expect_error(
    whep::diagnose_stock_vintage_footprint(bad_tfp),
    class = "whep_fsv_invalid_value"
  )

  dup <- dplyr::bind_rows(base, base[1L, , drop = FALSE])
  testthat::expect_error(
    whep::diagnose_stock_vintage_footprint(dup),
    class = "whep_fsv_duplicate_key"
  )
})


testthat::test_that("vectorized stock vintage handles variable lengths and carries restricted access", {
  panel <- tibble::tribble(
    ~polity_code,    ~item_cbs_code, ~year, ~stock_addition, ~stock_withdrawal, ~unit_intensity, ~other_fd,
    "FRA-1919-2025", 2514L,          2015L, 30,              0,                 0.40,            100,
    "ESP-1800-2025", 2511L,          2017L, 0,               25,                0.30,            120,
    "ESP-1800-2025", 2511L,          2015L, 10,              0,                 0.50,            80,
    "ESP-1800-2025", 2511L,          2016L, 10,              4,                 0.60,            90,
    "DEU-1990-2025", 2511L,          2015L, 0,               15,                0.20,            10
  )

  for (m in c("fifo", "weighted_avg")) {
    for (ini in c("first_year", "withdrawal_year")) {
      res <- whep::diagnose_stock_vintage_footprint(
        panel,
        method = m,
        initial_intensity = ini
      )
      testthat::expect_equal(
        res$summary$conservation_residual,
        0,
        tolerance = 1e-12
      )
      testthat::expect_true(all(
        abs(res$by_item$conservation_residual) <= 1e-12
      ))
      for (nm in names(res)) {
        testthat::expect_null(attr(res[[nm]], ".internal.selfref"))
        testthat::expect_identical(whep::whep_data_access(res[[nm]]), "unknown")
      }
    }
  }

  r_panel <- whep::whep_carry_access(
    dplyr::mutate(panel, data_access = "restricted")
  ) |>
    dplyr::select(-"data_access")
  r_res <- whep::diagnose_stock_vintage_footprint(r_panel, method = "fifo")
  for (nm in names(r_res)) {
    testthat::expect_s3_class(r_res[[nm]], "whep_restricted_tbl")
    testthat::expect_identical(
      whep::whep_data_access(r_res[[nm]]),
      "restricted"
    )
    testthat::expect_null(attr(r_res[[nm]], ".internal.selfref"))
  }

  r_empty <- whep::diagnose_stock_vintage_footprint(
    r_panel[0L, , drop = FALSE],
    method = "weighted_avg"
  )
  for (nm in names(r_empty)) {
    testthat::expect_s3_class(r_empty[[nm]], "whep_restricted_tbl")
    testthat::expect_identical(
      whep::whep_data_access(r_empty[[nm]]),
      "restricted"
    )
  }
})
