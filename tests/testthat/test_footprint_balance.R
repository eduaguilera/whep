# A two-polity, one-item economy: ESP produces 100 t using
# 50 ha and exports 40 t to FRA.
.balance_inputs <- function() {
  list(
    production = tibble::tibble(
      polity_code = c("ESP-1800-2025", "FRA-1919-2025"),
      item_cbs_code = c(10L, 10L),
      value = c(100, 0)
    ),
    trade = tibble::tibble(
      polity_code = "ESP-1800-2025",
      partner_polity_code = "FRA-1919-2025",
      item_cbs_code = 10L,
      value = 40
    ),
    extension = tibble::tibble(
      polity_code = c("ESP-1800-2025", "FRA-1919-2025"),
      item_cbs_code = c(10L, 10L),
      value = c(50, 0)
    )
  )
}

testthat::test_that("land balance conserves direct land across consumers", {
  testthat::skip_if_not_installed("pointblank")
  inp <- .balance_inputs()
  fp <- whep::compute_footprint_balance(
    inp$production,
    inp$trade,
    inp$extension
  )

  fp |>
    pointblank::expect_col_exists(
      c("polity_code", "item_cbs_code", "value", "method")
    )
  testthat::expect_false("area_code" %in% names(fp))
  # Importer FRA gets 40 t * 0.5 ha/t = 20 ha; producer ESP keeps 60 t
  # * 0.5 = 30 ha. Total embodied equals the 50 ha of direct land.
  by_pol <- fp |> dplyr::arrange(polity_code)
  testthat::expect_equal(by_pol$value, c(30, 20))
  testthat::expect_equal(sum(fp$value), 50)
  testthat::expect_true(all(fp$method == "land_balance"))
})

testthat::test_that("land balance returns empty tibble for no data", {
  empty <- whep::compute_footprint_balance(
    tibble::tibble(
      polity_code = character(),
      item_cbs_code = integer(),
      value = numeric()
    ),
    tibble::tibble(
      polity_code = character(),
      partner_polity_code = character(),
      item_cbs_code = integer(),
      value = numeric()
    ),
    tibble::tibble(
      polity_code = character(),
      item_cbs_code = integer(),
      value = numeric()
    )
  )
  testthat::expect_equal(nrow(empty), 0)
})

testthat::test_that("land balance validates inputs", {
  testthat::expect_error(
    whep::compute_footprint_balance(
      tibble::tibble(polity_code = "ESP-1800-2025"),
      tibble::tibble(
        polity_code = "ESP-1800-2025",
        partner_polity_code = "FRA-1919-2025",
        item_cbs_code = 1L,
        value = 1
      ),
      tibble::tibble(
        polity_code = "ESP-1800-2025",
        item_cbs_code = 1L,
        value = 1
      )
    ),
    "missing column"
  )
})

testthat::test_that("balance surfaces extension land without prod/trade", {
  inp <- .balance_inputs()
  # SDN has 100 ha of land for item 99 but no production and no
  # trade of it: the balance cannot route it and used to drop it silently.
  ext <- dplyr::bind_rows(
    inp$extension,
    tibble::tibble(
      polity_code = "SDN-2011-2025",
      item_cbs_code = 99L,
      value = 100
    )
  )
  testthat::expect_warning(
    fp <- whep::compute_footprint_balance(inp$production, inp$trade, ext),
    "no production or trade support"
  )
  # The supported item keeps all its direct land (30 + 20 = 50 ha) and
  # the unsupported land is not silently folded into another item.
  testthat::expect_false(99L %in% fp$item_cbs_code)
  testthat::expect_equal(sort(fp$value), c(20, 30))
  testthat::expect_equal(sum(dplyr::filter(fp, item_cbs_code == 10L)$value), 50)
})

testthat::test_that("balance names an unallocated (NA item) land record", {
  inp <- .balance_inputs()
  # The arable-fallow extension, under its unallocated treatment, carries FAO
  # land no crop can be named for on an NA item (whep#1026). The balance cannot
  # route it, so it must be reported, not quietly dropped when items are sorted.
  ext <- dplyr::bind_rows(
    inp$extension,
    tibble::tibble(
      polity_code = "SDN-2011-2025",
      item_cbs_code = NA_integer_,
      value = 500
    )
  )
  testthat::expect_warning(
    fp <- whep::compute_footprint_balance(inp$production, inp$trade, ext),
    "NA"
  )
  testthat::expect_false(any(is.na(fp$item_cbs_code)))
  testthat::expect_equal(sort(fp$value), c(20, 30))
})

testthat::test_that("balance aborts on NA extension rather than wiping item", {
  inp <- .balance_inputs()
  # A single NA land value used to make solve() return an all-NA vector,
  # silently erasing item 10 for every country. It must abort loudly.
  ext <- inp$extension
  ext$value[1] <- NA_real_
  testthat::expect_error(
    whep::compute_footprint_balance(inp$production, inp$trade, ext),
    "finite"
  )
})

testthat::test_that("compare_footprint_methods reports differences", {
  testthat::skip_if_not_installed("pointblank")
  a <- tibble::tibble(
    polity_code = c("ESP-1800-2025", "FRA-1919-2025"),
    item_cbs_code = c(10L, 10L),
    value = c(30, 20)
  )
  b <- tibble::tibble(
    polity_code = c("ESP-1800-2025", "FRA-1919-2025"),
    item_cbs_code = c(10L, 10L),
    value = c(25, 20)
  )
  cmp <- whep::compare_footprint_methods(a, b)

  cmp |>
    pointblank::expect_col_exists(
      c("polity_code", "value_a", "value_b", "abs_diff", "rel_diff")
    )
  top <- cmp |> dplyr::slice(1)
  testthat::expect_equal(top$polity_code, "ESP-1800-2025")
  testthat::expect_equal(top$abs_diff, 5)
})

testthat::test_that("compare handles items present in only one method", {
  a <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    item_cbs_code = 10L,
    value = 30
  )
  b <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    item_cbs_code = 99L,
    value = 12
  )
  cmp <- whep::compare_footprint_methods(a, b)

  testthat::expect_equal(nrow(cmp), 2)
  testthat::expect_equal(sum(cmp$value_a), 30)
  testthat::expect_equal(sum(cmp$value_b), 12)
})

testthat::test_that("compare keeps a missing cell at zero", {
  a <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    item_cbs_code = 10L,
    value = 30
  )
  b <- tibble::tibble(
    polity_code = "FRA-1919-2025",
    item_cbs_code = 10L,
    value = 12
  )
  cmp <- whep::compare_footprint_methods(a, b)

  missing_b <- cmp |> dplyr::filter(polity_code == "ESP-1800-2025")
  testthat::expect_equal(missing_b$value_b, 0)
  testthat::expect_equal(missing_b$abs_diff, 30)
})

testthat::test_that("compare does not turn an NA value into zero", {
  a <- tibble::tibble(
    polity_code = c("ESP-1800-2025", "FRA-1919-2025"),
    item_cbs_code = c(10L, 10L),
    value = c(NA_real_, 20)
  )
  b <- tibble::tibble(
    polity_code = c("ESP-1800-2025", "FRA-1919-2025"),
    item_cbs_code = c(10L, 10L),
    value = c(25, 20)
  )
  cmp <- whep::compare_footprint_methods(a, b)

  na_cell <- cmp |> dplyr::filter(polity_code == "ESP-1800-2025")
  testthat::expect_true(is.na(na_cell$value_a))
  testthat::expect_true(is.na(na_cell$abs_diff))
  testthat::expect_true(is.na(na_cell$rel_diff))
  testthat::expect_equal(na_cell$value_b, 25)
})

# melt_bilateral_trade ------------------------------------------------

testthat::test_that("melt_bilateral_trade melts items and drops self-trade", {
  testthat::skip_if_not_installed("pointblank")
  pols <- c("ESP-1800-2025", "FRA-1919-2025")
  m1 <- matrix(
    c(0, 40, 5, 0),
    nrow = 2,
    dimnames = list(pols, pols)
  )
  m2 <- matrix(
    c(0, 0, 7, 0),
    nrow = 2,
    dimnames = list(pols, pols)
  )
  bt <- tibble::tibble(
    year = c(2010L, 2010L),
    item_cbs_code = c(10L, 20L),
    bilateral_trade = list(m1, m2)
  )
  out <- whep::melt_bilateral_trade(bt)

  out |>
    pointblank::expect_col_exists(
      c("year", "polity_code", "partner_polity_code", "item_cbs_code", "value")
    )
  testthat::expect_equal(nrow(out), 3)
  testthat::expect_true(all(out$polity_code != out$partner_polity_code))
  testthat::expect_setequal(out$value, c(40, 5, 7))
})

testthat::test_that("melt_bilateral_trade requires the matrix columns", {
  testthat::expect_error(
    whep::melt_bilateral_trade(tibble::tibble(year = 2010L)),
    "missing column"
  )
})

# build_land_balance_footprint ----------------------------------------

testthat::test_that("build_land_balance_footprint uses injected inputs", {
  inp <- .balance_inputs()
  out <- whep::build_land_balance_footprint(
    2010,
    production = inp$production,
    trade = inp$trade,
    extension = inp$extension
  )

  by_pol <- dplyr::arrange(out, polity_code)
  testthat::expect_equal(by_pol$value, c(30, 20))
  testthat::expect_true(all(out$method == "land_balance"))
})

testthat::test_that("build_land_balance_footprint example has output schema", {
  testthat::skip_if_not_installed("pointblank")
  ex <- whep::build_land_balance_footprint(example = TRUE)

  ex |>
    pointblank::expect_col_exists(
      c("polity_code", "item_cbs_code", "value", "method")
    )
  testthat::expect_true(all(ex$method == "land_balance"))
})

testthat::test_that("build_land_balance_footprint validates year", {
  inp <- .balance_inputs()
  testthat::expect_error(
    whep::build_land_balance_footprint(
      "nope",
      production = inp$production,
      trade = inp$trade,
      extension = inp$extension
    ),
    "single number"
  )
})

testthat::test_that("the land-balance crop side pins its netting basis", {
  # Modelled CBS 3002 covers 26 EU polities over 2001-2019 only (whep#937), so
  # the basis is a decision; it must not move with the crop extension default.
  seen <- NULL
  testthat::local_mocked_bindings(
    build_grassland_land_extension = function(...) {
      tibble::tibble(
        polity_code = "ARM-1991-2025",
        year = 2019L,
        item_cbs_code = 3002L,
        impact_u = 5
      )
    },
    build_fao_arable_fallow_extension = function(...) {
      seen <<- list(...)
      tibble::tibble(
        year = 2019L,
        polity_code = "ARM-1991-2025",
        item_cbs_code = 2511L,
        impact_u = 10
      )
    }
  )
  ext <- whep:::.land_balance_extension(2019L)
  testthat::expect_identical(seen$temp_grassland_basis, "modelled")
  testthat::expect_identical(seen$unsupported_target, "unallocated")
  testthat::expect_true("polity_code" %in% names(ext))
  testthat::expect_false("area_code" %in% names(ext))
  testthat::expect_setequal(ext$item_cbs_code, c(2511L, 3002L))
})

testthat::test_that("polity-native balance, trade melt, and comparison conserve land", {
  prod <- tibble::tibble(
    polity_code = c("ESP-1800-2025", "SDN-2011-2025"),
    item_cbs_code = c(2511L, 2511L),
    value = c(100, 0)
  )
  m <- matrix(
    c(0, 0, 40, 0),
    nrow = 2,
    dimnames = list(
      c("ESP-1800-2025", "SDN-2011-2025"),
      c("ESP-1800-2025", "SDN-2011-2025")
    )
  )
  bt_long <- whep::melt_bilateral_trade(tibble::tibble(
    year = 2015L,
    item_cbs_code = 2511L,
    bilateral_trade = list(m)
  ))
  testthat::expect_true(all(
    c("polity_code", "partner_polity_code") %in% names(bt_long)
  ))
  ext <- tibble::tibble(
    polity_code = c("ESP-1800-2025", "SDN-2011-2025"),
    item_cbs_code = c(2511L, 2511L),
    value = c(50, 0)
  )

  fp <- whep::compute_footprint_balance(prod, bt_long, ext)
  testthat::expect_false("area_code" %in% names(fp))
  testthat::expect_equal(sum(fp$value), 50, tolerance = 1e-6)
  testthat::expect_equal(
    fp$value[match(c("ESP-1800-2025", "SDN-2011-2025"), fp$polity_code)],
    c(30, 20),
    tolerance = 1e-6
  )

  cmp <- whep::compare_footprint_methods(
    fp,
    dplyr::mutate(fp, value = .data$value - c(5, 0))
  )
  testthat::expect_true("polity_code" %in% names(cmp))
  testthat::expect_equal(cmp$abs_diff[1], 5)

  # from_polity_code / to_polity_code trade schema is accepted natively
  trade_ft <- tibble::tibble(
    from_polity_code = "ESP-1800-2025",
    to_polity_code = "SDN-2011-2025",
    item_cbs_code = 2511L,
    value = 40
  )
  fp_ft <- whep::compute_footprint_balance(prod, trade_ft, ext)
  testthat::expect_equal(fp_ft, fp)

  # Pure polity_code orphan land warning
  ext_orphan <- dplyr::bind_rows(
    ext,
    tibble::tibble(
      polity_code = "SSD-2011-2025",
      item_cbs_code = 2513L,
      value = 25
    )
  )
  testthat::expect_warning(
    fp_orphan <- whep::compute_footprint_balance(prod, bt_long, ext_orphan),
    "no production or trade support"
  )
  testthat::expect_equal(sum(fp_orphan$value), 50, tolerance = 1e-6)
})

testthat::test_that("footprint_balance preserves caller dt immutability, provenance, NA keys, and empty melts", {
  tag <- whep::whep_carry_access(
    tibble::tibble(x = 1, data_access = "restricted")
  )
  prod_dt <- data.table::data.table(
    polity_code = c("ESP-1800-2025", "ESP-1800-2025", "FRA-1919-2025"),
    item_cbs_code = c(10L, 10L, 10L),
    value = c(60, 40, 0)
  )
  trade_dt <- data.table::data.table(
    polity_code = c("ESP-1800-2025", "ESP-1800-2025"),
    partner_polity_code = c("FRA-1919-2025", "FRA-1919-2025"),
    item_cbs_code = c(10L, 10L),
    value = c(25, 15)
  )
  ext_dt <- data.table::data.table(
    polity_code = c("ESP-1800-2025", "FRA-1919-2025"),
    item_cbs_code = c(10L, 10L),
    value = c(50, 0)
  )
  prod_snap <- data.table::copy(prod_dt)
  trade_snap <- data.table::copy(trade_dt)
  ext_snap <- data.table::copy(ext_dt)

  r_prod <- whep::whep_carry_access(prod_dt, tag)
  fp <- whep::compute_footprint_balance(r_prod, trade_dt, ext_dt)

  testthat::expect_identical(prod_dt, prod_snap)
  testthat::expect_identical(trade_dt, trade_snap)
  testthat::expect_identical(ext_dt, ext_snap)
  testthat::expect_true(inherits(fp, "whep_restricted_tbl"))
  testthat::expect_null(attr(fp, ".internal.selfref"))
  testthat::expect_equal(sort(fp$value), c(20, 30))

  # compare_footprint_methods propagates provenance & handles empty/NA keys
  cmp <- whep::compare_footprint_methods(fp, fp)
  testthat::expect_true(inherits(cmp, "whep_restricted_tbl"))
  testthat::expect_null(attr(cmp, ".internal.selfref"))
  testthat::expect_equal(cmp$abs_diff, c(0, 0))

  empty_cmp <- whep::compare_footprint_methods(fp[0L, ], fp[0L, ])
  testthat::expect_identical(nrow(empty_cmp), 0L)
  testthat::expect_true(inherits(empty_cmp, "whep_restricted_tbl"))

  # melt_bilateral_trade handles all-zero matrices and propagates provenance
  m0 <- matrix(0, 2, 2, dimnames = list(c("A", "B"), c("A", "B")))
  bt_zero <- whep::whep_carry_access(
    tibble::tibble(
      year = 2010L,
      item_cbs_code = 10L,
      bilateral_trade = list(m0)
    ),
    tag
  )
  melted_zero <- whep::melt_bilateral_trade(bt_zero)
  testthat::expect_identical(nrow(melted_zero), 0L)
  testthat::expect_identical(
    names(melted_zero),
    c("year", "polity_code", "partner_polity_code", "item_cbs_code", "value")
  )
  testthat::expect_true(inherits(melted_zero, "whep_restricted_tbl"))
  testthat::expect_null(attr(melted_zero, ".internal.selfref"))

  # .land_balance_trade filters target year before melting
  pols <- c("ESP-1800-2025", "FRA-1919-2025")
  m_ok <- matrix(c(0, 0, 12, 0), nrow = 2, dimnames = list(pols, pols))
  m_other <- matrix(c(0, 0, 99, 0), nrow = 2, dimnames = list(pols, pols))
  bt_multi <- tibble::tibble(
    year = c(2010L, 2015L),
    item_cbs_code = c(10L, 10L),
    bilateral_trade = list(m_other, m_ok)
  )
  tr_2015 <- testthat::with_mocked_bindings(
    get_bilateral_trade = function() bt_multi,
    .package = "whep",
    whep:::.land_balance_trade(2015L)
  )
  testthat::expect_identical(nrow(tr_2015), 1L)
  testthat::expect_equal(tr_2015$value, 12)
})

testthat::test_that("land balance solves multi-hop transit, mixed supply pools, cycles, self-trade, and zero-trade", {
  # 1) 3-polity transit chain: A -> B -> C (B produces 0, re-exports half)
  prod_chain <- tibble::tribble(
    ~polity_code,    ~item_cbs_code, ~value,
    "ESP-1800-2025", 10L,            100,
    "FRA-1919-2025", 10L,            0,
    "DEU-1990-2025", 10L,            0
  )
  trade_chain <- tibble::tribble(
    ~polity_code,    ~partner_polity_code, ~item_cbs_code, ~value,
    "ESP-1800-2025", "FRA-1919-2025",      10L,            40,
    "FRA-1919-2025", "DEU-1990-2025",      10L,            20
  )
  ext_chain <- tibble::tribble(
    ~polity_code,    ~item_cbs_code, ~value,
    "ESP-1800-2025", 10L,            50
  )
  fp_chain <- whep::compute_footprint_balance(
    prod_chain,
    trade_chain,
    ext_chain
  )
  vals_chain <- fp_chain$value[match(
    c("ESP-1800-2025", "FRA-1919-2025", "DEU-1990-2025"),
    fp_chain$polity_code
  )]
  testthat::expect_equal(vals_chain, c(30, 10, 10), tolerance = 1e-12)
  testthat::expect_equal(sum(fp_chain$value), 50, tolerance = 1e-12)

  # 2) Mixed domestic + imported supply pool (blended intensity s_B = 0.75)
  prod_mix <- tibble::tribble(
    ~polity_code,    ~item_cbs_code, ~value,
    "ESP-1800-2025", 10L,            100,
    "FRA-1919-2025", 10L,            50
  )
  trade_mix <- tibble::tribble(
    ~polity_code,    ~partner_polity_code, ~item_cbs_code, ~value,
    "ESP-1800-2025", "FRA-1919-2025",      10L,            50,
    "FRA-1919-2025", "DEU-1990-2025",      10L,            20
  )
  ext_mix <- tibble::tribble(
    ~polity_code,    ~item_cbs_code, ~value,
    "ESP-1800-2025", 10L,            100,
    "FRA-1919-2025", 10L,            25
  )
  fp_mix <- whep::compute_footprint_balance(prod_mix, trade_mix, ext_mix)
  vals_mix <- fp_mix$value[match(
    c("ESP-1800-2025", "FRA-1919-2025", "DEU-1990-2025"),
    fp_mix$polity_code
  )]
  testthat::expect_equal(vals_mix, c(50, 60, 15), tolerance = 1e-12)
  testthat::expect_equal(sum(fp_mix$value), 125, tolerance = 1e-12)

  # 3) Bilateral trade cycle A <-> B: s_A = 11/9, s_B = 16/9, exact sum = 300
  prod_cyc <- tibble::tribble(
    ~polity_code,    ~item_cbs_code, ~value,
    "ESP-1800-2025", 10L,            100,
    "FRA-1919-2025", 10L,            100
  )
  trade_cyc <- tibble::tribble(
    ~polity_code,    ~partner_polity_code, ~item_cbs_code, ~value,
    "ESP-1800-2025", "FRA-1919-2025",      10L,            40,
    "FRA-1919-2025", "ESP-1800-2025",      10L,            40
  )
  ext_cyc <- tibble::tribble(
    ~polity_code,    ~item_cbs_code, ~value,
    "ESP-1800-2025", 10L,            100,
    "FRA-1919-2025", 10L,            200
  )
  fp_cyc <- whep::compute_footprint_balance(prod_cyc, trade_cyc, ext_cyc)
  vals_cyc <- fp_cyc$value[match(
    c("ESP-1800-2025", "FRA-1919-2025"),
    fp_cyc$polity_code
  )]
  testthat::expect_equal(
    vals_cyc,
    c(100 * 11 / 9, 100 * 16 / 9),
    tolerance = 1e-11
  )
  testthat::expect_equal(sum(fp_cyc$value), 300, tolerance = 1e-11)

  # 4) Self-trade with positive production cancels cleanly
  trade_self <- tibble::tribble(
    ~polity_code,    ~partner_polity_code, ~item_cbs_code, ~value,
    "ESP-1800-2025", "ESP-1800-2025",      10L,            40
  )
  fp_self <- whep::compute_footprint_balance(
    prod_chain[1L, ],
    trade_self,
    ext_chain
  )
  testthat::expect_equal(fp_self$value, 50, tolerance = 1e-12)

  # 5) Zero-trade fast path returns domestic direct land unchanged
  empty_trade <- trade_chain[0L, ]
  fp_notrade <- whep::compute_footprint_balance(prod_cyc, empty_trade, ext_cyc)
  vals_nt <- fp_notrade$value[match(
    c("ESP-1800-2025", "FRA-1919-2025"),
    fp_notrade$polity_code
  )]
  testthat::expect_equal(vals_nt, c(100, 200), tolerance = 1e-12)

  # 6) Singular zero-production pure re-export cycle hits regularization cleanly
  prod_zero <- tibble::tribble(
    ~polity_code,    ~item_cbs_code, ~value,
    "ESP-1800-2025", 10L,            0,
    "FRA-1919-2025", 10L,            0
  )
  ext_zero <- tibble::tribble(
    ~polity_code,    ~item_cbs_code, ~value,
    "ESP-1800-2025", 10L,            0,
    "FRA-1919-2025", 10L,            0
  )
  fp_sing <- whep::compute_footprint_balance(prod_zero, trade_cyc, ext_zero)
  testthat::expect_identical(nrow(fp_sing), 0L)
})

testthat::test_that("land balance conserves per-item multi-item land, sums duplicates, and rejects bad inputs", {
  prod <- tibble::tribble(
    ~polity_code,    ~item_cbs_code, ~value,
    "ESP-1800-2025", 10L,            60,
    "ESP-1800-2025", 10L,            40,
    "FRA-1919-2025", 20L,            80,
    "ESP-1800-2025", 30L,            50
  )
  trade <- tibble::tribble(
    ~polity_code,    ~partner_polity_code, ~item_cbs_code, ~value,
    "ESP-1800-2025", "FRA-1919-2025",      10L,            25,
    "ESP-1800-2025", "FRA-1919-2025",      10L,            15,
    "FRA-1919-2025", "ESP-1800-2025",      20L,            20
  )
  ext <- tibble::tribble(
    ~polity_code,    ~item_cbs_code, ~value,
    "ESP-1800-2025", 10L,            30,
    "ESP-1800-2025", 10L,            20,
    "FRA-1919-2025", 20L,            40,
    "ESP-1800-2025", 30L,            0
  )

  fp <- whep::compute_footprint_balance(prod, trade, ext)
  testthat::expect_false(30L %in% fp$item_cbs_code)
  by_item <- fp |>
    dplyr::summarise(total = sum(.data$value), .by = "item_cbs_code") |>
    dplyr::arrange(.data$item_cbs_code)
  testthat::expect_identical(by_item$item_cbs_code, c(10L, 20L))
  testthat::expect_equal(by_item$total, c(50, 40), tolerance = 1e-12)

  # All-zero non-empty inputs and all-NA polity inputs return empty with access
  tag <- whep::whep_carry_access(
    tibble::tibble(x = 1, data_access = "restricted")
  )
  z_prod <- whep::whep_carry_access(
    tibble::tibble(
      polity_code = "ESP-1800-2025",
      item_cbs_code = 10L,
      value = 0
    ),
    tag
  )
  z_tr <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    partner_polity_code = "FRA-1919-2025",
    item_cbs_code = 10L,
    value = 0
  )
  z_ext <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    item_cbs_code = 10L,
    value = 0
  )
  fp_z <- whep::compute_footprint_balance(z_prod, z_tr, z_ext)
  testthat::expect_identical(nrow(fp_z), 0L)
  testthat::expect_true(inherits(fp_z, "whep_restricted_tbl"))

  na_pol_prod <- tibble::tibble(
    polity_code = NA_character_,
    item_cbs_code = 10L,
    value = 10
  )
  testthat::expect_error(
    whep::compute_footprint_balance(
      na_pol_prod,
      z_tr[0L, ],
      z_ext[0L, ]
    ),
    class = "whep_missing_polity_key"
  )

  na_pol_tr <- tibble::tibble(
    polity_code = NA_character_,
    partner_polity_code = NA_character_,
    item_cbs_code = 10L,
    value = 10
  )
  fp_na_tr <- whep::compute_footprint_balance(
    z_prod[0L, ],
    na_pol_tr,
    z_ext[0L, ]
  )
  testthat::expect_identical(nrow(fp_na_tr), 0L)

  # Validation aborts: non-data.frame, missing trade cols, non-finite prod/trade
  inp <- .balance_inputs()
  testthat::expect_error(
    whep::compute_footprint_balance(list(), inp$trade, inp$extension),
    "data frame"
  )
  testthat::expect_error(
    whep::compute_footprint_balance(inp$production, list(), inp$extension),
    "data frame"
  )
  testthat::expect_error(
    whep::compute_footprint_balance(inp$production, inp$trade, list()),
    "data frame"
  )
  bad_prod <- inp$production
  bad_prod$value[[1L]] <- Inf
  testthat::expect_error(
    whep::compute_footprint_balance(bad_prod, inp$trade, inp$extension),
    "finite"
  )
  bad_trade <- inp$trade
  bad_trade$value[[1L]] <- NaN
  testthat::expect_error(
    whep::compute_footprint_balance(inp$production, bad_trade, inp$extension),
    "finite"
  )
  bad_ft <- tibble::tibble(
    from_polity_code = "ESP-1800-2025",
    item_cbs_code = 10L,
    value = 5
  )
  testthat::expect_error(
    whep::compute_footprint_balance(inp$production, bad_ft, inp$extension),
    "missing column"
  )
})

testthat::test_that("compare_footprint_methods satisfies symmetry, duplicate summation, zero/NA rules, and empty-side handling", {
  a <- tibble::tribble(
    ~polity_code,    ~item_cbs_code, ~value,
    "ESP-1800-2025", 10,             15,
    "ESP-1800-2025", 10,             15,
    "FRA-1919-2025", 10,             0,
    "DEU-1990-2025", 10,             NA_real_
  )
  b <- tibble::tribble(
    ~polity_code,    ~item_cbs_code, ~value,
    "ESP-1800-2025", 10L,            20,
    "FRA-1919-2025", 10L,            0,
    "DEU-1990-2025", 10L,            12
  )

  cmp_ab <- whep::compare_footprint_methods(a, b)
  cmp_ba <- whep::compare_footprint_methods(b, a)

  testthat::expect_identical(cmp_ab$polity_code, cmp_ba$polity_code)
  testthat::expect_equal(cmp_ab$abs_diff, cmp_ba$abs_diff, tolerance = 0)
  testthat::expect_equal(cmp_ab$rel_diff, cmp_ba$rel_diff, tolerance = 0)
  testthat::expect_equal(cmp_ab$value_a, cmp_ba$value_b, tolerance = 0)

  # Descending abs_diff with NA sorted last
  testthat::expect_identical(
    cmp_ab$polity_code,
    c("ESP-1800-2025", "FRA-1919-2025", "DEU-1990-2025")
  )
  testthat::expect_equal(cmp_ab$value_a[[1L]], 30)
  testthat::expect_equal(cmp_ab$abs_diff[[1L]], 10)
  testthat::expect_equal(cmp_ab$rel_diff[[1L]], 10 / 30, tolerance = 1e-14)
  testthat::expect_equal(cmp_ab$abs_diff[[2L]], 0)
  testthat::expect_true(is.na(cmp_ab$rel_diff[[2L]]))
  testthat::expect_true(is.na(cmp_ab$abs_diff[[3L]]))

  # Empty method_a vs non-empty method_b
  empty_a <- b[0L, ]
  cmp_one <- whep::compare_footprint_methods(empty_a, b[1L, ])
  testthat::expect_identical(nrow(cmp_one), 1L)
  testthat::expect_equal(cmp_one$value_a, 0)
  testthat::expect_equal(cmp_one$value_b, 20)
  testthat::expect_equal(cmp_one$abs_diff, 20)
  testthat::expect_equal(cmp_one$rel_diff, 1)

  # Validation aborts
  testthat::expect_error(
    whep::compare_footprint_methods(list(), b),
    "data frame"
  )
  testthat::expect_error(
    whep::compare_footprint_methods(a, tibble::tibble(polity_code = "ESP")),
    "missing column"
  )
})

testthat::test_that("melt_bilateral_trade handles empty, diagonal-only, NA, 0x0, and non-matrix entries", {
  tag <- whep::whep_carry_access(
    tibble::tibble(x = 1, data_access = "restricted")
  )
  bt_empty <- whep::whep_carry_access(
    tibble::tibble(
      year = integer(),
      item_cbs_code = integer(),
      bilateral_trade = list()
    ),
    tag
  )
  out_empty <- whep::melt_bilateral_trade(bt_empty)
  testthat::expect_identical(nrow(out_empty), 0L)
  testthat::expect_true(inherits(out_empty, "whep_restricted_tbl"))

  pols <- c("ESP-1800-2025", "FRA-1919-2025")
  m_diag_only <- matrix(c(10, 0, 0, 20), nrow = 2, dimnames = list(pols, pols))
  m_mixed <- matrix(
    c(99, 15, NA_real_, 88),
    nrow = 2,
    dimnames = list(pols, pols)
  )
  df_mat <- as.data.frame(
    matrix(c(0, 0, 7, 0), nrow = 2, dimnames = list(pols, pols))
  )
  m_0x0 <- matrix(numeric(), 0, 0)

  bt_cases <- tibble::tibble(
    year = c(2010L, 2011L, 2012L, 2013L),
    item_cbs_code = c(10L, 20L, 30L, 40L),
    bilateral_trade = list(m_diag_only, m_mixed, df_mat, m_0x0)
  )
  out <- whep::melt_bilateral_trade(bt_cases)
  testthat::expect_identical(nrow(out), 2L)
  testthat::expect_identical(out$year, c(2011L, 2012L))
  testthat::expect_identical(
    out$polity_code,
    c("FRA-1919-2025", "ESP-1800-2025")
  )
  testthat::expect_identical(
    out$partner_polity_code,
    c("ESP-1800-2025", "FRA-1919-2025")
  )
  testthat::expect_equal(out$value, c(15, 7))
})

testthat::test_that("build_land_balance_footprint assembles mocked extension, production, and trade end to end", {
  pols <- c("ESP-1800-2025", "FRA-1919-2025")
  m_crop <- matrix(c(0, 0, 40, 0), nrow = 2, dimnames = list(pols, pols))

  testthat::local_mocked_bindings(
    build_grassland_land_extension = function(source, grassland_metric) {
      tibble::tribble(
        ~year, ~polity_code,    ~item_cbs_code, ~impact_u,
        2015L, "ESP-1800-2025", 3000L,          80,
        2015L, "FRA-1919-2025", 3002L,          30,
        2014L, "ESP-1800-2025", 3000L,          999
      )
    },
    build_fao_arable_fallow_extension = function(
      temporary_grassland,
      temp_grassland_basis,
      unsupported_target
    ) {
      tibble::tribble(
        ~year, ~polity_code,    ~item_cbs_code, ~impact_u,
        2015L, "ESP-1800-2025", 2511L,          50,
        2014L, "ESP-1800-2025", 2511L,          999
      )
    },
    get_primary_production = function() {
      tibble::tribble(
        ~year, ~polity_code,    ~item_cbs_code, ~unit,    ~value,
        2015L, "ESP-1800-2025", 2511L,          "tonnes", 60,
        2015L, "ESP-1800-2025", 2511L,          "tonnes", 40,
        2015L, "ESP-1800-2025", 2511L,          "ha",     999,
        2015L, "ESP-1800-2025", NA_integer_,    "tonnes", 999,
        2015L, "ESP-1800-2025", 3000L,          "tonnes", 999,
        2015L, "ESP-1800-2025", 2511L,          "tonnes", 0,
        2014L, "ESP-1800-2025", 2511L,          "tonnes", 999
      )
    },
    get_bilateral_trade = function() {
      tibble::tibble(
        year = c(2015L, 2014L),
        item_cbs_code = c(2511L, 2511L),
        bilateral_trade = list(m_crop, m_crop)
      )
    }
  )

  # Direct check of .land_balance_production() filters and grass DM derivation
  ext_2015 <- whep:::.land_balance_extension(2015L)
  prod_2015 <- whep:::.land_balance_production(2015L, ext_2015)
  testthat::expect_equal(
    prod_2015$value[prod_2015$item_cbs_code == 2511L],
    100
  )
  testthat::expect_equal(
    prod_2015$value[prod_2015$item_cbs_code == 3000L],
    80 * 2.06,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    prod_2015$value[prod_2015$item_cbs_code == 3002L],
    30 * 2.06,
    tolerance = 1e-12
  )

  # Full end-to-end build_land_balance_footprint() conserves crop + grass land
  fp <- whep::build_land_balance_footprint(2015L)
  testthat::expect_equal(sum(fp$value), 50 + 80 + 30, tolerance = 1e-12)
  crop_fp <- dplyr::filter(fp, .data$item_cbs_code == 2511L) |>
    dplyr::arrange(.data$polity_code)
  testthat::expect_equal(crop_fp$value, c(30, 20), tolerance = 1e-12)
  grass_fp <- dplyr::filter(fp, .data$item_cbs_code %in% c(3000L, 3002L)) |>
    dplyr::arrange(.data$item_cbs_code)
  testthat::expect_equal(grass_fp$value, c(80, 30), tolerance = 1e-12)

  # Additional year validation branches
  testthat::expect_error(
    whep::build_land_balance_footprint(NA_real_),
    "single number"
  )
  testthat::expect_error(
    whep::build_land_balance_footprint(c(2015, 2016)),
    "single number"
  )
})

testthat::test_that("zero-production self-trade does not crash or create land", {
  # Isolated zero-production self-trade previously left a zero diagonal in
  # (D - M) where max(diag) == 0, causing an unhandled LAPACK singular error.
  prod_z <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    item_cbs_code = 10L,
    value = 0
  )
  trade_self <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    partner_polity_code = "ESP-1800-2025",
    item_cbs_code = 10L,
    value = 40
  )
  ext_z <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    item_cbs_code = 10L,
    value = 0
  )
  fp_self_z <- whep::compute_footprint_balance(prod_z, trade_self, ext_z)
  testthat::expect_identical(nrow(fp_self_z), 0L)

  # Self-trade combined with an export from a zero-production polity must not
  # blow up into fantasy land on the importer and must warn about dropped land.
  prod_se <- tibble::tibble(
    polity_code = c("ESP-1800-2025", "FRA-1919-2025"),
    item_cbs_code = c(10L, 10L),
    value = c(0, 0)
  )
  trade_se <- tibble::tribble(
    ~polity_code,    ~partner_polity_code, ~item_cbs_code, ~value,
    "ESP-1800-2025", "ESP-1800-2025",      10L,            40,
    "ESP-1800-2025", "FRA-1919-2025",      10L,            20
  )
  ext_se <- tibble::tibble(
    polity_code = c("ESP-1800-2025", "FRA-1919-2025"),
    item_cbs_code = c(10L, 10L),
    value = c(50, 0)
  )
  testthat::expect_warning(
    fp_se <- whep::compute_footprint_balance(prod_se, trade_se, ext_se),
    "no production or trade support"
  )
  testthat::expect_identical(nrow(fp_se), 0L)

  # Direct helper call with zero-diagonal singular matrix uses finite positive
  # ridge scaled from throughput instead of crashing in solve().
  s_dir <- whep:::.solve_balance_intensity(40, matrix(40, 1L, 1L), 0)
  testthat::expect_equal(s_dir, 0, tolerance = 1e-12)
})

testthat::test_that(".warn_orphan_land warns on zero-prod, exporter-only, self-trade, and NA-polity rows", {
  empty_tr <- tibble::tibble(
    polity_code = character(),
    partner_polity_code = character(),
    item_cbs_code = integer(),
    value = numeric()
  )

  # 1) Zero-production row cannot support positive extension land
  prod_zero <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    item_cbs_code = 10L,
    value = 0
  )
  ext_pos <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    item_cbs_code = 10L,
    value = 50
  )
  testthat::expect_warning(
    fp_zp <- whep::compute_footprint_balance(prod_zero, empty_tr, ext_pos),
    "no production or trade support"
  )
  testthat::expect_identical(nrow(fp_zp), 0L)

  # 2) Exporter-only row contributes to exports, not throughput (p + imports)
  prod_imp <- tibble::tibble(
    polity_code = "FRA-1919-2025",
    item_cbs_code = 10L,
    value = 0
  )
  tr_exp <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    partner_polity_code = "FRA-1919-2025",
    item_cbs_code = 10L,
    value = 40
  )
  testthat::expect_warning(
    fp_eo <- whep::compute_footprint_balance(prod_imp, tr_exp, ext_pos),
    "no production or trade support"
  )
  testthat::expect_identical(nrow(fp_eo), 0L)

  # 3) NA-polity extension row is dropped even if production also has NA polity
  prod_na <- tibble::tibble(
    polity_code = c("ESP-1800-2025", NA_character_),
    item_cbs_code = c(10L, 10L),
    value = c(100, 100)
  )
  ext_na <- tibble::tibble(
    polity_code = c("ESP-1800-2025", NA_character_),
    item_cbs_code = c(10L, 10L),
    value = c(50, 75)
  )
  testthat::expect_warning(
    fp_na <- whep::compute_footprint_balance(prod_na, empty_tr, ext_na),
    "no production or trade support"
  )
  testthat::expect_equal(sum(fp_na$value), 50, tolerance = 1e-12)

  # 4) Self-trade-only row provides zero net throughput and must warn
  tr_self <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    partner_polity_code = "ESP-1800-2025",
    item_cbs_code = 10L,
    value = 40
  )
  testthat::expect_warning(
    fp_st <- whep::compute_footprint_balance(prod_zero, tr_self, ext_pos),
    "no production or trade support"
  )
  testthat::expect_identical(nrow(fp_st), 0L)

  # 5) Positive off-diagonal import supports importer land without warning
  ext_imp <- tibble::tibble(
    polity_code = "FRA-1919-2025",
    item_cbs_code = 10L,
    value = 25
  )
  prod_exp <- tibble::tibble(
    polity_code = c("ESP-1800-2025", "FRA-1919-2025"),
    item_cbs_code = c(10L, 10L),
    value = c(100, 0)
  )
  fp_ok <- testthat::expect_no_warning(
    whep::compute_footprint_balance(prod_exp, tr_exp, ext_imp)
  )
  testthat::expect_equal(sum(fp_ok$value), 25, tolerance = 1e-12)
})

testthat::test_that("build_land_balance_footprint preserves restricted provenance from grassland extension", {
  tag <- whep::whep_carry_access(
    tibble::tibble(x = 1, data_access = "restricted")
  )
  pols <- c("ESP-1800-2025", "FRA-1919-2025")
  m_crop <- matrix(c(0, 0, 40, 0), nrow = 2L, dimnames = list(pols, pols))

  testthat::local_mocked_bindings(
    build_grassland_land_extension = function(source, grassland_metric) {
      whep::whep_carry_access(
        tibble::tribble(
          ~year, ~polity_code,    ~item_cbs_code, ~impact_u,
          2015L, "ESP-1800-2025", 3000L,          80
        ),
        tag
      )
    },
    build_fao_arable_fallow_extension = function(
      temporary_grassland,
      temp_grassland_basis,
      unsupported_target
    ) {
      tibble::tribble(
        ~year, ~polity_code,    ~item_cbs_code, ~impact_u,
        2015L, "ESP-1800-2025", 2511L,          50
      )
    },
    get_primary_production = function() {
      tibble::tribble(
        ~year, ~polity_code,    ~item_cbs_code, ~unit,    ~value,
        2015L, "ESP-1800-2025", 2511L,          "tonnes", 100
      )
    },
    get_bilateral_trade = function() {
      tibble::tibble(
        year = 2015L,
        item_cbs_code = 2511L,
        bilateral_trade = list(m_crop)
      )
    }
  )

  fp <- whep::build_land_balance_footprint(2015L)
  testthat::expect_identical(whep::whep_data_access(fp), "restricted")
})
