# A two-country, one-item economy: country 1 produces 100 t using
# 50 ha and exports 40 t to country 2.
.balance_inputs <- function() {
  list(
    production = tibble::tibble(
      area_code = c(1L, 2L),
      item_cbs_code = c(10L, 10L),
      value = c(100, 0)
    ),
    trade = tibble::tibble(
      from_code = 1L,
      to_code = 2L,
      item_cbs_code = 10L,
      value = 40
    ),
    extension = tibble::tibble(
      area_code = c(1L, 2L),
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
      c("area_code", "item_cbs_code", "value", "method")
    )
  # Importer 2 gets 40 t * 0.5 ha/t = 20 ha; producer 1 keeps 60 t
  # * 0.5 = 30 ha. Total embodied equals the 50 ha of direct land.
  by_area <- fp |> dplyr::arrange(area_code)
  testthat::expect_equal(by_area$value, c(30, 20))
  testthat::expect_equal(sum(fp$value), 50)
  testthat::expect_true(all(fp$method == "land_balance"))
})

testthat::test_that("land balance returns empty tibble for no data", {
  empty <- whep::compute_footprint_balance(
    tibble::tibble(
      area_code = integer(),
      item_cbs_code = integer(),
      value = numeric()
    ),
    tibble::tibble(
      from_code = integer(),
      to_code = integer(),
      item_cbs_code = integer(),
      value = numeric()
    ),
    tibble::tibble(
      area_code = integer(),
      item_cbs_code = integer(),
      value = numeric()
    )
  )
  testthat::expect_equal(nrow(empty), 0)
})

testthat::test_that("land balance validates inputs", {
  testthat::expect_error(
    whep::compute_footprint_balance(
      tibble::tibble(area_code = 1L),
      tibble::tibble(
        from_code = 1L,
        to_code = 2L,
        item_cbs_code = 1L,
        value = 1
      ),
      tibble::tibble(area_code = 1L, item_cbs_code = 1L, value = 1)
    ),
    "missing column"
  )
})

testthat::test_that("balance surfaces extension land without prod/trade", {
  inp <- .balance_inputs()
  # Country 5 has 100 ha of land for item 99 but no production and no
  # trade of it: the balance cannot route it and used to drop it silently.
  ext <- dplyr::bind_rows(
    inp$extension,
    tibble::tibble(area_code = 5L, item_cbs_code = 99L, value = 100)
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
    tibble::tibble(area_code = 5L, item_cbs_code = NA_integer_, value = 500)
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
    area_code = c(1L, 2L),
    item_cbs_code = c(10L, 10L),
    value = c(30, 20)
  )
  b <- tibble::tibble(
    area_code = c(1L, 2L),
    item_cbs_code = c(10L, 10L),
    value = c(25, 20)
  )
  cmp <- whep::compare_footprint_methods(a, b)

  cmp |>
    pointblank::expect_col_exists(
      c("value_a", "value_b", "abs_diff", "rel_diff")
    )
  top <- cmp |> dplyr::slice(1)
  testthat::expect_equal(top$area_code, 1L)
  testthat::expect_equal(top$abs_diff, 5)
})

testthat::test_that("compare handles items present in only one method", {
  a <- tibble::tibble(area_code = 1L, item_cbs_code = 10L, value = 30)
  b <- tibble::tibble(area_code = 1L, item_cbs_code = 99L, value = 12)
  cmp <- whep::compare_footprint_methods(a, b)

  testthat::expect_equal(nrow(cmp), 2)
  testthat::expect_equal(sum(cmp$value_a), 30)
  testthat::expect_equal(sum(cmp$value_b), 12)
})

testthat::test_that("compare keeps a missing cell at zero", {
  a <- tibble::tibble(area_code = 1L, item_cbs_code = 10L, value = 30)
  b <- tibble::tibble(area_code = 2L, item_cbs_code = 10L, value = 12)
  cmp <- whep::compare_footprint_methods(a, b)

  missing_b <- cmp |> dplyr::filter(area_code == 1L)
  testthat::expect_equal(missing_b$value_b, 0)
  testthat::expect_equal(missing_b$abs_diff, 30)
})

testthat::test_that("compare does not turn an NA value into zero", {
  a <- tibble::tibble(
    area_code = c(1L, 2L),
    item_cbs_code = c(10L, 10L),
    value = c(NA_real_, 20)
  )
  b <- tibble::tibble(
    area_code = c(1L, 2L),
    item_cbs_code = c(10L, 10L),
    value = c(25, 20)
  )
  cmp <- whep::compare_footprint_methods(a, b)

  na_cell <- cmp |> dplyr::filter(area_code == 1L)
  testthat::expect_true(is.na(na_cell$value_a))
  testthat::expect_true(is.na(na_cell$abs_diff))
  testthat::expect_true(is.na(na_cell$rel_diff))
  testthat::expect_equal(na_cell$value_b, 25)
})

# melt_bilateral_trade ------------------------------------------------

testthat::test_that("melt_bilateral_trade melts items and drops self-trade", {
  testthat::skip_if_not_installed("pointblank")
  m1 <- matrix(
    c(0, 40, 5, 0),
    nrow = 2,
    dimnames = list(c("1", "2"), c("1", "2"))
  )
  m2 <- matrix(
    c(0, 0, 7, 0),
    nrow = 2,
    dimnames = list(c("1", "2"), c("1", "2"))
  )
  bt <- tibble::tibble(
    year = c(2010L, 2010L),
    item_cbs_code = c(10L, 20L),
    bilateral_trade = list(m1, m2)
  )
  out <- whep::melt_bilateral_trade(bt)

  out |>
    pointblank::expect_col_exists(
      c("year", "from_code", "to_code", "item_cbs_code", "value")
    )
  testthat::expect_equal(nrow(out), 3)
  testthat::expect_true(all(out$from_code != out$to_code))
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

  by_area <- dplyr::arrange(out, area_code)
  testthat::expect_equal(by_area$value, c(30, 20))
  testthat::expect_true(all(out$method == "land_balance"))
})

testthat::test_that("build_land_balance_footprint example has output schema", {
  testthat::skip_if_not_installed("pointblank")
  ex <- whep::build_land_balance_footprint(example = TRUE)

  ex |>
    pointblank::expect_col_exists(
      c("area_code", "item_cbs_code", "value", "method")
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
        area_code = 1L,
        year = 2019L,
        item_cbs_code = 3002L,
        impact_u = 5
      )
    },
    build_fao_arable_fallow_extension = function(...) {
      seen <<- list(...)
      tibble::tibble(
        year = 2019L,
        area_code = 1L,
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

  # Boundary-1 normalization of year-bearing legacy area_code tables
  prod_yr <- tibble::tibble(
    year = 2015L,
    area_code = c(203L, 276L),
    item_cbs_code = c(2511L, 2511L),
    value = c(100, 0)
  )
  trade_yr <- tibble::tibble(
    year = 2015L,
    from_code = 203L,
    to_code = 276L,
    item_cbs_code = 2511L,
    value = 40
  )
  ext_yr <- tibble::tibble(
    year = 2015L,
    area_code = c(203L, 276L),
    item_cbs_code = c(2511L, 2511L),
    value = c(50, 0)
  )
  fp_from_legacy <- whep::compute_footprint_balance(prod_yr, trade_yr, ext_yr)
  testthat::expect_false("area_code" %in% names(fp_from_legacy))
  testthat::expect_equal(fp_from_legacy, fp)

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
